import Tui.Widget
import Tui.Subscription
import Tui.Terminal

namespace Tui

inductive Cmd (Msg : Type) where
  | none
  | quit
  | perform (action : IO Msg)

structure App (Model Msg : Type) where
  init : Model × Cmd Msg
  update : Model → Msg → Model × Cmd Msg
  view : Model → Widget Msg
  subscriptions : Model → Sub Msg := fun _ => .none
  frameIntervalMs : Nat := 0
  onEvent : Event → Option Msg := fun _ => none

/-- The most recent frame also serves as a hit map for the next input. -/
structure Session (Model Msg : Type) where
  model : Model
  frame : Frame Msg

namespace App

variable {Model Msg : Type} (app : App Model Msg)

private def focusedId (f : Frame Msg) : Option Lean.Name :=
  f.targets[f.focus]?.bind (·.id)

private def render (model : Model) (size : Size) (focus : Nat)
    (id : Option Lean.Name := none) : Session Model Msg :=
  let widget := app.view model
  let frame := widget.render size focus
  let desired := match id with
    | some name => (frame.targets.findIdx? (·.id == some name)).getD 0
    | none => if focus < frame.targets.size then focus else 0
  if desired == focus then ⟨model, frame⟩ else ⟨model, widget.render size desired⟩

def start (size : Size) : Session Model Msg × Cmd Msg :=
  (app.render app.init.1 size 0, app.init.2)

def send (session : Session Model Msg) (msg : Msg) : Session Model Msg × Cmd Msg :=
  let (model, cmd) := app.update session.model msg
  (app.render model session.frame.buffer.size session.frame.focus (focusedId session.frame), cmd)

/-- Handle one input without executing effects. Unconsumed inputs reach
onEvent, as do resizes after the new geometry has been applied. -/
def dispatch (session : Session Model Msg) (event : Event) : Session Model Msg × Cmd Msg := Id.run do
  let f := session.frame
  let n := f.targets.size
  let mut current := session
  match event with
  | .resize size => current := app.render session.model size f.focus (focusedId f)
  | .key .tab | .key .backTab =>
    if n > 0 then
      let step := if event == .key .tab then 1 else n-1
      return (app.render session.model f.buffer.size ((f.focus + step) % n), .none)
  | .click x y =>
    -- Later draws cover earlier widgets in an overlay.
    for index in [:n] do
      let i := n - 1 - index
      let some target := f.targets[i]? | continue
      let r := target.area
      if r.x <= x && x < r.x + r.width && r.y <= y && y < r.y + r.height then
        current := app.render session.model f.buffer.size i
        match target.handle (.click (x-r.x) (y-r.y)) with
        | .emit msg => return app.send current msg
        | .consume => return (current, .none)
        | .pass => break
  | _ =>
    if let some target := f.targets[f.focus]? then
      match target.handle event with
      | .emit msg => return app.send session msg
      | .consume => return (session, .none)
      | .pass => pure ()
  if let some msg := app.onEvent event then return app.send current msg
  return (current, .none)

/-- Background updates may be coalesced into one frame. Input and resize
are dispatched against the displayed hit map and painted immediately. -/
def run : IO Unit := Terminal.withScreen do
  let mut (session, initial) := app.start (← Terminal.size)
  let mut previous := none
  let mut dirty := false
  let mut paintNow := true
  let mut nextPaint := 0
  let tasks ← IO.mkRef (#[] : Array (Task (Except IO.Error Msg)))
  let scheduler ← IO.mkRef ({} : Sub.Scheduler Msg)
  let execute := fun (cmd : Cmd Msg) => do
    match cmd with
    | .quit => return true
    | .none => return false
    | .perform action =>
      let task ← IO.asTask action
      tasks.modify (·.push task)
      return false
  try
    if ← execute initial then return
    repeat
      let now ← IO.monoMsNow
      let (active, messages) ← (← scheduler.get).poll (app.subscriptions session.model) now
      scheduler.set active
      let mut queue := messages
      let pending ← tasks.get
      let mut waiting := #[]
      for task in pending do
        if ← IO.hasFinished task then queue := queue.push (← IO.ofExcept task.get)
        else waiting := waiting.push task
      tasks.set waiting
      for msg in queue do
        let (model, cmd) := app.update session.model msg
        if ← execute cmd then return
        session := { session with model }
        dirty := true
      let size ← Terminal.size
      if session.frame.buffer.size != size then
        let (updated, cmd) := app.dispatch session (.resize size)
        if ← execute cmd then return
        session := updated
        dirty := false
        paintNow := true
      if paintNow || (dirty && now >= nextPaint) then
        if dirty then session := app.render session.model size session.frame.focus (focusedId session.frame)
        Terminal.paint previous session.frame.buffer session.frame.cursor
        previous := some session.frame.buffer
        dirty := false
        paintNow := false
        nextPaint := now + app.frameIntervalMs
      match ← Terminal.poll 20 with
      | .closed => return
      | .idle => continue
      | .event event =>
        let (updated, cmd) := app.dispatch session event
        if ← execute cmd then return
        session := updated
        paintNow := true
  finally
    (← scheduler.get).stop
    for task in ← tasks.get do IO.cancel task

end App
end Tui
