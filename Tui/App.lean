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

private def render (model : Model) (size : Size) (focus : Nat) : Session Model Msg :=
  let widget := app.view model
  let frame := widget.render size focus
  -- Resizing or removing a button can invalidate the old tab position.
  if focus > 0 && focus >= frame.targets.size then ⟨model, widget.render size⟩
  else ⟨model, frame⟩

def start (size : Size) : Session Model Msg × Cmd Msg :=
  (app.render app.init.1 size 0, app.init.2)

def send (session : Session Model Msg) (msg : Msg) : Session Model Msg × Cmd Msg :=
  let (model, cmd) := app.update session.model msg
  (app.render model session.frame.buffer.size session.frame.focus, cmd)

/-- Handle one input without executing effects. Unconsumed inputs reach
onEvent, as do resizes after the new geometry has been applied. -/
def dispatch (session : Session Model Msg) (event : Event) : Session Model Msg × Cmd Msg := Id.run do
  let f := session.frame
  let n := f.targets.size
  let mut current := session
  match event with
  | .resize size => current := app.render session.model size f.focus
  | .key .tab | .key .backTab =>
    if n > 0 then
      let step := if event == .key .tab then 1 else n-1
      return (app.render session.model f.buffer.size ((f.focus + step) % n), .none)
  | .key .enter | .key (.char ' ') =>
    if let some target := f.targets[f.focus]? then return app.send session target.message
  | .click x y =>
    for target in f.targets, i in [:n] do
      let r := target.area
      if r.x <= x && x < r.x + r.width && r.y <= y && y < r.y + r.height then
        return app.send { session with frame := { f with focus := i } } target.message
  | _ => pure ()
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
        if dirty then session := app.render session.model size session.frame.focus
        Terminal.paint previous session.frame.buffer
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
