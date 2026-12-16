import Moonglow.Overlay
import Moonglow.Subscription
import Moonglow.Terminal

namespace Moonglow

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
  capture : Option Lean.Name := none
  opener : Option (Nat × Option Lean.Name) := none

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
  { model, frame := if desired == focus then frame else widget.render size desired }

/-- A change of focus scope happens on a model update, independently of
whether the update came from input, a command, or a subscription. -/
private def redraw (session : Session Model Msg) (size : Size) (index : Option Nat := none) :
    Session Model Msg :=
  let f := session.frame
  let previous := focusedId f
  let next := app.render session.model size (index.getD f.focus) (if index.isSome then none else previous)
  match f.dismiss, next.frame.dismiss with
  | none, some _ =>
    { app.render session.model size 0 with opener := some (f.focus, previous) }
  | some _, none =>
    let (i, name) := session.opener.getD (0, none)
    app.render session.model size i name
  | _, _ =>
    let capture := if index.isSome then none else session.capture.filter (fun id => focusedId next.frame == some id)
    { next with opener := session.opener, capture }

def start (size : Size) : Session Model Msg × Cmd Msg :=
  (app.render app.init.1 size 0, app.init.2)

def send (session : Session Model Msg) (msg : Msg) : Session Model Msg × Cmd Msg :=
  let (model, cmd) := app.update session.model msg
  (app.redraw { session with model } session.frame.buffer.size, cmd)

/-- Handle one input without executing effects. Unconsumed inputs reach
onEvent, as do resizes after the new geometry has been applied. -/
def dispatch (session : Session Model Msg) (event : Event) : Session Model Msg × Cmd Msg := Id.run do
  let f := session.frame
  let n := f.targets.size
  if event == .release then return ({ session with capture := none }, .none)
  if event matches .drag .. then
    if session.capture.isNone then return (session, .none)
  let mut current := session
  match event with
  | .resize size => current := app.redraw session size
  | .key .tab | .key .backTab =>
    if n > 0 then
      let step := if event == .key .tab then 1 else n-1
      return (app.redraw session f.buffer.size (some ((f.focus + step) % n)), .none)
  | .click x y =>
    current := { session with capture := none }
    let barrier := f.barriers.findRev? fun (r, _) => r.contains x y
    -- Later draws cover earlier widgets in an overlay.
    for index in [:n] do
      let i := n - 1 - index
      if let some (_, limit) := barrier then
        if i < limit then return (session, .none)
      let some target := f.targets[i]? | continue
      let r := target.area
      if r.contains x y then
        current := app.redraw session f.buffer.size (some i)
        current := { current with capture := target.id }
        match target.handle (.click (x-r.x) (y-r.y)) with
        | .emit msg => return app.send current msg
        | .consume => return (current, .none)
        | .pass => break
    if barrier.isSome then return (current, .none)
  | _ =>
    if let some target := f.targets[f.focus]? then
      match target.handle event with
      | .emit msg => return app.send session msg
      | .consume => return (session, .none)
      | .pass => pure ()
  if let some dismiss := f.dismiss then
    match event with
    | .key .escape => return app.send session dismiss
    | .resize _ | .focus _ => pure ()
    | _ => return (current, .none)
  if let some msg := app.onEvent event then return app.send current msg
  return (current, .none)

/-- Background updates may be coalesced into one frame. Input and resize
are dispatched against the displayed hit map and painted immediately. -/
def run : IO Unit := Terminal.withScreen do
  let mut (session, initial) := app.start (← Terminal.size)
  let mut previous := none
  let images ← IO.mkRef #[]
  let mut probed := false
  let mut supported := false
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
        if dirty then session := app.redraw session size
        let requested := session.frame.images
        let visible := if supported then requested else requested.filter (!·.detect)
        Terminal.paint previous session.frame.buffer session.frame.cursor (← images.get) visible
        images.set visible
        if !probed && requested.any (·.detect) then
          probed := true
          Terminal.requestGraphics
        previous := some session.frame.buffer
        dirty := false
        paintNow := false
        nextPaint := now + app.frameIntervalMs
      match ← Terminal.poll 20 with
      | .closed => return
      | .idle => continue
      | .kittySupported =>
        if probed && !supported then
          supported := true
          paintNow := true
      | .event event =>
        let (updated, cmd) := app.dispatch session event
        if ← execute cmd then return
        session := updated
        paintNow := true
  finally
    (← scheduler.get).stop
    for task in ← tasks.get do IO.cancel task
    Terminal.clearImages (← images.get).size

end App
end Moonglow
