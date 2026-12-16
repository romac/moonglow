import Tui.Widget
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

/-- Only this loop runs commands. Completed tasks re-enter the same
transition function as messages from the UI. -/
def run : IO Unit := Terminal.withScreen do
  let mut (session, command) := app.start (← Terminal.size)
  let mut previous := none
  let tasks ← IO.mkRef (#[] : Array (Task (Except IO.Error Msg)))
  try
    repeat
      match command with
      | .quit => break
      | .none => pure ()
      | .perform action =>
        let task ← IO.asTask action
        tasks.modify (·.push task)
      let buffer := session.frame.buffer
      Terminal.paint previous buffer
      previous := some buffer
      repeat
        let size ← Terminal.size
        if size != buffer.size then
          (session, command) := app.dispatch session (.resize size)
          break
        let pending ← tasks.get
        let ready ← pending.findIdxM? (fun t => IO.hasFinished t)
        if let some i := ready then
          tasks.set (pending.eraseIdxIfInBounds i)
          let msg ← IO.ofExcept pending[i]!.get
          (session, command) := app.send session msg
          break
        match ← Terminal.poll 25 with
        | .closed => return
        | .idle => continue
        | .event event =>
          (session, command) := app.dispatch session event
          break
  finally
    for task in ← tasks.get do IO.cancel task

end App
end Tui
