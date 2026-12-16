import Moonglow.Overlay
import Moonglow.Controls

namespace Moonglow

inductive Severity where
  | info | success | warning | error

def Severity.color : Severity → Color
  | .info => .cyan
  | .success => .green
  | .warning => .yellow
  | .error => .red

def alert (level : Severity) (message : String) : Widget Msg :=
  let label := match level with
    | .info => "Info"
    | .success => "Success"
    | .warning => "Warning"
    | .error => "Error"
  hbox [badge label level.color, (text (" " ++ message) .left .ellipsis).fill]

structure Toast where
  message : String
  remaining : Nat
  level : Severity := .info
  deriving Inhabited

/-- Feed elapsed milliseconds from a subscription. A zero lifetime
removes the overlay without changing the underlying focus. -/
def Toast.advance (t : Toast) (elapsed : Nat) : Toast :=
  { t with remaining := t.remaining - elapsed }

def toast (t : Toast) (base : Widget Msg) : Widget Msg :=
  if t.remaining == 0 then base else overlay base (badge t.message t.level.color)

/-- Reserve one line beneath the child so showing the hint never shifts
other controls or places the hint outside a clipped parent. -/
def tooltip (hint : String) (child : Widget Msg) : Widget Msg :=
  { preferred := ⟨max child.preferred.width (textWidth hint), child.preferred.height+1⟩
    draw := fun r style f =>
      let (body, foot) := r.split .vertical (r.height-1)
      let out := child.draw body style f
      if f.active && f.focus >= f.targets.size && f.focus < out.targets.size then
        ((text hint .left .ellipsis).foreground .cyan).draw foot style out
      else out }

/-- Place after the controls whose shortcuts it describes. -/
def keyHints (keys : Option Lean.Name → List (String × String)) : Widget Msg :=
  { preferred := ⟨1,1⟩
    draw := fun r style f =>
      let name := f.targets[f.focus]?.bind (·.id)
      (statusBar (keys name)).draw r style f }

def skeleton (tick : Nat) : Widget Msg :=
  responsive fun size =>
    vbox ((List.range size.height).map fun y =>
      let width := if y%3 == 2 then size.width*2/3 else size.width
      let bright := tick % (size.width+5)
      let chars := (List.range width).map fun x =>
        if x >= bright && x < bright+4 then '▒' else '░'
      (text (String.ofList chars)).foreground (.rgb 119 137 156))

def keyValue (items : List (String × String)) : Widget Msg :=
  let width := items.foldl (fun n item => max n (textWidth item.1)) 0
  vbox (items.map fun (k,v) => hbox [
    ((text k).foreground .cyan).fixed (width+2),
    (text v .left .ellipsis).fill])

end Moonglow
