import Tui.Buffer

namespace Tui

structure Target (Msg : Type) where
  area : Rect
  message : Msg

structure Frame (Msg : Type) where
  buffer : Buffer
  focus : Nat := 0
  targets : Array (Target Msg) := #[]

/-- A widget is a preferred size and a pure drawing function. Only the
parent stack interprets its optional sizing constraint. -/
structure Widget (Msg : Type) where
  preferred : Size
  constraint : Option Constraint := none
  draw : Rect → Style → Frame Msg → Frame Msg

variable {Msg : Type}

def Widget.render (w : Widget Msg) (size : Size) (focus := 0) : Frame Msg :=
  w.draw { toSize := size } {} { buffer := .blank size, focus }

def text (s : String) : Widget Msg :=
  let lines := s.splitOn "\n"
  { preferred := ⟨lines.foldl (fun w line => max w (textWidth line)) 0, lines.length⟩
    draw := fun area style frame => Id.run do
      let mut b := frame.buffer
      for line in lines, row in [:area.height] do
        b := b.write { area with y := area.y + row } line style
      return { frame with buffer := b } }

def button (label : String) (message : Msg) : Widget Msg :=
  let body : Widget Msg := text s!"[ {label} ]"
  { body with draw := fun area style frame =>
      if area.width == 0 || area.height == 0 then frame else
      let selected := frame.focus == frame.targets.size
      let style := if selected then style.merge { reverse := some true } else style
      body.draw area style { frame with targets := frame.targets.push ⟨area, message⟩ } }

private def stack (axis : Axis) (children : List (Widget Msg)) : Widget Msg :=
  let sizes := children.map fun c => c.constraint.getD (.fixed (c.preferred.extent axis))
  -- A flexible child still contributes its natural size when a parent
  -- measures the stack (for example, before centering it).
  let along := children.foldl (fun n c => n + match c.constraint with
    | some (.fixed k) => k
    | _ => c.preferred.extent axis) 0
  let cross := children.foldl (fun n c =>
    max n (if axis == .horizontal then c.preferred.height else c.preferred.width)) 0
  { preferred := if axis == .horizontal then ⟨along, cross⟩ else ⟨cross, along⟩
    draw := fun area style frame => Id.run do
      let mut out := frame
      for child in children, part in layout area axis sizes do
        out := child.draw part style out
      return out }

def hbox (children : List (Widget Msg)) : Widget Msg := stack .horizontal children
def vbox (children : List (Widget Msg)) : Widget Msg := stack .vertical children

namespace Widget

def fixed (w : Widget Msg) (n : Nat) : Widget Msg := { w with constraint := some (.fixed n) }
def fill (w : Widget Msg) (weight := 1) : Widget Msg := { w with constraint := some (.fill weight) }

def styled (w : Widget Msg) (patch : Style) : Widget Msg :=
  { w with draw := fun area style => w.draw area (style.merge patch) }

def bold (w : Widget Msg) : Widget Msg := w.styled { bold := some true }
def foreground (w : Widget Msg) (c : Color) : Widget Msg := w.styled { fg := some c }

def center (w : Widget Msg) : Widget Msg :=
  { w with draw := fun area => w.draw (area.center w.preferred) }

def padding (w : Widget Msg) (n : Nat) : Widget Msg :=
  { w with preferred := ⟨w.preferred.width + 2*n, w.preferred.height + 2*n⟩
           draw := fun area => w.draw (area.inset n) }

def border (w : Widget Msg) : Widget Msg :=
  let padded := w.padding 1
  { padded with draw := fun r style frame => Id.run do
      if r.width < 2 || r.height < 2 then return frame
      let edge := String.ofList (List.replicate (r.width - 2) '─')
      let mut b := frame.buffer.write r ("┌" ++ edge ++ "┐") style
      for y in [r.y+1:r.y+r.height-1] do
        b := b.write { r with y } "│" style
        b := b.write { r with x := r.x+r.width-1, y } "│" style
      b := b.write { r with y := r.y+r.height-1 } ("└" ++ edge ++ "┘") style
      return padded.draw r style { frame with buffer := b } }

end Widget
end Tui
