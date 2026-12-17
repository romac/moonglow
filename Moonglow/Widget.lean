import Moonglow.Buffer
import Moonglow.Raster
import Moonglow.Event

namespace Moonglow

/-- Consuming a key without sending a message still blocks app shortcuts. -/
inductive Reply (Msg : Type) where
  | pass
  | consume
  | emit (message : Msg)
  deriving BEq, Repr

structure Target (Msg : Type) where
  area : Rect
  id : Option Lean.Name
  handle : Event → Reply Msg

inductive Border where
  | single | rounded | double | heavy

structure Theme where
  normal : Style := {}
  focused : Style := {}
  selected : Style := { bold := some true }
  disabled : Style := { fg := some (.rgb 120 127 138), reverse := some false }
  deriving Inhabited

structure Frame (Msg : Type) where
  buffer : Buffer
  images : Array Placement := #[]
  focus : Nat := 0
  theme : Theme := {}
  active : Bool := true
  cursor : Option (Nat × Nat) := none
  barriers : Array (Rect × Nat) := #[]
  dismiss : Option Msg := none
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

inductive Align where
  | left | center | right

/-- Preserve explicit newlines. Collapse spaces between words and split
overlong words at cell boundaries. -/
def wrapLines (s : String) (width : Nat) : Array String := Id.run do
  if width == 0 then return #[]
  let mut rows := #[]
  for line in s.splitOn "\n" do
    let mut current := ""
    let mut used := 0
    for word in line.splitOn " " do
      if word.isEmpty then continue
      if used > 0 then
        if used + 1 + textWidth word > width then
          rows := rows.push current
          current := ""
          used := 0
        else
          current := current.push ' '
          used := used+1
      for (g,w) in glyphs word do
        if w > width then continue
        if used+w > width then
          rows := rows.push current
          current := ""
          used := 0
        current := current ++ g
        used := used+w
    rows := rows.push current
  return rows

inductive Overflow where
  | clip | ellipsis | wrap
  deriving BEq

def Align.offset (a : Align) (free : Nat) : Nat :=
  match a with
  | .left => 0
  | .center => free/2
  | .right => free

def text (s : String) (align := Align.left) (overflow := Overflow.clip) : Widget Msg :=
  let lines := s.splitOn "\n"
  { preferred := ⟨lines.foldl (fun w line => max w (textWidth line)) 0, lines.length⟩
    draw := fun area style frame => Id.run do
      let mut b := frame.buffer
      let rows := if overflow == .wrap then (wrapLines s area.width).toList else lines
      for line in rows, row in [:area.height] do
        let line := if overflow == .ellipsis then fitText line area.width true else line
        let dx := align.offset (area.width - textWidth line)
        b := b.write { area with x := area.x+dx, y := area.y + row, width := area.width-dx } line style
      return { frame with buffer := b } }

def Widget.styled (w : Widget Msg) (patch : Style) : Widget Msg :=
  { w with draw := fun area style => w.draw area (style.merge patch) }

/-- Register a single tab stop. Clicks are delivered relative to its rectangle.
The draw function receives the current focus state. -/
def interactive (preferred : Size) (id : Option Lean.Name)
    (handle : Size → Event → Reply Msg) (body : Size → Bool → Widget Msg)
    (cursor : Size → Option (Nat × Nat) := fun _ => none) : Widget Msg :=
  { preferred
    draw := fun area style frame => Id.run do
      if area.width == 0 || area.height == 0 then return frame
      let selected := frame.active && frame.focus == frame.targets.size
      let target := Target.mk area id (handle area.toSize)
      let mut out := { frame with targets := frame.targets.push target }
      if selected then
        if let some (x, y) := cursor area.toSize then
          if x < area.width && y < area.height then
            out := { out with cursor := some (area.x+x, area.y+y) }
      let style := if selected then style.merge frame.theme.focused else style
      return (body area.toSize selected).draw area style out }

/-- The application stores state. A component emits the application's own
messages so transitions can also trigger commands or update sibling widgets. -/
structure Component (State Msg : Type) where
  init : State
  preferred : Size
  update : State → Size → Event → Reply Msg
  view : State → Size → Bool → Widget Msg
  cursor : State → Size → Option (Nat × Nat) := fun _ _ => none

def Component.widget (c : Component State Msg) (id : Lean.Name) (state : State) : Widget Msg :=
  interactive c.preferred (some id) (c.update state) (c.view state) (c.cursor state)

def button (label : String) (message : Msg) (id : Option Lean.Name := none) : Widget Msg :=
  let body : Widget Msg := text s!"[ {label} ]"
  let handle := fun (_ : Size) (event : Event) => match event with
    | .key .enter | .key (.char ' ') | .click .. => Reply.emit message
    | _ => .pass
  interactive body.preferred id handle fun _ focused =>
    if focused then body.styled { reverse := some true } else body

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

/-- A pure builder for the children of a single stack. -/
abbrev Children (Msg : Type) := StateM (Array (Widget Msg))

/-- Append a child in layout and focus order. -/
def emit (child : Widget Msg) : Children Msg Unit := modify (·.push child)

/-- Build an `hbox` with a `do` block that emits children from left to right. -/
def hstack (body : Children Msg Unit) : Widget Msg := hbox (body.run #[]).2.toList

/-- Build a `vbox` with a `do` block that emits children from top to bottom. -/
def vstack (body : Children Msg Unit) : Widget Msg := vbox (body.run #[]).2.toList

namespace Widget

/-- A theme is scoped to the subtree. Explicit child styles take precedence. -/
def themed (w : Widget Msg) (theme : Theme) : Widget Msg :=
  { w with draw := fun r style f =>
    let out := w.draw r (style.merge theme.normal) { f with theme }
    { out with theme := f.theme } }

def selected (w : Widget Msg) : Widget Msg :=
  { w with draw := fun r style f => w.draw r (style.merge f.theme.selected) f }

-- Drop all interaction metadata from the disabled subtree, including
-- nested targets, while retaining its layout and painted glyphs.
def disabled (w : Widget Msg) (off := true) : Widget Msg :=
  if !off then w else
  { w with draw := fun r style f => Id.run do
      let out := w.draw r style { f with active := false }
      let mut cells := out.buffer.cells
      let size := out.buffer.size
      for y in [r.y:min size.height (r.y+r.height)] do
        for x in [r.x:min size.width (r.x+r.width)] do
          cells := cells.modify (y*size.width+x) fun c =>
            { c with style := c.style.merge f.theme.disabled }
      return { f with buffer := ⟨size,cells⟩, barriers := f.barriers.push (r, f.targets.size) } }

def fixed (w : Widget Msg) (n : Nat) : Widget Msg := { w with constraint := some (.fixed n) }
def fill (w : Widget Msg) (weight := 1) : Widget Msg := { w with constraint := some (.fill weight) }

def bold (w : Widget Msg) : Widget Msg := w.styled { bold := some true }
def foreground (w : Widget Msg) (c : Color) : Widget Msg := w.styled { fg := some c }

def center (w : Widget Msg) : Widget Msg :=
  { w with draw := fun area => w.draw (area.center w.preferred) }

def padding (w : Widget Msg) (n : Nat) : Widget Msg :=
  { w with preferred := ⟨w.preferred.width + 2*n, w.preferred.height + 2*n⟩
           draw := fun area => w.draw (area.inset n) }

def borderWith (w : Widget Msg) (kind : Border) : Widget Msg :=
  let (tl,tr,bl,br,h,v) := match kind with
    | .single => ("┌","┐","└","┘",'─',"│")
    | .rounded => ("╭","╮","╰","╯",'─',"│")
    | .double => ("╔","╗","╚","╝",'═',"║")
    | .heavy => ("┏","┓","┗","┛",'━',"┃")
  let padded := w.padding 1
  { padded with draw := fun r style frame => Id.run do
      if r.width < 2 || r.height < 2 then return frame
      let edge := String.ofList (List.replicate (r.width - 2) h)
      let mut b := frame.buffer.write r (tl ++ edge ++ tr) style
      for y in [r.y+1:r.y+r.height-1] do
        b := b.write { r with y } v style
        b := b.write { r with x := r.x+r.width-1, y } v style
      b := b.write { r with y := r.y+r.height-1 } (bl ++ edge ++ br) style
      return padded.draw r style { frame with buffer := b } }

def border (w : Widget Msg) : Widget Msg := w.borderWith .single

end Widget
end Moonglow
