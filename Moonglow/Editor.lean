import Moonglow.Controls

namespace Moonglow

namespace TextInput

/-- Cursor and selection positions count Unicode scalars. Rendering measures
terminal columns separately, so a wide glyph still counts as one edit. -/
structure State where
  value : String := ""
  caret : Nat := 0
  anchor : Option Nat := none
  deriving BEq, Repr, Inhabited

def State.ofString (value : String) : State := { value, caret := value.length }

private def State.selection (s : State) : Nat × Nat :=
  let a := s.anchor.getD s.caret
  (min a s.caret, max a s.caret)

private def State.replace (s : State) (insert : String) : State :=
  let (a,b) := s.selection
  let value := (s.value.take a).toString ++ insert ++ (s.value.drop b).toString
  { value, caret := a + insert.length }

private def State.move (s : State) (pos : Nat) (select := false) : State :=
  let caret := min pos s.value.length
  let anchor := s.anchor.getD s.caret
  { s with caret, anchor := if select && anchor != caret then some anchor else none }

private structure Line where
  start : Nat
  value : String
  deriving Inhabited

private def State.lines (s : State) : Array Line := Id.run do
  let mut start := 0
  let mut lines := #[]
  for value in s.value.splitOn "\n" do
    lines := lines.push ⟨start, value⟩
    start := start + value.length + 1
  return lines

private def indexAt (value : String) (column : Nat) : Nat := Id.run do
  let mut x := 0
  let mut i := 0
  for (g,w) in glyphs value do
    x := x+w
    if x > column then break
    i := i + g.length
  return i

private def adjacent (s : String) (i : Nat) (forward : Bool) : Nat := Id.run do
  let mut pos := 0
  for (g,_) in glyphs s do
    let next := pos + g.length
    if forward && next > i then return next
    if !forward && next >= i then return pos
    pos := next
  return pos

private structure Window where
  lines : Array Line
  row : Nat
  col : Nat
  top : Nat
  left : Nat

private def State.window (s : State) (size : Size) : Window :=
  let lines := s.lines
  let row := (lines.findIdx? (fun l => s.caret <= l.start + l.value.length)).getD (lines.size-1)
  let line := lines[row]!
  let col := textWidth (line.value.take (s.caret-line.start)).toString
  ⟨lines, row, col, row+1-size.height, col+1-size.width⟩

def State.edit (s : State) (size : Size) (event : Event) (multiline := false) : Reply State :=
  let w := s.window size
  let line := w.lines[w.row]!
  let vertical := fun row =>
    let l := w.lines[min row (w.lines.size-1)]!
    s.move (l.start + indexAt l.value w.col)
  match event with
  | .key (.char c) => .emit (s.replace (String.singleton c))
  | .paste str =>
    let str := ((str.replace "\r\n" "\n").replace "\r" "\n").replace "\t" " "
    let chars := str.toList.filter fun c =>
      c == '\n' || (c.toNat >= 32 && (c.toNat < 127 || c.toNat >= 160))
    let clean := String.ofList chars
    .emit (s.replace (if multiline then clean else clean.replace "\n" " "))
  | .key .left => .emit (s.move (adjacent s.value s.caret false))
  | .key .right => .emit (s.move (adjacent s.value s.caret true))
  | .key .shiftLeft => .emit (s.move (adjacent s.value s.caret false) true)
  | .key .shiftRight => .emit (s.move (adjacent s.value s.caret true) true)
  | .key .home => .emit (s.move line.start)
  | .key .end => .emit (s.move (line.start+line.value.length))
  | .key .backspace | .key .delete =>
    let selected := if s.anchor.isSome then s else
      s.move (if event == .key .delete then adjacent s.value s.caret true else adjacent s.value s.caret false) true
    .emit (selected.replace "")
  | .key .enter => if multiline then .emit (s.replace "\n") else .pass
  | .key .up => if multiline then .emit (vertical (w.row-1)) else .pass
  | .key .down => if multiline then .emit (vertical (w.row+1)) else .pass
  | .click x y =>
    let l := w.lines[min (y+w.top) (w.lines.size-1)]!
    .emit (s.move (l.start + indexAt l.value (x+w.left)))
  | _ => .pass

private def display (s : State) (size : Size) (focused : Bool) : Widget Msg :=
  let w := s.window size
  let (a,b) := s.selection
  vbox ((w.lines.extract w.top (w.top + size.height)).toList.map fun l =>
    let start := indexAt l.value w.left
    let x := textWidth (l.value.take start).toString
    let skip := if x < w.left then adjacent l.value start true else start
    let segment := fun (i j : Nat) => ((l.value.drop i).take (j-i)).toString
    let lo := max skip (a-l.start)
    let hi := max skip (b-l.start)
    let pad := if x < w.left then " " else ""
    richText [(pad ++ segment skip lo, {}), (segment lo hi, { reverse := some focused }),
      ((l.value.drop hi).toString, {})])

def editor (multiline : Bool) (change : State → Msg) : Component State Msg where
  init := {}
  preferred := ⟨24, if multiline then 5 else 1⟩
  update s size event := match s.edit size event multiline with
    | .emit next => .emit (change next)
    | .consume => .consume
    | .pass => .pass
  view := display
  cursor s size :=
    let w := s.window size
    some (w.col-w.left, w.row-w.top)

end TextInput

def textInput (change : TextInput.State → Msg) := TextInput.editor false change
def textArea (change : TextInput.State → Msg) := TextInput.editor true change

end Moonglow
