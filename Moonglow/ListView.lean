import Moonglow.Controls

namespace Moonglow

structure ListView.State where
  selected : Nat := 0
  offset : Nat := 0
  deriving BEq, Repr, Inhabited

/-- Normalize on both draw and input. Shrinking the data or viewport must
not leave the selection out of bounds or hidden behind the bottom edge. -/
def ListView.State.fit (s : ListView.State) (count height : Nat) : ListView.State :=
  let selected := min s.selected (count-1)
  let offset := min (count-height) (min selected (max s.offset (selected+1-height)))
  ⟨selected, offset⟩

def ListView.move (s : ListView.State) (count height : Nat) (event : Event) :
    Reply ListView.State := Id.run do
  let s := s.fit count height
  let selected ← match event with
    | .key .up | .wheel true => pure (s.selected-1)
    | .key .down | .wheel false => pure (s.selected+1)
    | .key .home => pure 0
    | .key .end => pure (count-1)
    | .key .pageUp => pure (s.selected-height)
    | .key .pageDown => pure (s.selected+height)
    | .click _ y =>
      if s.offset+y >= count then return .consume
      pure (s.offset+y)
    | _ => return .pass
  let next := { s with selected }.fit count height
  if next == s then return .consume
  return .emit next

def ListView.rows (items : Array String) (state : ListView.State) (size : Size)
    (focused : Bool) : Widget Msg :=
    let state := state.fit items.size size.height
    let visible := items.extract state.offset (state.offset + size.height)
    vbox (visible.toList.zipIdx.map fun (label, i) =>
      let active := state.selected == state.offset+i
      let row := text ((if active then "› " else "  ") ++ label.replace "\n" " ")
      if active then row.selected.styled { reverse := some focused } else row)
/-- Single-line rows, one tab stop. Selection changes and activation are
separate so an application can preview an item before opening it. -/
def listView (items : Array String) (change : ListView.State → Msg)
    (activate : Nat → Msg) : Component ListView.State Msg where
  init := {}
  preferred := ⟨items.foldl (fun n label => max n (textWidth label + 2)) 2, items.size⟩
  update state size event :=
    let state := state.fit items.size size.height
    match event with
    | .key .enter | .key (.char ' ') =>
      if items.isEmpty then .consume else .emit (activate state.selected)
    | _ => match ListView.move state items.size size.height event with
      | .emit next => .emit (change next)
      | .pass => .pass
      | .consume => .consume
  view := ListView.rows items

end Moonglow
