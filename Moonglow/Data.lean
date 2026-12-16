import Moonglow.ListView

namespace Moonglow

-- Both hit testing and painting use the same slice of the tab strip.
private def visibleTabs (names : Array String) (active width : Nat) : Array (Nat × Nat × String) := Id.run do
  let mut x := 0
  let mut first := 0
  for i in [:min (active+1) names.size] do
    x := x + textWidth names[i]! + 2
    while x > width && first < i do
      x := x - (textWidth names[first]! + 2)
      first := first+1
  let mut tabs := #[]
  x := 0
  for i in [first:names.size] do
    let label := fitText (" " ++ names[i]! ++ " ") (width-x) true
    let w := textWidth label
    if w == 0 then break
    tabs := tabs.push (i,x,label)
    x := x+w
  return tabs

def tabBar (names : Array String) (change : Nat → Msg) : Component Nat Msg where
  init := 0
  preferred := ⟨names.foldl (fun n l => n + textWidth l + 2) 0, 1⟩
  update i size e := Id.run do
    if names.isEmpty then return .pass
    match e with
    | .key .left | .wheel true => return .emit (change ((i+names.size-1)%names.size))
    | .key .right | .wheel false => return .emit (change ((i+1)%names.size))
    | .key .home => return .emit (change 0)
    | .key .end => return .emit (change (names.size-1))
    | .click x _ =>
      for (j,start,label) in visibleTabs names i size.width do
        if x < start + textWidth label then return .emit (change j)
      return .consume
    | _ => return .pass
  view i size focused :=
    hbox ((visibleTabs names (min i (names.size-1)) size.width).toList.map fun (j,_,label) =>
      if j == min i (names.size-1) then (text label).selected.styled {
        reverse := some true,
        fg := if focused then some .cyan else none } else text label)

structure Column where
  title : String
  width : Constraint := .fill 1
  align : Align := .left
  less : String → String → Bool := fun a b => a < b

structure Table.State where
  row : Nat := 0
  column : Nat := 0
  sortBy : Option Nat := none
  descending : Bool := false
  widths : Array (Option Nat) := #[]
  offset : Nat := 0
  deriving BEq, Inhabited

private structure Table.Index where
  order : Array Nat
  position : Array Nat

private def Table.sort (rows : Array (Array String)) (col : Nat) (c : Column)
    (descending : Bool) : Index := Id.run do
  let key := fun i => (rows.getD i #[]).getD col ""
  let order := (Array.range rows.size).qsort fun i j =>
    let (a,b) := if descending then (key j,key i) else (key i,key j)
    if c.less a b then true else if c.less b a then false else i < j
  let mut position := Array.replicate rows.size 0
  for i in [:order.size] do
    position := position.setIfInBounds order[i]! i
  return ⟨order,position⟩

private def Table.tracks (cols : Array Column) (s : State) (width : Nat) :=
  layout { width, height := 1 } .horizontal (cols.toList.zipIdx.map fun (c,i) =>
    ((s.widths[i]?.join).map Constraint.fixed).getD c.width)

private def Table.selection (s : State) (index : Index) (h : Nat) : ListView.State :=
  (ListView.State.mk (index.position.getD s.row 0) s.offset).fit index.order.size h

/-- Selection uses the original row index so sorting never changes the
selected record. Header clicks or Enter sort. Plus and minus resize the active column. -/
def dataTable (cols : Array Column) (rows : Array (Array String)) (change : Table.State → Msg) :
    Component Table.State Msg :=
  -- Allocate thunks here so input and redraw share each sort.
  let natural := Thunk.mk fun _ =>
    let ids := Array.range rows.size
    Table.Index.mk ids ids
  let sorts := cols.mapIdx fun i c =>
    (Thunk.mk fun _ => Table.sort rows i c false, Thunk.mk fun _ => Table.sort rows i c true)
  let indices := fun (state : Table.State) =>
    match state.sortBy.bind (sorts[·]?) with
    | some (asc,desc) => if state.descending then desc.get else asc.get
    | none => natural.get
  { init := {}
    preferred := ⟨40, rows.size+1⟩
    update s size e := Id.run do
      if cols.isEmpty then return .pass
      let col := min s.column (cols.size-1)
      let tracks := Table.tracks cols s size.width
      let sort := fun i => change { s with
        column := i, sortBy := some i,
        descending := s.sortBy == some i && !s.descending }
      let h := size.height-1
      let index := indices s
      let order := index.order
      let list := Table.selection s index h
      match e with
      | .key .left => return .emit (change { s with column := col-1 })
      | .key .right => return .emit (change { s with column := min (col+1) (cols.size-1) })
      | .key .enter => return .emit (sort col)
      | .click x 0 =>
        if let some i := tracks.findIdx? (fun r => x >= r.x && x < r.x+r.width) then return .emit (sort i)
        return .consume
      | .key (.char '+') | .key (.char '-') =>
        let w := tracks[col]!.width
        let n := if e == .key (.char '+') then min size.width (w+1) else max 1 (w-1)
        let widths := (Array.range cols.size).map fun i => if i == col then some n else s.widths[i]?.join
        return .emit (change { s with widths })
      | _ =>
        let e := match e with
          | .click x y => Event.click x (y-1)
          | other => other
        match ListView.move list rows.size h e with
        | .emit next => return .emit (change { s with row := order[next.selected]!, offset := next.offset })
        | .pass => return .pass
        | .consume => return .consume
    view s size focused := Id.run do
      let tracks := Table.tracks cols s size.width
      let index := indices s
      let order := index.order
      let list := Table.selection s index (size.height-1)
      let row := fun (data : Option (Array String)) =>
        hbox (cols.toList.zipIdx.map fun (c,i) =>
          let arrow := if s.sortBy != some i then "" else if s.descending then "↓" else "↑"
          let value := match data with
            | none => c.title ++ arrow
            | some cells => cells.getD i ""
          let w := (text value c.align .ellipsis).fixed tracks[i]!.width
          if data.isSome then w else
            w.styled { fg := some .cyan, bold := some true, reverse := some (focused && i == s.column) })
      let mut lines := #[row none]
      for i in [list.offset:min order.size (list.offset+size.height-1)] do
        let w := row (some rows[order[i]!]!)
        lines := lines.push (if i == list.selected then w.selected.styled {reverse := some focused} else w)
      return vbox lines.toList }

end Moonglow
