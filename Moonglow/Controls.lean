import Moonglow.Widget

namespace Moonglow

variable {Msg : Type}

/-- Choose a layout from the actual allocation, including on resize. -/
def responsive (build : Size → Widget Msg) : Widget Msg :=
  { preferred := ⟨1, 1⟩
    draw := fun r => (build r.toSize).draw r }

def richText (spans : List (String × Style)) : Widget Msg :=
  hbox (spans.map fun (s, style) => (text s).styled style)

def badge (label : String) (color : Color) : Widget Msg :=
  (text s!" {label} ").styled { fg := some color, bold := some true, reverse := some true }

structure Panel where
  border : Border := .single
  align : Align := .left
  footer : String := ""

def Widget.panel (child : Widget Msg) (title : String) (accent : Color := .cyan)
    (options : Panel := {}) : Widget Msg :=
  let box := child.borderWith options.border
  let required := max (textWidth title) (textWidth options.footer) + 6
  { box with
    preferred := { box.preferred with width := max box.preferred.width required }
    draw := fun r style f => Id.run do
      let out := box.draw r style f
      if r.width < 6 || r.height < 2 then return out
      let mut b := out.buffer
      for (name,y) in [(title,r.y), (options.footer,r.y+r.height-1)] do
        if name.isEmpty then continue
        let label := " " ++ fitText name (r.width-6) true ++ " "
        let dx := options.align.offset (r.width - 4 - textWidth label)
        let area := { r with x := r.x+2+dx, y, width := r.width-4-dx }
        b := b.write area label (style.merge { fg := some accent, bold := some true })
      return { out with buffer := b } }

def spacer (weight := 1) : Widget Msg := (text "").fill weight

def separator (axis := Axis.horizontal) : Widget Msg :=
  responsive fun size =>
    match axis with
    | .horizontal => text (String.ofList (List.replicate size.width '─'))
    | .vertical => text (String.intercalate "\n" (List.replicate size.height "│"))

def wrap (items : List (Widget Msg)) (gap := 1) : Widget Msg :=
  responsive fun size => Id.run do
    let mut rows := #[]
    let mut row := #[]
    let mut used := 0
    for item in items do
      let w := item.preferred.width
      if !row.isEmpty && used + gap + w > size.width then
        rows := rows.push (hbox row.toList)
        row := #[]
        used := 0
      if !row.isEmpty then
        row := row.push ((text "").fixed gap)
        used := used+gap
      row := row.push (item.fixed w)
      used := used+w
    if !row.isEmpty then rows := rows.push (hbox row.toList)
    return vbox rows.toList

structure GridCell (Msg : Type) where
  row : Nat
  col : Nat
  child : Widget Msg
  rows : Nat := 1
  cols : Nat := 1

/-- Explicit tracks use zero-based row and column indices. A spanning
cell includes the intervening gutters. Out-of-range origins are skipped. -/
def trackGrid (columns rows : List Constraint) (cells : List (GridCell Msg)) (gap := 0) : Widget Msg :=
  { preferred := ⟨columns.length, rows.length⟩
    draw := fun area style frame => Id.run do
      let xs := layout area .horizontal (columns.intersperse (.fixed gap))
      let ys := layout area .vertical (rows.intersperse (.fixed gap))
      let mut out := frame
      for cell in cells do
        if cell.rows == 0 || cell.cols == 0 then continue
        let some a := xs[2*cell.col]? | continue
        let some b := ys[2*cell.row]? | continue
        let c := xs[min (xs.size-1) (2*(cell.col+cell.cols-1))]!
        let d := ys[min (ys.size-1) (2*(cell.row+cell.rows-1))]!
        let r : Rect := { x := a.x, y := b.y, width := c.x+c.width-a.x, height := d.y+d.height-b.y }
        out := cell.child.draw r style out
      return out }

/-- Equal tracks, wrapping to fewer columns if a minimum width is specified. -/
def grid (columns : Nat) (items : List (Widget Msg)) (minWidth := 1) (gap := 0) : Widget Msg :=
  responsive fun size => Id.run do
    let cols := max 1 (min columns ((size.width+gap) / max 1 (minWidth+gap)))
    let mut rows := #[]
    let items := items.toArray
    for index in [:(items.size + cols - 1) / cols] do
      let i := index * cols
      let cells := (items.extract i (i+cols)).toList.map (·.fill)
      rows := rows.push (hbox (cells.intersperse ((text "").fixed gap))).fill
    return vbox (rows.toList.intersperse ((text "").fixed gap))

def gauge (value maximum : Nat) (color : Color := .green) : Widget Msg :=
  responsive fun size =>
    let n := if maximum == 0 then 0 else size.width * min value maximum / maximum
    richText [(String.ofList (List.replicate n '█'), { fg := some color }),
              (String.ofList (List.replicate (size.width-n) '░'), { fg := some (.rgb 73 88 107) })]

def progressBar (value maximum : Nat) (color : Color := .cyan) : Widget Msg :=
  hbox [(gauge value maximum color).fill, text s!" {100 * min value maximum / maximum}%"]

def tabs (labels : List String) (active : Nat) : Widget Msg :=
  hbox (labels.zipIdx.map fun (label, i) =>
    if i == active then badge label .cyan else text s!" {label} ")

def statusBar (hints : List (String × String)) : Widget Msg :=
  hbox (hints.map fun (key, label) =>
    richText [(key, { fg := some .cyan, bold := some true }), (" " ++ label ++ "  ", {})])

/-- Only draw visible rows. With follow enabled, offset counts from the bottom. -/
def viewport (rows : Array (Widget Msg)) (offset := 0) (follow := false) : Widget Msg :=
  responsive fun size =>
    let last := rows.size - size.height
    let first := if follow then last - offset else min last offset
    vbox ((rows.extract first (first + size.height)).toList.map (·.fixed 1))

structure LogEntry where
  stamp : String
  level : String
  message : String
  deriving Inhabited

private def LogEntry.content (e : LogEntry) := e.stamp ++ " " ++ e.level ++ " " ++ e.message

def LogEntry.matches (e : LogEntry) (query : String) : Bool :=
  query.isEmpty || e.content.toLower.contains query.toLower

def LogEntry.lines (e : LogEntry) (width : Nat) :=
  wrapLines e.content width

-- Find ranges before wrapping, then style whole glyphs. A match can
-- span a dropped space, a hard newline, or a split inside a long word.
private def logRows (lines : Array String) (query : String) (e : LogEntry)
    (selected : Bool) : Array (Widget Msg) := Id.run do
  let level := match e.level with
    | "WARN" => Color.yellow
    | "ERROR" => Color.red
    | _ => Color.cyan
  let highlight : Style := if query.isEmpty then { fg := some level }
    else { fg := some .yellow, reverse := some true }
  let source := e.content.toList.toArray
  let mut mask := Array.replicate source.size false
  if query.isEmpty then
    let start := e.stamp.length+1
    for j in [start:start+e.level.length] do mask := mask.setIfInBounds j true
  else
    let mut pos := 0
    for chunk in (e.content.toLower.splitOn query.toLower).dropLast do
      pos := pos + chunk.length
      for j in [pos:pos+query.length] do mask := mask.setIfInBounds j true
      pos := pos + query.length
  let mut rows := #[]
  let mut i := 0
  for line in lines do
    let mut parts := #[]
    let mut span := ""
    let mut style := ({} : Style)
    for (g,_) in glyphs line do
      while i < source.size && source[i]? != g.toList.head? do i := i+1
      let marked := (mask.extract i (i+g.length)).contains true
      let next := if marked then highlight else {}
      if style != next && !span.isEmpty then
        parts := parts.push (span, style)
        span := ""
      span := span ++ g
      style := next
      i := i+g.length
    let row := richText (parts.push (span, style)).toList
    rows := rows.push (if selected then row.selected.foreground .cyan else row)
  return rows

/-- Keep this value across scrolls and redraws. Construct a new one
when the data or query changes. Filtering runs on first use. -/
structure LogIndex where
  private mk ::
  query : String
  private result : Thunk (Array LogEntry)

def LogIndex.prepare (entries : Array LogEntry) (query := "") : LogIndex :=
  ⟨query, Thunk.mk fun _ => if query.isEmpty then entries else entries.filter (·.matches query)⟩

def LogIndex.matches (index : LogIndex) := index.result.get

def LogIndex.view (index : LogIndex) (offset := 0) (matchIndex : Option Nat := none) : Widget Msg :=
  responsive fun size => Id.run do
    let filtered := index.matches
    let query := index.query
    if filtered.isEmpty then return text " No matching events"
    -- Count from the live end. Stop once the visible window is covered.
    let mut rows := #[]
    let mut total := 0
    for i in [:filtered.size] do
      let e := filtered[filtered.size-1-i]!
      let lines := e.lines size.width
      rows := rows.push (e,lines,matchIndex == some i)
      total := total + lines.size
      if total >= offset+size.height then break
    let start := total - size.height - offset
    let mut visible := #[]
    let mut pos := 0
    for (e,lines,active) in rows.reverse do
      if pos >= start+size.height then break
      if pos+lines.size > start then
        let styled := logRows lines query e active
        visible := visible ++ styled.extract (start-pos) (start+size.height-pos)
      pos := pos+lines.size
    return vbox visible.toList

def logView (entries : Array LogEntry) (offset := 0) (query := "")
    (matchIndex : Option Nat := none) : Widget Msg :=
  (LogIndex.prepare entries query).view offset matchIndex

/-- The header stays visible when the body scrolls. Cells may contain any
single-line widget, including gauges and sparklines. -/
def table (columns : List (String × Constraint)) (rows : Array (List (Widget Msg)))
    (offset := 0) : Widget Msg :=
  let row := fun (cells : List (Widget Msg)) =>
    hbox ((cells.zip columns).map fun (cell, _, c) => { cell with constraint := some c })
  let header := row (columns.map fun (name, _) => (text name).bold.foreground .cyan)
  vbox [header.fixed 1, (viewport (rows.map row) offset).fill]

end Moonglow
