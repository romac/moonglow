import Tui.Widget

namespace Tui

variable {Msg : Type}

/-- Choose a layout from the actual allocation, including on resize. -/
def responsive (build : Size → Widget Msg) : Widget Msg :=
  { preferred := ⟨1, 1⟩
    draw := fun r => (build r.toSize).draw r }

def richText (spans : List (String × Style)) : Widget Msg :=
  hbox (spans.map fun (s, style) => (text s).styled style)

def badge (label : String) (color : Color) : Widget Msg :=
  (text s!" {label} ").styled { fg := some color, bold := some true, reverse := some true }

def Widget.panel (child : Widget Msg) (title : String) (accent : Color := .cyan) : Widget Msg :=
  let box := child.border
  { box with
    preferred := { box.preferred with width := max box.preferred.width (textWidth title + 6) }
    draw := fun r style f =>
      let f := box.draw r style f
      if r.width < 6 || r.height < 2 then f else
      let label := { r with x := r.x + 2, width := r.width - 4 }
      { f with buffer := f.buffer.write label s!" {title} " (style.merge { fg := some accent, bold := some true }) } }

/-- Equal tracks, wrapping to fewer columns if a minimum width is specified. -/
def grid (columns : Nat) (items : List (Widget Msg)) (minWidth := 1) : Widget Msg :=
  responsive fun size => Id.run do
    let cols := max 1 (min columns (size.width / max 1 minWidth))
    let mut rows := #[]
    let items := items.toArray
    for index in [:(items.size + cols - 1) / cols] do
      let i := index * cols
      let cells := (items.extract i (i+cols)).toList.map (·.fill)
      rows := rows.push (hbox cells).fill
    return vbox rows.toList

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

def LogEntry.matches (e : LogEntry) (query : String) : Bool :=
  query.isEmpty || (e.stamp ++ " " ++ e.level ++ " " ++ e.message).toLower.contains query.toLower

def logView (entries : Array LogEntry) (offset := 0) (query := "") : Widget Msg :=
  let filtered := entries.filter (·.matches query)
  if filtered.isEmpty then text " No matching events" else
  viewport (filtered.map fun e =>
    let color := match e.level with
      | "WARN" => Color.yellow
      | "ERROR" => Color.red
      | _ => Color.cyan
    richText [(" " ++ e.stamp ++ "  ", {}), (e.level, {fg := some color}), ("  " ++ e.message, {})])
    offset true

/-- The header stays visible when the body scrolls. Cells may contain any
single-line widget, including gauges and sparklines. -/
def table (columns : List (String × Constraint)) (rows : Array (List (Widget Msg)))
    (offset := 0) : Widget Msg :=
  let row := fun (cells : List (Widget Msg)) =>
    hbox ((cells.zip columns).map fun (cell, _, c) => { cell with constraint := some c })
  let header := row (columns.map fun (name, _) => (text name).bold.foreground .cyan)
  vbox [header.fixed 1, (viewport (rows.map row) offset).fill]

end Tui
