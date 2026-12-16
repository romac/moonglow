import Moonglow.Canvas
import Moonglow.Controls

namespace Moonglow

/-- Fixed precision for labels. -/
def decimal (value : Float) (places := 2) : String := Id.run do
  if !value.isFinite then return "—"
  let scale := 10 ^ places
  let n := (value.abs * Float.ofNat scale).round.toUInt64.toNat
  let sign := if value < 0 && n != 0 then "-" else ""
  let whole := sign ++ toString (n / scale)
  if places == 0 then return whole
  return whole ++ "." ++ ((toString (scale + n % scale)).drop 1).toString

structure Series where
  name : String
  values : Array Float
  color : Color

structure Plot where
  xLabel : String := ""
  yLabel : String := ""
  first : Nat := 0
  stride : Nat := 1
  range : Option (Float × Float) := none
  logarithmic : Bool := false
  reference : Option Float := none
  cursor : Option Nat := none
  legend : Bool := true
  axes : Bool := true
  places : Nat := 2
  ticks : Nat := 2
  grid : Bool := false
  bands : List (Float × Float × Color) := []

private def bounds (values : Array Float) : Float × Float := Id.run do
  let mut lo := 1.0 / 0.0
  let mut hi := -lo
  for x in values do
    if x.isFinite then
      lo := min lo x
      hi := max hi x
  if !lo.isFinite then return (0, 1)
  if lo == hi then return (lo - 0.5, hi + 0.5)
  return (lo, hi)

private def scale (v lo hi : Float) (limit : Nat) : Nat :=
  let ratio := min 1.0 (max 0.0 ((v-lo)/(hi-lo)))
  (ratio * Float.ofNat limit).round.toUInt64.toNat

/-- Each sample occupies an equally spaced position. Non-finite values
break the line. Samples sharing an x dot paint their full vertical span. -/
def lineChart (lines : List Series) (cfg : Plot := {}) : Widget Msg :=
  responsive fun size => Id.run do
    let transform := fun (x : Float) => if cfg.logarithmic then x.log10 else x
    let label := fun (x : Float) => decimal (if cfg.logarithmic then Float.pow 10 x else x) cfg.places
    let data := lines.map fun l => l.values.map transform
    let count := data.foldl (fun n a => max n a.size) 0
    let mut (lo, hi) := bounds (data.toArray.flatMap id)
    if let some (a, b) := cfg.range then
      if a < b && (transform a).isFinite && (transform b).isFinite then
        lo := transform a
        hi := transform b
    let axes := cfg.axes && size.height >= 4 && size.width >= 20
    let digits := max (textWidth (label hi)) (textWidth (label lo))
    let legend := hbox (lines.map fun line =>
      let i := cfg.cursor.getD (line.values.size - 1)
      let val := (line.values[i]?.map (decimal · cfg.places)).getD "—"
      (text s!" {line.name} {val} ").foreground line.color)
    let graph : Widget Msg := canvas fun c => Id.run do
      if c.width == 0 || c.height == 0 then return c
      let x := fun (i : Nat) => i * (c.width-1) / max 1 (count-1)
      let y := fun (v : Float) => c.height-1 - scale v lo hi (c.height-1)
      let mut out := c
      -- Paint background bands sparsely so the curve remains legible.
      for (a,b,color) in cfg.bands do
        let lower := transform a
        let upper := transform b
        if lower <= hi && upper >= lo && lower <= upper then
          for row in [y upper:y lower+1:2] do
            for col in [0:c.width:2] do out := out.point col row color
      if cfg.grid then
        let n := max 1 (min (cfg.ticks-1) (c.height/4-1))
        for i in [1:n] do
          for col in [0:c.width:4] do out := out.point col (i*(c.height-1)/n) (.rgb 72 90 106)
          for row in [0:c.height:4] do out := out.point (i*(c.width-1)/n) row (.rgb 72 90 106)
      if let some v := cfg.reference.map transform then
        if lo <= v && v <= hi then
          for col in [0:c.width:3] do out := out.point col (y v) .yellow
      if let some i := cfg.cursor then
        if i < count then
          out := out.line (x i) 0 (x i) (c.height-1) .white
          if let some v := data.head?.bind (·[i]?) then
            if v.isFinite then out := out.line 0 (y v) (c.width-1) (y v) (.rgb 95 111 136)
      for line in lines, values in data do
        let mut previous := none
        for v in values, i in [:values.size] do
          if !v.isFinite then
            previous := none
            continue
          let row := y v
          if let some (px, py) := previous then
            out := out.line px py (x i) row line.color
          else out := out.point (x i) row line.color
          previous := some (x i, row)
      return out
    let mut rows := #[]
    if cfg.legend && size.height >= 3 then rows := rows.push (legend.fixed 1)
    if axes then
      let ticks := responsive fun space => Id.run do
        let n := max 1 (min (cfg.ticks-1) (space.height-1))
        let mut names := Array.replicate space.height ""
        if space.height > 2 then names := names.setIfInBounds (space.height/2) cfg.yLabel
        for i in [:n+1] do
          let v := hi - (hi-lo)*Float.ofNat i/Float.ofNat n
          names := names.setIfInBounds (i*(space.height*4-1)/n/4) (label v)
        return vbox (names.toList.map text)
      rows := rows.push (hbox [ticks.fixed (digits+1), graph.fill]).fill
      let endX := cfg.first + (count-1)*cfg.stride
      let middle := match cfg.cursor with
        | some i => s!"{cfg.xLabel} {cfg.first + i*cfg.stride}"
        | none => cfg.xLabel
      rows := rows.push ((hbox [(text "").fixed (digits+1), text (toString cfg.first),
        (text middle).center.fill, text (toString endX)]).fixed 1)
    else rows := rows.push graph.fill
    return vbox rows.toList

def sparkline (values : Array Float) (color : Color := .cyan) : Widget Msg :=
  responsive fun size => Id.run do
    let (lo, hi) := bounds values
    let mut s := ""
    for i in [:size.width] do
      let first := i * values.size / size.width
      let stop := max (first+1) ((i+1) * values.size / size.width)
      let mut peak := none
      for v in values.extract first stop do
        if v.isFinite then peak := some (max (peak.getD v) v)
      s := s.push (match peak with
        | none => ' '
        | some v => Char.ofNat (0x2581 + scale v lo hi 7))
    return (text s).foreground color

def histogram (values : Array Float) (bins := 16) : Widget Msg :=
  responsive fun size => Id.run do
    let (lo, hi) := bounds values
    let n := max 1 (min bins size.width)
    let mut counts := Array.replicate n 0
    for v in values do
      if v.isFinite then
        let i := min (n-1) (((v-lo)/(hi-lo)*Float.ofNat n).toUInt64.toNat)
        counts := counts.modify i (·+1)
    let top := counts.foldl max 1
    let mut rows := #[]
    for y in [:size.height] do
      let mut row := ""
      for x in [:size.width] do
        let count := counts[x*n/size.width]!
        row := row.push (if count*size.height > (size.height-y-1)*top then '█' else ' ')
      rows := rows.push ((text row).foreground .magenta)
    return vbox rows.toList

def heatmap (values : Array (Array Float)) : Widget Msg :=
  responsive fun size => Id.run do
    let (lo, hi) := bounds (values.flatMap id)
    let mut rows := #[]
    for y in [:size.height] do
      let row := values[y*values.size/size.height]?.getD #[]
      let mut spans := #[]
      for x in [:size.width] do
        let v := row[x*row.size/size.width]?.getD (0.0/0.0)
        let level := scale v lo hi 200
        let color := Color.rgb (30+level).toUInt8 (60+level/2).toUInt8 (220-level).toUInt8
        spans := spans.push (if v.isFinite then ("█", ({ fg := some color } : Style)) else (" ", {}))
      rows := rows.push (richText spans.toList)
    return vbox rows.toList

/-- Horizontal bars for counts, with a shared scale and exact values. -/
def barChart (items : List (String × Nat)) (color : Color := .cyan) : Widget Msg :=
  let top := items.foldl (fun n p => max n p.2) 1
  let width := items.foldl (fun n p => max n (textWidth p.1)) 0
  vbox (items.map fun (label,n) =>
    let bar := responsive fun s =>
      (text (String.ofList (List.replicate (s.width*n/top) '█'))).foreground color
    hbox [(text label .left .ellipsis).fixed (width+1), bar.fill,
      (text s!" {n}" .right).fixed ((toString top).length+1)])

def scatterPlot (points : Array (Float × Float)) (color : Color := .cyan) : Widget Msg :=
  canvas fun c => Id.run do
    let samples := points.filter fun (x,y) => x.isFinite && y.isFinite
    let (left,right) := bounds (samples.map Prod.fst)
    let (bottom,top) := bounds (samples.map Prod.snd)
    let mut out := c
    for (x,y) in samples do
      out := out.point (scale x left right (c.width-1))
        (c.height-1-scale y bottom top (c.height-1)) color
    return out

/-- Linearly interpolate quartiles at indices (n-1) * k/4. Whiskers
span the complete finite sample, including outliers. -/
def boxPlot (values : Array Float) (color : Color := .cyan) : Widget Msg :=
  let data := (values.filter Float.isFinite).qsort (· < ·)
  if data.isEmpty then text "—" else
  let quartile := fun k =>
    let p := (data.size-1)*k
    let a := data[p/4]!
    let b := data[p/4+1]?.getD a
    a + (b-a) * Float.ofNat (p%4) / 4
  let (lo,hi) := bounds data
  let graph := canvas fun c =>
    let x := fun k => scale (quartile k) lo hi (c.width-1)
    let mid := c.height/2
    let y := c.height/4
    let h := c.height-2*y
    let layer := c.line (x 0) mid (x 4) mid color
    let layer := (layer.rect (x 0) y 1 h color).rect (x 4) y 1 h color
    (layer.rect (x 1) y (x 3-x 1+1) h color).rect (x 2) y 1 h .yellow
  vbox [graph.fill, text s!"{decimal (quartile 0)}  median {decimal (quartile 2)}  {decimal (quartile 4)}"]

end Moonglow
