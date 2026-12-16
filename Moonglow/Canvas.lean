import Moonglow.Widget

namespace Moonglow

/-- Dot coordinates start at the top left. The most recent dot in a cell
sets the color of all eight dots, as required by terminal text rendering. -/
structure Canvas where
  width : Nat
  height : Nat
  cells : Array (Nat × Color)

namespace Canvas

def blank (size : Size) : Canvas :=
  ⟨size.width*2, size.height*4, Array.replicate (size.width*size.height) (0, .white)⟩

def point (c : Canvas) (x y : Nat) (color : Color) : Canvas :=
  if x >= c.width || y >= c.height then c else
  let i := y / 4 * (c.width / 2) + x / 2
  let mask := #[1, 2, 4, 64, 8, 16, 32, 128][x % 2 * 4 + y % 4]!
  { c with cells := c.cells.modify i fun (bits, _) => (bits ||| mask, color) }

private def interpolate (a b i n : Nat) : Nat :=
  if n == 0 then a else (a * (n-i) + b * i + n/2) / n

def line (c : Canvas) (x y u v : Nat) (color : Color) : Canvas := Id.run do
  let steps := max (x-u + (u-x)) (y-v + (v-y))
  let mut out := c
  for i in [:steps+1] do
    out := out.point (interpolate x u i steps) (interpolate y v i steps) color
  return out

/-- Position and dimensions are in dots, like `point`. -/
def rect (c : Canvas) (x y width height : Nat) (color : Color) (fill := false) : Canvas := Id.run do
  let mut out := c
  for j in [y:min c.height (y+height)] do
    for i in [x:min c.width (x+width)] do
      if fill || i == x || j == y || i+1 == x+width || j+1 == y+height then
        out := out.point i j color
  return out

def circle (c : Canvas) (x y radius : Nat) (color : Color) (fill := false) : Canvas := Id.run do
  let mut out := c
  for j in [y-radius:min c.height (y+radius+1)] do
    for i in [x-radius:min c.width (x+radius+1)] do
      let d := (x-i+(i-x))^2 + (y-j+(j-y))^2
      if d <= radius^2+radius && (fill || radius == 0 || radius^2 < d+radius) then
        out := out.point i j color
  return out

/-- Close the path and use even-odd fill. A ray through a shared vertex
counts only edges for which the vertex is the upper endpoint. -/
def polygon (c : Canvas) (vertices : Array (Nat × Nat)) (color : Color)
    (fill := false) : Canvas := Id.run do
  let some last := vertices.back? | return c
  let mut out := c
  let mut prev := last
  for p in vertices do
    out := out.line prev.1 prev.2 p.1 p.2 color
    prev := p
  if !fill then return out
  for y in [:c.height] do
    let mut crossings := #[]
    for p in vertices do
      let ((a,b),(u,v)) := if prev.2 <= p.2 then (prev,p) else (p,prev)
      prev := p
      if b <= y && y < v then
        crossings := crossings.push ((a*(v-y)+u*(y-b))/(v-b))
    crossings := crossings.qsort (· < ·)
    for i in [:crossings.size/2] do
      for x in [crossings[2*i]!:min c.width (crossings[2*i+1]!+1)] do
        out := out.point x y color
  return out

def draw (c : Canvas) (r : Rect) (style : Style) (buf : Buffer) : Buffer := Id.run do
  let mut b := buf
  for (bits, color) in c.cells, i in [:c.cells.size] do
    if bits == 0 then continue
    let x := i % (c.width/2)
    let y := i / (c.width/2)
    if x >= r.width || y >= r.height then continue
    let glyph := String.singleton (Char.ofNat (0x2800 + bits))
    b := b.write { r with x := r.x+x, y := r.y+y, width := 1 } glyph { style with fg := some color }
  return b

end Canvas

def canvas (paint : Canvas → Canvas) : Widget Msg :=
  { preferred := ⟨8, 4⟩
    draw := fun r style frame =>
      let c := paint (.blank r.toSize)
      { frame with buffer := c.draw r style frame.buffer } }

end Moonglow
