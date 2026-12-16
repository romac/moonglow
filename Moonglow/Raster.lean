import Moonglow.Layout

namespace Moonglow

/-- Opaque RGB samples in row-major order. -/
structure Raster where
  width : Nat
  height : Nat
  pixels : Array (UInt8 × UInt8 × UInt8)
  deriving BEq

def Raster.valid (r : Raster) : Bool :=
  r.width > 0 && r.height > 0 && r.pixels.size == r.width*r.height

structure Placement where
  area : Rect
  raster : Raster
  detect : Bool := false
  deriving BEq

/-- Translate the visible cell rectangle back to the covered source
pixels, rounding outwards for non-integral scale factors. -/
def Placement.crop (p : Placement) (x y : Nat) (dest : Rect) : Placement := Id.run do
  if p.area.toSize == dest.toSize then return { p with area := dest }
  let img := p.raster
  let left := x*img.width/p.area.width
  let top := y*img.height/p.area.height
  let right := min img.width (((x+dest.width)*img.width+p.area.width-1)/p.area.width)
  let bottom := min img.height (((y+dest.height)*img.height+p.area.height-1)/p.area.height)
  let mut pixels := #[]
  for j in [top:bottom] do
    pixels := pixels ++ img.pixels.extract (j*img.width+left) (j*img.width+right)
  return { p with area := dest, raster := ⟨right-left,bottom-top,pixels⟩ }

namespace Kitty

-- One RGB pixel is exactly four base64 digits, so chunks end on pixel
-- boundaries and never need padding.
private def alphabet := "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray

def transmit (number : Nat) (p : Placement) : String := Id.run do
  let r := p.area
  let img := p.raster
  if !img.valid || r.width == 0 || r.height == 0 then return ""
  let mut out := s!"\x1b[{r.y+1};{r.x+1}H"
  for start in [:img.pixels.size:1024] do
    let stop := min img.pixels.size (start+1024)
    let more := if stop < img.pixels.size then 1 else 0
    out := out ++ "\x1b_G"
    if start == 0 then
      out := out ++ s!"a=T,I={number},C=1,f=24,s={img.width},v={img.height},c={r.width},r={r.height},"
    out := out ++ s!"q=2,m={more};"
    for i in [start:stop] do
      let (red,green,blue) := img.pixels[i]!
      let value := red.toNat*65536 + green.toNat*256 + blue.toNat
      for shift in [18,12,6,0] do
        out := out.push alphabet[(value >>> shift) % 64]!
    out := out ++ "\x1b\\"
  return out

/-- Use image numbers, not global IDs. Only delete our latest placements. -/
def clear (count : Nat) : String := Id.run do
  let mut out := ""
  for i in [:count] do
    out := out ++ s!"\x1b_Ga=d,d=N,I={i+1},q=2\x1b\\"
  return out

end Kitty
end Moonglow
