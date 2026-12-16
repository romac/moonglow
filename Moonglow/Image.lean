import Moonglow.Widget

namespace Moonglow

inductive Graphics where
  | blocks | auto | kitty
  deriving BEq

/-- Stretch to the allocation. Always paint a two-sample cell fallback
for snapshots and overlays. Auto waits for a positive terminal reply. -/
def image (raster : Raster) (mode := Graphics.blocks) : Widget Msg :=
  { preferred := ⟨raster.width, (raster.height+1)/2⟩
    draw := fun area _ frame => Id.run do
      if !raster.valid || area.width == 0 || area.height == 0 then return frame
      let mut b := frame.buffer
      for y in [:area.height] do
        for x in [:area.width] do
          let sample := fun j =>
            let col := x*raster.width/area.width
            let row := (2*y+j)*raster.height/(area.height*2)
            let (r,g,b) := raster.pixels[row*raster.width+col]!
            Color.rgb r g b
          let cell := { area with x := area.x+x, y := area.y+y, width := 1 }
          b := b.write cell "▀" { fg := some (sample 0), bg := some (sample 1) }
      let images := if mode == .blocks then frame.images
        else frame.images.push { area, raster, detect := mode == .auto }
      return { frame with buffer := b, images } }

end Moonglow
