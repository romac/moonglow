import Moonglow.Widget

namespace Moonglow

def Rect.contains (r : Rect) (x y : Nat) : Bool :=
  r.x <= x && x < r.x + r.width && r.y <= y && y < r.y + r.height

/-- Clear the foreground footprint, including unused padding. A pointer
barrier prevents blank parts of the overlay from activating covered targets. -/
def overlay (base front : Widget Msg) : Widget Msg :=
  { base with draw := fun area style f => Id.run do
      let r := area.center front.preferred
      let back := base.draw area style f
      let mut buf := back.buffer
      let blank := String.ofList (List.replicate r.width ' ')
      for y in [r.y:r.y+r.height] do
        buf := buf.write { r with y } blank style
      let cursor := back.cursor.filter fun (x,y) => !r.contains x y
      let barriers := back.barriers.push (r, back.targets.size)
      -- Keep the underlying block rendering wherever an image is occluded.
      let images := back.images.filter fun p =>
        let a := p.area
        a.x+a.width <= r.x || a.y+a.height <= r.y || r.x+r.width <= a.x || r.y+r.height <= a.y
      return front.draw r style { back with buffer := buf, cursor, barriers, images } }

/-- Use at the root. The background stays visible but only the dialog
participates in event routing. Escape sends the dismissal message. -/
def modal (base dialog : Widget Msg) (dismiss : Msg) : Widget Msg :=
  let backdrop := { base with draw := fun r style f =>
    let back := base.draw r style { f with active := false }
    { f with buffer := back.buffer, targets := #[], barriers := #[], cursor := none, dismiss := some dismiss } }
  overlay backdrop dialog

end Moonglow
