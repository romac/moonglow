import Moonglow.Controls
import Moonglow.Overlay

namespace Moonglow

def scrollbar (axis : Axis) (total visible offset : Nat) : Widget Msg :=
  responsive fun size =>
    let length := size.extent axis
    let thumb := if total <= visible then length else max 1 (length*visible/total)
    let start := (length-thumb) * min offset (total-visible) / (total-visible)
    let cells := (List.range length).map fun i =>
      if start <= i && i < start+thumb then "█" else "░"
    text (String.intercalate (if axis == .vertical then "\n" else "") cells)

structure Scroll where
  x : Nat := 0
  y : Nat := 0
  deriving BEq, Repr, Inhabited

private def Scroll.fit (s : Scroll) (content window : Size) : Scroll :=
  ⟨min s.x (content.width-window.width), min s.y (content.height-window.height)⟩

private def translate (window dest r : Rect) : Option Rect := do
  let x := max window.x r.x
  let y := max window.y r.y
  let width := min (window.x+window.width) (r.x+r.width) - x
  let height := min (window.y+window.height) (r.y+r.height) - y
  guard (width > 0 && height > 0)
  return { x := dest.x+(x-window.x), y := dest.y+(y-window.y), width, height }

private def crop (content : Widget Msg) (offset : Scroll) : Widget Msg :=
  { content with draw := fun area style frame => Id.run do
      let window : Rect := { toSize := area.toSize, x := offset.x, y := offset.y }
      let size := content.preferred
      let draw := fun (active : Bool) (focus : Nat) =>
        content.draw { toSize := size } style { buffer := .blank size, focus, active, theme := frame.theme }
      -- Hidden children must not consume tab stops. Determine the visible
      -- focus index before drawing the focused child and its cursor.
      let mut src := draw false 0
      let mut targets := frame.targets
      let mut barriers := frame.barriers
      let mut focused := none
      for i in [:src.targets.size+1] do
        for (r, limit) in src.barriers do
          if limit == i then
            if let some clipped := translate window area r then
              barriers := barriers.push (clipped, targets.size)
        let some target := src.targets[i]? | continue
        let some rect := translate window area target.area | continue
        if frame.active && targets.size == frame.focus then focused := some i
        let handle := fun event => target.handle (match event with
          | .click x y => .click (x + (offset.x-target.area.x)) (y + (offset.y-target.area.y))
          | .drag x y => .drag (x+offset.x-area.x) (y+offset.y-area.y)
          | e => e)
        targets := targets.push { target with area := rect, handle }
      if let some i := focused then src := draw true i
      let mut cursor := frame.cursor
      if let some (x,y) := src.cursor then
        if window.contains x y then cursor := some (area.x+(x-offset.x), area.y+(y-offset.y))
      let mut b := frame.buffer
      for y in [:min area.height (size.height-offset.y)] do
        for x in [:min area.width (size.width-offset.x)] do
          let cell := src.buffer.cells[(y+offset.y)*size.width+x+offset.x]!
          if cell.symbol.isEmpty then continue
          let r := { area with x := area.x+x, y := area.y+y, width := area.width-x }
          b := b.write r cell.symbol cell.style
      let mut images := frame.images
      for p in src.images do
        if let some dest := translate window area p.area then
          images := images.push (p.crop (window.x-p.area.x) (window.y-p.area.y) dest)
      return { frame with buffer := b, targets, barriers, cursor, images } }

/-- The content's preferred size is the virtual canvas. For large sequences
of single-line rows use viewport, which only draws visible rows. -/
def scrollView (id : Lean.Name) (offset : Scroll) (change : Scroll → Msg)
    (content : Widget Msg) : Widget Msg :=
  let handle := fun size event => Id.run do
    let s := offset.fit content.preferred size
    let next ← match event with
      | .key .up | .wheel true => pure { s with y := s.y-1 }
      | .key .down | .wheel false => pure { s with y := s.y+1 }
      | .key .left => pure { s with x := s.x-1 }
      | .key .right => pure { s with x := s.x+1 }
      | .key .pageUp => pure { s with y := s.y-size.height }
      | .key .pageDown => pure { s with y := s.y+size.height }
      | .key .home => pure ({} : Scroll)
      | .key .end => pure { s with y := content.preferred.height }
      | .click .. => return Reply.consume
      | _ => return .pass
    let next := next.fit content.preferred size
    return if next == s then .consume else .emit (change next)
  interactive content.preferred (some id) handle fun size _ =>
    crop content (offset.fit content.preferred size)

/-- The divider is a tab stop. Resize by dragging or using the arrow
keys along the split axis. Keep one cell on either side when possible. -/
def splitPane (id : Lean.Name) (axis : Axis) (position : Nat) (change : Nat → Msg)
    (first second : Widget Msg) : Widget Msg :=
  { preferred := if axis == .horizontal then
      ⟨first.preferred.width+second.preferred.width+1, max first.preferred.height second.preferred.height⟩
    else ⟨max first.preferred.width second.preferred.width, first.preferred.height+second.preferred.height+1⟩
    draw := fun area style frame =>
      let len := area.extent axis
      let clamp := fun n => min (len-2) (max 1 n)
      let pos := clamp position
      let (a, rest) := area.split axis pos
      let (bar, b) := rest.split axis 1
      let handle := fun (_ : Size) (event : Event) =>
        let resize := fun n => Reply.emit (change (clamp n))
        match axis, event with
        | .horizontal, .key .left | .vertical, .key .up => resize (pos-1)
        | .horizontal, .key .right | .vertical, .key .down => resize (pos+1)
        | .horizontal, .drag x _ => resize (x-area.x)
        | .vertical, .drag _ y => resize (y-area.y)
        | _, .click .. => .consume
        | _, _ => .pass
      let divider := interactive bar.toSize (some id) handle fun _ focused =>
        let glyph := if axis == .horizontal then String.intercalate "\n" (List.replicate bar.height "│")
          else String.ofList (List.replicate bar.width '─')
        if focused then (text glyph).foreground .cyan else text glyph
      second.draw b style (divider.draw bar style (first.draw a style frame)) }

end Moonglow
