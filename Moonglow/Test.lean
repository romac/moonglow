import Moonglow.App

namespace Moonglow.Test

/-- Snapshot visible text, retaining all spacing. Inspect frame.buffer.cells
directly to assert colors, attributes, and continuation cells. -/
def lines (frame : Frame Msg) : Array String := Id.run do
  let b := frame.buffer
  let mut rows := #[]
  for y in [:b.size.height] do
    let mut row := ""
    for x in [:b.size.width] do
      row := row ++ b.cells[y*b.size.width+x]!.symbol
    rows := rows.push row
  return rows

end Moonglow.Test
