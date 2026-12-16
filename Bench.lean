import Moonglow

open Moonglow

-- Measure real draws, including allocation and text layout. Moving selection
-- and scrolling keep the frames distinct while the input data stays fixed.
private def measureFrames (label : String) (view : Nat → Widget Unit) : IO Unit := do
  let frames := 20
  let mut checksum := 0
  let mut start ← IO.monoNanosNow
  for i in [:frames+1] do
    let frame := (view i).render ⟨80,24⟩
    checksum := checksum + frame.buffer.cells[81]!.symbol.length
    if i == 0 then
      IO.println s!"{label} first frame {((← IO.monoNanosNow)-start)/1000} µs"
      start ← IO.monoNanosNow
  let elapsed := (← IO.monoNanosNow)-start
  IO.println s!"{label} mean redraw {elapsed/1000/frames} µs ({frames} frames, checksum {checksum})"

def main : IO Unit := do
  let data := Array.range 50000
  let rows := data.map fun i => #[toString ((i*7919)%50000)]
  let table := dataTable #[{title := "ID"}] rows (fun _ => ())
  measureFrames "table" fun i => table.widget `table {sortBy := some 0, row := i}
  let logs := data.map fun i => LogEntry.mk (toString i) (if i%7 == 0 then "WARN" else "INFO") "event"
  let index := LogIndex.prepare logs "warn"
  measureFrames "logs" fun i => index.view i
