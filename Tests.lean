import Tui
import Tui.Test

open Tui

private def check (name : String) (condition : Bool) : IO Unit := do
  unless condition do throw (IO.userError name)

private def testLayout : IO Unit := do
  let r : Rect := { width := 13, height := 4, x := 2, y := 3 }
  let parts := layout r .horizontal [.fill 1, .fixed 3, .fill 2]
  check "weighted remainder" (parts.map (·.width) == #[3, 3, 7])
  check "origins" (parts.map (·.x) == #[2, 5, 8])
  let clipped := layout r .vertical [.fixed 9, .fixed 1, .fill 1]
  check "oversubscribed" (clipped.map (·.height) == #[4, 0, 0])
  check "no weight" ((layout r .horizontal [.fill 0])[0]!.width == 0)
  for n in [:100] do
    let parts := layout { r with width := n } .horizontal [.fill 3, .fixed 7, .fill 2]
    check "conservation" (parts.foldl (· + ·.width) 0 == n)

private def testRendering : IO Unit := do
  let w : Widget Unit := (text "ab\ncd").bold.padding 1 |>.border |>.center
  let frame := w.render ⟨8, 6⟩
  check "composition" (Test.lines frame == #[
    " ┌────┐ ", " │    │ ", " │ ab │ ", " │ cd │ ", " │    │ ", " └────┘ "])
  check "style" (frame.buffer.cells[19]!.style.bold == some true)
  check "empty" ((w.render ⟨0, 0⟩).buffer.cells.isEmpty)
  let flexible : Widget Unit := (hbox [(text "ab").fill, text "!"]).center
  check "nested fill" (Test.lines (flexible.render ⟨5, 1⟩) == #[" ab! "])
  let area : Rect := { width := 4, height := 1 }
  let empty := Buffer.blank area.toSize
  let wide := empty.write area "e\u0301界界"
  check "wide clipping and combining" (wide.cells.map (·.symbol) == #["e\u0301", "界", "", " "])
  let narrow := wide.write { area with x := 2 } "a"
  check "overwrite trailing half" (narrow.cells.map (·.symbol) == #["e\u0301", " ", "a", " "])
  check "outside" (empty.write { area with y := 1 } "bad" == empty)
  check "controls" (empty.write area "\x1b\r\x07" == empty)
  check "unchanged frame" ((Terminal.encode (some wide) wide).isEmpty)
  check "adjacent run" (Terminal.encode (some empty) (empty.write area "abc") == "\x1b[1;1Habc")
  check "clearing" (Terminal.encode (some wide) empty == "\x1b[1;1H   ")
  check "resize" ((Terminal.encode (some wide) (.blank ⟨2, 2⟩)).contains "\x1b[2J")
  for old in [empty, wide, narrow] do
    for newFrame in [empty, wide, narrow] do
      let changes := Buffer.diff (some old) newFrame
      let applied := replay old.cells changes
      check "diff round trip" (applied == newFrame.cells)

private def exampleApp : App Int Int where
  init := (0, .none)
  update := fun n d => if d == 0 then (n, .quit) else (n+d, .none)
  view := fun n => vbox [text (toString n), hbox [button "-" (-1), button "+" 1]]
  onEvent
    | .key (.char 'q') => some 0
    | .paste s => s.toInt?
    | _ => none

private def testInput : IO Unit := do
  let (initial, _) := exampleApp.start ⟨10, 2⟩
  let (second, _) := exampleApp.dispatch initial (.key .backTab)
  check "reverse focus wrap" (second.frame.focus == 1)
  let (first, _) := exampleApp.dispatch second (.key .tab)
  check "forward focus wrap" (first.frame.focus == 0)
  let (entered, _) := exampleApp.dispatch second (.key .enter)
  check "enter" (entered.model == 1 && (Test.lines entered.frame)[0]! == "1         ")
  let (clicked, _) := exampleApp.dispatch entered (.click 0 1)
  check "click" (clicked.model == 0 && clicked.frame.focus == 0)
  let (small, _) := exampleApp.dispatch second (.resize ⟨4, 2⟩)
  check "clipped focus" (small.frame.focus == 0 && small.frame.targets.size == 1)
  let (pasted, _) := exampleApp.dispatch small (.paste "12")
  check "paste" (pasted.model == 12)
  let (_, command) := exampleApp.dispatch pasted (.key (.char 'q'))
  check "quit" (command matches .quit)

-- The pseudo-terminal test exercises the actual asynchronous command loop.
def main (args : List String) : IO Unit := do
  if args == ["--terminal"] then
    let app := { exampleApp with init := (0, .perform (do IO.sleep 30; return 7)) }
    return ← app.run
  testLayout
  testRendering
  testInput
  IO.println "Layout, rendering, and input tests passed."
