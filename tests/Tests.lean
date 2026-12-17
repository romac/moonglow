import Gallery
import Moonglow
import Moonglow.Test
import Demo

open Moonglow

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

private def testStacks : IO Unit := do
  let build : Bool → Widget Nat := fun visible => vstack do
    if visible then
      emit <| (text "Choose").fixed 2
      emit <| hstack do
        for i in [1, 2] do
          emit (button (toString i) i).fill
  let empty := build false
  check "empty stack" (empty.preferred == ⟨0, 0⟩ && (empty.render ⟨12, 3⟩).targets.isEmpty)
  let expected : Widget Nat := vbox [
    (text "Choose").fixed 2, hbox [(button "1" 1).fill, (button "2" 2).fill]]
  let actual := build true
  check "stack preferred size" (actual.preferred == expected.preferred)
  let frame := actual.render ⟨12, 3⟩
  check "nested stack layout" (frame.buffer == (expected.render ⟨12, 3⟩).buffer)
  check "stack focus order" (frame.targets.map (·.handle (.key .enter)) == #[.emit 1, .emit 2])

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

private def testComponents : IO Unit := do
  let field : Component Nat Nat := {
    init := 0
    preferred := ⟨3, 1⟩
    view := fun n _ _ => text (toString n)
    cursor := fun _ _ => some (1, 0)
    update := fun _ _ event => match event with
      | .key (.char 'x') => .consume
      | .click x _ => .emit (10+x)
      | _ => .pass }
  let app : App Nat Nat := {
    init := (field.init, .none)
    update := fun _ n => (n, .none)
    view := fun n =>
      let a := field.widget `field n
      let b := button "b" 3 (some `button)
      hbox (if n == 1 then [b, a] else [a, b])
    onEvent := fun _ => some 1 }
  let start := (app.start ⟨8, 1⟩).1
  check "cursor at focused component" (start.frame.cursor == some (1, 0))
  let silent := (app.dispatch start (.key (.char 'x'))).1
  check "consumed shortcut" (silent.model == 0)
  let moved := (app.dispatch silent (.key .up)).1
  check "pass and preserve named focus" (moved.model == 1 && moved.frame.cursor == some (6, 0))
  let tabbed := (app.dispatch moved (.key .tab)).1
  check "unfocused cursor hidden" (tabbed.frame.cursor.isNone)
  let clicked := (app.dispatch tabbed (.click 7 0)).1
  check "local mouse coordinates" (clicked.model == 12 && clicked.frame.focus == 0)
  check "cursor clipped" (((app.start ⟨1, 1⟩).1.frame.cursor).isNone)

private def testListView : IO Unit := do
  let items := #["A", "B", "C", "D", "E"]
  let control := listView items id (fun i => ⟨i, 0⟩)
  let app : App ListView.State ListView.State := {
    init := (control.init, .none)
    update := fun _ state => (state, .none)
    view := control.widget `items }
  let initial := (app.start ⟨4,2⟩).1
  let page := (app.dispatch initial (.key .pageDown)).1
  check "page follows selection" (page.model == ⟨2,1⟩ && Test.lines page.frame == #["  B ", "› C "])
  let first := (app.dispatch page (.click 0 0)).1
  check "click accounts for scroll" (first.model.selected == 1)
  let last := (app.dispatch first (.key .end)).1
  let small := (app.dispatch last (.resize ⟨4,1⟩)).1
  check "resized list" (Test.lines small.frame == #["› E "])
  check "wheel" ((app.dispatch small (.wheel true)).1.model.selected == 3)
  check "activation" (control.update last.model ⟨4,2⟩ (.key .enter) == .emit ⟨4,0⟩)
  check "blank click" (control.update {} ⟨4,8⟩ (.click 0 7) == .consume)
  let empty := listView #[] id (fun i => ⟨i, 0⟩)
  check "empty list" (empty.update {} ⟨4,2⟩ (.key .enter) == .consume)

private def testOverlay : IO Unit := do
  let base : Widget Nat := hbox [button "A" 1, button "B" 2]
  let app : App Nat Nat := {
    init := (0, .none)
    update := fun _ n => (n, .none)
    view := fun n =>
      if n == 2 then modal base (button "X" 0) 0
      else if n == 3 then overlay base (text "  ")
      else base
    onEvent := fun _ => some 99 }
  let start := (app.start ⟨10,1⟩).1
  let openDialog := (app.dispatch start (.click 6 0)).1
  check "dialog focus scope" (openDialog.frame.targets.size == 1 && openDialog.frame.focus == 0)
  let tabbed := (app.dispatch openDialog (.key .tab)).1
  check "modal blocks outside click" ((app.dispatch tabbed (.click 0 0)).1.model == 2)
  check "modal blocks app shortcuts" ((app.dispatch tabbed (.key (.char 'x'))).1.model == 2)
  let closed := (app.dispatch tabbed (.key .escape)).1
  check "escape restores opener" (closed.model == 0 && closed.frame.focus == 1)
  let covered := (app.send start 3).1
  check "opaque overlay" (Test.lines covered.frame == #["[ A    B ]"])
  check "covered target" ((app.dispatch covered (.click 4 0)).1.model == 3)
  check "exposed target" ((app.dispatch covered (.click 0 0)).1.model == 1)

private def snapshot (w : Widget Unit) (width height : Nat) : Array String :=
  Test.lines (w.render ⟨width, height⟩)

private def testPanes : IO Unit := do
  let scroll : App Scroll Scroll := {
    init := ({}, .none)
    update := fun _ pos => (pos, .none)
    view := fun pos => scrollView `scroll pos id (vbox [text "abc", text "界xy", text "end"]) }
  let start := (scroll.start ⟨2,1⟩).1
  let down := (scroll.dispatch start (.wheel false)).1
  check "vertical crop" (Test.lines down.frame == #["界"])
  let right := (scroll.dispatch down (.key .right)).1
  check "crop through wide glyph" (Test.lines right.frame == #[" x"])
  check "larger viewport clamps offsets" (Test.lines (scroll.dispatch right (.resize ⟨4,3⟩)).1.frame ==
    #["abc ", "界xy", "end "])
  let child := interactive (Msg := Nat) ⟨6,1⟩ (some `child)
    (fun _ e => match e with | .click x _ => .emit x | _ => .pass)
    (fun _ _ => text "abcdef")
  let pane : App Nat Nat := {
    init := (0, .none)
    update := fun _ n => (n, .none)
    view := fun _ => scrollView `outer ⟨2,1⟩ (fun _ => 0) (vbox [button "a" 0, child]) }
  let visible := (pane.start ⟨3,1⟩).1
  check "skip hidden target" (visible.frame.targets.size == 2)
  check "translate click" ((pane.dispatch visible (.click 1 0)).1.model == 3)
  check "scrollbar reaches end" (snapshot (scrollbar .horizontal 12 4 8) 6 1 == #["░░░░██"])
  let split : App Nat Nat := {
    init := (3, .none)
    update := fun _ n => (n, .none)
    view := fun n => splitPane `divider .horizontal n id (text "abc") (text "xyz") }
  let left := (split.start ⟨9,1⟩).1
  check "split" (Test.lines left.frame == #["abc│xyz  "])
  check "keyboard resize" ((split.dispatch left (.key .right)).1.model == 4)
  let pressed := (split.dispatch left (.click 3 0)).1
  let dragged := (split.dispatch pressed (.drag 12 0)).1
  check "drag clamps" (dragged.model == 7)
  let released := (split.dispatch dragged .release).1
  check "release ends drag" ((split.dispatch released (.drag 1 0)).1.model == 7)

private def testNavigation : IO Unit := do
  check "wrap words and wide glyphs" (wrapLines "ab cd\n界界" 3 == #["ab","cd","界","界"])
  check "right align" (snapshot (paragraph "ab" .right) 4 1 == #["  ab"])
  check "spinner cycles" (snapshot (spinner 0) 1 1 == snapshot (spinner 10) 1 1)
  let nodes := [TreeNode.node `root "parent" [.node `child "leaf" []]]
  let t := tree nodes id (fun _ => {})
  let size : Size := ⟨20,3⟩
  let opened : TreeView.State := { expanded := [`root] }
  check "open tree" (t.update {} size (.key .right) == .emit opened)
  check "tree child visible" ((Test.lines ((t.widget `t opened).render size))[1]!.contains "leaf")
  check "close tree" (t.update opened size (.key .left) == .emit {})
  let p := commandPalette #[("Copy", Palette.State.mk "copy" {}), ("Paste", ⟨"paste",{}⟩)] id
  check "subsequence filter" (p.update ⟨"pT",{}⟩ size (.key .enter) == .emit ⟨"paste",{}⟩)
  check "empty result" (p.update ⟨"x",{}⟩ size (.key .enter) == .consume)
  check "query reset selection" (p.update ⟨"",⟨1,0⟩⟩ size (.paste "p") == .emit ⟨"p",{}⟩)

private def testEditors : IO Unit := do
  let field := textInput id
  let size : Size := ⟨5,1⟩
  let s := TextInput.State.ofString "a界b"
  check "wide caret" (field.cursor s size == some (4,0))
  check "click placement" (field.update s size (.click 3 0) == .emit { s with caret := 2 })
  let selected := { s with caret := 1, anchor := some 3 }
  check "shift selection" (field.update { s with caret := 2, anchor := some 3 } size
    (.key .shiftLeft) == .emit selected)
  check "replace selected text" (field.update selected size (.paste "x\r\ny") == .emit (.ofString "ax y"))
  check "forward delete" (field.update { s with caret := 1 } size (.key .delete) ==
    .emit { value := "ab", caret := 1 })
  let f := ((field.widget `input s).render ⟨3,1⟩)
  check "caret scroll" (f.cursor == some (2,0) && Test.lines f == #[" b "])
  let area := textArea id
  let line := TextInput.State.ofString "abc\nxy"
  check "previous line" (area.update line size (.key .up) == .emit { line with caret := 2 })
  check "line break" (area.update line size (.key .enter) == .emit (.ofString "abc\nxy\n"))
  check "vertical scroll" (Test.lines ((area.widget `input line).render size) == #["xy   "])

private def testForms : IO Unit := do
  let size : Size := ⟨10,3⟩
  let choices := #["a","b","c"]
  check "toggle" ((checkbox "Flag" id).update false size (.key (.char ' ')) == .emit true)
  check "switch" ((switch "Live" id).update true size (.click 0 0) == .emit false)
  check "radio" ((radioGroup choices id).update 0 size (.key .down) == .emit 1)
  let multi := multiSelect choices id
  check "multi click" (multi.update {} size (.click 0 2) == .emit ⟨⟨2,0⟩,[2]⟩)
  check "multi toggle" (multi.update ⟨⟨2,0⟩,[2]⟩ size (.key .enter) == .emit ⟨⟨2,0⟩,[]⟩)
  let pick : App Select.State Select.State := {
    init := ({}, .none)
    update := fun _ s => (s, .none)
    view := fun s => select `color choices s id }
  let opened := (pick.dispatch (pick.start size).1 (.key .enter)).1
  let preview := (pick.dispatch opened (.key .down)).1
  check "menu cancel" ((pick.dispatch preview (.key .escape)).1.model == {})
  check "menu accept" ((pick.dispatch preview (.key .enter)).1.model == ⟨1,none⟩)
  let amount := numberInput 99 id
  check "invalid paste" (amount.update {} size (.paste "abc") == .consume)
  check "excess amount" (amount.update {} size (.paste "100") == .consume)
  check "amount bound" (amount.update (.ofString "99") size (.key .up) == .emit (.ofString "99"))
  check "slider endpoint" ((slider 100 id).update 0 size (.click 9 0) == .emit 100)
  let app := Gallery.app
  let step := fun s k => (app.dispatch s (.key k)).1
  let page := step (app.start ⟨80,24⟩).1 .end
  let field := step page .tab
  check "invalid form has no submit button" (field.frame.targets.size == 4)
  let valid := step field (.char '3')
  check "valid form enables submission" (valid.frame.targets.size == 5)
  let adjusted := step (step valid .tab) .right
  let submitted := step (step adjusted .tab) .enter
  check "submit current form" (submitted.model.note == "Queued 3 runs at 51%")

private def testTheme : IO Unit := do
  let colors : Theme := { focused := {fg := some .red}, selected := {fg := some .cyan} }
  let app : App Nat Nat := {
    init := (0,.none)
    update := fun _ n => (n,.none)
    view := fun _ => (vbox [(button "X" 1).disabled, button "Y" 2, (text "Z").selected]).themed colors
    onEvent := fun _ => some 99 }
  let s := (app.start ⟨5,3⟩).1
  let cs := s.frame.buffer.cells
  check "disabled skips focus" (s.frame.targets.size == 1 && cs[0]!.style.fg == colors.disabled.fg)
  check "focused and selected" (cs[5]!.style.fg == some .red && cs[10]!.style.fg == some .cyan)
  check "disabled blocks click" ((app.dispatch s (.click 0 0)).1.model == 0)
  check "enabled activates" ((app.dispatch s (.key .enter)).1.model == 2)

private def testClusters : IO Unit := do
  let field := textInput id
  for record in (← IO.FS.lines "tests/graphemes.txt") do
    let groups := (record.splitOn " ").map fun group =>
      String.ofList ((group.splitOn ",").map fun n => Char.ofNat n.toNat!)
    check s!"grapheme boundaries {record}"
      ((glyphs (String.join groups)).toList.map Prod.fst == groups)
  check "cluster widths" (textWidth "क्ष" == 1 && textWidth "각" == 2 &&
    textWidth "שָׁ" == 1 && textWidth "กำ" == 1 && textWidth "a‍b" == 2)
  for g in ["é", "👩🏽‍💻", "🇨🇭", "❤️", "क्ष", "각", "شَّ", "ক্ক"] do
    let s := TextInput.State.ofString g
    check "cluster delete" (field.update s ⟨5,1⟩ (.key .backspace) == .emit {})
    check "cluster arrow" (field.update s ⟨5,1⟩ (.key .left) == .emit { s with caret := 0 })
  check "flag width" (textWidth "🇨🇭🇫🇷" == 4)
  check "cluster clipping" (snapshot (text "x👩🏽‍💻") 2 1 == #["x "])
  check "ellipsize" (snapshot (text "界abc" .right .ellipsis) 3 1 == #["界…"])
  check "wrap" (snapshot (text "A 👩🏽‍💻" .center .wrap) 3 2 == #[" A ","👩🏽‍💻 "])

private def testTracks : IO Unit := do
  check "spacer" (snapshot (hbox [text "x",spacer 1,text "y"]) 5 1 == #["x   y"])
  check "flow" (snapshot (wrap [text "ab",text "c",text "de"]) 4 2 == #["ab c","de  "])
  let g := trackGrid (Msg := Unit) [.fixed 2,.fill 1] [.fixed 1,.fill 1] [
    { row := 0, col := 0, cols := 2, child := separator .horizontal },
    { row := 1, col := 1, child := text "Y" }] 1
  check "spans" (snapshot g 5 3 == #["─────","     ","   Y "])
  let box := (text "x").panel (Msg := Unit) "T" .blue { border := .double, align := .right, footer := "F" }
  check "panel edges" (snapshot box 9 3 == #["╔═══ T ═╗","║x      ║","╚═══ F ═╝"])

private def testData : IO Unit := do
  let tabs := tabBar #["One","Two","Three"] id
  check "tab wraps" (tabs.update 0 ⟨8,1⟩ (.key .left) == .emit 2)
  check "tab overflow hit" (tabs.update 2 ⟨7,1⟩ (.click 2 0) == .emit 2)
  let t := dataTable #[{ title := "Name", align := .right }] #[#["B"],#["A"]] id
  let s : Size := ⟨6,3⟩
  let sorted : Table.State := { sortBy := some 0 }
  let descending := { sorted with descending := true }
  check "repeated sort direction" ((Test.lines ((t.widget `table descending).render s))[1]! == "     B")
  check "sort header" (t.update {} s (.click 0 0) == .emit sorted)
  check "sort keeps row identity" (t.update sorted s (.key .up) == .emit { sorted with row := 1 })
  check "table alignment" ((Test.lines ((t.widget `table sorted).render s))[1]! == "     A")
  check "resize column" (t.update {} s (.key (.char '-')) == .emit { widths := #[some 5] })

private def testExplore : IO Unit := do
  let logs := #[LogEntry.mk "1" "WARN" "first", ⟨"2","WARN","second"⟩]
  let s : LogNav := { query := .ofString "warn" }
  let n := (s.handle logs ⟨20,1⟩ (.key (.char 'n'))).getD {}
  let older := (n.handle logs ⟨20,1⟩ (.key (.char 'n'))).getD {}
  check "previous log match" (older.matchIndex == some 1 && older.logOffset == 1)
  let f := (logView (Msg := Unit) logs 1 "warn" older.matchIndex).render ⟨20,1⟩
  check "highlight matches" (f.buffer.cells[2]!.style.reverse == some true)
  check "wrapped log" (snapshot (logView #[logs[0]!]) 6 2 == #["1 WARN","first "])
  let split := (logView (Msg := Unit) #[logs[0]!] 0 "warn first").render ⟨6,2⟩
  check "highlight across wrapped lines" (split.buffer.cells[2]!.style.reverse == some true &&
    split.buffer.cells[6]!.style.reverse == some true)
  check "resizing preserves follow" ((s.fit logs ⟨5,1⟩).logOffset == 0)

private def testPlotOptions : IO Unit := do
  let chart := lineChart (Msg := Unit) [] {
    range := some (0,10), places := 0, ticks := 3,
    legend := false, grid := true, bands := [(2,4,.blue)] }
  let frame := chart.render ⟨40,12⟩
  check "middle tick" ((Test.lines frame).any (·.startsWith "5 "))
  check "shaded range" (frame.buffer.cells.any (·.style.fg == some .blue))

private def testFeedback : IO Unit := do
  let t : Toast := { message := "OK", remaining := 100 }
  check "toast active" (snapshot (toast (t.advance 99) (text "base")) 4 1 == #[" OK "])
  check "toast expires" (snapshot (toast (t.advance 100) (text "base")) 4 1 == #["base"])
  let hints : Widget Unit := vbox [
    tooltip "Help" (button "A" () (some `a)), button "B" (),
    keyHints fun id => if id == some `a then [("A","first")] else []]
  let rows := Test.lines (hints.render ⟨10,4⟩ 0)
  check "focus hints" (rows[1]!.startsWith "Help" && rows[3]!.startsWith "A first")
  check "hide hint on blur" (!(Test.lines (hints.render ⟨10,4⟩ 1))[1]!.contains "Help")
  check "metadata" (snapshot (keyValue [("A","one"),("BB","two")]) 7 2 == #["A   one","BB  two"])

private def testCollections : IO Unit := do
  let actions := menu [.group "Run" [.action "Pause" none]] some
  let size := Size.mk 12 3
  let .emit (some nested) := actions.update {} size (.key .right)
    | throw <| IO.userError "submenu"
  check "menu activation" ((actions.update nested size (.key .enter)) matches .emit none)
  let .emit (some parent) := actions.update nested size (.key .left)
    | throw <| IO.userError "parent menu"
  check "menu returns to original selection" (parent == {})
  check "empty page" ((snapshot (paginator 1 0 (fun _ => ())) 20 1)[0]!.contains "0 / 0")
  let pane := accordion [("Top", text "expanded")] (some 0) (fun _ => ())
  check "expanded section" ((snapshot pane 14 2)[1]!.contains "expanded")
  let files ← FilePicker.read "Moonglow"
  check "directory and file entries" (files.entries[0]?.map Prod.snd == some true &&
    files.entries.any fun (path,dir) => !dir && path.fileName == some "Collections.lean")

private def testPlots : IO Unit := do
  let c := Canvas.blank ⟨3, 3⟩
  check "clip rectangle" ((c.rect 4 8 50 50 .green true).cells[8]?.map Prod.fst == some 255)
  check "outline circle" ((c.circle 0 0 1 .red).cells[0]?.map Prod.fst == some 26)
  let poly := c.polygon #[(0,0),(5,0),(5,11),(0,11)] .green true
  check "polygon interior" (poly.cells[4]?.map Prod.fst == some 255)
  check "empty polygon" ((c.polygon #[] .red true).cells == c.cells)
  check "bar values" ((snapshot (barChart [("A", 2)]) 8 1)[0]! == "A ████ 2")
  let dots := snapshot (scatterPlot #[(0,0),(1,1),(0,0.0/0.0)]) 2 1
  check "scatter coordinates" (dots == #["⡀⠈"])
  check "even median" ((snapshot (boxPlot #[9,1,5,2]) 32 3)[2]!.contains "median 3.50")
  check "no samples" ((snapshot (boxPlot #[]) 1 1) == #["—"])

private def testDocuments : IO Unit := do
  let doc : Widget Unit := markdown "# Run\n- **ok** `2`\n*later*\n*open"
  let frame := doc.render ⟨10,4⟩
  check "markdown markers" (frame.buffer.cells[0]!.style.bold == some true &&
    frame.buffer.cells[12]!.style.bold == some true &&
    frame.buffer.cells[15]!.style.fg == some .yellow &&
    frame.buffer.cells[20]!.style.italic == some true)
  check "unmatched marker" ((snapshot doc 10 4)[3]!.startsWith "*open")
  let code := "def x := \"--\" -- note"
  check "syntax highlighting preserves source" ((snapshot (codeBlock code) code.length 1) == #[code])
  check "string and comment" ((highlightLean code).getLast?.map Prod.fst == some "-- note")
  check "fenced code" ((snapshot (markdown "```lean\n**ok**\n```") 6 1) == #["**ok**"])
  let edits := [DiffLine.change "a" "b"]
  check "unified diff" ((snapshot (diffView edits) 3 2) == #["- a", "+ b"])
  check "parallel diff" ((snapshot (diffView edits .sideBySide) 9 1) == #["- a │ + b"])

private def testImages : IO Unit := do
  let rgb : Raster := ⟨1,2,#[(255,0,0),(0,0,255)]⟩
  let portable : Widget Unit := image rgb
  let frame := portable.render ⟨1,1⟩
  let cell := frame.buffer.cells[0]!
  check "two RGB samples per cell" (frame.images.isEmpty && cell.symbol == "▀" &&
    cell.style.fg == some (.rgb 255 0 0) && cell.style.bg == some (.rgb 0 0 255))
  let native : Widget Unit := image rgb .kitty
  let rendered := native.render ⟨1,1⟩
  let some p := rendered.images[0]? | throw (IO.userError "placement")
  check "base64 RGB" ((Kitty.transmit 1 p).endsWith "m=0;/wAAAAD/\x1b\\")
  check "overlay occludes image" (((overlay native (text "x")).render ⟨2,2⟩).images.isEmpty)
  let strip : Raster := ⟨3,4,(Array.range 12).map fun n => (n.toUInt8,0,0)⟩
  let scroll := scrollView `pixels ⟨1,1⟩ (fun _ => ()) (image strip .auto)
  let clipped := ((hbox [text " ",scroll.fill]).render ⟨3,1⟩).images
  let some view := clipped[0]? | throw (IO.userError "cropped placement")
  check "native crop and translation" (view.detect && view.area.x == 1 &&
    view.area.toSize == ⟨2,1⟩ && view.raster.pixels.map Prod.fst == #[7,8,10,11])
  check "invalid pixel count" ((image { rgb with width := 2 } .kitty : Widget Unit).render ⟨2,2⟩).images.isEmpty

private def testLexer : IO Unit := do
  let source := "/- x\n/- nested -/\n-/ def x := \"a\n-- b\"\ndef y := 3"
  for doc in [codeBlock source, markdown ("```lean\n" ++ source ++ "\n```")] do
    let cells := ((doc : Widget Unit).render ⟨20,5⟩).buffer.cells
    check "nested comment closes at matching depth" (cells[40]!.style.italic == some true &&
      cells[43]!.style.fg == some .magenta)
    check "string protects line comment" (cells[60]!.style.fg == some .yellow &&
      cells[80]!.style.fg == some .magenta)
  let custom := fun (s : String) => [(s, ({ fg := some Color.red } : Style))]
  check "custom highlighter" (((codeBlock "s" custom : Widget Unit).render ⟨1,1⟩).buffer.cells[0]!.style.fg == some .red)

private def testMarkdown : IO Unit := do
  let doc : Widget Unit := markdown "**a *bc de* f**"
  let frame := doc.render ⟨4,2⟩
  check "wrapped emphasis" (Test.lines frame == #["a bc","de f"] &&
    frame.buffer.cells[4]!.style.bold == some true && frame.buffer.cells[4]!.style.italic == some true &&
    frame.buffer.cells[7]!.style.italic != some true)
  let link : Widget Unit := markdown "*see [**A**](url)*"
  let label := (link.render ⟨11,1⟩).buffer.cells[4]!.style
  check "nested link" (snapshot link 11 1 == #["see A (url)"] &&
    label.fg == some .cyan && label.bold == some true && label.italic == some true)
  check "literal code" (snapshot (markdown "`**x**`") 5 1 == #["**x**"])
  check "wrapped Unicode" (snapshot (markdown "a**界界**") 3 2 == #["a界","界 "])
  check "unclosed link" (snapshot (markdown "[x](a") 5 1 == #["[x](a"])

private def testAlignment : IO Unit := do
  let docs := ["", "a", "a\n", "\n", "a\nb", "b\na\na", "a\n\nb", "a\nx\na\ny\nb"]
  for a in docs do
    for b in docs do
      let edits := alignLines a b
      let left := edits.filterMap fun edit => match edit with
        | .context s | .remove s | .change s _ => some s
        | _ => none
      let right := edits.filterMap fun edit => match edit with
        | .context s | .add s | .change _ s => some s
        | _ => none
      check "reconstruct both documents" (String.intercalate "\n" left == a && String.intercalate "\n" right == b)
  check "keep shifted context" (alignLines "a\nb\nc" "b\nc\nd" matches
    [.remove "a", .context "b", .context "c", .add "d"])
  check "pair replacements" (alignLines "a\nb" "z" matches [.change "a" "z", .remove "b"])
  check "preserve final newline" (alignLines "a" "a\n" matches [.context "a", .add ""])

private def testGallery : IO Unit := do
  let app := Gallery.app
  let first := (app.start ⟨80,24⟩).1
  let rows := Test.lines first.frame
  check "gallery snapshot" (rows[2]!.startsWith "│› List           ││› Run 1")
  check "gallery code" (rows.any (·.contains "listView items"))
  let mut current := first
  for item in Gallery.examples do
    check "compiled source" (item.source.startsWith "(fun " && item.source.endsWith ")")
    check "gallery selection" ((Test.lines current.frame)[1]!.contains item.name)
    let small := (app.dispatch current (.resize ⟨40,20⟩)).1
    check "compact gallery" (small.frame.buffer.cells.size == 800)
    if item.name == "Files" then
      let tab := (app.dispatch current (.key .tab)).1
      let loading := (app.dispatch tab (.key .enter)).1
      let loaded := (app.send loading (.files ⟨".",#[],{}⟩)).1
      check "file picker retains focus" (loading.model.loading &&
        loaded.frame.targets[loaded.frame.focus]?.bind (·.id) == some `files)
    if item.name == "Dialog" then
      let tab := (app.dispatch current (.key .tab)).1
      let opened := (app.dispatch tab (.key .enter)).1
      check "gallery dialog" (opened.model.dialog && opened.frame.targets.size == 1)
      let closed := (app.dispatch opened (.key .escape)).1
      check "gallery restore" (!closed.model.dialog && closed.frame.focus == 1)
    current := (app.dispatch current (.key .down)).1
  let progress := Gallery.examples.findIdx? (·.name == "Progress")
  let m : Gallery.Model := { page := ⟨progress.getD 0,0⟩ }
  let next := (Gallery.update m .tick).1
  check "gallery animation" (((Gallery.view m).render ⟨80,24⟩).buffer !=
    ((Gallery.view next).render ⟨80,24⟩).buffer)

private def testControls : IO Unit := do
  let tiles : Widget Unit := grid 2 [text "a", text "b", text "c"] 4
  check "two columns" (snapshot tiles 8 2 == #["a   b   ", "c       "])
  check "wrap at narrow width" (snapshot tiles 4 3 == #["a   ", "b   ", "c   "])
  check "saturation" (snapshot (gauge 7 4) 4 1 == #["████"])
  check "zero capacity" (snapshot (gauge 1 0) 4 1 == #["░░░░"])
  let t : Widget Unit := table [("N", .fixed 2), ("CPU", .fill 1)]
    #[[text "0", gauge 1 3], [text "1", gauge 2 3]] 1
  check "scroll preserves header" (snapshot t 5 2 == #["N CPU", "1 ██░"])
  let logs := #[LogEntry.mk "1" "INFO" "ok", LogEntry.mk "2" "WARN" "slow"]
  check "filter severity" ((snapshot (logView logs 0 "warN") 20 1)[0]!.contains "slow")
  check "filter empty" ((snapshot (logView logs 0 "error") 20 1)[0]!.contains "No matching")

private def testCharts : IO Unit := do
  let dots := canvas (Msg := Unit) fun c => (c.line 0 0 0 3 .green).point 1 3 .yellow
  check "braille bit order" (snapshot dots 1 1 == #[String.singleton (Char.ofNat 0x28c7)])
  let plot := fun xs => lineChart (Msg := Unit) [⟨"x", xs, .cyan⟩] { axes := false, legend := false }
  let gap := snapshot (plot #[1, 0.0/0.0, 2]) 5 1
  check "gap" (gap[0]!.contains "   ")
  let spike := snapshot (plot #[0,0,0,10,0,0,0]) 1 4
  check "spike in compressed data" (spike.all (· != " "))
  check "no samples" (snapshot (plot #[]) 2 1 == #["  "])
  check "empty sparkline" (snapshot (sparkline #[]) 3 1 == #["   "])
  check "negative decimal" (decimal (-0.012) 3 == "-0.012")
  check "tiny histogram bin" (snapshot (histogram #[0,0,0,0,1] 2) 2 2 == #["█ ", "██"])
  check "empty heatmap" (snapshot (heatmap #[]) 1 1 == #[" "])

private def testSubscriptions : IO Unit := do
  let sub : Moonglow.Sub Nat := .batch [.every "a" 10 1, .every "b" 20 2]
  let s : Sub.Scheduler Nat := {}
  let (s, first) ← s.poll sub 100
  let (s, due) ← s.poll sub 110
  let (s, late) ← s.poll sub 147
  let (s, more) ← s.poll sub 150
  check "timers coalesce without drift" (first.isEmpty && due == #[1] && late == #[1,2] && more == #[1])
  let (s, gone) ← s.poll .none 201
  let (s, fresh) ← s.poll sub 220
  check "remove and restart timers" (gone.isEmpty && fresh.isEmpty)
  let count ← IO.mkRef 0
  let stream : Moonglow.Sub Nat := .stream "samples" do
    let i ← count.get
    count.set (i+1)
    return if i < 2 then some i else none
  let mut scheduler := s
  let mut seen := #[]
  for i in [:100] do
    let (next, msgs) ← scheduler.poll stream (230+i)
    seen := seen ++ msgs
    scheduler := next
    if (← count.get) >= 3 && i > 10 then break
    IO.sleep 2
  scheduler.stop
  check "stream order and EOF" (seen == #[0,1] && (← count.get) == 3)

private def testDashboard : IO Unit := do
  let press := fun (m : Demo.Model) k => (Demo.update m (.input (.key k))).1
  let paused := press Demo.initial (.char 'p')
  check "paused" ((Demo.update paused .tick).1.step == paused.step)
  let zoom := press Demo.initial (.char '+')
  let inspecting := press zoom .left
  check "zoom and inspect" (inspecting.visible.size == 128 && inspecting.cursor == some 255)
  let mut m := inspecting
  for _ in [:600] do m := (Demo.update m .tick).1
  check "bounded history" (m.history.size == Demo.capacity && m.cursor == some m.history[0]!.step)
  let follow := press m (.char 'f')
  check "follow newest" (follow.visible.back!.step == m.step)
  let search := press m (.char '/')
  let session := ({ Demo.app with init := (search, .none) } : App Demo.Model Demo.Msg).start ⟨80,24⟩
  let typed := (Demo.app.dispatch session.1 (.paste "WARN")).1.model
  let found := press typed .enter
  check "dashboard search index" (found.logs.query == found.query.value &&
    found.logs.matches.size == (found.entries.filter (·.matches found.query.value)).size)
  check "clear search index" ((press found .escape).logs.matches.size == found.entries.size)
  check "search" (found.page == 4 && !found.editing && (found.entries.filter (·.matches found.query.value)).size > 0)
  let saves := press { m with height := 16 } (.char '4')
  let older := press saves .down
  check "checkpoint scroll direction" (older.saveOffset == 1 && (press older .up).saveOffset == 0)
  let tall := (Demo.update older (.input (.resize ⟨90, 50⟩))).1
  check "resize clamps scroll" (tall.saveOffset == 0)
  for i in [:Demo.labels.size] do
    let w := Demo.view { Demo.initial with page := i }
    for size in [Size.mk 0 0, ⟨24, 9⟩, ⟨80, 24⟩] do
      let frame := w.render size
      check "frame dimensions" (frame.buffer.cells.size == size.width*size.height)
      check "row widths" ((Test.lines frame).all (fun row => textWidth row == size.width))
    let screen := String.intercalate "\n" (Test.lines (w.render ⟨96, 28⟩)).toList
    let markers := #["Tokens/s", "Run 041", "Utilization", "Checkpoints", "following", "AdamW", "Gradient intensity"]
    check s!"dashboard page {i}" (screen.contains markers[i]!)

-- The pseudo-terminal test exercises the actual asynchronous command loop.
def main (args : List String) : IO Unit := do
  if args == ["--terminal"] then
    let app := { exampleApp with init := (0, .perform (do IO.sleep 30; return 7)) }
    return ← app.run
  testLayout
  testStacks
  testRendering
  testInput
  testComponents
  testListView
  testOverlay
  testPanes
  testNavigation
  testTheme
  testClusters
  testTracks
  testData
  testExplore
  testPlotOptions
  testFeedback
  testCollections
  testPlots
  testDocuments
  testImages
  testLexer
  testMarkdown
  testAlignment
  testGallery
  testEditors
  testForms
  testControls
  testCharts
  testSubscriptions
  testDashboard
  IO.println "Library, dashboard, and gallery tests passed."
