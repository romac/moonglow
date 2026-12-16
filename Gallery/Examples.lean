import Moonglow

namespace Gallery
open Moonglow

structure Model where
  page : ListView.State := {}
  list : ListView.State := {}
  tree : TreeView.State := {}
  palette : Palette.State := {}
  scroll : Scroll := {}
  source : Scroll := {}
  divider : Nat := 14
  tick : Nat := 0
  checked : Bool := false
  live : Bool := true
  mode : Nat := 0
  choice : Select.State := {}
  multi : MultiSelect.State := {}
  volume : Nat := 50
  count : TextInput.State := {}
  editor : TextInput.State := {}
  notes : TextInput.State := {}
  dialog : Bool := false
  table : Table.State := {}
  tab : Nat := 0
  notice : Toast := { message := "", remaining := 0 }
  actions : Menu.State := {}
  depth : Nat := 2
  index : Nat := 0
  expanded : Option Nat := some 0
  files : Option FilePicker := none
  loading : Bool := false
  kitty : Bool := false
  nativeSize : Bool := false
  imageOffset : Scroll := {}
  query : TextInput.State := {}
  note : String := ""

inductive Msg where
  | page (s : ListView.State)
  | list (s : ListView.State)
  | tree (s : TreeView.State)
  | palette (s : Palette.State)
  | scroll (s : Scroll)
  | source (s : Scroll)
  | resize (n : Nat)
  | note (s : String)
  | checked (value : Bool)
  | live (value : Bool)
  | mode (i : Nat)
  | choice (s : Select.State)
  | multi (s : MultiSelect.State)
  | volume (value : Nat)
  | count (s : TextInput.State)
  | editor (s : TextInput.State)
  | notes (s : TextInput.State)
  | dialog (visible : Bool)
  | table (s : Table.State)
  | tab (index : Nat)
  | notify
  | actions (s : Menu.State)
  | depth (i : Nat)
  | index (i : Nat)
  | expand (i : Option Nat)
  | browse (path : System.FilePath)
  | files (s : FilePicker)
  | failed (reason : String)
  | kitty (active : Bool)
  | nativeSize (active : Bool)
  | imageOffset (s : Scroll)
  | filter (query : TextInput.State)
  | tick | quit

abbrev View := Widget Msg

structure Example where
  name : String
  build : Model → View
  source : String

/-- Keep each compiled preview and its exact source in the same value.
No source files need to be installed alongside the gallery executable. -/
macro "showcase " label:str body:term : term => do
  let some code := body.raw.getSubstring? false false
    | Lean.Macro.throwError "Expected example source"
  `(Example.mk $label $body $(Lean.quote code.toString))

def examples : Array Example := #[
  showcase "List" (fun m =>
    let items := (Array.range 24).map fun i =>
      s!"Run {i+1}"
    let choose := fun i => Msg.note s!"Opened run {i+1}"
    (listView items Msg.list choose).widget `runs m.list),
  showcase "Tree" (fun m =>
    let nodes := [
      TreeNode.node `src "Source" [
        .node `app "App.lean" [],
        .node `widget "Widget.lean" []],
      .node `tests "Tests.lean" []]
    let choose := fun id => Msg.note (toString id)
    (tree nodes Msg.tree choose).widget `files m.tree),
  showcase "Palette" (fun m =>
    let commands := #[
      ("Save file", Msg.note "Saved"),
      ("Run tests", Msg.note "Tests requested"),
      ("Open folder", Msg.note "Folder selected")]
    (commandPalette commands Msg.palette).widget `commands m.palette),
  showcase "Split pane" (fun m =>
    splitPane `split .horizontal m.divider Msg.resize
      (text "Left").center
      (text "Right").center),
  showcase "Scrolling" (fun m =>
    let rows := (List.range 40).map fun i =>
      text s!"Line {i+1}    ABCDEFGHIJKLMNOPQRSTUVWXYZ    0123456789"
    responsive fun size =>
      hbox [
        (scrollView `scroll m.scroll Msg.scroll (vbox rows)).fill,
        (scrollbar .vertical rows.length size.height m.scroll.y).fixed 1]),
  showcase "Dialog" (fun m =>
    let base := (button "Open dialog" (.dialog true)).center
    let close := button "Close" (.dialog false)
    if m.dialog then
      modal base (close.padding 1 |>.panel "Modal") (.dialog false)
    else base),
  showcase "Overlay" (fun _ =>
    overlay (grid 2 [(text "A").border, (text "B").border])
      ((text "Foreground").padding 1 |>.border)),
  showcase "Typography" (fun _ =>
    vbox [
      richText [("Hello ", { bold := some true }),
                ("Lean", { fg := some .cyan })],
      text "Zürich 🇨🇭  ·  Developer 👩🏽‍💻" .right .ellipsis,
      (paragraph "Words wrap to the available width. Resize the terminal to try it." .center).fill]),
  showcase "Progress" (fun m =>
    vbox [
      hbox [spinner m.tick, text "  Processing"],
      progressBar (m.tick % 101) 100,
      gauge 7 10 .green,
      badge "Ready" .cyan]),
  showcase "Table" (fun _ =>
    table [("Name", .fixed 10), ("Load", .fill 1)]
      #[[text "CPU", gauge 3 5],
        [text "GPU", gauge 4 5 .yellow]]),
  showcase "Events" (fun m =>
    let events := #[LogEntry.mk "11:00" "INFO" "Started",
      ⟨"11:01", "WARN", "Retrying connection to the worker"⟩,
      ⟨"11:02", "INFO", "Done"⟩]
    vbox [(textInput Msg.filter).widget `filter m.query,
      (logView events 0 m.query.value).fill]),
  showcase "Layout" (fun _ =>
    vbox [
      tabs ["Build", "Test", "Run"] 1,
      (grid 2 (["A","B","C","D"].map fun s =>
        (text s).center.border)).fill,
      statusBar [("?", "Help"), ("q", "Quit")]]),
  showcase "Canvas" (fun _ =>
    canvas fun c =>
      let x := c.width-1
      let y := c.height-1
      (c.line 0 0 x y .cyan).line 0 y x 0 .yellow),
  showcase "Line chart" (fun _ =>
    let xs := (Array.range 120).map fun i =>
      Float.ofNat i / 12
    lineChart [
      ⟨"sin", xs.map Float.sin, .cyan⟩,
      ⟨"cos", xs.map Float.cos, .yellow⟩]
      { xLabel := "sample", reference := some 0, ticks := 5, grid := true,
        bands := [(-0.8, -0.3, .blue)] }),
  showcase "Distributions" (fun _ =>
    let xs := #[1.0, 2, 2, 3, 3, 3, 4, 5]
    vbox [sparkline xs, (histogram xs 5).fill]),
  showcase "Heatmap" (fun _ =>
    heatmap #[#[1,2,3,5], #[3,4,6,7], #[1,3,7,9]]),
  showcase "Editors" (fun m =>
    vbox [
      ((textInput Msg.editor).widget `title m.editor).panel "Title",
      (((textArea Msg.notes).widget `notes m.notes).panel "Notes").fill]),
  showcase "Options" (fun m =>
    let modes := #["CPU", "GPU", "Automatic"]
    vbox [
      (checkbox "Save logs" Msg.checked).widget `logs m.checked,
      (switch "Live updates" Msg.live).widget `live m.live,
      (radioGroup modes Msg.mode).widget `mode m.mode]),
  showcase "Choices" (fun m =>
    let colors := #["Cyan", "Blue", "Orange"]
    let metrics := #["Loss", "Throughput", "Memory"]
    vbox [
      select `color colors m.choice Msg.choice,
      (multiSelect metrics Msg.multi).widget `metrics m.multi]),
  showcase "Theme" (fun m =>
    let colors : Theme := {
      normal := { fg := some .white }
      focused := { fg := some .cyan }
      selected := { fg := some .yellow }
      disabled := { fg := some (.rgb 120 127 138) } }
    (vbox [
      (checkbox "Enable" Msg.checked).widget `enable m.checked,
      (button "Run" (.note "Running")).disabled (!m.checked),
      (text "Chosen").selected]).themed colors),
  showcase "Flow" (fun _ =>
    vbox [
      hbox [text "Tools", spacer 1, text "4"],
      separator .horizontal,
      (wrap (["Open","Save","Undo","Redo"].map fun s =>
        button s (.note s)) 2).fill]),
  showcase "Grid spans" (fun _ =>
    (trackGrid [.fixed 7, .fill 1] [.fixed 1, .fill 1] [
      { row := 0, col := 0, cols := 2, child := text "Two columns" },
      { row := 1, col := 0, child := text "One" },
      { row := 1, col := 1, child := text "Two" }] 1).panel
      "Tracks" .cyan { border := .rounded, align := .center, footer := "1 + 2" }),
  showcase "Data table" (fun m =>
    let cols : Array Column := #[
      { title := "Run", width := .fixed 12 },
      { title := "Loss", align := .right }]
    let rows := #[#["Cedar","2.81"],#["Oak","2.43"],#["Pine","3.12"]]
    (dataTable cols rows Msg.table).widget `table m.table),
  showcase "Tabs" (fun m =>
    let pages := #["Overview","Metrics","Logs","Hardware","Configuration"]
    vbox [
      (tabBar pages Msg.tab).widget `tabs m.tab,
      (text pages[m.tab]!).center.fill]),
  showcase "Feedback" (fun m =>
    let base := vbox [
      alert .info "Select an action",
      tooltip "Show a temporary notice"
        (button "Save" .notify (some `save)),
      button "Cancel" (.note "Cancelled") (some `cancel),
      keyHints fun id =>
        if id == some `save then [("Enter","save")]
        else [("Tab","change focus")]]
    toast m.notice base),
  showcase "Metadata" (fun m =>
    vbox [
      keyValue [("Name","Cedar"), ("Status","Loading")],
      (skeleton m.tick).fill]),
  showcase "Menu" (fun m =>
    let actions := [MenuItem.group "Runs" [
      .action "Resume" (Msg.note "Resumed"),
      .action "Stop" (.note "Stopped")],
      .action "Help" (.note "Select Runs to see commands")]
    (menu actions Msg.actions).widget `actions m.actions),
  showcase "Breadcrumbs" (fun m =>
    let path := ["Runs", "Experiment 1", "Logs"]
    vbox [breadcrumbs (path.take (m.depth+1)) Msg.depth,
      button "Show full path" (.depth 2)]),
  showcase "Paginator" (fun m =>
    vbox [text s!"Run {m.index+1}",
      paginator m.index 5 Msg.index]),
  showcase "Accordion" (fun m =>
    accordion [("Run", text "Step 249"),
      ("Metrics", text "Loss 0.48")] m.expanded Msg.expand),
  showcase "Files" (fun m =>
    if m.loading then
      interactive ⟨12,1⟩ (some `files)
        (fun _ _ => .pass) (fun _ _ => text "Loading…")
    else match m.files with
    | none => button "Browse current directory" (.browse ".") (some `files)
    | some files => filePicker `files files Msg.files Msg.browse
        (fun path => .note path.toString)),
  showcase "Shapes" (fun _ =>
    canvas fun c =>
      let c := c.rect 1 1 12 10 .cyan
      let c := c.circle 22 6 5 .green true
      c.polygon #[(32,11),(39,1),(46,11)] .magenta true),
  showcase "Bar chart" (fun _ =>
    barChart [("Train", 90), ("Test", 12), ("Validation", 24)]),
  showcase "Scatter plot" (fun _ =>
    scatterPlot #[(0,1),(1,3),(2,4),(2,2),(3,5),(4,4),(5,7)]),
  showcase "Box plot" (fun _ =>
    boxPlot #[1, 3, 4, 5, 5, 6, 9]),
  showcase "Markdown" (fun _ =>
    markdown "# Run report\n- **Loss *improved***\n- [Run report](runs/42) and `eval`\n```lean\ndef steps := 42\n```"),
  showcase "Code" (fun _ =>
    codeBlock "/- Run settings\n   /- draft -/\n-/\ndef steps := 42\ndef name := \"demo\""),
  showcase "Diff" (fun _ =>
    let edits := alignLines "train\nsteps 10" "train\nsteps 20\nsave"
    vbox [diffView edits, separator, diffView edits .sideBySide]),
  showcase "Image" (fun m =>
    let pixels := (Array.range (64*32)).map fun i =>
      ((i%64*4).toUInt8, (i/64*8).toUInt8, 180)
    let mode := if m.kitty then Graphics.auto else .blocks
    let pic := image ⟨64,32,pixels⟩ mode
    let visible := if m.nativeSize then
      scrollView `pixels m.imageOffset Msg.imageOffset pic
      else pic
    vbox [(checkbox "Kitty graphics" Msg.kitty).widget `graphics m.kitty,
      (checkbox "Scroll at native size" Msg.nativeSize).widget `nativeSize m.nativeSize,
      visible.fill]),
  showcase "Form" (fun m =>
    let n := m.count.value.toNat?.getD 0
    let valid := if n > 0 then
        Except.ok (Msg.note s!"Queued {n} runs at {m.volume}%")
      else .error "Enter 1–99 runs"
    form [
      text "Runs",
      (numberInput 99 Msg.count).widget `count m.count,
      text s!"Volume {m.volume}%",
      (slider 100 Msg.volume).widget `volume m.volume
    ] valid "Queue")
]

end Gallery
