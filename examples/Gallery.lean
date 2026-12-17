import Gallery.Examples

namespace Gallery
open Moonglow

def update (m : Model) : Msg → Model × Cmd Msg
  | .page page => ({ m with page, source := {}, note := "" }, .none)
  | .list list => ({ m with list }, .none)
  | .tree tree => ({ m with tree }, .none)
  | .palette palette => ({ m with palette }, .none)
  | .scroll scroll => ({ m with scroll }, .none)
  | .source source => ({ m with source }, .none)
  | .resize divider => ({ m with divider }, .none)
  | .note note => ({ m with note }, .none)
  | .checked checked => ({ m with checked }, .none)
  | .live live => ({ m with live }, .none)
  | .mode mode => ({ m with mode }, .none)
  | .choice choice => ({ m with choice }, .none)
  | .multi multi => ({ m with multi }, .none)
  | .volume volume => ({ m with volume, note := "" }, .none)
  | .count count => ({ m with count, note := "" }, .none)
  | .editor editor => ({ m with editor }, .none)
  | .notes notes => ({ m with notes }, .none)
  | .dialog dialog => ({ m with dialog }, .none)
  | .table table => ({ m with table }, .none)
  | .tab tab => ({ m with tab }, .none)
  | .notify => ({ m with notice := { message := "Saved", level := .success, remaining := 1800 } }, .none)
  | .actions actions => ({ m with actions }, .none)
  | .depth depth => ({ m with depth }, .none)
  | .index index => ({ m with index }, .none)
  | .expand expanded => ({ m with expanded }, .none)
  | .browse path => ({ m with loading := true, note := "" }, .perform do
      try return .files (← FilePicker.read path)
      catch e => return .failed e.toString)
  | .files files => ({ m with files := some files, loading := false }, .none)
  | .failed reason => ({ m with loading := false, note := reason }, .none)
  | .nativeSize nativeSize => ({ m with nativeSize }, .none)
  | .imageOffset imageOffset => ({ m with imageOffset }, .none)
  | .kitty kitty => ({ m with kitty }, .none)
  | .filter query => ({ m with query }, .none)
  | .tick => ({ m with tick := m.tick+1, notice := m.notice.advance 100 }, .none)
  | .quit => (m, .quit)

private def hint (name : String) : String :=
  match name with
  | "List" => "↑↓ select   Enter open"
  | "Tree" => "→ expand   ← collapse   Enter open"
  | "Palette" => "Type to filter   Enter choose"
  | "Split pane" => "←→ resize or drag divider"
  | "Scrolling" => "Arrow keys or wheel to scroll"
  | "Options" => "Space toggles   ↑↓ choose a mode"
  | "Choices" => "Enter opens or accepts   Space toggles"
  | "Data table" => "Arrows select   Enter sort   +/- width"
  | "Tabs" => "Click or use ← →"
  | "Menu" => "→ open   ← back   Enter select"
  | "Files" => "Enter browse or show selected path"
  | "Image" => "Space toggles options   Tab and arrows pan"
  | "Events" => "Tab to filter by time, severity or message"
  | "Form" => "Type a count   ←→ adjust   Enter submit"
  | "Editors" => "Tab to edit   Shift+←/→ select"
  | "Dialog" => "Enter open   Esc dismiss"
  | _ => "Tab to scroll source"

-- Highlight the panel containing the focused target, including the source
-- scroller, which has no selected row of its own.
private def panel (child : View) (label : String) (color : Color) : View :=
  let box := child.panel label color
  { box with draw := fun r style f =>
    let out := box.draw r style f
    if r.width < 6 || r.height < 2 || f.focus < f.targets.size || f.focus >= out.targets.size then out
    else
      let title := { r with x := r.x+2, width := r.width-4 }
      let active := { style with fg := some color, reverse := some true, bold := some true }
      { out with buffer := out.buffer.write title s!" {label} " active } }

def view (m : Model) : View := responsive fun size =>
  let names := examples.map (·.name)
  let i := m.page.selected
  let ⟨name, build, source⟩ := examples.getD i ⟨"", fun _ => text "", ""⟩
  let menu := (listView names Msg.page (fun _ => .note "Tab to interact")).widget `menu m.page
  let menu := if m.dialog then (text "").panel "Examples" else panel menu "Examples" .cyan
  let preview := if m.dialog then (build m).panel name else panel (build m) name .green
  let code := if m.dialog then text source else scrollView `code m.source Msg.source (text source)
  let code := panel code "Lean" .yellow
  let content := if size.width >= 100 then hbox [preview.fill, code.fill]
    else vbox [preview.fill, code.fill]
  let note := if m.note.isEmpty then hint name else m.note
  let header := hbox [badge "Moonglow" .cyan, (text "  Widget gallery").bold.fill,
    text s!"{i+1} / {names.size} "]
  let layout := if size.width < 54 then vbox [menu.fixed 4, content.fill]
    else hbox [menu.fixed 19, content.fill]
  vbox [header, layout.fill,
    (text (" " ++ note)).foreground .green,
    statusBar [("↑↓", "browse"), ("Tab", "focus"), ("Esc", "quit")]]

def app : App Model Msg where
  init := ({}, .none)
  update := update
  view := view
  subscriptions m :=
    let page := examples[m.page.selected]?.map (·.name)
    if page == some "Progress" || page == some "Metadata" || m.notice.remaining > 0 then
      .every "spin" 100 .tick
    else .none
  onEvent
    | .key .escape | .key (.char 'q') => some .quit
    | _ => none

end Gallery
