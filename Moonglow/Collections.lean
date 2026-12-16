import Moonglow.ListView

namespace Moonglow

def breadcrumbs (path : List String) (visit : Nat → Msg) : Widget Msg :=
  hbox ((path.zipIdx.map fun (label,i) =>
    if i+1 == path.length then (text label).bold else
      interactive ⟨textWidth label,1⟩ none
        (fun _ e => match e with
          | .click .. | .key .enter | .key (.char ' ') => .emit (visit i)
          | _ => .pass)
        (fun _ focused => (text label).styled { fg := some .cyan, reverse := some focused }))
    |>.intersperse (text " / "))

def accordion (items : List (String × Widget Msg)) (current : Option Nat)
    (change : Option Nat → Msg) : Widget Msg :=
  vbox (items.zipIdx.flatMap fun ((label,child),i) =>
    let opened := current == some i
    let toggle := button ((if opened then "− " else "+ ") ++ label)
      (change (if opened then none else some i))
    if opened then [toggle,child] else [toggle])

/-- Page indices are zero-based. Hide unavailable actions from tab traversal. -/
def paginator (page count : Nat) (change : Nat → Msg) : Widget Msg :=
  let i := min page (count-1)
  hbox [ (button "‹" (change (i-1))).disabled (i == 0),
    text s!" {min count (i+1)} / {count} ",
    (button "›" (change (i+1))).disabled (i+1 >= count) ]

inductive MenuItem (Msg : Type) where
  | action (name : String) (msg : Msg)
  | group (name : String) (items : List (MenuItem Msg))

structure Menu.State where
  parents : List ListView.State := []
  list : ListView.State := {}
  deriving Inhabited, BEq

private def Menu.current (roots : List (MenuItem Msg)) (s : State) : List (MenuItem Msg) :=
  s.parents.reverse.foldl (fun (items : List (MenuItem Msg)) p =>
    match items[p.selected]? with
    | some (MenuItem.group _ children) => children
    | _ => []) roots

def menu (roots : List (MenuItem Msg)) (change : Menu.State → Msg) : Component Menu.State Msg where
  init := {}
  preferred := ⟨24, max 1 roots.length⟩
  view s size focused :=
    let labels := (Menu.current roots s).map fun item => match item with
      | .action label _ => label
      | .group label _ => label ++ "  ›"
    ListView.rows labels.toArray s.list size focused
  update s size e := Id.run do
    let items : List (MenuItem Msg) := Menu.current roots s
    let list := s.list.fit items.length size.height
    match e with
    | .key .escape | .key .left | .key .backspace =>
      let parent :: rest := s.parents | return .pass
      return .emit (change ⟨rest,parent⟩)
    | .key .right | .key .enter | .key (.char ' ') | .click .. =>
      let i := match e with
        | .click _ y => list.offset+y
        | _ => list.selected
      match items[i]? with
      | some (MenuItem.action _ msg) => return if e == .key .right then .consume else .emit msg
      | some (MenuItem.group _ children) =>
        if children.isEmpty then return .consume
        return .emit (change ⟨{ list with selected := i } :: s.parents, {}⟩)
      | none => return .consume
    | _ =>
      match ListView.move list items.length size.height e with
      | .pass => return .pass
      | .consume => return .consume
      | .emit next => return .emit (change {s with list := next})

structure FilePicker where
  directory : System.FilePath
  entries : Array (System.FilePath × Bool)
  list : ListView.State := {}

/-- Run in a command. Rendering a file picker performs no filesystem IO. -/
def FilePicker.read (path : System.FilePath) : IO FilePicker := do
  let directory ← IO.FS.realPath path
  let mut entries := #[]
  for child in ← directory.readDir do
    entries := entries.push (child.path, ← child.path.isDir)
  let sorted := entries.qsort fun (a,x) (b,y) =>
    if x == y then a.toString < b.toString else x
  let parent := match directory.parent with
    | some p => #[(p,true)]
    | none => #[]
  return { directory, entries := parent ++ sorted }

def filePicker (id : Lean.Name) (state : FilePicker) (change : FilePicker → Msg)
    (browse choose : System.FilePath → Msg) : Widget Msg :=
  let labels := state.entries.map fun (path,dir) =>
    if state.directory.parent == some path then "../"
    else (path.fileName.getD path.toString) ++ (if dir then "/" else "")
  let activate := fun i => match state.entries[i]? with
    | some (path,true) => browse path
    | some (path,false) => choose path
    | none => change state
  let files := listView labels (fun list => change {state with list}) activate
  vbox [text state.directory.toString .left .ellipsis, (files.widget id state.list).fill]

end Moonglow
