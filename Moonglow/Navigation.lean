import Moonglow.ListView

namespace Moonglow

def paragraph (s : String) (align := Align.left) : Widget Msg :=
  responsive fun _ => text s align .wrap

/-- Advance the frame number from a timer subscription. -/
def spinner (tick : Nat) : Widget Msg :=
  let frames := #["⠋","⠙","⠹","⠸","⠼","⠴","⠦","⠧","⠇","⠏"]
  text frames[tick % frames.size]!

inductive TreeNode where
  | node (id : Lean.Name) (label : String) (children : List TreeNode)

structure TreeView.State where
  expanded : List Lean.Name := []
  list : ListView.State := {}
  deriving BEq, Inhabited

private structure Branch where
  id : Lean.Name
  label : String
  leaf : Bool

private def branches (expanded : List Lean.Name) (indent : String) : TreeNode → List Branch
  | .node id label children =>
    let opened := expanded.contains id
    let glyph := if children.isEmpty then "  " else if opened then "▾ " else "▸ "
    let row := Branch.mk id (indent ++ glyph ++ label) children.isEmpty
    row :: (if opened then children.flatMap (branches expanded (indent ++ "  ")) else [])

def tree (roots : List TreeNode) (change : TreeView.State → Msg) (activate : Lean.Name → Msg) :
    Component TreeView.State Msg :=
  let rows := fun (s : TreeView.State) => (roots.flatMap (branches s.expanded "")).toArray
  let labels := fun (xs : Array Branch) => xs.map (·.label)
  { init := {}
    preferred := ⟨24, max 1 roots.length⟩
    view := fun s size focused =>
      ListView.rows (labels (rows s)) s.list size focused
    update := fun s size e => Id.run do
      let visible := rows s
      let list := s.list.fit visible.size size.height
      match e with
      | .key .enter | .key (.char ' ') | .key .left | .key .right =>
        let some node := visible[list.selected]? | return .consume
        if node.leaf then
          if e == .key .left || e == .key .right then return .consume
          return .emit (activate node.id)
        let opened := s.expanded.contains node.id
        if (opened && e == .key .right) || (!opened && e == .key .left) then return .consume
        let expanded := if opened then s.expanded.erase node.id else node.id :: s.expanded
        return .emit (change { expanded, list })
      | _ =>
        match ListView.move list visible.size size.height e with
        | .emit next => return .emit (change { s with list := next })
        | .pass => return .pass
        | .consume => return .consume }

structure Palette.State where
  query : String := ""
  list : ListView.State := {}
  deriving BEq, Inhabited

def commandPalette (commands : Array (String × Msg)) (change : Palette.State → Msg) :
    Component Palette.State Msg :=
  let results := fun (s : Palette.State) =>
    commands.filter fun (label, _) => s.query.toLower.toList.isSublist label.toLower.toList
  let prompt := fun (s : Palette.State) (width : Nat) => Id.run do
    let mut value := ""
    let mut used := 3
    for (g,w) in (glyphs s.query).reverse do
      used := used + w
      if used > width then break
      value := g ++ value
    return "> " ++ value
  { init := {}
    preferred := ⟨40, min 10 (commands.size+1)⟩
    cursor := fun s size => some (textWidth (prompt s size.width), 0)
    view := fun s size focused =>
      let found := results s
      let body := if found.isEmpty then text "No matches" else
        ListView.rows (found.map Prod.fst) s.list { size with height := size.height-1 } focused
      vbox [(text (prompt s size.width)).foreground .cyan, body.fill]
    update := fun s size event => Id.run do
      let edit := fun q => Reply.emit (change { query := q })
      let found := results s
      let height := size.height-1
      let list := s.list.fit found.size height
      match event with
      | .key (.char c) => return edit (s.query.push c)
      | .paste value => return edit (s.query ++ value.replace "\n" " ")
      | .key .backspace =>
        let n := ((glyphs s.query).back?.map (·.1.length)).getD 0
        return edit (s.query.dropEnd n).toString
      | .key .enter =>
        let some (_, msg) := found[list.selected]? | return .consume
        return .emit msg
      | .click _ 0 => return .consume
      | _ =>
        let event := match event with
          | .click x y => Event.click x (y-1)
          | e => e
        match ListView.move list found.size height event with
        | .emit next => return .emit (change { s with list := next })
        | .pass => return .pass
        | .consume => return .consume }

end Moonglow
