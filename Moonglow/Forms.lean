import Moonglow.Editor
import Moonglow.ListView

namespace Moonglow

private def toggle (label off onLabel : String) (change : Bool → Msg) : Component Bool Msg where
  init := false
  preferred := ⟨max (textWidth off) (textWidth onLabel) + 1 + textWidth label, 1⟩
  update checked _ event := match event with
    | .key .enter | .key (.char ' ') | .click .. => .emit (change !checked)
    | _ => .pass
  view checked _ focused :=
    let marker := if checked then onLabel else off
    (text s!"{marker} {label}").styled { reverse := some focused }

def checkbox (label : String) (change : Bool → Msg) := toggle label "[ ]" "[x]" change
def switch (label : String) (change : Bool → Msg) := toggle label "OFF" "ON " change

def radioGroup (labels : Array String) (change : Nat → Msg) : Component Nat Msg where
  init := 0
  preferred := ⟨labels.foldl (fun w l => max w (textWidth l+6)) 0, labels.size⟩
  update selected size event :=
    let list := (ListView.State.mk selected 0).fit labels.size size.height
    match ListView.move list labels.size size.height event with
    | .emit next => .emit (change next.selected)
    | .consume => .consume
    | .pass => .pass
  view selected size focused :=
    let list := (ListView.State.mk selected 0).fit labels.size size.height
    let items := labels.zipIdx.map fun (l,i) => (if list.selected == i then "(*) " else "( ) ") ++ l
    ListView.rows items list size focused

structure MultiSelect.State where
  list : ListView.State := {}
  checked : List Nat := []
  deriving BEq, Inhabited

def multiSelect (labels : Array String) (change : MultiSelect.State → Msg) :
    Component MultiSelect.State Msg where
  init := {}
  preferred := ⟨labels.foldl (fun w l => max w (textWidth l+6)) 0, labels.size⟩
  update s size event := Id.run do
    let list := s.list.fit labels.size size.height
    let toggleAt := fun i =>
      let checked := if s.checked.contains i then s.checked.erase i else i :: s.checked
      change { list := { list with selected := i }, checked }
    match event with
    | .key (.char ' ') | .key .enter =>
      if labels.isEmpty then return .consume
      return .emit (toggleAt list.selected)
    | .click _ y =>
      if list.offset+y >= labels.size then return .consume
      return .emit (toggleAt (list.offset+y))
    | _ =>
      match ListView.move list labels.size size.height event with
      | .emit next => return .emit (change { s with list := next })
      | .consume => return .consume
      | .pass => return .pass
  view s size focused :=
    let items := labels.zipIdx.map fun (l,i) => (if s.checked.contains i then "[x] " else "[ ] ") ++ l
    ListView.rows items s.list size focused

structure Select.State where
  selected : Nat := 0
  menu : Option ListView.State := none
  deriving BEq, Inhabited

/-- The expanded menu occupies layout rows. Escape discards the preview. -/
def select (id : Lean.Name) (labels : Array String) (s : Select.State) (change : Select.State → Msg) :
    Widget Msg :=
  let selected := min s.selected (labels.size-1)
  let label := labels.getD selected "—"
  let width := labels.foldl (fun w l => max w (textWidth l+2)) 3
  match s.menu with
  | none =>
    let openMenu := change { selected, menu := some ⟨selected,0⟩ }
    let handle := fun (_ : Size) (event : Event) => match event with
      | .click .. | .key .enter | .key .down | .key (.char ' ') =>
        if labels.isEmpty then Reply.consume else .emit openMenu
      | _ => .pass
    interactive ⟨width,1⟩ (some id) handle fun _ focused =>
      (text ("▾ " ++ label)).styled { reverse := some focused }
  | some list =>
    let choose := fun i => change { selected := i }
    let menu := listView labels (fun next => change { selected, menu := some next }) choose
    let handle := fun (size : Size) (event : Event) => match event with
      | .key .escape => Reply.emit (choose selected)
      | .click _ y =>
        let i := (list.fit labels.size size.height).offset+y
        if i < labels.size then .emit (choose i) else .consume
      | _ => menu.update list size event
    interactive ⟨width, min 6 (max 1 labels.size)⟩ (some id) handle (menu.view list)

def slider (maximum : Nat) (change : Nat → Msg) : Component Nat Msg where
  init := 0
  preferred := ⟨20,1⟩
  update value size event :=
    let set := fun v => Reply.emit (change (min maximum v))
    match event with
    | .key .left | .wheel false => set (value-1)
    | .key .right | .wheel true => set (value+1)
    | .key .home => set 0
    | .key .end => set maximum
    | .click x _ => set (x*maximum / (size.width-1))
    | _ => .pass
  view value _ focused := gauge value maximum (if focused then .cyan else .white)

/-- Keep the draft editable even when clearing the field or entering the
first digit of a larger number. Validate the range at submission. -/
def numberInput (maximum : Nat) (change : TextInput.State → Msg) : Component TextInput.State Msg :=
  { textInput change with
    update := fun state size event =>
      let step := fun n => Reply.emit (change (.ofString (toString (min maximum n))))
      let n := state.value.toNat?.getD 0
      match event with
      | .key .up => step (n+1)
      | .key .down => step (n-1)
      | _ => match state.edit size event with
        | .emit s =>
          if s.value.isEmpty || (s.value.toNat?.any (· <= maximum)) then .emit (change s) else .consume
        | .consume => .consume
        | .pass => .pass }

/-- Validation lives with the model. Only a valid form creates a submit target. -/
def form (fields : List (Widget Msg)) (validation : Except String Msg) (label := "Submit") : Widget Msg :=
  let submit := match validation with
    | .error reason => (text reason).foreground .red
    | .ok msg => button label msg
  vbox (fields ++ [submit])

end Moonglow
