import Tui.Layout

namespace Tui

inductive Color where
  | black | red | green | yellow | blue | magenta | cyan | white
  | rgb (r g b : UInt8)
  deriving BEq, DecidableEq, Repr

structure Style where
  fg : Option Color := none
  bg : Option Color := none
  bold : Option Bool := none
  italic : Option Bool := none
  reverse : Option Bool := none
  deriving BEq, DecidableEq, Repr, Inhabited

/-- An explicit false turns off an inherited attribute. -/
def Style.merge (base patch : Style) : Style :=
  { fg := patch.fg.or base.fg, bg := patch.bg.or base.bg
    bold := patch.bold.or base.bold, italic := patch.italic.or base.italic
    reverse := patch.reverse.or base.reverse }

private theorem or_assoc (a b c : Option α) : (a.or b).or c = a.or (b.or c) := by
  cases a <;> rfl

theorem Style.merge_assoc (a b c : Style) :
    (a.merge b).merge c = a.merge (b.merge c) := by
  simp [merge, or_assoc]

structure Cell where
  /-- Empty only for the trailing column of a double-width glyph. -/
  symbol : String := " "
  style : Style := {}
  deriving BEq, DecidableEq, Repr, Inhabited

structure Buffer where
  size : Size
  cells : Array Cell
  deriving BEq, Repr, Inhabited

def Buffer.blank (s : Size) : Buffer :=
  ⟨s, Array.replicate (s.width * s.height) {}⟩

/-- Common terminal widths. Ambiguous characters use one column. -/
def charWidth (c : Char) : Nat :=
  let n := c.toNat
  if n < 32 || (127 <= n && n < 160) || (0x300 <= n && n <= 0x36f) ||
      (0xfe00 <= n && n <= 0xfe0f) then 0
  else if (0x1100 <= n && n <= 0x115f) || (0x2e80 <= n && n <= 0xa4cf) ||
      (0xac00 <= n && n <= 0xd7a3) || (0xf900 <= n && n <= 0xfaff) ||
      (0xff01 <= n && n <= 0xff60) || (0x1f300 <= n && n <= 0x1faff) ||
      (0x20000 <= n && n <= 0x3fffd) then 2
  else 1

/-- Common terminal clusters, including accents, paired regional indicators,
emoji modifiers and joiner sequences. Controls always form their own group. -/
def glyphs (s : String) : Array (String × Nat) := Id.run do
  let mut result := #[]
  let mut group := ""
  let mut width := 0
  let mut join := false
  let mut regional := false
  for c in s do
    let n := c.toNat
    let control := n < 32 || (127 <= n && n < 160)
    let flag := 0x1f1e6 <= n && n <= 0x1f1ff
    let extend := charWidth c == 0 || n == 0x200d || (0x1f3fb <= n && n <= 0x1f3ff) ||
      (0x1ab0 <= n && n <= 0x1aff) || (0x20d0 <= n && n <= 0x20ff)
    if control || !(extend || join || (regional && flag)) then
      if !group.isEmpty then result := result.push (group,width)
      group := ""
      width := 0
    if control then
      result := result.push (String.singleton c, 0)
    else
      group := group.push c
      if !extend then width := max width (charWidth c)
      if (flag && regional) || (width > 0 && (n == 0xfe0f || n == 0x20e3)) then width := 2
    join := n == 0x200d && width > 0
    regional := flag && !regional
  if !group.isEmpty then result := result.push (group,width)
  return result

def textWidth (s : String) : Nat :=
  if s.length == s.utf8ByteSize then s.foldl (fun w c => w + charWidth c) 0
  else (glyphs s).foldl (fun w g => w+g.2) 0

def fitText (s : String) (width : Nat) (ellipsis := false) : String := Id.run do
  if width == 0 then return ""
  if textWidth s <= width then return s
  let mut left := if ellipsis then width-1 else width
  let mut out := ""
  for (g,w) in glyphs s do
    if w > left then break
    out := out ++ g
    left := left-w
  return if ellipsis then out ++ "…" else out

/-- Clear the other half when painting over part of a wide glyph. -/
private def eraseHalf (cells : Array Cell) (i : Nat) : Array Cell := Id.run do
  if cells[i]!.symbol.isEmpty then
    return cells.setIfInBounds (i-1) {}
  if let some next := cells[i+1]? then
    if next.symbol.isEmpty then return cells.setIfInBounds (i+1) {}
  return cells

/-- Draw a single line, clipping whole glyphs. Drop terminal controls even
when the source is untrusted text. -/
def Buffer.write (b : Buffer) (area : Rect) (s : String) (style : Style := {}) : Buffer := Id.run do
  if area.height == 0 || area.y >= b.size.height then return b
  let endX := min b.size.width (area.x + area.width)
  let mut x := area.x
  let mut cells := b.cells
  for (symbol,w) in glyphs s do
    if w == 0 then continue
    if x + w > endX then break
    let i := area.y * b.size.width + x
    cells := eraseHalf cells i
    if w == 2 then
      cells := eraseHalf cells (i+1)
      cells := cells.setIfInBounds (i+1) ⟨"", style⟩
    cells := cells.setIfInBounds i ⟨symbol, style⟩
    x := x + w
  return { b with cells }

structure Change where
  index : Nat
  cell : Cell
  deriving BEq, Repr

private def changes (before after : Array Cell) (n : Nat) (h : n ≤ after.size) : Array Change :=
  n.fold (fun i hi acc =>
    let cell := after[i]'(Nat.lt_of_lt_of_le hi h)
    if before[i]? = some cell then acc else acc.push ⟨i, cell⟩) #[]

/-- A different-sized or missing predecessor requires a full repaint. -/
def Buffer.diff (old : Option Buffer) (next : Buffer) : Array Change :=
  let before := match old with
    | some b => if b.size = next.size then b.cells else #[]
    | none => #[]
  changes before next.cells next.cells.size (Nat.le_refl _)

def replay (cells : Array Cell) (patch : Array Change) : Array Cell :=
  patch.foldl (fun acc c => acc.setIfInBounds c.index c.cell) cells

private theorem replay_size (cells : Array Cell) (patch : Array Change) :
    (replay cells patch).size = cells.size := by
  rcases patch with ⟨xs⟩
  simp only [replay, List.foldl_toArray']
  induction xs generalizing cells with
  | nil => rfl
  | cons c xs ih =>
    rw [List.foldl_cons]
    exact (ih _).trans Array.size_setIfInBounds

-- After scanning n cells, the prefix agrees with the destination and
-- the unvisited suffix still agrees with the source.
private theorem replay_prefix (a b : Array Cell) (hs : a.size = b.size)
    (n : Nat) (h : n ≤ b.size) (i : Nat) :
    (replay a (changes a b n h))[i]? = if i < n then b[i]? else a[i]? := by
  induction n with
  | zero => simp [changes, replay]
  | succ n ih =>
    have hn : n < b.size := h
    have step : changes a b (n+1) h =
        if a[n]? = some b[n] then changes a b n (Nat.le_of_lt hn)
        else (changes a b n (Nat.le_of_lt hn)).push ⟨n, b[n]⟩ := by
      unfold changes
      rw [Nat.fold_succ]
    rw [step]
    split
    · next he =>
        rw [ih (Nat.le_of_lt hn)]
        by_cases e : i = n
        · subst i; simp [he, Array.getElem?_eq_getElem hn]
        · simp [show (i < n+1) ↔ (i < n) by omega]
    · unfold replay
      rw [Array.foldl_push, Array.getElem?_setIfInBounds]
      by_cases e : i = n
      · subst i
        have sz := replay_size a (changes a b n (Nat.le_of_lt hn))
        unfold replay at sz
        simp [sz, hs, hn]
      · simp [Ne.symm e, show (i < n+1) ↔ (i < n) by omega]
        exact ih (Nat.le_of_lt hn)

theorem Buffer.replay_diff (old next : Buffer) (size : old.size = next.size)
    (len : old.cells.size = next.cells.size) :
    replay old.cells (Buffer.diff (some old) next) = next.cells := by
  apply Array.ext_getElem?
  intro i
  simp only [diff, size, ite_true]
  rw [replay_prefix _ _ len]
  split
  · rfl
  · next h => rw [Array.getElem?_eq_none (by omega), Array.getElem?_eq_none (by omega)]

end Tui
