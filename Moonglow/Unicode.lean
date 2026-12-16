import Moonglow.UnicodeData

namespace Moonglow
namespace Unicode

-- Bits 0–3 index the grapheme class. Bits 4–5 encode Indic conjunct
-- properties, bit 6 marks pictographs and bit 7 marks wide characters.
private def properties (n : Nat) : Nat := Id.run do
  if n < 128 then
    return if n == 13 then 1 else if n == 10 then 2 else if n < 32 || n == 127 then 3 else 0
  let mut low := 0
  let mut high := transitions.size
  while low+1 < high do
    let mid := (low+high)/2
    if transitions[mid]! / 256 <= n then low := mid else high := mid
  return transitions[low]! % 256

private inductive Class where
  | other | cr | lf | control | extend | zwj | regional | prepend | spacing | l | v | t | lv | lvt
  deriving BEq, Inhabited

private def classes : Array Class :=
  #[.other, .cr, .lf, .control, .extend, .zwj, .regional, .prepend, .spacing, .l, .v, .t, .lv, .lvt]

private def width (p : Nat) : Nat :=
  match classes[p%16]! with
  | .cr | .lf | .control | .extend | .zwj | .prepend | .spacing => 0
  | _ => if p >= 128 then 2 else 1

private structure Context where
  prev : Class := .other
  oddRegional : Bool := false
  pictograph : Bool := false
  joined : Bool := false
  consonant : Bool := false
  linked : Bool := false

-- UAX #29 extended grapheme boundaries, GB3 through GB13.
private def continues (s : Context) (c : Class) (indic : Nat) (pic : Bool) : Bool :=
  match s.prev, c with
  | .cr, .lf => true
  | .cr, _ | .lf, _ | .control, _ | _, .cr | _, .lf | _, .control => false
  | .l, .l | .l, .v | .l, .lv | .l, .lvt => true
  | .lv, .v | .lv, .t | .v, .v | .v, .t => true
  | .lvt, .t | .t, .t => true
  | _, .extend | _, .zwj | _, .spacing | .prepend, _ => true
  | _, _ => (s.linked && indic == 1) || (s.joined && pic) || (s.oddRegional && c == .regional)

end Unicode

open Unicode

/-- Width of a single scalar. Use textWidth for complete clusters. -/
def charWidth (c : Char) : Nat := width (properties c.toNat)

/-- Extended grapheme clusters with a terminal width policy. A cluster
occupies the widest base character, with two cells for emoji presentation. -/
def glyphs (s : String) : Array (String × Nat) := Id.run do
  let mut result := #[]
  let mut group := ""
  let mut cells := 0
  let mut state : Context := {}
  for ch in s do
    let n := ch.toNat
    let p := properties n
    let c := classes[p%16]!
    let indic := p / 16 % 4
    let pic := p / 64 % 2 == 1
    if !group.isEmpty && !continues state c indic pic then
      result := result.push (group,cells)
      group := ""
      cells := 0
      state := {}
    group := group.push ch
    cells := max cells (width p)
    if (c == .regional && state.oddRegional) ||
        (cells > 0 && (n == 0xfe0f || n == 0x20e3)) then cells := 2
    state := {
      prev := c
      oddRegional := c == .regional && !state.oddRegional
      joined := c == .zwj && state.pictograph
      pictograph := pic || (c == .extend && state.pictograph)
      consonant := indic == 1 || (indic >= 2 && state.consonant)
      linked := (indic == 2 && state.consonant) || (indic == 3 && state.linked) }
  if !group.isEmpty then result := result.push (group,cells)
  return result

end Moonglow
