namespace Moonglow

structure Size where
  width : Nat
  height : Nat
  deriving BEq, DecidableEq, Repr, Inhabited

structure Rect extends Size where
  x : Nat := 0
  y : Nat := 0
  deriving BEq, Repr, Inhabited

inductive Axis where
  | horizontal | vertical
  deriving BEq

def Size.extent (s : Size) : Axis → Nat
  | .horizontal => s.width
  | .vertical => s.height

def Rect.inset (r : Rect) (n : Nat) : Rect :=
  { x := r.x + min n r.width, y := r.y + min n r.height
    width := r.width - 2*n, height := r.height - 2*n }

def Rect.center (r : Rect) (s : Size) : Rect :=
  { x := r.x + (r.width - s.width) / 2, y := r.y + (r.height - s.height) / 2
    width := min r.width s.width, height := min r.height s.height }

/-- Split from the left or top. An oversized request consumes the whole rectangle. -/
def Rect.split (r : Rect) (axis : Axis) (n : Nat) : Rect × Rect :=
  match axis with
  | .horizontal =>
    ({ r with width := min n r.width },
     { r with x := r.x + min n r.width, width := r.width - n })
  | .vertical =>
    ({ r with height := min n r.height },
     { r with y := r.y + min n r.height, height := r.height - n })

theorem Rect.split_extent (r : Rect) (a : Axis) (n : Nat) :
    (r.split a n).1.extent a + (r.split a n).2.extent a = r.extent a := by
  cases a <;> simp [split, Size.extent] <;> omega

theorem Rect.split_adjacent (r : Rect) (a : Axis) (n : Nat) :
    let (l, h) := r.split a n
    match a with
    | .horizontal => l.x + l.width = h.x
    | .vertical => l.y + l.height = h.y := by
  cases a <;> rfl

inductive Constraint where
  | fixed (cells : Nat)
  | fill (weight : Nat := 1)
  deriving Repr, BEq

/-- Reserve fixed space first. Divide the remainder by remaining weight so
rounding never strands the final cell. Overflow clips in source order. -/
def layout (area : Rect) (axis : Axis) (sizes : List Constraint) : Array Rect := Id.run do
  let mut weight := 0
  let mut free := area.extent axis
  for size in sizes do
    match size with
    | .fixed n => free := free - n
    | .fill w => weight := weight + w
  let mut rest := area
  let mut result := #[]
  for size in sizes do
    let mut len := 0
    match size with
    | .fixed n => len := n
    | .fill w =>
      len := free * w / weight
      free := free - len
      weight := weight - w
    let (part, remaining) := rest.split axis len
    result := result.push part
    rest := remaining
  return result

end Moonglow
