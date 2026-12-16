import Tui.Layout

namespace Tui

inductive Key where
  | char (c : Char)
  | enter | tab | backTab | escape | backspace
  | up | down | left | right
  | home | end | pageUp | pageDown
  deriving BEq, Repr

inductive Event where
  | key (k : Key)
  | resize (size : Size)
  | click (x y : Nat)
  | wheel (up : Bool)
  | paste (s : String)
  | focus (active : Bool)
  deriving BEq, Repr

end Tui
