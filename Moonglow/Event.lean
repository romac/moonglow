import Moonglow.Layout

namespace Moonglow

inductive Key where
  | char (c : Char)
  | enter | tab | backTab | escape | backspace
  | up | down | left | right
  | home | end | pageUp | pageDown
  | shiftLeft | shiftRight | delete
  deriving BEq, Repr

inductive Event where
  | key (k : Key)
  | resize (size : Size)
  | click (x y : Nat)
  | drag (x y : Nat)
  | release
  | wheel (up : Bool)
  | paste (s : String)
  | focus (active : Bool)
  deriving BEq, Repr

end Moonglow
