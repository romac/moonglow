import Moonglow

open Moonglow

namespace Counter

inductive Msg where
  | increment | decrement | quit
  deriving BEq, Repr

def update (count : Int) : Msg → Int × Cmd Msg
  | .increment => (count + 1, .none)
  | .decrement => (count - 1, .none)
  | .quit => (count, .quit)

def view (count : Int) : Widget Msg :=
  vbox [
    (text "Counter").bold.center,
    (text (toString count)).foreground .green |>.center,
    text "",
    (hbox [button "−" .decrement, text "  ", button "+" .increment]).center,
    text "",
    (text "−/+ change   q quit").foreground .cyan
  ] |>.padding 1 |>.border |>.center

def app : App Int Msg where
  init := (0, .none)
  update := update
  view := view
  onEvent
    | .key (.char '+') | .key .up => some .increment
    | .key (.char '-') | .key .down => some .decrement
    | .key (.char 'q') | .key .escape => some .quit
    | _ => none

end Counter

def main : IO Unit := Counter.app.run
