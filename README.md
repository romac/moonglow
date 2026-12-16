# Tui

A compositional terminal UI library for Lean 4.36. A pure view describes the whole screen. The runtime compares styled cells with the previous frame and writes only the changes.

## Run the counter

You need Lean and Lake, a C compiler, and a POSIX terminal with ANSI escape support.

```sh
lake build
lake exe counter
```

Use `+` or `-`, the up and down arrows, or click a button. Tab and Shift-Tab move focus. Enter or Space activates the focused button. Press `q`, Escape, or Ctrl-C to quit.

## Write an app

For a sibling Lake project, add `require tui from "../tui"` to its `lakefile.lean`. Build the executable with Lake so it links the native terminal bridge.

```lean
import Tui
open Tui

def app : App Nat Unit where
  init := (0, .none)
  update n _ := (n, .quit)
  view n := (text s!"Hello {n}").border.center
  onEvent _ := some ()

def main : IO Unit := app.run
```

[Counter.lean](Counter.lean) shows a model that changes, typed button messages, and keyboard shortcuts.

- `view` builds a `Widget Msg`. Combine `text` and `button` with `hbox` and `vbox`. Children use their natural size along the stack axis unless you call `.fixed n` or `.fill weight`. Fixed sizes take priority. Flexible children share the remaining space by weight.
- `update` returns a new model and a command. Use `.none`, `.quit`, or `.perform action` to run an `IO Msg` task in the background. Its result goes back to `update`. Unhandled IO errors end the session. Cancellation on exit is cooperative.
- `onEvent` maps unconsumed input and resize events to messages. Focus follows visible button order. Coordinates are zero-based.
- For custom widgets, supply a preferred size and a drawing function. Use `Rect.split` or `layout` to allocate space and `Buffer.write` to paint clipped single-line text.

## Test without a terminal

`app.start size`, `app.dispatch session event`, and `app.send session msg` return a session and a command without executing effects. Import `Tui.Test` for `Tui.Test.lines session.frame`. See [Tests.lean](Tests.lean) for examples.

```sh
lake build
lake test
python3 tests/terminal.py
```

The optional Python standard-library test runs the built executables in a pseudo-terminal. It checks input, asynchronous results, incremental output, resize, and cleanup.

Lean proves that rectangle splits conserve space and meet at a shared edge, style merging is associative, and replaying a diff reconstructs the destination cells for buffers with equal dimensions and cell counts. The ANSI encoder and terminal behavior are covered by tests.

## Current limits

The backend uses a single full-screen POSIX session. It assumes an ANSI terminal with mouse, focus, and bracketed-paste reporting. Text clips without wrapping. Width measurement handles common wide characters and combining accents, with incomplete support for grapheme clusters and emoji sequences.
