<img src="docs/moonglow.png" width="128" height="128" alt="Moonglow logo">

# Moonglow

Build interactive terminal apps in Lean. Compose buttons, editors, tables, and charts into a view of your data. Moonglow handles keyboard and mouse input, tracks focus, and redraws only the cells that change.

![Training dashboard showing loss curves, GPU utilization, and recent events](docs/dashboard.png)

## Build your first app

You'll need Lean 4.36.0 with Lake, a C compiler, and an interactive POSIX terminal with ANSI escape support. Moonglow takes over the full terminal while your app runs.

### 1. Add Moonglow

Create a small executable project with Elan and Lake. If you already have a Lake project, skip this step.

```sh
lake +leanprover/lean4:v4.36.0 new tally exe.lean
cd tally
```

Add Moonglow to the end of `lakefile.lean`. Until [Reservoir](https://reservoir.lean-lang.org/@romac/moonglow) indexes the package, use the Git dependency below.

```lean
require moonglow from git "https://github.com/romac/moonglow.git" @ "main"
```

If your project uses `lakefile.toml`, add this block instead.

```toml
[[require]]
name = "moonglow"
git = "https://github.com/romac/moonglow.git"
rev = "main"
```

Once indexed, you can use `require "romac" / "moonglow"` in Lean or replace `git` and `rev` with `scope = "romac"` in TOML.

### 2. Write a counter

Replace `Main.lean` with the following code. The counter starts at zero. You can increment it with a button or a keyboard shortcut.

```lean
import Moonglow

open Moonglow

inductive Msg where
  | add
  | quit

def app : App Nat Msg where
  init := (0, .none)
  update count
    | .add => (count + 1, .none)
    | .quit => (count, .quit)
  view count :=
    vbox [
      (text s!"Count: {count}").bold,
      button "Add" .add,
      text "+ to add, q to quit"
    ] |>.padding 1 |>.border |>.center
  onEvent
    | .key (.char '+') => some .add
    | .key (.char 'q') => some .quit
    | _ => none

def main : IO Unit := app.run
```

### 3. Run it

```sh
lake update
lake exe tally
```

Press Enter, click **Add**, or press `+`. Each action should increase the count by one. Press `q` to return to your shell.

Use `lake exe` to build and run the app so Lake links the native terminal code. If you get an error about stdin or stdout, run the command directly in a terminal with no pipes or redirection.

## How the pieces fit together

In `App Nat Msg`, the `Nat` is the entire state of the counter. The `Msg` type describes what can happen to it.

- `init` supplies the starting count and the first command (here, `.none`).
- `view` turns the current count into a tree of widgets. Activating **Add** sends `.add`.
- `onEvent` handles input that widgets leave unconsumed. Pressing `+` sends the same `.add` message as the button.
- `update` takes the current count and a message, then returns the next count and a command. With `.none`, Moonglow just redraws the view. With `.quit`, it restores the terminal and exits.

Try adding a reset button. Add `| reset` to `Msg`, handle it with `| .reset => (0, .none)` in `update`, and replace the button line in `view` with the following row.

```lean
      hbox [button "Add" .add, text "  ", button "Reset" .reset],
```

Run `lake exe tally` again. Press Enter to increment the count, then Tab and Enter to reset it. Moonglow moves focus between the buttons for you.

## Find a widget

From a checkout of the Moonglow repository, run `lake exe gallery` to try the widgets alongside their Lean source. Use ↑ and ↓ to choose an example, Tab and Shift-Tab to move between panels, and Escape to close a dialog or quit. At 100 columns or wider, the preview and source appear side by side.

![Widget gallery showing a line chart beside its Lean source](docs/gallery.png)

| What you want to build | Gallery examples | Where to start |
| --- | --- | --- |
| A searchable command menu | Palette, Tree, List | [Navigation](Moonglow/Navigation.lean), [List views](Moonglow/ListView.lean) |
| A settings screen with validation | Editors, Choices, Form | [Text editors](Moonglow/Editor.lean), [Form controls](Moonglow/Forms.lean) |
| A resizable workspace | Split pane, Scrolling, Grid spans | [Panes](Moonglow/Panes.lean), [Grid layouts](Moonglow/Controls.lean) |
| A sortable table or file browser | Data table, Files | [Tables](Moonglow/Data.lean), [Collections](Moonglow/Collections.lean) |
| A confirmation dialog or notification | Dialog, Feedback | [Overlays](Moonglow/Overlay.lean), [Feedback](Moonglow/Feedback.lean) |
| A report or code review tool | Markdown, Code, Diff | [Documents](Moonglow/Documents.lean) |
| A dashboard | Line chart, Heatmap, Bar chart | [Charts](Moonglow/Chart.lean), [Chart and log navigation](Moonglow/Explore.lean) |
| A drawing or image viewer | Canvas, Shapes, Image | [Canvas](Moonglow/Canvas.lean), [Images](Moonglow/Image.lean) |

[Gallery/Examples.lean](examples/Gallery/Examples.lean) contains the views. Pair it with [Gallery.lean](examples/Gallery.lean) to see how the app handles each message.

### Arrange widgets and manage focus

Use `vbox` to stack widgets and `hbox` to place them side by side. For a sidebar that stays 24 columns wide as the terminal grows, use `hbox [sidebar.fixed 24, content.fill]`. Use `.fill` on multiple children to share the remaining space. Text clips by default, so give wrapped text enough vertical space.

When the children depend on your data, use `vstack do` or `hstack do` with Lean's `if` and `for`. Each `emit` adds one widget to the current stack. The stack lays out children in emission order and uses the same sizing rules as `vbox` or `hbox`.

```lean
def results (items : List String) : Widget Msg := vstack do
  if items.isEmpty then emit (text "No results")
  for item in items do
    emit <| hstack do
      emit <| (text "•").fixed 2
      emit (text item).fill
```

For controls like a text field, keep the editing state in your model. For example, give the model a `query : TextInput.State` field, initialize it with `{}`, and add a `filter` message carrying the new state. Render the field with ``(textInput Msg.filter).widget `filter model.query``. In `update`, store the new state and use its `.value` to filter your results.

Give each control a unique, stable name so focus follows it when the layout changes. Use `.disabled` to skip a control during focus traversal and ignore clicks.

### Load data and refresh the screen

For a one-time action, return `.perform action` from `update`. The action runs in the background and returns a message. Handle expected IO errors in the action so you can show them in the view. The gallery's **Files** example does this when reading a directory.

For recurring updates, add a `subscriptions` field to your app. For example, add this line alongside `init` in the original counter to increment it once a second.

```lean
  subscriptions _ := .every "clock" 1000 .add
```

Return `.none` to stop the timer. For a stream of results, use `.stream "metrics" read` with a reader of type `IO (Option Msg)`. Keep each source's name stable across redraws. Returning `none` from the reader ends the stream.

To explore a larger app, run `lake exe dashboard` from the repository. It simulates a training run locally, so you can try it without a GPU or network connection. Press `2`, then `+` and ← to inspect a sample. Press `f` to follow new samples, `?` for shortcuts, or `q` to quit. See [the dashboard views](examples/Demo.lean) and [the model and input handlers](examples/Demo/Training.lean).

## Test your app without a terminal

You can send input to the app and inspect the resulting model without running any commands or starting an interactive session. Add this check to the end of the counter's `Main.lean` and run `lake build`.

```lean
#guard Id.run do
  let (start, _) := app.start ⟨80, 24⟩
  let (next, _) := app.dispatch start (.key .enter)
  return next.model == 1
```

Use `app.send` to test a message directly. To check the rendered text, add `import Moonglow.Test` with your imports and call `Moonglow.Test.lines next.frame`. Each string represents one terminal row, including spaces. See [Tests.lean](tests/Tests.lean) for more examples.

## License

Moonglow is licensed under [Apache 2.0](LICENSE). The generated [Unicode tables](Moonglow/UnicodeData.lean) and [grapheme test data](tests/graphemes.txt) are covered by the [Unicode License v3](UNICODE-LICENSE.txt).
