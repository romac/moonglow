# Moonglow

A compositional terminal UI library for Lean 4.36. A pure view describes the whole screen. The runtime compares styled cells with the previous frame and writes only the changes.

## Run the counter

You need Lean and Lake, a C compiler, and a POSIX terminal with ANSI escape support.

```sh
lake build
lake exe counter
```

Use `+` or `-`, the up and down arrows, or click a button. Tab and Shift-Tab move focus. Enter or Space activates the focused button. Press `q`, Escape, or Ctrl-C to quit.

## Browse the widget gallery

```sh
lake exe gallery
```

Use ↑ and ↓ in the Examples panel to choose a preview. Tab and Shift-Tab move focus between the menu, interactive controls, and the Lean source. The highlighted panel title shows focus. Use the arrows to scroll the source, and press Escape to dismiss a dialog or quit. Wide terminals show code beside the preview.

Try expanding the Tree with →, typing `rt` in the Palette to match “Run tests”, or dragging the divider in Split pane. The gallery embeds the source of each preview at compile time. See [Gallery/Examples.lean](Gallery/Examples.lean) for the examples and [Gallery.lean](Gallery.lean) for event handling.

## Run the training dashboard

```sh
lake exe dashboard
```

This is a local simulation. It starts at step 256 of 5,000, generates a sample every 320 ms, and keeps the last 512 samples in memory. The GPUs, comparison run, and checkpoint names are synthetic. No training process, files, GPU, or network connection are needed. Start at 80×24 or larger to see the full overview.

| Keys | Action |
| --- | --- |
| `1`–`7`, Tab, Shift-Tab | Switch between Overview, Metrics, Devices, Saves, Logs, Config, and Analysis |
| `p`, `?`, `q` | Pause or resume, show shortcuts, quit |
| ↑ / ↓ or mouse wheel | Select a metric or scroll logs and checkpoints |
| ← / → | Inspect a step with a crosshair. The time window pans with the cursor |
| `+` / `-` | Zoom between 16 and 512 samples |
| `c`, `l` | Toggle the comparison run on the loss plot or switch the vertical scale between linear and logarithmic |
| `/`, Enter, Escape | Filter logs by step, severity or message, accept the filter, or clear it. Use `n` and `N` to cycle matching entries |
| `f` | Return to the latest samples, logs and checkpoints |

Try pressing `2`, then `+` twice and ← to inspect a particular loss value. Use `f` to resume tracking the newest step. Press `/`, type `warn` and press Enter to see gradient clipping events. View `7` shows the step-time histogram and per-layer heatmap.

[Demo.lean](Demo.lean) composes the views. [Demo/Training.lean](Demo/Training.lean) contains the simulation and input handling.

## Write an app

For a sibling Lake project, add `require moonglow from "../moonglow"` to its `lakefile.lean`. Build the executable with Lake so it links the native terminal bridge.

```lean
import Moonglow
open Moonglow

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
- `onEvent` maps unconsumed input and resize events to messages. Tab follows visible target order. Use unique Lean names for components and optionally for buttons to preserve focus across reordering. Click coordinates inside a component are zero-based and relative to its allocation.
- For custom widgets, supply a preferred size and a drawing function. Use `Rect.split` or `layout` to allocate space and `Buffer.write` to paint clipped single-line text.

## Interactive components

A `Component State Msg` describes the initial state, preferred size, pure event handler, view, and optional local cursor position. Keep its state in the application model. Render it with ``control.widget `field model.field``. The handler can emit a message for the app to update the state, consume an event silently, or pass it to the app shortcut handler. Tab and Shift-Tab are reserved for focus traversal.

Use `listView items onChange onActivate` with an array of row labels and a `ListView.State` in the model. Arrow keys, Home, End, Page Up, Page Down, the wheel and clicks change selection. Enter or Space activates the selected index. The component keeps the selected row visible when the terminal resizes.

- `overlay base front` centers an opaque foreground. Use `modal base dialog dismiss` as the root view for a single dialog that traps focus and dismisses on Escape.
- `scrollView name offset change child` scrolls a widget in both directions using arrows, paging keys and the wheel. The child’s preferred size determines the offscreen buffer. Use `viewport` for large lists of rows. A separate `scrollbar axis total visible offset` displays progress.
- `splitPane name axis position change first second` places a draggable divider after the first pane. Tab to the divider and use the arrow keys to resize it from the keyboard.

Use `textInput change` and `textArea change` with `TextInput.State`. Initialize non-empty fields with `TextInput.State.ofString`. Shift-Left and Shift-Right extend the selection. Typing or pasting replaces it. The single-line editor passes Enter to the app and the multiline editor inserts a newline. Positions count Unicode scalars. Movement and deletion follow [Unicode 17 extended grapheme boundaries](https://www.unicode.org/reports/tr29/tr29-47.html), including Indic conjuncts, Hangul syllables and joined emoji.

### Form controls

- `checkbox` and `switch` take a label and a Boolean change message. Use Space, Enter, or a click to toggle.
- `radioGroup` tracks one index. `multiSelect` tracks the highlighted row and a list of checked indices. Use Space to toggle individual entries.
- `select` expands in place. Use Enter to accept a preview or Escape to cancel it.
- `slider` accepts a natural number from zero to its maximum. Use Left and Right or click the track. `numberInput` accepts an empty draft or digits up to its maximum, with Up and Down to step.
- `form fields validation label` takes an `Except String Msg` computed from the model. An error displays a reason. A valid result adds a button that sends the supplied message. The gallery’s Form example combines these controls.

### Navigation and data

- [Collections](Moonglow/Collections.lean) provides `menu`, `breadcrumbs`, `accordion`, `paginator` and `filePicker`. Use → or Enter to open a submenu and ← or Escape to return. Page and path indices start at zero.
- In the Files example, activate **Browse current directory** to list entries. Press Enter on a directory to navigate or on a file to display its path. The gallery runs `FilePicker.read` in a command and reports IO errors. Selecting a file never reads its contents.
- [Data](Moonglow/Data.lean) provides `tabBar` and `dataTable`. Tab strips keep the selected tab in view. Use ← and → or click a tab. In a table, use the arrows to select a cell, Enter or a header click to sort, and `+` or `-` to adjust column width. `Table.State.row` indexes the original data even after sorting. Set `Column.less` for numeric ordering.

### Layout and feedback

Use `.themed` to scope normal, focused, selected and disabled styles to a subtree. Use `.disabled` to exclude controls from focus traversal and pointer input. `spacer` distributes free space, `separator` draws a divider, and `wrap` flows children onto new rows. For explicit column and row constraints, use `trackGrid` with zero-based `GridCell` positions and spans. Pass a `Panel` to `.panel` to choose the border, alignment and footer.

[Feedback](Moonglow/Feedback.lean) includes persistent alerts, timed toasts, focus hints, skeletons and key-value rows. Call `Toast.advance` with elapsed milliseconds from a timer. Wrap a control in `tooltip` to reserve a hint line, or place `keyHints` after the controls it describes to show shortcuts for the focused name.

### Documents and images

[Documents](Moonglow/Documents.lean) renders a Markdown subset with headings, bullets, nested asterisk emphasis, inline code, links and fenced code. Prose wraps within the allocated area and links show their destination in parentheses. Give a document vertical space with `.fill` when wrapping. Fenced code keeps the original lines.

`codeBlock source` and Lean fences carry string and nested comment state across lines. Pass a custom line highlighter with `codeBlock source (some fun s => [(s, { bold := some true })])`. A named function of type `String → Spans` also works directly.

Use `diffView (alignLines before after) .sideBySide` or pass a list of `DiffLine` edits directly. The default layout is `.unified`. Compute alignment when documents change. It skips shared prefixes and suffixes, then uses a longest common subsequence to align the rest. Time can be quadratic in the size of the changed region.

[Image](Moonglow/Image.lean) takes a `Raster` of RGB triples in row-major order and stretches it to the allocated cells. By default each cell displays two samples using a half-block. Use `image raster .auto` to query [Kitty graphics support](https://sw.kovidgoyal.net/kitty/graphics-protocol/) once per session. The cell rendering remains visible until a positive reply. Use `.kitty` to force native transmission. Snapshots and images covered by overlays use the cell rendering.

In the gallery, select Image and press Tab and Space to enable detection. Tab to **Scroll at native size**, press Space, then Tab into the image and use the arrows to pan. Resize the window to check clipping. Returning to the example list and switching examples should remove the image.

## Live data and charts

`App.subscriptions` maps a model to a `Moonglow.Sub Msg`. Use `.every "clock" 1000 .tick` for a timer, `.stream "metrics" read` for a background reader of type `IO (Option Msg)`, and `.batch [...]` to combine subscriptions. Use a unique, stable key for each source. Removing a key cancels its pending read cooperatively. Returning `none` ends a stream until its key is removed and reintroduced.

The runtime polls for input and completions about every 20 ms when idle. Missed timer ticks coalesce. Set `frameIntervalMs` to limit repaints from background updates while keeping input and resize responsive. For high-rate data, return a batch of samples per stream message.

- [Controls](Moonglow/Controls.lean) provides panels, responsive grids, rich text, badges, gauges, progress bars, tabs, status bars, row viewports, log views and tables with widget cells.
- [Charts](Moonglow/Chart.lean) includes line charts, sparklines, histograms, heatmaps, categorical bars, scatter plots and box plots. Box plot whiskers show the finite minimum and maximum. Line charts assume equally spaced samples. Use non-finite values for gaps. A `Plot` configures axes, labels, ranges, reference lines, tick count, grid lines, horizontal bands, legends and the cursor index.
- [Canvas](Moonglow/Canvas.lean) draws Braille points, lines, rectangles, circles and polygons on a 2×4 dot grid per cell. Where colors overlap in one cell, the last drawn color wins.
- [Explore](Moonglow/Explore.lean) provides the dashboard’s navigation state. `ChartNav` tracks an absolute cursor and slices a rolling window. `LogNav` tracks a filter, matching entry and scroll offset in wrapped lines. Pass the same width to navigation and rendering.

### Large tables and logs

Keep the component returned by `dataTable` while its rows and columns are unchanged. It builds a sorted index and inverse lookup lazily for each column and direction used. Each pair costs two arrays of row indices. Construct a new component when the data or ordering function changes.

Keep `LogIndex.prepare entries query` in the model while the inputs stay the same. Call `index.view offset matchIndex` to redraw or scroll through the cached results. Rebuild the index on a new query or changed entries. [The dashboard](Demo/Training.lean) shows how to refresh it on insertion and eviction.

Run `lake exe bench` to time the first render and 20 redraws with changing selection and scroll offsets over 50,000 rows. Timings include layout and cell rendering and exclude terminal IO.

## Test without a terminal

`app.start size`, `app.dispatch session event`, and `app.send session msg` return a session and a command without executing effects. Import `Moonglow.Test` for `Moonglow.Test.lines session.frame`. See [Tests.lean](Tests.lean) for examples.

```sh
lake build
lake test
python3 tests/terminal.py
```

The Lean tests include all 766 grapheme boundary cases in Unicode 17.0.0. Both the tables and the fixture are checked in. To regenerate them, run `python3 tools/unicode.py /path/to/ucd` with the [Unicode 17.0.0 data directory](https://www.unicode.org/Public/17.0.0/ucd/) including its `auxiliary` and `emoji` subdirectories. See the [Unicode license](UNICODE-LICENSE.txt).

The optional Python standard-library test runs the built executables in a pseudo-terminal. It checks input, asynchronous results, incremental output, resize, graphics replies, cropped pixels and cleanup.

Lean proves that rectangle splits conserve space and meet at a shared edge, style merging is associative, and replaying a diff reconstructs the destination cells for buffers with equal dimensions and cell counts. The ANSI encoder and terminal behavior are covered by tests.

## Current limits

The backend uses a single full-screen POSIX session. It assumes an ANSI terminal with mouse, focus, and bracketed-paste reporting. Text clips by default. Pass an alignment and `.wrap` or `.ellipsis` to `text` to change overflow behavior. Terminal width is a display policy. A cluster uses the widest base character, with two columns for flag pairs and emoji presentation. Ambiguous characters use one column. Fonts and terminal emulators may disagree on the displayed width.
