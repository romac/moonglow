# Changelog

## 0.1.0 — 2026-12-17

First release of Moonglow, a terminal UI library for Lean 4.36.0. Building an app requires Lake and a C compiler. Running it requires an interactive POSIX terminal with ANSI escape support.

### Added

- Compose views with `hbox` and `vbox`, or build dynamic layouts with `hstack do`, `vstack do`, and `emit`. Use grids, scrollable panes, and modal dialogs for more complex screens.
- Handle keyboard and mouse input through typed messages. Run background commands, subscribe to timers and streams, and redraw only the terminal cells that change.
- Build forms and navigation with text editors, validation, lists, trees, menus, and a command palette. Editors move and delete by Unicode 17 grapheme cluster.
- Explore data with sortable tables, searchable logs, interactive charts, and heatmaps.
- Display Markdown, highlighted Lean code, unified and side-by-side diffs, and RGB images with optional Kitty graphics support.
- Test input and rendered output without opening a terminal using `App.dispatch` and `Moonglow.Test.lines`.
- Try the [counter](examples/Counter.lean), [widget gallery](examples/Gallery.lean), and [simulated training dashboard](examples/Dashboard.lean).
