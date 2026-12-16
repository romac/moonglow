import Demo.Training

namespace Demo
open Tui

abbrev View := Widget Msg

private def clock (seconds : Nat) : String :=
  let two := fun (n : Nat) => if n < 10 then "0" ++ toString n else toString n
  s!"{two (seconds / 3600)}:{two (seconds / 60 % 60)}:{two (seconds % 60)}"

private def header (m : Model) : View := responsive fun size =>
  let state := if m.step >= total then badge "DONE" .cyan else
    if m.paused then badge "PAUSED" .yellow else badge "LIVE" .green
  let title := if size.width >= 61 then "  Cedar 350M  /  run 042" else "  run 042"
  hbox [badge "SIM" .magenta, (text title).bold.fill, state, text s!"  #{m.step} "]

private def navigation (m : Model) : View := responsive fun size =>
  let names := labels.toList.zipIdx.map fun (label, i) => s!"{i+1} {label}"
  if size.width >= (names.map textWidth).sum + 2*names.length then tabs names m.page
  else if size.width >= 65 then tabs labels.toList m.page
  else hbox [badge names[m.page]! .cyan, text "  Tab next   1–7 views"]

private def progress (m : Model) : View := responsive fun size =>
  let elapsed := m.step*320/1000
  let eta := (total-m.step)*320/1000
  let details := if size.width >= 68 then s!"   epoch {decimal (Float.ofNat m.step/1000)} / 5   {clock elapsed}" else ""
  vbox [text s!" Step {m.step} / {total}{details}   ETA {clock eta}", progressBar m.step total]

private def devices (m : Model) : View := responsive fun size => Id.run do
  let detailed := size.width >= 62
  let mut rows := #[]
  for i in [:2] do
    let util := 88 + (m.step * (i+3) + i) % 12
    let mem := 60 + (m.step/4 + i*3)%7
    let temp := 62 + util/10 + i
    let power := 190 + util*4
    let name := if detailed then s!" {i}  H100" else s!" {i}"
    let row : List View := [text name, hbox [(gauge util 100).fill, text s!" {util}%  "],
      hbox [(gauge mem 80 .cyan).fill, text s!" {mem}/80  "]]
    rows := rows.push (if detailed then row ++ [text s!"{temp}°C", text s!"{power}W"] else row)
  let cols : List (String × Constraint) :=
    [(" GPU", .fixed (if detailed then 11 else 5)), ("Util", .fill 1), ("VRAM GiB", .fill 1)]
  let extras := if detailed then [("Temp", Constraint.fixed 8), ("Power", .fixed 7)] else []
  return table (cols ++ extras) rows

private def cards (m : Model) : View :=
  let card := fun (title : String) (get : Sample → Float) (color : Color) (places : Nat) =>
    let values := (m.history.extract (m.history.size-90)).map get
    (vbox [(text (" " ++ decimal values.back! places)).bold, sparkline values color]).panel title color
  grid 3 [card "Tokens/s" Sample.throughput .green 0, card "Grad norm" (·.norm) .yellow 3,
    card "Step ms" (·.latency) .magenta 1] 17

private def deviceHistory (m : Model) : View :=
  let samples := m.history.extract (m.history.size - 90)
  let chart : View := lineChart [
    ⟨"GPU 0", samples.map (fun s => Float.ofNat (88 + s.step*3%12)), .cyan⟩,
    ⟨"GPU 1", samples.map (fun s => Float.ofNat (88 + (s.step*4+1)%12)), .yellow⟩]
    { first := samples[0]!.step, xLabel := "step", range := some (80, 100), places := 0 }
  vbox [((devices m).panel "Devices").fixed 5, (chart.panel "Utilization %").fill,
    (cards m).fixed 4]

private def lossLines (samples : Array Sample) (compareRuns : Bool) : List Series :=
  [⟨"Train", samples.map (·.loss), .cyan⟩, ⟨"Val", samples.map (·.validation), .yellow⟩] ++
    if compareRuns then [⟨"Run 041", samples.map (·.baseline), .magenta⟩] else []

private def overview (m : Model) : View := responsive fun size => Id.run do
  let samples := m.history.extract (m.history.size - 180)
  let chart : View := lineChart (lossLines samples false)
    { first := samples[0]!.step, xLabel := "step", places := 3 }
  let mut rows := #[(progress m).fixed 2, (chart.panel "Loss").fill]
  if size.height >= 13 then
    if size.width >= 51 then rows := rows.push ((cards m).fixed 4)
    else rows := rows.push (((sparkline (samples.map (·.norm))).panel "Gradient norm").fixed 3)
  if size.height >= 18 then rows := rows.push (((devices m).panel "Devices").fixed 5)
  if size.height >= 21 then
    rows := rows.push (((logView m.entries).panel "Events").fixed (min 6 (size.height-18)))
  return vbox rows.toList

private def metrics (m : Model) : View :=
  let samples := m.visible
  let names := #["Loss", "Learning rate × 10⁻⁴", "Gradient norm", "Tokens / second", "Step time · ms"]
  let lines : List Series := match m.metric with
    | 1 => [⟨"LR", samples.map (·.rate / 100), .green⟩]
    | 2 => [⟨"Norm", samples.map (·.norm), .yellow⟩]
    | 3 => [⟨"tok/s", samples.map Sample.throughput, .cyan⟩]
    | 4 => [⟨"ms", samples.map (·.latency), .magenta⟩]
    | _ => lossLines samples m.compareRuns
  let scale := if m.logarithmic then "log" else "linear"
  let cursor := m.cursor.map (· - samples[0]!.step)
  let chart : View := lineChart lines {
    first := samples[0]!.step, xLabel := "step", cursor,
    logarithmic := m.logarithmic, places := if m.metric < 3 then 3 else 0,
    ticks := 5, grid := true,
    reference := if m.metric == 2 then some 1 else none }
  vbox [(chart.panel s!"{names[m.metric]!}  ·  {scale}  ·  {samples.size} steps").fill,
    text " ↑↓ metric   ←→ inspect   +/- zoom   c compare   l scale   f live"]

private def saves (m : Model) : View :=
  let rows := (Array.range (m.step/50)).map fun i =>
    let step := (m.step/50-i)*50
    let s := sample step
    [text s!" {step}", text (decimal s.loss 3), text (decimal s.validation 3), text s!"run-042/step-{step}"]
  (table [(" Step", .fixed 9), ("Train", .fixed 10), ("Val", .fixed 10), ("Checkpoint", .fill 1)]
    rows m.saveOffset).panel "Checkpoints · newest first"

private def logs (m : Model) : View :=
  let mode := if m.logOffset == 0 then "following" else "history"
  let search := if m.editing then
      hbox [text " /", ((textInput Msg.search).widget `filter m.query).fill]
    else if m.query.value.isEmpty then text " / search   ↑↓ scroll   f follow"
    else text s!" Filter: {m.query.value}   n/N match   Esc clear"
  vbox [((logView m.entries m.logOffset m.query.value m.matchIndex).panel s!"Events · {mode}").fill, search.fixed 1]

private def config : View :=
  (table [(" Parameter", .fixed 20), ("Value", .fill 1)] (#[
    ("Model", "Cedar 350M"), ("Optimizer", "AdamW"), ("Learning rate", "3e-4 peak · cosine"),
    ("Warmup", "100 steps"), ("Tokens per step", "16,384"), ("Precision", "bfloat16"),
    ("Replicas", "2 × H100"), ("Run length", "5,000 steps · 5 epochs"), ("History", "512 samples"),
    ("Source", "Local simulation")].map fun (k,v) => [text (" " ++ k), text v])).panel "Configuration"

private def analysis (m : Model) : View :=
  let history := m.history
  let layers := (Array.range 12).map fun layer =>
    history.map fun s => s.norm * (1 + 0.4 * (Float.ofNat (s.step + layer*3) * 0.09).sin)
  let ms := history.map (·.latency)
  let fastest := decimal (ms.foldl min ms[0]!) 0
  let slowest := decimal (ms.foldl max ms[0]!) 0
  let hist : View := histogram ms 20
  let heat : View := heatmap layers
  vbox [(hist.panel "Step time · frequency" .magenta).fill, hbox [text s!"  {fastest} ms", (text "latency →").center.fill, text s!"{slowest} ms  "],
    (heat.panel "Gradient intensity · 12 layers" .cyan).fill, text "  blue low · orange high    time →"]

private def help : View :=
  (vbox (["1–7 / Tab   Switch view", "p           Pause simulation", "↑ ↓ / wheel Metric or scroll",
    "← →         Inspect a step", "+ / -       Zoom in / out", "c           Compare runs",
    "l           Log scale", "/           Search events", "f           Resume following",
    "Esc         Clear search / follow", "q           Quit"].map text)).padding 1 |>.panel "Keys · any key closes" |>.center

def view (m : Model) : View :=
  let body := if m.help then help else match m.page with
    | 1 => metrics m
    | 2 => deviceHistory m
    | 3 => saves m
    | 4 => logs m
    | 5 => config
    | 6 => analysis m
    | _ => overview m
  let hints : View := responsive fun size =>
    let keys := [("1–7", "views"), ("?", "help"), ("q", "quit"),
      ("p", if m.paused then "resume" else "pause"), ("/", "search"), ("Tab", "next")]
    let visible := keys.foldl (fun (n, width) (key, label) =>
      let width := width + textWidth key + textWidth label + 3
      (if width <= size.width+2 then n+1 else n, width)) (0, 0)
    statusBar (keys.take visible.1)
  vbox [header m, navigation m, body.fill, hints]

def app : App Model Msg where
  init := (initial, .none)
  update := update
  view := view
  onEvent := some ∘ Msg.input
  subscriptions m := if m.paused || m.step >= total then .none else .every "training" 320 .tick
  frameIntervalMs := 100

end Demo
