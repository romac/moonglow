import Moonglow

namespace Demo
open Moonglow

def total := 5000
def capacity := 512

structure Sample where
  step : Nat
  loss : Float
  validation : Float
  baseline : Float
  rate : Float
  norm : Float
  latency : Float
  deriving Inhabited

/-- Deterministic synthetic measurements allow reproducible inspection and tests. -/
def sample (step : Nat) : Sample :=
  let t := Float.ofNat step
  let wave := (t * 0.21).sin
  let noise := (t * 4.73).sin * (t * 0.91).cos
  let trend := 1.75 + 2.7 * (-t / 150).exp + 0.9 * (-t / 2500).exp
  let loss := trend + 0.045 * wave + 0.07 * noise
  let validation := trend + 0.18 + 0.04 * (t * 0.12).sin
  let baseline := trend + 0.34 + 0.055 * (t * 0.16).cos
  let rate := if step < 100 then 3*t else 150 * (1 + ((t-100) * 3.14159 / 4900).cos)
  let norm := 0.73 + 0.15 * wave + 0.11 * noise + (if step % 61 == 0 then 0.82 else 0)
  let latency := 320 + 13 * wave + 10 * noise + (if step % 37 == 0 then 60 else 0)
  ⟨step, loss, validation, baseline, rate, norm, latency⟩

def Sample.throughput (s : Sample) := 16384000 / s.latency

def entry (s : Sample) : LogEntry :=
  let stamp := s!"#{s.step}"
  if s.step % 50 == 0 then ⟨stamp, "SAVE", s!"Checkpoint saved   val {decimal s.validation 3}"⟩
  else if s.norm > 1 then ⟨stamp, "WARN", s!"Gradient clipped   norm {decimal s.norm 3}"⟩
  else if s.step % 10 == 0 then ⟨stamp, "EVAL", s!"Validation loss {decimal s.validation 3}"⟩
  else ⟨stamp, "INFO", s!"Loss {decimal s.loss 3}   {decimal s.throughput 0} tok/s"⟩

def labels := #["Overview", "Metrics", "Devices", "Saves", "Logs", "Config", "Analysis"]

private def isEvent (s : Sample) := s.step % 5 == 0 || s.norm > 1

private def events (history : Array Sample) : Array LogEntry :=
  (history.filter isEvent).map entry

structure Model extends ChartNav, LogNav where
  width : Nat := 80
  history : Array Sample
  entries : Array LogEntry := events history
  logs : LogIndex := .prepare entries query.value
  height : Nat := 24
  paused : Bool := false
  page : Nat := 0
  metric : Nat := 0
  compareRuns : Bool := true
  saveOffset : Nat := 0
  help : Bool := false

def initial : Model := { history := (Array.range 256).map fun i => sample (i+1) }

def Model.step (m : Model) := m.history.back!.step

private def Model.navigate (m : Model) (nav : LogNav) : Model :=
  let logs := if nav.query.value == m.logs.query then m.logs else .prepare m.entries nav.query.value
  { m with toLogNav := nav, logs }

private def Model.logSize (m : Model) : Size := ⟨m.width-2,m.height-6⟩

private def clampOffsets (m : Model) : Model :=
  let saves := min m.saveOffset (m.step/50 - m.logSize.height)
  { m with toLogNav := m.toLogNav.fit m.entries m.logSize, saveOffset := saves }

def Model.visible (m : Model) : Array Sample :=
  m.toChartNav.slice m.history[0]!.step m.history

inductive Msg where
  | tick
  | search (query : TextInput.State)
  | input (event : Event)

private def advance (m : Model) : Model := Id.run do
  if m.paused || m.step >= total then return m
  let s := sample (m.step+1)
  let history := (m.history.extract (m.history.size+1-capacity)).push s
  let toChartNav := m.toChartNav.fit history[0]!.step s.step
  let toLogNav := if isEvent s then
      m.toLogNav.append (entry s) m.logSize.width else m.toLogNav
  let saveOffset := if m.saveOffset > 0 && s.step % 50 == 0 then m.saveOffset+1 else m.saveOffset
  let changed := isEvent s || (m.history.size == capacity && isEvent m.history[0]!)
  let next := { m with history, toChartNav, toLogNav, saveOffset }
  if !changed then return next
  let entries := events history
  return clampOffsets { next with entries, logs := .prepare entries m.query.value }

private def scroll (m : Model) (up : Bool) : Model :=
  match m.page with
  | 1 => { m with metric := (m.metric + (if up then 4 else 1)) % 5 }
  | 3 => clampOffsets { m with saveOffset := if up then m.saveOffset-1 else m.saveOffset+1 }
  | _ => m

private def input (m : Model) (event : Event) : Model × Cmd Msg := Id.run do
  if let .resize size := event then
    return (clampOffsets { m with height := size.height, width := size.width }, .none)
  if m.editing then
    let toLogNav := (m.toLogNav.handle m.entries m.logSize event).getD m.toLogNav
    return (m.navigate toLogNav, .none)
  if event == .key (.char 'q') then return (m, .quit)
  if m.help then return ({ m with help := !(event matches .key _) }, .none)
  if event == .key (.char 'f') || event == .key .escape then
    let toLogNav := (m.toLogNav.handle m.entries m.logSize event).getD m.toLogNav
    return ({ m.navigate toLogNav with cursor := none, saveOffset := 0 }, .none)
  if m.page == 4 || event == .key (.char '/') then
    if let some toLogNav := m.toLogNav.handle m.entries m.logSize event then
      return ({ m.navigate toLogNav with page := 4 }, .none)
  if let some toChartNav := m.toChartNav.handle m.history[0]!.step m.step capacity event then
    return ({ m with page := 1, toChartNav }, .none)
  let next := match event with
    | .key (.char '?') => { m with help := true }
    | .key (.char 'p') => { m with paused := !m.paused }
    | .key .tab => { m with page := (m.page+1)%labels.size }
    | .key .backTab => { m with page := (m.page+labels.size-1)%labels.size }
    | .key .up | .wheel true => scroll m true
    | .key .down | .wheel false => scroll m false
    | .key (.char 'c') => { m with page := 1, compareRuns := !m.compareRuns, metric := 0 }
    | .key (.char c) =>
      let n := c.toNat - '0'.toNat
      if n > 0 && n <= labels.size then { m with page := n-1 } else m
    | _ => m
  return (next, .none)

def update (m : Model) : Msg → Model × Cmd Msg
  | .tick => (advance m, .none)
  | .search query => (m.navigate (m.toLogNav.search query), .none)
  | .input e => input m e

end Demo
