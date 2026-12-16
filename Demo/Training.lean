import Tui

namespace Demo
open Tui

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

structure Model where
  history : Array Sample
  height : Nat := 24
  paused : Bool := false
  page : Nat := 0
  metric : Nat := 0
  compareRuns : Bool := true
  logarithmic : Bool := false
  window : Nat := 256
  cursor : Option Nat := none
  query : String := ""
  editing : Bool := false
  logOffset : Nat := 0
  saveOffset : Nat := 0
  help : Bool := false

def initial : Model := { history := (Array.range 256).map fun i => sample (i+1) }

def Model.step (m : Model) := m.history.back!.step

def Model.entries (m : Model) : Array LogEntry :=
  (m.history.filter fun s => s.step % 5 == 0 || s.norm > 1).map entry

-- Both scrolling pages reserve three rows for navigation, two for
-- the panel border, and one for either column labels or the filter.
private def clampOffsets (m : Model) : Model :=
  let visible := m.height - 6
  let saves := min m.saveOffset (m.step/50 - visible)
  let logs := if m.logOffset == 0 then 0 else
    min m.logOffset ((m.entries.filter (·.matches m.query)).size - visible)
  { m with logOffset := logs, saveOffset := saves }

/-- Keep the inspected step centered when possible, including during live updates. -/
def Model.visible (m : Model) : Array Sample :=
  let i := m.cursor.getD m.step - m.history[0]!.step
  let start := min (i - m.window/2) (m.history.size - m.window)
  m.history.extract start (start + m.window)

inductive Msg where
  | tick
  | input (event : Event)

private def advance (m : Model) : Model := Id.run do
  if m.paused || m.step >= total then return m
  let s := sample (m.step+1)
  let history := (m.history.extract (m.history.size+1-capacity)).push s
  let cursor := m.cursor.map (max history[0]!.step)
  let added := (s.step % 5 == 0 || s.norm > 1) && (entry s).matches m.query
  let logOffset := if m.logOffset > 0 && added then m.logOffset+1 else m.logOffset
  let saveOffset := if m.saveOffset > 0 && s.step % 50 == 0 then m.saveOffset+1 else m.saveOffset
  return clampOffsets { m with history, cursor, logOffset, saveOffset }

private def scroll (m : Model) (up : Bool) : Model :=
  match m.page with
  | 1 => { m with metric := (m.metric + (if up then 4 else 1)) % 5 }
  | 3 => clampOffsets { m with saveOffset := if up then m.saveOffset-1 else m.saveOffset+1 }
  | 4 => clampOffsets { m with logOffset := if up then m.logOffset+1 else m.logOffset-1 }
  | _ => m

private def input (m : Model) (event : Event) : Model × Cmd Msg := Id.run do
  if let .resize size := event then return (clampOffsets { m with height := size.height }, .none)
  if m.editing then
    let query := match event with
      | .key (.char c) => m.query.push c
      | .paste s => m.query ++ s.replace "\n" " "
      | .key .backspace => (m.query.dropEnd 1).toString
      | .key .escape => ""
      | _ => m.query
    let editing := event != .key .enter && event != .key .escape
    return ({ m with query, editing, logOffset := 0 }, .none)
  if event == .key (.char 'q') then return (m, .quit)
  if m.help then return ({ m with help := !(event matches .key _) }, .none)
  let next := match event with
    | .key (.char '?') => { m with help := true }
    | .key (.char 'p') => { m with paused := !m.paused }
    | .key .tab => { m with page := (m.page+1)%labels.size }
    | .key .backTab => { m with page := (m.page+labels.size-1)%labels.size }
    | .key (.char '/') => { m with page := 4, editing := true, query := "", logOffset := 0 }
    | .key (.char 'f') | .key .escape =>
      { m with cursor := none, logOffset := 0, saveOffset := 0, query := if event == .key .escape then "" else m.query }
    | .key .up | .wheel true => scroll m true
    | .key .down | .wheel false => scroll m false
    | .key .left => { m with page := 1, cursor := some (max m.history[0]!.step (m.cursor.getD m.step - 1)) }
    | .key .right => { m with page := 1, cursor := some (min m.step (m.cursor.getD m.step + 1)) }
    | .key (.char '+') | .key (.char '=') => { m with page := 1, window := max 16 (m.window/2) }
    | .key (.char '-') => { m with page := 1, window := min capacity (2*m.window) }
    | .key (.char 'c') => { m with page := 1, compareRuns := !m.compareRuns, metric := 0 }
    | .key (.char 'l') => { m with page := 1, logarithmic := !m.logarithmic }
    | .key (.char c) =>
      let n := c.toNat - '0'.toNat
      if n > 0 && n <= labels.size then { m with page := n-1 } else m
    | _ => m
  return (next, .none)

def update (m : Model) : Msg → Model × Cmd Msg
  | .tick => (advance m, .none)
  | .input e => input m e

end Demo
