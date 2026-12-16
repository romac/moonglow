import Moonglow.Editor

namespace Moonglow

/-- Cursor positions are absolute sample numbers so the same point stays
selected when new samples arrive and the oldest samples are evicted. -/
structure ChartNav where
  logarithmic : Bool := false
  window : Nat := 256
  cursor : Option Nat := none
  deriving BEq, Inhabited

def ChartNav.slice (s : ChartNav) (first : Nat) (data : Array α) : Array α :=
  let i := s.cursor.getD (first+data.size-1) - first
  let start := min (i-s.window/2) (data.size-s.window)
  data.extract start (start+s.window)

def ChartNav.fit (s : ChartNav) (first last : Nat) : ChartNav :=
  { s with cursor := s.cursor.map fun i => max first (min i last) }

def ChartNav.handle (s : ChartNav) (first last capacity : Nat) (e : Event) : Option ChartNav :=
  let pos := s.cursor.getD last
  let zoom := fun n => min capacity (max 16 n)
  match e with
  | .key .left => some ({ s with cursor := some (pos-1) }.fit first last)
  | .key .right => some ({ s with cursor := some (pos+1) }.fit first last)
  | .key (.char '+') | .key (.char '=') => some { s with window := zoom (s.window/2) }
  | .key (.char '-') => some { s with window := zoom (2*s.window) }
  | .key (.char 'l') => some { s with logarithmic := !s.logarithmic }
  | .key (.char 'f') | .key .escape => some { s with cursor := none }
  | _ => none

structure LogNav where
  query : TextInput.State := {}
  editing : Bool := false
  logOffset : Nat := 0
  -- Count backwards from the newest matching entry.
  matchIndex : Option Nat := none
  deriving Inhabited

def LogNav.search (s : LogNav) (query : TextInput.State) : LogNav :=
  { s with query, matchIndex := none, logOffset := 0 }

def LogNav.fit (s : LogNav) (entries : Array LogEntry) (size : Size) : LogNav := Id.run do
  if s.logOffset == 0 && s.matchIndex.isNone then return s
  let found := entries.filter (·.matches s.query.value)
  let heights := found.map fun e => (e.lines size.width).size
  let limit := heights.foldl (·+·) 0 - size.height
  if let some idx := s.matchIndex then
    if found.isEmpty then return { s with matchIndex := none, logOffset := 0 }
    let i := min idx (found.size-1)
    let after := (heights.extract (found.size-i)).foldl (·+·) 0
    return { s with matchIndex := some i, logOffset := min limit after }
  return { s with logOffset := min limit s.logOffset }

def LogNav.append (s : LogNav) (e : LogEntry) (width : Nat) : LogNav :=
  if !e.matches s.query.value then s else
  let offset := if s.logOffset > 0 then s.logOffset + (e.lines width).size else 0
  { s with logOffset := offset, matchIndex := s.matchIndex.map (·+1) }

def LogNav.handle (s : LogNav) (entries : Array LogEntry) (size : Size) (e : Event) : Option LogNav :=
  let scroll := fun n => some ({ s with logOffset := n, matchIndex := none }.fit entries size)
  if s.editing then
    match e with
    | .key .enter => some { s with editing := false }
    | .key .escape => some {}
    | _ => none
  else match e with
    | .key (.char '/') => some { editing := true }
    | .key .escape => some {}
    | .key (.char 'f') => scroll 0
    | .key .up | .wheel true => scroll (s.logOffset+1)
    | .key .down | .wheel false => scroll (s.logOffset-1)
    | .key .pageUp => scroll (s.logOffset+size.height)
    | .key .pageDown => scroll (s.logOffset-size.height)
    | .key (.char 'n') | .key (.char 'N') =>
      let count := (entries.filter (·.matches s.query.value)).size
      if count == 0 || s.query.value.isEmpty then none else
      let step := if e == .key (.char 'n') then 1 else count-1
      let i := ((s.matchIndex.getD (count-1))+step)%count
      some ({ s with matchIndex := some i }.fit entries size)
    | _ => none

end Moonglow
