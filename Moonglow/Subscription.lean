namespace Moonglow

/-- Keys identify subscriptions across model transitions. Change the key to
restart a stream. A stream reads one message at a time until it returns none. -/
inductive Sub (Msg : Type) where
  | none
  | every (key : String) (ms : Nat) (message : Msg)
  | stream (key : String) (read : IO (Option Msg))
  | batch (items : List (Sub Msg))

namespace Sub

private inductive Source (Msg : Type) where
  | timer (ms : Nat) (message : Msg)
  | reader (read : IO (Option Msg))

private def sources : Sub Msg → List (String × Source Msg)
  | .none => []
  | .every key ms msg => [(key, .timer (max 1 ms) msg)]
  | .stream key read => [(key, .reader read)]
  | .batch items => items.flatMap sources

private inductive Active (Msg : Type) where
  | due (atMs : Nat)
  | pending (task : Task (Except IO.Error (Option Msg)))
  | ready
  | ended

structure Scheduler (Msg : Type) where
  private active : List (String × Active Msg) := []

private def cancel : Active Msg → IO Unit
  | .pending task => IO.cancel task
  | _ => pure ()

/-- Reconcile active sources by key. At most one outstanding read per stream
keeps a fast producer from growing an unbounded message queue. -/
def Scheduler.poll (s : Scheduler Msg) (sub : Sub Msg) (now : Nat) :
    IO (Scheduler Msg × Array Msg) := do
  let mut rest := s.active
  let mut next : List (String × Active Msg) := []
  let mut messages := #[]
  let sources := sub.sources
  let keys := sources.map Prod.fst
  if keys.eraseDups.length != keys.length then throw (IO.userError "Duplicate subscription key")
  for (key, src) in sources do
    let state := rest.lookup key
    rest := rest.filter (·.1 != key)
    match src, state with
    | .timer ms msg, some (.due atMs) =>
      if now >= atMs then messages := messages.push msg
      let due := if now < atMs then atMs else now + ms - (now-atMs)%ms
      next := (key, .due due) :: next
    | .timer ms _, old =>
      if let some a := old then cancel a
      next := (key, .due (now+ms)) :: next
    | .reader _, some .ended => next := (key, .ended) :: next
    | .reader _, some (.pending task) =>
      if ← IO.hasFinished task then
        match task.get with
        | .error err =>
          for (_, a) in next do cancel a
          throw err
        | .ok Option.none => next := (key, .ended) :: next
        | .ok (some msg) =>
          messages := messages.push msg
          -- Wait for the model update before requesting another item.
          next := (key, .ready) :: next
      else next := (key, .pending task) :: next
    | .reader read, _ => next := (key, .pending (← IO.asTask read)) :: next
  for (_, a) in rest do cancel a
  return (⟨next⟩, messages)

def Scheduler.stop (s : Scheduler Msg) : IO Unit := do
  for (_, a) in s.active do cancel a

end Sub
end Moonglow
