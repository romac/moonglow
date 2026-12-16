import Demo

def main : IO Unit := do
  let height := (← Tui.Terminal.size).height
  let app := { Demo.app with init := ({ Demo.initial with height }, .none) }
  app.run
