import Demo

def main : IO Unit := do
  let size ← Moonglow.Terminal.size
  let app := { Demo.app with init := ({ Demo.initial with height := size.height, width := size.width }, .none) }
  app.run
