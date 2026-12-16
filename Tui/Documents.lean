import Tui.Controls

namespace Tui

abbrev Spans := List (String × Style)

private structure LexState where
  depth : Nat := 0
  quoted : Bool := false

private def commentStyle : Style := { fg := some .green, italic := some true }

-- Continue a token across lines without putting a newline inside a span.
private def lexLean (state : LexState) (line : String) : Spans × LexState := Id.run do
  let mut rest := line.toList
  let mut spans := #[]
  let mut depth := state.depth
  let mut quoted := state.quoted
  let word := fun (c : Char) => c.isAlphanum || c == '_' || c == '\''
  while !rest.isEmpty do
    let c :: tail := rest | break
    if quoted || (depth == 0 && c == '"') then
      let mut s := if quoted then "" else "\""
      if !quoted then rest := tail
      quoted := true
      let mut escaped := false
      for ch in rest do
        s := s.push ch
        rest := rest.drop 1
        if ch == '"' && !escaped then
          quoted := false
          break
        escaped := !escaped && ch == '\\'
      spans := spans.push (s, { fg := some .yellow })
    else if depth > 0 || (c == '/' && tail.head? == some '-') then
      let mut s := ""
      while !rest.isEmpty do
        match rest with
        | '/' :: '-' :: more =>
          depth := depth+1
          s := s ++ "/-"
          rest := more
        | '-' :: '/' :: more =>
          depth := depth-1
          s := s ++ "-/"
          rest := more
          if depth == 0 then break
        | ch :: more =>
          s := s.push ch
          rest := more
        | [] => break
      spans := spans.push (s, commentStyle)
    else if c == '-' && tail.head? == some '-' then
      spans := spans.push (String.ofList rest, commentStyle)
      break
    else
      let token := if word c then rest.takeWhile word else [c]
      rest := if word c then rest.drop token.length else tail
      let s := String.ofList token
      let keywords := ["def", "private", "structure", "theorem", "by", "do", "let", "fun",
        "return", "inductive", "where", "match", "with", "if", "then", "else",
        "import", "namespace", "end", "open", "abbrev", "deriving", "instance"]
      let style : Style := if keywords.contains s then { fg := some .magenta, bold := some true }
        else if c.isDigit then { fg := some .cyan } else {}
      spans := spans.push (s, style)
  return (spans.toList, ⟨depth,quoted⟩)

def highlightLean (line : String) : Spans := (lexLean {} line).1

private def spanLine (parts : Spans) : Widget Msg :=
  if parts.isEmpty then text "" else richText parts

def codeBlock (source : String) (highlight : Option (String → Spans) := none) : Widget Msg := Id.run do
  let mut rows := #[]
  let mut state : LexState := {}
  for line in source.splitOn "\n" do
    if let some custom := highlight then rows := rows.push (spanLine (custom line))
    else
      let (spans,next) := lexLean state line
      state := next
      rows := rows.push (spanLine spans)
  return vbox rows.toList

-- Defer styling until the closing marker so an unmatched opener remains
-- literal. Inline code is opaque, and link destinations are plain text.
private def inlineSpans (line : String) : Spans := Id.run do
  let mut stack : List (String × Array (String × Style)) := []
  let mut spans := #[]
  let mut rest := line.toList
  while !rest.isEmpty do
    let c :: tail := rest | break
    rest := tail
    if c == '`' then
      let body := tail.takeWhile (· != '`')
      let after := tail.drop body.length
      if !after.isEmpty then
        spans := spans.push (String.ofList body, { fg := some .yellow })
        rest := after.drop 1
        continue
    if c == ']' && tail.head? == some '(' then
      if let ("[",parent) :: more := stack then
        let url := (tail.drop 1).takeWhile (· != ')')
        let after := tail.drop (url.length+1)
        if !after.isEmpty then
          let label := spans.map fun (s,style) => (s,style.merge {fg := some .cyan})
          spans := (parent ++ label).push (" (" ++ String.ofList url ++ ")", {fg := some .blue})
          rest := after.drop 1
          stack := more
          continue
    if c == '*' || c == '[' then
      let run := if c == '*' then 1+(tail.takeWhile (· == '*')).length else 0
      if let (marker,parent) :: more := stack then
        if (marker == "*" && (run == 1 || run >= 3)) || (marker == "**" && run >= 2) then
          let patch : Style := if marker == "**" then { bold := some true } else { italic := some true }
          spans := parent ++ spans.map (fun (s,style) => (s,style.merge patch))
          rest := tail.drop (marker.length-1)
          stack := more
          continue
      let marker := if run >= 2 then "**" else String.singleton c
      stack := (marker,spans) :: stack
      spans := #[]
      rest := tail.drop (marker.length-1)
      continue
    let plain := tail.takeWhile fun x => x != '*' && x != '[' && x != ']' && x != '`'
    spans := spans.push (String.ofList (c :: plain), {})
    rest := tail.drop plain.length
  for (marker,parent) in stack do
    spans := parent.push (marker,{}) ++ spans
  return spans.toList

-- Wrap at word boundaries without treating style transitions as spaces.
-- Each cluster inherits the style of its first scalar, even across a span.
private def wrapSpans (parts : Spans) (width : Nat) : List Spans := Id.run do
  let source := String.join (parts.map Prod.fst)
  if textWidth source <= width then return [parts]
  let styles := parts.toArray.flatMap fun (s,style) => Array.replicate s.length style
  let chars := source.toList.toArray
  let mut pos := 0
  let mut rows := #[]
  for line in wrapLines source width do
    let mut spans := #[]
    let mut style : Style := {}
    let mut run := ""
    for (g,_) in glyphs line do
      while pos < chars.size && chars[pos]? != g.toList.head? do pos := pos+1
      let next := styles.getD pos {}
      if style != next && !run.isEmpty then
        spans := spans.push (run,style)
        run := ""
      run := run ++ g
      style := next
      pos := pos + g.length
    rows := rows.push (spans.push (run,style)).toList
  return rows.toList

/-- Headings, bullets, nested emphasis, inline code, links and fences.
Prose reflows to its allocation. Fenced code retains its line structure. -/
def markdown (source : String) : Widget Msg := Id.run do
  let mut rows : Array (Bool × Spans) := #[]
  let mut fence := none
  let mut state : LexState := {}
  for line in source.splitOn "\n" do
    if line.startsWith "```" then
      state := {}
      fence := if fence.isSome then none else some (line.drop 3).trimAscii.toString
    else if let some lang := fence then
      if lang == "" || lang == "lean" then
        let (spans,next) := lexLean state line
        state := next
        rows := rows.push (false,spans)
      else rows := rows.push (false,[(line,{fg := some .yellow})])
    else
      let hashes := (line.toList.takeWhile (· == '#')).length
      if hashes > 0 && hashes <= 6 && (line.drop hashes).startsWith " " then
        let heading : Style := { bold := some true, fg := some .cyan }
        let spans := inlineSpans (line.drop (hashes+1)).toString
        rows := rows.push (true,spans.map fun (s,style) => (s,heading.merge style))
      else
        let s := if line.startsWith "- " || line.startsWith "* " then "• " ++ (line.drop 2).toString else line
        rows := rows.push (true,inlineSpans s)
  let natural := rows.foldl (fun w row => max w (textWidth (String.join (row.2.map Prod.fst)))) 0
  return {
    preferred := ⟨natural,rows.size⟩
    draw := fun area style frame =>
      let lines := rows.toList.flatMap fun (prose,parts) =>
        if prose then wrapSpans parts area.width else [parts]
      (vbox (lines.map spanLine)).draw area style frame }

inductive DiffLine where
  | context (line : String)
  | add (line : String)
  | remove (line : String)
  | change (before after : String)

inductive DiffMode where
  | unified | sideBySide

/-- Display already aligned edits. Applications choose the diff algorithm. -/
def diffView (lines : List DiffLine) (mode := DiffMode.unified) : Widget Msg :=
  let plus := fun s => (text ("+ " ++ s)).foreground .green
  let minus := fun s => (text ("- " ++ s)).foreground .red
  let same := fun s => text ("  " ++ s)
  let pair := fun (l r : Widget Msg) => hbox [l.fill, text " │ ", r.fill]
  vbox (lines.flatMap fun edit => match mode, edit with
    | .unified, .context s => [same s]
    | .unified, .add s => [plus s]
    | .unified, .remove s => [minus s]
    | .unified, .change a b => [minus a, plus b]
    | .sideBySide, .context s => [pair (same s) (same s)]
    | .sideBySide, .add s => [pair (text "") (plus s)]
    | .sideBySide, .remove s => [pair (minus s) (text "")]
    | .sideBySide, .change a b => [pair (minus a) (plus b)])

end Tui
