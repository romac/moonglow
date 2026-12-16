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

-- Parse paired markers on one line. Leave unmatched markers visible.
private def inlineSpans (line : String) : Spans := Id.run do
  let mut spans := #[]
  let mut rest := line.toList
  let mut plain := ""
  while !rest.isEmpty do
    let c :: tail := rest | break
    let n := if c == '*' && tail.head? == some '*' then 2 else 1
    rest := tail
    if c == '*' || c == '`' then
      let marker := List.replicate n c
      let mut after := tail.drop (n-1)
      let mut inner := ""
      while !after.isEmpty && after.take n != marker do
        let a :: more := after | break
        inner := inner.push a
        after := more
      if !after.isEmpty && !inner.isEmpty then
        if !plain.isEmpty then spans := spans.push (plain, {})
        plain := ""
        let style : Style := if c == '`' then { fg := some .yellow }
          else if n == 2 then { bold := some true } else { italic := some true }
        spans := spans.push (inner, style)
        rest := after.drop n
        continue
    plain := plain.push c
  if !plain.isEmpty then spans := spans.push (plain, {})
  return spans.toList

/-- Line-oriented Markdown subset with headings, bullets, emphasis and
backtick code. Unlabelled and Lean fences use the Lean highlighter. -/
def markdown (source : String) : Widget Msg := Id.run do
  let mut rows := #[]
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
        rows := rows.push (spanLine spans)
      else rows := rows.push ((text line).foreground .yellow)
    else
      let hashes := (line.toList.takeWhile (· == '#')).length
      if hashes > 0 && hashes <= 6 && (line.drop hashes).startsWith " " then
        rows := rows.push ((spanLine (inlineSpans (line.drop (hashes+1)).toString)).bold.foreground .cyan)
      else
        let s := if line.startsWith "- " || line.startsWith "* " then "• " ++ (line.drop 2).toString else line
        rows := rows.push (spanLine (inlineSpans s))
  return vbox rows.toList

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
