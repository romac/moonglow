import Tui.Controls

namespace Tui

abbrev Spans := List (String × Style)

/-- A line highlighter for Lean examples. Strings respect backslash escapes.
Multiline strings and nested comments require a language parser. -/
def highlightLean (line : String) : Spans := Id.run do
  let mut rest := line.toList
  let mut spans := #[]
  let word := fun (c : Char) => c.isAlphanum || c == '_' || c == '\''
  while !rest.isEmpty do
    match rest with
    | [] => break
    | '-' :: '-' :: _ =>
      spans := spans.push (String.ofList rest, { fg := some .green, italic := some true })
      break
    | '"' :: tail =>
      rest := tail
      let mut s := "\""
      let mut escaped := false
      for c in tail do
        s := s.push c
        rest := rest.drop 1
        if c == '"' && !escaped then break
        escaped := !escaped && c == '\\'
      spans := spans.push (s, { fg := some .yellow })
    | c :: tail =>
      let token := if word c then rest.takeWhile word else [c]
      rest := if word c then rest.drop token.length else tail
      let s := String.ofList token
      let keywords := ["def", "private", "structure", "theorem", "by", "do", "let", "fun",
        "return", "inductive", "where", "match", "with", "if", "then", "else",
        "import", "namespace", "end", "open", "abbrev", "deriving", "instance"]
      let style : Style := if keywords.contains s then { fg := some .magenta, bold := some true }
        else if c.isDigit then { fg := some .cyan } else {}
      spans := spans.push (s, style)
  return spans.toList

private def spanLine (parts : Spans) : Widget Msg :=
  if parts.isEmpty then text "" else richText parts

def codeBlock (source : String) (highlight : String → Spans := highlightLean) : Widget Msg :=
  vbox ((source.splitOn "\n").map (fun line => spanLine (highlight line)))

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
  for line in source.splitOn "\n" do
    if line.startsWith "```" then
      fence := if fence.isSome then none else some (line.drop 3).trimAscii.toString
    else if let some lang := fence then
      rows := rows.push (if lang == "" || lang == "lean" then spanLine (highlightLean line)
        else (text line).foreground .yellow)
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
