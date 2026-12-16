import Moonglow.Buffer
import Moonglow.Raster
import Moonglow.Event

namespace Moonglow.Terminal

@[extern "moonglow_start"] private opaque start : BaseIO UInt32
@[extern "moonglow_stop"] private opaque stop : BaseIO UInt32
@[extern "moonglow_size"] private opaque dimensions : BaseIO UInt32
@[extern "moonglow_read"] private opaque readByte (timeout : UInt32) : BaseIO UInt32

private def output (s : String) : IO Unit := do
  if s.isEmpty then return
  let out ← IO.getStdout
  out.putStr s
  out.flush

/-- Acquire the alternate screen and restore terminal state even on IO errors. -/
def withScreen (action : IO α) : IO α := do
  if (← start) != 0 then throw (IO.userError "Moonglow needs an interactive terminal on stdin and stdout")
  try
    output "\x1b[?1049h\x1b[?25l\x1b[?1006h\x1b[?1002h\x1b[?1004h\x1b[?2004h"
    action
  finally
    try
      output "\x1b[0m\x1b[?2004l\x1b[?1004l\x1b[?1002l\x1b[?1006l\x1b[?25h\x1b[?1049l"
    finally
      if (← stop) != 0 then throw (IO.userError "Failed to restore terminal mode")

def size : IO Size := do
  let n := (← dimensions).toNat
  let width := n % 65536
  let height := n / 65536
  if width == 0 || height == 0 then throw (IO.userError "Terminal size unavailable")
  return ⟨width, height⟩

private def colorCode (bg : Bool) (c : Color) : String :=
  let base := if bg then 40 else 30
  match c with
  | .rgb r g b => s!"{base+8};2;{r};{g};{b}"
  | _ => toString (base + c.ctorIdx)

private def sgr (style : Style) : String := Id.run do
  let mut s := "\x1b[0"
  if let some fg := style.fg then s := s ++ ";" ++ colorCode false fg
  if let some bg := style.bg then s := s ++ ";" ++ colorCode true bg
  if style.bold == some true then s := s ++ ";1"
  if style.italic == some true then s := s ++ ";3"
  if style.reverse == some true then s := s ++ ";7"
  return s ++ "m"

/-- Adjacent changes on the same row share one cursor move. A wide glyph
already painted its trailing cell, so never emit that cell separately. -/
def encode (old : Option Buffer) (next : Buffer) : String := Id.run do
  let full := old.map (·.size) != some next.size
  let width := next.size.width
  let mut result := if full then "\x1b[0m\x1b[2J" else ""
  let mut cursor := none
  let mut style : Style := {}
  for change in Buffer.diff old next do
    let cell := change.cell
    if cell.symbol.isEmpty || (full && cell == {}) then continue
    let i := change.index
    if cursor != some i || i % width == 0 then
      result := result ++ s!"\x1b[{i / width + 1};{i % width + 1}H"
    if style != cell.style then
      style := cell.style
      result := result ++ sgr style
    result := result ++ cell.symbol
    cursor := some (i + textWidth cell.symbol)
  if style != {} then result := result ++ "\x1b[0m"
  return result

def paint (old : Option Buffer) (next : Buffer) (cursor : Option (Nat × Nat) := none)
    (oldImages images : Array Placement := #[]) : IO Unit := do
  let changed := oldImages != images || old.map (·.size) != some next.size
  let mut graphics := ""
  if changed then
    for p in images, i in [:images.size] do
      graphics := graphics ++ Kitty.transmit (i+1) p
  let suffix := match cursor with
    | some (x, y) => s!"\x1b[{y+1};{x+1}H\x1b[?25h"
    | none => ""
  let clear := if changed then Kitty.clear oldImages.size else ""
  output ("\x1b[?25l" ++ clear ++ encode old next ++ graphics ++ suffix)

def clearImages (count : Nat) : IO Unit := output (Kitty.clear count)

inductive Poll where
  | idle | closed | event (e : Event) | kittySupported
  deriving Inhabited

-- Query a dummy pixel once per session. No timeout or negative reply
-- needs to block rendering because the cell image is already visible.
private def probeId := 731991

def requestGraphics : IO Unit :=
  output s!"\x1b_Gi={probeId},s=1,v=1,a=q,t=d,f=24;AAAA\x1b\\\x1b[c"

private def graphicsReply : IO Poll := do
  let mut body := ""
  let deadline := (← IO.monoMsNow) + 100
  for _ in [:4096] do
    if (← IO.monoMsNow) > deadline then break
    let b ← readByte 30
    if b == 257 then return .closed
    if b == 256 then break
    if b == 27 then
      if (← readByte 30) == 92 && body == s!"Gi={probeId};OK" then return .kittySupported
      break
    body := body.push (Char.ofNat b.toNat)
  return .idle

private def readPaste : IO Poll := do
  let mut bytes := ByteArray.empty
  let marker := "\x1b[201~".toUTF8
  let mut matched := 0
  repeat
    let b ← readByte 1000
    if b == 257 then return .closed
    if b == 256 then throw (IO.userError "Incomplete bracketed paste")
    bytes := bytes.push b.toUInt8
    matched := if b.toUInt8 == marker[matched]! then matched + 1 else if b == 27 then 1 else 0
    if matched == marker.size then
      return .event (.paste (String.fromUTF8Lossy (bytes.extract 0 (bytes.size - matched))))

private def escapeSequence : IO Poll := do
  let first ← readByte 30
  if first == 257 then return .closed
  if first == 256 then return .event (.key .escape)
  if first == 95 then return ← graphicsReply
  if first != 91 && first != 79 then return .idle
  let mut s := ""
  for _ in [:32] do
    let b ← readByte 30
    if b >= 256 then return .idle
    s := s.push (Char.ofNat b.toNat)
    if b >= 64 && b <= 126 then break
  match s with
  | "A" => return .event (.key .up)
  | "B" => return .event (.key .down)
  | "C" => return .event (.key .right)
  | "D" => return .event (.key .left)
  | "1;2D" => return .event (.key .shiftLeft)
  | "1;2C" => return .event (.key .shiftRight)
  | "3~" => return .event (.key .delete)
  | "H" | "1~" => return .event (.key .home)
  | "F" | "4~" => return .event (.key .end)
  | "5~" => return .event (.key .pageUp)
  | "6~" => return .event (.key .pageDown)
  | "Z" => return .event (.key .backTab)
  | "I" => return .event (.focus true)
  | "O" => return .event (.focus false)
  | "200~" => readPaste
  | _ =>
    if s.endsWith "M" && (s.startsWith "<64;" || s.startsWith "<65;") then
      return .event (.wheel (s.startsWith "<64;"))
    if s.startsWith "<0;" && s.endsWith "m" then return .event .release
    let dragging := s.startsWith "<32;"
    if (dragging || s.startsWith "<0;") && s.endsWith "M" then
      if let [_, col, row] := (s.dropEnd 1).toString.splitOn ";" then
        if let some x := col.toNat? then
          if let some y := row.toNat? then
            if x > 0 && y > 0 then
              return .event (if dragging then .drag (x-1) (y-1) else .click (x-1) (y-1))
    return .idle

def poll (timeout : UInt32) : IO Poll := do
  let b ← readByte timeout
  match b.toNat with
  | 256 => return .idle
  | 257 | 3 => return .closed
  | 27 => escapeSequence
  | 9 => return .event (.key .tab)
  | 10 | 13 => return .event (.key .enter)
  | 8 | 127 => return .event (.key .backspace)
  | n =>
    if n < 32 then return .idle
    let mut bytes := ByteArray.empty.push b.toUInt8
    let extra := if n < 128 then 0 else if n < 224 then 1 else if n < 240 then 2 else 3
    for _ in [:extra] do
      let byte ← readByte 30
      if byte >= 256 then return .idle
      bytes := bytes.push byte.toUInt8
    if let some s := String.fromUTF8? bytes then
      if let some c := s.toList.head? then return .event (.key (.char c))
    return .idle

end Moonglow.Terminal
