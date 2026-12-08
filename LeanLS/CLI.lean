import LeanLS.CLI.Parser
import LeanLS.Display.Terminal
import LeanLS.Display.Machine
import Std.Time.DateTime.Timestamp

namespace LeanLS.CLI

private def configuration : IO Options := do
  let xdg ← IO.getEnv "XDG_CONFIG_HOME"
  let base ← match xdg.filter (!·.isEmpty) with
    | some dir => pure (some (Path.ofString dir))
    | none => returnBase <$> IO.getEnv "HOME"
  let some dir := base | return {}
  let path := dir.join (Path.ofString "leanls/options")
  let bytes ← try Platform.readFile path catch e =>
    if e matches .noFileOrDirectory .. then return {}
    throw (IO.userError s!"{path.display}: {e}")
  let parsed : Except String Options := do
    let some text := String.fromUTF8? bytes | throw "expected UTF-8 options"
    if text.contains '\x00' then throw "option contains a NUL byte"
    let lines := (text.splitOn "\n").map (·.trimAscii.toString)
    let args := lines.filter (fun s => !s.isEmpty && !s.startsWith "#")
    let actions ← (parse (args.map Path.ofString)).mapError UsageError.message
    actions.foldlM (fun o (a : Action) => match a with
      | .set f => pure (f o)
      | _ => throw "expected listing options, one argument per line") ({} : Options)
  match parsed with
  | .ok o => return o
  | .error e => throw (IO.userError s!"{path.display}: {e}")
where
  returnBase (home : Option String) := home.map fun dir => (Path.ofString dir).join (Path.ofString ".config")

private def operands (actions : Array Action) : IO (List Path) := do
  let mut paths := #[]
  let mut hasSource := false
  for action in actions do
    match action with
    | .operand p => paths := paths.push p
    | .source source =>
      hasSource := true
      let bytes ← if source == Path.ofString "-" then (← IO.getStdin).readBinToEnd else
        try Platform.readFile source catch e => throw (IO.userError s!"{source.display}: {e}")
      let names := Path.splitNul bytes
      if names.any (·.isEmpty) then throw (IO.userError s!"{source.display}: empty path in operand list")
      paths := paths ++ names.toArray.map Path.mk
    | _ => pure ()
  return if !hasSource && paths.isEmpty then [Path.dot] else paths.toList

private def environment (out : IO.FS.Stream) : IO Environment := do
  let tty ← out.isTty
  let style := tty && (← IO.getEnv "TERM") != some "dumb"
  let autoColor := style && ((← IO.getEnv "NO_COLOR").getD "").isEmpty
  let detected ← Platform.terminalWidth
  let width := ((← IO.getEnv "COLUMNS").bind String.toNat?).filter (· > 0)
  let now := (← Std.Time.Timestamp.now).toNanosecondsSinceUnixEpoch.val
  return ⟨tty, style, autoColor, width.getD (if detected == 0 then 80 else detected), now⟩

private def usage (error : UsageError) : IO UInt32 := do
  IO.eprintln s!"lls: {error.message}\nTry 'lls --help' for usage."
  return 2

private def reason : IO.Error → String
  | .noFileOrDirectory .. => "no such file or directory"
  | e => toString e

private def execute (args : List String) : IO UInt32 := do
  let actions ← match parse (← Platform.arguments args) with
    | .ok actions => pure actions
    | .error e => return ← usage e
  if actions.any (· matches .help) then IO.println help; return 0
  if actions.any (· matches .version) then IO.println "leanls 0.1.0"; return 0
  let defaults ← if actions.any (· matches .noConfig) then pure {} else
    try configuration catch e => IO.eprintln s!"lls: {e}"; return 2
  let options := actions.foldl (fun o a => if let .set f := a then f o else o) defaults
  Platform.initLocale
  let out ← IO.getStdout
  let env ← environment out
  let (scan, view) ← match options.resolve env with
    | .ok request => pure request
    | .error e => return ← usage e
  let paths ← operands actions
  if scan.search == .diff && paths.length != 2 then return ← usage (.conflict "--diff requires two directory operands")
  let (results, issues) ← inventory scan paths
  let groups := sections scan view results
  for issue in issues do IO.eprintln s!"lls: {issue.path.display}: {issue.operation}: {reason issue.cause}"
  try
    if view.format == .terminal then
      let palette ← if view.color then do
          let value ← IO.getEnv "LS_COLORS"
          pure (Palette.fromEnv (value.getD ""))
        else pure {}
      let cwd ← if view.hyperlink then Platform.realPath Path.dot else pure Path.dot
      Terminal.write ⟨view, palette, cwd, env.now⟩ out groups
    else writeMachine out view.format groups
    out.flush
  catch e =>
    -- A downstream reader such as head has finished its selection.
    unless e matches .resourceVanished 32 _ do throw e
  return if issues.isEmpty then 0 else 1

def run (args : List String) : IO UInt32 := do
  try execute args catch e =>
    IO.eprintln s!"lls: {e}"
    return 1

end LeanLS.CLI
