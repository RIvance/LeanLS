import LeanLS.CLI.Options

namespace LeanLS.CLI

private def flags := flagGroups.flatMap Prod.snd

private def lookup (name : Path) : Except UsageError Flag := do
  let some key := String.fromUTF8? name.bytes | throw (.unknown name)
  let some flag := flags.find? (·.names.contains key) | throw (.unknown name)
  return flag

private def consume
  (name : Path) (parameter : Parameter) (attached : Option Path) (rest : List Path)
: Except UsageError (Action × List Path) := do
  match parameter with
  | .switch action =>
    if attached.isSome then throw (.unexpected name.display)
    return (action, rest)
  | .value metavar parse =>
    if let some v := attached then return (← parse v, rest)
    let v :: tail := rest | throw (.missing name.display metavar)
    return (← parse v, tail)
  | .whenMode set =>
    if let some v := attached then
      let some mode := (String.fromUTF8? v.bytes).bind whenValue | throw (.invalid v "always, auto or never")
      return (.set (set mode), rest)
    if let v :: tail := rest then
      if let some mode := (String.fromUTF8? v.bytes).bind whenValue then return (.set (set mode), tail)
    return (.set (set .always), rest)

private def shortFlags
  (arg : Path) (i : Nat) (actions : Array Action) (rest : List Path)
: Except UsageError (Array Action × List Path) := do
  if h : i < arg.bytes.size then
    let name := Path.mk ("-".toUTF8.push arg.bytes[i])
    let flag ← lookup name
    if let .switch action := flag.parameter then shortFlags arg (i + 1) (actions.push action) rest
    else
      let attached := if i + 1 < arg.bytes.size then some ⟨arg.bytes.extract (i + 1) arg.bytes.size⟩ else none
      let (action, tail) ← consume name flag.parameter attached rest
      return (actions.push action, tail)
  else return (actions, rest)

partial def parse (args : List Path) (actions : Array Action := #[]) : Except UsageError (Array Action) := do
  let arg :: rest := args | return actions
  if arg == Path.ofString "--" then return actions ++ rest.toArray.map Action.operand
  if arg.bytes.size <= 1 || arg.bytes[0]! != 45 then return ← parse rest (actions.push (.operand arg))
  if arg.bytes[1]! == 45 then
    let stop := arg.bytes.findIdx? (· == 61)
    let name := Path.mk (arg.bytes.extract 0 (stop.getD arg.bytes.size))
    let value := stop.map fun i => Path.mk (arg.bytes.extract (i + 1) arg.bytes.size)
    let flag ← lookup name
    let (action, tail) ← consume name flag.parameter value rest
    parse tail (actions.push action)
  else
    let (next, tail) ← shortFlags arg 1 actions rest
    parse tail next

def help : String := Id.run do
  let mut lines := #["leanls — a Git-aware directory listing", "", "Usage: lls [OPTIONS] [--] [PATH ...]"]
  for (group, specs) in flagGroups do
    lines := (lines.push "").push group
    for flag in specs do
      let param := match flag.parameter with
        | .switch _ => ""
        | .value metavar _ => " " ++ metavar
        | .whenMode _ => "[=WHEN]"
      let names := String.intercalate ", " flag.names ++ param
      let padding := String.ofList (List.replicate (max 2 (30 - names.length)) ' ')
      lines := lines.push ("  " ++ names ++ padding ++ flag.description)
  lines := lines ++ #["", "WHEN accepts always, auto or never. A bare decoration flag enables it.",
    "Available columns", "  " ++ String.intercalate ", " (Column.all.map Column.key)
  ]
  return String.intercalate "\n" lines.toList

end LeanLS.CLI
