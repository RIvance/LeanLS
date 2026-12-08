import LeanLS.Display.Style

namespace LeanLS.CLI

structure Options where
  layout : Option Layout := none
  long : Bool := false
  format : Format := .terminal
  columns : Option (List Column) := none
  headers : Option Bool := none
  bytes : Bool := false
  date : Option DateStyle := none
  classify : Bool := false
  icons : When := .auto
  iconTheme : IconTheme := .unicode
  color : When := .auto
  theme : ThemeChoice := .auto
  hyperlink : When := .never
  width : Option Nat := none
  fullPaths : Bool := false
  summary : Option Bool := none
  hidden : Bool := false
  recursive : Bool := false
  depth : Option Nat := none
  exclude : List String := []
  select : Selection := {}
  since : Option Nat := none
  older : Option Nat := none
  git : Option Bool := none
  explain : Bool := false
  sort : Option SortKey := none
  reverse : Bool := false
  dirsFirst : Bool := false
  oneFileSystem : Bool := false
  totalSize : Bool := false
  search : Search := .browse

inductive UsageError where
  | unknown (name : Path)
  | missing (flag value : String)
  | unexpected (flag : String)
  | invalid (value : Path) (expected : String)
  | conflict (message : String)

def UsageError.message : UsageError → String
  | .unknown name => s!"unknown option '{name.display}'"
  | .missing flag value => s!"{flag} needs {value}"
  | .unexpected flag => s!"{flag} takes no value"
  | .invalid value expected => s!"invalid value '{value.display}' (expected {expected})"
  | .conflict msg => msg

inductive ColorDepth where
  | mono | basic | indexed
  deriving BEq, Inhabited

structure Environment where
  tty : Bool
  style : Bool
  autoColor : Bool
  width : Nat
  now : Int
  colorDepth : ColorDepth

def Options.resolve (o : Options) (env : Environment) : Except UsageError (Scan × View) := do
  let layout := o.layout.getD (if env.tty then .grid else .lines)
  let recursive := o.recursive || layout == .tree || o.search != .browse
  let depth := o.depth.orElse fun _ => if recursive then none else some 1
  let ranked := o.search matches .top _
  let sort := o.sort.getD (if ranked || o.totalSize then .size else .natural)
  let kinds := if ranked && o.select.kinds.isEmpty then [if o.totalSize then Kind.directory else .file]
    else if o.search == .duplicates && o.select.kinds.isEmpty then [.file] else o.select.kinds
  if o.select.minSize.any (fun n => o.select.maxSize.any (· < n)) then
    throw (.conflict "--min-size exceeds --max-size")
  if o.since.any (fun d => o.older.any (d < ·)) then throw (.conflict "--older-than exceeds --since")
  if o.search == .duplicates && !kinds.isEmpty && !kinds.contains .file then
    throw (.conflict "--duplicates requires regular files")
  if o.search == .diff && depth == some 0 then
    throw (.conflict "--diff compares directory contents and needs depth ≥ 1")
  let columnGit := o.columns.any (·.contains .git)
  let requireGit := o.git == some true || o.explain || o.select.git != .any || columnGit
  if o.git == some false && requireGit then throw (.conflict "this Git query conflicts with --no-git")
  let color := o.color.enabled env.autoColor
  let interactive := o.format == .terminal && env.style
  let adaptiveLong := if interactive && o.long && o.columns.isNone then
      some (if o.bytes || sort == .size || o.totalSize then DirectoryMeasure.size else .items)
    else none
  let browse := o.search == .browse && o.columns.isNone && !o.explain
  let overview := interactive && browse && (o.long || layout != .lines)
  let summary := o.summary.getD overview
  let inlineGit := overview && !o.long && !o.totalSize && o.git != some true
  let needStatus := o.git == some true || columnGit || o.select.git == .changes || o.format == .json || o.long ||
    inlineGit || summary
  let enabled := o.git.getD (requireGit || o.format == .json || (o.format == .terminal && (color || needStatus)))
  let git := if !enabled then Git.Demand.off else if needStatus || recursive || o.totalSize ||
    depth.any (· > 1) then .status else .rules
  let cutoff := fun (seconds : Nat) => env.now - Int.ofNat (seconds * 1000000000)
  let select := { o.select with kinds, modifiedAfter := o.since.map cutoff, modifiedBefore := o.older.map cutoff }
  let countItems := o.format == .terminal && !o.totalSize &&
    (adaptiveLong == some .items || o.columns.any (·.contains .contents))
  let scan := {
    hidden := o.hidden, exclude := o.exclude, depth, oneFileSystem := o.oneFileSystem, totalSize := o.totalSize,
    childCountLimit := if countItems then some 1000 else none,
    git, requireGit,
    explain := o.explain, select, sort, reverse := o.reverse, dirsFirst := o.dirsFirst, search := o.search : Scan
  }
  let implicitSize := (ranked || o.totalSize) && !o.long
  let columns := o.columns.orElse fun _ =>
    if implicitSize then
      let change := if o.search == .diff then [Column.change] else []
      some (change ++ (if o.git == some true then [.git] else []) ++ [.size, .name])
    else none
  let flatRecursion := layout != .tree && depth != some 1 && depth != some 0
  let paths := o.fullPaths || (o.search != .diff && (o.search != .browse || flatRecursion))
  let view := {
    layout := if o.search != .browse || o.explain then (if layout == .grid then .lines else layout) else layout,
    format := o.format, long := o.long || o.columns.isSome, adaptiveLong, columns,
    gitColumn := o.git == some true, inlineGit,
    headers := o.headers.getD (interactive && (o.long || o.columns.isSome || implicitSize ||
      o.git == some true || o.search == .diff)),
    bytes := o.bytes, date := o.date.getD (if interactive then .smart else .iso), classify := o.classify,
    icons := if o.icons.enabled env.style then some o.iconTheme else none, color,
    hyperlink := o.hyperlink.enabled env.style, summary, width := o.width.getD env.width, fullPaths := paths : View
  }
  return (scan, view)

inductive Action where
  | set (f : Options → Options)
  | help | version | noConfig
  | source (path : Path)
  | operand (path : Path)

inductive Parameter where
  | switch (action : Action)
  | value (metavar : String) (parse : Path → Except UsageError Action)
  | whenMode (set : When → Options → Options)

structure Flag where
  names : List String
  parameter : Parameter
  description : String

private def switch (names : List String) (doc : String) (set : Options → Options) : Flag :=
  ⟨names, .switch (.set set), doc⟩

private def arg
  (names : List String) (metavar doc : String) (update : String → Option (Options → Options))
: Flag :=
  ⟨names, .value metavar (fun p => do
    let some f := (String.fromUTF8? p.bytes).bind update | throw (.invalid p metavar)
    return .set f), doc⟩

private def choice {α : Type} (choices : List (String × α)) (s : String) : Option α :=
  (choices.find? (·.1 == s)).map Prod.snd

private def positive (s : String) : Option Nat := s.toNat?.filter (· > 0)

private def quantity (units : List (String × Nat)) (s : String) : Option Nat := do
  let digits := s.takeWhile Char.isDigit
  let magnitude ← digits.toString.toNat?
  let unit ← choice units (s.dropWhile Char.isDigit).toString.toLower
  return magnitude * unit

private def sizeValue (s : String) : Option Nat :=
  quantity ([("", 1), ("b", 1)] ++ ["k", "m", "g", "t", "p", "e"].zipIdx.flatMap (fun (unit, i) =>
    [(unit, 1024 ^ (i + 1)), (unit ++ "ib", 1024 ^ (i + 1)), (unit ++ "b", 1000 ^ (i + 1))])) s

private def ageValue := quantity [("s", 1), ("m", 60), ("h", 3600), ("d", 86400), ("w", 604800)]

private def parseKinds (s : String) : Option (List Kind) :=
  (s.splitOn ",").mapM (choice [
    ("file", Kind.file), ("dir", .directory), ("directory", .directory), ("link", .link),
    ("fifo", .fifo), ("socket", .socket), ("block", .block), ("character", .character), ("other", .other)
  ])

private def parseSort := choice [
  ("natural", SortKey.natural), ("name", .name), ("extension", .extension), ("size", .size), ("allocated", .allocated),
  ("modified", .modified), ("accessed", .accessed), ("changed", .changed), ("type", .kind), ("inode", .inode)
]

def whenValue := choice [("auto", When.auto), ("always", .always), ("never", .never)]

private def gitFilter (v : GitFilter) (o : Options) : Options :=
  let selection := if o.select.git == .changes && v == .visible then .changes else v
  { o with select.git := selection }

private def display : List Flag := [
  switch ["-1", "--oneline"] "One name per line (the default in pipes)" fun o => { o with layout := some .lines },
  switch ["-G", "--grid"] "Fit names across the terminal" fun o => { o with layout := some .grid },
  switch ["-l", "--long"] "Show permissions, ownership, size or item count, time and Git status"
    fun o => { o with long := true },
  switch ["-T", "--tree"] "Draw the hierarchy, keeping ancestors of matches" fun o => { o with layout := some .tree },
  switch ["-R", "--recursive"] "List paths recursively" fun o => { o with recursive := true },
  arg ["-L", "--depth"] "N" "Limit depth (0 lists operands, 1 lists their children)" fun s => do
    let n ← s.toNat?
    return fun o => { o with depth := some n },
  switch ["-d", "--directory"] "List the operands themselves" fun o => { o with depth := some 0 },
  arg ["--columns"] "FIELD,..." "Choose long columns in display order" fun s => do
    let cols ← (s.splitOn ",").mapM Column.ofKey
    return fun o => { o with columns := some cols },
  switch ["-H", "--header"] "Label the columns (automatic in terminal tables)" fun o => { o with headers := some true },
  switch ["--no-header"] "Hide column labels" fun o => { o with headers := some false },
  switch ["-F", "--classify"] "Append / @ * | = type indicators" fun o => { o with classify := true },
  switch ["--bytes"] "Show exact byte counts" fun o => { o with bytes := true },
  arg ["--date"] "smart|iso|relative|unix" "Choose the time format (smart in terminals)" fun s => do
    let d ← choice [("smart", DateStyle.smart), ("iso", .iso), ("relative", .relative), ("unix", .unix)] s
    return fun o => { o with date := some d },
  ⟨["--color"], .whenMode (fun v o => { o with color := v }), "Color names, sizes, dates and Git status"⟩,
  arg ["--theme"] "auto|dark|light|high-contrast|terminal" "Choose a background-aware color palette" fun s => do
    let theme ← choice [("auto", ThemeChoice.auto), ("dark", .dark), ("light", .light),
      ("high-contrast", .highContrast), ("terminal", .terminal)] s
    return fun o => { o with theme },
  ⟨["--icons"], .whenMode (fun v o => { o with icons := v }), "Show file icons (automatic in terminals)"⟩,
  arg ["--icon-theme"] "unicode|nerd" "Choose standard Unicode or Nerd Font icons" fun s => do
    let theme ← choice [("unicode", IconTheme.unicode), ("nerd", .nerd)] s
    return fun o => { o with iconTheme := theme },
  ⟨["--hyperlink"], .whenMode (fun v o => { o with hyperlink := v }), "Link names to local file URIs"⟩,
  arg ["-w", "--width"] "N" "Set the terminal width for grids and long listings" fun s => do
    let n ← positive s
    return fun o => { o with width := some n },
  switch ["--full-paths"] "Print each path with its operand prefix" fun o => { o with fullPaths := true },
  switch ["--summary"] "Summarize the visible entries, file bytes and Git changes"
    fun o => { o with summary := some true },
  switch ["--no-summary"] "Hide the listing summary" fun o => { o with summary := some false }
]

private def selection : List Flag := [
  switch ["-a", "-A", "--all"] "Include hidden names" fun o => { o with hidden := true },
  arg ["--match"] "GLOB" "Select matching basenames (repeat for alternatives)" fun s =>
    some fun o => { o with select.names := s :: o.select.names },
  arg ["-I", "--exclude"] "GLOB" "Skip matching basenames and their descendants" fun s =>
    some fun o => { o with exclude := s :: o.exclude },
  arg ["--type"] "KIND,..." "Select file, dir, link, fifo, socket, block, character or other" fun s => do
    let kinds ← parseKinds s
    return fun o => { o with select.kinds := kinds },
  arg ["--min-size"] "SIZE" "Select entries at least this large (e.g. 4KiB, 2MB)" fun s => do
    let n ← sizeValue s
    return fun o => { o with select.minSize := some n },
  arg ["--max-size"] "SIZE" "Select entries at most this large" fun s => do
    let n ← sizeValue s
    return fun o => { o with select.maxSize := some n },
  arg ["--since"] "AGE" "Modified in the past N seconds, minutes, hours, days or weeks" fun s => do
    let n ← ageValue s
    return fun o => { o with since := some n },
  arg ["--older-than"] "AGE" "Modified at least this long ago (e.g. 30d)" fun s => do
    let n ← ageValue s
    return fun o => { o with older := some n },
  arg ["-s", "--sort"] "KEY"
    "Sort by natural, name, extension, size, allocated, modified, accessed, changed, type or inode"
    fun s => do
      let key ← parseSort s
      return fun o => { o with sort := some key },
  switch ["-S"] "Largest first" fun o => { o with sort := some .size },
  switch ["-t"] "Newest modification first" fun o => { o with sort := some .modified },
  switch ["-r", "--reverse"] "Reverse the selected order" fun o => { o with reverse := true },
  switch ["--group-dirs", "--group-directories-first"] "Keep directories first" fun o => { o with dirsFirst := true }
]

private def worktree : List Flag := [
  switch ["--git"] "Show index and worktree status, with changed-path counts on directories"
    fun o => { o with git := some true },
  switch ["--no-git"] "Skip Git integration" fun o => { o with git := some false },
  switch ["--no-ignored", "--git-ignore"] "Prune Git-ignored entries" (gitFilter .visible),
  switch ["--ignored"] "Select Git-ignored entries" (gitFilter .ignored),
  switch ["--changes"] "Select changed or untracked entries and changed directories" (gitFilter .changes),
  switch ["--explain-ignore"] "Show the source, line and pattern of each matching ignore rule"
    fun o => { o with explain := true }
]

private def inventory : List Flag := [
  switch ["-x", "--one-file-system"] "Stay on each operand’s filesystem when descending"
    fun o => { o with oneFileSystem := true },
  switch ["--diff"] "Compare two directory trees by contents, link targets and permissions"
    fun o => { o with search := .diff },
  switch ["--du"] "Sum regular-file bytes below directories and sort largest first"
    fun o => { o with totalSize := true },
  arg ["--top"] "N" "Rank N matches across all operands (files by default, directories with --du)" fun s => do
    let n ← positive s
    return fun o => { o with search := .top n },
  switch ["--duplicates"] "Group byte-identical files, counting hard links once"
    fun o => { o with search := .duplicates },
  switch ["--json"] "Write a JSON array of selected entries and metadata" fun o => { o with format := .json },
  switch ["-0", "--zero"] "Write exact paths separated by NUL" fun o => { o with format := .zero },
  ⟨["--files0-from"], .value "FILE" (fun path => .ok (.source path)), "Read NUL-delimited operands (- for stdin)"⟩,
  ⟨["--no-config"], .switch .noConfig, "Use built-in defaults"⟩,
  ⟨["-h", "--help"], .switch .help, "Show this help"⟩,
  ⟨["-V", "--version"], .switch .version, "Show the version"⟩
]

def flagGroups := [
  ("Display", display), ("Selection and order", selection), ("Git", worktree), ("Inventory and I/O", inventory)
]

end LeanLS.CLI
