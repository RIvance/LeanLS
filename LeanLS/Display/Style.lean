import LeanLS.Display.FileStyle

namespace LeanLS

inductive When where
  | auto | always | never
  deriving BEq, Inhabited

def When.enabled (w : When) (automatic : Bool) : Bool := w == .always || (w == .auto && automatic)

inductive Layout where
  | lines | grid | tree
  deriving BEq, Inhabited

inductive Format where
  | terminal | json | zero
  deriving BEq, Inhabited

inductive DateStyle where
  | smart | iso | relative | unix
  deriving BEq, Inhabited

inductive Column where
  | change | git | mode | octal | links | owner | user | group | uid | gid | inode
  | size | contents | allocated | modified | accessed | changed | name
  deriving BEq, Inhabited

def Column.key : Column → String
  | .change => "change"
  | .git => "git"
  | .mode => "mode"
  | .octal => "octal"
  | .links => "links"
  | .owner => "owner"
  | .user => "user"
  | .group => "group"
  | .uid => "uid"
  | .gid => "gid"
  | .inode => "inode"
  | .size => "size"
  | .contents => "contents"
  | .allocated => "allocated"
  | .modified => "modified"
  | .accessed => "accessed"
  | .changed => "changed"
  | .name => "name"

def Column.all : List Column := [
  .change, .git, .mode, .octal, .links, .owner, .user, .group, .uid, .gid, .inode, .size, .contents, .allocated,
  .modified, .accessed, .changed, .name
]

def Column.ofKey (key : String) : Option Column := Column.all.find? (·.key == key)

def Column.title : Column → String
  | .contents => "SIZE / ITEMS"
  | column => column.key.toUpper

def Column.numeric : Column → Bool
  | .size | .contents | .allocated | .uid | .gid | .links | .inode => true
  | _ => false

inductive DirectoryMeasure where
  | size | items
  deriving BEq, Inhabited

structure View where
  layout : Layout := .lines
  format : Format := .terminal
  long : Bool := false
  /-- When present, choose the long columns to fit the terminal and use this measure for directories. -/
  adaptiveLong : Option DirectoryMeasure := none
  columns : Option (List Column) := none
  gitColumn : Bool := false
  inlineGit : Bool := false
  headers : Bool := false
  bytes : Bool := false
  date : DateStyle := .iso
  classify : Bool := false
  icons : Option IconTheme := none
  color : Bool := false
  hyperlink : Bool := false
  summary : Bool := false
  width : Nat := 80
  fullPaths : Bool := false
  deriving Inhabited

structure Cell where
  text : String
  width : Nat
  deriving Inhabited

namespace Cell

def plain (text : String) : Cell := ⟨text, Platform.cellWidth text⟩

instance : Append Cell := ⟨fun a b => ⟨a.text ++ b.text, a.width + b.width⟩⟩

def paint (cell : Cell) (enabled : Bool) (sgr : String) : Cell :=
  if enabled && !sgr.isEmpty && !cell.text.isEmpty then
    { cell with text := "\x1b[" ++ sgr ++ "m" ++ cell.text ++ "\x1b[0m" }
  else cell

def linked (cell : Cell) (absolute : Path) : Cell :=
  { cell with text := "\x1b]8;;" ++ absolute.fileURI ++ "\x1b\\" ++ cell.text ++ "\x1b]8;;\x1b\\" }

def pad (c : Cell) (width : Nat) (rightAlign : Bool) : String :=
  let spaces := String.ofList (List.replicate (width - c.width) ' ')
  if rightAlign then spaces ++ c.text else c.text ++ spaces

end Cell

def indicator (info : FileInfo) : String :=
  match info.kind with
  | .directory => "/"
  | .link => "@"
  | .fifo => "|"
  | .socket => "="
  | .file => if info.executable then "*" else ""
  | _ => ""

def permissions (info : FileInfo) : String := Id.run do
  let kind := match info.kind with
    | .directory => 'd'
    | .link => 'l'
    | .fifo => 'p'
    | .socket => 's'
    | .block => 'b'
    | .character => 'c'
    | .file => '-'
    | .other => '?'
  let triplet := fun (shift special : Nat) (on off : Char) =>
    let bit := fun n => (info.mode &&& (n <<< shift)) != 0
    let execute := if (info.mode &&& special) != 0 then (if bit 1 then on else off) else (if bit 1 then 'x' else '-')
    String.ofList [if bit 4 then 'r' else '-', if bit 2 then 'w' else '-', execute]
  return String.singleton kind ++ triplet 6 0o4000 's' 'S' ++ triplet 3 0o2000 's' 'S' ++ triplet 0 0o1000 't' 'T'

def permissionCell (info : FileInfo) (color : Bool) : Cell :=
  let mode := permissions info
  if !color then .plain mode else
    mode.foldl (fun cell c =>
      let sgr := match c with
        | 'r' => "32"
        | 'w' => "33"
        | 'x' => "31"
        | 's' | 'S' | 't' | 'T' => "1;35"
        | '-' => "2"
        | _ => "1"
      cell ++ (Cell.plain (String.singleton c)).paint true sgr
    ) (Cell.plain "")

def octalMode (mode : Nat) : String :=
  let digits := Nat.toDigits 8 (mode % 0o10000)
  String.ofList (List.replicate (4 - digits.length) '0' ++ digits)

def humanSize (n : Nat) : String := Id.run do
  let units := [(1024 ^ 6, "EiB"), (1024 ^ 5, "PiB"), (1024 ^ 4, "TiB"), (1024 ^ 3, "GiB"),
    (1024 ^ 2, "MiB"), (1024, "KiB")]
  let some (scale, unit) := units.find? (fun (k, _) => k ≤ n) | return s!"{n} B"
  let tenths := (n * 10 + scale / 2) / scale
  return if tenths % 10 == 0 then s!"{tenths / 10} {unit}" else s!"{tenths / 10}.{tenths % 10} {unit}"

def sizeCell (bytes : Nat) (exact color : Bool) : Cell :=
  let style := if bytes == 0 then "2" else if bytes < 1024 then "" else if bytes < 1024 ^ 2 then "36"
    else if bytes < 1024 ^ 3 then "1;33" else "1;31"
  (Cell.plain (if exact then toString bytes else humanSize bytes)).paint color style

private def relativeTime (seconds : Int) : String := Id.run do
  let age := seconds.natAbs
  if age == 0 then return "now"
  let units := [(31536000, "y"), (604800, "w"), (86400, "d"), (3600, "h"), (60, "m"), (1, "s")]
  let (scale, unit) := (units.find? (fun (k, _) => k ≤ age)).get!
  return if seconds < 0 then s!"in {age / scale}{unit}" else s!"{age / scale}{unit} ago"

def dateCell (format : DateStyle) (now time : Int) (color : Bool) : IO Cell := do
  let age := (now - time).tdiv 1000000000
  let seconds := time / 1000000000
  let label ← match format with
    | .unix => pure (toString seconds)
    | .relative => pure (relativeTime age)
    | .smart | .iso =>
      if format == .smart && age < 604800 then pure (relativeTime age)
      else try Platform.localTime seconds.toInt64 catch _ => pure s!"@{seconds}"
  let style := if age < 0 then "1;35" else if age < 3600 then "1;32" else if age < 86400 then "32"
    else if age < 604800 then "36" else "2"
  return (Cell.plain label).paint color style

end LeanLS
