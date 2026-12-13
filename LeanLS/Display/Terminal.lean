import LeanLS.Display.Rows

namespace LeanLS

structure Terminal where
  view : View
  colors : ColorScheme
  dircolors : DirColors
  cwd : Path
  now : Int

private def gitCell (colors : ColorScheme) (mark : Option Git.Mark) : Cell := Id.run do
  let paint := fun text face => (Cell.plain text).paint colors face
  let some m := mark | return paint "–" .muted
  if m.status.conflicted then return paint m.status.code (.bold .red)
  match m.status with
  | .clean => return if m.below > 0 then paint s!"~{m.below}" (.ink .amber) else paint "·" .muted
  | .ignored => return paint "!!" .ignored
  | .untracked => return paint "??" (.ink .violet)
  | .tracked i w _ =>
    return paint (String.singleton i.char) (.ink .green) ++ paint (String.singleton w.char) (.ink .amber)

private def Terminal.name (t : Terminal) (r : Row) : Cell := Id.run do
  let e := r.entry
  let usePath := t.view.fullPaths || e.depth == 0
  let path := match r.compared with
    | some c => if t.view.fullPaths then e.path else if t.view.layout == Layout.tree then e.name else c.relative
    | none => if usePath then e.path else e.name
  let suffix := if t.view.classify then indicator e.info else ""
  let mut name := Cell.plain (path.display ++ suffix)
  if t.view.icons.isSome || t.colors.enabled then
    let style := t.dircolors.appearance e
    if let some theme := t.view.icons then
      let glyph := Cell.plain (style.icon theme)
      let width := if theme == .unicode then 2 else 1
      name := Cell.plain (glyph.pad width false ++ " ") ++ name
    name := name.paint t.colors (if r.contextOnly then .muted else style.face)
  if t.view.hyperlink then name := name.linked (t.cwd.join e.path)
  let guide := (Cell.plain r.branches).paint t.colors .muted
  let mut result := guide ++ name
  if t.view.inlineGit then
    if let some m := e.git then
      if m.status != .clean || m.below > 0 then
        let code := gitCell t.colors (some m)
        let badge := if m.status matches .tracked .. then
            (Cell.plain "[").paint t.colors .muted ++ code ++ (Cell.plain "]").paint t.colors .muted
          else code
        result := result ++ Cell.plain " " ++ badge
  if t.view.long then
    if let some link := e.link then
      let (style, note) : Face × String := match link.health with
        | .present => (.muted, "")
        | .broken => (.ink .red, " [broken]")
        | .inaccessible => (.ink .amber, " [inaccessible]")
      result := result.annotate ((Cell.plain (" → " ++ link.target.display ++ note)).paint t.colors style)
    if let some (Git.Status.tracked _ _ (some source)) := e.git.map (·.status) then
      result := result.annotate ((Cell.plain ("  ← " ++ source.display)).paint t.colors .muted)
  if let some rule := e.git.bind (·.rule) then
    let note := s!"  ← {rule.source.display}:{rule.line}  {rule.pattern.display}"
    result := result.annotate ((Cell.plain note).paint t.colors .muted)
  return result

private def identityNames (rows : Array Row) (group : Bool) : IO (Std.HashMap Nat String) := do
  let ids := rows.foldl (fun set r => set.insert (if group then r.entry.info.gid else r.entry.info.uid))
    ({} : Std.HashSet Nat)
  let mut names := {}
  for id in ids do
    let name ← try Platform.nameForId id.toUInt64 group catch _ => pure none
    names := names.insert id ((name.map Path.display).getD (toString id))
  return names

private def itemsCell (count : Option (Except IO.Error ChildCount)) (colors : ColorScheme) : Cell :=
  let (label, style) : String × Face := match count with
    | some (.ok (.exact 0)) => ("empty", .muted)
    | some (.ok (.exact 1)) => ("1 item", .ink .blue)
    | some (.ok (.exact n)) => (s!"{n} items", .ink .blue)
    | some (.ok (.moreThan n)) => (s!"{n}+ items", .bold .blue)
    | some (.error _) => ("?", .ink .amber)
    | none => ("–", .muted)
  (Cell.plain label).paint colors style

private def Terminal.cell
  (t : Terminal) (users groups : Std.HashMap Nat String) (r : Row) (column : Column)
: IO Cell := do
  let e := r.entry
  let s := e.info
  let size := fun n => sizeCell n t.view.bytes t.colors
  let paint := fun text face => (Cell.plain text).paint t.colors face
  match column with
  | .name => return t.name r
  | .change =>
    let some c := r.compared | return Cell.plain "–"
    let color : Face := match c.difference with
      | .added _ => .ink .green
      | .removed _ => .ink .red
      | .both _ _ _ => .ink .amber
    return (Cell.plain c.difference.label).paint t.colors color
  | .git => return gitCell t.colors e.git
  | .mode => return permissionCell s t.colors
  | .octal => return Cell.plain (octalMode s.mode)
  | .links => return paint (toString s.links) (if s.kind != .directory && s.links > 1 then .bold .violet else .muted)
  | .owner => return paint users[s.uid]! (.ink .gold) ++ paint ":" .muted ++ paint groups[s.gid]! (.ink .teal)
  | .user => return paint users[s.uid]! (.ink .gold)
  | .group => return paint groups[s.gid]! (.ink .teal)
  | .uid => return Cell.plain (toString s.uid)
  | .gid => return Cell.plain (toString s.gid)
  | .inode => return Cell.plain (toString s.inode)
  | .size | .contents =>
    if column == .contents && s.kind == .directory && e.total == .unmeasured then
      return itemsCell e.childCount t.colors
    return (e.size.map size).getD (paint "?" .muted)
  | .allocated => return size s.allocated
  | .modified => dateCell t.view.date t.now s.modified t.colors
  | .accessed => dateCell t.view.date t.now s.accessed t.colors
  | .changed => dateCell t.view.date t.now s.changed t.colors

private def Terminal.columns (t : Terminal) (rows : Array Row) : Array Column := Id.run do
  if let some custom := t.view.columns then return custom.toArray
  let git := if t.view.gitColumn || (t.view.long && rows.any (·.entry.git.isSome)) then #[Column.git] else #[]
  let change := if rows.any (·.compared.isSome) then #[Column.change] else #[]
  if let some measure := t.view.adaptiveLong then
    let hardLinks := rows.any fun r => r.entry.info.kind != .directory && r.entry.info.links > 1
    let links := if hardLinks then #[.links] else #[]
    let sizeColumn := if measure == .items then Column.contents else .size
    return change ++ #[.mode] ++ links ++ #[.owner, sizeColumn, .modified] ++ git ++ #[.name]
  let basic := if t.view.long then #[.mode, .links, .user, .group, .size, .modified, .name] else #[.name]
  return change ++ git ++ basic

private def tableLayout
  (view : View) (columns : Array Column) (widths : Array Nat) (records : Array (Array Cell))
: Array Nat × String := Id.run do
  let all := Array.range columns.size
  if view.adaptiveLong.isNone then return (all, "  ")
  let some name := columns.findIdx? (· == .name) | return (all, "  ")
  let widthOf := fun column => (columns.findIdx? (· == column)).map (fun i => widths[i]! + 1)
  let change := (widthOf .change).getD 0
  let size := (widthOf .contents <|> widthOf .size).getD 0
  -- Allow annotations to wrap when fitting them would crowd out the last detail column.
  let fixed := change + min size ((widthOf .git).getD size)
  let reserve := records.foldl (fun n cells =>
    let cell := cells[name]!
    let w := if fixed + cell.width ≤ view.width then cell.width else cell.labelWidth.getD cell.width
    if change + w ≤ view.width then max n w else n) (min 14 widths[name]!)
  let mut used := reserve + change
  let mut keep := [Column.name, .change]
  for column in [Column.size, .contents, .git, .modified, .mode, .links, .owner] do
    if let some cost := widthOf column then
      if used + cost ≤ view.width then
        keep := column :: keep
        used := used + cost
  let visible := all.filter (keep.contains columns[·]!)
  let separator := if used + (visible.size - 1) ≤ view.width then "  " else " "
  return (visible, separator)

private def tableLine
  (cells : Array Cell) (widths : Array Nat) (columns : Array Column) (visible : Array Nat) (separator : String)
: String :=
  String.intercalate separator (visible.mapIdx fun pos i =>
    let right := columns[i]!.numeric
    if pos + 1 == visible.size && !right then cells[i]!.text else cells[i]!.pad widths[i]! right).toList

private def Terminal.table
  (t : Terminal) (out : IO.FS.Stream) (rows : Array Row) (columns : Array Column)
: IO Unit := do
  let users ← if columns.contains .user || columns.contains .owner then identityNames rows false else pure {}
  let groups ← if columns.contains .group || columns.contains .owner then identityNames rows true else pure {}
  let mut records := #[]
  if t.view.headers then
    records := records.push (columns.map fun c => (Cell.plain c.title).paint t.colors (.bold .sky))
  for row in rows do records := records.push (← columns.mapM (t.cell users groups row))
  let widths := records.foldl (fun w cells => w.zipWith (fun n c => max n c.width) cells)
    (Array.replicate columns.size 0)
  let (visible, separator) := tableLayout t.view columns widths records
  for cells in records do out.putStrLn (tableLine cells widths columns visible separator)

private def gridWidths (cells : Array Cell) (count : Nat) : Array Nat :=
  cells.zipIdx.foldl (fun w (cell, i) => w.modify (i % count) (max cell.width)) (Array.replicate count 0)

private def grid (out : IO.FS.Stream) (cells : Array Cell) (available : Nat) : IO Unit := do
  if cells.isEmpty then return
  let narrowest := cells.foldl (fun n c => min n c.width) cells[0]!.width
  let mut count := max 1 (min cells.size ((available + 2) / (narrowest + 2)))
  let mut widths := gridWidths cells count
  while count > 1 && widths.foldl (· + ·) 0 + 2 * (count - 1) > available do
    count := count - 1
    widths := gridWidths cells count
  let mut line := ""
  for i in [:cells.size] do
    let col := i % count
    if col + 1 == count || i + 1 == cells.size then
      out.putStrLn (line ++ cells[i]!.text)
      line := ""
    else line := line ++ cells[i]!.pad widths[col]! false ++ "  "

private structure Totals where
  files : Nat := 0
  directories : Nat := 0
  links : Nat := 0
  other : Nat := 0
  bytes : Nat := 0
  staged : Nat := 0
  unstaged : Nat := 0
  conflicts : Nat := 0
  untracked : Nat := 0
  ignored : Nat := 0

private def Totals.add (totals : Totals) (row : Row) : Totals := Id.run do
  if row.contextOnly then return totals
  let e := row.entry
  let next := match e.info.kind with
    | .file => { totals with files := totals.files + 1, bytes := totals.bytes + e.info.size }
    | .directory => { totals with directories := totals.directories + 1 }
    | .link => { totals with links := totals.links + 1 }
    | _ => { totals with other := totals.other + 1 }
  let some m := e.git | return next
  if m.status.conflicted then return { next with conflicts := next.conflicts + 1 }
  match m.status with
  | .tracked i w _ => return { next with
      staged := next.staged + (if i == .same then 0 else 1), unstaged := next.unstaged + (if w == .same then 0 else 1)
    }
  | .untracked => return { next with untracked := next.untracked + 1 }
  | .ignored => return { next with ignored := next.ignored + 1 }
  | .clean => return next

private def Totals.labels (t : Totals) (view : View) (colors : ColorScheme) : List (List Cell) := Id.run do
  let label := fun (n : Nat) (one many : String) (style : Face) =>
    if n == 0 then [] else [(Cell.plain s!"{n} {if n == 1 then one else many}").paint colors style]
  let entries := label t.files "file" "files" .plain ++ label t.directories "directory" "directories" (.ink .blue) ++
    label t.links "link" "links" (.ink .teal) ++ label t.other "other" "other" .plain
  if entries.isEmpty then return [[(Cell.plain "0 entries").paint colors .muted]]
  let size := if view.bytes then s!"{t.bytes} B" else humanSize t.bytes
  let space := if t.files == 0 then [] else [(Cell.plain (size ++ " in files")).paint colors .muted]
  let git := label t.conflicts "conflict" "conflicts" (.bold .red) ++ label t.staged "staged" "staged" (.ink .green) ++
    label t.unstaged "unstaged" "unstaged" (.ink .amber) ++ label t.untracked "untracked" "untracked" (.ink .violet) ++
    label t.ignored "ignored" "ignored" .ignored
  return [entries ++ space, git]

private def writeSummary
  (out : IO.FS.Stream) (groups : Array Section) (view : View) (colors : ColorScheme)
: IO Unit := do
  let totals := groups.foldl (fun acc g => g.rows.foldl Totals.add acc) {}
  let sep := (Cell.plain " · ").paint colors .muted
  let mut line := Cell.plain ""
  for labels in totals.labels view colors do
    if labels.isEmpty then continue
    let width := labels.foldl (fun n c => n + c.width) ((labels.length - 1) * sep.width)
    if line.width > 0 && line.width + sep.width + width > view.width then
      out.putStrLn line.text
      line := Cell.plain ""
    for label in labels do
      if line.width == 0 then line := label
      else if line.width + sep.width + label.width ≤ view.width then line := line ++ sep ++ label
      else
        out.putStrLn line.text
        line := label
  out.putStrLn line.text

def Terminal.write (t : Terminal) (out : IO.FS.Stream) (groups : Array Section) : IO Unit := do
  for i in [:groups.size] do
    let g := groups[i]!
    if i > 0 then out.putStrLn ""
    if let some h := g.heading then out.putStrLn ((Cell.plain h).paint t.colors .strong).text
    let columns := t.columns g.rows
    if columns != #[Column.name] || t.view.headers then t.table out g.rows columns
    else if t.view.layout == .grid then grid out (g.rows.map t.name) t.view.width
    else for r in g.rows do out.putStrLn (t.name r).text
  if t.view.summary then
    if (t.view.adaptiveLong.isSome || t.view.inlineGit) && groups.any (!·.rows.isEmpty) then out.putStrLn ""
    writeSummary out groups t.view t.colors

end LeanLS
