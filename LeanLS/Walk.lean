import Std.Data.HashSet
import LeanLS.Listing

namespace LeanLS

private abbrev WalkM := StateT (Array Issue) IO

private def report (path : Path) (operation : String) (e : IO.Error) : WalkM Unit :=
  modify (·.push ⟨path, operation, e⟩)

private def observe (path : Path) (operation : String) (action : IO α) : WalkM (Except IO.Error α) := do
  let result ← action.toBaseIO
  if let .error e := result then report path operation e
  return result

private def attempt (path : Path) (operation : String) (action : IO α) : WalkM (Option α) :=
  (·.toOption) <$> observe path operation action

private inductive Access where
  | outside | failed (root : Path) | active (worktree : Git.Worktree)
  deriving Inhabited

private def Access.root : Access → Option Path
  | .outside => none
  | .failed root => some root
  | .active w => some w.root

private def reportGitError (s : Scan) (path : Path) (op : String) (e : IO.Error) : WalkM Unit := do
  if e matches .noFileOrDirectory .. then
    if s.requireGit then report path op (IO.userError "git executable not found on PATH")
  else report path op e

private def snapshot (s : Scan) (root scope : Path) : WalkM Access := do
  if s.git == .rules then return .active ⟨root, none⟩
  try return .active ⟨root, some (← Git.load root scope)⟩
  catch e =>
    reportGitError s root "git status" e
    return .failed root

private def markKeys
  (s : Scan) (repo : Git.Worktree) (location : Path) (keys : Array Path)
: WalkM (Option (Std.HashMap Path Git.Mark)) := do
  try return some (← repo.marks keys s.explain)
  catch e =>
    reportGitError s location "git check-ignore" e
    -- A failed provenance query does not erase status already established by the snapshot.
    return repo.status.map fun i => keys.foldl (fun m k => m.insert k (i.mark k)) {}

private def childMarks
  (s : Scan) (access : Access) (absolute : Path) (names : Array Path)
: WalkM (Option (Std.HashMap Path Git.Mark)) := do
  match access with
  | .outside => return some {}
  | .failed _ => return none
  | .active repo =>
    let dir := absolute.relativeTo repo.root
    markKeys s repo absolute (names.map (dir.join ·))

private structure Visit where
  node : Option Node := none
  /-- Apparent regular-file bytes for this name and its eligible subtree. A read error propagates absence. -/
  bytes : Option Nat := some 0
  deriving Inhabited

private def addBytes (left right : Option Nat) : Option Nat := do return (← left) + (← right)

private def canVisit (s : Scan) (depth : Nat) : Bool := s.depth.all (depth ≤ ·)

private def gitAdmin (name : Path) : Bool := name == Path.ofString ".git"

private structure Branch where
  access : Access
  admin : Bool
  rootDevice : Nat
  ancestors : Std.HashSet (Nat × Nat) := {}

private partial def visit (s : Scan) (initial : Entry) (absolute : Path) (branch : Branch) : WalkM Visit := do
  let mut entry := initial
  let mut children := #[]
  let mut bytes := some (if entry.info.kind == .file then entry.info.size else 0)
  if entry.info.kind == .link then
    entry := { entry with link := ← attempt entry.path "read link" (Platform.linkInfo entry.path) }
  let directory := entry.info.kind == .directory
  let sameDevice := !s.oneFileSystem || branch.rootDevice == entry.info.device
  let eligible := !(gitAdmin entry.name && entry.depth > 0) && sameDevice
  if directory && eligible && (s.totalSize || canVisit s (entry.depth + 1)) then
    let id := (entry.info.device, entry.info.inode)
    let items ← observe entry.path "read directory" <|
      if branch.ancestors.contains id then throw (IO.userError "directory cycle")
      else Platform.readDir entry.path entry.info
    if s.childCountLimit.isSome then
      entry := { entry with childCount := some (items.map fun names => .exact names.size) }
    if let .ok names := items then
      let ancestors := branch.ancestors.insert id
      let mut active := branch.access
      if s.git != .off && !branch.admin && names.any gitAdmin && active.root != some absolute then
        if (← attempt absolute "locate worktree" (Git.hasMarker absolute)).getD false then
          active ← snapshot s absolute Path.dot
          if entry.git.isNone then
            if let .active repo := active then entry := { entry with git := repo.status.map (·.mark Path.dot) }
      let visible := names.filter fun n => (s.hidden || !n.hidden) && !s.exclude.any (Platform.matchName · n)
      let marks ← childMarks s active absolute (visible.filter (!gitAdmin ·))
      if marks.isNone && s.select.git != .any then return { bytes := none }
      let marks := marks.getD {}
      for name in visible do
        let path := entry.path.join name
        let location := absolute.join name
        let admin := branch.admin || gitAdmin name
        let access := if admin then .outside else active
        let git := access.root.bind fun root => marks[location.relativeTo root]?
        if s.select.git.excludes git then continue
        if let some info ← attempt path "stat" (Platform.stat path) then
          let child := { path, name, depth := entry.depth + 1, info, git : Entry }
          let result ← visit s child location { branch with access, admin, ancestors }
          bytes := addBytes bytes result.bytes
          if let some node := result.node then children := children.push node
        else bytes := none
    else bytes := none
  else if directory && eligible then
    if let some limit := s.childCountLimit then
      if s.select.accepts entry then
        let count ← (Platform.countChildren entry.path entry.info limit).toBaseIO
        entry := { entry with childCount := some count }
  if directory && s.totalSize then entry := { entry with total := (bytes.map Total.bytes).getD .incomplete }
  let selected := canVisit s entry.depth && s.select.accepts entry
  if !selected && children.isEmpty then return { bytes }
  return ⟨some ⟨entry, selected, s.sortNodes children⟩, bytes⟩

private structure Operand where
  path : Path
  absolute : Path
  info : FileInfo
  repo : Option Path
  deriving Inhabited

private def operand (s : Scan) (path : Path) : WalkM (Option Operand) := do
  let some info ← attempt path "stat" (Platform.stat path) | return none
  -- Resolve the parent of a link so its identity stays with its directory entry.
  let absolute? ← if info.kind == .directory then attempt path "resolve directory" (Platform.realPath path)
    else (·.map (·.join path.name)) <$> attempt path "resolve parent" (Platform.realPath path.parent)
  let some absolute := absolute? | return none
  let dir := if info.kind == .directory then absolute else absolute.parent
  let mut repo := none
  if s.git != .off && !gitAdmin absolute.name then
    match ← attempt path "locate worktree" (Git.findRoot dir) with
    | some found => repo := found
    | none => if s.select.git != .any then return none
  return some ⟨path, absolute, info, repo⟩

private structure Scope where
  common : Path
  operands : Array Path

private structure Session where
  access : Access := .outside
  marks : Option (Std.HashMap Path Git.Mark) := some {}

private def scanOperands (s : Scan) (paths : List Path) : WalkM (Array Root) := do
  let mut operands := #[]
  let mut scopes : Std.HashMap Path Scope := {}
  for path in paths do
    if let some arg ← operand s path then
      operands := operands.push arg
      if let some root := arg.repo then
        let rel := arg.absolute.relativeTo root
        scopes := scopes.alter root fun scope =>
          let previous := scope.getD ⟨rel, #[]⟩
          some ⟨Path.commonAncestor rel previous.common, previous.operands.push rel⟩
  let mut sessions : Std.HashMap Path Session := {}
  for (root, scope) in scopes do
    let access ← snapshot s root scope.common
    let marks ← match access with
      | .active repo => markKeys s repo root scope.operands
      | _ => pure none
    sessions := sessions.insert root ⟨access, marks⟩
  let mut roots := #[]
  for arg in operands do
    let contents := arg.info.kind == .directory && canVisit s 1
    let session := (arg.repo.bind (sessions[·]?)).getD {}
    if session.marks.isNone && s.select.git != .any then continue
    let git := arg.repo.bind fun root => session.marks.bind (·[arg.absolute.relativeTo root]?)
    if s.select.git.excludes git then
      roots := roots.push { operand := arg.path, contents, pruned := true }
      continue
    let entry := { path := arg.path, name := arg.path.name, depth := 0, info := arg.info, git : Entry }
    let branch : Branch := {
      access := session.access, admin := gitAdmin arg.absolute.name, rootDevice := arg.info.device
    }
    let result ← visit s entry arg.absolute branch
    let nodes := match result.node with
      | some n => if contents then n.children else #[n]
      | none => #[]
    roots := roots.push { operand := arg.path, contents, nodes }
  return roots

/-- Operands are independent. Failures retain their path and operation while readable siblings are listed. -/
def Scan.run (s : Scan) (paths : List Path) : IO Listing := do
  let (roots, issues) ← (scanOperands s paths).run #[]
  return ⟨roots, issues⟩

end LeanLS
