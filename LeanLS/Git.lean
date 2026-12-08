import Std.Data.HashMap
import LeanLS.Platform

namespace LeanLS.Git

inductive Demand where
  | off | rules | status
  deriving BEq, Inhabited

inductive Change where
  | same | modified | typeChanged | added | deleted | renamed | copied | unmerged
  deriving BEq, Inhabited

def Change.char : Change → Char
  | .same => ' '
  | .modified => 'M'
  | .typeChanged => 'T'
  | .added => 'A'
  | .deleted => 'D'
  | .renamed => 'R'
  | .copied => 'C'
  | .unmerged => 'U'

private def change? (b : UInt8) : Option Change :=
  [Change.same, .modified, .typeChanged, .added, .deleted, .renamed, .copied, .unmerged].find? (·.char.toNat == b.toNat)

inductive Status where
  | clean | ignored | untracked | tracked (index worktree : Change) (source : Option Path := none)
  deriving BEq, Inhabited

def Status.dirty : Status → Bool
  | .untracked | .tracked .. => true
  | _ => false

/-- Porcelain uses AA and DD as well as U in either position for unmerged entries. -/
def Status.conflicted : Status → Bool
  | .tracked .added .added _ | .tracked .deleted .deleted _
  | .tracked .unmerged _ _ | .tracked _ .unmerged _ => true
  | _ => false

def Status.code : Status → String
  | .clean => "  "
  | .ignored => "!!"
  | .untracked => "??"
  | .tracked i w _ => String.ofList [i.char, w.char]

structure Rule where
  source : Path
  line : Nat
  pattern : Path
  deriving Inhabited

structure Mark where
  status : Status
  /-- Number of changed or untracked paths below this directory, including absent tracked paths. -/
  below : Nat := 0
  rule : Option Rule := none
  deriving Inhabited

def Mark.dirty (m : Mark) : Bool := m.status.dirty || m.below > 0

private structure Reply where
  code : Nat
  stdout : ByteArray
  stderr : ByteArray

@[extern "lls_git"]
private opaque runGit (args : @& Array Path) (input : @& ByteArray) : IO Reply

private def command (root : Path) (args : Array Path) (input : ByteArray := .empty) : IO Reply :=
  runGit ((#["--no-optional-locks", "-c", "core.fsmonitor=false", "-C"].map Path.ofString).push root ++
    (#["--git-dir=.git", "--work-tree=."].map Path.ofString) ++ args) input

private def failed (reply : Reply) : IO.Error :=
  IO.userError s!"git exited {reply.code} ({(Path.mk reply.stderr).display})"

def hasMarker (dir : Path) : IO Bool := do
  try
    let marker := dir.join (Path.ofString ".git")
    let info ← Platform.stat marker true
    if info.kind == .directory then
      let head ← Platform.stat (marker.join (Path.ofString "HEAD")) true
      return head.kind == .file
    return info.kind == .file
  catch e =>
    if let .noFileOrDirectory .. := e then return false
    throw e

partial def findRoot (absoluteDir : Path) : IO (Option Path) := do
  if absoluteDir.name == Path.ofString ".git" then return none
  if ← hasMarker absoluteDir then return some absoluteDir
  let parent := absoluteDir.parent
  if parent == absoluteDir then return none
  findRoot parent

structure Index where
  private exact : Std.HashMap Path Status := {}
  private directories : Std.HashMap Path Status := {}
  private changesBelow : Std.HashMap Path Nat := {}
  deriving Inhabited

private partial def countAncestors
  (counts : Std.HashMap Path Nat) (path : Path) (stop : Option Path := none)
: Std.HashMap Path Nat :=
  let parent := path.parent
  if some parent == stop then counts else
    let next := counts.alter parent (fun n => some (n.getD 0 + 1))
    if parent == Path.dot then next else countAncestors next parent stop

private def Index.insert (index : Index) (key : Path) (status : Status) (dir : Bool) : Index := {
  index with
  exact := index.exact.insert key status
  directories := if dir then index.directories.insert key status else index.directories
  changesBelow := if status.dirty then countAncestors index.changesBelow key else index.changesBelow
}

private def parseStatus (index : Index) : List ByteArray → Except String Index
  | [] => .ok index
  | record :: rest => do
    if record.size < 4 || record[2]? != some 32 then throw "invalid Git status record"
    let x := record[0]!
    let y := record[1]!
    let status ←
      if x == 33 && y == 33 then pure Status.ignored
      else if x == 63 && y == 63 then pure .untracked
      else match change? x, change? y with
        | some i, some w => pure (.tracked i w)
        | _, _ => throw "unknown Git status code"
    let dir := record[record.size - 1]! == 47
    let key := Path.mk (record.extract 3 (record.size - (if dir then 1 else 0)))
    if let .tracked i w _ := status then
      let renamed := i == .renamed || w == .renamed
      if renamed || i == .copied || w == .copied then
        let source :: remaining := rest | throw "missing Git rename or copy source"
        let fromPath := Path.mk source
        let next := index.insert key (.tracked i w (some fromPath)) dir
        -- A move affects both directory chains. Their common ancestors count the record once.
        let below := if renamed then
            countAncestors next.changesBelow fromPath (some (Path.commonAncestor key.parent fromPath.parent))
          else next.changesBelow
        parseStatus { next with changesBelow := below } remaining
      else parseStatus (index.insert key status dir) rest
    else parseStatus (index.insert key status dir) rest

/-- Scope the worktree snapshot to the operand. Porcelain v1 names are always relative to the worktree root. -/
def load (root scope : Path) : IO Index := do
  let args := #["--literal-pathspecs", "status", "--porcelain=v1", "-z", "--ignored=matching",
    "--untracked-files=all", "--ignore-submodules=none", "--"]
  let reply ← command root ((args.map Path.ofString).push scope)
  if reply.code != 0 then throw (failed reply)
  IO.ofExcept (parseStatus {} (Path.splitNul reply.stdout) |>.mapError IO.userError)

private partial def Index.inherited (index : Index) (key : Path) : Status :=
  if let some s := index.directories[key]? then s
  else if key == Path.dot then .clean else index.inherited key.parent

def Index.mark (index : Index) (relative : Path) : Mark :=
  let status := match index.exact[relative]? with
    | some s => s
    | none => index.inherited relative
  ⟨status, index.changesBelow[relative]?.getD 0, none⟩

private def parseRules (acc : Std.HashMap Path Rule) : List ByteArray → Except String (Std.HashMap Path Rule)
  | [] => .ok acc
  | source :: line :: pattern :: path :: rest => do
    let some n := (String.fromUTF8? line).bind String.toNat? | throw "invalid Git ignore rule line"
    if pattern[0]? == some 33 then parseRules acc rest  -- An explicit re-inclusion.
    else parseRules (acc.insert ⟨path.extract 2 path.size⟩ ⟨⟨source⟩, n, ⟨pattern⟩⟩) rest
  | _ => .error "incomplete Git ignore rule"

private def rules (root : Path) (paths : Array Path) : IO (Std.HashMap Path Rule) := do
  if paths.isEmpty then return {}
  -- A leading ./ disarms Git pathspec magic. check-ignore rejects --literal-pathspecs.
  let input := paths.foldl (fun acc p => (acc ++ "./".toUTF8 ++ p.bytes).push 0) ByteArray.empty
  let reply ← command root (#["check-ignore", "--verbose", "-z", "--stdin"].map Path.ofString) input
  if reply.code > 1 then throw (failed reply)
  IO.ofExcept (parseRules {} (Path.splitNul reply.stdout) |>.mapError IO.userError)

/-- A shallow color listing needs only ignore decisions for its immediate names.
A status snapshot additionally supplies tracked changes and directory rollups. -/
structure Worktree where
  root : Path
  status : Option Index

def Worktree.marks
  (repo : Worktree) (keys : Array Path) (explain : Bool)
: IO (Std.HashMap Path Mark) := do
  let query := match repo.status with
    | none => keys.filter (· != Path.dot)
    | some i => if explain then keys.filter (fun p => (i.mark p).status == .ignored) else #[]
  let reasons ← rules repo.root query
  return keys.foldl (fun marks p => Id.run do
    let rule := reasons[p]?
    let status := (repo.status.map (·.mark p)).orElse fun _ => rule.map fun _ => { status := Status.ignored }
    if let some m := status then return marks.insert p { m with rule := if explain then rule else none }
    return marks
  ) ({} : Std.HashMap Path Mark)

end LeanLS.Git
