import LeanLS.Git

namespace LeanLS

inductive SortKey where
  | natural | name | extension | size | allocated | modified | accessed | changed | kind | inode
  deriving Inhabited, BEq

inductive GitFilter where
  | any | visible | ignored
  | changes (pruneIgnored : Bool := false)
  deriving Inhabited, BEq

/-- Pruning applies before descent and byte accounting, even when row selection is deferred for a diff. -/
def GitFilter.prunesIgnored : GitFilter → Bool
  | .visible | .changes true => true
  | _ => false

def GitFilter.excludes (filter : GitFilter) (mark : Option Git.Mark) : Bool :=
  filter.prunesIgnored && mark.any (·.status == .ignored)

inductive Search where
  | browse | top (count : Nat) | duplicates | diff
  deriving Inhabited, BEq

structure Selection where
  names : List String := []
  kinds : List Kind := []
  minSize : Option Nat := none
  maxSize : Option Nat := none
  modifiedAfter : Option Int := none
  modifiedBefore : Option Int := none
  git : GitFilter := .any
  deriving Inhabited

structure Scan where
  hidden : Bool := false
  exclude : List String := []
  /-- Depth 0 lists the operands themselves. An unbounded depth visits every eligible descendant. -/
  depth : Option Nat := some 1
  oneFileSystem : Bool := false
  totalSize : Bool := false
  /-- For directories not already enumerated, stop counting after observing more than this many children. -/
  childCountLimit : Option USize := none
  git : Git.Demand := .off
  requireGit : Bool := false
  explain : Bool := false
  select : Selection := {}
  sort : SortKey := .natural
  reverse : Bool := false
  dirsFirst : Bool := false
  search : Search := .browse
  deriving Inhabited

inductive Total where
  | unmeasured | incomplete | bytes (value : Nat)
  deriving Inhabited, BEq

structure Entry where
  path : Path
  name : Path
  depth : Nat
  info : FileInfo
  link : Option LinkInfo := none
  git : Option Git.Mark := none
  total : Total := .unmeasured
  childCount : Option (Except IO.Error ChildCount) := none
  deriving Inhabited

def Entry.size (e : Entry) : Option Nat :=
  match e.total with
  | .bytes n => some n
  | .incomplete => none
  | .unmeasured => some e.info.size

def Selection.accepts (s : Selection) (e : Entry) : Bool :=
  (s.names.isEmpty || s.names.any (Platform.matchName · e.name)) &&
  (s.kinds.isEmpty || s.kinds.contains e.info.kind) &&
  (s.minSize.all fun lo => e.size.any (lo ≤ ·)) && (s.maxSize.all fun hi => e.size.any (· ≤ hi)) &&
  (s.modifiedAfter.all (· ≤ e.info.modified)) && (s.modifiedBefore.all (e.info.modified ≤ ·)) &&
  !s.git.excludes e.git &&
  match s.git with
  | .any | .visible => true
  | .ignored => e.git.any (·.status == .ignored)
  | .changes _ => e.git.any (·.dirty)

/-- A visited directory may connect selected descendants while failing the selection predicate itself. -/
structure Tree (α : Type) where
  entry : α
  selected : Bool
  children : Array (Tree α) := #[]
  deriving Inhabited

abbrev Node := Tree Entry

structure Root where
  operand : Path
  /-- A directory whose contents were requested supplies a heading rather than a result row. -/
  contents : Bool
  /-- A pruned operand keeps its place in a comparison but contributes no listing section. -/
  pruned : Bool := false
  nodes : Array Node := #[]
  deriving Inhabited

structure Issue where
  path : Path
  operation : String
  cause : IO.Error

structure Listing where
  roots : Array Root := #[]
  issues : Array Issue := #[]

partial def Tree.selectedEntries [Inhabited α] (node : Tree α) : Array α := go [node] #[]
where
  go : List (Tree α) → Array α → Array α
    | [], acc => acc
    | n :: rest, acc => go (n.children.toList ++ rest) (if n.selected then acc.push n.entry else acc)

private def digit (b : UInt8) := 48 ≤ b && b ≤ 57

private def runEnd (bytes : ByteArray) (i : Nat) (test : UInt8 → Bool) : Nat :=
  (bytes.findIdx? (!test ·) i).getD bytes.size

/-- Numeric runs compare by significant length and digits, even when they exceed machine integer sizes. -/
private partial def natural (a b : ByteArray) (i j : Nat := 0) : Ordering := Id.run do
  if i >= a.size || j >= b.size then return compare (a.size - i) (b.size - j)
  let x := a[i]!
  let y := b[j]!
  if digit x && digit y then
    let endA := runEnd a i digit
    let endB := runEnd b j digit
    let sigA := runEnd a i (· == 48)
    let sigB := runEnd b j (· == 48)
    let lengths := compare (endA - sigA) (endB - sigB)
    if lengths != .eq then return lengths
    let digits := compare (a.extract sigA endA) (b.extract sigB endB)
    if digits != .eq then return digits
    return natural a b endA endB
  if x == y then return natural a b (i + 1) (j + 1)
  return compare x y

private def orderedSize (a b : Option Nat) : Ordering :=
  match a, b with
  | some x, some y => compare y x
  | some _, none => .lt
  | none, some _ => .gt
  | none, none => .eq

def Scan.order (s : Scan) (a b : Entry) : Ordering := Id.run do
  if s.dirsFirst then
    let dirs := compare (b.info.kind == .directory) (a.info.kind == .directory)
    if dirs != .eq then return dirs
  let primary := match s.sort with
    | .natural => natural a.name.bytes b.name.bytes
    | .name => compare a.name b.name
    | .extension => compare a.name.extension b.name.extension
    | .size => orderedSize a.size b.size
    | .allocated => compare b.info.allocated a.info.allocated
    | .modified => compare b.info.modified a.info.modified
    | .accessed => compare b.info.accessed a.info.accessed
    | .changed => compare b.info.changed a.info.changed
    | .kind => compare a.info.kind b.info.kind
    | .inode => compare a.info.inode b.info.inode
  let order := primary.then (compare a.name b.name) |>.then (compare a.path b.path)
  return if s.reverse then order.swap else order

def Scan.sortNodes (s : Scan) (nodes : Array Node) : Array Node :=
  nodes.toList.mergeSort (fun a b => s.order a.entry b.entry != .gt) |>.toArray

def Listing.entries (l : Listing) : Array Entry :=
  l.roots.flatMap fun r => r.nodes.flatMap Tree.selectedEntries

end LeanLS
