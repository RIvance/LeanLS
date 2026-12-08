import LeanLS.Comparison

namespace LeanLS

structure DuplicateGroup where
  first : Entry
  others : Array Entry
  deriving Inhabited

def DuplicateGroup.extraBytes (g : DuplicateGroup) : Nat := g.first.info.size * g.others.size

private def groupBy {α κ : Type} [BEq κ] [Hashable κ] (items : Array α) (key : α → κ) : Std.HashMap κ (Array α) :=
  items.foldl (fun groups e => groups.alter (key e) (fun members => some ((members.getD #[]).push e))) {}

private def partitionContent (bucket : Array Entry) : StateT (Array Issue) IO (Array DuplicateGroup) := do
  let mut groups : Array DuplicateGroup := #[]
  for entry in bucket do
    try
      let mut found := false
      for i in [:groups.size] do
        let first := groups[i]!.first
        if ← Content.sameContent entry.path entry.info first.path first.info then
          groups := groups.modify i fun g => { g with others := g.others.push entry }
          found := true
          break
      if !found then groups := groups.push ⟨entry, #[]⟩
    catch error => modify (·.push ⟨entry.path, "compare contents", error⟩)
  return groups.filter (!·.others.isEmpty)

/-- Distinct nonempty regular files only. A digest partitions candidates, byte comparison establishes equality. -/
def duplicateGroups (entries : Array Entry) : StateT (Array Issue) IO (Array DuplicateGroup) := do
  let ordered := entries.toList.mergeSort (fun a b => compare a.path b.path != .gt)
  let mut identities : Std.HashSet (Nat × Nat) := {}
  let mut distinct := #[]
  for e in ordered do
    let id := (e.info.device, e.info.inode)
    if e.info.kind == .file && e.info.size > 0 && !identities.contains id then
      identities := identities.insert id
      distinct := distinct.push e
  let mut result := #[]
  for (_, bucket) in groupBy distinct (·.info.size) do
    if bucket.size < 2 then continue
    let mut hashes : Std.HashMap UInt64 (Array Entry) := {}
    for e in bucket do
      try
        let hash ← Content.digest e.path e.info
        hashes := hashes.alter hash fun es => some ((es.getD #[]).push e)
      catch error => modify (·.push ⟨e.path, "read contents", error⟩)
    for (_, candidates) in hashes do
      if candidates.size > 1 then result := result ++ (← partitionContent candidates)
  return (result.toList.mergeSort fun a b =>
    (compare b.extraBytes a.extraBytes).then (compare a.first.path b.first.path) != .gt).toArray

/-- Rank filesystem objects once across overlapping operands and hard-link names. The sort order selects the alias. -/
def ranked (s : Scan) (entries : Array Entry) (count : Nat) : Array Entry :=
  takeDistinct (entries.toList.mergeSort (fun a b => s.order a b != .gt)) {} #[]
where
  takeDistinct : List Entry → Std.HashSet (Nat × Nat) → Array Entry → Array Entry
    | [], _, kept => kept
    | e :: rest, seen, kept =>
      if kept.size >= count then kept else
        let id := (e.info.device, e.info.inode)
        if seen.contains id then takeDistinct rest seen kept
        else takeDistinct rest (seen.insert id) (kept.push e)

inductive Results where
  | browse (listing : Listing)
  | ranking (entries : Array Entry)
  | duplicates (groups : Array DuplicateGroup)
  | diff (left right : Path) (nodes : Array (Tree Compared))

/-- Run a single discovery pass per operand. A comparison pairs names before applying row filters. -/
def inventory (scan : Scan) (paths : List Path) : IO (Results × Array Issue) := do
  if scan.search == .diff then
    let [left, right] := paths | throw (IO.userError "--diff requires two directory operands")
    let (nodes, issues) ← compareDirectories scan left right
    return (.diff left right nodes, issues)
  let listing ← scan.run paths
  match scan.search with
  | .top n => return (.ranking (ranked scan listing.entries n), listing.issues)
  | .duplicates =>
    let (groups, issues) ← (duplicateGroups listing.entries).run listing.issues
    return (.duplicates groups, issues)
  | _ => return (.browse listing, listing.issues)

end LeanLS
