import LeanLS.Walk
import LeanLS.Content

namespace LeanLS

inductive Attribute where
  | kind | contents | target | permissions | owner | group | device
  deriving BEq, Inhabited

def Attribute.label : Attribute → String
  | .kind => "type"
  | .contents => "content"
  | .target => "target"
  | .permissions => "mode"
  | .owner => "owner"
  | .group => "group"
  | .device => "device"

inductive Difference where
  | added (after : Entry)
  | removed (before : Entry)
  | both (before after : Entry) (attributes : List Attribute)
  deriving Inhabited

def Difference.entry : Difference → Entry
  | .added e | .removed e | .both _ e _ => e

def Difference.label : Difference → String
  | .added _ => "added"
  | .removed _ => "removed"
  | .both _ _ [] => "·"
  | .both _ _ fields => String.intercalate "," (fields.map Attribute.label)

structure Compared where
  relative : Path
  difference : Difference
  deriving Inhabited

private def attributes (a b : Entry) : IO (List Attribute) := do
  let x := a.info
  let y := b.info
  let mut fields := []
  if x.uid != y.uid then fields := fields ++ [.owner]
  if x.gid != y.gid then fields := fields ++ [.group]
  if x.mode % 0o10000 != y.mode % 0o10000 then fields := fields ++ [.permissions]
  if x.kind != y.kind then return .kind :: fields
  match x.kind with
  | .file =>
    let same ← if x.size != y.size then pure false else Content.sameContent a.path x b.path y
    return if same then fields else .contents :: fields
  | .link =>
    let some l := a.link | throw (IO.userError "missing left link target")
    let some r := b.link | throw (IO.userError "missing right link target")
    return if l.target == r.target then fields else .target :: fields
  | .block | .character => return if x.specialDevice == y.specialDevice then fields else .device :: fields
  | _ => return fields

private inductive Pairing where
  | leftOnly (left : Node) | rightOnly (right : Node) | both (left right : Node)

private def Pairing.entry : Pairing → Entry
  | .leftOnly n | .rightOnly n | .both _ n => n.entry

private def pairChildren (left right : Array Node) : Array Pairing :=
  let before := left.foldl (fun m n => m.insert n.entry.name n) ({} : Std.HashMap Path Node)
  let names := right.foldl (fun set n => set.insert n.entry.name) ({} : Std.HashSet Path)
  let pairs := right.map fun r => match before[r.entry.name]? with
    | some l => Pairing.both l r
    | none => .rightOnly r
  pairs ++ (left.filter (!names.contains ·.entry.name)).map Pairing.leftOnly

private partial def compareChildren
  (scan : Scan) (parent : Path) (left right : Array Node)
: StateT (Array Issue) IO (Array (Tree Compared)) := do
  let mut result := #[]
  for pair in pairChildren left right do
    let relative := parent.join pair.entry.name
    let accepts := scan.select.accepts pair.entry
    let (difference, leftChildren, rightChildren) ← match pair with
      | .both a b => do
        try
          let changed ← if accepts then attributes a.entry b.entry else pure []
          pure (Difference.both a.entry b.entry changed, a.children, b.children)
        catch e =>
          modify (·.push ⟨b.entry.path, s!"compare with {a.entry.path.display}", e⟩)
          continue
      | .leftOnly a => pure (.removed a.entry, a.children, #[])
      | .rightOnly b => pure (.added b.entry, #[], b.children)
    let selected := accepts && !(difference matches .both _ _ [])
    let children ← if leftChildren.isEmpty && rightChildren.isEmpty then pure #[]
      else compareChildren scan relative leftChildren rightChildren
    if selected || !children.isEmpty then result := result.push ⟨⟨relative, difference⟩, selected, children⟩
  return (result.toList.mergeSort fun a b =>
    scan.order a.entry.difference.entry b.entry.difference.entry != .gt).toArray

def compareDirectories (scan : Scan) (left right : Path) : IO (Array (Tree Compared) × Array Issue) := do
  -- Discovery exclusions define the two visible trees. Size, date, kind and name selection
  -- apply after pairing so a counterpart outside a value range cannot turn a change into an addition.
  let git := if scan.select.git.prunesIgnored then GitFilter.visible else .any
  let listing ← { scan with select := { git }, search := .browse : Scan }.run [left, right]
  if !listing.issues.isEmpty then return (#[], listing.issues)
  let [a, b] := listing.roots.toList | throw (IO.userError "incomplete directory comparison")
  for root in [a, b] do
    if !root.contents then
      return (#[], #[⟨root.operand, "compare", IO.userError "expected a directory"⟩])
  (compareChildren scan Path.dot a.nodes b.nodes).run #[]

end LeanLS
