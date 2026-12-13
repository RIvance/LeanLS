import LeanLS.Display.Style
import LeanLS.Inventory

namespace LeanLS

structure Row where
  entry : Entry
  compared : Option Compared := none
  branches : String := ""
  contextOnly : Bool := false
  duplicateGroup : Option Nat := none
  deriving Inhabited

structure Section where
  heading : Option String
  rows : Array Row
  deriving Inhabited

private partial def treeRows
  (nodes : Array (Tree α)) (indent : String) (makeRow : α → Row)
: Array Row := Id.run do
  let mut rows := #[]
  for h : i in [:nodes.size] do
    let n := nodes[i]
    let last := i + 1 == nodes.size
    let arm := if last then "└── " else "├── "
    rows := rows.push { makeRow n.entry with branches := indent ++ arm, contextOnly := !n.selected }
    rows := rows ++ treeRows n.children (indent ++ (if last then "    " else "│   ")) makeRow
  return rows

private def rowsOf [Inhabited α] (tree : Bool) (nodes : Array (Tree α)) (makeRow : α → Row) : Array Row :=
  if tree then treeRows nodes "" makeRow else (nodes.flatMap Tree.selectedEntries).map makeRow

def sections (scan : Scan) (view : View) (results : Results) : Array Section := Id.run do
  let makeRow := fun (e : Entry) => { entry := e : Row }
  let tree := view.layout == .tree && view.format == .terminal
  match results with
  | .ranking entries => return #[⟨none, entries.map makeRow⟩]
  | .duplicates groups =>
    return groups.mapIdx fun i g =>
      let files := #[g.first] ++ g.others
      let size := if view.bytes then fun n => s!"{n} B" else humanSize
      let heading := s!"{files.size} identical files · {size g.first.info.size} each · {size g.extraBytes} extra"
      ⟨some heading, files.map fun e => { entry := e, duplicateGroup := some (i + 1) }⟩
  | .diff left right nodes =>
    let rows := rowsOf tree nodes fun c => { entry := c.difference.entry, compared := some c }
    return #[⟨some (left.display ++ " → " ++ right.display), rows⟩]
  | .browse listing =>
    let roots := listing.roots.filter (!·.pruned)
    let files := scan.sortNodes ((roots.filter (!·.contents)).flatMap (·.nodes))
    let mut result := #[]
    if !files.isEmpty then result := result.push ⟨none, rowsOf false files makeRow⟩
    for r in roots do
      if r.contents then
        let heading := if tree || roots.size > 1 then some r.operand.display else none
        result := result.push ⟨heading, rowsOf tree r.nodes makeRow⟩
    return result

end LeanLS
