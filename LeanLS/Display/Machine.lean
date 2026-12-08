import LeanLS.Display.Rows

namespace LeanLS

/-- An already encoded JSON value. The writer needs strings, integer metadata, records and arrays. -/
private structure Encoded where
  text : String

namespace Encoded

private def string (value : String) : Encoded :=
  let body := value.foldl (fun out c => match c with
    | '"' => out ++ "\\\""
    | '\\' => out ++ "\\\\"
    | '\n' => out ++ "\\n"
    | '\r' => out ++ "\\r"
    | '\t' => out ++ "\\t"
    | _ => if c.toNat < 32 then out ++ "\\u00" ++ Path.hexByte c.toNat.toUInt8 else out.push c
  ) "\""
  ⟨body.push '"'⟩

private def number (n : Int) : Encoded := ⟨toString n⟩
private def null : Encoded := ⟨"null"⟩

private def object (fields : List (String × Encoded)) : Encoded :=
  ⟨"{" ++ String.intercalate "," (fields.map fun (key, v) => (string key).text ++ ":" ++ v.text) ++ "}"⟩

private def array (values : List Encoded) : Encoded := ⟨"[" ++ String.intercalate "," (values.map (·.text)) ++ "]"⟩

end Encoded

/-- For non-UTF-8 names the text field is null and its Hex companion is lossless. -/
private def pathFields (key : String) (p : Path) : List (String × Encoded) :=
  match String.fromUTF8? p.bytes with
  | some s => [(key, .string s)]
  | none => [(key, .null), (key ++ "Hex", .string p.hex)]

private def ruleJson (r : Git.Rule) : Encoded :=
  .object ([("line", Encoded.number r.line)] ++ pathFields "source" r.source ++ pathFields "pattern" r.pattern)

private def gitJson (m : Git.Mark) : Encoded :=
  let source := match m.status with
    | .tracked _ _ (some p) => pathFields "from" p
    | _ => []
  let fields : List (String × Encoded) := [
    ("status", .string m.status.code), ("changedBelow", .number m.below),
    ("ignoreRule", (m.rule.map ruleJson).getD .null)
  ]
  .object (fields ++ source)

private def linkJson (link : LinkInfo) : Encoded :=
  let health := match link.health with
    | .present => "present"
    | .broken => "broken"
    | .inaccessible => "inaccessible"
  .object (("health", Encoded.string health) :: pathFields "target" link.target)

private def comparisonFields (c : Compared) : List (String × Encoded) :=
  let fields := match c.difference with
    | .added e => [("difference", Encoded.string "added"), ("before", .null)] ++ pathFields "after" e.path
    | .removed e => [("difference", Encoded.string "removed"), ("after", .null)] ++ pathFields "before" e.path
    | .both a b attributes =>
      let changed := Encoded.array (attributes.map (Encoded.string ∘ Attribute.label))
      [("difference", Encoded.string "changed"), ("changedFields", changed)] ++
        pathFields "before" a.path ++ pathFields "after" b.path
  pathFields "relativePath" c.relative ++ fields

private def Row.json (r : Row) : Encoded :=
  let e := r.entry
  let info := e.info
  let fields : List (String × Encoded) := [
    ("type", .string info.kind.label), ("depth", .number e.depth), ("size", .number info.size),
    ("allocated", .number info.allocated), ("mode", .string (octalMode info.mode)), ("uid", .number info.uid),
    ("gid", .number info.gid), ("links", .number info.links), ("device", .number info.device),
    ("inode", .number info.inode), ("modifiedNs", .number info.modified), ("accessedNs", .number info.accessed),
    ("changedNs", .number info.changed), ("link", (e.link.map linkJson).getD .null),
    ("git", (e.git.map gitJson).getD .null)
  ]
  let total : List (String × Encoded) := match e.total with
    | .unmeasured => []
    | .incomplete => [("totalBytes", .null)]
    | .bytes n => [("totalBytes", .number n)]
  let group := r.duplicateGroup.toList.map (fun (id : Nat) => ("duplicateGroup", Encoded.number id))
  let extra := total ++ group ++ r.compared.toList.flatMap comparisonFields
  .object (pathFields "path" e.path ++ pathFields "name" e.name ++ fields ++ extra)

def writeMachine (out : IO.FS.Stream) (format : Format) (groups : Array Section) : IO Unit := do
  if format == .json then out.putStr "["
  let mut first := true
  for g in groups do
    for row in g.rows do
      if format == .json then
        if !first then out.putStr ","
        out.putStr row.json.text
        first := false
      else out.write (row.entry.path.bytes.push 0)
  if format == .json then out.putStrLn "]"

end LeanLS
