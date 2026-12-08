namespace LeanLS

/-- A Unix path in the filesystem's byte encoding. Decoding is a presentation operation. -/
structure Path where
  bytes : ByteArray
  deriving Inhabited, BEq, Hashable, Ord

namespace Path

def ofString (s : String) : Path := ⟨s.toUTF8⟩

def dot : Path := ofString "."

def join (dir child : Path) : Path :=
  if dir == dot || dir.bytes.isEmpty then child
  else if child.bytes[0]? == some 47 then child
  else if dir.bytes[dir.bytes.size - 1]? == some 47 then ⟨dir.bytes ++ child.bytes⟩
  else ⟨dir.bytes.push 47 ++ child.bytes⟩

private def lastSeparator (p : Path) : Option Nat := Id.run do
  for i in [:p.bytes.size] do
    let j := p.bytes.size - i - 1
    if p.bytes[j]! == 47 then return some j
  return none

private def trimTrailingSeparators (p : Path) : Path := Id.run do
  if p.bytes[p.bytes.size - 1]? != some 47 then return p
  for i in [:p.bytes.size] do
    let j := p.bytes.size - i - 1
    if p.bytes[j]! != 47 then return ⟨p.bytes.extract 0 (j + 1)⟩
  return ofString "/"

def name (path : Path) : Path :=
  let p := trimTrailingSeparators path
  if p == ofString "/" then p else
  match lastSeparator p with
  | none => p
  | some i => ⟨p.bytes.extract (i + 1) p.bytes.size⟩

def parent (path : Path) : Path :=
  let p := trimTrailingSeparators path
  match lastSeparator p with
  | none => dot
  | some 0 => ofString "/"
  | some i => ⟨p.bytes.extract 0 i⟩

/-- Both arguments are physical absolute paths. The caller has established containment. -/
def relativeTo (p root : Path) : Path :=
  if p == root then dot else ⟨p.bytes.extract (root.bytes.size + (if root == ofString "/" then 0 else 1)) p.bytes.size⟩

/-- Nearest shared ancestor of two normalized, worktree-relative paths. -/
partial def commonAncestor (a b : Path) : Path := Id.run do
  if a == b then return a
  if a == dot || b == dot then return dot
  let ap := a.bytes.push 47
  let bp := b.bytes.push 47
  if ap == bp.extract 0 ap.size then return a
  if bp == ap.extract 0 bp.size then return b
  return commonAncestor a.parent b

def hidden (name : Path) : Bool := name.bytes[0]? == some 46

def extension (name : Path) : ByteArray := Id.run do
  for i in [1:name.bytes.size] do
    let j := name.bytes.size - i
    if name.bytes[j]! == 46 then return name.bytes.extract (j + 1) name.bytes.size
  return .empty

def hexByte (b : UInt8) : String :=
  let digit := fun n => Char.ofNat (if n < 10 then 48 + n else 55 + n)
  String.ofList [digit (b.toNat / 16), digit (b.toNat % 16)]

def hex (p : Path) : String := p.bytes.foldl (fun s b => s ++ hexByte b) ""

/-- Escape terminal controls, directional formatting and invalid bytes without losing their spelling. -/
def display (p : Path) : String := go 0 ""
where
  go (i : Nat) (acc : String) : String :=
    if h : i < p.bytes.size then
      match p.bytes.utf8DecodeChar? i with
      | none => go (i + 1) (acc ++ "\\x" ++ hexByte p.bytes[i])
      | some c =>
        have := c.utf8Size_pos
        let n := c.toNat
        let next := match c with
          | '\n' => acc ++ "\\n"
          | '\r' => acc ++ "\\r"
          | '\t' => acc ++ "\\t"
          | '\\' => acc ++ "\\\\"
          | _ =>
            if n < 32 || (127 ≤ n && n ≤ 159) then acc ++ "\\x" ++ hexByte n.toUInt8
            else if n == 0x61c || (0x200b ≤ n && n ≤ 0x200f) || (0x2028 ≤ n && n ≤ 0x202e) ||
                (0x2060 ≤ n && n ≤ 0x206f) || n == 0xfeff then acc ++ "\\u{" ++ String.ofList (Nat.toDigits 16 n) ++ "}"
            else acc.push c
        go (i + c.utf8Size) next
    else acc

def fileURI (absolute : Path) : String :=
  absolute.bytes.foldl (fun s b =>
    let c := Char.ofNat b.toNat
    if c.isAlphanum && b < 128 || "-._~/".contains c then s.push c else s ++ "%" ++ hexByte b
  ) "file://"

/-- Split a NUL-delimited byte protocol. A terminal separator finishes the last field. -/
def splitNul (bytes : ByteArray) : List ByteArray := go 0 0 []
where
  go (start i : Nat) (fields : List ByteArray) : List ByteArray :=
    if h : i < bytes.size then
      if bytes[i] == 0 then go (i + 1) (i + 1) (bytes.extract start i :: fields)
      else go start (i + 1) fields
    else if start == i then fields.reverse else (bytes.extract start i :: fields).reverse

end Path
end LeanLS
