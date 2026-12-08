import LeanLS.Path

namespace LeanLS

inductive Kind where
  | file | directory | link | fifo | socket | block | character | other
  deriving Inhabited, BEq, Ord

def Kind.label : Kind → String
  | .file => "file"
  | .directory => "directory"
  | .link => "link"
  | .fifo => "fifo"
  | .socket => "socket"
  | .block => "block"
  | .character => "character"
  | .other => "other"

/-- Metadata from a single stat call. Times are signed nanoseconds since the Unix epoch. -/
structure FileInfo where
  mode : Nat
  size : Nat
  allocated : Nat
  device : Nat
  inode : Nat
  links : Nat
  uid : Nat
  gid : Nat
  modified : Int
  accessed : Int
  changed : Int
  specialDevice : Nat
  deriving Inhabited

def FileInfo.kind (s : FileInfo) : Kind :=
  match s.mode / 0o10000 with
  | 0o10 => .file
  | 0o04 => .directory
  | 0o12 => .link
  | 0o01 => .fifo
  | 0o14 => .socket
  | 0o06 => .block
  | 0o02 => .character
  | _ => .other

def FileInfo.executable (s : FileInfo) : Bool := s.kind == .file && (s.mode &&& 0o111) != 0

inductive ChildCount where
  | exact (count : Nat)
  | moreThan (limit : Nat)
  deriving Inhabited, BEq

inductive LinkHealth where
  | present | broken | inaccessible
  deriving Inhabited, BEq

structure LinkInfo where
  target : Path
  health : LinkHealth
  deriving Inhabited

end LeanLS
