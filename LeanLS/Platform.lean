import LeanLS.FileInfo

namespace LeanLS.Platform

@[extern "lls_stat"]
opaque stat (path : @& Path) (follow : Bool := false) : IO FileInfo

@[extern "lls_read_dir"]
opaque readDir (dir : @& Path) (expected : @& FileInfo) : IO (Array Path)

@[export lls_mk_child_count]
private def mkChildCount (count : Nat) (more : Bool) : ChildCount := if more then .moreThan count else .exact count

/-- Count immediate names, including dotfiles, without following links or buffering directory contents. -/
@[extern "lls_count_children"]
opaque countChildren (dir : @& Path) (expected : @& FileInfo) (limit : USize) : IO ChildCount

@[export lls_mk_link_info]
private def mkLinkInfo (target : Path) (health : LinkHealth) : LinkInfo := ⟨target, health⟩

@[extern "lls_link_info"]
opaque linkInfo (path : @& Path) : IO LinkInfo

@[extern "lls_real_path"]
opaque realPath (path : @& Path) : IO Path

@[extern "lls_raw_arguments"]
private opaque rawArguments : IO (Array Path)

/-- Lean's runtime decodes argv as UTF-8. Recover the OS bytes when that decoding may be lossy. -/
def arguments (args : List String) : IO (List Path) := do
  if args.any (·.contains '�') then return (← rawArguments).toList
  return args.map Path.ofString

@[extern "lls_name_for_id"]
opaque nameForId (id : UInt64) (group : Bool) : IO (Option Path)

@[extern "lls_local_time"]
opaque localTime (seconds : Int64) : IO String

@[extern "lls_terminal_width"]
opaque terminalWidth : BaseIO Nat

/-- Query a foreground terminal for its default background. Return only the payload of a complete OSC 11 reply. -/
@[extern "lls_background_report"]
opaque backgroundReport (timeoutMs : UInt32) : IO (Option ByteArray)

@[extern "lls_init_locale"]
opaque initLocale : BaseIO Unit

@[extern "lls_cell_width"]
opaque cellWidth (text : @& String) : Nat

@[extern "lls_matches"]
opaque matchName (pattern : @& String) (name : @& Path) : Bool

@[extern "lls_read_file"]
opaque readFile (path : @& Path) : IO ByteArray

end LeanLS.Platform
