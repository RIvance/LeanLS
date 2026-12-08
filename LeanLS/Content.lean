import LeanLS.FileInfo

namespace LeanLS.Content

@[extern "lls_digest"]
opaque digest (path : @& Path) (info : @& FileInfo) : IO UInt64

@[extern "lls_same_content"]
opaque sameContent (a : @& Path) (ai : @& FileInfo) (b : @& Path) (bi : @& FileInfo) : IO Bool

end LeanLS.Content
