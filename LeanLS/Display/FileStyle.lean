import LeanLS.Listing

namespace LeanLS

inductive IconTheme where
  | unicode | nerd
  deriving Inhabited, BEq

structure FileStyle where
  unicode : String
  nerd : String
  color : String
  deriving Inhabited

def FileStyle.icon (style : FileStyle) : IconTheme → String
  | .unicode => style.unicode
  | .nerd => style.nerd

private structure FileRole where
  style : FileStyle
  names : List String := []
  /-- Match the basename itself or a dotted variant, e.g. Dockerfile.release or .env.local. -/
  stems : List String := []
  extensions : List String := []

private def fileRoles : List FileRole := [
  { style := ⟨"📘", "󰂺", "1;33"⟩, stems := ["readme", "changelog", "contributing", "authors"] },
  { style := ⟨"§", "󰿃", "33"⟩, stems := ["license", "licence", "copying", "notice"] },
  { style := ⟨"📝", "󰈙", "33"⟩, extensions := ["md", "mdx", "rst", "txt", "adoc", "org", "tex", "doc", "docx", "odt"] },
  { style := ⟨"📕", "", "31"⟩, extensions := ["pdf", "epub"] },
  { style := ⟨"🔒", "", "33"⟩, names := ["package-lock.json", "pnpm-lock.yaml", "bun.lockb"], extensions := ["lock"] },
  { style := ⟨"📦", "󰏗", "1;35"⟩, names := [
      "cargo.toml", "package.json", "pyproject.toml", "go.mod", "go.sum", "gemfile", "composer.json",
      "lakefile.lean", "lakefile.toml", "lake-manifest.json"
    ] },
  { style := ⟨"⚒", "", "1;33"⟩, stems := ["makefile", "gnumakefile", "dockerfile", "containerfile", "justfile"],
    names := ["cmakelists.txt", "meson.build", "build.ninja", "rakefile"], extensions := ["mk", "cmake", "gradle"] },
  { style := ⟨"⑂", "", "31"⟩, names := [".gitignore", ".gitattributes", ".gitmodules", ".gitconfig", ".gitkeep"] },
  { style := ⟨"⚙", "", "35"⟩, stems := [".env", "tsconfig"],
    names := [".editorconfig", ".dockerignore", ".envrc", ".npmrc", ".tool-versions", "lean-toolchain"],
    extensions := ["toml", "ini", "conf", "cfg", "yaml", "yml", "properties", "service", "plist"] },
  { style := ⟨"∀", "∀", "1;36"⟩, extensions := ["lean"] },
  { style := ⟨"🦀", "", "33"⟩, extensions := ["rs"] },
  { style := ⟨"🐍", "", "33"⟩, extensions := ["py", "pyi", "pyw"] },
  { style := ⟨"JS", "", "33"⟩, extensions := ["js", "jsx", "cjs", "mjs"] },
  { style := ⟨"TS", "", "34"⟩, extensions := ["ts", "tsx", "cts", "mts"] },
  { style := ⟨"›_", "", "32"⟩, names := [".bashrc", ".zshrc", ".profile"],
    extensions := ["sh", "bash", "zsh", "fish", "ps1", "bat", "cmd"] },
  { style := ⟨"‹›", "", "36"⟩, extensions := [
      "c", "h", "cc", "cpp", "hpp", "cs", "go", "java", "kt", "swift", "rb", "php", "lua", "r", "jl",
      "hs", "ml", "mli", "ex", "exs", "zig", "scala", "clj", "dart", "vue", "html", "css", "scss", "wasm", "sql"
    ] },
  { style := ⟨"{}", "", "32"⟩, extensions := ["json", "jsonl", "ndjson", "xml", "geojson"] },
  { style := ⟨"≡", "󰌱", "36"⟩, extensions := ["log"] },
  { style := ⟨"▦", "󰈛", "32"⟩, extensions := ["csv", "tsv", "xls", "xlsx", "ods", "parquet"] },
  { style := ⟨"▤", "", "36"⟩, extensions := ["db", "sqlite", "sqlite3", "db3"] },
  { style := ⟨"🎨", "", "35"⟩, extensions := [
      "jpg", "jpeg", "png", "gif", "svg", "webp", "heic", "avif", "tif", "tiff", "ico"
    ] },
  { style := ⟨"🎵", "", "36"⟩, extensions := ["mp3", "ogg", "wav", "m4a", "flac", "aac", "opus", "aiff"] },
  { style := ⟨"🎬", "", "35"⟩, extensions := ["mp4", "mkv", "mov", "webm", "avi", "m4v", "mpeg"] },
  { style := ⟨"🗜", "", "1;31"⟩, extensions := [
      "zip", "tar", "gz", "tgz", "bz2", "xz", "zst", "7z", "rar", "lz4", "jar", "deb", "rpm", "dmg"
    ] },
  { style := ⟨"Aa", "", "35"⟩, extensions := ["ttf", "otf", "woff", "woff2"] },
  { style := ⟨"▧", "", "90"⟩, extensions := ["o", "a", "so", "dylib", "dll", "class", "olean", "ilean", "pyc"] }
]

private structure FileTypes where
  names : Std.HashMap String FileStyle := {}
  stems : Std.HashMap String FileStyle := {}
  extensions : Std.HashMap String FileStyle := {}

private def fileTypes : FileTypes :=
  fileRoles.foldl (fun types role =>
    let insert := fun (m : Std.HashMap String FileStyle) key => m.insert key role.style
    ⟨role.names.foldl insert types.names, role.stems.foldl insert types.stems,
      role.extensions.foldl insert types.extensions⟩
  ) {}

private def regularStyle (name : Path) : Option FileStyle := do
  if let some text := String.fromUTF8? name.bytes then
    let lower := text.toLower
    if let some s := fileTypes.names[lower]? then return s
    let stem := if lower.startsWith "." then "." ++ ((lower.drop 1).takeWhile (· != '.')).toString
      else (lower.takeWhile (· != '.')).toString
    if let some s := fileTypes.stems[stem]? then return s
  let ext ← String.fromUTF8? name.extension
  fileTypes.extensions[ext.toLower]?

structure Palette where
  types : Std.HashMap String String := {}
  patterns : List (String × String) := []
  deriving Inhabited

/-- Only numeric SGR parameters from dircolors can reach the terminal. -/
def Palette.fromEnv (value : String) : Palette :=
  (value.splitOn ":").foldl (fun p field => Id.run do
    let [key, code] := field.splitOn "=" | return p
    if !code.toList.all (fun c => c.isDigit || c == ';') then return p
    if key.startsWith "*" then return { p with patterns := (key, code) :: p.patterns }
    return { p with types := p.types.insert key code }
  ) {}

private def fileAppearance (e : Entry) : String × FileStyle := Id.run do
  let has := fun mask => (e.info.mode &&& mask) == mask
  match e.info.kind with
  | .directory =>
    let (key, color) := if has 0o1002 then ("tw", "30;42") else if has 0o002 then ("ow", "34;42")
      else if has 0o1000 then ("st", "37;44") else ("di", "1;34")
    return (key, ⟨"📁", "", color⟩)
  | .link =>
    if e.link.any (·.health == LinkHealth.broken) then return ("or", ⟨"↛", "", "1;31"⟩)
    return ("ln", ⟨"↗", "", "36"⟩)
  | .file =>
    let executable := e.info.executable
    let fallback := if executable then FileStyle.mk "▶" "" "1;32" else ⟨"📄", "", ""⟩
    let style := (regularStyle e.name).getD fallback
    if has 0o4000 then return ("su", { style with color := "37;41" })
    if has 0o2000 then return ("sg", { style with color := "30;43" })
    if executable then return ("ex", { style with color := "1;32" })
    return ("fi", style)
  | .socket => return ("so", ⟨"⇄", "", "35"⟩)
  | .fifo => return ("pi", ⟨"⇥", "│", "33"⟩)
  | .block => return ("bd", ⟨"▣", "", "1;33"⟩)
  | .character => return ("cd", ⟨"▣", "", "1;33"⟩)
  | .other => return ("no", ⟨"?", "?", ""⟩)

/-- Filesystem kind controls link, directory and executable styling. Git ignore shading takes precedence. -/
def Palette.appearance (p : Palette) (e : Entry) : FileStyle := Id.run do
  let (key, style) := fileAppearance e
  if e.git.any (·.status == .ignored) then return { style with color := "2;90" }
  if key == "fi" then
    if let some (_, color) := p.patterns.find? (fun (pat, _) => Platform.matchName pat e.name) then
      return { style with color }
  return { style with color := p.types[key]?.getD style.color }

end LeanLS
