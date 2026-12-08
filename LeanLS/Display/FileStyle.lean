import LeanLS.Listing
import LeanLS.Display.Theme

namespace LeanLS

inductive IconTheme where
  | unicode | nerd
  deriving Inhabited, BEq

structure FileStyle where
  unicode : String
  nerd : String
  face : Face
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
  { style := ⟨"📘", "󰂺", .bold .gold⟩, stems := ["readme", "changelog", "contributing", "authors"] },
  { style := ⟨"§", "󰿃", .ink .gold⟩, stems := ["license", "licence", "copying", "notice"] },
  { style := ⟨"📝", "󰈙", .ink .gold⟩,
    extensions := ["md", "mdx", "rst", "txt", "adoc", "org", "tex", "doc", "docx", "odt"] },
  { style := ⟨"📕", "", .ink .red⟩, extensions := ["pdf", "epub"] },
  { style := ⟨"🔒", "", .ink .amber⟩, names := ["package-lock.json", "pnpm-lock.yaml", "bun.lockb"],
    extensions := ["lock"] },
  { style := ⟨"📦", "󰏗", .bold .violet⟩, names := [
      "cargo.toml", "package.json", "pyproject.toml", "go.mod", "go.sum", "gemfile", "composer.json",
      "lakefile.lean", "lakefile.toml", "lake-manifest.json"
    ] },
  { style := ⟨"⚒", "", .bold .amber⟩, stems := ["makefile", "gnumakefile", "dockerfile", "containerfile", "justfile"],
    names := ["cmakelists.txt", "meson.build", "build.ninja", "rakefile"], extensions := ["mk", "cmake", "gradle"] },
  { style := ⟨"⑂", "", .ink .orange⟩,
    names := [".gitignore", ".gitattributes", ".gitmodules", ".gitconfig", ".gitkeep"] },
  { style := ⟨"⚙", "", .ink .violet⟩, stems := [".env", "tsconfig"],
    names := [".editorconfig", ".dockerignore", ".envrc", ".npmrc", ".tool-versions", "lean-toolchain"],
    extensions := ["toml", "ini", "conf", "cfg", "yaml", "yml", "properties", "service", "plist"] },
  { style := ⟨"∀", "∀", .bold .teal⟩, extensions := ["lean"] },
  { style := ⟨"🦀", "", .ink .orange⟩, extensions := ["rs"] },
  { style := ⟨"🐍", "", .ink .gold⟩, extensions := ["py", "pyi", "pyw"] },
  { style := ⟨"JS", "", .ink .amber⟩, extensions := ["js", "jsx", "cjs", "mjs"] },
  { style := ⟨"TS", "", .ink .blue⟩, extensions := ["ts", "tsx", "cts", "mts"] },
  { style := ⟨"›_", "", .ink .green⟩, names := [".bashrc", ".zshrc", ".profile"],
    extensions := ["sh", "bash", "zsh", "fish", "ps1", "bat", "cmd"] },
  { style := ⟨"‹›", "", .ink .sky⟩, extensions := [
      "c", "h", "cc", "cpp", "hpp", "cs", "go", "java", "kt", "swift", "rb", "php", "lua", "r", "jl",
      "hs", "ml", "mli", "ex", "exs", "zig", "scala", "clj", "dart", "vue", "html", "css", "scss", "wasm", "sql"
    ] },
  { style := ⟨"{}", "", .ink .mint⟩, extensions := ["json", "jsonl", "ndjson", "xml", "geojson"] },
  { style := ⟨"≡", "󰌱", .ink .teal⟩, extensions := ["log"] },
  { style := ⟨"▦", "󰈛", .ink .green⟩, extensions := ["csv", "tsv", "xls", "xlsx", "ods", "parquet"] },
  { style := ⟨"▤", "", .ink .teal⟩, extensions := ["db", "sqlite", "sqlite3", "db3"] },
  { style := ⟨"🎨", "", .ink .pink⟩, extensions := [
      "jpg", "jpeg", "png", "gif", "svg", "webp", "heic", "avif", "tif", "tiff", "ico"
    ] },
  { style := ⟨"🎵", "", .ink .teal⟩, extensions := ["mp3", "ogg", "wav", "m4a", "flac", "aac", "opus", "aiff"] },
  { style := ⟨"🎬", "", .ink .violet⟩, extensions := ["mp4", "mkv", "mov", "webm", "avi", "m4v", "mpeg"] },
  { style := ⟨"🗜", "", .bold .red⟩, extensions := [
      "zip", "tar", "gz", "tgz", "bz2", "xz", "zst", "7z", "rar", "lz4", "jar", "deb", "rpm", "dmg"
    ] },
  { style := ⟨"Aa", "", .ink .pink⟩, extensions := ["ttf", "otf", "woff", "woff2"] },
  { style := ⟨"▧", "", .muted⟩, extensions := ["o", "a", "so", "dylib", "dll", "class", "olean", "ilean", "pyc"] }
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

structure DirColors where
  types : Std.HashMap String String := {}
  patterns : List (String × String) := []
  deriving Inhabited

/-- Only numeric SGR parameters from dircolors can reach the terminal. -/
def DirColors.fromEnv (value : String) : DirColors :=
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
    let (key, face) : String × Face := if has 0o1002 then ("tw", .badge .green)
      else if has 0o002 then ("ow", .badge .mint) else if has 0o1000 then ("st", .badge .blue) else ("di", .bold .blue)
    return (key, ⟨"📁", "", face⟩)
  | .link =>
    if e.link.any (·.health == LinkHealth.broken) then return ("or", ⟨"↛", "", .bold .red⟩)
    return ("ln", ⟨"↗", "", .ink .teal⟩)
  | .file =>
    let executable := e.info.executable
    let fallback := if executable then FileStyle.mk "▶" "" (.bold .green) else ⟨"📄", "", .plain⟩
    let style := (regularStyle e.name).getD fallback
    if has 0o4000 then return ("su", { style with face := .badge .red })
    if has 0o2000 then return ("sg", { style with face := .badge .amber })
    if executable then return ("ex", { style with face := .bold .green })
    return ("fi", style)
  | .socket => return ("so", ⟨"⇄", "", .ink .violet⟩)
  | .fifo => return ("pi", ⟨"⇥", "│", .ink .amber⟩)
  | .block => return ("bd", ⟨"▣", "", .bold .gold⟩)
  | .character => return ("cd", ⟨"▣", "", .bold .gold⟩)
  | .other => return ("no", ⟨"?", "?", .plain⟩)

/-- Filesystem kind controls link, directory and executable styling. Git ignore shading takes precedence. -/
def DirColors.appearance (p : DirColors) (e : Entry) : FileStyle := Id.run do
  let (key, style) := fileAppearance e
  if e.git.any (·.status == .ignored) then return { style with face := .ignored }
  if key == "fi" then
    if let some (_, color) := p.patterns.find? (fun (pat, _) => Platform.matchName pat e.name) then
      return { style with face := .dircolors color }
  if let some value := p.types[key]? then return { style with face := .dircolors value }
  return style

end LeanLS
