import Lean.Data.Json.FromToJson.Basic
import Lean.Data.Json.Parser
import LeanLS.Display.Theme

open System
open Lean (Json)

private structure Fixture where
  bin : FilePath
  dir : FilePath
  env : Array (String × Option String)

private structure Output where
  code : UInt32
  bytes : ByteArray
  stderr : String

private def check (test : Bool) (message : String) : IO Unit := do
  if !test then throw (IO.userError message)

private def Fixture.run
  (f : Fixture) (args : Array String) (input : ByteArray := .empty)
: IO Output := do
  let child ← IO.Process.spawn {
    cmd := f.bin.toString, args, cwd := f.dir, env := f.env, stdin := .piped, stdout := .piped, stderr := .piped
  }
  let output ← IO.asTask child.stdout.readBinToEnd .dedicated
  let errors ← IO.asTask child.stderr.readToEnd .dedicated
  let child ← do
    let (stdin, child) ← child.takeStdin
    stdin.write input
    stdin.flush
    pure child
  let code ← child.wait
  return ⟨code, ← IO.ofExcept output.get, ← IO.ofExcept errors.get⟩

private def Fixture.ok (f : Fixture) (args : Array String) : IO String := do
  let out ← f.run args
  check (out.code == 0 && out.stderr.isEmpty) s!"{args}: exit {out.code}: {out.stderr}"
  return String.fromUTF8! out.bytes

private def Fixture.shell (f : Fixture) (cmd : String) : IO Unit := do
  let _ ← IO.Process.run { cmd := "sh", args := #["-ec", cmd], cwd := f.dir, env := f.env }

private def Fixture.terminalProcess
  (f : Fixture) (args : Array String) (width : Nat) (settings : Array (String × Option String))
  (verifyMode : Bool := false)
: IO.Process.SpawnArgs := Id.run do
  let quoted := args.toList.map fun s => "'" ++ s.replace "'" "'\\''" ++ "'"
  let listing := "\"$LLS_TEST_BIN\" " ++ String.intercalate " " quoted
  let command := if verifyMode then
      "saved=$(stty -g); " ++ listing ++ " && test \"$saved\" = \"$(stty -g)\" && echo restored; " ++
        "stty -icanon min 0 time 1; IFS= read -r line && echo \"next=$line\"; stty \"$saved\""
    else "exec " ++ listing
  let cmd := s!"stty cols {width} rows 24; " ++ command
  let runner := if System.Platform.isOSX then #["-q", "/dev/null", "sh", "-c", cmd] else #["-qec", cmd, "/dev/null"]
  let locale := if System.Platform.isOSX then "en_US.UTF-8" else "C.UTF-8"
  let env := f.env ++ #[("LLS_TEST_BIN", some f.bin.toString), ("TERM", some "xterm-256color"),
    ("NO_COLOR", none), ("COLUMNS", none), ("LC_ALL", some locale),
    ("COLORFGBG", some "15;0"), ("COLORTERM", none)] ++ settings
  return { cmd := "script", args := runner, cwd := f.dir, env }

private def Fixture.tty
  (f : Fixture) (args : Array String := #[]) (width : Nat := 96) (settings : Array (String × Option String) := #[])
: IO String := do
  let out ← IO.Process.output (f.terminalProcess args width settings)
  check (out.exitCode == 0 && out.stderr.isEmpty) s!"terminal {args}: {out.stderr}{out.stdout}"
  return out.stdout.replace "\r" ""

/-- Act as the emulator on the master side of script's PTY. Send a reply only after seeing the actual query. -/
private def Fixture.backgroundExchange (f : Fixture) (reply : Option String) : IO String := do
  let process := f.terminalProcess #[] 96 #[("COLORFGBG", none)] true
  let child ← IO.Process.spawn { process with stdin := .piped, stdout := .piped, stderr := .piped }
  let query := "\x1b]11;?\x07".toUTF8
  let mut seen := ByteArray.empty
  repeat
    let b ← child.stdout.read 1
    if b.isEmpty then break
    seen := seen ++ b
    if seen.extract (seen.size - query.size) seen.size == query then
      if let some frame := reply then
        child.stdin.write (frame ++ "typeahead\n").toUTF8
        child.stdin.flush
      break
    if seen.size > 256 then break
  let output := String.fromUTF8! (seen ++ (← child.stdout.readBinToEnd))
  let errors ← child.stderr.readToEnd
  let code ← child.wait
  check (code == 0 && errors.isEmpty && output.contains "\x1b]11;?\x07" && output.contains "restored")
    s!"background query or tty restoration failed: {output}{errors}"
  if reply.isSome then check (output.contains "next=typeahead") "query consumed input following its reply"
  return output

private def Fixture.json (f : Fixture) (args : Array String) : IO (Array Json) := do
  let s ← f.ok (args.push "--json")
  IO.ofExcept ((Json.parse s >>= Json.getArr?).mapError IO.userError)

private def field (j : Json) (key : String) : IO Json := IO.ofExcept ((j.getObjVal? key).mapError IO.userError)

private def string (j : Json) (key : String) : IO String :=
  IO.ofExcept ((j.getObjValAs? String key).mapError IO.userError)

private def named (items : Array Json) (name : String) : IO Json := do
  let some item := items.find? (fun j => (j.getObjValAs? String "name").toOption == some name)
    | throw (IO.userError s!"missing {name} in {items}")
  return item

private def listing (f : Fixture) : IO Unit := do
  f.shell "mkdir -p dir/nested; touch v2 v10 .hide ./-odd; printf abc > dir/nested/data"
  f.shell "ln -s dir alias; ln -s missing broken"
  let base ← f.ok #[]
  check (base == "-odd\nalias\nbroken\ndir\nv2\nv10\n") s!"natural order or default visibility: {base}"
  let all ← f.ok #["-a1r", "--group-dirs"]
  check (all.startsWith "dir\n" && all.contains ".hide\n") "hidden, grouping and reverse"
  check ((← f.ok #["--", "-odd"]) == "-odd\n") "end of flags"
  check ((← f.ok #["alias/"]) == "nested\n") "explicit trailing slash on a directory link"
  check ((← f.ok #["-T", "--match", "data"]) == ".\n└── dir\n    └── nested\n        └── data\n") "filtered tree"
  check ((← f.ok #["-RL2", "--type", "file", "--match", "data"]).isEmpty) "depth"
  check ((← f.ok #["-R", "--match", "data", "-Inested"]).isEmpty) "prune excluded subtrees"
  let aliasDir ← f.json #["-d", "--match=alias", "alias/"]
  check (aliasDir.size == 1 && (← string aliasDir[0]! "name") == "alias") "lexical basename of a trailing-slash operand"
  let rows ← f.json #["-R", "--type", "file", "--min-size", "3B", "--max-size=3"]
  check (rows.size == 1 && (← string rows[0]! "path") == "dir/nested/data") "JSON contains only selected matches"
  let info ← named (← f.json #[]) "broken"
  check ((← string (← field info "link") "health") == "broken") "dangling link metadata"
  let details ← f.ok #["-ldHF", "--columns=octal,links,size,name", "--bytes", "broken"]
  check (details.contains "OCTAL" && details.contains "broken@ → missing") "custom columns and link target"
  let failed ← f.run #["--json", "absent", "v2"]
  check (failed.code == 1 && failed.stderr.contains "absent" && (String.fromUTF8! failed.bytes).contains "v2")
    "partial operand failure"
  for args in [#["--no-such-flag"], #["-L"], #["--width=0"], #["--date=bad"],
      #["--no-git", "--changes"], #["-li", "--no-git"], #["--min-size=2MB", "--max-size=1MiB"]] do
    let out ← f.run args
    check (out.code == 2 && out.bytes.isEmpty && !out.stderr.isEmpty) s!"usage diagnostics for {args}"

private def gitIntegration (f : Fixture) : IO Unit := do
  f.shell "git init -q; mkdir -p src cache deep; touch src/keep.log src/both src/clean src/old; git add ."
  f.shell "git -c user.name=T -c user.email=t@test commit -qm base; git mv src/old src/new"
  f.shell "printf '*.log\ncache/\n!allow.log\n' > .gitignore; printf 'local.*\n' > src/.gitignore"
  f.shell "printf 'secret\n' >> .git/info/exclude"
  f.shell "touch secret src/err.log src/allow.log src/local.tmp cache/n cache/keep"
  f.shell "printf 1 > src/both; git add src/both; printf 2 >> src/both; touch ':(literal).log'"
  let git := fun (rows : Array Json) n => do field (← named rows n) "git"
  let rows ← f.json #["-R", "--explain-ignore"]
  check ((← string (← git rows "keep.log") "status") == "  ") "tracked files override ignore patterns"
  check ((← string (← git rows "allow.log") "status") == "??") "negated ignore pattern"
  check ((← string (← git rows "both") "status") == "MM") "staged and unstaged changes are distinct"
  let grid ← f.tty #["src"] 96 #[("NO_COLOR", some "1")]
  check (grid.contains "both [MM]" && grid.contains "err.log !!") "default grid marks Git changes and ignored names"
  let table ← f.tty #["-l", "src"]
  check (table.contains "\x1b[38;5;114mM\x1b[0m\x1b[38;5;215mM\x1b[0m" && table.contains "2 staged" &&
    table.contains "1 unstaged" && table.contains "2 ignored") "two Git columns and summary reflect the selected rows"
  let rootTable ← f.tty #["-l"] 96 #[("NO_COLOR", some "1")]
  check (rootTable.contains "~" && !rootTable.contains "staged") "directory rollups do not inflate the summary"
  let rename ← git rows "new"
  check ((← string rename "status") == "R " && (← string rename "from") == "src/old") "NUL-delimited rename pair"
  for (name, source, pattern) in [("err.log", ".gitignore", "*.log"), ("n", ".gitignore", "cache/"),
      ("secret", ".git/info/exclude", "secret"), ("local.tmp", "src/.gitignore", "local.*"),
      (":(literal).log", ".gitignore", "*.log")] do
    let mark ← git rows name
    let rule ← field mark "ignoreRule"
    check ((← string mark "status") == "!!" && (← string rule "source") == source &&
      (← string rule "pattern") == pattern) s!"ignore provenance for {name}"
  check ((← f.ok #["--ignored", "--explain-ignore", "src"]).contains "err.log  ← .gitignore:1  *.log")
    "shallow ignore query from a subdirectory"
  let changed ← f.ok #["--changes", "-R"]
  check (changed.contains "src/both\n" && !changed.contains "err.log" && !changed.contains "src/clean")
    "worktree changes filter"
  check ((← f.ok #["--changes", "--no-ignored", "-R"]) == changed) "pruning ignored paths preserves changes selection"
  let visible ← f.ok #["-R", "--git-ignore"]
  check (!visible.contains "cache" && visible.contains "src/keep.log") "ignored subtree pruning"
  check ((← f.ok #["-Ri"]) == visible && (← f.ok #["--no-ignored", "-R"]) == visible) "Git ignore aliases"
  check ((← f.ok #["-Ti", "cache"]).isEmpty && (← f.ok #["-Ti", "deep"]) == "deep\n")
    "pruned roots and empty directories have distinct tree output"
  check ((← f.ok #["-i", "cache", "src"]) == (← f.ok #["-i", "src"])) "pruned operands leave no headings"
  let filtered ← f.tty #["-li", "src"] 96 #[("NO_COLOR", some "1")]
  check (filtered.contains "GIT" && filtered.contains "keep.log" && filtered.contains "allow.log" &&
    !filtered.contains "err.log" && !filtered.contains "ignored") "long listing and summary respect -i"
  check ((← f.ok #["-iRI*.log", "--type=file"]) == "src/both\nsrc/clean\nsrc/new\n")
    "Git pruning combines with uppercase -I globs"
  let color ← f.ok #["--color=always", "-1"]
  check (color.contains "\x1b[2;90mcache\x1b[0m" && !color.contains "\x1b[2;90msrc") "ignored-name style"
  let noGit ← f.ok #["--no-git", "--color=always", "-1"]
  check (!noGit.contains "\x1b[2;90mcache") "Git opt-out"
  let override ← f.tty #["-1", "--icons=never", "src"] 96 #[("LS_COLORS", some "*.log=4;33")]
  check (override.contains "\x1b[38;5;244merr.log\x1b[0m" && override.contains "\x1b[4;33mkeep.log\x1b[0m")
    "ignore shading overrides suffix colors only on ignored paths"
  f.shell "git worktree add --quiet -b second ../linked"
  f.shell "printf '*.out\n' > ../linked/.gitignore; touch ../linked/test.out"
  let linked := { f with dir := f.dir.parent.get! / "linked" }
  check ((← linked.ok #["--explain-ignore", "--ignored"]) == "test.out  ← .gitignore:1  *.out\n") "linked worktree"
  f.shell "mkdir inner; git -C inner init -q; printf 'generated\n' > inner/.gitignore; touch inner/generated"
  check ((← f.ok #["-R", "--ignored", "--explain-ignore"]).contains "inner/generated  ← .gitignore:1  generated")
    "nested worktree uses its own rules"
  f.shell "mkdir left right; touch left/stay right/stay; printf moved > left/moved; git add left right"
  f.shell "git -c user.name=T -c user.email=t@test commit -qm move-base; git mv left/moved right/moved"
  let moved ← f.json #[]
  for dir in ["left", "right"] do
    check ((← field (← git moved dir) "changedBelow") == Lean.toJson 1) "both parents of a rename are changed"
  let missingGit := { f with env := f.env.push ("PATH", some "/nonexistent") }
  check ((← missingGit.ok #["--color=always", "-1"]).contains "src") "ordinary listing without Git installed"
  check ((← missingGit.run #["--git"]).code == 1) "explicit Git request reports missing Git"
  let unknown ← missingGit.run #["--no-ignored", "-0"]
  check (unknown.code == 1 && unknown.bytes.isEmpty) "unknown ignore decisions cannot select visible paths"

private def gitPruning (f : Fixture) : IO Unit := do
  f.shell "git init -q; mkdir -p src/cache other; printf abc > src/code; touch other/clean; git add ."
  f.shell "git -c user.name=T -c user.email=t@test commit -qm base"
  f.shell "printf 'cache/\n*.log\n' > .gitignore; printf d >> src/code; printf log > src/build.log"
  f.shell "printf data > src/cache/file; git -C src/cache init -q"
  check ((← f.ok #["--changes", "--du", "-L1"]) == "11 B  src\n") "row selection alone keeps the subtree total"
  for flags in [#["--changes", "-i"], #["--git-ignore", "--changes"], #["--changes", "--no-ignored"]] do
    check ((← f.ok (flags ++ #["--du", "-L1"])) == "4 B  src\n") "prune before accounting in either flag order"
    check ((← f.ok (flags.push "-R")) == "src\nsrc/code\n") "skip nested worktrees inside pruned directories"
  f.shell "mkdir before after; printf generated > before/draft.log; printf edited > after/draft.log"
  f.shell "printf '!draft.log\n' > after/.gitignore"
  let rows ← f.json #["--diff", "-i", "--changes", "before", "after"]
  check (rows.size == 1 && (← string (← named rows "draft.log") "difference") == "added")
    "diff prunes ignored paths on each side before matching changed entries"
  f.shell "mkdir cache; touch cache/hidden"
  let pruned ← f.json #["--diff", "-i", "cache", "after"]
  check (pruned.size == 1 && (← string (← named pruned "draft.log") "difference") == "added")
    "a pruned comparison root contributes an empty tree"

private def gitConflicts (f : Fixture) : IO Unit := do
  f.shell "git init -q; git config user.name T; git config user.email t@test; echo base > both; git add both"
  f.shell "git commit -qm base; git checkout -qb peer; echo peer > both; cp both new; git add both new"
  f.shell "git commit -qm peer"
  f.shell "git checkout -q -; echo local > both; cp both new; git add both new; git commit -qm local"
  f.shell "if git merge --no-edit peer >/dev/null 2>&1; then exit 1; fi"
  let out ← f.tty #["-l"]
  check (out.contains "\x1b[1;38;5;203mAA\x1b[0m" && out.contains "\x1b[1;38;5;203mUU\x1b[0m" &&
    out.contains "2 conflicts" && !out.contains "staged") "conflicts have their own status and summary count"

private def fileQueries (f : Fixture) : IO Unit := do
  f.shell "mkdir -p a/n b empty; printf abcdef > a/n/first; cp a/n/first b/copy; printf ABCDEF > different"
  f.shell "ln a/n/first hard; ln -s a/n/first link; mkfifo pipe; printf ab > small; printf hidden > .hidden"
  check ((← f.ok #["--top=2", "--no-git", "--columns", "name"]) == "b/copy\ndifferent\n") "global top with stable ties"
  let ranked ← f.json #["--top=20", "--no-git", "a", "a/n", "hard", "b"]
  check (ranked.size == 2) "overlapping operands and hard links occupy one rank per inode"
  let dirs ← f.json #["--no-git", "--du", "-L1", "--type", "dir"]
  check ((← field (← named dirs "a") "totalBytes") == Lean.toJson 6) "totals independent of display depth"
  check ((← field (← named dirs "empty") "totalBytes") == Lean.toJson 0) "empty directory total"
  let files ← f.json #["--duplicates"]
  check (files.size == 2) "byte-exact duplicate group excludes same-size mismatches, empty files, links and aliases"
  for j in files do check ((← field j "duplicateGroup") == Lean.toJson 1) "duplicate group identity"
  let old ← f.ok #["--since=1d", "--match", "small"]
  check (old == "small\n") "modified within duration"
  f.shell "touch -t 200001010000 small"
  check ((← f.ok #["--older-than=4w", "--match", "small"]) == "small\n") "older file filter"

private def comparison (f : Fixture) : IO Unit := do
  f.shell "mkdir -p old/dir new/dir; printf abc > old/dir/x; printf abd > new/dir/x; touch -r old/dir/x new/dir/x"
  f.shell "touch old/gone new/added old/mode new/mode old/equal new/equal; chmod 600 old/mode; chmod 644 new/mode"
  f.shell "ln -s a old/link; ln -s b new/link; mkdir old/type; touch new/type; touch old/type/child"
  let rows ← f.json #["--diff", "old", "new"]
  check (rows.size == 7) s!"difference rows: {rows}"
  for (name, changedField) in [("x", "content"), ("mode", "mode"), ("link", "target"), ("type", "type")] do
    let fields ← field (← named rows name) "changedFields"
    check (fields.getArr?.toOption.any (·.contains (.str changedField))) s!"{name} comparison reason"
  check ((← string (← named rows "gone") "difference") == "removed") "left-only path"
  check ((← string (← named rows "added") "difference") == "added") "right-only path"
  let tree ← f.ok #["--diff", "-T", "--match", "x", "old", "new"]
  check (tree.contains "└── dir" && tree.contains "└── x" && tree.contains "content") "comparison tree"
  f.shell "printf LONGER > new/dir/x"
  let bySize ← f.json #["--diff", "--min-size=5", "--match=x", "old", "new"]
  check (bySize.size == 1 && (← string bySize[0]! "difference") == "changed") "pair before filtering"
  let failed ← f.run #["--diff", "--json", "absent", "new"]
  check (failed.code == 1 && failed.bytes == "[]\n".toUTF8) "incomplete scan cannot report false additions"

private def pipelineAssertions (f : Fixture) : IO Unit := do
  -- Create a byte name that cannot pass through a Lean String and one that contains a real newline.
  f.shell "touch \"$(printf 'x\\377')\" \"$(printf 'line\\nbreak')\" \"$(printf 'escape\\033')\"; mkdir 寬"
  f.shell "touch \"$(printf 'role\\377.LeAn')\""
  let styled ← f.ok #["--icons=always", "--match=role*"]
  check (styled.contains "∀  role\\xFF.LeAn") "an intact suffix identifies a file with a non-UTF-8 basename"
  let display ← f.ok #["-1"]
  check (display.contains "x\\xFF" && display.contains "line\\nbreak" && display.contains "escape\\x1B") "safe labels"
  let records ← f.run #["-0", "--match", "x*"]
  let bytePath := "x".toUTF8.push 255 |>.push 0
  check (records.code == 0 && records.bytes == bytePath) "lossless NUL output"
  let roundTrip ← f.run #["--files0-from=-", "-d0"] bytePath
  check (roundTrip.code == 0 && roundTrip.bytes == bytePath) "NUL input/output round trip"
  let empty ← f.run #["--files0-from=-", "--json"]
  check (empty.code == 0 && empty.bytes == "[]\n".toUTF8) "empty input selects nothing"
  let json ← f.json #["--match", "x*"]
  check (json.size == 1 && (← field json[0]! "path") == .null && (← string json[0]! "pathHex") == "78FF")
    "raw JSON path"
  let raw := { f with env := f.env.push ("LLS_TEST_BIN", some f.bin.toString) }
  raw.shell "\"$LLS_TEST_BIN\" -d0 \"$(printf 'x\\377')\" > direct.out"
  check ((← IO.FS.readBinFile (f.dir / "direct.out")) == bytePath) "raw command-line operand"
  let links ← f.ok #["--hyperlink=always", "--match", "line*"]
  check (links.contains "file:///" && links.contains "line%0Abreak") "encoded hyperlink target"
  f.shell "mkdir layout; touch layout/a layout/bb layout/ccc layout/dddd"
  check ((← f.ok #["--grid", "--width", "9", "layout"]) == "a    bb\nccc  dddd\n") "width-aware grid"
  check ((← f.ok #["-Gw1", "layout"]) == "a\nbb\nccc\ndddd\n") "narrow grid"

private def pipelines (f : Fixture) : IO Unit := do
  try pipelineAssertions f
  finally f.shell "rm -f \"$(printf 'x\\377')\" \"$(printf 'role\\377.LeAn')\""

private def terminal (f : Fixture) : IO Unit := do
  f.shell "mkdir src; touch src/.hidden src/note Main.lean README.md lakefile.toml cover.PNG archive.tar.gz 寬.md"
  f.shell "touch odd run bundle.ZIP"
  f.shell "chmod +x run; ln -s nowhere broken; touch -t 200001020304 README.md"
  f.shell "dd if=/dev/zero of=large.dat bs=1024 count=1 seek=2047 2>/dev/null"
  let monochrome := #[("NO_COLOR", some "1")]
  let grid ← f.tty #[] 96 monochrome
  for (glyph, name) in [("📁", "src"), ("∀", "Main.lean"), ("📘", "README.md"), ("📋", "lakefile.toml"),
      ("🎨", "cover.PNG"), ("📦", "archive.tar.gz"), ("📦", "bundle.ZIP"), ("▶", "run"), ("↛", "broken"),
      ("📄", "odd")] do
    check (grid.contains (glyph ++ " " ++ name) || grid.contains (glyph ++ "  " ++ name)) s!"grid icon for {name}"
  check (!grid.contains '\x1b' && grid.contains "1 directory" && grid.contains "1 link") "monochrome overview"
  let cLocale ← f.tty #[] 96 (monochrome.push ("LC_ALL", some "C"))
  check (cLocale == grid) "Unicode icons and names occupy the same terminal cells in the C locale"
  let styled ← f.tty
  for code in ["1;38;5;75", "1;38;5;80", "1;38;5;222", "1;38;5;141", "1;38;5;114", "1;38;5;203"] do
    check (styled.contains ("\x1b[" ++ code ++ "m")) s!"terminal style {code}"
  let detail ← f.tty #["-l"] 96 monochrome
  for label in ["MODE", "OWNER", "SIZE / ITEMS", "MODIFIED", "NAME", "2 items", "2 MiB", "2000-01-02 03:04",
      "→ nowhere [broken]", "📦 bundle.ZIP", "📋 lakefile.toml"] do
    check (detail.contains label) s!"default long listing includes {label}"
  check (!detail.contains "LINKS" && !detail.contains "GIT" && !detail.contains '\x1b') "contextual long columns"
  let recent := (detail.splitOn "\n").find? (·.contains "Main.lean")
  check (recent.any fun line => line.contains "now" || line.contains "s ago") "recent files show their age"
  let bright ← f.tty #["-l"]
  check (bright.contains "\x1b[1;38;5;215m2 MiB\x1b[0m" && bright.contains "\x1b[38;5;246m2000-01-02 03:04" &&
    bright.contains "\x1b[1;38;5;121m") "size and timestamp colors"
  let narrow ← f.tty #["-l"] 38 monochrome
  check (!narrow.contains "OWNER" && narrow.contains "SIZE / ITEMS" && narrow.contains "archive.tar.gz")
    "narrow long view"
  let forced ← f.tty #["--columns=owner,modified,name", "--no-header", "--icons=never"] 12 monochrome
  check (forced.contains "2000-01-02 03:04" && !forced.contains "📘" && !forced.contains "OWNER")
    "explicit columns survive narrow terminals"
  let nerd ← f.tty #["--icon-theme=nerd", "--no-summary", "src"] 96 monochrome
  check (nerd.contains " note" && !nerd.contains "1 file") "Nerd Font theme and opt-out of summary"
  let dumb ← f.tty #["src"] 96 #[("TERM", some "dumb")]
  check (dumb == "note\n") "dumb terminal uses plain output"
  let json ← f.tty #["-l", "--json", "src"]
  check (!json.contains '\x1b' && (Json.parse json >>= Json.getArr?).toOption.any (·.size == 1)) "TTY JSON is clean"
  let resized ← f.tty #["-l", "--bytes"] 96 monochrome
  check (resized.contains "2097152" && !resized.contains "items" && !resized.contains "SIZE / ITEMS")
    "byte display includes directory sizes"
  let palette ← f.tty #["-1", "--icons=never"] 96 #[("LS_COLORS", some "*.lean=4;35:di=31")]
  check (palette.contains "\x1b[4;35mMain.lean\x1b[0m" && palette.contains "\x1b[31msrc\x1b[0m")
    "dircolors overrides the built-in palette"
  let piped := { f with env := f.env ++ #[("NO_COLOR", none), ("TERM", some "xterm-256color")] }
  check ((← piped.ok #["src"]) == "note\n") "default pipe stays plain in a color-capable shell"
  let longPipe ← piped.ok #["-l", "src"]
  check (!longPipe.contains '\x1b' && !longPipe.contains "NAME" && !longPipe.contains "📄" && longPipe.endsWith "note\n")
    "piped long listing keeps fixed metadata and one row per entry"
  f.shell "touch terminal-width-test.txt"
  let fit := #["-l", "--icons=never", "--date=iso", "--no-summary", "terminal-width-test.txt"]
  let compact ← f.tty fit 64 monochrome
  let narrower ← f.tty fit 63 monochrome
  let nameOnly ← f.tty fit 23 monochrome
  for (width, output) in [(64, compact), (63, narrower), (23, nameOnly)] do
    check ((output.splitOn "\n").all (·.length ≤ width) && output.contains "terminal-width-test.txt")
      s!"long rows fit {width} columns with the full name"
  check (compact.contains "MODE" && compact.contains "MODIFIED" && !narrower.contains "MODE" &&
    narrower.contains "MODIFIED") "tighten spacing before dropping metadata"
  f.shell "ln Main.lean other.lean"
  check ((← f.tty #["-l"] 96 monochrome).contains "LINKS") "multiple links reveal the count column"

private def themeContrast : IO Unit := do
  let cases : List (String × LeanLS.RGB) := [
    ("rgb:f/00/800", ⟨255, 0, 128⟩), ("rgb:ABC/1234/9", ⟨171, 18, 153⟩),
    ("#fff", ⟨255, 255, 255⟩), ("#000080", ⟨0, 0, 128⟩)
  ]
  for (value, expected) in cases do check (LeanLS.RGB.ofReport value == some expected) s!"RGB report {value}"
  for bad in ["", "rgb:/0/0", "rgb:12345/0/f", "rgb:x/0/0", "#12345", "rgb:f/f/f/foo"] do
    check (LeanLS.RGB.ofReport bad == none) s!"invalid RGB report {bad}"
  for (hint, n) in [("15;232", 232), ("0;default;255", 255), ("7; 60 ", 60)] do
    check (LeanLS.RGB.ofColorFGBG hint == some (LeanLS.RGB.ofIndex n)) s!"indexed background hint {hint}"
  for hint in ["", "15", "0;default", "0;256", "0;-1"] do
    check (LeanLS.RGB.ofColorFGBG hint == none) s!"invalid color index {hint}"
  for bg in ["#14151d", "#fff8ed", "#006d80", "#888", "#af5f87"] do
    let surface := (LeanLS.RGB.ofReport bg).get!
    let background := surface.luminance
    let ratio := fun (fg : Float) => (max fg background + 0.05) / (min fg background + 0.05)
    for (theme, goal) in [(LeanLS.ThemeChoice.auto, (4.5 : Float)), (.highContrast, 7)] do
      let colors := LeanLS.ColorScheme.forBackground theme (some surface)
      for ink in [LeanLS.Swatch.blue, .teal, .amber, .green, .violet, .red, .muted, .ignored] do
        let sgr := colors.sgr (.ink ink)
        let some n := (sgr.dropPrefix? "38;5;").bind (·.toString.toNat?) | throw (IO.userError s!"invalid SGR {sgr}")
        let actual := ratio (LeanLS.RGB.ofIndex n.toUInt8).luminance
        check (16 ≤ n && n ≤ 255 && actual ≥ min goal (max (ratio 0) (ratio 1))) s!"contrast for {sgr} on {bg}"

private def themes (f : Fixture) : IO Unit := do
  themeContrast
  f.shell "mkdir src; touch App.lean README.md"
  let light ← f.tty #[] 96 #[("COLORFGBG", some "0;default;15")]
  let dark ← f.tty
  check (dark.contains "\x1b[1;38;5;75m📁" && light.contains "\x1b[1;38;5;25m📁") "automatic dark and light palettes"
  let absent := #[("COLORFGBG", none)]
  let classic ← f.tty #["--theme=terminal"] 96 absent
  check (classic.contains "\x1b[1;34m📁" && !classic.contains "38;5;" && !classic.contains "\x1b]")
    "terminal palette uses the terminal's own slots without a query"
  check ((← f.tty #[] 96 #[("TERM", some "xterm"), ("COLORFGBG", none)]) == classic) "basic-color terminal"
  let direct ← f.tty #[] 96 #[("TERM", some "xterm"), ("COLORTERM", some "truecolor")]
  check (direct == dark) "truecolor terminal supports the indexed palette"
  let pinned ← f.tty #["--theme=dark"] 96 #[("COLORFGBG", some "0;15")]
  check (pinned.contains "\x1b[1;38;5;75m📁" && !pinned.contains "\x1b]") "explicit theme precedence"
  let lsColors := #[("COLORFGBG", some "0;15"), ("LS_COLORS", some "*.lean=4;38;5;201")]
  check ((← f.tty #["--icons=never"] 96 lsColors).contains "\x1b[4;38;5;201mApp.lean") "verbatim dircolors override"
  for args in [#["--color=never"], #["--json", "--color=always"], #["-0", "--color=always"]] do
    check (!(← f.tty args 96 absent).contains '\x1b') s!"no query or styles for {args}"
  check (!(← f.tty #[] 96 (absent.push ("NO_COLOR", some "1"))).contains '\x1b') "NO_COLOR skips the background query"
  let piped := { f with env := f.env ++ #[
    ("TERM", some "xterm-256color"), ("COLORFGBG", some "0;15"), ("NO_COLOR", none)
  ] }
  let forced ← piped.ok #["--color=always", "-d", "src"]
  check (forced == "\x1b[1;38;5;25msrc\x1b[0m\n") "forced indexed color in a pipe uses the background hint"
  let fixedLight ← f.tty #["--theme=light"] 96 absent
  check (fixedLight.contains "\x1b[1;38;5;25m📁" && !fixedLight.contains "\x1b]") "pinned light skips the query"
  check ((← f.run #["--theme=missing"]).code == 2) "unknown theme"
  let liveLight ← f.backgroundExchange (some "\x1b]11;rgb:ffff/FFFF/ffff\x07")
  check (liveLight.contains "\x1b[1;38;5;25m📁") "OSC 11 light background with BEL"
  let liveDark ← f.backgroundExchange (some "\x1b]11;rgb:1/11/111\x1b\\")
  check (liveDark.contains "\x1b[1;38;5;75m📁") "OSC 11 dark background with ST"
  let invalid ← f.backgroundExchange (some "\x1b]11;rgb:bad!/0/0\x07")
  check (invalid.contains "\x1b[1;38;5;75m📁" && !invalid.contains "bad!") "invalid reply uses the fallback"
  let silent ← f.backgroundExchange none
  check (silent.contains "\x1b[1;38;5;75m📁") "silent terminal completes with the fallback palette"

private def childCounts (f : Fixture) : IO Unit := do
  f.shell "mkdir -p empty few/deep many; touch few/.hidden few/item few/deep/child; ln -s few link"
  for i in [:1000] do IO.FS.writeFile (f.dir / "many" / s!"{i}") ""
  let args := #["--columns=contents,name"]
  let before ← f.ok args
  check (before.contains "3 items  few" && before.contains "empty  empty" && before.contains "1000 items  many")
    "immediate counts include dotfiles and distinguish the exact limit"
  IO.FS.writeFile (f.dir / "many" / "one more") ""
  check ((← f.ok args).contains "1000+ items  many") "bounded scan reports a lower bound"
  let recursive ← f.ok (args ++ #["-R", "--match=many"])
  check (recursive.contains "1001 items  many") "reuse a fully read directory for an exact count"
  let filtered ← f.ok (args ++ #["--match=few", "-Iitem"])
  check (filtered.contains "3 items  few") "item counts measure directory contents independently of row filters"
  f.shell "mkdir -p .git/objects"
  check ((← f.ok (args ++ #["-a", "--match=.git"])).contains "–  .git") "respect the traversal boundary for counts"
  let disk ← f.ok (args ++ #["--du", "-L1"])
  check (disk.contains "0 B  few" && !disk.contains "items") "measured directory totals take precedence"

private def permissionErrors (f : Fixture) : IO Unit := do
  if (← IO.Process.run { cmd := "id", args := #["-u"] }).trimAscii == "0" then return
  f.shell "mkdir -p child/unreadable; printf ab > child/visible; chmod 000 child/unreadable"
  try
    let counts ← f.ok #["--columns=contents,name", "child"]
    check (counts.contains "?  unreadable") "an unreadable directory has an unknown count"
    let out ← f.run #["--du", "--json"]
    check (out.code == 1 && out.stderr.contains "child/unreadable") "permission diagnostic"
    let json ← IO.ofExcept ((Json.parse (String.fromUTF8! out.bytes) >>= Json.getArr?).mapError IO.userError)
    check ((← field (← named json "child") "totalBytes") == .null) "unreadable descendants yield an unknown total"
  finally f.shell "chmod 700 child/unreadable"

private def preferences (f : Fixture) : IO Unit := do
  let config := f.dir / "config"
  IO.FS.createDirAll (config / "leanls")
  let path := config / "leanls" / "options"
  IO.FS.writeFile path "# personal defaults\n--all\n--sort=name\n"
  let f := { f with env := f.env.push ("XDG_CONFIG_HOME", some config.toString) }
  f.shell "touch .hidden f2 f10"
  check ((← f.ok #["--type=file"]) == ".hidden\nf10\nf2\n") "config options"
  check ((← f.ok #["--sort=natural", "--type=file"]) == ".hidden\nf2\nf10\n") "CLI overrides config"
  IO.FS.writeFile path "--icons=never\n--no-header\n--no-summary\n"
  let configured ← f.tty #["-l", "f2"]
  check (!configured.contains "📄" && !configured.contains "MODE" && !configured.contains "1 file")
    "preferences override automatic terminal decorations"
  let explicit ← f.tty #["-lH", "--icons=auto", "--summary", "f2"]
  check (explicit.contains "📄" && explicit.contains "MODE" && explicit.contains "1 file")
    "explicit decorations override preferences"
  IO.FS.writeFile path "--theme=light\n"
  check ((← f.tty #["-d", "config"]).contains "\x1b[1;38;5;25m📁") "theme from the options file"
  check ((← f.tty #["-d", "config", "--theme=dark"]).contains "\x1b[1;38;5;75m📁") "command-line theme override"
  IO.FS.writeFile path "{bad"
  check ((← f.run #[]).code == 2 && (← f.ok #["--help"]).contains "--no-config") "malformed config diagnostic"
  check ((← f.ok #["--no-config", "--type=file"]) == "f2\nf10\n") "bypass malformed configuration"

def main : IO Unit := do
  let bin := (← IO.appDir) / "lls"
  IO.FS.withTempDir fun temp => do
    let dir ← IO.FS.realPath temp
    let env := #[("XDG_CONFIG_HOME", some (dir / "xdg").toString), ("GIT_CONFIG_GLOBAL", some "/dev/null"),
      ("GIT_CONFIG_NOSYSTEM", some "1"), ("GIT_DIR", none), ("GIT_WORK_TREE", none),
      ("GIT_INDEX_FILE", none), ("NO_COLOR", some "1"), ("LS_COLORS", some ""), ("TERM", some "dumb")]
    let suites : List (String × (Fixture → IO Unit)) := [
      ("listing", listing), ("worktree", gitIntegration), ("Git pruning", gitPruning), ("conflicts", gitConflicts),
      ("inventory", fileQueries), ("comparison", comparison), ("pipelines", pipelines), ("preferences", preferences),
      ("terminal", terminal), ("themes", themes), ("directory counts", childCounts), ("permissions", permissionErrors)
    ]
    for (name, test) in suites do
      let root := dir / name
      IO.FS.createDir root
      test ⟨bin, root, env⟩
      IO.println s!"ok {name}"
    let alias := (← IO.appDir) / "leanls"
    check ((← (Fixture.mk alias dir env).ok #["--version"]) == "leanls 0.1.0\n") "leanls binary"
