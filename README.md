# leanls

`lls` gives source files, READMEs, manifests, images, archives and executables their own terminal icons and colors.
In a Git worktree, the grid puts changes beside filenames, dims ignored entries, and marks directories with the number
of changed paths below them. Both `lls` and `leanls` run the same command.

![The same lls -l listing on navy and cream backgrounds. Directories shift from sky blue to deep blue, staged and unstaged edits stay distinct, and ignored names appear in gray.](docs/terminal-themes.png)

<details>
<summary>Long listing as text</summary>

```console
$ lls -l
MODE        OWNER      SIZE / ITEMS  MODIFIED          GIT  NAME
-rw-r--r--  dev:staff          33 B  3m ago            MM   ∀  Main.lean
-rw-r--r--  dev:staff         2 KiB  2d ago            ·    📘 README.md
drwxr-xr-x  dev:staff        1 item  1h ago            !!   📁 build
-rw-r--r--  dev:staff          13 B  2026-11-24 12:58  ·    📋 lakefile.toml
lrwxrwxrwx  dev:staff           9 B  5d ago            ·    ↛  latest → build/old [broken]
-rw-r--r--  dev:staff         3 KiB  4m ago            ??   📦 release.zip
drwxr-xr-x  dev:staff        1 item  2h ago            ~1   📁 src

4 files · 2 directories · 1 link · 5 KiB in files
1 staged · 1 unstaged · 1 untracked · 1 ignored
```

</details>

## Install

With Nix flakes on x86-64 Linux, ARM64 Linux, or Apple silicon, run `nix run . -- -l` from the checkout.
`nix build` puts both commands in `result/bin`. Use `nix develop` for a shell with Lean, Lake and a C compiler,
or `nix flake check` to run the test suite.

To build directly with Lake on Linux or macOS, install [elan](https://lean-lang.org/install/) and a C compiler. Lake uses the project's pinned Lean toolchain. Git on your `PATH` enables worktree features.

```sh
lake build
mkdir -p ~/.local/bin
install -m 755 .lake/build/bin/lls ~/.local/bin/lls
install -m 755 .lake/build/bin/leanls ~/.local/bin/leanls
```

With `~/.local/bin` on your `PATH`, try `lls` and `lls -l`. To run directly from the checkout, use `lake exe lls -l`.

## Read the long view

- **Size / items** shows file sizes and immediate directory item counts, including hidden names. Larger sizes stand
  out in color. An empty directory reads `empty`. Counting stops at `1000+ items` unless the listing already read the
  whole directory. A `?` marks a failed read and `–` marks a directory outside the traversal. Use `-lS` to sort by size,
  `--bytes` for exact bytes, or `--du` for the total size of files below each directory.
- **Modified** shows the age of an edit from the last week, such as `3m ago`. Older entries show local date and time.
  Future timestamps read `in …`. Set `--date=iso` for absolute times throughout.
- **Mode** colors the read, write, execute and special permission bits. **Owner** reads `user:group`.
  A **Links** column appears when a listed file has multiple hard links. Symlinks show their targets and flag
  broken or inaccessible destinations.
- **Narrow terminals** tighten the spacing between columns, then drop lower-priority columns to fit filenames.
  Long link targets and names wider than the terminal can wrap.
  Use `--columns=mode,owner,modified,name` to keep a specific set at any width. `--no-header` hides column labels
  and `--no-summary` hides the footer.

## Terminal colors

On a 256-color terminal, `lls` and `lls -l` automatically choose shades for the background. Directory names,
permissions, Git marks, dates and sizes all use the same palette. Built-in accents aim for at least 4.5:1 contrast
against the detected background. Git-ignored names get a quieter gray that also meets that target.

| Theme | When to use it |
| --- | --- |
| `--theme=auto` | Follow the terminal background. This is the default. |
| `--theme=high-contrast` | Aim for 7:1 contrast. On midtone backgrounds where that is impossible, use the strongest available contrast. |
| `--theme=dark` or `--theme=light` | Pin a palette when your terminal gives an inaccurate background hint. |
| `--theme=terminal` | Use the basic ANSI colors from your terminal profile. |

Automatic selection uses the last color index in `COLORFGBG` when available. Otherwise, `lls` asks the foreground
terminal for its background RGB using OSC 11. It waits up to 75 ms for a reply and defaults to the dark palette
if none is available. The reply shares the keyboard input stream. Pinning a theme avoids a race with pasted commands
or late replies on a slow connection. Basic-color terminals use their own ANSI palette. Piped output, JSON and NUL
listings skip the query. [Terminal color query reference](https://invisible-island.net/xterm/ctlseqs/ctlseqs.html#h3-Operating-System-Commands)

Numeric styles in `LS_COLORS` override the theme for matching file types and suffixes. Git ignore shading takes
priority. Set `NO_COLOR=1` to turn off ANSI styling while keeping icons and Git marks.

## Browse a worktree

| Find | Command |
| --- | --- |
| Long listing with Git-ignored files hidden | `lls -li` |
| Staged and unstaged changes in context | `lls -lT --changes` |
| Source files grouped by directory | `lls -Ti --match '*.lean'` |
| The rule hiding a specific path | `lls -d --explain-ignore build/app` |
| Files modified in the last two days | `lls -R --type=file --since=2d --sort=modified` |
| Octal permissions and ownership, including dotfiles | `lls -la --columns=octal,owner,name` |
| A directory entry or its contents | `lls -d src` or `lls src` |

The grid marks changed entries beside their names. Long worktree listings align those marks in a Git column. The first position is the index (green) and the second is the worktree (yellow). For example, `MM` means the file has both staged and unstaged edits. Conflicts appear in red. `??` means untracked, `!!` means ignored, and `·` means Git reports no changes. A directory marked `~3` contains three changed or untracked paths, including tracked deletions. The footer counts the displayed entries. A file with both kinds of edits contributes to both totals.

Use `-i` (`--git-ignore` or `--no-ignored`) to skip Git-ignored files and directories. This also excludes their bytes
from `--du` totals. Combine `-i` with `--changes` in either order. Use `--ignored` to see only ignored entries.
Git resolves nested ignore files, negations, worktree excludes and global rules. Tracked files keep their status
even when their names match an ignore pattern. Use `--no-git` to skip Git entirely.

`--match` selects basenames using shell globs. Quote globs to pass them through your shell. Repeat `--match` for alternatives. `--exclude GLOB` prunes matching entries before descent. A filtered tree retains the directories leading to a match. `-L N` sets the depth, with immediate children at depth 1. Recursive listings show full operand-relative paths. Traversal leaves symlinks intact. A trailing slash on a directory link explicitly opens its target. Use `-a` for hidden names and `-x` to stay on the operand's filesystem. A nested `.git` directory is shown with `-a` and traversed only when supplied as an operand.

## Inspect disk usage and copies

```sh
lls -i --du --depth 1                  # Size of each visible directory and file
lls --du --top 8                       # Largest directories across the tree
lls --top 10 --min-size 4MiB           # Largest individual files
lls --top 5 --sort modified src tests  # Newest files across two roots
lls --duplicates --min-size 1MiB       # Groups of identical files
```

`--du` sums the apparent bytes of regular files under each directory. It follows the same hidden-name, exclusion and filesystem settings as the listing. Display depth and row filters leave the sum intact. Each file name contributes its size, including hard-link names. Overlapping parent and child totals describe overlapping sets of files. A read error leaves the affected total unknown, shown as `?`. For the blocks allocated to an individual entry, use the `allocated` column.

A ranked listing gives each filesystem object one place, including when two operands overlap. Duplicate search groups distinct nonempty regular files by size and digest, then verifies equality byte for byte. Hard links to one inode count as one file. The group heading shows the logical bytes in the extra copies. `--bytes` prints exact sizes. Size filters accept binary units such as `K` and `KiB`, and decimal units such as `KB`.

## Compare two directories

```sh
lls --diff release/ installed/
lls --diff -T --match '*.conf' staging/ live/
lls --diff --json before/ after/
```

Paths line up by their names relative to the two roots. The first directory is the baseline. Each row identifies an addition, a removal, or the fields that changed. The comparison checks regular-file contents, symlink targets, file type, permissions, owner, group and device-node numbers. Timestamp-only differences are ignored. Equal-length files are compared byte for byte.

Use `-a` to compare dotfiles. An exclusion applies during discovery on each side. Size, kind, age and name filters apply to the paired result, using the second directory for a shared name and the baseline for a removal. A failed directory scan produces a diagnostic so a missing observation cannot appear as a deletion.

## Use in a pipeline

```sh
lls -R --type=file --json | jq -r '.[] | select(.size > 1000000) | .path'
lls -R --type=file --no-ignored -0 | xargs -0 -n1 wc -c --
find . -type l -print0 | lls --files0-from=- -d --json
```

A pipe receives one name per line by default. Piped `-l` uses fixed columns, absolute dates and filesystem sizes. To request directory item counts in a pipe, use `--columns=contents,name`. `--json` writes one array of selected entries, including size and allocated bytes, numeric owner and group IDs, octal mode, nanosecond timestamps, link details and Git status when available. Directory totals use `totalBytes`, duplicate results carry a `duplicateGroup` number, and comparisons include `relativePath`, `before`, `after` and `difference`. A non-UTF-8 path has a null text field and a lossless hexadecimal companion such as `pathHex`.

`-0` writes original path bytes followed by NUL. It pairs with `--files0-from FILE` or `--files0-from=-` for standard input. On Linux, reading non-UTF-8 names directly from the command line uses procfs. Human listings escape controls and invalid bytes. Machine formats contain only data. Diagnostics go to standard error. Exit status is 0 for a successful listing or comparison, 1 for an operational failure, and 2 for invalid options or configuration.

## Set your defaults

Put one option argument per line in `~/.config/leanls/options`, or under `$XDG_CONFIG_HOME/leanls/options` if set. Blank lines and lines beginning with `#` are ignored. Patterns can include spaces. Command-line choices override scalar defaults. Use `--no-config` to bypass the file.

```text
--group-dirs
--theme=high-contrast
--icon-theme=nerd
--date=iso
```

The default icons use standard Unicode. Choose `--icon-theme=nerd` if your terminal uses a Nerd Font, or
`--icons=never` to hide the icons. `--hyperlink` makes names clickable in terminals that support file links.
Icons, color and hyperlinks accept `always`, `auto` and `never`. `TERM=dumb` selects plain output automatically.
Set `COLUMNS` or pass `--width` to override the detected terminal width.

Run `lls --help` for all flags, sort keys and column names.
