# My Emacs setup

This is my hand-built Emacs configuration: Vim-style editing, searchable menus,
and project tools for everyday development. Ruby and Rails receive the most
customization, alongside Elixir, Rust, and other languages. Org and Markdown
support notes and writing.

I came to Emacs from Vim. Evil keeps the editing familiar; Emacs supplies the
rest. This setup borrows from [Magnar's configuration](https://github.com/magnars/.emacs.d),
but does not use Doom or Spacemacs. Copy anything you find useful.

## Getting started

Use Emacs 29 or newer. Emacs 30.1 and newer use built-in inline completion;
older versions use Corfu popups.

Clone this repository into `~/.emacs.d`, after moving any existing configuration
out of the way:

```sh
git clone "$REPO_URL" ~/.emacs.d
emacs
```

On first launch, Elpaca bootstraps itself with Git and installs the packages
listed in `init.el`. Allow network access and time for packages to build.

Elpaca is pinned to `v0.2.0`. Source checkouts live in `elpaca/repos/`, and
compiled packages live in `elpaca/builds/`. Version control ignores the entire
`elpaca/` directory, so back it up before upgrading the package manager;
reverting this configuration alone will not restore installed packages.

For other package updates, use `elpaca-fetch` to fetch changes, review them,
then use `elpaca-merge` to merge and rebuild. Restart Emacs to load updated
packages. Elpaca itself stays at the pinned release until you change its recipe.

Elpaca installs Emacs packages, not every tool they call. Before using the full
setup, review these machine-specific requirements:

- **Shell:** startup imports the environment from a login Fish shell. The
  configuration searches common Homebrew and Linux paths; Ghostel explicitly
  uses `/opt/homebrew/bin/fish`. Adjust these paths if needed.
- **Fonts:** the theme-change hook selects MonoLisa for both themes. Choose a
  font available on your machine.
- **Search and navigation:** install `ripgrep` (`rg`). The alternate-file
  commands also require the external `alt` program.
- **Language tools:** install the servers, formatters, and test runners for the
  languages you use. The development section lists the main ones.
- **Tree-sitter:** supply the grammars required by your chosen modes. The
  configuration adds `var/tree-sitter/` to the grammar search path, but leaves
  automatic grammar installation through `treesit-auto` disabled. It also
  expects `elixir-ts-mode` to be available without asking Elpaca to install it.
- **Native packages:** Ghostel and Jinx need their own native modules and
  system dependencies.

Add machine-specific settings to `lisp/local.el`. Startup loads that file when
it exists, and version control ignores it.

## Editing and shortcuts

Evil provides Vim motions, operators, and modal editing. Its extensions add
surround commands, comments, multiple-match editing, alignment, smarter `%`
jumps, and tree-sitter function text objects (`af` and `if`). Smartparens manages
pairs; Lispy and Lispyville support structural Lisp editing.

The leader key is **backslash**, available in normal and visual states:

| Keys | Action |
| --- | --- |
| `\f` / `\x` | Find a project file / switch projects |
| `\b` / `\B` | Switch buffers in this window / another window |
| `\r` / `\R` | Open a recent file in this window / another window |
| `\s` / `\S` | Search this buffer / search with ripgrep |
| `\p` | Browse the kill ring |
| `\g` | Open Magit status |
| `\o` | Open the current location on its remote hosting site |
| `\a` / `\A` | Open an alternate file in this window / another window |
| `\w` | Select a window with Ace Window |
| `\Space` | Jump to text with Avy |
| `\q` | Act on the current target with Embark |
| `\u` | Browse undo history with Vundo |
| `\j` | Open the Git hunk navigation menu |
| `\z` | Open the text zoom menu |
| `\tt` / `\tm` | Open `~/todo.org` / create meeting notes |
| `\\` | Return through the mark ring |

`M-SPC` opens a major-mode command menu; Rust has a dedicated build and test
menu. Which-key displays available keybindings. Shift-arrow keys move between
windows, and `C-a` or Evil's `0` moves to indentation before the start of a line.
`:bd` kills a buffer without closing its window.

The keyboard settings accommodate macOS and Portuguese Mac keyboards. On
Emacs Mac, Command provides familiar save, copy, paste, and frame shortcuts;
right Option remains available for entering characters.

## Completion, search, and navigation

The completion stack divides the work among small packages:

| Package | Role |
| --- | --- |
| Vertico | Displays minibuffer completion candidates |
| Orderless | Matches space-separated terms in any order |
| Consult | Supplies buffer, file, search, and navigation commands with previews |
| Marginalia | Adds descriptions and metadata beside candidates |
| Embark | Offers actions on a candidate or the object at point |
| Savehist | Saves minibuffer history between sessions |

**Selectrum is not enabled.** Its name survives in a comment about reproducing
completion-in-region behavior. Vertico supplies the current minibuffer
interface; Consult handles completion-in-region while Vertico is active.

Orderless supports initialisms, prefixes, and literal text. Add `!` before a
term to exclude it, or `=` after a term to match it literally. Literal matching
means a substring, not an exact whole-candidate match.

Vertico's multiform extension changes sorting for selected commands. Project
files appear before `spec/`, `sig/`, `sorbet/`, and hidden paths. Git branch
menus put `origin/main` or `origin/master` first, followed by local branches and
then other `origin/` branches.

Consult powers buffer switching, recent files, line search, ripgrep, Imenu,
the kill ring, and xref results. Buffer previews use `s-p`; recent-file previews
are disabled. In minibuffer completion, `C-c C-c` opens Embark actions,
`C-c C-o` exports candidates, and `C-u C-c C-o` collects them. Embark-Consult
adds previews to collected results.

Completion inside an editing buffer uses a separate interface:

- **Before Emacs 30.1:** Corfu shows automatic popups, Kind Icon labels candidate
  types, and popup documentation appears after a short delay. Tab and Shift-Tab
  move through candidates.
- **Emacs 30.1 onward:** built-in `completion-preview` shows inline suggestions.
  Its default sorter orders candidates by length, then alphabetically, unless
  the completion source supplies its own sorting.

Eglot and Yasnippet provide completion candidates. Tab first tries indentation,
then completion. Yasnippet expands snippets, including those under
`etc/yasnippet/snippets/`.

Xref, Smart Jump, and Dumb Jump support code navigation; ripgrep backs search
fallbacks. Avy jumps to visible text, CtrlF handles incremental search, and
Pulsar highlights destinations so jumps are easier to follow.

## Development tools

Eglot connects language servers to completion, navigation, documentation, and
code actions (`M-RET`). Flymake displays diagnostics, and Eldoc Box shows hover
documentation. If `emacs-lsp-booster` is installed, `eglot-booster` accelerates
server communication.

The configuration automatically starts Eglot for Rust, Kotlin, Ruby, Elixir,
TypeScript, and tree-sitter YAML buffers. It also defines server commands for
Python and Terraform; defining a command does not automatically start its
server.

| Language or workflow | Main tools and customizations |
| --- | --- |
| Ruby and Rails | `ruby-lsp`, RuboCop, Ruby Tools, RBS, implementation/spec switching, migration timestamp renaming, and project line widths read from `.rubocop.yml` |
| RSpec | Docker-aware test commands, a `tests` container, working-directory detection from Dockerfile `APP_HOME`, and unit/acceptance subsets |
| Elixir | `elixir-ls`, synchronous format-on-save through Eglot when connected, and an explicit `mix format` command; Dialyzer is disabled in the server settings |
| Rust | `rust-analyzer`, Cargo, and menus for checks, builds, tests, benchmarks, documentation, Clippy, and formatting |
| JavaScript and TypeScript | JS2, JSX, JSON, tree-sitter TypeScript, and `typescript-language-server` with inlay-hint preferences |
| Python | Black through Blacken and a server command for Pyright |
| Go | `gofmt` before saving Go buffers |
| Clojure and Lisp | CIDER, Lispy/Lispyville, and Macrostep for Emacs Lisp macro expansion |
| Shell | Fish mode and ShellCheck diagnostics |

Other modes cover C/C++, HTML/Emmet, SCSS, Dockerfiles, Kotlin, Gradle/Groovy,
Gleam, Terraform, R/ESS, Lua, Jsonnet, CSV, and systemd container units.

Built-in `project.el` handles projects. Its switch menu offers file search,
regexp search, Deadgrep, Dired, Magit, and Ghostel. Bufler provides the buffer list
on `C-x C-b`; Ibuffer and VC-based grouping are also configured.

## Git and terminals

Magit opens status in the full frame through `C-x g` or `\g`. It refines diffs
within lines, adds `git spr update` to the push menu, and appends a Jira ticket
identifier to commit messages when the branch name supplies one. Commit buffers
use a 72-character fill width.

Diff-hl marks changed lines in the fringe and supplies hunk navigation. Open
`\j`, then use `j` or `n` for the next hunk, `k` or `p` for the previous hunk,
and `q` to quit. Each jump recenters the window; navigation stops at the first
or last hunk rather than wrapping. Vdiff and Smerge support comparisons and
conflict resolution. Browse at Remote opens source locations on the
repository's hosting site.

Ghostel provides terminal buffers with Evil and Consult integrations. The
project-switch menu opens a terminal through `ghostel-project`. Compilation
buffers preserve ANSI colors and scroll until the first error. Startup launches
an Emacs server after a short delay so `emacsclient` can reuse the session.

## Appearance and writing

The interface hides the menu bar, toolbar, scrollbars, and startup screen.
Doom Modeline supplies status information; Spacious Padding adds room around
windows. Ligatures, rainbow delimiters, TODO/FIXME highlighting, and Apple
Color Emoji support improve readability.

Circadian switches themes on a fixed schedule:

| Time | Theme |
| --- | --- |
| 08:00 | Modus Operandi before Emacs 30; Modus Operandi Tinted on newer versions |
| 17:00 | Ef Elea Dark |

The theme-change hook selects MonoLisa for both themes. My optional local
settings maximize the frame and define a screen-sharing mode that shows line
numbers and enables larger text.

Org uses `TODO → DOING → DONE`, capture on `C-c c`, and `~/organizer.org` as the
default notes file. Meeting notes go under `~/meeting-notes/` with dated names
and a snippet for the agenda, notes, and action items. Olivetti centers Org text
in a 100-character writing area; Org Superstar decorates headings.

Markdown support includes GitHub-flavored editing and Org export, highlighted
code blocks, table-of-contents generation, tree-sitter markup visibility, and
ETAF preview commands. Jinx checks spelling in text modes. Annotate stores
annotations without changing the source file.

Older remnants include a Company/Ispell helper and Ido/Smex state files;
these do not make those completion systems active.

## Defaults and startup

Files use UTF-8, spaces rather than tabs, a final newline, and a default fill
width of 120 characters. Saving removes trailing whitespace. Makefiles retain
tabs, and language settings can override indentation and line width. Buffers
automatically refresh when their files change on disk.

**Backup files and ordinary autosave files are disabled.** Do not rely on them
to recover unsaved work after a crash. Emacs asks for confirmation before exit.

Startup postpones garbage collection, then restores a 16 MiB threshold. Emacs
also collects garbage when its frame loses focus. Runtime native compilation
is disabled to avoid background builds; package installation handles compilation.
No-littering keeps much of the generated state under `etc/` and `var/`.

## Configuration map

| Path | Contents |
| --- | --- |
| [`early-init.el`](early-init.el) | Early UI, package, garbage-collection, and native-compilation settings |
| [`init.el`](init.el) | Elpaca bootstrap, package configuration, and workflow integrations |
| [`lisp/better-defaults.el`](lisp/better-defaults.el) | File, editing, scrolling, and safety defaults |
| [`lisp/appearance.el`](lisp/appearance.el) | Themes, fonts, padding, ligatures, and visual details |
| [`lisp/setup-evil.el`](lisp/setup-evil.el) | Evil behavior and mode-specific adjustments |
| [`lisp/keybindings.el`](lisp/keybindings.el) | Global bindings and platform keyboard mappings |
| [`lisp/defuns.el`](lisp/defuns.el) | Custom file, window, Ruby, and note commands |
| [`lisp/my-misc.el`](lisp/my-misc.el) | Indentation, evaluation, scaling, and scratch-buffer settings |
| `lisp/local.el` | Optional, untracked machine-specific settings |
| [`etc/yasnippet/snippets/`](etc/yasnippet/snippets/) | Personal snippets |
| [`test/config-tests.el`](test/config-tests.el) | ERT regression tests for selected configuration behavior |

After Elpaca has built the test dependencies (`dash`, `s`, `f`, `go-mode`, and
`rspec-mode`), run the regression tests from this directory:

```sh
emacs -Q --batch -l test/config-tests.el -f ert-run-tests-batch-and-exit
```

These tests cover selected save hooks, TLS defaults, shell argument handling,
RSpec directory isolation, hunk navigation bindings, the Elpaca release pin and
source layout, and the native-compilation setting. They do not test the full
interactive setup.

For Emacs Lisp conventions, see
[Bozhidar Batsov's style guide](https://github.com/bbatsov/emacs-lisp-style-guide).
