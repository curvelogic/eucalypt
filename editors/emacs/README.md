# eucalypt-mode

An Emacs major mode for editing [Eucalypt](https://github.com/curvelogic/eucalypt)
files, powered by tree-sitter.

## Features

### Syntax highlighting

Full tree-sitter-based font-lock with four levels of detail:

- **Level 1** — comments, strings (plain, c-strings, raw strings, t- and s-strings)
- **Level 2** — numbers, symbols, keywords and prelude functions (`if`, `then`, `map`, `filter`, … — every top-level prelude name, which `highlights.scm` lists as `@keyword`), members of prelude namespaces after their namespace (`to-list` in `dict.to-list`, in `eucalypt-namespace-member-face`, which inherits `font-lock-keyword-face`), and builtins (`__ADD` etc.). Any other name after `.` is a block member, not a prelude name: `set` in `b.set` and `find` in `cfg.find(1)` take the plain `eucalypt-member-face` at every level. The `.` itself is an operator (level 4).
- **Level 3** — declarations (properties vs functions, including operator declarations), parameters (including destructuring patterns), function calls
- **Level 4** — brackets, operators, string interpolation, anaphora, metadata annotations, docstrings

### Indentation

Automatic indentation for blocks, lists, parenthesised expressions,
declaration bodies, and idiot bracket expressions. `indent-region` is
idempotent and leaves the lines of multi-line strings (docstrings) as they
are; elements of a block or list whose first element follows the opening
bracket align with that element (`{ a: 1` / `  b: 2 }`), and a closer or
leading comma on a line of its own lines up with the opening bracket
(`[ a` / `, b` / `]`). A comment after the opening bracket is not a first
element.

### Navigation and Imenu

- `C-M-a` / `C-M-e` — move to beginning/end of declaration
- Imenu integration lists all declarations in the buffer, by name (an
  operator declaration by its operator, a bracket pair as `⟦⟧`)

### Command integration

These commands run `eu` on the visited file, from the file's directory, so
relative paths (extra inputs in `eucalypt-eu-file-opts`, files a program
reads, and error locations) resolve from the file's location wherever Emacs
was started. They offer to save the buffer first. With `C-u`, each lets you
edit the command before it runs.

- `C-c C-c` — `eucalypt-run`: `eu FILE`
- `C-c C-r` — `eucalypt-run-target`: `eu FILE -t TARGET`, completing the
  target from `eu list-targets FILE` (with each target's doc)
- `C-c C-e` — `eucalypt-evaluate`: `eu FILE -e EXPR`
- `C-c C-t` — `eucalypt-test`: `eu test FILE`
- `C-c C-v` — `eucalypt-check`: `eu check FILE`

`eucalypt-run`, `-run-target` and `-evaluate` show standard output in
`*Eucalypt Output*` (in yaml-mode, json-mode, js-mode or text-mode, from
`-j`, `--json`, `-x FMT` or `--export FMT` in the arguments) and any
errors in `*Eucalypt Errors*`. `eucalypt-test` and `eucalypt-check` run in
`*eucalypt test*` and `*eucalypt check*`; `g` there runs them again. All of
these buffers use `eucalypt-compilation-mode`, so each `┌─ FILE:LINE:COL`
location is clickable and `next-error` (`M-g n`) visits it. `eu` runs with
`NO_COLOR=1`, so no ANSI escape codes appear. A run started before the
last one has finished is stopped.

`eucalypt-eu-global-opts` and `eucalypt-eu-file-opts` (below) apply to
`eucalypt-run`, `-run-target` and `-evaluate`; `eu test`, `eu check` and
`eu list-targets` get the file alone (`eu list-targets` accepts file
names only, no options, so a file that needs an option such as `-L` to
load cannot list its targets; run it with `C-u C-c C-c` and add
`-t TARGET` instead). A target
with a `format` in its metadata sets the output buffer's mode unless the
arguments choose one; the target is the one the final arguments select,
so editing `-t` with `C-u` picks up the new target's format.
On a remote file (TRAMP), all the commands here, including rendering and
formatting below, run `eu` on the remote host, found on its path.

To render text that is not saved to a file:

- `C-c C-k` — `eucalypt-render-buffer`: pipe the buffer to `eu` (as
  `eu@-`, or `yaml@-` and so on from the file extension), from the file's
  directory if it has one
- `eucalypt-render-region` — the same for the active region

To format the buffer:

- `C-c C-f` — `eucalypt-format-buffer`: pipe the buffer to `eu fmt` (with
  `eucalypt-fmt-args`) and replace it with the result, keeping point. If
  `eu fmt` fails, the buffer is left unchanged and the errors are shown in
  `*Eucalypt Errors*`. To format on save, add it to `before-save-hook`
  locally in `eucalypt-mode-hook`.

### Unicode operator input

- `C-c C-u` — transient menu for inserting Unicode operators:

  | Key | Operator | Meaning |
  |-----|----------|---------|
  | `a` | `∧` | logical and |
  | `o` | `∨` | logical or |
  | `n` | `¬` | logical not |
  | `<` | `≤` | less-or-equal |
  | `>` | `≥` | greater-or-equal |
  | `!` | `≠` | not-equal |
  | `-` | `∸` | unary minus |
  | `d` | `÷` | exact division |
  | `\|` | `∣` | divides |
  | `/` | `∤` | does not divide |
  | `b` | `•` | bullet anaphor |
  | `c` | `∘` | compose |
  | `e` | `∅` | empty |
  | `T` | `→` | type arrow (in type annotations) |

- **Quail input method** (`eucalypt`) — type ASCII sequences that
  auto-translate to Unicode, except inside strings and comments (including
  a string whose closing quote is not typed yet; code in a `{...}`
  interpolation does translate). These
  translate as typed (the first five are ASCII spellings of the same
  prelude operators):

  | Sequence | Result | | Sequence | Result |
  |----------|--------|-|----------|--------|
  | `&&` | `∧` | | `\|\|` | `∨` |
  | `<=` | `≤` | | `>=` | `≥` |
  | `!=` | `≠` | | `/-` | `∸` |
  | `\|\|\|` | `‖` | | `~~` | `¬` |

  Sequences that are also ordinary code (`index`, `[[1]]`, `{}`, `!!`
  indexing, `<<` deep merge) take a leading backslash:

  | Sequence | Result | | Sequence | Result |
  |----------|--------|-|----------|--------|
  | `\..` | `∘` | | `\**` | `•` |
  | `\[[` | `⟦` | | `\]]` | `⟧` |
  | `\((` | `⟨` | | `\))` | `⟩` |
  | `\<<` | `«` | | `\>>` | `»` |
  | `\in` | `∈` | | `\!in` | `∉` |
  | `\\|` | `∣` | | `\!\|` | `∤` |
  | `\{}` | `∅` | | `\!!` | `✓` |
  | `\-o` | `⊝` | | `\->` | `→` |
  | `\cup` | `∪` | | `\cap` | `∩` |
  | `\setminus` | `∖` | | `\subseteq` | `⊆` |
  | `\supseteq` | `⊇` | | | |

  `\->` enters the type arrow `→`; `->` alone is left as typed, since it
  is the const operator in code. `\->` also translates inside a
  type-annotation string — an `s"..."` type literal, or the value of a
  `type:` key, on the key's line or a later one (blank lines and
  comments between are skipped) — so typing
  `type: s"a \-> b"` gives `type: s"a → b"`. No other sequence
  translates there (in a `c"..."` string a backslash is an escape), and
  nothing translates in any other string or comment.

  `M-x describe-input-method RET eucalypt` lists them all.

- `eucalypt-unicodify` — batch-replace ASCII operator sequences with
  Unicode equivalents in the buffer or region (skips strings and comments)

### LSP integration

Automatic [eglot](https://github.com/joaotavora/eglot) configuration —
connects to `eu lsp` when eglot is activated in a eucalypt buffer.

### Project detection

Recognises Eucalypt projects by the presence of an `Eufile` in a parent
directory.  Integrates with Emacs's built-in `project.el`.

### Optional integrations

- **rainbow-delimiters** — automatically enabled if installed
- **yaml-mode** / **json-mode** — used for output buffers when available

## Requirements

- Emacs 29.1 or later (built with tree-sitter support)
- The `tree-sitter-eucalypt` grammar (bundled in this repository)
- The [transient](https://github.com/magit/transient) package (bundled
  with Emacs 29+)

## Installation

### With use-package :vc (Emacs 30+)

```elisp
(use-package eucalypt-mode
  :vc (:url "https://github.com/curvelogic/eucalypt"
       :lisp-dir "editors/emacs"))
```

Then install the tree-sitter grammar:

```elisp
(add-to-list 'treesit-language-source-alist
             '(eucalypt "https://github.com/curvelogic/eucalypt"
                        nil "editors/tree-sitter-eucalypt/src"))
(treesit-install-language-grammar 'eucalypt)
```

### With package-vc (Emacs 29)

Emacs 29's `package-vc` does not support `:lisp-dir`, so clone
manually:

```sh
git clone https://github.com/curvelogic/eucalypt.git ~/path/to/eucalypt
```

```elisp
(add-to-list 'load-path "~/path/to/eucalypt/editors/emacs")

(add-to-list 'treesit-language-source-alist
             '(eucalypt "~/path/to/eucalypt"
                        nil "editors/tree-sitter-eucalypt/src"))
(treesit-install-language-grammar 'eucalypt)

(require 'eucalypt-mode)
```

### With straight.el

```elisp
(straight-use-package
 '(eucalypt-mode :type git
                 :host github
                 :repo "curvelogic/eucalypt"
                 :files ("editors/emacs/*.el"
                         "editors/tree-sitter-eucalypt/queries/highlights.scm")))
```

The scm lands beside the mode, where it is found by default.

Without `highlights.scm` the mode still loads (commands, indentation) but
warns and does no syntax highlighting. Then install the tree-sitter grammar
as above.

The installed grammar is a compiled library that does not update with the
mode. When it is older than the mode, the highlighting patterns that name
nodes it lacks are left out (the rest still highlight) and the mode warns
that the grammar is stale. Reinstall it with `M-x
treesit-install-language-grammar RET eucalypt RET` and restart Emacs.

## Customisation

All options are in the `eucalypt` customisation group (`M-x customize-group RET eucalypt`):

| Variable | Default | Description |
|----------|---------|-------------|
| `eucalypt-indent-offset` | `2` | Spaces per indentation level |
| `eucalypt-eu-command` | `"eu"` | Path to the `eu` executable |
| `eucalypt-eu-global-opts` | `""` | Default options passed to `eu` |
| `eucalypt-eu-file-opts` | `nil` | Per-file options (set via file-local variables) |
| `eucalypt-fmt-args` | `nil` | Extra arguments for `eu fmt` (e.g. `("--width" "100")`) |
| `eucalypt-highlights-file` | `nil` | `highlights.scm` to derive font-lock from (nil: search beside the mode, then the repository) |

### Per-file options example

At the end of a `.eu` file:

```
# Local Variables:
# eucalypt-eu-file-opts: ("data.yaml" "-x" "json")
# End:
```

Emacs asks before it accepts a value with an option other than `-j`, `-x`,
`-t`, `-e` or `-L` (or its long form), because the file could otherwise turn
on `-I` and run commands.

## Key bindings

| Binding | Command | Description |
|---------|---------|-------------|
| `C-c C-c` | `eucalypt-run` | Run `eu` on the file |
| `C-c C-r` | `eucalypt-run-target` | Run `eu` on the file with a target |
| `C-c C-e` | `eucalypt-evaluate` | Evaluate an expression against the file |
| `C-c C-t` | `eucalypt-test` | Run `eu test` on the file |
| `C-c C-v` | `eucalypt-check` | Run `eu check` on the file |
| `C-c C-k` | `eucalypt-render-buffer` | Render buffer through `eu` |
| `C-c C-f` | `eucalypt-format-buffer` | Format buffer with `eu fmt` |
| `C-c C-u` | `eucalypt-unicode-menu` | Unicode operator insertion menu |
| `C-M-a` | `treesit-beginning-of-defun` | Go to start of declaration |
| `C-M-e` | `treesit-end-of-defun` | Go to end of declaration |

## Checking the mode

`scripts/check-emacs-mode.sh` first runs the ERT tests of the commands
above (`editors/emacs/test/eucalypt-mode-commands-test.el`). They drive a
stub `eu` and need no network, grammar or built binary; set `EU` to a real
`eu` to run the tests tagged `real-eu` against it as well:

```sh
EU=target/release/eu scripts/check-emacs-mode.sh
```

### Against the grammar

The mode has no highlight queries of its own: at load it derives its
font-lock rules from the grammar's `queries/highlights.scm` (found next to
`eucalypt-mode.el`, then in `../tree-sitter-eucalypt/queries`; override with
`eucalypt-highlights-file`, which is read when the mode is first used). Each capture name is renamed to an Emacs face
by the table `eucalypt-mode--capture-faces`, which also assigns the
feature (and so the `treesit-font-lock-level`); `#match?`, `#eq?` and
`#any-of?` are rewritten to Emacs's `#match`/`#equal`. A capture missing
from the table is reported as a warning and its pattern skipped (the batch check below fails on it). The only Emacs-specific rule is the
face for the delimiters of Unicode idiot brackets, which `highlights.scm`
can only capture with the bracket expression's contents.
When packaging the mode, copy `highlights.scm` beside it.

The derived queries name tree-sitter node types, so a grammar
change can break them. At load each pattern is compiled against the
installed grammar and one that does not compile is left out, with a
warning (a stale grammar, above), so a mismatch loses only those patterns'
highlighting rather than switching off the mode's. After changing the
grammar or the queries, run

```sh
scripts/check-emacs-mode.sh            # examples/aoc25/*.eu by default
scripts/check-emacs-mode.sh FILE.eu... # or a corpus of your own
```

It compiles the grammar from `editors/tree-sitter-eucalypt/src` into a
library in a temporary directory, with the suffix Emacs looks for on the
platform (`.so`, `.dylib` or `.dll`), compiles every query the mode
uses, and fontifies each file at levels 1 to 4 in `emacs --batch`,
failing on any query error or if level 3 and 4 faces are not applied. It needs Emacs 29+ with tree-sitter
and a C compiler; without them it prints `SKIP` and exits 0, or exits 2
under `--require` (for CI, where they must be present).

The check compiles the generated `src/parser.c`, not `grammar.js`. After
editing `grammar.js`, run `tree-sitter generate` in
`editors/tree-sitter-eucalypt` before the check, or it tests the old
grammar.

## Licence

Copyright 2024, 2026 Greg Hawkins.  Distributed under the same terms as
the [eucalypt](https://github.com/curvelogic/eucalypt) project.
