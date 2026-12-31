# Import Formats

<!-- description: Import scopes, simple and git imports, YAML features (anchors, merge keys, timestamps), and streaming imports -->

Eucalypt supports importing content from other units in a variety of
ways.

Imported names can be scoped to specific declarations, they may be
made accessible under a specific namespace, and they may be imported
from disk or direct from git repositories.

A file, or standard input, may hold at most 1 GiB. A
[stream](#streaming-imports) may be any length, but one line of it may hold
at most 1 GiB. Text is UTF-8, and a byte-order mark at its start is ignored.

## Import scopes

Imports are specified in declaration metadata and make the names in
the imported unit available within the declaration that is annotated.

<!-- doctest file=config.eu
config-value: 42
x: 7
-->
```eu
{ import: "config.eu" }
data: {
  # names from config are available here
  x: config-value
}
```

As described in [Syntax Reference](syntax.md), declaration metadata can
be applied at a unit level simply by including a metadata block as the
very first thing in a eucalypt file:

```eu
{ import: "config.eu" }

# names from config are available here

x: config-value
```

## Import syntax

Imports are specified using the key `import` in a declaration metadata
block. The value may be a single import specification:

<!-- doctest file=dep-a.eu
a: 1
-->
<!-- doctest file=dep-b.eu
b: 2
-->
<!-- doctest file=dep.txt
c: 3
-->
<!-- doctest file=transactions.csv
amount
10
-->
```eu
{ import: "dep-a.eu"}
```

or a list of import specifications:

```eu
{ import: ["dep-a.eu", "dep-b.eu"]}
```

The import specification itself can be either a *simple import* or a
*git import*.

### Simple imports

Simple imports are specified in exactly the same way as *inputs* are
specified at the command line (see [CLI Reference](cli.md)).

So you can override the format of the imported file when the file
extension is misleading:

```eu
{ import: "yaml@dep.txt" }
```

...and provide a name under which the imported names will be
available:

```eu
{ import: "cfg=config.eu" }

# names in config.eu are available by lookup in cfg:

x: cfg.x
```

In cases where the import format delivers a list rather than a block
("text", "csv", "jsonl", ...) a name is mandatory:

```eu
{ import: "txns=transactions.csv" }
```

Simple imports support exactly the same inputs as the command line,
with the proviso that the stdin input ("-") will not be consumable if
it has already been specified in the command line or another unit.

### Git imports

Git imports allow you to import eucalypt direct from a git repository
at a specified commit, combining the convenience of not having to
explicitly manage a git working copy and a library path with the
repeatability of a git SHA. A git import is specified as a block with
the keys "git", "commit" and "import", all of which are mandatory:

<!-- notest: fetches from a git repository -->
```eu,notest
{ import: { git: "https://github.com/gmorpheme/eu.aws"
            commit: "0140232cf882a922bdd67b520ed56f0cddbd0637"
            import: "aws/cloudformation.eu" } }
```

The `git` URL may be any format that the git command line expects.

The URL must not begin with `-`, and git's `ext::` and `fd::` transports
are refused.

`commit` is required and should be a SHA. It is intended to ensure the
import is repeatable and cacheable. A tag or branch name works, but the
file is fetched once and then served from the cache, even if the tag or
branch moves. The value cannot begin with `-`, contain `..`, `/`, `\` or
`:`, or be `bare`.

`import` identifies the file within the repository to import. It is
relative to the root of the repository and cannot contain `..`.

Fetched files are cached under `<home>/.eu/cache/git/`, keyed by
repository URL and commit, so repeat imports of the same file at the
same commit are served from the cache without any git or network
operations. `<home>` is the user's home directory, unless the
`EU_CACHE_HOME` environment variable is set, in which case it is used
instead — useful for isolating the cache (e.g. in tests).

The language server reads git imports from this cache only. To have it
see one that has not been fetched, run `eu check` on the file.

Just as with simple imports, several git imports may be listed:

<!-- notest: fetches from a git repository -->
```eu,notest
{ import: [{ git: ... }, { git: ... }]}
```

...and simple imports and git imports may be freely mixed.

If the imported file itself declares further relative imports (e.g.
`{ import: "helpers.eu" }`), those are fetched from the same repository
at the same commit — not resolved against the local filesystem — so a
multi-file library works exactly as it would via a simple import.

#### Namespacing a git import

A git import can be namespaced under a name, exactly like a simple
import, by prefixing the repository-relative path in `import` with
`name=`:

<!-- notest: fetches from a git repository -->
```eu,notest
{ import: { git: "https://github.com/gmorpheme/eu.aws"
            commit: "0140232cf882a922bdd67b520ed56f0cddbd0637"
            import: "aws=aws/cloudformation.eu" } }

stack: aws.template(...)
```

Without the `name=` prefix the imported file's declarations are
spliced directly into scope, the same as an unnamed simple import.

## YAML import features

When importing YAML files, eucalypt supports several YAML features that
help reduce repetition and express data more naturally.

### Anchors and aliases

YAML anchors (`&name`) and aliases (`*name`) allow you to define a value
once and reference it multiple times. When eucalypt imports a YAML file
with anchors and aliases, the aliased values are resolved to copies of
the anchored expression.

```yaml,file=config.yaml
# config.yaml
defaults: &defaults
  timeout: 30
  retries: 3

development:
  <<: *defaults
  debug: true

production:
  <<: *defaults
  debug: false
```

```sh
eu config.yaml -e 'production'
```

```yaml
timeout: 30
retries: 3
debug: false
```

Anchors can be applied to any YAML value: scalars, lists, or mappings.

```yaml,file=anchors.yaml
# Anchor on a scalar
name: &author "Alice"
books:
  - title: "First Book"
    author: *author
  - title: "Second Book"
    author: *author

# Anchor on a list
colours: &primary [red, green, blue]
palette:
  primary: *primary
  secondary: [yellow, cyan, magenta]

# Anchor on a mapping (block)
base: &base
  x: 1
  y: 2
ref: *base  # ref now has { x: 1, y: 2 }
```

```sh
eu anchors.yaml -e '[books, palette, ref]'
```

```yaml
- - title: First Book
    author: Alice
  - title: Second Book
    author: Alice
- primary:
    - red
    - green
    - blue
  secondary:
    - yellow
    - cyan
    - magenta
- x: 1
  y: 2
```

Nested anchors are supported -- an anchored structure can itself contain
anchored values:

```yaml,file=nested.yaml
outer: &outer
  inner: &inner 42
ref_outer: *outer   # { inner: 42 }
ref_inner: *inner   # 42
```

```sh
eu nested.yaml -e '[ref_outer, ref_inner]'
```

```yaml
- inner: 42
- 42
```

If you reference an undefined alias, eucalypt reports an error:

```yaml,file=undefined.yaml
# This will fail: *undefined is not defined
value: *undefined
```

```sh,fails
eu undefined.yaml
```

```text
error: invalid yaml or json syntax: while parsing node, found unknown anchor at line 2 column 8
  ┌─ undefined.yaml:2:8
  │
2 │ value: *undefined
  │        ^
```

The aliases and merges (`<<`) in one file may stand for at most 1,000,000
values in all, counting everything in a list or block. Aliases to values that hold
aliases multiply, so a very short file could pass any larger number.

### Merge keys

The YAML merge key (`<<`) allows you to merge entries from one or more
mappings into another. This is useful for creating configuration
variations that share a common base.

**Single merge:**

```yaml,file=single.yaml
base: &base
  host: localhost
  port: 8080

server:
  <<: *base
  name: main
```

```sh
eu single.yaml -e 'server'
```

```yaml
host: localhost
port: 8080
name: main
```

**Multiple merge:**

When merging multiple mappings, later ones override earlier ones:

```yaml,file=multiple.yaml
defaults: &defaults
  timeout: 30
  retries: 3

overrides: &overrides
  timeout: 60

config:
  <<: [*defaults, *overrides]
  name: myapp
```

```sh
eu multiple.yaml -e 'config'
```

```yaml
retries: 3
timeout: 60
name: myapp
```

**Explicit keys override merged values:**

Keys defined explicitly in the mapping (before or after the merge)
always take precedence over merged values:

```yaml,file=explicit.yaml
base: &base
  x: 1
  y: 2

derived:
  <<: *base
  y: 99
```

```sh
eu explicit.yaml -e 'derived'
```

```yaml
x: 1
y: 99
```

**Inline merge:**

You can also merge an inline mapping directly:

```yaml,file=inline.yaml
config:
  <<: { timeout: 30, retries: 3 }
  name: myapp
```

```sh
eu inline.yaml -e 'config'
```

```yaml
timeout: 30
retries: 3
name: myapp
```

The merge key value must be a mapping (or list of mappings). Attempting
to merge a non-mapping value (e.g., `<<: 42`) results in an error.

### Timestamps

Eucalypt automatically converts YAML timestamps to ZDT (zoned date-time)
expressions. Plain scalar values matching timestamp patterns are parsed
and converted; quoted strings are left as strings.

**Supported formats:**

| Format | Example | Notes |
|--------|---------|-------|
| Date only | `2023-01-15` | Midnight UTC |
| ISO 8601 UTC | `2023-01-15T10:30:00Z` | |
| ISO 8601 offset | `2023-01-15T10:30:00+05:00` | |
| Space separator | `2023-01-15 10:30:00` | Treated as UTC |
| Fractional seconds | `2023-01-15T10:30:00.123456Z` | |

**Examples:**

```yaml,file=timestamps.yaml
# These are converted to ZDT expressions:
created: 2023-01-15
updated: 2023-01-15T10:30:00Z
scheduled: 2023-06-01 09:00:00

# This remains a string (quoted):
date_string: "2023-01-15T10:30:00Z"
```

```sh
eu timestamps.yaml -e '[created, updated, scheduled, date_string]'
```

```yaml
- 2023-01-15T00:00:00+00:00
- 2023-01-15T10:30:00+00:00
- 2023-06-01T09:00:00+00:00
- "2023-01-15T10:30:00Z"
```

**Invalid timestamps fall back to strings:**

If a value looks like a timestamp but has invalid date components
(e.g., month 13 or day 45), it remains a string:

```yaml,file=invalid.yaml
invalid: 2023-13-45  # Remains string "2023-13-45"
```

```sh
eu invalid.yaml -e 'invalid str.len'
```

```yaml
10
```

**To keep timestamps as strings:**

If you need to preserve a timestamp-like value as a string rather than
converting it to a ZDT, quote it:

```yaml,file=strings.yaml
# As ZDT:
actual_date: 2023-01-15

# As string:
date_label: "2023-01-15"
```

### Limits

- A YAML file must hold a single document: a second one, after another
  `---`, is an error.
- `.inf` and `.nan` are errors, as a eucalypt number cannot be infinite.
- YAML and JSON may nest at most 255 levels deep.

## TOML and EDN import features

- The keys of a TOML table and of an EDN map are names in scope, as those of
  YAML and JSON are: with `config.toml` as an input, `database.port` is the
  `port` in its `[database]`.
- TOML dates and date-times become ZDT expressions, as YAML timestamps do. A
  time with no date, such as `07:32:00`, is a string.
- An EDN `#inst` becomes a ZDT expression.
- EDN namespaces are kept: `{:db/id 1}` has the key `db/id`.
- EDN text with several top-level forms is read as a list of them. A single
  form is read as itself.

## Streaming imports

For large files, eucalypt supports streaming import formats that read
data lazily without loading the entire file into memory. Streaming
formats produce a lazy list of records.

| Format | Description |
|--------|-------------|
| `jsonl-stream` | JSON Lines (one JSON object per line) |
| `csv-stream` | CSV with headers (each row becomes a block) |
| `text-stream` | Plain text (each line becomes a string) |

Streaming formats are specified using the `format@path` syntax:

<!-- doctest file=events.jsonl
{"id": 1}
{"id": 2}
-->
<!-- doctest file=people.csv
name,age
Alice,30
Charlie,35
-->
<!-- doctest file=app.log
INFO ok
ERROR no disk
-->
```sh
# Stream a JSONL file
eu -e 'data take(10)' data=jsonl-stream@events.jsonl

# Stream a large CSV
eu -e 'data filter((.age) ; num ; (> 30)) count' data=csv-stream@people.csv

# Stream lines of text
eu -e 'data filter(str.matches?("ERROR"))' data=text-stream@app.log
```

Streaming imports can also be used via the import syntax in eucalypt
source files:

```eu
{ import: "events=jsonl-stream@events.jsonl" }

recent: events take(100)
```

> **Note:** Streaming imports require a name binding (e.g., `data=`) because
> they produce a list, not a block.

> **Note:** `text-stream` supports reading from stdin using `-` as the path:
> `eu -e 'data count' data=text-stream@-`
