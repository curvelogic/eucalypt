# Imports and Modules

<!-- description: Basic imports, scoped imports, named imports, data file imports, git imports, and streaming imports -->

In this chapter you will learn:

- How to import other eucalypt files and data files
- How to scope imports to specific declarations
- How to use named imports for namespacing
- How git imports work for external dependencies

## Basic Imports

Import another eucalypt file using the `import` key in declaration
metadata:

<!-- doctest file=helpers.eu
helper-function(x): x + 1
helper(x): x + 1
-->
<!-- doctest file=config.eu
host: "localhost"
port: 80
config-value: 41
-->
<!-- doctest file=math.eu
advanced-calculation(x): x * x
-->
<!-- doctest file=production.yaml
host: prod.example.com
port: 443
-->
<!-- doctest file=records.yaml
- id: 1
- id: 2
-->
<!-- doctest file=records.txt
- id: 1
-->
<!-- doctest file=a=b.csv
x
1
-->
<!-- doctest file=transactions.csv
amount
10
20
-->
<!-- doctest file=local-config.eu
local-setting: 1
-->
<!-- doctest file=events.jsonl
{"id": 1}
-->
<!-- doctest file=data.yaml
items: [1, 2]
-->
<!-- doctest file=transform.eu
n: items count
-->
```eu
{ import: "helpers.eu" }

# Names from helpers.eu are now available
result: helper-function(42)  # => 43
```

When the metadata is at unit level (the first item in the file), the
imported names are available throughout the entire file.

## Scoped Imports

Imports can be scoped to a specific declaration, limiting where the
imported names are visible:

```eu
` { import: "math.eu" }
calculations: {
  # Names from math.eu are available only within this block
  result: advanced-calculation(10)
}

# math.eu names are NOT available here
```

## Named Imports

Give an import a name to access its contents under a namespace:

```eu
{ import: "cfg=config.eu" }

host: cfg.host
port: cfg.port
```

This is especially useful when importing data files that might contain
names which clash with your own:

```eu
{ import: "prod=production.yaml" }

url: "https://{prod.host}:{prod.port}"
# => "https://prod.example.com:443"
```

## Importing Multiple Files

Supply a list to import several files at once:

```eu
{ import: ["helpers.eu", "config.eu"] }

result: helper(config-value)
```

Named and unnamed imports can be mixed:

```eu
{ import: ["helpers.eu", "cfg=config.eu"] }

result: helper(cfg.port)
```

## Importing Data Files

Eucalypt can import files in any supported format. The format is
inferred from the file extension:

```eu
{ import: "data=records.yaml" }

first-record: data head  # => { id: 1 }
```

You can override the format when the extension is misleading:

```eu
{ import: "data=yaml@records.txt" }
```

An `=` or `@` after a `/` belongs to the path. For a file in the same
directory whose own name contains one, begin the path with `./`:

```eu
{ import: "data=./a=b.csv" }
```

### Formats That Return Lists

Some formats (CSV, JSON Lines, text) produce lists rather than blocks.
These **must** be given a name:

```eu
{ import: "rows=transactions.csv" }

total: rows map(.amount num) foldl(+, 0)  # => 30
```

## Only Metadata Imports

`import` is read only in the metadata of a file, a block or a declaration.
Anywhere else it is an ordinary key, so data may use it:

```eu
rule: { import: "goods" rate: 0.2 }
```

## Nested Imports

Imports can be placed at any level of nesting:

```eu
deep: {
  nested: {
    ` { import: "local-config.eu" }
    config: {
      value: local-setting
    }
  }
}
```

## Import Resolution Order

When an import path is a relative string (e.g. `"helpers.eu"` rather than an
absolute path or a git import), eucalypt resolves it by searching in this order:

1. **Source-relative directory** — the directory containing the file that
   contains the `import` declaration.
2. **Global lib path** — the current working directory, then the directories
   supplied via `-L` flags, in the order they were specified.

The first file found is the one imported. If it cannot be read, that is an
error: the search does not go on to another file of the same name.

If the file is found in neither place, the import is an error — with one
exception. The libraries shipped inside eucalypt (`prelude.eu`, `lens.eu`,
`state.eu`, `do.eu`, `reflect.eu`, `contract.eu`, `markup.eu`, `test.eu`) are
imported by their bare file name, as in `{ import: "lens.eu" }`. That exact
name, or the name without `.eu`, falls back to the shipped library when no
such file exists and the import is read as eucalypt. A file of your own with
that name, found by the search above, takes priority. Any other import is
only ever a file: `"lib/lens.eu"`, `"./lens.eu"`, `"lens.yaml"` or a data
import such as `"text@lens.eu"` that does not exist is a `could not read`
error, never the shipped library. (Inside a file fetched by a git import,
relative imports are fetched from the same repository instead; see
[Git Imports](#git-imports).) A shipped library can also be named directly
as a resource: `"resource:lens"`.

### Transitive resolution

Resolution is always relative to the *importing* file, not to the entry-point
file passed on the command line. This means:

- `main.eu` imports `"lib/utils.eu"` → resolved as `<dir-of-main>/lib/utils.eu`
- `lib/utils.eu` imports `"helpers/misc.eu"` → resolved as
  `<dir-of-main>/lib/helpers/misc.eu` (relative to `utils.eu`, not to `main.eu`)
- `lib/helpers/misc.eu` imports `"sub/detail.eu"` → resolved as
  `<dir-of-main>/lib/helpers/sub/detail.eu`

Each file sees its own directory as the base for relative imports, no matter how
deep the chain goes.

### Practical example

Suppose your project is laid out as follows:

```text
project/
  main.eu
  lib/
    utils.eu
    helpers/
      misc.eu
```

`main.eu` can import `lib/utils.eu` using a path relative to itself:

<!-- doctest file=lib/utils.eu
{ import: "helpers/misc.eu" }
util-function(x): misc-helper(x)
-->
<!-- doctest file=lib/helpers/misc.eu
misc-helper(x): x * 2
-->
<!-- doctest file=helpers/misc.eu
misc-helper(x): x * 2
-->
```eu
{ import: "lib/utils.eu" }

result: util-function(42)  # => 84
```

`lib/utils.eu` can import from `lib/helpers/misc.eu` using a path relative to
*its own* location:

```eu
{ import: "helpers/misc.eu" }

util-function(x): misc-helper(x)
```

No `-L` flags or absolute paths are needed. If a file is not found
source-relatively, eucalypt falls back to the global lib path, so existing
projects that rely on `-L` continue to work without modification.

## Git Imports

Import eucalypt code directly from a git repository. This is useful
for sharing libraries without manually managing local copies:

<!-- notest: needs the network -->
```eu,notest
{ import: { git: "https://github.com/user/eu-lib"
            commit: "abc123def456"
            import: "lib/helpers.eu" } }

result: lib-function(42)
```

The `commit` field is mandatory and should be a full SHA. This ensures
the import is repeatable and cacheable.

A relative import declared *inside* the fetched file (e.g. `{ import:
"other.eu" }`) is itself fetched from the same repository and commit,
so a multi-file library works exactly as it would via a simple import.

Like a simple import, a git import can be namespaced by prefixing the
repository-relative path with `name=`:

<!-- notest: needs the network -->
```eu,notest
{ import: { git: "https://github.com/user/eu-lib"
            commit: "abc123def456"
            import: "lib=lib/helpers.eu" } }

result: lib.lib-function(42)
```

Multiple git imports can be listed alongside simple imports:

<!-- notest: needs the network -->
```eu,notest
{ import: [
  "local.eu",
  { git: "https://github.com/user/lib"
    commit: "abc123"
    import: "helpers.eu" }
] }
```

## Streaming Imports

For large files, streaming imports read data lazily:

```eu
{ import: "events=jsonl-stream@events.jsonl" }

recent: events take(100)
```

Each import of a file as a stream reads the file for itself. Standard input
(`text-stream@-`) or a pipe can be read only once, so import it once, for the
whole file: importing it in two declarations, or importing in two declarations
a file that imports it, is an error.

Available streaming formats:

| Format | Description |
|--------|-------------|
| `jsonl-stream` | JSON Lines (one object per line) |
| `csv-stream` | CSV with headers |
| `text-stream` | Plain text (one string per line) |

## Combining Imports with the Command Line

Imports in `.eu` files complement the command line input system. You
can use both together:

```sh
eu data.yaml transform.eu
```

Here `data.yaml` is a command-line input and `transform.eu` can also
have its own `{ import: ... }` declarations for helpers or
configuration.

See [The Command Line](command-line.md) for details on the input
system.

## Practical Example: Configuration Layering

```eu,file=base.eu
# base.eu
defaults: {
  host: "0.0.0.0"
  port: 8080
  workers: 4
}
```

```eu
# deploy.eu
{ import: "base.eu" }

production: defaults << {
  workers: 16
  host: "prod.example.com"
}

staging: defaults << {
  host: "staging.example.com"
}
```

Running `eu deploy.eu` produces layered configuration with shared
defaults.

## Key Concepts

- Use `{ import: "file.eu" }` in metadata to import files
- **Named imports** (`"name=file"`) provide namespace isolation
- Imports can be **scoped** to individual declarations
- **Data files** (YAML, JSON, CSV, etc.) can be imported like code
- **Relative paths** resolve against the importing file's directory first,
  then the global lib path — no `-L` flags needed for co-located helpers
- **Git imports** pull code directly from repositories at a specific
  commit
- **Streaming imports** (`jsonl-stream@`, `csv-stream@`,
  `text-stream@`) handle large files lazily
