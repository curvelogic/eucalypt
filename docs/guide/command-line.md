# The Command Line

<!-- description: Command structure, subcommands, inputs/outputs, evaluands, targets, arguments, environment variables, formatter, and debugging -->

In this chapter you will learn:

- The `eu` command structure and subcommands
- How to specify inputs, outputs, and evaluands
- How to use targets, arguments, and environment variables
- How to use the formatter and other tools

## Command Structure

```text
eu [GLOBAL_OPTIONS] [SUBCOMMAND] [SUBCOMMAND_OPTIONS] [FILES...]
```

When no subcommand is given, `run` is assumed:

<!-- doctest file=file.eu
x: { a: 1 }
-->
```sh
eu file.eu          # same as: eu run file.eu
```

### Subcommands

| Command | Description |
|---------|-------------|
| `run` | Evaluate and render (default) |
| `test` | Run embedded tests |
| `dump` | Dump intermediate representations |
| `version` | Show version information |
| `explain` | Show what would be executed |
| `list-targets` | List export targets |
| `fmt` | Format source files |
| `lsp` | Start the Language Server Protocol server |
| `check` | Check type annotations without evaluating |
| `doc` | Extract documentation from source |

## Inputs

### File Inputs

Specify one or more files to process:

<!-- doctest file=data.yaml
users:
  - name: Ann
    active: true
-->
<!-- doctest file=transform.eu
n: users count
-->
<!-- doctest file=data.txt
a: 1
-->
<!-- doctest file=settings.yaml
port: 80
-->
<!-- doctest file=data.eu
a: 1
-->
<!-- doctest file=config.yaml
database: main
-->
<!-- doctest file=data.json
{ "name": "a", "items": [{ "name": "a" }, { "name": "b" }] }
-->
<!-- doctest file=template.eu
n: random.int(6, io.random).value
-->
<!-- doctest file=deploy.eu
n: 1
-->
```sh
eu data.yaml transform.eu
```

Inputs are read left to right. Names from earlier inputs are
available to later ones. The final input determines what is rendered.

### stdin

Use `-` to read from stdin:

```sh
curl -s https://api.example.com/data | eu - -e 'items count'
```

With no files named, `eu` reads piped data without the `-`, whether or not
there is a `-e`:

```sh
curl -s https://api.example.com/data | eu -e 'items count'
```

### Format Override

Override the assumed format with a `format@` prefix:

```sh
echo '{ "b": 2 }' | eu yaml@data.txt json@-
```

### Named Inputs

Prefix with `name=` to make the input available under a name:

<!-- doctest file=app.eu
port: config.port
-->
```sh
eu config=settings.yaml app.eu
```

```yaml
port: 80
```

In `app.eu`, the YAML content is available as `config`:

<!-- doctest setup
config: { port: 80 }
-->
```eu
port: config.port
```

### Collecting Inputs

Gather multiple files into a named collection:

```sh
eu -c data *.json -e 'data map(.name)'
```

Add `-N` to key by filename:

```sh
eu -c data -N *.json
```

## Outputs

### Format

Output defaults to YAML. Common options:

```sh
eu file.eu            # YAML (default)
eu file.eu -j         # JSON (shortcut)
eu file.eu -x json    # JSON (explicit)
eu file.eu -x toml    # TOML
eu file.eu -x text    # Plain text
```

### Output File

Write to a file (format inferred from extension):

```sh
eu data.eu -o output.json
```

## Evaluands

The `-e` flag specifies an expression to evaluate:

```sh
eu -e '2 + 2'
```

```yaml
4
```

When combined with file inputs, the evaluand has access to all loaded
names:

```sh
eu data.yaml -e 'users filter(.active) count'
```

```yaml
1
```

Multiple `-e` flags are allowed; the last one determines the output.

### Quick Expressions

Use `-e` for quick data exploration:

```sh
# Inspect a value
eu config.yaml -e 'database'

# Count items
eu data.json -e 'items count'

# Extract and transform
eu data.json -e 'items map(.name) reverse'
```

## Targets

Declarations annotated with `:target` metadata can be selected for
rendering:

```eu,file=multi-output.eu
# multi-output.eu
` :suppress
items: [{ name: "a" }, { name: "b" }]

` { target: :summary }
summary: { total: items count }

` { target: :detail }
detail: items
```

List available targets:

```sh
eu list-targets multi-output.eu
```

Select a target:

```sh
eu -t summary multi-output.eu
```

```yaml
total: 2
```

A target named `main` is rendered by default. If no `:main` target
exists, the entire unit is the target.

## Passing Arguments

Arguments after `--` are available via `io.args`:

```sh
eu -e 'io.args' -- hello world
```

```yaml
- hello
- world
```

Use in scripts:

```eu,file=greet.eu
# greet.eu
name: io.args head-or("World")
greeting: "Hello, {name}!"
```

```sh
eu greet.eu -e greeting -- Alice
```

```yaml
"Hello, Alice!"
```

Arguments are strings. Use `num` to convert:

```eu
numbers: io.args map(num)
total: numbers foldl(+, 0)
```

## Environment Variables

Access environment variables through `io.env`:

```eu
home: io.env lookup-or(:HOME, "/tmp")
path: io.env lookup(:PATH)
```

This needs no flag: any `.eu` file, an imported one included, can read every
environment variable that `eu` was started with.

## Random Seed

By default, random numbers use system entropy. Use `--seed` for
reproducible output:

```sh
eu --seed 42 template.eu
```

## IO Permission

Programs that use the IO monad (`io.shell`, `io.exec`, `io.read-file` and
friends) must be run with `-I`/`--allow-io`, or evaluation fails with a
permission error before any command runs or file is read:

```sh
eu -I deploy.eu
eu --allow-io deploy.eu
```

This is a safety gate — code that shells out or reads files is not
allowed to run by accident. See [IO and Shell Commands](io.md) for the full IO
monad guide.

## The Formatter

Format eucalypt source files:

```sh
eu fmt file.eu              # print formatted to stdout
eu fmt --write file.eu      # format in place
eu fmt --check file.eu      # check (exit 1 if unformatted)
eu fmt --reformat file.eu   # full reformatting
```

Options:
- `-w, --width <N>` -- line width (default: 80)
- `--indent <N>` -- indent size (default: 2)

## Debugging

### Dumping Intermediate Representations

```sh
eu dump ast file.eu         # syntax tree
eu dump desugared file.eu   # core expression
eu dump stg file.eu         # compiled STG
```

`eu dump --help` lists every phase, as does [Dump Commands](https://github.com/curvelogic/eucalypt/blob/master/docs/development/debugging.md#dump-commands).

### Explaining Execution

```sh
eu explain file.eu          # show what would be run, without running it
```

### Statistics

```sh
eu -S file.eu               # print metrics to stderr
```

## Suppressing the Prelude

The standard prelude is loaded automatically. Suppress it with `-Q`:

```sh
eu -Q file.eu
```

> **Warning:** Without the prelude, even `true`, `false`, `if`, and
> basic operators are unavailable.

## Version Assertions

Ensure a minimum `eu` version with `requires:` in a file's unit metadata:

```eu
{ requires: ">=0.8" }
a: 1
```

Check the current version:

```sh
eu version
```

## LSP Server

Start a Language Server Protocol server for editor integration:

<!-- notest: it runs until the editor stops it -->
```sh,notest
eu lsp
```

Provides syntax error diagnostics and formatting support.

## Key Concepts

- `eu` defaults to `run` when no subcommand is given
- Names from each input are available to the ones after it; only the
  final input is rendered
- Named inputs (`name=file`) provide namespace isolation
- `-e` evaluates an expression against loaded inputs
- `-t` selects a named target for rendering
- `--` passes arguments available via `io.args`
- `eu fmt` formats source files; `eu test` runs tests; `eu lsp`
  starts the language server
