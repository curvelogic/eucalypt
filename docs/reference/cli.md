# CLI Reference

<!-- description: Complete command line reference including subcommands, inputs, outputs, evaluands, targets, formatting, LSP, and debugging -->

Eucalypt is available as a command line tool, `eu`, which reads inputs
and writes outputs.

Everything it does in between is purely functional and there is no
mutable state.

It is intended to be simple to use in unix pipelines.

```sh
eu --version # shows the current eu version
eu --help # lists command line options
```

### Global Options

- `--source-prelude` - Force the source-prelude pipeline even when a pre-compiled
  prelude blob is available. Use this when you need to trace through prelude source
  during debugging, or when the cached blob is suspected to be stale. The
  results are the same, but every run starts more slowly, because it compiles
  the prelude — see
  [`docs/development/prelude-blob.md`](../development/prelude-blob.md).

## Command Structure

The `eu` command uses a subcommand structure for clarity and extensibility:

```text
eu [GLOBAL_OPTIONS] [SUBCOMMAND] [SUBCOMMAND_OPTIONS] [FILES...]
```

### Subcommands

- `run` (default) - Evaluate eucalypt code
- `test` - Run tests in each file or directory given (the current
  directory if none); `-o PATH` writes the HTML report to `PATH`; see
  [Testing](../guide/testing.md#running-several-files)
- `check` - Type-check eucalypt source files
- `doc` - Extract documentation from eucalypt source files
- `dump` - Dump intermediate representations
- `error <CODE>` - Print the catalogue entry for a stable error code (e.g.
  `eu error EU-EVAL-TYPE`); see the [error-code catalogue](error-codes.md)
- `version` - Show version information
- `explain` - Explain what would be executed, without evaluating anything
- `list-targets` - List targets defined in the source
- `fmt` - Format eucalypt source files
- `lsp` - Start the Language Server Protocol server

When no subcommand is specified, `run` is used by default, so these are equivalent:

<!-- doctest file=a.eu
x: 1
-->
<!-- doctest file=a.yaml
foo: bar
-->
<!-- doctest file=b.eu
x: 42
-->
<!-- doctest file=a.txt
a: 1
-->
<!-- doctest file=b.txt
b: 1
-->
```sh
eu a.eu
eu run a.eu
```

## Inputs

### Files / *stdin*

`eu` can read several inputs, specified by command line arguments.

Inputs specify text data from:

 - files
 - stdin
 - internal resources (ignored for now)
 - git repository files (via `{ git: … }` import blocks — see [Import Formats](import-formats.md#git-imports))

...of which the first two are the common case. In the simplest case,
file inputs are specified by file name, stdin is specified by `-`.

So

```sh
eu a.yaml - b.eu
```

...will read input from `a.yaml`, stdin and `b.eu`.
Names from each input are available to the ones after it, and the output is
that of the last one (see [How inputs are merged](#how-inputs-are-merged)).

### Input format

Inputs must be one of the formats that **eucalypt** supports, which
at present, are:

 - yaml
 - json
 - jsonl (JSON Lines)
 - toml
 - edn
 - xml
 - csv
 - text

Of these yaml, json, toml, edn and xml return blocks; jsonl, csv and
text return lists. Inputs that return lists frequently need to be named (see
below) to allow them to be used.

Usually the format is inferred from file extension but it can be
overridden on an input by input basis using a `format@` prefix.

For instance:

```sh
echo '{ "c": 1 }' | eu yaml@a.txt json@- yaml@b.txt
```

...will read YAML from `a.txt`, JSON from stdin and YAML from `b.txt`.

### Named inputs

Finally inputs can be *named* using a `name=` prefix. This alters the
way that data is merged by making the contents of an input available
in a block or list with the specified name, instead of at the top
level.

Suppose we have two inputs:

```yaml,file=a.yaml
foo: bar
```

```eu,file=b.eu
x: 42
```

then

```sh
eu a.yaml b.eu
```

makes `foo` available to `b.eu`, but

```sh
eu data=a.yaml b.eu
```

makes `data` available instead, a block that contains `foo`. Both render
only `b.eu`, the final input:

```yaml
x: 42
```

To render the named input, select it with `-e`:

```sh
eu data=a.yaml b.eu -e data
```

```yaml
foo: bar
```

This can be useful for various reasons, particularly when:

- the form of the input's content is not known in advance
- the input's content is a list rather than a block

### Full input syntax

The full input syntax is therefore:

```text
[name=][format@][URL/file]
```

This applies at the command line and also when specifying
[imports](import-formats.md) in `.eu` files.

### *stdin* defaulting

When no inputs are specified and `eu` is being used in a
pipeline, it will accept input from *stdin* by default, making it easy to pipe JSON
or YAML from other tools into eu. This is so with `-e` as well, except that
empty *stdin* then counts as no input. `eu -e` reads *stdin* to its end, so a
program that runs it with *stdin* left open, or in a shell `while read` loop
whose lines it would take, should redirect it from `/dev/null`. An expression
that itself imports `-`, or *stdin* by a path such as `/dev/stdin`, is the only
reader of *stdin*. So is one that imports eucalypt source from a pipe, since that
source may import `-`.

For example, this takes JSON from the `aws` CLI and formats it as YAML
to stdout.

```sh
aws s3-api list-buckets | eu
```

### How inputs are merged

When several inputs are listed, names from earlier inputs become
available to later inputs, but the content that will be rendered is
that of the final input.

So for instance:

a.eu
```eu,file=a.eu
x: 4
y: 8
```

b.eu

<!-- doctest setup
x: 4
y: 8
-->
```eu,file=b.eu
z: x + y
```

<!-- doctest setup none -->

```sh
eu a.eu b.eu
```

will output

```yaml
z: 12
```

The common use cases are:
- a final input containing logic to inspect or process data
  provided by previous inputs
- a final input which uses functions defined in earlier inputs to
  process data provided in previous inputs

If you want to render contents of earlier inputs, you need a named
input to provide a name for that content which you can then use.

For instance:

```sh
eu r=a.eu b.eu -e r
```

will render:

```yaml
x: 4
y: 8
```

#### `--collect-as` and `--name-inputs`

Occasionally it is useful to aggregate data from an arbitrary number
of sources files, typically specified by shell wildcards. To refer to
this data we need to introduce a name for the collection of data.

This is what the command line switch `--collect-as` / `-c` is for.
Each input collected stands alone: it cannot use names from the others.
Suppose `b.eu` is now:

```eu,file=b.eu
z: 12
```

then

```sh
eu --collect-as inputs *.eu
```

...will render:

```yaml
inputs:
  - x: 4
    y: 8
  - z: 12
```

It is common to use `-e` to select an item to render:

```sh
eu -c inputs *.eu -e 'inputs head'
```

...renders:

```yaml
x: 4
y: 8
```

If you are likely to need to refer to inputs by name, you can add
`--name-inputs` / `-N` to pass inputs as a block instead of a list:

```sh
eu --collect-as inputs --name-inputs *.eu
```

...renders:

```yaml
inputs:
  a.eu:
    x: 4
    y: 8
  b.eu:
    z: 12
```

This makes it easier to invoke specific functions from named inputs
although you will need single-quote name syntax to use the generated
names which contain `.`s.

## Outputs

`eu` produces a single output stream per invocation.

### Output format

Output is rendered as YAML by default. Other formats can be specified
using the `-x` command line option:

<!-- doctest file=page.eu
page: [:p, "hello"]
-->
```sh
eu -x json a.eu             # for JSON
eu -x text a.eu             # for plain text
eu -x html -e page page.eu  # for HTML
```

JSON is such a common case that there is a shortcut: `-j`. See
[Export Formats](export-formats.md) for the complete list.

### Output targets

By default, **eucalypt** renders all the content of the final input to
output.

There are various ways to override this. First, `:target` metadata can
be specified in the final input to identify different parts for
potential export.

To list the **targets** found in the specified inputs, use the
`list-targets` subcommand.

<!-- doctest file=file.eu
` { doc: "A value" target: :my-target }
x: 1
-->
<!-- doctest file=template.eu
n: random.int(6, io.random).value
-->
<!-- doctest file=script.eu
` :main
main: { x: 1 }
-->
<!-- doctest file=lib/util.eu
y: 1
-->
```sh
eu list-targets file.eu
```

...and a particular target can be selected for render using `-t`, but not
together with `-e`, which is an error.

```sh
eu -t my-target file.eu
```

If there is a **target** called "main" it will be used by default
unless another target is specified.

## Evaluands

In addition to inputs, an *evaluand* can be specified at the command
line. This is a **eucalypt** expression which has access to all names
defined in the inputs and replaces the input body or targets as the
data to export.

It can be used to select content or derive values from data in the
inputs:

```console
$ aws s3api list-buckets | eu - -e 'Buckets map(lookup(:CreationDate)) head'
2016-12-25T14:22:30.000Z
```

...or just to test out short expressions or command line features:

```console
$ eu -e '{a: 1 b: 2 * 2}' -j
{
  "a": 1,
  "b": 4
}
```

## Passing Arguments to Programs

You can pass command-line arguments to your eucalypt program using the
`--` separator. Arguments after `--` are available via `io.args`:

```console
$ eu -e 'io.args' -- foo bar baz
---
- foo
- bar
- baz
```

This is useful for writing eucalypt scripts that accept parameters:

```eu,file=greet.eu
# greet.eu
name: io.args head-or("World")
greeting: "Hello, {name}!"
```

```console
$ eu greet.eu -e greeting -- Alice
---
"Hello, Alice!"
```

Arguments are passed as strings. Use `num` to convert numeric arguments:

```eu,file=sum.eu
# sum.eu
total: io.args map(num) foldl((+), 0)
```

```console
$ eu sum.eu -e total -- 1 2 3 4 5
---
15
```

When no arguments are passed, `io.args` is an empty list:

```console
$ eu -e 'io.args nil?'
---
true
```

## Random Seed

By default, random numbers are seeded from system entropy and produce
different results on each run. Use `--seed` for reproducible output:

```sh
eu --seed 42 template.eu
```

This sets `io.RANDOM_SEED` and seeds the `io.random` stream. See
[Random Numbers](prelude/random.md) for the full random API.

## IO Monad Operations

By default, eucalypt is a pure functional language with no side effects. To
enable IO monad operations, which run commands or read files, you must pass
the `--allow-io` / `-I` flag:

```sh
eu -I script.eu
eu --allow-io script.eu
```

Without this flag, any program that attempts to execute an IO action will fail
with an error:

```console,fails
$ eu -e 'io.shell("echo hello")'
error: IO operations are not permitted; use the --allow-io (-I) flag to enable
  ┌─ 'io.shell("echo hello")':1:1
  │
1 │ io.shell("echo hello")
  │ ^^^^^^^^^^^^^^^^^^^^^^
```

### Why this flag exists

The flag is a deliberate security measure. Eucalypt files are often used as
configuration or data templates, and it would be unsafe for arbitrary `.eu`
files loaded from the filesystem or network to execute shell commands, or read
files of their choosing, without explicit consent. The `--allow-io` flag is your explicit acknowledgement that
the program you are running may do so.

### Usage with IO targets

`io.env` is not behind the flag: any `.eu` file, an imported one included, can
read the environment variables that `eu` was started with.

IO programmes typically use the `:io` monadic block syntax and are run with a
named target:

```sh
eu -I --target main script.eu
eu -I -t main script.eu
```

See the IO monad design documentation for full details of the IO API.

## Statistics and Diagnostics

### Performance Statistics

Use `-S` / `--statistics` to print execution metrics to stderr when the run
completes. This includes heap usage, GC cycle counts, and evaluation time:

```sh
eu -S file.eu
```

To capture statistics as machine-readable JSON:

```sh
eu --statistics-file stats.json file.eu
```

The statistics file is written regardless of whether evaluation succeeds.

If the statistics file cannot be written (for example, its directory does
not exist), `eu` reports an error naming the path and exits 2 instead of 0.
A run that has already failed keeps its own exit code.

`-S` and `--statistics-file` are `eu run` flags (the bare `eu file.eu`
form is `eu run`): they report the statistics of one evaluation. Every
other subcommand, `eu test` included, rejects them as unexpected
arguments.

### Profiling

`-S` gives totals; `--profile` (an `eu run` flag) shows where they go. It
attributes every machine tick, allocation and allocated byte to the source
location executing at the time, and prints the costliest locations to
stderr when the run ends (also when it fails or is interrupted):

```sh
eu run --profile file.eu
```

<!-- notest: from a longer program than the one above -->
```text,notest
Profile: 920400 ticks, 160058 allocs, 32975520 bytes over 11 locations (top 5 by ticks)
         ticks      %       allocs      %          bytes      %  location
        220019  23.9%        20001  12.5%        8960704  27.2%  hot at prog.eu:1:19
        160002  17.4%        20000  12.5%        5120000  15.5%  hot at prog.eu:1:35
        160000  17.4%        40000  25.0%        5760000  17.5%  hot at prog.eu:1:29
        140002  15.2%        20000  12.5%        5120000  15.5%  hot at prog.eu:1:44
        140002  15.2%        20000  12.5%        5120000  15.5%  hot at prog.eu:1:48
```

- **ticks** are machine dispatches, the same unit as `-S` "Ticks"; the
  column sums to the `-S` figure. **allocs** counts closure allocations
  (the `-S` "Allocs" figure) and **bytes** counts heap bytes allocated by
  evaluation (allocation outside it, such as rendering the result, is not
  counted).
- Each figure is *self* cost: work done by a location's own code, not by
  the functions it calls. Attribution is per dispatch step and approximate
  at its boundary: a step is charged to the location current when it ends,
  so the step that enters or returns from a function is charged to the
  location it moves to. When an intrinsic forces a thunk, the intrinsic's
  own work is charged to its call site and the forced code to the thunk's.
- A location is a user-file site (`name at file:line:col`, naming the
  enclosing function and the expression's position, so one function can
  have several rows) or a library function (`name (prelude)`, one row per
  function).
- Code inside the pre-compiled prelude carries no source information, so
  its internals appear as one `<prelude internal>` row. Add the global
  `--source-prelude` flag (`eu --source-prelude run --profile file.eu`) to
  compile the prelude from source and name them. The two compilations differ
  slightly, so their tick totals do too.
- Lazy evaluation charges a thunk to the code that defines it, at the moment
  something first forces it, so a cheap-looking function can show the cost
  of data it is the first to touch. The folded stacks show who forced what,
  including through intrinsics that force their arguments.

Options:

- `--profile-top N` — rows in the table (default 30).
- `--profile-folded FILE` — also write folded stacks, one
  `outer;…;inner count` line per distinct stack, the input format of
  `flamegraph.pl` and similar tools. A stack is sampled every 1009 ticks and
  keeps its innermost 64 frames. Implies `--profile`.

Profiling slows a run by about 15% (1.02–1.42× across the benchmark
suite). With the flag off the engine runs its unprofiled dispatch loops and
there is no measurable cost. Both figures were measured on a single machine.

### Heap Limit

By default, `eu` allows the managed heap to grow up to 32 GiB. To cap it at
a lower value (e.g., for CI or resource-constrained environments):

```sh
eu --heap-limit-mib 1024 file.eu    # limit to 1 GiB
eu --heap-limit-mib 0    file.eu    # unbounded
```

The garbage collector runs on allocation volume, whatever the limit, so a
program whose live data is small stays small. If the live data left after a
collection exceeds about 7/8 of the limit, evaluation stops with a
`heap limit exceeded` error naming both sizes; raise the limit (or use 0)
for such a program.

The limit counts the evaluator's own memory outside the heap as well: the
continuation stack (deep recursion grows it), the garbage collector's
working memory, and the fresh blocks a compacting collection copies into.
These count as live data in the check above, and as memory held below.

The limit also bounds the memory the heap holds, not only its live data.
Once the heap holds 7/8 of the limit, it collects whatever the allocation
volume and returns empty blocks to the system. The limit is a hard cap:
if two successive collections each leave the heap and the memory counted
with it over the limit, evaluation stops with the same `heap limit
exceeded` error. The cap covers the evaluator's heap, its continuation
stacks and the garbage collector's working memory, which is where a
program's memory grows; a run stays at about the limit plus a baseline of
a few tens of MiB (the binary, the compiled program and the prelude).
Memory outside the evaluator is not counted and can add to that: data
being imported and parsed, output being rendered, and the small buffers
of built-in functions. Live data spread thinly across many blocks, which the collector
cannot always compact away, must fit inside the limit too: a program that
fragments its heap needs a higher limit than its live data alone
suggests. Earlier versions let the heap hold up to half the limit again
for fragmentation.

Nothing is collected while most built-in functions run, so within one call,
such as `str.letters` of a very long string, the heap may pass the limit.
(`par-map` is collected as it runs, and stops at the limit itself.) A call that itself allocates more than the limit, and takes the heap to
twice the limit, stops with a `heap limit exceeded` error, as does one that
asks for a single object larger than the limit. A smaller result that is
still over the limit when the call returns stops the program then.

The limit also applies to a command run by an [IO action](../guide/io.md):
its standard output and its standard error may each be at most that large. A
command that writes more is stopped, and evaluation ends with an error.

Whatever the limit, the storage of a single vec or n-dimensional array is
one heap allocation, which holds at most 4 GiB (2³² − 1 bytes). (Sets are
trees of small nodes, so the cap does not apply to them.)
An n-dimensional array therefore holds at most 536,870,911 elements, and
building a larger one, such as `arr.zeros([30000, 30000])`, stops with an
error naming that cap. A vec too large for one allocation stops with an
allocation error rather than crashing. Split such data across
several containers.

### Error Output Format

By default, errors are formatted for human reading. For programmatic use:

```sh
eu --error-format json file.eu      # structured JSON errors
eu --error-format human file.eu     # default human-readable (explicit)
```

With `json`, each diagnostic is one JSON object on a line of its own on
stderr ([JSON Lines](https://jsonlines.org/)): any type warnings first, then
the error that stopped the run, if there is one. `level` is `"warning"` or
`"error"`, and the other fields are the same for both: `code`, `message`,
`primary` (the main position), `labels`, `notes` and `trace`, which is empty
for anything but an execution error. Syntax errors and the others found
before evaluation have the same form; there can be more than one. If the
file named by `--statistics-file` cannot be written, that is an `error` line
of its own, after the one for the run.

Only diagnostics are JSON. Output you ask for on stderr, such as `-S`
statistics, a `--profile` report, the `dbg` functions' traces or anything an
`EU_…` environment variable turns on, is written there as usual. So is a
usage error, such as an unknown option, and the note that Ctrl-C stopped the
run. A failed expectation (`//=>` and the like) is reported once, as the
error, without the `EXPECT FAILED` line that precedes it in the human form.

### Error Traces

The `while evaluating (outermost first):` note an execution error carries is
**curated** by default: library plumbing (a combinator recursing on its own
tail) is dropped, recursion is collapsed, and the trace is anchored on your
own call sites, with the named library combinator you invoked kept as
context — for example `in 'nth'`. Frames read outermost first (top of the
list is the outermost evaluation in progress), the parenthetical says so
because nothing else on screen does. The same curation (though not the same
presentation — see below) applies to the `trace` array of
`--error-format json`.

A frame resolving into bundled library source (e.g. the prelude) is shown
as `in 'nth' (prelude)` in this note rather than a `file:line:col`
coordinate — the exact line is useful to us maintaining the library, not to
you, since you cannot edit or act on it. The JSON `trace` array is
unaffected by this and always carries the real coordinate, since a
machine-readable format has no equivalent risk of misdirecting a reader
towards an unfixable location.

This note is deliberately not called "stack trace": it is curated rather
than the actual call stack (see `--debug-trace` below), its entries mix two
different kinds of thing — a declaration mid-evaluation and a named
combinator boundary kept as context — and laziness means the entries need
not reflect the call nesting you wrote in source.

To see the raw, uncurated continuation stack instead:

```sh
eu run --debug-trace file.eu
```

This is a debugging aid for working on the diagnostics machinery itself,
or for cases where the curated trace has hidden the frame you need.

### Type Checking

The type checker runs unconditionally on every `eu` invocation. Type
warnings are reported to stderr but do not abort evaluation unless
`--strict` is also passed:

```sh
eu file.eu                          # warn on type issues, then evaluate
eu file.eu --strict                 # abort before evaluation on first type warning
eu file.eu --suppress-type-warnings # evaluate, showing no type warnings
```

With both `--strict` and `--suppress-type-warnings`, a file that has type
warnings is not run: `eu` prints only how many it hid.

`--type-check` is a deprecated no-op flag (kept for backwards
compatibility) — type checking already runs whether or not it is
passed.

For checking without evaluating, use the `check` subcommand (see below).

### Debugging: Dead Code Elimination

Disable the dead code elimination pass to inspect the full compiled expression:

```sh
eu --no-dce file.eu
```

This is primarily useful when investigating the output of `eu dump` passes.

## Suppressing prelude

A standard *prelude* containing many functions and operators is
automatically prepended to the input list.

This can be suppressed using `-Q` if it is not required or if you
would like to provide an alternative.

> **Warning:** Many very basic facilities -- like the definition of
> `true` and `false` and `if` -- are provided by the prelude so
> suppressing it leaves a very bare environment.

## Debugging

`eu` has a variety of command line switches for dumping out internal
representations or tracing execution. The `dump` subcommand provides
access to intermediate representations:

```sh
eu dump ast file.eu          # Parse and dump syntax tree
eu dump desugared file.eu    # Dump core expression
eu dump stg file.eu          # Dump compiled STG syntax
eu list-targets file.eu      # List available targets
```

`eu dump --help` lists every phase, as does
[Dump Commands](https://github.com/curvelogic/eucalypt/blob/master/docs/development/debugging.md#dump-commands).
[Environment Variables](https://github.com/curvelogic/eucalypt/blob/master/docs/development/debugging.md#environment-variables)
lists the variables that turn on further checks and traces.

Use `eu --help` and `eu <subcommand> --help` for complete option lists.

## Formatting Source Files

The `fmt` subcommand formats eucalypt source files for consistent style:

```sh
eu fmt file.eu              # Print formatted output to stdout
eu fmt --write file.eu      # Format in place
eu fmt --check file.eu      # Check formatting (exit 1 if not formatted)
eu fmt *.eu --write         # Format multiple files in place
```

### Options

- `-w, --width <WIDTH>` - Line width for formatting (default: 80)
- `--write` - Modify files in place
- `--check` - Check if files are formatted, writing nothing (exit 1 if not)
- `--reformat` - Full reformatting mode (instead of conservative)
- `--indent <INDENT>` - Indent size in spaces (default: 2)

The formatter has two modes:

- **Conservative mode** (default) - Keeps the layout, but turns tabs into
  spaces, removes whitespace at the ends of lines and makes every line
  ending LF. Text inside strings is left alone.
- **Reformat mode** (`--reformat`) - Full reformatting that applies
  consistent style throughout

Neither mode changes what the source means. Before anything is printed or
written, the result is parsed again and compared with the original: if they
differ in more than layout, `eu fmt` reports an error and leaves the file as
it was. The one exception is a comma between two declarations of a block,
which is optional and which reformat mode adds or removes to suit the layout.

In reformat mode, spaces beside an operator are kept: `a - -b` stays as it
is. Spaces are added round an operator with an operand written tight on each
side, so `1+2` becomes `1 + 2`.

With several files, all are processed and the exit code is the highest that
applies:

- `0` - every file was formatted, or with `--check` needs no formatting
- `1` - with `--check`, a file would be reformatted
- `2` - a file could not be read, parsed or written

Without files, or with `-`, `eu fmt` reads standard input and prints the
result. `--write` with standard input is an error, unless `--check` is also
given.

In reformat mode a block (of up to three declarations, with no nested
block or declaration metadata) or a list goes on one line when it fits
within the width from the column where it starts, leaving one column for a
separator or bracket after it; otherwise it is laid out one item per line.
The formatter does not break other expressions, so a line can still pass
the width when a long expression or string leaves no block or list to
break.

## Type Checking

The `check` subcommand runs the type checker without evaluating:

```sh
eu check file.eu             # report type annotation warnings
eu check --strict file.eu    # treat warnings as errors (exit 1 if any)
eu check a.eu b.eu           # check both in full, b.eu using a.eu's names
eu check -L lib file.eu      # look for imports in lib too, as a run does
```

Every declaration in the files named, and in the files of yours that they
import, is checked whether or not anything uses it. The exit code is 1,
with or without `--strict`, if any of them could not be checked: a file
that is missing or does not parse, or an annotation that is not a type.

Type annotations in eucalypt are gradual — the checker only reports issues
where annotations are present and their constraints are violated. Use `check`
in CI to enforce annotation coverage across a codebase.

See the [Type Checking Reference](type-checking.md) for full syntax and
examples.

## Documentation Extraction

The `doc` subcommand extracts documentation from backtick docstrings in
eucalypt source:

```sh
eu doc file.eu                    # Markdown output to stdout
eu doc --format json file.eu      # JSON Schema output
eu doc --prelude                  # Document the embedded prelude
eu doc --check file.eu            # Check coverage and signatures
eu doc --prelude --output-dir out # Write the prelude's pages to a directory
```

A top-level block (`name: { ... }`) is documented as a namespace, and its
members are documented with it; so is a block built by a call that ends in
a block literal (`io: monad{...} { ... }`). A member whose value is itself a
block is a nested namespace when that member, or any public member within
it, has a docstring; its members are rendered one heading level deeper and
counted by `--check`. Markdown has six heading levels, so members nested
deeper than that are rendered at the sixth level under their
fully-qualified name. A block used only for scoping
(`m: { helper: 1 }.result`, or `m: { helper: 1 }.{ r: helper }`), at the top
level or nested, and any block returned by a function, is documented without
its contents.

Only `:internal` hides a declaration, along with everything inside it. A
declaration marked `:suppress` is left out of rendered output, but other
code can use it, so it is documented and counted like any other.

A doc string can begin with how to call the function, in backticks and
followed by ` - `:

```eu
` "`scale(factor, x)` - multiply `x` by `factor`"
scale(factor, x): x * factor
```

`eu doc` then shows `scale(factor, x)` once, as the heading. Without it, the
heading comes from the definition.

`--check` reports how many declarations have a doc string, and every doc
string whose call does not fit the definition. It exits with 1 if there is
such a doc string, and 0 otherwise, whatever the coverage. With
`--output-dir` it writes nothing: it also compares the pages in the directory
with those it would write, and exits with 1 if one is out of date, missing or
not one of them, too.

A file that does not parse is an error, and `eu doc` exits with 1.

### Options

- `--format <md|json>` - Output format: `md` (Markdown, default) or `json` (JSON Schema)
- `--prelude` - Generate documentation for the built-in prelude
- `--check` - Report coverage, and signatures that differ from the definition,
  rather than generating docs
- `--output-dir <DIR>` - Write the prelude's reference pages to a directory,
  with `names.json`, a list of its names for tools such as editors (implies
  `--prelude`). With `--check`, compare them instead

## Language Server Protocol

The `lsp` subcommand starts an LSP server for use with editors that
support the Language Server Protocol (e.g., VS Code, Neovim):

<!-- notest: it runs until the editor stops it -->
```sh,notest
eu lsp
```

The LSP server provides:

- Syntax error diagnostics
- Formatting support (via `textDocument/formatting`)

Configure your editor to use `eu lsp` as the language server command
for `.eu` files. A VS Code extension is available in the `editors/vscode/`
directory of the repository.

`eu lsp` exits with:

- `0` - the client sent `shutdown` then `exit`, or closed stdin
- `1` - the client sent `exit` without a prior `shutdown`
- `2` - a server or transport error: the initialise handshake failed, or a
  reader or writer I/O thread failed (for example a malformed message on
  stdin, or the client closing its end of the server's output)

A failed send of diagnostics or a refresh request does not end the server
by itself: it logs the drop to stderr and carries on until the client ends
the session.

## Exit Codes

| Command | 0 | 1 | 2 |
|---------|---|---|---|
| `eu run` and a bare `eu file.eu` | the output was written | an input could not be read or parsed, evaluation or output failed, or `--strict` found a warning | the `--statistics-file` could not be written |
| `eu dump` | the dump was written; up to `demands`, eucalypt source that does not parse is dumped without the part that could not be parsed | an input could not be read or parsed, except as in the 0 column | |
| `eu list-targets` | the listing was written | an input could not be read or parsed | |
| `eu test` | every test passed or was skipped | a test failed, or a file does not parse, repeats a name or mixes anaphora | no tests were found, or a file could not be read or has another error |
| `eu check` | the files were checked | a file could not be checked, or `--strict` found a warning | |
| `eu fmt` | the files were formatted, or need no formatting | with `--check`, a file would be reformatted | a file could not be read, parsed or written |
| `eu doc` | the documentation was written | no file was named, a file does not parse, or `--check` found a signature that differs or a page out of date | a file could not be read |
| `eu error` | the code was explained | there is no such code | |
| `eu lsp` | see [Language Server Protocol](#language-server-protocol) | | |

A usage error, such as an option that does not exist, is 2 for every command.
A command whose output pipe is closed, as by `eu file.eu | head`, exits with 0,
except that `eu test` still exits with the result of its tests.

## Version Assertions

A source file can state the versions of `eu` it works with, as a semver
constraint under `requires:` in its unit metadata:

```eu
{ requires: ">=0.8" }
a: 1
```

If the running version of `eu` does not satisfy the constraint, loading the
file is an error, also when another file imports it. This is useful for library code that
depends on features introduced in a particular version.

The `eu` namespace also provides build metadata:

```eu
version: eu.build.version    # e.g., "0.3.0"
```

## Backward Compatibility

All existing command patterns continue to work unchanged:

```sh
eu file.eu                   # Still works (uses run subcommand)
eu -e "2 + 2"                # Still works (uses run subcommand)
eu -j file.eu                # Still works (JSON output)
eu -S -Q file.eu             # Still works (statistics, no prelude)
```
