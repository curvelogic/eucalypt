# IO and Shell Commands

<!-- description: The IO monad, `io.shell`/`io.exec`, `{ :io ... }` blocks, and the `--allow-io` safety gate -->

Eucalypt can run shell commands and other programs, pass data to them and
use what they print. It does so through the *IO monad*.

Eucalypt is a small, lazy, pure functional language for transforming and
templating semi-structured data, not a scripting language. Use IO to
arrange where the data comes from and where it goes, and leave larger
jobs to a script that calls `eu`.

The runtime performs IO operations strictly in sequence.

**All IO operations that run a command require the `--allow-io` / `-I`
flag.** `io.fail` performs nothing, so it stops with its message with or
without the flag. Nor does `io.env` need it: any `.eu` file, an imported one
included, can read the environment variables that `eu` was started with.

---

## The IO monad

An IO action, which may have side effects, is a value in eucalypt like any
other. Making one does nothing. The runtime performs it at the right time
and hands its result to the steps that follow, so that code without IO
stays pure.

An action runs a shell command or a program. Its input and output are not
streamed but held whole in memory, so this does not suit large data
pipelines.

The monad provides several ways to create IO actions, and
string them together. When you run a eucalypt program, if the value of
the named target (or `:main` target) is an IO action, that is run.

Just embedding an IO action in a data structure is not sufficient to
have it execute. It must either be the value of the top-level target
of a program, or invoked in some way by that action. Output leaves out a
field whose value is an action that nothing performed, with a warning that
names the field and shows where it is written:

```eu,warns,file=f.eu
version: 3
commit: io.shell("git rev-parse HEAD")
```

```yaml
version: 3
```

```text
warning: the IO action 'commit' was not performed, so the output leaves it out
  ┌─ f.eu:2:9
...
```

To use its result, bind it in an `:io` block, as below, and return a block that
holds it. Give a field that you mean to keep out of the output `:suppress`
metadata, and there is no warning.

The key monad functions `bind` and `return` are defined in the `io`
namespace, along with several traditional monad combinators. This
supports the use of `{ :io ... }` monadic blocks to combine several
monad actions into one. [Monads and the monad() Utility](monads.md) explains
eucalypt's monad machinery in more detail.

A simple IO action that doesn't perform any IO at all but represents a
constant value, can be created with `io.return`.  e.g.

```eu,io
` :main
greeting: io.return("hello")
```

```yaml
hello
```

To create more interesting IO actions, read on.

## Running a shell command

The simplest way to run a command is `io.shell`:

```eu,io
` :main
result: "echo hello" io.shell
```

This creates an IO action which runs the specified command via `sh -c`
and returns a block:

```yaml
stdout: "hello\n"
stderr: ""
exit-code: 0
```

To extract a specific field, either use generalised lookup syntax on
an `:io` monad block...

```eu,io
{ :io r: io.shell("echo hello") }.(r.stdout)
```

```yaml
"hello\n"
```

... or use `io.map` to apply a section within the IO monad chain.

```eu,io
` :main
greeting: "echo hello" io.shell io.map(.stdout)
```

```yaml
"hello\n"
```

---

## The { :io ... } monadic block

A block tagged `:io` desugars into nested `io.bind` calls. Each field
is a bind step; the name becomes available in all subsequent steps.
The `.()` expression after the closing brace is the return value.

```eu,io
{ :io
  r: io.shell("echo hello")
  _: io.check(r)
}.(r.stdout)
```

**Important:** unlike normal blocks, monadic blocks bind names
sequentially — each step can only refer to names from earlier steps,
not later ones. See [Monads and the monad() Utility](monads.md) for
full details on monadic block syntax, forms, and the sequential
binding constraint.

---

## Checking for errors

`io.check` inspects a command result. If the exit code is non-zero,
it fails the IO monad with the stderr message. Otherwise it returns
the result unchanged:

<!-- doctest file=file.txt
nothing of interest
-->
```eu,io,fails
{ :io
  r: io.shell("grep pattern file.txt")
  _: io.check(r)
}.(r.stdout)
```

If `grep` finds no matches (exit code 1), this produces an
`io.fail` error with whatever was on stderr, which for `grep` is nothing:

```text
error: io.fail:
...
```

---

## Exec: running a binary directly

`io.exec` runs a binary without going via the shell. The argument is a
list where the first element is the command and the rest are
arguments:

<!-- notest: its output depends on the repository it runs in -->
```eu,notest
{ :io
  r: io.exec(["git", "rev-parse", "HEAD"])
}.(r.stdout)
```

Each element must be a string, number, symbol, date-time, boolean or
`null`. A date-time is passed as `str.of` writes it, such as
`2024-03-15T14:30:00+00:00`. An
element of any other kind (a block, a list, a function) is an
`EU-EVAL-TYPE` error naming the argument, at the `io.exec` call. A
block or a function given as the command of `io.shell` is the same
error.

If the binary does not exist, `io.exec` returns a result block with
exit-code 127 and the OS error in stderr, rather than failing outright.

---

## Options: stdin, timeout

Both `io.shell-with` and `io.exec-with` accept an options block as
the first argument. This is merged into the spec block, overriding
defaults:

```eu,io
` :main
copy: "cat" io.shell-with{stdin: "hello world", timeout: 60} io.map(.stdout)
```

```yaml
hello world
```

Available options:

| Option | Default | Description |
|--------|---------|-------------|
| `stdin` | (none) | String to pipe to the command's standard input |
| `timeout` | 30 | Maximum seconds before the command is killed: a whole number |

The pipeline style reads naturally: the command string flows into
`shell-with` which receives the options.

A block, a list or a function given as `stdin` or `timeout` is an
`EU-EVAL-TYPE` error rather than being ignored. A `timeout` that is not a
whole number of seconds is an error too; a calculated one, such as `20 ÷ 2`,
is accepted.

The timeout counts from the start of the command, and includes the time it
takes to read its input. A command that passes it is killed before the error
is reported, so its later steps do not run; a process that it had started in
the background is not killed. A command need not read its `stdin`.

A command's standard output and standard error may each be as large as
[`--heap-limit-mib`](../reference/cli.md#heap-limit). One that writes more
is killed, and the run stops with an error.

---

## Combining IO actions

### Sequencing with bind

`io.bind` chains two actions. The continuation receives the result of
the first action:

```eu,io
say(r): io.shell("echo got: {r.stdout}")

` :main
reply: io.bind(io.shell("echo hello"), say) io.map(.stdout)
```

```yaml
"got: hello\n"
```

(Eucalypt has no anonymous-lambda syntax — `_(r): expr` is
declaration syntax, not a function value; the continuation must be a
named function or a partially-applied one.)

The `{ :io ... }` block is almost always preferable to explicit
`io.bind` calls.

### Mapping over a result

`io.map` applies a pure function to the result of an action without
needing a new IO step. The function can, of course, be a composition
of several functions:

<!-- notest: needs the network -->
```eu,notest
` :main
result: "curl https://example.com/test.json" io.shell io.map((.stdout) ; parse-as(:json))
```

### Failing explicitly

`io.fail` aborts the IO monad with an error message (a block or a
function as the message is an `EU-EVAL-TYPE` error):

```eu,io,fails
{ :io
  r: io.shell("echo no such luck >&2; exit 3")
  _: (r.exit-code = 0) then(io.return(r), io.fail("command failed: {r.stderr}"))
}.(r.stdout)
```

```text
error: io.fail: command failed: no such luck
...
```

This is what `io.check` does internally. In a pipeline, use `io.checked`,
which applies `io.check` to the result of the action before it:

```eu,io
` :main
greeting: "echo hello world" io.shell io.checked io.map(.stdout)
```

```yaml
"hello world\n"
```

---

## Extending the IO monad

You can derive additional combinators or extend with domain-specific
operations via catenation:

```eu,io
app-io: monad{bind: io.bind, return: io.return} {
  read-file(path): io.exec["cat", path]
  write-line(text): io.exec["echo", text]
}

app-io.write-line("hello") app-io.map(.stdout)  # => c"hello\n"
```

[Monads and the monad() Utility](monads.md#the-monad-utility) lists the
combinators that `monad` adds.

---

## Practical examples

### Git commit hash

<!-- notest: its output depends on the repository it runs in -->
```eu,notest
` :main
hash: "git rev-parse --short HEAD" io.shell io.checked io.map(.stdout)
```

### Run a command and parse the output as JSON

<!-- notest: needs the network -->
```eu,notest
` :main
data: "curl -s https://api.example.com/data"
  io.shell
  io.checked
  io.map((.stdout) ; parse-as(:json))
```

### Pipe data through a command

```eu,io
data: { name: "Alice", age: 30 }

` :main
text: { :io
  r: "grep name" io.shell-with({stdin: render-as(:json, data)})
}.(r.stdout)
```

```yaml
"  \"name\": \"Alice\",\n"
```

### Multiple commands in sequence

```eu,io
` :main
main: { :io
  a: io.shell("date +%s")
  b: io.shell("hostname")
}.(
  { timestamp: a.stdout 
    host: b.stdout }
)
```

or, equivalently:

```eu,io
` :main
main: io.sequence[io.shell("date +%s") io.map(.stdout),
                  io.shell("hostname") io.map(.stdout)]
  io.map(with-keys[:timestamp, :host])
```

---

## Testing IO code

Test targets that use IO should include `requires-io: true` in their
target metadata. The test runner (`eu test`) skips these tests
gracefully when `--allow-io` is not set, and runs the file's other targets.
In the metadata of the file itself, `requires-io: true` skips the whole file:

```eu,io,warns,file=hello.eu
` { target: :test requires-io: true }
test:
  { :io r: io.exec(["echo", "hello"]) }.(
    if(r.stdout str.matches?("hello.*"),
      { RESULT: :PASS },
      { RESULT: :FAIL }))
```

```console
$ eu test --allow-io hello.eu
hello...PASS
...
```

---

## Reference

The functions used most:

| Function | Description |
|----------|-------------|
| `io.return(a)` | Wrap a pure value in the IO monad |
| `io.bind(action, f)` | Sequence two IO actions |
| `io.map(f, action)` | Apply pure function `f` to the result of an IO action |
| `io.check(result)` | Fail if `exit-code` is non-zero; otherwise return result |
| `io.checked(action)` | Apply `io.check` to the result of an action |
| `io.fail(message)` | Stop with an error message |

For the full API table, see the
[IO prelude reference](../reference/prelude/io.md).

For the monadic programming model, `monad()` utility, and how to
build your own monads, see
[Monads and the monad() Utility](monads.md).
