# Change log

All notable changes to eucalypt are documented here.

## [Unreleased]

## [0.17.0] - 2027-01-01

Eucalypt 0.17.0 reads files and directories without running a command, takes values apart in declarations, and lets a test expect an error. The type checker checks every declaration of every file it is given, the bodies of functions without annotations and the operands of operators, so it finds many more mistakes before a program runs. A large number of wrong results are corrected, in merges and metadata, names and scopes, imports, numbers, dates and every output format, and much that was silently ignored is now an error or a warning. Read *Upgrade-visible changes* before upgrading: some programs give different output, and `--strict` checks that passed can fail.

### Upgrade-visible changes

Each of these can change, or fail, something that worked under 0.16.4.

- **A `timeout` for an IO command must be a whole number of seconds** (see *Fixed*): any other text, such as `1.5`, was ignored and 30 used; it is now an error. A calculated whole number, such as `20 ÷ 2`, is accepted.
- **A list given as the `stdin`, `timeout` or command of `io.shell-with` or `io.exec-with` is an `EU-EVAL-TYPE` error**, as a block or a function is: a list of one element was taken as that element.
- **A command's output counts against `--heap-limit-mib`** (see *Fixed*): a run that sets a limit and reads more than that from one command now stops with an error. The default limit is 32 GiB.
- **`graph.union-find`, `graph.topo-sort` and `graph.kruskal-edges` check the number of nodes** (see *Fixed*): it must be a whole number up to 16,777,216. A fraction was rounded down and a negative number taken as 0.
- **VS Code reads `eucalypt.euCommand` and `eucalypt.globalOptions` from user settings only** (see *Fixed*): values in a workspace's settings no longer apply.
- **Emacs asks before a file sets some options for itself** (see *Fixed*): `eucalypt-eu-file-opts` in a file's local variables is accepted unasked only with inputs and `-j`, `-x`, `-t`, `-e` or `-L`.
- **The language server does not fetch git imports** (see *Fixed*): for one that is not in the cache it shows a diagnostic, and the rest of the file is not type-checked until `eu check` or a run has fetched it.
- **`eu explain` does not evaluate its input** (see *Fixed*): it printed the result, as `eu run` does.
- **EDN output writes a symbol that cannot be a keyword as a string** (see *Fixed*): the key `hello world` was written `:hello world` and is now `"hello world"`. The key `xmlns:foo` changes in the same way: EDN allows it as a keyword, but eucalypt's own EDN import does not.
- **YAML aliases and the size of an input have limits** (see *Fixed*): a file's aliases and merges may stand for at most 1,000,000 values, and a file, standard input or a line of a stream may hold at most 1 GiB.
- **Some git imports are refused** (see *Fixed*): one with an `ext::` or `fd::` URL, or with a `commit` that begins with `-`, contains `:` or is `bare`. SHAs, tags and other branches work as before; one with a `/` in its name is still refused.
- **Numbered anaphora, format specs and `par-map` values have limits** (see *Fixed*): 254 for the number in `_N`, `•N` or `{N}`; 65,535 for a width or precision; and 10,000 levels of nesting (400 in the browser build) for a value given to or returned by a worker. Something larger that worked before now stops with an error.
- **`--heap-limit-mib` also holds inside a built-in function** (see *Fixed*): a program that passed the limit for a moment, because one call built a result larger than the limit, can now stop with `heap limit exceeded` even if it drops the result at once. A `par-map` stops at the limit itself; other functions stop once they take the heap to twice it.
- **A YAML file with several documents is an error** (see *Fixed*): the first was read and the rest dropped. This includes a file that ends in a lone `---`. `parse-as(:yaml)` and a line of a JSON Lines file follow the same rule.
- **EDN import keeps namespaces and every top-level form** (see *Fixed*): the key of `{:db/id 1}` is `db/id` and was `id`, and text with several forms is a list of them, where it was the first.
- **`parse-as(:edn)` gives an `#inst` in ISO 8601 form** (see *Fixed*): `2020-01-02T03:04:05+00:00`, where it was `2020-01-02 03:04:05 +00:00`.
- **`eu -Q run f.eu` runs `f.eu`** (see *Fixed*): a subcommand may follow options. A file with the name of a subcommand, after an option, must now be written `./run`.
- **JSON and EDN output keep the order of keys** (see *Fixed*): they were sorted.
- **`eu dump ast --embed`, and `--embed` on the `stg`, `runtime`, `demands` and `reflatten` phases, are usage errors** (see *Fixed*): the first printed the source, and the others ignored the option.
- **Date-times are written in ISO 8601 form** in JSON, YAML, HTML and text output, as `2024-03-15T14:30:00+01:00`, where they were `2024-03-15 14:30:00 +01:00`. YAML output is read back as a date-time.
- **A block among the contents of an HTML element is an error** (see *Fixed*): it was dropped.
- **`eu fmt` exits with 2 for an error, and `--write` needs a file** (see *Fixed*): a file that could not be read or parsed gave 1, as a file that `--check` would reformat does. `eu fmt --write` with standard input printed the result; it is now an error.
- **A name defined in two nested scopes can give a different, correct result** (see *Fixed*): code in the outer scope that used the outer definition was sometimes given the inner one.
- **A call with more than 255 arguments is an error** (see *Fixed*): it was left out of the output, or failed with an unrelated message.
- **`sort-nums`, `running-sum`, `running-max` and `running-min` keep integers as integers** (see *Fixed*): `[3, 1, 2] sort-nums` was `[1.0, 2.0, 3.0]` in JSON. A running sum that overflows is an error, where it gave 0.
- **`graph.topo-sort`, `graph.union-find`, `graph.kruskal-edges`, `arr.shape` and `arr.indices` give integers** (see *Fixed*): node numbers and sizes were floats, so `[0.0, 1.0]` in JSON.
- **`cal.zdt` with a named zone uses the offset at the time given** (see *Fixed*): it used the zone's offset on 1 January 2000, so summer times were an hour out. A time that the clocks skip is an error.
- **`transpose` of rows with different lengths is an error** (see *Fixed*) when the column where one ends is read: when the first row was the shortest, the rest of the others was dropped.
- **A datetime given to a command is written as output writes it**, as an argument, as `stdin` or as the message of `io.fail`: `2024-03-15T00:00:00+00:00`, where it was `2024-03-15 00:00:00 +00:00`.
- **`str.starts-with?` and `str.ends-with?` anchor the whole pattern** (see *Fixed*): `"xb" str.starts-with?("a|b")` was true.
- **`=` and `!=` compare sets and dicts by contents** (see *Fixed*): two built separately were never equal, and now are if they hold the same.
- **`floor`, `ceiling`, `⌊n⌋` and `⌈n⌉` give an integer** (see *Fixed*): `floor(2.7)` was `2.0` in JSON.
- **YAML and EDN output write a whole float with its decimal point** (see *Fixed*): `1.0`, where they wrote `1`, in lists too. JSON, TOML, text and eucalypt output already did.
- **A field that holds an IO action nobody performed, or an `!eu` value that is a function, gives a warning** (see *Fixed*) on standard error. The output and the exit code are as before.
- **A left shift that overflows is an error** (see *Fixed*): bits shifted past the 64th were lost, so `1 ≪ 63` was negative and `2 ≪ 63` was 0.
- **`str.format` and `"{x:%d}"` accept a stated set of formats, and nothing else** (see *Fixed*): the flags `#`, space and `'`, a length such as `%ld`, `%a`, text after the conversion (`%d items`), and a flag or precision with no meaning for the conversion (`%05s`, `%+x`) were ignored and are errors. So is a value that the conversion does not take: a fraction or a string given to `%d`, or a negative number to `%u`. Seconds from `cal.fields` can have a fraction: use `floor`.
- **Some formats give different text** (see *Fixed*): `5` with `%.2d` is `05` (was `5.00`), `65` with `%c` is `A` (was `65`), `3.14159` with `%.2s` is `3.` (was `3.14`), `true` with `%6s` is padded, and `%g` with a precision counts significant digits and can choose scientific notation.
- **An array has at most 32 dimensions** (see *Fixed*): one with more is an error when it is created.
- **Ten undocumented names in `arr` are gone**: `sum-raw`, `max-raw`, `min-raw`, `argmax-raw`, `argmin-raw`, `abs-raw`, `neg-raw`, `dot-raw`, `matmul-raw` and `close-raw`. Each was the same function as the name without `-raw` (`close?` for `close-raw`), so use that.
- **A `:` in a list is an error, except in a parameter** (see *Fixed*): `[1 : [2, 3]]` was read as `[1, [2, 3]]`.
- **A list left open at the end of the input is an error** (see *Fixed*): it was read as if it were closed.
- **An operator before its operand can follow any other operator** (see *Fixed*): `3 * ∸ 2` is `-6`, where it was an error or a different result.
- **`▶` and `∸` bind tightly** (see *Changed*): `∸ 2 + 3` is `1`, where it was `-5`, and `∸ 7 / 2` is `-4`, where it was `-3`. `▶ x + 1` prints `x`, where it printed `x + 1`: write `▶(x + 1)` for that.
- **`eu test` fails a target with no checks, and one that stops with an error** (see *Fixed*): the second passed if its `verify` function did not look at `exit`.
- **An import is looked for beside the importing file first** (see *Fixed*), then in the working directory, then in the `-L` directories. The working directory and `-L` came first. The directory of a file further up the chain of imports is no longer searched. The browser build follows the same order.
- **`import` is an import only in metadata** (see *Fixed*): the metadata of a file, a block or a declaration.
- **`eu -e` reads piped input when no input is named** (see *Fixed*). It therefore waits for standard input to end: a program that runs `eu -e` with standard input left open, or in a shell `while read` loop whose lines it would take, should redirect it from `/dev/null`.
- **Importing standard input or a pipe as a stream in two declarations is an error** (see *Fixed*): the first to be read got the lines and the other got none.
- **`-t` with `-e` is a usage error** (see *Fixed*).
- **A monadic bracket pair ends with the block, or the named import, that declares it** (see *Fixed*): one whose `bind` and `return` are names, as in `⟦{}⟧: { :monad bind: my-bind return: my-return }`, or that gives a `namespace:`, also worked after that block, and in `b.( … )` for a block or import `b` that has the pair. Such code now uses a pair of the same brackets from around it, so **its value can change with no error**, and it is an error where there is no such pair. A file's own `⟦x⟧: …` also stops it using an imported monadic pair of the same brackets.
- **The first file found is the one read** (see *Fixed*): one that is not UTF-8 text is an error, where the search went on to the next of that name.
- **`eu x.xml` and an import of `x.xml` read XML** (see *Fixed*): without `xml@` the file was read as eucalypt.
- **`:key =! value` adds a key that the state does not have** (see *Fixed*): it did nothing.
- **A merge keeps the metadata of both blocks** (see *Changed*): `left right` kept only the left's, and `left << right` and `merge(left, right)` only the right's. Where either block is a `:suppress` declaration, the result is now left out of the output, and where either has a YAML tag, the result is written with it. Declare the result with `{ export: :normal }` to show it. The exception is a right-hand block whose metadata is not a block, such as `{ :draft b: 2 }`: that metadata stands alone, so `base { :draft b: 2 }` is now written out, contents of a `:suppress` `base` included. `<<` combines the metadata of the values that both blocks have too: a field that is `:suppress` on the left stays hidden when the value that replaces it has a doc string.
- **Output heeds every layer of a value's metadata** (see *Fixed*): a `:suppress` value or a YAML tag beneath a doc string or other metadata was written out, or written with no tag. So a documented copy of a `:suppress` declaration (`` ` "Doc" copy: base ``) is now left out of the output, as one with no doc string was. Declare it with `{ export: :normal }`, or use `without-meta`, to show it. Metadata beneath the outermost layer is now evaluated when the layers over it have no `tag` or no `export`, so an error in it stops the run: `a: 1 // panic("x") // { b: 1 }` and `a: 1 // { export: "suppress" } // { b: 1 }`, whose `export` is not a symbol, were written out as `1`.
- **A name given twice in one place is an error** (see *Fixed*): a key repeated in one block or file (`{ a: 1 a: 2 }`) was a warning, with the first used; a repeated parameter (`f(x, x)`, in patterns too) and a repeated step of a monadic block (`{ :let a: 1 a: 2 }`) were accepted. Repeated `_` parameters and steps are still accepted.
- **The last of two values for one key wins** (see *Fixed*): `([[:a, 1], [:a, 2]] block).a` was 1, though the block was written out with 2. So reading any entry of a block made with `block` now calculates all of its keys: `[[:a, 1], [panic("x"), 2]] block` fails when `a` is read, and a key that depends on another entry of the same block is an infinite loop. Making the block still calculates nothing, and values are calculated only when they are used.
- **`block` turns a string key into a symbol** (see *Fixed*), and so do `kv-block`, `zip-kv`, `with-keys`, `map-keys`, `map-elements`, `tongue` and `group-by`, which are built on it. `keys` and `elements` of such a block now give `:a` where they gave `"a"`, so code that compares those keys with strings, such as `by-key(= "a")` or `dissoc(["a"])`, no longer matches: compare with symbols, or turn each key into a string with `str.of`. A string and a symbol with the same text are one key. EDN output writes such a key as a keyword where it can: `:Rome`, not `"Rome"`. Metadata on the string is not kept. Numbers and other keys stay as they are.
- **A block with its own `•` inside another with its own is an error** (see *Fixed*): the function it made depended on the order of the two. A `•` in the `.( … )` after a block counts as that block's own.
- **A `•` in a monadic block makes that block the function** (see *Added*): it made one of the plain block around it. So with `outer: { g: { :for x: • }.(x * 2) }`, write `outer.g([1, 2])` where it was `outer([1, 2]).g`. If the block around it has a `•` of its own as well, that is an error, as for two plain blocks.
- **A `•` in the body of a function with a pattern parameter belongs to the block or file around it** (see *Fixed*): `{ g([a, b]): a + • }` is a function of one number, where `g` gave one. At the top of a file nothing reports it: with `g([a, b]): [a, •]`, `g([1, 2])` is now `[1, null]`, as it already was with `g(p): [p head, •]`. Give `g` a second parameter instead.
- **A step of a monadic block with parameters is an error, and so is a `:monad` that names no monad** (see *Fixed*): `f(y): …` in the block, and `{ :monad bind: my.bind return: my.return }`.
- **An integer that does not fit in 64 bits is an error** (see *Fixed*), in source and in JSON, JSON Lines and YAML. It was rounded to a float: `99999999999999999999` became `1e+20`. Write it with a decimal point (`99999999999999999999.0`) to accept the rounding, or as a string to keep its digits. YAML output keeps the point of a float that large, so that it can be read back.
- **`eu check` checks every file it is given** (see *Fixed*): `eu check --strict *.eu` can fail on a mistake in a file other than the last, or in a declaration that nothing uses, that it passed over before.
- **`--strict` with `--suppress-type-warnings` fails when there are type warnings** (see *Fixed*): the second option turned the first off.
- **Some malformed YAML is refused, or read differently** (see *Changed*). Now errors: a list or block in brackets, inside a block, whose lines begin with tabs; a `#` directly after a `]`, `}` or closing quote; `x:` with its value at the margin of the next line; a `-` with no value in brackets, such as `[-]`; a tag whose handle is not declared, such as `!q!int`; a repeated `%YAML` or `%TAG` line; and a NUL character, which ended the text without a word. A tab after `- ` no longer makes a value a string: `-\t1` is the number 1.
- **YAML output has some tags in new places** (see *Fixed*): the contents of a tagged list or block in a list start on the line after the tag, and the tag of a set, a vec or an array is written.
- **YAML output quotes strings that read as dates or numbers** (see *Fixed*): `2024-03-15`, `0o17`, `0b11` and `1_000`, as values and as keys, were written bare.
- **`eu test` skips what has `requires-io: true` when it is run without `--allow-io`** (see *Fixed*): it was run.
- **The type checker finds more mistakes** (see *Fixed*), so `--strict` can fail on code that passed: a misspelt type name, a condition that is not a boolean, a wrong argument to `lookup`, a function annotated as something else, and a wrong call through a type alias.
- **A closed record type rejects extra fields in the type checker too** (see *Fixed*): `--strict` can fail on a value with a field that its annotation does not name. Add `..` to the type to allow more fields.
- **`T?` means null or `T`, and `T!` is new**: in an annotation, `T?` meant a `T` whose evaluation might fail, while `validate` and `as-spec` read it as null or `T`. It is now null or `T` everywhere, and `T!` is a `T` that may fail. Change `T?` to `T!` where the function can fail, as in `number → [a] → a!`. The prelude's `nth`, `lookup`, `lookup-in` and `parse-as` now have `T!` types. Warnings write `T | null` as `T?`, and `to-data` gives `[:t-partial, T]` for it and `[:t-fallible, T]` for `T!`.
- **The operands of the prelude's operators are type checked** (see *Fixed*): `--strict` can fail on `1 + "a"`, on an operand that may fail, such as `nth(0, xs) + 1`, and on the result of an operator that is used as another type.
- **What `first`, `second`, `key` and `value` give for a pair is type checked when they are given as functions** (see *Fixed*): `--strict` can fail on a mistake in one that it passed over before.
- **The bodies of functions without annotations are type checked** (see *Fixed*): `--strict` can fail on a mistake in one that it passed over before.
- **A dot on a value that is never a block, and lenses that do not fit, are type checked** (see *Fixed*): `--strict` can fail on `xs.first` for a list `xs`, or on composing two lenses with a `∘` where the focus of one is not a source for the next.
- **An open record type that does not end is an error**: `s"{a: number, .."` was accepted.
- **TOML output of anything but a block is an error** (see *Fixed*): a list or a number was written bare, with exit code 0. `render-as(:toml)` follows the same rule.
- **The keys of a TOML or EDN input or import with no name are names in scope** (see *Fixed*), as those of YAML and JSON are. One called `map`, for example, takes the place of the prelude's `map` in what reads it.
- **A second value after a number, `true`, `false` or `null` on a line of JSON Lines is an error** (see *Fixed*): `1 2` was read as the string `1 2`.
- **`eu` warns about mistakes in metadata and about an expression at the start of a file or block** (see *Fixed*): these passed in silence, so `eu check --strict` can fail on a file that it accepted.
- **`eu` warns when a function is compared with a value** (see *Added*): `r: count = 3` passed in silence, so `eu check --strict` can fail on a file that it accepted. The result is as before.
- **`eu` warns of a name that starts with `λ`** (see *Added*), so `eu check --strict` can fail on a file that it accepted. The result is as before.
- **`deprecated: false` means not deprecated** (see *Fixed*): it marked the declaration as deprecated.
- **An unknown `associates:` value is ignored, with a warning** (see *Fixed*): anything but `:left` was taken as `:right`.
- **`meta` does not show `associates:` and `verify:`** (see *Fixed*): `eu` uses them up when it reads the file, as it does `precedence:` and `target:`, which were hidden already. On a block they, and the other keys that `eu` reads only before a declaration, are your own, so `meta` now shows them there.
- **`random.int` refuses a bound that is not a whole number above 0 and below 2^64** (see *Fixed*): 0, a negative number and a fraction were taken as 1, so the result was always 0. `random.choice` of an empty list gives the same error.
- **`seq` and the functions that use it find an error in any built-in** (see *Fixed*): `seq(1 % 0, 5)` was 5, and is now the error that `seq(1 / 0, 5)` already was. The type predicates do too: `number?(1 % 0)` was true and `list?(1 % 0)` false, and both are errors.
- **`eu doc --check` fails when a doc string gives a call that differs from the definition** (see *Changed*): `` ` "`f(x)` - …" `` on `f(x, y)` now exits with 1. A file that does not parse is an error for `eu doc` in every mode; it documented what it could read.
- **`eu doc` lists declarations marked `:suppress`**, and `--check` counts them (see *Changed*).
- **The prelude's own helpers can no longer be called** (see *Changed*): names such as `__take` and `_block`, which were never documented, are now `:internal`.
- **`eu doc --prelude` and `--output-dir` do not take a file** (see *Changed*): one that was named was ignored, and is now a usage error.
- **A parameter pattern with a part that is no name, list or block pattern is an error** (see *Fixed*): `f([1], y)` and `g([])` were accepted, without that parameter.
- **The type name `Dict(T)` is gone**: write `block(T)`, its name since 0.16.0. `Dict` is now an unknown type like any other: an annotation that uses it still gives a warning. Until it is changed to `block(T)`, the values it describes are not checked as a block, and further type warnings can follow from it. A program may declare a type of its own called `Dict`.

### Changed

- **`▶` and `∸` bind tightly** — both had the default precedence, 50, so they took in any arithmetic after them, and `∸ 5 < 3` was an error. `▶` now has precedence 89, so only `↑`, `~`, lookups and calls bind more tightly: `▶ x + 1` traces `x`, and in `f ; ▶ g ; h` it traces `g`. `∸` has 82, between `^` and `*`: `∸ 2 + 3` is `1`, and `∸ 2 ^ 2` is still `-4`.
- **`eu doc` documents every declaration but `:internal` ones** — a declaration marked `:suppress`, every operator in the prelude among them, was left out of the pages and of the coverage that `--check` reports, which said 100%. A doc string that held `{` or `}` was dropped, and one that began with its own signature showed it twice.
- **The prelude reference shows the parameters of every function** — a function defined without them, or as an alias of a built-in, was listed by its bare name; the signature now comes from its doc string. `eu doc --check` compares each such signature with the definition, and 24 in the prelude are corrected.
- **One generated table of operator precedence** — the [Operator Precedence Table](docs/reference/prelude/operators.md) is made from the prelude, and the hand-written tables that disagreed with it and with each other now link to it. `eu doc --check --output-dir DIR` fails if a page in `DIR` is out of date.
- **The prelude's helpers, such as `__take` and `_block`, are `:internal`** — they were `:suppress`, so a program could call them.
- **`eu error` prints the code's section of the [Error Codes](docs/reference/error-codes.md) page**, whatever the case of the code, so `eu error eu-eval-type` works. Its text was a second, shorter copy. For an unknown code it says that most errors have none and lists those there are.
- **`docs/llms.txt` is generated with `llms-full.txt`**, from the contents page and a description in each page; it had left out 10 pages.
- **The debug variable `EU_PREDECODE` is gone** — `EU_PREDECODE=0` ran a program from the bytecode's bytes, an older path that gave the same results. It is deleted, and setting the variable does nothing.
- **The output formats, `eu dump` phases and `EU_…` debug variables are each listed in full in one place**, and the other pages link to it.
- **`eu doc --output-dir` writes only the prelude's pages**, and says so if a file is named with it or with `--prelude`; the file was ignored.
- **YAML and JSON are read by `granit-parser`** — it is maintained, and follows YAML 1.2 more closely than the library before it. More valid text is read: characters written as a pair of escapes, such as the emoji `"\ud83d\ude00"`; JSON that begins or ends with a tab, or has a space or a line break before a `:`; a line of only white space between entries; and a lone carriage return as a line break. Some malformed YAML that was accepted is an error (see *Upgrade-visible changes*), and some errors have new words or point at a better place: an unclosed `[` is reported where it opens.
- **A merge combines the metadata of both blocks** — `left right`, `left << right`, `merge(left, right)` and `deep-merge(left, right)` give the result all the metadata of both, key by key, and the right's wins, as its values do. When both blocks had metadata, `left right` kept only that of the left and the others only that of the right; when only the right had any, `left right` dropped it. Every layer counts: a doc string on a declaration no longer displaces a `//` on its value. Metadata that is not a block cannot be combined, so then the right's stands alone, or the left's if the right has none. `e //<< m` merges `m` into the metadata of `e`, so that metadata now has any metadata that `m` itself has, as with `e // m`. Combining evaluates the metadata, though not the values in it. So merging two blocks whose metadata refers back to themselves, such as `a: { x: 1 } // b` and `b: { y: 1 } // a`, never finishes. A loop that merges in a block with metadata written out at each step, such as `st ({ a: 1 } // { step: i })`, can use memory that grows, as it already could with `<<` and `merge`.

### Fixed

- **An operator may bind more tightly than a call** — with a precedence above 90, `f(2) ⊞ 3` and `f(2)‽` stopped with an internal panic, and `ns.k ⊞ 3` with an internal compiler error. They now work on the result of the call or lookup, as they do at any lower precedence.
- **Output heeds every layer of a value's metadata** — it read only the outermost, though `meta` combines them all. So a doc string on a declaration hid the YAML tag of its value (`` ` "Doc" z: { p: 1 } // { tag: "!T" } `` was written with no tag), and `{ p: 1 } // { export: :suppress }` was written out under a declaration with any metadata. The outermost layer that has a `tag`, or an `export`, now decides, as in `meta`.
- **`lookup-or` evaluates its default only when it is needed** — a recursive function that passed the default along evaluated it first, so a default that was an error, or did not end, stopped the run even when the block had the key.
- **A loop keeps only its last state** — when the state came from `%`, `&`, `str.of`, `not`, `=` or most other built-ins that give a number, string, symbol, date-time or boolean, every state kept the one before it: about 1 GB for a million steps. The same built-ins now run as soon as their value is needed, so `seq`, `foldl-strict`, `scanl` and `iterate` report an error in one, as their documentation says; it was passed over if nothing used the value.
- **A YAML tag is written on a calculated number** — on a sum it was dropped, and on the result of `%` and most other built-ins it stopped the run with an error: `(7 % 4) // { tag: "!foo" }` is `!foo 3`. One on a boolean or null is still dropped.
- **A YAML tag is written on a set, a vec or an array** — it was dropped. One that is not a tag in YAML, such as `important` for `!important`, still is, and so are a few unusual ones, such as `!caf%C3%A9`.
- **A tagged list or block in a list is written so that it can be read** — `[[1, 2] // { tag: "!T" }]` gave `- !T - 1`, which is an error to read, and the tag of a tagged block, as in `- !T a: 1`, was read as that of its first key. What has the tag now starts on the next line. The tag must be one in YAML, such as `!T`: any other text is still written as it is.
- **`render-as` works inside `dbg` and `par-map`** — both failed with an internal error when `render-as` ran while they forced a value.
- **Mistakes in metadata are reported** — `` ` :supress `` made a target called `supress`, and `precedence: :summ`, `trace: :srict` and `precedance: 60` did nothing, all in silence. `eu` now warns about a wrong value for a key that it reads, and about a key or symbol that is nearly one of its own. It says nothing about any other key of yours.
- **An expression before the declarations gives a warning** — it is the metadata of the file or block, and `eu` reads only a single block, a string or a symbol there. So `count = 3` alone in a file gave `{}`, as did `[1, 2] map(inc)`, and of two blocks side by side neither was read, imports and all.
- **A whole float keeps its type in YAML and EDN output** — it was written as `1`, which reads back as an integer, while other formats wrote `1.0`.
- **Output says when it leaves out an IO action** — a field such as `commit: io.shell("git rev-parse HEAD")` disappeared without a word unless something performed the action. A warning names the field and shows where it is written.
- **Output says when it leaves out an `!eu` value** — a YAML field whose `!eu` expression is a function, for example for want of an argument, disappeared in the same way. A function defined with `!eu::fn` is still left out silently.
- **`deprecated: false` is no longer taken as `deprecated: true`** — and `eu doc` marks a declaration that has only `replaced-by:` as deprecated, as `eu` does.
- **The editor writes metadata symbols out correctly** — *Promote metadata to block form* turned `` ` :internal `` into `target: :internal`, and *Add … metadata* turned most symbols into a `tag:`.
- **An import names the file beside the one that imports it** — with an `h.eu` in the working directory, `a/main.eu` was given that rather than `a/h.eu`, and two files in different directories that each imported `h.eu` were given the same one. Messages now give such a file's path, such as `a/h.eu`.
- **A key called `import` in data is data** — `rule: { import: "goods" }` tried to read a file called `goods`.
- **One file imported in two formats is read as each** — with `{ import: ["t=text@d.csv", "c=csv@d.csv"] }`, `c` was the text as well.
- **An input that cannot be read says why** — a file that was not text was passed over for another of the same name, or reported only as `could not read`.
- **A file imported for one declaration no longer hides it from others** — a declaration that imported a file failed with an unresolved variable if another declaration, or an import of an import, used that file as well. A name defined in the importing file could also replace the same name inside a file it imported.
- **A file imported as a stream in two declarations gives each all its rows** — they silently shared them. Standard input and pipes can be read only once, so importing one in two declarations is an error: import it once for the whole file.
- **Formats do what they say, or stop** — `%d` rounded integers above 2^53 and wrote a fraction as it was; `%u` wrote a minus sign; and flags, lengths and letters that did nothing were accepted in silence. Integers are now exact with every conversion, `%g` and `%c` work as the guide's new table states, and anything outside it is an error that says what the format needs.
- **A path may contain `=` and `@`** — either is part of the path after a `/`, so `./a=b.csv` names a file.
- **`.xml` files are read as XML.**
- **A chain of imports that share files loads each once** — a file reached by many routes was loaded again for each, which could take exponential time.
- **`eu -e` reads piped input**, as the documentation said: `echo '{"a": 1}' | eu -e a` was an unresolved variable. Empty input counts as none.
- **`-t` with `-e` is refused** — the expression was ignored.
- **One rule for repeated names** — a block made from a list with `block` could give one value for a key when it was looked up and another when written out. The last value now wins everywhere, as it does in a merge and in imported JSON, YAML and CSV. A repeat inside one literal, where one of the two could never be seen, is an error that shows both places.
- **A key made from a string can be looked up** — `([["a", 1]] block).a` was an error, as was a lookup of any key after it, and so was `items group-by(.type)` followed by `.fruit`. `update-value`, `alter-value`, `set-value` and `update-value-or` take a string key as the symbol too.
- **Nested `•` is an error** — `{ a: { y: • } b: • }` and `{ b: • a: { y: • } }` made different functions, neither what was written. The message suggests a named function.
- **A `•` in the body of a function with a pattern parameter belongs to the block around it** — in `{ g([a, b]): a + • }` it made `g` give a function, where in `{ g(p): p + • }` it makes the block one.
- **Mistakes in a monadic block are reported** — a step with parameters lost them, and `:monad` with dotted names for `bind` and `return` was ignored, so that the block was an ordinary one.
- **`eu check` shows where every error is** — for an error in how names or operators are used it gave the message alone, and nothing about the other files named. When one file has such an error, the errors in the others are shown too; type warnings about the files after the first wait until it is mended, as they can depend on it.
- **A parse error, a repeated name or mixed anaphora in one file does not stop `eu test`** — it ended the run, without saying which file. That file now fails, with the mistake shown, and the others are tested. A name that is not defined, or an import that is missing, still ends the run.
- **`eu check` checks every declaration in every file named** — `eu check a.eu b.eu` reported only what the last file used, and nothing in an imported file that its importer did not use. It now also fails, with or without `--strict`, when a file imported does not parse.
- **`--suppress-type-warnings` hides warnings, not the verdict** — with `--strict`, a file with type warnings was run. It is now refused, with the number of warnings hidden. A check that could not be made also fails under `--strict`.
- **Fewer false type warnings** — a type test inside a branch forgot what the tests around it had settled, as did each clause of a `cond` after the second; a file's own `head`, `drop`, `lookup` and such were given the types of the prelude's; and a list read from standard input was taken for a block. A type test also keeps the detail already known, so `[number]` stays so after `list?`.
- **A misspelt type name is reported** — `nubmer` or `Pointt` in an annotation, an alias or a contract was taken for a type variable, which matches anything. It is now a warning, `unknown type 'nubmer'`. A lowercase name of more than one letter is a type variable only where it is used twice or bound by `forall`.
- **A type alias does not switch checking off** — an annotation that used an alias defined by a `type-def:` or `result-def:` in the same block was not checked at its calls.
- **One rule for closed records** — `{ a: 1, b: 2 }` was accepted by the type checker where `{a: number}` was declared, and only an argument written as a block was checked. A field the type does not name is now reported in an annotation, in any argument and inside a list, as `validate` does with data.
- **`validate` checks a union with `ExecutionError`** — such a type accepted any value; the rest of the union is now checked.
- **The prelude's operators are type checked** — a wrong operand, as in `5 + "a"`, `xs map(+ "a")` or `true > false`, passed without a warning, and the result of an operator had no known type. Operators are now checked as functions are.
- **The bodies of functions without annotations are type checked** — `f(x): x + "a"` was passed over. Parameters are of unknown type, and calls to such a function are still not checked.
- **A `T!` passed to a type variable no longer warns** — `xs nth(0) identity` and `xs nth(1) //=> 2` were reported as `expected a, found number!`, though a type variable may stand for any type. The result is now a `T!` as well, so `xs nth(0) identity inc` still warns, at `inc`.
- **A list may be passed where a tuple is wanted** — `rows map(sort-nums) uncurry(f)`, for a list of lists `rows`, was reported as `expected ([a], [b]), found [[number]]`. The type of a list does not say how long it is, so it is now accepted in a call, as it was in an annotation, if its items suit. A list literal of the wrong length, an empty list and items of a wrong type still warn, but `dict.of[range(0, 4)]` no longer does until it is run.
- **A list is checked the same way in a call and an annotation** — whether it was accepted for a tuple or a prefix list such as `[symbol, block, string…]` depended on where it was written. Both now accept a list of unknown length if its items suit, so a plain list may be passed as a prefix list, and `[A, B…]` as a `NonEmpty`. Both warn of a length known to be wrong: `[]` or `[1] tail` annotated `(number, number)` passed without a warning. The tail of a list known to have one item now has the type of `[]`, `[never]`, not `[any]`, so it warns wherever `[]` does, even under a `nil?` test of the same expression (`if(xs tail nil?, 0, xs tail pair)`); an `if` or `then` that tests a name for it with `nil?`, `non-nil?` or `not` is followed, and `xs tail head` does not warn.
- **A type variable takes lists of different lengths** — `max-of([1, 2], [1, 2, 3])`, for a `max-of` of type `a → a → a`, was reported as `expected (number, number), found (number, number, number)`. The variable now stands for `[number, number, number…]`. One that a function argument must be given, as in `(a → b) → [a] → [b]`, does not widen from then on: `via(pair, [1, 2], [1, 2, 3])` still warns. Lists whose items are of the same types in other places, such as `[1, "a"]` and `["a", 1]`, share a variable too.
- **Types within nested list literals are found** — `[[true]] concat sum` passed without a warning. Nested strings and symbols, as in `[["a"]] concat sum`, are still not looked at, since they may be wanted as an `:asc | :desc`. A literal of more than 16 items keeps the types of the first 16, so its `head` has the type of its first item.
- **Types of library functions and operators that were too narrow** — `++`, `append` and `prepend` join lists of different types, and `‖`, `cons` and `snoc` add an item of another type; `=` and `≠` take values of any two types; the arithmetic operators and `arr.add`, `arr.sub`, `arr.mul` and `arr.div` take a scalar on either side; `∘` and `;` compose lenses and traversals; `//` and `with-meta` take a symbol or string as metadata; and `when` may change the type of its value. `t !! 1` and `filter(number?)` give the type of what they select, `<<` and `deep-merge` give `any`, and `n = null` and `n ✓` tell the branches of an `if` what `n null?` does.
- **A type alias means what it does where it is declared** — one of the same name in an inner or a later block took its place, in annotations and in an `s"…"` that the program uses, as did a name in the `types:` of another declaration. So `match?` could test a value against the wrong type.
- **`first`, `second`, `key` and `value` can be given as functions over pairs** — `ps sort-by(first, cmp)`, for `ps` a `[(string, number)]`, gave a false type warning, because the function was taken to need a list with items of one type. It is now known to give the item at its place, as in a call, and so is a composition such as `second ; f` and any function of yours defined in the same way. A mistake such as `ps map(first)` where a `[number]` is wanted, which passed, now warns.
- **More arguments are type checked** — the conditions of `if`, `then` and `cond`, both sides of `and` and `or`, the key and block of `lookup` and `lookup-in`, and references in an interpolated string.
- **A field read with a dot from a value that is never a block is reported** — `result.stdout`, for an IO action `result`, passed without a warning and failed when the program ran, though `lookup(:stdout)` did warn. The same goes for a number, a string, a list and the like, and for a function such as `number → number`. A value that may be a block, such as a `{a: number}?`, gives no warning, nor does a function whose type a block fits, such as `block → block`.
- **Lenses that do not fit are reported where they are composed** — a `Lens({a: number}, number)` and a `Lens([number], number)` passed without a warning in `∘` and `;`.
- **A function annotated with a type that is not a function's is reported** — `f(x)` with the type `number`, or with fewer parameters than it takes. So is an annotation in a plain string whose braces are an interpolation, which was ignored in silence.
- **`eu check` reports an error once** — a syntax error or a malformed annotation was printed twice.
- **A type warning names the fields of an inferred block** — `expected {.._r0, ..}` is now `expected {name: any, ..}`.
- **A name keeps the definition it was written against** — when a scope redefined a name from the scope around it, values in the outer scope could be given the inner definition: with `f(n): n * 10`, `{ a: f(1) b: a }.({ a: f(2) c: b }.[a, b, c])` gave `[10, 10, 10]` where it should give `[20, 10, 10]`.
- **`eu dump split` and `eu dump stg` give the same output from run to run** — bindings that depend on each other could change order.
- **Too many arguments is a clear error** — a call with more than 255 arguments could vanish from the output with exit code 0. That, a function of more than 255 parameters, and a partial application that supplies or leaves more than 16 arguments now stop with a message that states the limit and shows the place.
- **Sorted and running numbers are exact** — `sort-nums`, `running-sum`, `running-max` and `running-min` turned integers into floats, and rounded those above 2^53. The node numbers, sizes and indices that `graph` and `arr` functions return are integers too.
- **`%` of a large float is exact** — `(10.0 ^ 22) % 7` was 0 and is 4.
- **A date in a named zone has the right offset** — noon on 1 July 2024 in `Europe/London` is now `+01:00`. Of a time that happens twice when the clocks go back, the first is meant; give an offset such as `+0000` for the second. `cal.zdt` and `cal.datetime` also take fractions of a second, as `cal.fields` gives; those are now exact to the nanosecond, where they stopped at the millisecond. An offset with seconds, as some zones had before 1972, is rounded to the minute, which is all that ISO 8601 text can say.
- **`transpose([])` is `[]`** — it failed with `head of empty list`.
- **`str.starts-with?` and `str.ends-with?` with alternatives** — in a pattern such as `a|b`, only one alternative was tied to the start or the end.
- **Overflow and division by zero say so** — a float result too large, and zero to a negative power, were reported as mixing integers and floats.
- **`par-map` names what it cannot pass to a worker** — an array, vec, set or dict was `a opaque value`, and the message now lists what can be passed.
- **`io.exec` passes every argument** — a command list built with `++`, `map` and the like was read only as far as it had been evaluated, so `io.exec(["echo", "a"] ++ ["b"])` ran `echo a`, with no error. Empty arguments at the end of a list were dropped as well, and `stdin` with the text `null` was taken as no input.
- **An IO command that times out is killed** — it was left running, so steps after the timeout still happened. The time taken to write its `stdin` now counts too, a command that does not read its input no longer fails with `Broken pipe`, and one that writes a lot while it still has input to read no longer hangs. Output is limited to `--heap-limit-mib`; it was read without limit.
- **A long chain of `io.bind` is not a crash** — binds nested in the first argument, as built by a fold over a list, overflowed the native stack at some 100,000 steps.
- **Editors do not run what a file or folder chooses** — a file's local variables could give Emacs any `eu` option without a question, and a workspace's settings could give VS Code any command to run.
- **The language server keeps the prelude in the user's cache** — it wrote the copy that editors open to a fixed path in the shared temporary directory. It is now `~/.eu/cache/lsp/prelude.eu`. An indent width of more than 16 in a formatting request is taken as 16; a very large one used up memory.
- **XML that ends too soon is an error, and CDATA is read** — a document with an element left open, or with no element, never finished loading, in an import or `parse-as(:xml)`. The text of a CDATA section was dropped.
- **Two recursive type aliases of the same shape no longer crash `eu`** — with `A: "[A]"` and `B: "[B]"`, giving a value of one where the other is expected overflowed the stack. Aliases that double a type at each step, which used up memory, are now ignored past 100,000 parts with the warning `type too large`.
- **`par-map` within `par-map` runs in the same worker** — each level started more processes, so a function that used `par-map` on itself could start any number.
- **`graph` functions check the number of nodes** — a very large one stopped with an internal panic or used memory the heap limit does not count.
- **`meta` takes time in proportion to the layers of metadata** — it doubled with each layer.
- **An array of very many dimensions is refused at once** — `arr.zeros`, `arr.of`, `arr.reshape` and the other functions that create one accept at most 32. Rendering one with thousands used up memory before it failed.
- **Sets and dicts with the same contents are equal** — `=` asked whether they were the same object, so `([1, 2] set.of) = ([2, 1] set.of)` was false. The values of a dict are compared as `=` compares them. Two blocks are still equal only when their keys are in the same order.
- **`floor` and `ceiling` return integers** — as `round` and `trunc` do, when the result fits in 64 bits.
- **A mistake in a list is reported** — a list with no `]` before the end of the input was accepted, and the `:` of a `[head : tail]` pattern was ignored in a list that is not a pattern.
- **An operator before its operand can follow one that binds more tightly** — `3 * ∸ 2` and `1 + ▶y`, where `▶` is a prefix operator of low precedence, applied the first operator before its right operand was read.
- **A string, symbol or number that is not finished says so** — a string of one quote, or one that ends in an escaped quote, and `1.` were reported as something else or not at the right place.
- **`eu test` does not pass a target that checked nothing** — an empty target passed, and so did one that stopped with an error when its `verify` function was content with the rest of the evidence. A test that expects an error passes if its `verify` function checks `exit`.
- **`=!` with a symbol sets the key as `state.put` does** — in state code, `:total =! 7` was ignored when the state had no `total`.
- **A large integer does not lose digits** — one of more than 64 bits, written in source or imported, was silently rounded to a float. It is now an error that shows the place, as it was already in TOML and EDN.
- **A left shift does not lose bits** — `≪` and `bit.shl` stop with the overflow error that `*` gives.
- **Some syntax errors are errors, not panics** — a `'` at the very end of a file, a dot with nothing after a monadic block, and an input or import named `[` or `[é` stopped with an internal panic.
- **An environment variable or argument that is not Unicode is not a panic** — `eu` could not run at all with one set. What cannot be read is now shown as U+FFFD in `io.env`. A command-line argument that is not Unicode is now a usage error.
- **`eu fmt` never changes what a program means** — `--reformat` ran neighbouring operators together (`x ! - - y` became `x!--y`), dropped a shorthand name after a rename in a block pattern (`{k: kk, m}`) and moved a comment at the end of a line to the next declaration. Both modes now parse their result again and refuse it, with an error, if more than the layout would change. Parse errors are shown with their place in the source, and the default mode strips whitespace at the ends of lines, as it promised to.
- **Long lists of errors are cut short** — only the first 21 syntax errors and the first 20 contract violations are shown, with the number left out. Hundreds of syntax errors on one line took minutes to print.
- **Opening a file in an editor does not fetch its git imports** — the language server ran `git clone` for them, so opening a file was enough to contact any address in it. It now reads them from the cache only.
- **`eu explain` explains** — it evaluated its input, where the documentation says that it shows what would be executed.
- **Sorting a list that is already in order is not slow** — `qsort`, `sort-by`, `sort-strs`, `sort-keys` and the other sorts, all but `sort-nums`, slowed down so steeply on sorted input that a few thousand elements took minutes. Equal elements still keep their order.
- **A large JSON or YAML mapping is read in time proportional to its keys** — each key was compared with every one before it.
- **YAML aliases cannot use up memory** — aliases to lists of aliases multiply, so a file of 300 bytes could take gigabytes, in an import or `parse-as`, as YAML or JSON Lines. Past 1,000,000 values it is now an error.
- **An input that never ends is an error** — importing a device such as `/dev/zero`, or giving one to `eu check`, `eu fmt` or `eu doc`, read until memory ran out, whatever `--heap-limit-mib` said.
- **EDN output of a symbol with a space, bracket, quote or colon in it, or such as `3/4`, reads back as one value** — it was written as a keyword followed by whatever the rest made.
- **YAML output escapes control characters** — a string holding one, such as a bell or a NUL, was written with the character as it was, which YAML does not allow, so other tools refused the file. Unicode line breaks and byte-order marks, which some readers take as layout, are escaped too.
- **Type checking monadic blocks nested in each other's values does not double with each level** — 18 levels took over 20 seconds (`internal/reports/2026-12-26-inputs-out-of-proportion.md`).
- **Renaming in an editor no longer changes names that mean something else** — every place with the same text was changed, so renaming `x` also renamed a function's parameter `x` and the field in `o.x`, left `"{x}"` alone, and accepted `has space` as a new name. Now only the uses of the same declaration or parameter change. The rename is refused, with the reason, where the file does not show what a name refers to, as with `x` in `p.(x + 1)`, where the new name would change what some name refers to, and where it is not valid. So is that of a field that a type in the file names, and of `bind` and `return`, which make a monad. Renaming a type alias changes the text of its `type-def:`, not the name of the declaration that carries it.
- **Go-to-definition and references in an editor follow scopes** — from a parameter, go-to-definition went to a declaration of the same name elsewhere in the file, or nowhere, and references listed every place with the same text. Both now find what the name refers to, for parameters, names in patterns, fields of blocks that are written out, interpolations, named imports and type aliases.
- **An editor checks a file against its imports as they are on screen** — it read them from disk, so an unsaved change to an import went unseen, and saving the import did nothing. Files are now matched whatever way the import path is written, `../` included, and a file is checked again when an import that was missing or broken is put right.
- **An editor's changes land where they were made** — a change past the end of a line went into the next one, and an answer about an older version of a file could replace that about a newer one.
- **An internal error in the language server no longer ends the session** — the request that meets one gets an error, and the next is answered.
- **Names in TOML and EDN files can be used** — `eu config.toml -e database.port`, and an import of `config.toml` with no name, gave an unresolved variable.
- **TOML output is always TOML** — a list, a number or a string at the top was written as it is within a document. It is now an error that says a block is needed.
- **A TOML offset of less than an hour keeps its sign** — `-00:30` was read, and written, as `+00:30`.
- **TOML syntax errors point at the mistake** — the label was at the start of the file. TOML 1.1 is read, so an inline table may have line breaks and a time may leave out its seconds.
- **An error in fetching a git import shows no place** — it pointed at the first character of an unrelated file.
- **A line of JSON Lines holds one value** — a second one after a number, `true`, `false` or `null` was read as part of a string.
- **`eu check` takes `-L`**, as `eu run` and `eu test` do.
- **An editor does not show an error in an import at an unrelated place** — it was shown at the same line and column of the open file. It is now at the start of the file, and its message says where the mistake is.
- **Code actions keep the meaning of the file** — "Wrap as namespace" on a plain value threw it away (`x: 42` became `x: { 42 }`, which is empty) and left the uses of `x` as they were, "Wrap selection into namespace" put the namespace before parameters and fields that only shared a name, "Promote metadata" broke a string that contained a quotation mark, and "Convert to let-block" was offered where the names would change their meaning. An action is no longer offered where its effect cannot be told.
- **Editors stay responsive in a large file** — each request took time in the square of the file's length.
- **Large files compile in time that grows with their size** — a long chain of declarations, each using the one before, took time that grew with the square or the cube of its length, because three stages of the compiler compared every declaration with every other or went back over the whole program for each. A chain of 1,000 took about 12 s and takes about 0.1 s; one of 20,000 takes about 2 s (`internal/reports/2027-01-01-compile-time.md`). Blocks nested thousands deep are faster too, but still take time that grows with the square of the depth. What is compiled is unchanged.
- **Strings with unclosed interpolations do not slow the parser** — each one looked ahead through the rest of the file.
- **Git imports check what they pass to `git`** — a `git` URL or `commit` that began with `-` was read by the `git` command as an option, and a `commit` could name a file or branch in the cached clone. The URL and commit may now not begin with `-`, a commit may not name a place in the cache outside its own directory, and the path must stay within the repository. An `ext::` or `fd::` URL, which runs a command or reads a descriptor, is refused whatever git's own configuration says, and an HTTP or HTTPS clone that stalls for a minute is given up.
- **An anaphor numbered too high is an error, not a crash** — `_300000000` or `"{300000000}"` made a function of that many parameters, and `eu` ran out of memory. The highest number is now 254, the most parameters a function can have. A negative number, as in `"{-1}{2}"`, was an internal panic and is now an error too.
- **A long string or a large width in a format spec no longer panics** — `%s` of a string longer than 65,535 characters stopped with an internal panic, as did a width or precision above 65,535. The string is now written, and the width is an error.
- **A timestamp out of range is an error, not a panic** — a number of seconds too large for a date, in a conversion from an epoch time, stopped with an internal panic. It is now `bad timestamp`.
- **The heap limit holds within one built-in call** — nothing is collected while a built-in function runs, so one that builds a long list, such as `str.letters` of a long string or `arr.indices` of a large array, could take all the machine's memory whatever `--heap-limit-mib` said. A call that itself allocates more than the limit, and takes the heap to twice the limit, now stops with `heap limit exceeded`, as does one that asks for a single object larger than the limit. Garbage left by earlier calls, or by what a call evaluates, is now collected as soon as it presses on the limit rather than some steps later.
- **Nested brackets parse in linear time** — at each bracket such as `⟦` the parser read ahead to its close, to tell a block from an expression, so nested ones cost their depth times the length of the text: 9,000 around a 2 MB file took over half a minute. One pass over the text now settles them all.
- **`par-map` of a value nested too deeply is an error, not a crash** — copying the value to or from a worker overflowed the native stack. More than 10,000 levels of lists and blocks now stops with `the value is nested too deeply`, located at the call.
- **`par-map` no longer uses up a stream its function returns** — when a function gave back a stream (such as a `jsonl-stream` import) that it did not make itself, alone or inside a list or block, and the work was not shared among processes, a later reader of that stream found only its first element, or failed. The stream can now be read again.
- **`par-map` frees memory as it goes** — nothing it made was freed until it returned. A large one usually holds much less at its peak, but takes longer if it returns records: up to 27% in the slowest case measured (`internal/reports/2026-12-30-cx-par-map.md`). One whose results come to more than `--heap-limit-mib` stops at the limit rather than at twice it.
- **A failed run leaves the `-o` file alone** — `eu -o FILE` emptied the file before it compiled anything, so an error destroyed the last good output. The file is now written once the run has succeeded. A path that cannot be written is still found before the program runs, and the error names it.
- **`eu` no longer panics when it cannot write to standard error** — `eu -S f.eu 2>&1 | head -1`, or a full disk behind `2>`, ended with a Rust backtrace and exit 101. The run now keeps its own exit code.
- **A subcommand is recognised after options** — `eu -Q run f.eu` tried to read a file called `run`.
- **Imports no longer lose or misread data** — a YAML file with several documents gave only the first; EDN dropped keyword namespaces, so `{:x/a 1 :y/a 2}` had one key, and read only the first of several forms; YAML text such as `TRUEISH` was read as `false`, and `.nanometre` was an error.
- **A TOML time with no date, and an EDN `#inst`, can be used** — both were imported and then failed as a "bad datetime format".
- **A byte-order mark at the start of a file is ignored** — it became part of the first key of a YAML file, and made a `.eu` file unreadable.
- **Clearer errors in data** — an error in a JSON Lines file is shown where it is, not at line 1; YAML and JSON nested past the parser's 255 levels say so; an error in YAML after text that is not ASCII points at the right place; and `.inf` and `.nan` say that a number cannot be infinite or NaN.
- **The type checker sees standard input** — an input read from standard input was empty when the checker loaded it, so `eu edn@-` printed a spurious warning.
- **JSON and EDN output keep the order in which keys were written**, as YAML and TOML output do. `-x eu` writes a repeated key once, with its last value, as they do. Records read as a stream (`csv-stream@`, `jsonl-stream@`) keep theirs too.
- **HTML output keeps what follows a tag that has no attribute block** — `[:p, "text"]` rendered as `<p></p>`.
- **`-x eu` output can be read back** — keys and symbols such as `hello world` were written without quotes, braces in a string were not doubled, a string with a `"`, `\` or control character was not a c-string, numbers could have an exponent, and date-times were strings.
- **`eu dump cooked --embed` writes what `parse-embed: :CORE` reads**, as do the other core phases — it wrote a comment that held bare tags and numbered variables. `parse-embed` now also reads `true`, `false` and `null`, quoted names, strings with escapes and `c-type`, and it reports an error in the fallback of a `c-lookup`, which it ignored. The dump holds the prelude, so it runs by itself, and core that cannot be written (a stream import, or very deep nesting) is an error that says so.
- **`!eu::suppress` hides YAML mappings and lists**, not only single values.
- **A number literal is the nearest number that eucalypt can hold** — one with many digits could be one step away from it.
- **`requires-io: true` works** — `eu test` is documented to skip a target with it when `--allow-io` is not given, but ran the target. It is now read in the metadata of a target, which skips that target alone, and of a file, which skips the whole file.
- **`io.fail` gives its message without `--allow-io`** — it performs nothing, but was reported as an IO operation that is not permitted, and the message was lost. The message now shows where `io.fail` was called, too.
- **YAML output of a string such as `2024-03-15` or `0o17` reads back as a string** — it was written without quotes, so eucalypt and other readers took it for a date or a number.
- **EDN output of a float of 2^63 or more reads back** — a whole one was written as digits alone, which EDN import refuses as an integer that is too large. It is now written as `1e20`.
- **A wrong argument to a built-in function is an `EU-EVAL-TYPE` error that names both types** — a function given to a string function, a list given to `vec.len` and a string in the list given to `sort-nums` had no code, and a number given as a random number stream was `expected unknown, found unknown`. An index into a vec that is negative or a fraction is described as one into an array is.
- **`elements`, `keys`, `values` and the other functions that take a block apart give an `EU-EVAL-TYPE` error for anything else** — `42 keys` was `elements called on non-block`, with no code, and is now `type mismatch: expected block, found number 42`.
- **Type data where text is made is called type data** — the error for `s"number" str.of` said "a structured value (block or list)".
- **`random.int` does not take a wrong bound as 1** — 0, a negative number or a fraction gave 0 every time.
- **`eu -S` and `--statistics-file` report a run that fails**: the ticks, allocations and heap use of such a run were all given as 0. The timings now include the type check, and the final verification is called `verify`; it was called `eliminate`.
- **The browser build compiles a program as `eu` does**: it left out several steps. Some `:for`, `:let` and other monad blocks gave a wrong value or an error, a `main` target was ignored, a type string such as `s"Shape"` did not see the type it names, and `x: x` ran until it failed where `eu` reports it at once.
- **`eu dump ast` shows files in the order they are read**: with several files, the order was different on each run.
- **A parameter that cannot be read as a pattern is reported**: `f([1], y): y` and `g([]): 3` left the parameter out, so `f` took one argument and `g` none. Each is now an error at the part that gives no name.
- **A monadic bracket pair declared in one input can be used in the next**: `eu m.eu o.eu`, with `⟦{}⟧` declared in `m.eu`, failed with `block-style content inside non-monad bracket pair`, and so did `eu m.eu -e '⟦ … ⟧'`. Bracket pairs now follow the scope of other names: one can be used before its declaration, and in a declaration whose own metadata imports it; one that is a function, `⟦x⟧: …`, hides an imported monadic one; and one ends with the block, or the named import, that it is in, though what follows the block's dot, as in `{ … }.( … )`, can use it (eu-xind0.31).

### Documentation

- **The [stability policy](docs/reference/stability-policy.md) is in the published reference**: what will not change without warning, what may, and what a version number promises. It is brought up to date with the commands and formats that `eu` has now.
- **Reports, plans and specs are no longer under `docs/`**, so the website does not carry them. They are in `internal/` in the repository, and those for work that has shipped are only in its history.

### Added

- **Files and directories can be read without running a command** — `io.read-file(path)` gives the text of a file, `io.stat(path)` describes a file or directory (its path, name, type, size and time last modified), `io.ls(path)` and `io.walk(path)` describe everything in or below a directory, and `io.glob(pattern)` gives the paths that match a pattern. `io.walk` reads directories only as its list is used. All need `--allow-io`, as commands do.
- **Block anaphora in monadic blocks** — `{ :for x: • }.(x * 2)` is a function of a list, as `{ x: • }.(x * 2)` is of a number, and so for every monad, and for bracket blocks such as `⟦ x: • ⟧`.
- **`arr.in-bounds?(coords, a)` and `arr.get-or(coords, default, a)`**: test whether a coordinate list is inside an array, and read an element with a default to give when it is not. A list with the wrong number of coordinates is out of bounds, not an error.
- **Declarations that take a value apart** — `[a, b]: pair`, `[h : t]: list` and `{name age: years}: person` declare a name for each part, in a file, a block or a step of a monadic block, with the patterns that function parameters have. The value is evaluated once at most, and only when one of the names is used. The type checker gives each name its type, and metadata before the pattern goes to every name in it. `eu fmt`, the language server, and the VS Code, Emacs and tree-sitter modes read the new heads. See [Taking a Value Apart](docs/guide/blocks-and-declarations.md#taking-a-value-apart).
- **Sets and vecs hold booleans and `null`** — `[true, null, 1] vec.of` and `set.of` were errors. In a set's order, `null`, `false` and `true` come before numbers. Lists in a set may hold them too; dict keys may not.
- **`eu doc --prelude --output-dir` also writes `names.json`**, the names in the prelude. The highlighting of prelude names in VS Code, Emacs and tree-sitter is generated from it, and gains `pair-key-lt`, which was missed.
- **A datetime can be turned into text** — `t"2024-03-15" str.of`, and a datetime in an interpolated string or formatted with `%s`, were errors. Each now gives `2024-03-15T00:00:00+00:00`, the text that `cal.format` and output write.
- **`without-meta(e)`** — `e` with every layer of its metadata removed: doc string, `:suppress`, YAML tag and any other. `e // {}` only adds a layer, and leaves the rest for `meta`, a merge and output to find. It takes any value, and metadata on the values inside a block or list stays.
- **`e //=! "text"`** — a test can expect an error: it is `true` when evaluating `e` raises an error whose message contains the text (`""` accepts any error). Otherwise it fails as `//=` does. `eu test` needed a validator for this, and one target for each error.
- **Warnings for `=` written where `:` was meant** — `count = 3`, with the name of a function before `=` and a value that is no function after it, is always false and now gives a warning, which also catches `xs count = 3`, read as `xs (count = 3)`. The warning for `size = 3` at the start of a file or block now points at the `=` and says that nothing is declared. It recognises `f(x) = …` too, and a comparison that follows a doc string or a block of metadata.
- **A warning for names that start with `λ`** — 0.18 will reserve `λ` at the start of a name, for lambdas. Until then such a name works as before, with a warning to quote it (`'λ': 1`), or to rename it if it is called with arguments, which a quoted name cannot be. `fooλ`, `:λ` and strings are not affected. `-x eu` and `render-as(:eu)` quote a key that starts with `λ` (eu-3sks9).

### Security

- **Editors, git imports and YAML aliases**: see *Editors do not run what a file or folder chooses*, *Opening a file in an editor does not fetch its git imports*, *Git imports check what they pass to `git`* and *YAML aliases cannot use up memory* under *Fixed*. They matter to anyone who opens, or gives to `eu`, a file that they did not write.

### Known limits

- An expression nested thousands of levels deep is slow to compile: a sum of 9,000 terms takes about 10 seconds.
- A monadic bracket pair can be the wrong one in a few rare places, with no error. In a block that has metadata of its own, a pair with its `bind` and `return` written inline is not used after the block's dot. If a later input on the command line defines a function with the name of an earlier pair's `bind` or `return`, that function is used. An input that only uses a pair, when it is named twice, keeps the first meaning. A pair marked `export: :internal` can still be used by the next input. In `{ … }.{ … }.( … )`, the last part also gets the first block's pairs, which can make an error of an expression that should work.

## [0.16.4] - 2026-12-25

Eucalypt 0.16.4 is a patch release that clears a backlog of bugs and follow-ups; it adds no new functions or syntax. Input or output that is nested very deeply, or is very long, now gives a normal error or renders, where it crashed `eu`, and large blocks render in linear time. HTML output refuses names that could inject markup, and `parse-as(:jsonl)` reads its text as plain data. TOML output writes blocks in mixed lists, sets and dicts treat `1` and `1.0` the same in any order, and mistakes that were silently ignored (a duplicate key, a malformed `block` entry, a block pattern with a missing comma) are reported. `--error-format json` writes only JSON, `--heap-limit-mib` holds through IO, and `eu -c` works in released builds.

### Upgrade-visible changes

Each of these can change the output of, or fail, a program that ran under 0.16.3.

- **A set or dict that meets both `1` and `1.0` keeps the integer** (see *Fixed*): it kept the first one stored, or the left operand's in a union, so output that showed `1.0` for such an element or key now shows `1`. The difference shows in dict keys in every format, and in set elements in formats that write whole floats with `.0`, such as JSON and TOML, and in `str.of`; YAML output already wrote a whole float element as `1`.
- **`block` rejects a list entry that is not a `[key, value]` pair** (see *Fixed*): a program that passed `block` (or `__BLOCK`) a list entry of one, three or more elements now stops with an error, where the entry was silently dropped.
- **A block-pattern field must bind a name, list pattern or block pattern** (see *Fixed*): a function parameter such as `f{k: [a, b]  m}` (a missing comma) or `f{k: 3}`, which bound `k` to the field and ignored the rest, now stops with an error.
- **A key declared twice in one block warns** (see *Fixed*): the new warning can fail `eu check --strict` or a `--strict` run that passed before. Output does not change.
- **Annotations on your own operators, and aliases imported inside `types:`, are checked** (see *Fixed*): the new warnings can fail `eu check --strict` or a `--strict` run that passed before. `meta` of such an operator can now show its `type:`, `type-def:` or `result-def:`, as it does for a function; other output does not change.
- **`--heap-limit-mib` is checked when evaluation stops as well as while it runs** (see *Fixed*): a program whose heap passes the limit only in the collection made as evaluation (or an IO action) ends now stops with `heap limit exceeded`, as it would have had the collection come earlier.
- **HTML output refuses a tag or attribute name HTML cannot hold** (see *Fixed*): a program that rendered such a name, for example an attribute called `data id`, or had a list or block as a tag or an attribute's value, now stops with an error.
- **Nesting has limits** (see *Fixed*): an expression, a value written out, a data file or text given to `parse-as` may be at most 10,000 levels deep, and a type 1,000, or 2,000 once its aliases are expanded. Something deeper that ran before now stops with an error, or, for a `type:` annotation or an alias in `types:`, gives a warning and is ignored. The browser build's limits are lower: 500 for an expression, 50 for a type and 1,500 for rendered output.
- **`parse-as(:jsonl)` reads a value tagged `!eu` as text** (see *Fixed*): `!eu "[1, 2]"`, which became a list, is now the string `[1, 2]`, with no error.
- **`--error-format json` can write several JSON lines** (see *Fixed*): a run with type warnings writes one object for each before the error's, so a consumer that takes the first JSON object as the error should check `level`.

### Fixed

- **An expression nested too deeply is an error, not a crash** — a sum of 30,000 terms, or 30,000 nested brackets, calls or steps of a monadic block, overflowed the native stack and killed `eu` with a segmentation fault. An expression more than 10,000 levels deep, counting each operator of an unparenthesised chain as a level, now stops with `expression nested too deeply` at the place the limit is passed. The stack is four times larger, so that everything up to the limit fits.
- **TOML output writes a block in a mixed list as an inline table** — a list holding a block beside anything else, such as `[1, {b: 1}]` or `[[{b: 1}]]`, cannot be a `[[key]]` section. `eu -x toml` and `render-as(:toml)` either stopped with an internal panic or wrote text that is not TOML; they now write `a = [1, { b = 1 }]`. Lists of blocks only are still written as `[[key]]` sections.
- **HTML output refuses a tag or attribute name HTML cannot hold** — HTML can escape text and attribute values but not names, and `eu -x html` and `render-as(:html)` wrote any name as it was, so markup in a name taken from data became part of the page. A name that is empty or has white space, a control character, a quote, `<`, `>`, `/` or `=` in it is now an `EU-RENDER-SHAPE` error, as is a tag that does not start with a letter from a to z. So is a list or block as a tag, or as an attribute's name or value: it put what followed out of step, so that text could be written as a name.
- **`parse-as` with text nested too deeply is an error, not a crash** — YAML or EDN nested deeply enough overflowed the native stack and killed `eu`, a small YAML text with chained aliases among them. `parse-as` now has the limit of 10,000 levels that imported files have, in every format.
- **`parse-as(:jsonl)` reads its text as plain data** — as in the other formats, a value with a `!eu` tag is now the text after the tag. It was compiled as eucalypt, which could make it a list, block or constant, or stop with a compile error; calls and operators in it never ran.
- **An EDN character code cut short by a longer character is an error, not a crash** — importing EDN such as `\uaaaé`, or giving it to `parse-as(:edn)`, stopped with an internal panic. It is now `invalid edn`, with its position, as for any other wrong code.
- **EDN integers above the 64-bit signed range are read without an `N`** — importing EDN holding `9999999999999999999` stopped with `Invalid int`, though the number is in range and `9999999999999999999N` was read. Such an integer is now read exactly up to 18446744073709551615, and a larger one is rejected as with the suffix.
- **A lone `_` given as a set element gets the lone-anaphor note** — as in `xs map(set.add(_, s))`, where the error now explains that `_` is a function there, as it already did for a dict key.
- **Sets and dicts keep the integer form of `1` and `1.0`** — the two are one set element or dict key, but which form was kept depended on the order of insertion or the order of a union's operands, so the element of `[1.0, 1] set.of` was `1.0` and that of `[1, 1.0] set.of` was `1`. Where both forms meet the integer is now kept, whatever the order, in `set.of`, `set.add`, `set.union`, `set.intersect`, `dict.of`, `dict.assoc`, `dict.update` and `dict.merge-with` (and the `-strict` forms). Of two equal list keys, such as `[1, 2.0]` and `[1.0, 2]`, the one kept has the integer at the first place where their forms differ. A float that meets no equal integer stays a float.
- **Dict values that share a part no longer keep earlier dict versions alive** — a value stored in a dict is rebuilt over fresh frames so that it does not pin the frame it was built in. A value that reached one part twice (`[p, p]`, with `p` a let-bound list holding an unevaluated element) was refused, and stored as it was, so a dict threaded through a loop kept every earlier version and could exceed the heap limit. The part is now rebuilt once and shared by both places. A value that cannot be rebuilt is now refused before anything is copied, where parts of it were copied and then dropped on every store.
- **The tree-sitter grammar reads every operator the parser does** — the grammar had its own list of operator characters, so an operator using any other symbol, such as `⟐` or an emoji, was marked as an error in editors that use it, and `+#` was read as `+` and a comment. Both the grammar and its scanner now carry the parser's own classes, which a test keeps in step.
- **The tree-sitter grammar reads identifiers as the parser does, and names bracket delimiters** — identifiers in Chinese, Japanese and most other scripts now lex whole, and `x•y` is `x` then `•y`. In editors that use `highlights.scm`, and in the web build, brackets such as `⟦ ⟧` and `« »` now take the operator colour, and names inside them no longer take the brackets' colour. Emacs keeps its own bracket face.
- **The tree-sitter grammar rejects interpolations the parser rejects** — the grammar read any expression between an interpolation's braces, so `"{ a b }"`, `"{.x}"`, `"{x.}"` and `"{a, b}"`, all errors to `eu`, highlighted as valid code in editors that use it. It now accepts what `eu` does — an anaphor, or a name or number, or a dotted path of them, with an optional format spec — and marks the rest as an error. The Emacs mode still treats the inside of such braces as code.
- **Unit metadata can use the prelude in every check and build** — a file's opening metadata was merged outside the prelude's scope wherever the prelude is loaded from source, which `eu check` and the check made before evaluation always do. A file holding only a sum of more than 5,000 terms (its metadata) made `eu check` fail, and `eu` warn, that the expression was nested too deeply. With `EU_SOURCE_PRELUDE=1`, any metadata using an operator or prelude function was an "unresolved variable" error. Metadata can now also use the names of the inputs before the file, as its declarations can.
- **`resource:prelude` named among the inputs means the same in every build** — `eu b.yaml resource:prelude` renders `b.yaml` when the prelude is compiled in, but with `EU_SOURCE_PRELUDE=1` it rendered the prelude and failed. The prelude now only supplies names there too, to every input, wherever it is named.
- **Metadata on an operator you define reaches the type checker** — `type:` on an operator declaration was read by almost nothing, so an operator whose body did not match it, or a call with an operand of the wrong type, passed `eu check --strict`, and `result-def: true` on an operator gave no warning. Both are now checked as on a function. Calls to the prelude's operators are checked no more than before. A program that annotates its own operators may get new warnings, which fail under `--strict`.
- **Aliases imported inside `types:` are all registered** — with `types: { { import: "shared.eu" } Doc: "string" }`, an alias in `shared.eu` that no other entry of the block named was dropped, and so was every one if that file had a doc string. An annotation using it was then not checked. These may give new warnings too.
- **`block` reports a list entry that is not a `[key, value]` pair** — `block([[:x, :y, :extra]])` rendered `{}`, dropping the entry, though `.x` on the same block found `:y`; a one-element entry was dropped the same way. Such an entry, or an empty one, is now the error `invalid key-value element in block: a list entry must be a [key, value] pair`, located at the `block` call (or, where a later function such as `keys` is the first to read the block, at that call, as for other invalid entries). The entry's elements are not evaluated by the check, only the list's length.
- **A block-pattern field with a body that cannot bind is reported** — in a block pattern, a `field: pattern` declaration whose pattern was not a single name, list pattern or block pattern bound the field under its own name and ignored the body, so `f{k: [a, b]  m}`, with a comma missing, bound `k` and neither `a`, `b` nor `m`. Such a field is now the error `block pattern field 'k' does not bind a name, list or block pattern`, located at the body, with a note that a comma may be missing.
- **A key declared twice in one block warns** — `value: 8` followed by `value: 9` in the same block (or the same function or operator declared twice) silently kept the first definition and ignored the later one. It still does, but the later declaration now gets the warning `duplicate key 'value' in block` at its head, with a note giving the line and column of the first, from `eu check` and every run, as type warnings do, so `--strict` promotes it. A key overridden by block merge (`<<`) or repeated in a different block is not a duplicate, and a monadic block (`{ :let … }`, `{ :io … }`), where a later binding is a new step, is not checked. A duplicate in a library that several inputs import is reported once.
- **`type-str` and `from-data` keep the type they are given** — `type-str` left out brackets that change the meaning, so `s"m (b | a)" to-data from-data` was `m b | a`, a one-element tuple `(number,)` became `number`, and `Lens(a, b)`, `Traversal(a, b)` and `forall a b. …` stopped with an error. The type strings in warnings, and the type-data value of a type string, had the same fault for a function, union or `forall` followed by `?`: `(a → b)?` was shown, and then read, as `a → b?`.
- **The remainder of the least integer by `-1` is 0** — `-9223372036854775808 % -1` and `rem(-9223372036854775808, -1)` stopped with a numeric overflow, though the result is in range.
- **The heap limit holds through IO actions and large-object churn** — the collection made when evaluation stops, which an io-run program makes after every IO action, skipped the `--heap-limit-mib` checks, so it returned no free blocks to the system and the blocks held could grow past the limit unchecked. It now makes the same checks as a collection during evaluation. Dead large objects (big arrays and vectors) kept for reuse counted towards the limit but were never released to meet it, so a program churning large objects of changing sizes could stop with `heap limit exceeded` though releasing them would have kept it under; they are now released first.
- **`--collect-as` works in released builds** — `eu -c inputs *.eu`, with or without `--name-inputs`, always stopped with the internal panic `merging unknown unit` when the prelude was compiled in, as it is in a released `eu`. A `prelude:` selection in a collected file now also applies under `--no-prelude`, as it does without `--collect-as`.
- **`eu doc` follows namespaces consistently** — a top-level scoping block (`m: { helper: 1  result: helper }.result`) listed its helpers as documented members, as did a block looked up in one at any depth (`m: { helper: 1 }.{ r: helper }`); both are now documented without their contents. Single-file `eu doc` (Markdown, `--format json` and `--check`) skipped a top-level namespace marked `export: :suppress` while the `--output-dir` prelude pages published its members; both now document them (the marker keeps a block out of rendered output, not out of imports), and an `:internal` namespace is hidden from both. The `--output-dir` pages expanded only one namespace level; they now list members at every depth. `eu.prelude.version` is documented.
- **Rendering an element with many attributes is linear in their number** — HTML output copied an element's attributes rendered so far on every key and value, so one element with thousands of attributes took far longer than its size warranted. They are now moved rather than copied. Output is unchanged.
- **Rendering a large block is linear in its size** — JSON, YAML, TOML, EDN and eucalypt output copied a block's entries rendered so far, values included, on every key and value, so a 20,000-key block took about 25 s to render and a 100,000-key one over a minute. The entries are now moved rather than copied: the 20,000-key block renders in about 0.6 s (`internal/reports/2026-12-21-block-render-quadratic.md`). Output is unchanged.
- **Rendering a value nested too deeply is an error, not a crash** — `eu -x edn` overflowed the native stack on a list nested a million levels deep, `-x eu` ran out of memory at 200,000, and a block that contains itself, such as `main: { self: main }`, was followed without end. A value with more than 10,000 levels of lists and blocks now stops with `the value is nested too deeply`, in every output format but `text` and in `render-as`. Deeper values that `yaml`, `json`, `toml`, `edn` or `html` used to write are now refused too. This error, and the one for a block key a format cannot take, no longer point at an unrelated declaration when no target is selected.
- **A type nested too deeply is reported, not a crash** — a `type:` annotation or `s"…"` type string of 200,000 nested lists, brackets, function arrows, arguments or `?` marks overflowed the native stack and killed `eu`. A type more than 1,000 levels deep now gives the usual `invalid type annotation` diagnostic, with `type nested too deeply`: a warning for `type:` and for an alias in `types:`, which is then ignored, and an error for `s"…"`. A type may reach 2,000 levels once its aliases are expanded; past that it is refused in the same way.
- **Rendering a very long list or block as eucalypt no longer crashes** — `eu -x eu`, `render-as(:eu)`, `eu dump` and `eu fmt --reformat` laid their output out in a document nested one level per element, and freeing it overflowed the stack, so a list of about a million elements ended in a segmentation fault with no message. The nesting now grows with the logarithm of the length; output is unchanged.
- **A stack overflow prints crash diagnostics** — on Linux and macOS, `eu` writes a report to stderr when it dies of a segmentation fault, but after a stack overflow the report had no stack to run on, so `eu` ended with no message. It is now written, and names a stack overflow as the cause, in the language server too. A crash during evaluation also shows the state of the VM and the garbage collector, and the last collections, where the report always said there were none available.
- **`--error-format json` writes every diagnostic as a JSON line** — type warnings, syntax errors and other errors found before evaluation were still printed in the human-readable form, so stderr as a whole was not JSON. Each diagnostic is now one JSON object on its own line, with `level` `"warning"` or `"error"`: any warnings first, then the error that stopped the run.
- **A data file nested too deeply is an error, not a crash** — an imported EDN file nested a million lists deep overflowed the native stack and killed `eu`. A TOML, EDN, YAML or XML file nested past the 10,000 levels an expression may have is now refused as it is read, with the place in the file; for TOML and EDN the error used to point at the prelude. Monadic blocks inside each other that pass the limit together are also refused at once, where 5,000 binds in two blocks took most of a minute.
- **Deep nesting is an error in the browser too** — the WASM build runs on the host's stack, which is much smaller than the one `eu` gives itself, so source within `eu`'s limits, such as a sum of 1,500 terms, crashed the module (`memory access out of bounds` or `Maximum call stack size exceeded`), which could not be used again. The WASM build now has limits of its own, and past them gives the same `nested too deeply` errors as `eu`: 500 levels for an expression, 50 for a type, and 1,500 for rendered output. Some source between those limits and the crash, such as a sum of 600 terms, ran before and is now refused. The limit on expressions also covers supplied files, and data read with `parse-as`. Errors found before evaluation, such as these, now have a `location` in the result.

### Changed

- **VS Code extension: `semver` updated to 7.8.6.**

### Security

- **HTML names and `parse-as(:jsonl)`**: see *HTML output refuses a tag or attribute name HTML cannot hold* and *`parse-as(:jsonl)` reads its text as plain data* under *Fixed*. Both matter to a program that handles text it does not control.

### Known limits

- YAML whose aliases multiply can still use up memory, in an import or in `parse-as`, so do not give `eu` YAML from an untrusted source without limiting the memory of the process.
- The compile time and memory of an expression grow with the square of its nesting depth, so one near the 10,000-level limit is slow to compile, and blocks nested thousands of levels deep can use up memory.
- With several inputs, the type checker can miss a mistake in any but the last when nothing uses the declaration.

## [0.16.3] - 2026-12-15

This release continues the Advent of Code 2026 work. N-dimensional arrays gain construction, shape and maths functions (`arr.of`, `arr.put`, `arr.swap`, `arr.dim`, `arr.eye`, `arr.stack`, `arr.concat`, `arr.unstack`, `arr.sum`, `arr.argmax`, `arr.matmul`, `arr.close?` and more), a new and EXPERIMENTAL `linalg` namespace reduces matrices and solves linear systems, sets get `set.min`, `set.max`, `set.pop-min` and `set.pop-max`, and there are new `round` and `trunc` functions. `filter`, `concat`, `uniq` and `group-consecutive` run in constant stack, a lazily built list no longer keeps its walked part alive, and `--heap-limit-mib` is now a hard cap. `update-value` and its relatives are cheaper and merge rather than rebuild, `io.exec` and `io.shell` reject non-scalar arguments, and there are fixes to the inliner, the type checker, diagnostic locations and a parser crash.

### Upgrade-visible changes

Each of these can change the output of, or fail, a program that ran under 0.16.2.

- **Different results from bug fixes** (each under *Fixed*): a `/` or `quot` whose result is 2^63 now gives the float 2^63, not the integer 9223372036854775807; a section nested inside another section, as in `[1, (+ 1)] ‖` or `{a: (+ 1)} <<`, now gives a value where it gave a partial application; with the pre-compiled prelude (the default), `as-spec` and `to-data` of an inferred alias now use the prelude's field types, so a spec can reject data it used to accept; and a program the inliner miscompiled through a shadowed parameter now gives the right result.
- **`update-value`, `set-value` and `update-value-or` merge a single-key block for a symbol key** (see *Changed*), which can change their result. On a block that holds a key more than once, the result holds it once, at its first position, and `update-value` and `update-value-or` apply the function to the first value (the one `lookup` returns); before, every copy was kept and updated. The block's metadata is now kept, where before it was dropped. `update-value` now evaluates the key's current value to test whether the key is there, so `{ a: panic("x"), b: 1 } update-value(:a, const(0))` is now an error when used, as is an `update-value` whose block field refers to the result. A symbol key on a block that already holds a key that is not a symbol (a number, boolean or string key, as `block` and `kv-block` allow) is now an error: `type mismatch: expected symbol, found number` from `update-value`, and `bad block_pair passed to merge intrinsic: non-symbolic key` from `set-value` and `update-value-or`. A key that is not a symbol behaves as before. `update`, `merge-at` and `deep-merge-at`, and `alter` at every key of its path but the last, are built on these and change in the same ways: one copy of a repeated key, metadata kept, an error for a symbol key on a mixed-key block, and `update` evaluates the old value, so it too fails on a block whose field refers to the result. `alter-value`, and `alter` at the last key, still never evaluate the value they replace. A non-block argument now reports `type mismatch: expected block, found number`, at the same location, instead of `elements called on non-block`.
- **`io.exec` and `io.shell` reject a non-scalar value** (see *Fixed*): an `io.exec` argument, an io command, an `io.fail` message, or a `stdin` or `timeout` option that is a block, list or function is now an `EU-EVAL-TYPE` error naming the value, where it was silently dropped or misreported (a non-scalar `timeout` fell back to 30 s).
- **`--heap-limit-mib` is a hard cap** (see *Fixed*): a program that only just fitted a limit, or one that fragments its heap, may now stop with `heap limit exceeded` at the same setting and need a higher one. The error now reads `N MiB is needed after garbage collection`, where it said `remains in use`.
- **A non-finite array element is an error when read as a number** (see *Added*, array maths): reading an infinity or NaN through `arr.get`, `arr.to-list` or `arr.neighbours`, or rendering it as output, is now an error naming the function, where it read as 0.
- **`group-consecutive`, `group-consecutive-by` and `uniq` are lazier** (see *Fixed*): a group or element is produced without first comparing it with the next. An error from the key function inside `group-consecutive-by` no longer carries the `while evaluating (outermost first)` note; its primary label and `called from here` are unchanged.
- **More type warnings, which can fail `--strict`** — `result-def` registers and checks more aliases (see *Added*); `eu check` warns when a number, string, symbol, boolean, null or date-time is passed where an operator expects a function (see *Fixed*); and a user binding named `merge`, `not` or like a type predicate (`number?`, `null?`, …) no longer suppresses or inverts warnings, nor does a stale let shape hide one (see *Fixed*). Some false warnings are gone too.

### Added

- **Array construction and shape functions** — `arr.of(xss)` builds an array from nested lists of numbers, taking the shape from the nesting (a ragged input is an error naming the first list that differs), and `arr.to-nested(a)` gives the nested lists back. `arr.put(axis, idx, sub, a)` replaces a slice, the inverse of `arr.slice`, and `arr.swap(axis, i, j, a)` exchanges two slices; both build the result in one pass. `arr.dim(axis, a)` is the length along one axis, typed `number`, so it bounds a `range` without a type warning. `arr.eye(n)` is the identity matrix. `arr.stack(axis, arrays)` joins arrays of one shape along a new axis, `arr.concat(axis, arrays)` joins them along an existing one, and `arr.unstack(axis, a)` splits an array into its slices. A shape mismatch is an error naming the element's index and both shapes, and an empty list is an error.
- **Array maths: `arr.sum`, `arr.max`, `arr.min`, `arr.argmax`, `arr.argmin`, `arr.abs`, `arr.neg`, `arr.dot`, `arr.matmul` and `arr.close?`** — the reductions take an axis then an array and drop that axis, so a matrix gives a vector and a vector gives a number; `arr.argmax` and `arr.argmin` give the first index on a tie, and there are no whole-array forms. `arr.abs` and `arr.neg` work element-wise. `arr.dot(a, b)` multiplies two vectors to a number, and `arr.matmul(a, b)` multiplies a matrix by a matrix or a vector; inner dimensions that do not match are an error naming both shapes. A NaN along an axis propagates, and `arr.argmax`/`arr.argmin` give the first NaN's index; a reduction of a vector, or an `arr.dot`, whose number result is not finite (an infinity, a NaN or overflow) is an error naming the function, and so is reading a non-finite element as a number through `arr.get`, `arr.to-list` or `arr.neighbours`, or rendering it as output, where it used to read as 0. `arr.close?(tol, a, b)` is true when the shapes are equal and every element is within absolute `tol`, for testing floating-point results; as in numpy, equal infinities are close.
- **Linear algebra (EXPERIMENTAL): `linalg.rref`, `linalg.rref-tol` and `linalg.solve`** — a new `linalg` namespace, marked EXPERIMENTAL (names and results may change), written in eucalypt on the `arr` functions. `linalg.rref(a)` reduces a matrix to reduced row echelon form by Gauss-Jordan elimination with partial pivoting and gives `{ rref, pivots, rank }`: the pivots are 0-based column indices, each pivot column of `rref` is exactly a unit column, and the rows after `rank` are exactly zero. An entry counts as zero within 0.000000001 times the largest magnitude in the matrix; `linalg.rref-tol(tol, a)` sets an absolute tolerance instead. `linalg.solve(a, b)` gives `{ status, x, free }`: `status` is `:unique`, `:underdetermined` (then `free` lists the free variables and `x` is the solution with them 0) or `:inconsistent` (then `x` is `null`). Its pivots use a tolerance relative to the largest magnitude in `a` and its consistency check one relative to the largest in `a` and `b` together, so a large right-hand side such as `[1000000000000]` solves correctly. An infinite or NaN entry, or an elimination that overflows, is an error naming the function called. On a generated 834 × 943 system with redundant rows, the reduction takes about 8 s where a hand-written eucalypt Gauss-Jordan function takes about 57 s (measured-single; `internal/reports/2026-12-09-linalg-rref-performance.md`).
- **`set.min`, `set.max`, `set.pop-min` and `set.pop-max`** — the least or greatest element of a set, and `[elem, rest]` with `rest` the set without it, each in O(log n) and an error on an empty set, as `dict.min` and `dict.pop-min` are. A worklist kept as a set can take its next element with `pending set.pop-min` instead of `pending set.to-list head`, which walked and boxed the whole set at every step. On an 8,100-state grid search, `set.pop-min` took the walk from 1.58 s to 1.02 s (measured-single, `internal/reports/2026-12-09-set-pop-min-worklist.md`).
- **`result-def` infers more aliases, and `→ _` in its annotation infers the alias**: `` ` { result-def: "State"  type: s"vec → number → _" } `` types the parameters and registers `State` as the type inferred for the body, with each parameter at its annotated type, so the record the function builds need not be written out. `_` is allowed only as the final return type of a `result-def` binding's `type:`; elsewhere it is an error. Callers see the inferred return type (`vec → number → State`), so a caller misusing the result warns, wherever it is in the block; this can fail `--strict` on callers that passed before. A function carrying `result-def` with no `type:` keeps type `any` for its callers. `result-def` on a function annotated `→ any` now warns that it registers nothing, where it used to register `any` silently. Without a `type:` annotation, `result-def` now captures the function's inferred return type even when no parameter is used as a block, so `` ` { result-def: "State" } `` on `state(v, n): { kind: :state  size: n }` registers `State` and annotations using it are checked; the function's body is now type-checked, and an annotation through the alias warns on a mismatch, either of which can fail `--strict`. A body inferred as `any` registers nothing and warns, as a non-function binding always did, and the warning suggests a `type:` annotation.
- **`round` and `trunc`** — `round(x)` is the integer nearest to `x`, with a half rounded away from zero (as Rust's `f64::round` does, not to even): `round(2.5)` is 3 and `round(-2.5)` is -3. `trunc(x)` is the integer part of `x`, truncating towards zero: `trunc(-2.7)` is -2. An integer argument is returned unchanged; a result within the 64-bit signed integer range is an integer, and a float beyond that range, which is already whole, is returned as it is.

### Changed

- **Overriding a few fields of a block is cheaper** — when both blocks' entries are already evaluated, as they are for block literals and earlier merge results, `st { a: x }` now merges them natively instead of walking both blocks in interpreted code. Overriding one field of a four-field block took 3.9 times the steps of building it afresh and now takes 1.5 times (about 2 times in wall time; measured-single, `internal/reports/2026-12-09-merge-fast-path.md`). Results, key order, metadata, laziness and errors are unchanged.
- **`update-value`, `set-value` and `update-value-or` are cheaper** — each rebuilt every field of the block, through `map-kv` or a fold, to change one; for a symbol key each now merges a single-key block into it, as `b { k: v }` does. On a 4-field block, evaluation steps per loop step fall from 759 to 305 for `set-value`, from 791 to 472 for `update-value-or` and from 546 to 472 for `update-value` (measured-single; `internal/reports/2026-12-08-update-value-merge.md`). Most of what remains for `update-value` is the `lookup-or` that tests for the key. `update`, `merge-at`, `deep-merge-at` and `alter` (except at its last key) are built on them and gain the same. `alter-value`, which never needs the old value, keeps its pass over every field and stays lazy, and `alter` uses it for the last key of its path; a key that is not a symbol, and `group-by`, whose keys can be anything, keep the old pass too.
- **`set.union` of a small set into a large one is cheaper** — it rebuilt the paths through the large set to every element of the small one, even when they were all members already, so a loop of `big set.union(small)`, `big ∪ small` or `set.union(big, small)` did several times the garbage collection of the same loop of `set.add`. The parts of the larger set that gain nothing are now shared, whichever operand it is, so such a loop costs no more than the `set.add` loop. `dict.merge-with` shares the parts of the larger dict that the other does not touch in the same way. Results are unchanged (measured-single; `internal/reports/2026-12-08-set-union-sharing.md`).
- **An inlined argument used once inside a lambda is computed once** — when the compiler inlined a call whose argument was used once, but inside an inner lambda, it copied the argument into that lambda, so it was recomputed on every application. Such an argument is now bound once and shared, unless it is cheap to copy or is itself a lambda. Results are unchanged.

### Fixed

- **A block passed to a function checks against a closed record parameter when its field types are subtypes of the parameter's** — `g({ index: [1, 2] })` against `{ index: [number] } -> number`, or `m({ edge: :w })` against `{ edge: :n | :w } -> number`, warned `expected {index: [number]}, found {index: (number, number), ..}`, failing `--strict`, though a tuple is accepted as a list and a symbol as a union containing it at top level, and the same block checked against the same type as an annotated binding. A call argument now gets depth subtyping on record fields, through nested blocks, blocks in a list literal (`[{ edge: :w }]` against `[{ edge: :n | :w }]`) and catenation. A field of the wrong type, and a field the closed record lacks, still warn.
- **`filter`, `concat`, `group-consecutive` and `uniq` run in constant stack** — `filter` (and so `remove` and `find`) entered one more nested evaluation for each rejected element before it produced the next kept one, and `concat` (and so `mapcat` and `cross`) did the same for each empty sublist, so a long unbroken run of them grew the stack, and the heap, in proportion to the run: `range(0, 400000) filter(_ < 0) count` reached a stack depth of 400,012. `group-consecutive-by` (and so `group-consecutive` and `uniq`) recursed once per element of the list, so `range(0, 400000) uniq count` reached 2,400,005 and 51,234 heap blocks. All now skip by a direct loop and stay at a depth of under 30, in about 1,000 heap blocks, however long the list or run, and take fewer evaluation steps over such runs: up to 22% fewer for `uniq` and `group-consecutive`, and up to 7% fewer for `concat` (measured-single, release build; a `filter` that keeps every element takes up to 2.5% more, see `internal/reports/2026-12-14-filter-cell-frames.md`). For `filter`, `concat` and `uniq` the heap stays steady whether the result is counted, filtered again or walked by a strict recursive loop, with the pre-compiled or the source prelude (but see *Known limits* for `group-consecutive`). Results are unchanged. A kept element is still produced without testing later ones, and infinite lists still work with `take`; `group-consecutive` and `uniq` are now lazier, producing a group's first element without first comparing it with the next, and an error from the key function inside `group-consecutive-by` no longer carries the `while evaluating (outermost first)` note (see *Upgrade-visible changes*). This lifts a known limit listed in 0.16.1.
- **A stray colon or backtick after an empty declaration body is a parse error, not a crash** — `x: : 1`, `{ x: : 1 }`, `:` followed by a backtick, and `x:` followed directly by a backtick made the parser drop the first declaration and abort on an internal assertion, in `eu`, `eu check` and the language server. The first declaration is now kept with its empty body, and the stray part is reported as `malformed declaration head` (or the empty body as `empty expression where a value was expected`) at its source location. The label of a `malformed declaration head` error now covers only the malformed declaration, where it ran on over trailing blank lines and the head of the next declaration. `eu check` no longer adds `internal compiler error: variable 'x' references an eliminated binding` after the parse error for a declaration with an empty body (`x:`).
- **A lazily built list no longer keeps the part already walked alive while its rest is evaluated** — when a thunk is evaluated, the record that stores its value back held the whole frame the thunk was reached from, and through that frame's parent and its other slots, data the thunk no longer needed. A list built by a loop that keeps an element and then skips a long run, as `filter` does, so held every cell of the run until the run ended: `cons(0, range(1, 100000)) filter(= 0) count` peaked at about 1.7 times the heap of the same at 25,000, and a hand-written filter or de-duplicating loop at up to 4.9 times (measured-single; `internal/reports/2026-12-14-update-weak-slot.md`). The record now names only the slot it writes, and the garbage collector drops it when nothing else can read that slot, so such walks run in a steady heap. Results and laziness are unchanged.
- **`--heap-limit-mib` is a hard cap on the evaluator's memory** — the limit counted only the heap's blocks and let them reach half the limit again for fragmentation, so a deep recursion or a large live heap could take the process far past it, to an out-of-memory kill with no `heap limit exceeded` error: under a 64 MiB limit, a deep `foldr` reached 208 MiB resident. The limit now also counts the continuation stack, the garbage collector's working memory and a compacting collection's copy blocks, fragmentation must fit inside it, and on Unix heap blocks no longer carry the system allocator's alignment padding (about 25% more memory than the blocks). A run now stays at about the limit plus a baseline of a few tens of MiB, apart from memory outside the evaluator (data being imported, output being rendered); the same run peaks at 96 MiB (measured-single, Linux, debug build). A program that only just fitted a limit may now need a higher one, and the error's wording changes (see *Upgrade-visible changes*): its figure now includes the memory the next collection will need. This lifts a known limit listed in 0.16.1.
- **`eu test` verdicts no longer depend on the prelude under test** — `lib/test.eu` computed each target's verdict and the overall verdict with prelude functions such as `all` and `any`, so a fault in one of them (say, `all-true?` answering true on its false branch) made a failing target, and so the whole test run, report PASS. The verdict path now calls only intrinsics. Verdicts for a correct prelude are unchanged.
- **A section inside another section is its own function** — a parenthesised section such as `(+ 1)` inside the operand of an outer section, as in `[1, (+ 1)] ‖` or `{a: (+ 1)} <<`, became an extra parameter of the outer section, which then silently returned a partial application. Each section is now a closed function at its own parentheses, argument or declaration. For the same reason a section inside an explicit-anaphor lambda, as in `_ map(+ 1)`, or a `_` lambda inside a section, as in `filter(_ > 1, ys) ++`, was rejected as mixed anaphora and now compiles.
- **LSP keeps destructured parameters** — a function's list or block destructuring parameters (`[i, j]`, `[x : xs]`, `{x, y}`) were left out of the parameter list the language server records, so the parameter inlay hints after one were shifted by one position (`arr-update([i, j], f, a)` labelled its arguments `f:` then `a:`), hover and completion showed too few parameters and the arity was undercounted. Each parameter position is now recorded, a destructured one under its pattern, so hints line up with the arguments.
- **Inferred type aliases see prelude types at run time** — with the precompiled prelude (the default), an alias inferred by `type-def` or `result-def` without a concrete type recorded `any` for every field computed by a prelude function, so `s"L" as-spec` for `` ` { result-def: "L" } `` on `mk(n): { label: str.of(n) }` matched `{label: 3}`. Such fields now get the prelude's types, as they always did with the source prelude, and `as-spec` and `to-data` agree in both modes.
- **`set.size` is typed `set → number`** — its annotation said `array → number`, so a value the checker knew was a set, such as the `rest` of a `set.pop-min`, drew a spurious warning when passed to `set.size`, failing `--strict`.
- **Room for more than 256 intrinsics** — an intrinsic's index was stored in a single byte, so a catalogue of more than 256 intrinsics would have made every `eu` run panic, and some built-in wrappers would have called the wrong intrinsic. No released version has that many (there are about 240), so no release was affected; the intrinsics now in progress would have crossed the limit. The index is now two bytes everywhere it is stored, in the compiled code and in the precompiled prelude, whose format version moves to 14. A blob built before this change is detected as stale and not used: `eu` falls back to the source prelude, with a warning, until the blob is regenerated with `cargo xtask prelude-compile`. Behaviour is otherwise unchanged.
- **Integer division of the float 2^63** — `9223372036854775808.0 / 1`, `quot(9223372036854775808.0, 1)`, and any `/` or `quot` whose floored or truncated float result was 2^63, gave 9223372036854775807 (the 64-bit signed maximum), because converting 2^63 to a 64-bit integer saturated. Such a result is now the float 2^63, as every other result outside the 64-bit signed range already was.
- **The inliner no longer confuses a shadowed parameter** — inlining a function whose body held a nested function with a parameter of the same name as one of its own could substitute the nested argument for the outer parameter and give a wrong result (in the regression test, 200 instead of 107). The nested parameter is now renamed apart.
- **`io.exec` and `io.shell` report a non-scalar value** — `io.exec["echo", {a: 1}, "z"]` ran `echo z`, silently leaving the block out, and a non-scalar `io.shell` command was reported as `'cmd' field is required`. A non-scalar `io.exec` argument or command, `io.fail` message, or `stdin` or `timeout` option of `io.shell-with` and `io.exec-with` is now an `EU-EVAL-TYPE` error that names the value, such as `io.exec: argument 1 must be a string, number, symbol, boolean or null, found a block`, located at the io call. A non-scalar `timeout` used to fall back to 30 s, and a function `io.fail` message printed `io.fail: io.fail` (see *Upgrade-visible changes*).
- **Reading a field that `<<` combines in a loop is linear** — the lazy result of combining two values in a deep merge was not memoised, so each read of a field combined on every turn of a loop re-ran every earlier combination, at quadratic cost: 32.3 million evaluation steps at 2,000 turns, now 0.33 million, growing linearly (measured-single, release build).
- **A loop counter merged into loop state no longer keeps earlier states alive** — an evaluated number, string or symbol passed to a function was passed as a reference into the caller's frame, so a block built from a loop counter and merged into the loop's state kept every earlier version. Such arguments are now passed by value, so the loop runs in a steady heap of about 1,030 peak heap blocks however many steps it takes (measured-single; `internal/reports/2026-12-04-merge-retention.md`). This lifts the part of 0.16.2's known limit about a merged field computed by a call, such as `st { a: upd(i) }`.
- **`arr.mul(a, 2)` works** — a number literal passed to an array function whose argument type is not declared, such as `arr.mul(a, 2)` or `arr.mul(a, a arr.rank)`, reached it still boxed and failed with `expected a primitive value but found a structured value`, while `arr.mul(a, 0 + 2)` worked. Such an argument is now unboxed and forced as a declared number is.
- **Error labels point at the failing call** — a number-returning call that fails as an operand, as in `(xs nth(5)) + 1` or `2 * arr.get([5, 0], a)`, was labelled at the operator or an outer frame, and an intrinsic reached through a namespace (`arr.get`, `io.shell`) was labelled at the namespace name (`arr`, `io`). Both are now labelled at the call that failed, and many more errors get the same label with the source prelude as with the pre-compiled one. With the pre-compiled prelude, an error inside an inlined prelude function such as `when` was labelled at an unrelated user declaration once a program had about 167 declarations or more; it is now labelled at the call site at any size.
- **Calling a composed number names it** — calling a number built by composition, as `f(2)` does for `f: (+ 1) ; (-1)`, now reports `tried to call the number -1 as a function` with a label at the operand it came from, however far away the call is, and a parenthesised negative literal gets the hint that `(-1)` is the number -1 and the section is `(- 1)` or `(_ - 1)`. `eu check` now warns when a number, string, symbol, boolean, null or date-time is passed where an operator's type expects a function (see *Upgrade-visible changes* and *Known limits*).
- **Type checker false warnings and missed warnings** — a list literal of blocks, written directly or from `then` and `if` branches, no longer warns against a list-of-records annotation such as `[{r: number}]` or a `[Clause]` alias, as a lone block already did against `{r: number}`; a wrong field type in an element still warns. A lambda parameter no longer inherits the shape of an earlier block-local binding of the same name and stack position, which gave spurious warnings such as `expected string, found number` and could hide genuine ones. A user function named `merge` no longer gets spurious block requirements, and a user binding named `not` or like a type predicate (`number?`, `null?`, `non-nil?`, …) no longer narrows types, which hid genuine warnings; the prelude's own `merge`, predicates and `not` behave as before.
- **Lone-anaphor note for a dict key** — passing a lone `_` as a dict key, as in `ks map(dict.get-in-or(d, 0, _))`, now gets the note explaining that `_` is the whole argument and so the identity function, as it already did for other functions; before, the error said only that a function cannot be a key. The note names only the argument that was rejected as the key, never a `_` in another argument.

### Security

- **`serde_json` bumped to 1.0.157** for RUSTSEC-2026-0649, RUSTSEC-2026-0650 and RUSTSEC-2026-0659.
- **VS Code extension: `minimatch` bumped to 11.0.12** for CVE-2026-141514 (low severity); the extension depends on it directly.

### Known limits

- A merged field that refers to loop state and is written inline (`st { a: i }`, `st { a: st.a + 1 }`), or any field left as an unforced thunk, still captures its whole frame, so such a loop's heap still grows with its length. The call form is fixed (see *Fixed*).
- `eu check` checks an operator's arguments only for a value that can never be called passed where a function is expected; other mismatches at operator call sites are not yet reported (`docs/guide/type-checking.md`).
- A loop that walks past the groups of `group-consecutive` without forcing them still holds each group's run, since a group's lazy remainder refers to it.

## [0.16.2] - 2026-12-05

Eucalypt 0.16.2 is a point release for Advent of Code 2026: a memory fix for merges, set operators and logarithms, with the fixes merged since 0.16.1. Sets get the operators `∪`, `∩`, `∖`, `⊆` and `⊇` and a new `set.subset?`, and there are new `ln`, `log2`, `log10`, `log`, `exp`, `sqrt` and exact integer `ilog` functions. A block threaded through a loop of merges no longer keeps every earlier version alive when the merged fields don't refer to loop state, so a loop such as `st { a: 1 }` step after step now runs in a small, steady heap, native merges are cheaper, and `nub-by` is linear for number, string and symbol keys. `all` and `all-true?` stop at the first false item, and `any` and `any-true?` run in constant stack. A function passed to a built-in operation, which could crash `eu`, now gives a type error (and no longer crashes an IO operation), `eu test` rejects the statistics flags it used to ignore, and the Emacs mode gets type-arrow input.

### Upgrade-visible changes

Each of these can change the output of, or fail, a program that ran under 0.16.1.

- **`eu test` rejects `-S` and `--statistics-file`**: they were accepted and did nothing; an `eu test` invocation that passes either now fails with exit 2.
- **`all` and `all-true?` stop at the first false item**, so items after it are no longer forced: `[true, false, <error>] all-true?`, an error under 0.16.1, is now `false`, and `ℕ all(< 3)`, which ran forever, is now `false`.

### Added

- **Set operators `∪`, `∩`, `∖`, `⊆`, `⊇` and `set.subset?`** — `a ∪ b` is `set.union(a, b)` and `a ∖ b` is `a` minus `b` (`set.diff(b, a)`), both at precedence 75; `a ∩ b` is `set.intersect(a, b)` at 80, so `∩` binds tighter than `∪` as in mathematics; `a ⊆ b` and `a ⊇ b` test subset and superset at 50. All associate to the left. `∖` is U+2216 SET MINUS, not a backslash. The new `set.subset?(b, a)` is true when every element of `a` is in `b`, so `a set.subset?(b)` reads "`a` is a subset of `b`". The Emacs input method enters them as `\cup`, `\cap`, `\setminus`, `\subseteq` and `\supseteq`, with insert commands and menu keys, and the VS Code quick pick lists them.
- **Logarithms, `exp`, `sqrt` and `ilog`** — `ln(x)`, `log2(x)` and `log10(x)` (an error for `x <= 0`); `log(b, x)`, base first so `1000 log(10)` is 3 (an error for `b <= 0`, `b = 1` or `x <= 0`); `exp(x)` (a numeric-overflow error rather than infinity when the result is too large); `sqrt(x)` (an error for `x < 0`); and `ilog(b, n)`, the exact integer floor logarithm, the largest `k` with `b^k <= n`, by integer arithmetic only, for an integer `b >= 2` and an integer `n >= 1`. All but `ilog` return floats; each takes integer arguments, and an argument outside its domain is an error, never NaN or infinity. `ilog` uses exact big-integer arithmetic, so it accepts integers of any size and large whole floats. A zero result is `0.0`, never `-0.0` (`log(b, 1)`, `sqrt(-0.0)`).

### Changed

- **Block merges are cheaper** — the native merge keys its deduplication on interned symbols rather than on a string built for every key, so it no longer allocates per key. Key order, override and deduplication are unchanged, as are evaluation steps.

### Fixed

- **Merging blocks in a loop no longer keeps every earlier version alive, when the merged fields don't refer to loop state.** Each merge (`st { a: 1 }`, `merge`, and deep merge with `<<`, with or without metadata) built its result in a frame that still held both operands, so a block threaded through a loop of merges kept every earlier version reachable. Results are now built without the operands' frames. Live heap for 100,000 merges falls from 565 MiB to 15 MiB, the same as building the block fresh, at a cost of 3 evaluation steps per merge (measured-single; `internal/reports/2026-12-04-merge-retention.md`).
- **`nub-by` is linear for number, string and symbol keys** — it kept its seen keys and its result by appending to lists and scanned the seen keys on every element, so its cost grew with the square of the list's length (about 120,000 evaluation steps per element at 4,000 elements). Those keys now go in a set and the result is built in reverse, at a constant 311 steps per element (measured-single; `internal/reports/2026-12-04-nub-by-linear.md`). Results, order, equality, and what is evaluated and when are unchanged. Keys other than numbers, strings and symbols (lists, blocks, booleans, `null`, datetimes, …) are still compared one by one with `=`, so that only the parts of a key that `=` needed are evaluated.
- **`eu test` rejects `-S` and `--statistics-file`** instead of accepting them and reporting nothing: no statistics were printed and no file was written. Both are `eu run` flags, and every other subcommand already rejected them. An existing `eu test -S …` or `eu test --statistics-file …` invocation now fails with exit 2, naming the unexpected argument.
- **`all` and `all-true?` stop at the first false item**, as `any` already stopped at the first true one, so `ℕ all(< 3)` now returns `false` instead of running forever. Items after the deciding one are no longer forced: `[true, false, <error>] all-true?` was an error and is now `false`. `any-true?` and `any` also run in constant stack now; before, they grew the stack on a long all-false list.
- **A function passed to a built-in operation is reported as a function** — passing a function whose body is just a reference (`identity`, a lone `_`, `f(x): a`) to a built-in operation gave the internal error `bad index 0 into environment`, or crashed `eu` with a segmentation fault; it now gives the normal "found a function" type error, with the lone-anaphor note where it applies. `io.fail(f)`, `io.shell(f)` and `io.exec([f])` crashed the same way; they no longer crash, but still misreport the function (`io.fail: io.fail`, or `'cmd' field is required`) — see *Not in this release*.
- **A function whose body is a list or block is reported as a function** — passing `f(x): [x]` to `head` said `head requires a list, found [list]`, because the function was read as its body; it now says `found <function>`. Errors and test-expectation messages that show a function (`inc head`, a failed assertion on a function) now render it as `<function>` rather than `<unevaluated>`.
- **`dbg` and `▶` show boxed numbers and strings** — `s set.size dbg{}` printed `▶ <number>` (and a lazily built string `▶ <string>`) because the debug renderer did not force the value inside its box; `dbg`, `▶` and the `//=` / `//=>` failure messages now show the value.
- **Emacs mode** — `\->` types the type arrow `→` (also `eucalypt-insert-arrow`, `C-c C-u T`), including inside type-annotation strings, while a bare `->` stays the const operator; and a highlighting pattern that the installed tree-sitter grammar cannot compile is dropped with a warning to reinstall the grammar, instead of the mode losing all highlighting. The VS Code Unicode quick pick gains `→`, `∣` and `∤`.

### Known limits

- A merged field that refers to loop state, whether written inline (`st { a: i }`, `st { a: st.a + 1 }`) or computed by a call (`st { a: upd(i) }`), can still keep earlier versions of the block alive, so such a loop's heap still grows with its length.

### Not in this release

- Inferring a `result-def`'s type when it has no `type:`.
- Errors for a function or other non-scalar `io.exec` argument, `io.shell` command or `io.fail` message, which are still dropped or misreported.

## [0.16.1] - 2026-12-04

Eucalypt 0.16.1 is a point release for Advent of Code 2026, mostly about performance, with the fixes merged since 0.16.0. Lists built with `append`, `concat`, `mapcat`, `cross`, `combinations`, `map` and `filter` are now walked in constant heap, so pipelines such as `combinations(2) filter(…) count`, which could exhaust memory under 0.16.0, now finish in a small, steady heap. `count` and variable reads are cheaper, and there are two new `dict` helpers and a native `dict.merge-with-strict`. Block patterns, the type checker's monad checks, `eu test`, the release tarballs and the editor grammars get fixes.

### Upgrade-visible changes

Each of these can change the output of, or fail, a program that ran under 0.16.0.

- **`dict.merge-with-strict` evaluates `a` even when `b` is empty**, so merging a non-dict `a` with an empty `b`, which returned `a` unchanged before, is now a type error (as it is for `dict.merge-with`).
- **`--statistics-file` failures are errors**: a statistics file that cannot be written now exits 2 instead of warning and exiting 0.
- **Stray content in a block pattern is an error**: `f{k: kk, 3}`, `f{3, k: kk}` and `f{k: kk, g(x): x}` ran under 0.16.0, ignoring the stray content, and now fail with "unexpected content in block pattern".
- **A block pattern as a bracket-pair parameter is an error**: `⟦{x}⟧: …` ran under 0.16.0 and silently ignored `x`; it is now a located error that points to the list form `⟦ [{x}] ⟧`.
- **Monad combinator misuse warns again**: the type checker warns on misused derived combinators such as `io.map(inc, 41)`, so a program with such a misuse now fails `--strict` and `eu check --strict`.

### Added

- **`dict.get-in(d, k)` and `dict.get-in-or(d, z, k)`** — `dict.get` and `dict.get-or` with the dict first (and, for `get-in-or`, the default next), so a list of keys maps through a dict: `ks map(dict.get-in(d))`, or `ks map(dict.get-in-or(d, 0))` with a default.

### Changed

- **`count` is cheaper per element** — it now runs as a direct strict loop instead of applying a lambda to every element through `foldl-strict`. Results, laziness in elements and errors are unchanged. `ℕ take(n) count` and `range(0, n) count` take about 10% fewer evaluation steps (120 rather than 134 ticks per element with the pre-compiled prelude) and `filter(…) count` about 8% fewer (170 rather than 184) (measured-single, n = 100,000).

- **`dict.merge-with-strict` is native** — same name and results, and the same evaluation order (`b`, then `a`, then the combined values in `b`'s key order), now the `DICT.MERGE_WITH_STRICT` intrinsic rather than a prelude fold. One edge case changes: `a` is now evaluated even when `b` is empty, so a non-dict `a` merged with an empty `b`, returned unchanged before, is now a type error, as it is for `dict.merge-with`. It runs in constant stack however large `b` is, and on the counting benchmark takes about half the time of the fold, level with the lazy `dict.merge-with` (measured-single, `internal/reports/2026-11-18-native-merge-with-strict.md`).
- **Variable reads no longer build a discarded error value.** The bytecode engine's variable lookups constructed an out-of-range error eagerly on every successful read; they now build it only on failure. Results and error messages are unchanged. Instruction counts on two lookup-heavy benches, including prelude compilation, fall by about 0.7–0.9 % (measured-single, callgrind, reproduced independently; wall-time change within noise; `internal/reports/2026-12-03-resolve-ref-lazy-errors.md`).

### Fixed

- **`--statistics-file` failures are errors** — when the statistics file cannot be written (for example, its directory does not exist), `eu` now reports an error naming the path and exits 2, instead of printing a warning and exiting 0. A run that has already failed keeps its own exit code.

- **Lists built with `append`, `concat`, `mapcat`, `cross`, `combinations` or `map` no longer keep their consumed prefix alive while they are walked**, so they are walked in constant heap. Results, laziness and errors are unchanged. On 500,000-element lists, peak heap falls from 16k–108k blocks to about 1,100–1,300, and `combinations(2)` takes 8.4 s rather than 26.1 s (measured-single; `internal/reports/2026-12-03-append-retention.md`).

- **A filtered list (`… filter(p?)`, and so `remove`) no longer keeps its input's consumed prefix alive**, so it is walked in constant heap as long as the predicate keeps an element every so often (a long unbroken run of rejected elements still needs stack in proportion to the run). Results, laziness and errors are unchanged. `range(0, 1000) combinations(2) filter(…) count` peaks at about 1,200 heap blocks rather than 85,000 and takes 9.6 s rather than 26.4 s (measured-single, against the `append` fix above; `internal/reports/2026-12-03-append-retention.md`).

- **Shorthand fields after a renamed or nested field bind** — in `g{k: kk, m}: m` and `g({k: kk, m}): m`, `m` was silently dropped, so every use failed as an unresolved variable; it now binds.
- **Bracket-pair parameters** — `⟦{m}⟧: m` and similar gave a confusing "unresolved variable"; they now give a located error naming the `⟦ [{m}] ⟧` form.
- **Type checking of monads** — a monad's type constructor is now taken from its `monad:` metadata, so misuse of derived combinators (`io.map(inc, 41)`, `random.map(inc, 41)`, `random.join("s")`) warns again, and monadic blocks such as `{ :let x: 1 }.{ a: x }.(a)` no longer give false warnings.
- **`eu test`** — a file reached through a symlink runs once; a file named in two formats runs once per format; a relative `-o` is reported as an absolute path.
- **Release tarballs** — the `eu` binary in the Linux and macOS tarballs now has its executable bit set; it shipped as mode 0644 in 0.16.0.
- **Editor grammars** — the tree-sitter grammar (used by Emacs and the playground) parses and highlights block patterns in bracket-pair heads (`⟦ [{m}] ⟧: m`) and quoted names in parameter patterns (`f('q'):`, `f({'x'}):`); its prelude names are now generated from the prelude, so none are missing; and namespace members such as `dict.to-list` are highlighted in both grammars.

### Security

- **`url` bumped to 2.5.9 for RUSTSEC-2026-0592**: fixes a stack overflow in `Url::origin()` on nested `blob:` URLs.

### Known limits

- A long unbroken run of elements rejected by `filter` still grows the stack in proportion to the run.
- `--heap-limit-mib` does not bound every allocation, so a run can exceed it and be killed by the operating system rather than stopping with a heap-exhausted error.

## [0.16.0] - 2026-11-18

Eucalypt 0.16, inspired by the approaching Advent of Code 2026,
consists of several changes aimed to improve the performance of the
runtime for the example solutions already provided for Advent of Code
2025.In particular it adds: a persistent ordered `dict` that doubles
as a priority queue, sets rebuilt on it, loops and folds that run in
constant stack, a garbage collector that runs on allocation volume
with all collection storage in the GC heap, new number and string
helpers, a profiler, sharper diagnostics, and consolidated editor
highlighting. Several changes and fixes alter what an existing program
does; they are listed first, under *Upgrade-visible changes*, and
described in full under Changed and Fixed.

This release is also co-ordinated with the release of a new language
homepage, currently at https://eucalypt.curvelogic.info which
consolidates the web playground and documentation.

### Upgrade-visible changes

Each of these can change the output of, or fail, a program that ran under 0.15.

- **New errors:** leftover tokens or stray dots in a string interpolation (`"{ a b }"`, `"{.x}"`); a missing import or `prelude:` path, which no longer falls back silently to a shipped library of the same name; integer `^` past the 64-bit range; a non-integer count, index or dimension in list, vec and array functions; negative vec indices; a `window` size or step that is not positive; `update-nth` past the end; type data as a set or vec element; a heap that stays over `--heap-limit-mib`.
- **Different results:** integers and floats compare exactly; `as-spec` of a literal type matches only that value; `number?` and `string?` are true for computed values; `drop` past the end gives `[]`; negative counts to `take`, `drop` and `split-at` no longer hang; `rotate` wraps; `"07" num` and YAML `07` read as 7; integer arithmetic above the i64 maximum stays exact; EDN `N` integers import; sets order symbols by name and render integers as integers.
- **Stricter evaluation:** `reduce`, `iterate`, `scanl`, `sum`, `product`, `count`, `max-of` and `min-of` evaluate every step, so an error in a step they used to skip is now raised.
- **Tools:** `eu test` tests every file it is given and fails a target with checks that never runs; `str.fmt`, `Dict(T)` and some prelude signatures now typed more precisely give type warnings, which fail `--strict`; `eu fmt --reformat` lays out nested blocks differently; tree-sitter and LSP highlighting change; the Emacs input method needs a leading backslash for sequences that are also code (`∉` is now `\!in`) and no longer translates inside strings and comments.
- **Browser (WASM):** an `import:` key in any block is an import, as in the CLI, and error locations gain a `file` field.

### Added

- **A persistent ordered `dict`** — `dict.of[[k, v], ...]` builds a balanced-tree dictionary with logarithmic lookup and update and key-ordered traversal; `dict.min`, `dict.max`, `dict.pop-min`, `dict.pop-max` and `dict.range` make it a priority queue. Values stay lazy, so a memo table may refer to itself. See `docs/guide/dicts.md`.
- **A profiler** — `eu run --profile` attributes ticks and allocations to source locations and prints the costliest when the run ends; `--profile-top N` sets the row count and `--profile-folded FILE` writes flame-graph stacks.
- **Prelude helpers** — `gcd`, `lcm`, `frequencies`, `enumerate`, `find`, `index-of`, `combinations`, `permutations`, `merge-intervals`, `crt` and `foldl-strict`, a left fold with a strict accumulator.
- **Modular arithmetic** — `mulmod`, `powmod` and `modinv`, exact across the 64-bit range.
- **String functions** — `str.matches-with` (all matches with their capture groups), `str.reverse`, `str.md5`, `str.code-points`, `str.from-code-points`, `ch.code-point`, `ch.of-code-point`, and `str.format(spec, x)` with a `%b` binary specifier, replacing `str.fmt`.
- **`seq(a, b)`** — evaluates `a` and returns `b` as a tail call, for forcing an accumulator in constant stack.
- **`vec.of` and `set.of`** bulk constructors, and lists of scalars as set elements (such as `[x, y]` grid points).
- **Divides operators `∣` and `∤`** — `3 ∣ 12` is `true`.
- **WASM API** — `evaluate_with_options` and `evaluate_expr_with_options` take supplied files for imports and a configurable `max_steps`, and the browser engine imports the embedded libraries (`lens.eu`, `state.eu` and others).
- **Tooling** — `cargo xtask highlight-html` renders highlighted HTML; a WebAssembly build of the tree-sitter grammar for browsers; the Emacs mode runs `eu`, `eu test`, `eu check` and `eu fmt` on the visited file, with clickable error locations and TRAMP support.
- **Documentation** — an Advent of Code cookbook (`docs/guide/advent-of-code.md`) and prelude reference pages for vecs and arrays, graphs, bit operations and `par-*`.

### Changed

- **Constant-stack loops and folds** — self-recursive loops through `then`, and `sum`, `product`, `count`, `max-of`, `min-of`, `reduce`, `range`, `iota`, `iterate` and `scanl`, no longer grow the stack with their input. `foldl` stays lazy.
- **Garbage collector** — it collects on allocation volume rather than only at the heap limit, so long-running programs keep a small heap; set, vec and array storage lives in the GC heap and is freed; medium-sized objects reuse freed memory; and `--heap-limit-mib` bounds the heap's footprint.
- **Sets are persistent balanced trees** — `set.add`, `set.remove` and `set.contains?` are logarithmic (1e5 adds take about a second, down from 17), and symbols order by name.
- **Performance** — `split-on` and `window-all` are linear; lists built by `foldr` and `filter` keep their sharing; values are evaluated at most once in more cases; and prelude strictness is derived from the definitions, so prelude functions no longer force arguments they do not need.
- **`Dict(T)` is now `block(T)`** — the old name is a deprecated alias for one release.
- **`str.fmt` is deprecated** in favour of `str.format(spec, x)`.
- **Prelude signatures parenthesise unions after `→`**, so the checker is stricter on `coalesce`, `lookup-or`, `deep-transform` and `fnil`.
- **Editor highlighting consolidated** — the Emacs mode's font-lock is derived from the tree-sitter `highlights.scm`, so Emacs, tree-sitter editors and highlighted HTML agree; Emacs imenu, indentation and the input method are improved.
- **The LSP debounces type checks** on a single thread.

### Fixed

- **Numbers** — integers and floats compare exactly; sets and vecs keep integers above 2^53 exact; integer `^` overflow is an error; arithmetic above the i64 maximum is exact; `num` and YAML import accept leading zeros; EDN `N` integers round-trip; error messages print large numbers exactly.
- **List, vec and array functions** — negative or zero counts no longer hang `take`, `drop`, `range`, `window` or the sampling functions; `drop` past the end returns `[]`; `rotate` wraps; non-integer counts and indices are errors rather than rounded; vec and array indices are no longer clamped or truncated.
- **Laziness and memory** — a lazily used binding no longer forces what it refers to; prelude functions no longer evaluate arguments they do not need; a long list consumed by a fold is no longer kept in memory; memory is freed in more cases.
- **String interpolation** — `\{` before an interpolation parses; a `}` straight after an interpolation is kept; stray tokens and dots are errors; `c"{{"` explains how to write a literal brace.
- **Imports** — a missing import no longer loads a shipped library of the same name; `prelude:` metadata is honoured by `eu check` and the LSP.
- **Type checker** — false warnings removed for `str.matches`, lists of differing shapes, `interleave`, monad combinators, destructuring parameters and guarded projections, among others.
- **Diagnostics** — more accurate locations for intrinsic errors, under-applied functions and `--source-prelude` runs; new notes for a lone anaphor argument and for an operator read as a pipeline step; hints shown only when the source supports them; one error for an invalid set or vec element.
- **Panics** — an unclosed `«` or `⟦`, whitespace in an interpolation in the LSP, a closed output pipe, `vec.shuffle` on an empty vec and huge array shapes now give ordinary errors or clean exits.
- **`eu fmt`** keeps comments and a leading docstring and respects the line width; parsing is linear in nesting depth.
- **`eu test`** tests every file it is given, runs each once and honours `-o`.
- **LSP** — lifecycle handling, deprecation warnings (including from imported files), and semantic tokens for parameter patterns, `s"..."` and multi-line strings.
- **Tree-sitter** — chained calls, nested patterns in parameters, symbols, metadata keys and declarations parse and highlight correctly.
- **`as-spec`** of a literal string or symbol type matches only that value.
- **`ch.n` and `ch.t`** are one character on a Windows checkout.
- **Source and blob prelude modes agree** on unresolved names, assignment-style checks and block-local destructuring functions.

### Security

- **VS Code extension: `minimatch` raised to 11.0.1 or later (GHSA-g3hv-75wg-m249)** — fixes a possible denial of service through glob-pattern amplification.

## [0.15.0] - 2026-10-17

Eucalypt 0.15 is the single-engine release. The bytecode engine has been the
default since 0.12; the legacy HeapSyn tree-walk engine it replaced is now
deleted, so every program runs on one engine. It also carries a dependency
security fix.

### Changed

- **One engine: the HeapSyn tree-walk engine is deleted (BV1 Phase 4, eu-oufc)** — the bytecode engine has been the default since 0.12, and the eu-7oshh A/B study (`internal/reports/2026-08-03-engine-ab-study.md`) found it at parity or ahead everywhere that mattered, so the fallback engine is gone. Output is unchanged; programs that already ran on the default engine run exactly as before. What you might notice: the engine-select environment variables **`EU_HEAPSYN` and `EU_BYTECODE` are removed and now silently ignored** — setting either no longer changes anything and raises no error, so a script or CI job that set `EU_HEAPSYN=1` to pick the old engine now runs on bytecode. `EU_PREDECODE=0` (byte-dispatch within the bytecode engine) is unaffected. Internally this removes ~8,600 lines — the tree-walk VM, its loader and the `HeapSyn` representation, the bc/hs differential tests and `cargo xtask engine-ab`'s live A/B run (`--check` and the ledger remain). Verified under `EU_GC_VERIFY=2`/`EU_GC_POISON=1` and the full test suite. Full detail: `internal/reports/2026-08-06-eu-oufc-phase4-collapse.md`.

### Security

- **`webbrowser` bumped 0.8 → 1.2.4 for RUSTSEC-2026-0257** — `webbrowser` 0.8.15's handling of the Unix `BROWSER` environment variable allowed browser argument injection. Its only call site in eucalypt is `eu test --open`, which opens the generated test report in a browser; nothing else in `eu` launches a browser. The call is unchanged in 1.x, so `eu test --open` behaves as before.

## [0.14.1] - 2026-08-07

### Changed

- **`par-*` runs in parallel for any list of two or more elements.** It used to run in sequence below 1,024 elements. Writing `par-map` already asks for a fork, so its size is now yours to judge; `EU_PP_THRESHOLD` still sets a limit.

## [0.14.0] - 2026-08-02

### Breaking changes

Each of these can make a program that succeeded under 0.13 fail.

- **TOML output of data that contains a null is an error**, `EU-RENDER-UNREPRESENTABLE`, with exit code 1. TOML has no null, and the null was written as `""`. Give the key a value, leave it out, or use a format that has a null: YAML, JSON or EDN.
- **HTML output of a single scalar is an error**, `EU-RENDER-SHAPE`, with exit code 1. It wrote an empty file and succeeded. HTML output needs a list whose first item is a tag; choose the right value with a target or `-e`.
- **`state.exec` and `random.exec` are deprecated.** They warn, so `--strict` fails a program that uses them. Write `state.run(a, i).state` and `random.run(a, s).rest`. A deprecation of your own that is reached by a dotted name, such as `ns.old`, now warns too.

### Changed

- **The `stack trace:` note in errors is now `while evaluating (outermost first):`**, and an entry inside a shipped library is shown as `in 'nth' (prelude)`, without a line number. The rename does not affect the JSON form.
- **Errors that the libraries raise have no `panic:` prefix.** It marks only a `panic` in your own code.

### Added

- **The `do` monad** combines IO, state and random numbers in one `{ :do … }` block. Import it with `{ import: "do.eu" }`. See `docs/guide/do-monad.md`.
- **Structural contracts.** `validate(spec, data)`, from `lib/contract.eu`, lists every place where data does not match an `s"…"` type, as `{path, kind, expected, found}`. `ensure(spec, data)` returns the data, or raises `EU-EVAL-CONTRACT`. See `docs/guide/contracts.md`.
- **Process parallelism (highly experimental, macOS and Linux only):** `par-map`, `par-sum`, `par-max`, `par-min` and `par-concat` give the results of their sequential forms and share the work between processes. On Windows they run in sequence. See `docs/guide/parallelism.md`.
- **`reflect.type-str`** writes type-data as a type string.
- **Type-data records whether a record is open.** The `to-data` form of a record type has a third element, so `s"{a: number}"` and `s"{a: number, ..}"` differ. A list written by hand without it is read as closed.
- **A type error at run time also points at the arguments that the type checker had flagged** in the same call, as extra labels in the text and JSON forms.
- **JSON diagnostics have a new kind of trace entry, `force`:** a place where a lazy value was needed, which did not cause the error. A program that handles every `trace[].kind` must allow for it.
- **More errors have the code `EU-EVAL-TYPE`:** a function where a value was needed, and a value with no matching case, such as a `.field` lookup on a number.

### Fixed

- **`eu -x html` on a block, or on a file with no target, stopped with a crash.** It is now an `EU-RENDER-SHAPE` error that says what HTML output needs.
- **An integer above the 64-bit signed maximum crashed YAML and TOML output.** It is now an `EU-RENDER-UNREPRESENTABLE` error.
- **EDN output rounded large integers.** They are now written exactly, with EDN's `N` suffix.
- **A block key that is not text crashed JSON, TOML and eucalypt output.** It is now an `EU-RENDER-SHAPE` error. YAML and EDN write such keys.
- **`eu … | head` crashed when the reader closed the pipe.** It now stops quietly with exit code 0. A real write failure, such as a full disk, is an error with exit code 1.
- **An imported file with a malformed `s"…"` type, or a `requires` that is not met, crashed.** It is now an ordinary error.
- **Errors point at the right place more often:** at the declaration that made the failing call, not the first in the file; at the step of a pipeline that rejected a value, not the one that read it; at a whole call, not just the function's name; and at your call when the failure is inside a shipped library or an IO function. Traces from released binaries name the library functions involved.
- **A recursive function that passed its own result to a helper that uses it twice took exponential time.** The argument is now evaluated once.
- **Folding a mapped list, as in `xs map(f) sum`, took time in proportion to the square of its length.** It is now linear.

## [0.13.2] - 2026-07-22

### Fixed

- **XML import dropped entities and character references in text.** `<r>a &amp; b</r>` gave `["r", {}, "a", "b"]`, and now gives `["r", {}, "a & b"]`. This was a fault of 0.12.0.

## [0.13.1] - 2026-07-20

### Changed

- **Programs run on pre-decoded bytecode by default.** `EU_PREDECODE=0` selects the older dispatch.

### Fixed

- **A malformed `type:` annotation gives a warning in every run.** Only `eu check --strict` reported it.
- **`eu check` fails on a file that does not parse**, with or without `--strict`. It printed the error and exited with 0.
- **Editors based on tree-sitter parse the prelude and the lens library without errors.**

## [0.13.0] - 2026-07-15

### Added

- **A type for a list with a fixed start and a repeating tail:** `[A, B, C…]` is an `A`, a `B`, then any number of `C`. It suits markup such as `[tag, attrs, …content]`. `...` can be written for `…`.

### Changed

- **Folds and maps are faster.** `foldl`, `map`, `foldr`, `scanl`, `scanr`, `map2`, `drop-while` and `iterate` are compiled for each call.

### Fixed

- **`as-spec` on a union type, such as `s"A | B"`, never matched.**
- **`eu` reports the type warnings that `eu check` does.** Some were lost to optimisation, and some mistakes in record keys were missed.
- **On Windows, `eu C:\path\file.eu` failed**, because the path was read as a URL.
- **`lib/markup.eu` did not load.** `tag`, `attrs` and `content` now work, and `:'a.red.big'` keeps both classes.

## [0.12.1] - 2026-07-13

### Changed

- **Arithmetic and calls are faster** in the bytecode engine.

### Fixed

- **A very large imported document crashed the engine:** one of more than 65,535 bindings, such as a TOML file with thousands of records.

## [0.12.0] - 2026-07-04

### Changed

- **The bytecode engine is the default.** Results are the same. `EU_HEAPSYN=1` selects the older engine (removed in 0.15).
- **XML import normalises white space in attribute values (behaviour change)**, as XML 1.0 requires. A tab or line break written in an attribute becomes a space. To keep one, write `&#9;` or `&#10;`. The text of elements is unaffected.

## [0.11.1] - 2026-07-01

### Changed

- **`eu.build` metadata sanitised** — the `github-env` block that captured all `GITHUB_*` environment variables from the CI runner (including filesystem paths, actor IDs, and workflow internals) has been replaced with a curated set of build metadata: version, commit, build number, URL, timestamp, target triple, Rust version, build profile, and prelude blob status (#917)
- **`to-data` / `from-data` moved to `lib/reflect.eu`** — moved out of the prelude into the optional `reflect` library (`{ import: "reflect.eu" }`); the prelude re-exports both for backward compatibility. `to-spec` removed — `as-spec` is now the single canonical name (#920)

### Fixed

- **Type alias resolution in `--source-prelude` mode** — dead-code elimination pruned `type-def:`/`result-def:` metadata (and the aliases it defines) before the type checker ran, because s-strings reference types by opaque name and DCE couldn't see the dependency. Type aliases are now collected in a full type-check pass before target pruning. Also fixes blob-mode detection of `type-def: true` metadata (#918)
- **Literal types widened in synthesised `type-def:`/`result-def:` aliases** — a synthesised (non-annotated) type alias no longer pins to the literal value it was inferred from: `:circle` widens to `symbol`, `3.4` to `number`, `"hello"` to `string`. Explicit `type:` annotations are unaffected and remain precise (#919)

## [0.11.0] - 2026-06-27

### Added

- **Type checking always-on (TY)** — the gradual type checker now runs on every `eu` invocation without any flag. Previously it required `--type-check`. Type warnings are emitted to stderr before evaluation and never affect stdout or exit code (unless `--strict`) (#906)
- **`--suppress-type-warnings`** — new flag to silence type-warning output. The checker still runs; warnings are computed but not printed (#906)
- **`s"…"` type-data value semantics (SV1)** — s-strings are now validated at compile time via the type-DSL parser. Invalid type syntax (e.g. `s"42"`) produces a source-located compile error. `to-data` projects type-data to `t-*` tagged-list form; `from-data` rebuilds it. `TYPE_TO_DATA` / `TYPE_FROM_STRING` intrinsics support the projection (#907, #914)
- **`to-spec` / `as-spec` (SV2)** — prelude functions that convert `s"…"` type-data into `match?`-compatible patterns for runtime validation. Covers all type forms: primitives, records, lists, unions, functions, optionals, tuples, forall (#908)
- **`datetime?` predicate** — new `__ISZDT` intrinsic (index 194) for runtime datetime type checking (#908)
- **Optional record fields** — type-DSL syntax `name?: T` for fields that may be absent, distinct from `name: T?` (present but nullable). Presence subtyping, checker handling, `to-data` projection with `[:t-field :optional T]`, `to-spec`/`match?` integration (#909)
- **Known-call direct dispatch (CG1)** — new `StgSyn::DirectApp` node for exact-arity calls to known callees (both `Ref::G` globals and `Ref::L` locals). Bypasses `ApplyTo` continuation push and runtime arity check. Source-prelude and blob-prelude parity (#905, #913)
- **Literal-key resolution (CG2)** — new `StgSyn::LookupLit` node for `.key` lookups with compile-time-known keys. Single VM step with WHNF fast path and `LookupOr` fallback for thunked blocks (#910)
- **Eager argument resolution at recursive calls (CG3)** — at self-recursive call sites, `Ref::L` arguments are resolved eagerly via `env.get(i)` instead of being wrapped as lazy indirections. Eliminates the O(n²) indirection chain in higher-order folds — `foldl` with a local `op` now scales linearly (19× speedup at N=10k). Unused arguments are not forced (soundness verified) (#911, #915)

### Changed

- **`--type-check` is now a silent no-op** — the flag is accepted for backward compatibility but type checking is always on (#906)

### Fixed

- **Type checker false positives eliminated** — six checker improvements eliminate all spurious warnings across the full harness and AoC corpus (#906):
  - Literal types (`"apple"`, `:active`) widen to their base type (`string`, `symbol`) when binding a type variable
  - Row-variable records treated as effectively open in subtype and lookup checks
  - Gradual consistency (`~`) used in the overloaded-function fallback path
  - Row variable absorption preserves source openness only when there are actual extra fields
  - `synthesise_lookup` handles row variables
  - `io.exec` and `io.exec-with` prelude type annotations corrected from `string` to `[string]`
- **Prelude doc extraction leakage** — `extract_children` no longer walks into function bodies, preventing internal helpers (e.g. `from-data.prim-names`, `monad.step`) from leaking as public prelude entries (#907)

## [0.10.1] - 2026-06-25

### Changed

- **Legacy parser removed** — the pre-Rowan hand-written parser (`ast.rs`, `kind.rs`, `lex.rs`, `make.rs`, `parse.rs`, `string_lex.rs`, `validate.rs`) has been deleted. The Rowan-based parser is now the sole parser (#902)

### Fixed

- **Idiot-bracket expressions as juxtaposed call targets** — an idiot-bracket expression immediately followed by a call bracket now parses as a call rather than as catenation with a literal. `⌊map(_ * 2)⌋[1, 2, 3]` calls the bracket expression with `[1, 2, 3]`, and `⌊lookup(:b)⌋{a: 1, b: 99}` with the block (#899, #901, #902)

## [0.10.0] - 2026-06-22

### Added

- **Strict eager evaluation (W11)** — demand analysis marks strict bindings and the STG compiler wraps them with `Seq` forms to force evaluation at definition time, avoiding thunk allocation. -38% allocations, -34% ticks on 010_prelude; -76% on 008_folds
- **Prelude demand signatures** — ~60 common prelude functions have conservative strictness signatures enabling strict eager eval at call sites
- **SCC splitting + reflatten** — LetRec scopes decomposed by dependency analysis for more precise demand, then merged back to preserve flat env frames
- **User function demand signature wiring** — named signature table threaded from demand analysis into STG compiler for user function call sites
- **`eu dump split`** — dump intermediate representation after SCC splitting
- **`eu dump reflatten`** — dump after re-flattening
- **`eu dump runtime` in blob mode** — now shows complete runtime including named prelude global slots
- **Git imports restored (W12)** — `{ import: "git://..." }` with bare clone cache and commit pinning
- **Namespace lambda hoisting** — namespace members (str, cal, vec) hoisted to top level for inlining, including in blob pipeline
- **Dev version clarity** — dev builds now report `v0.0.0.dev` instead of a stale version number
- **Prelude blob gitignored** — the blob is a build optimisation, not source; build falls back to source-prelude mode when absent
- **`io.args` / `io.env` integration tests** — 10 binary-level tests verifying runtime pseudo-inputs work correctly with the prelude blob

### Fixed

- **Blob prelude stale `io.args` / `io.RANDOM_SEED`** — the pre-compiled prelude blob baked `__args` and `__io` pseudo-inputs with empty/default values at blob compilation time, so `io.args`, `io.RANDOM_SEED`, `io.epoch-time`, and `io.env` returned stale data at runtime. The executor now compiles fresh override `LambdaForm`s for these slots from the actual command-line arguments and seed (#897)
- **Assertion failure `<string>` display** — `//=` failures on interpolated strings showed `<string>` instead of the actual value. `render_debug_repr_forced` now evaluates inner thunks via `evaluate_to_whnf` (#898)
- **Assertion failure source location** — `//=` failure diagnostics pointed at the prelude's `//=` definition rather than user code. When no user-file location is available, the prelude label is now suppressed (#898)
- **Type checker µ-type cycle** — `is_consistent` entered infinite recursion on mutually recursive µ-types. Added coinductive cycle detection with a pending-pair set (#896)
- **LSP stack overflow** — pipeline threads could overflow on deeply nested expressions; now use 64 MiB stacks
- **Prelude demand signatures** — `cons` was incorrectly marked strict, forcing list spines eagerly and causing stack overflows on large lists (P0)
- **HeapNavigator hot-path overhead** — `ok_or(ExecutionError)` replaced with `match` to avoid constructing/dropping error values on the success path. -20% mutator CPU
- **HeapNavigator inlining** — `#[inline(always)]` on `get`/`global` eliminates call overhead + register spills. ~3-7% wall time improvement
- **Array::push overhead** — redundant bounds check and Option unwrap eliminated in pre-allocated push path. -4.5-6% wall time
- **Array allocation drop glue** — `RawArray` allocation helpers changed from `Result<_, ExecutionError>` to direct panic, eliminating non-trivial drop glue on success path
- **YAML timestamp regex** — `is_timestamp()` compiled regex on every call; moved to `lazy_static!`. -5% startup overhead
- **AoC head-retention** — day01, day04, day09 refactored from map-then-aggregate to foldl patterns. day01-p2: -95% wall time (9.7s → 0.46s)
- **YAML complex-key panic** — converted to proper error diagnostic

## [0.9.2] - 2026-06-20

### Added

- **Statistics on interrupt** — pressing Ctrl-C during a long-running program now prints partial statistics to stderr before exiting with code 130, instead of silently terminating

### Fixed

- **CI release versioning** — the prelude blob is now rebuilt with the freshly regenerated `build-meta.yaml` during CI release builds, so `eu version` reports the correct version instead of a stale development string
- **`eu version` reports correct build number** — the xtask prelude compiler now reads `build-meta.yaml` from disk rather than the compiled-in resource, so the CI-regenerated version flows through to the final binary

## [0.9.1] - 2026-06-19

### Added

- **Enhanced statistics output** — sectioned layout (Machine, Heap, GC, Pipeline, IO, VM) with inline bar charts, thousands separators, section subtotals, and a top-level percentage summary bar
- **`--heap-limit-mib` in test mode** — shared flags (`-d`, `-S`, `-L`, `-Q`, `--type-check`, `--heap-limit-mib`) now available in `eu test` via `CommonArgs` extraction
- **`--heap-limit-mib` at top level** — the flag works regardless of whether the `run` subcommand is explicit
- **JSON Schema from type parser** — `eu doc --format json` now uses the real type parser instead of naive string matching, producing correct schemas for record types, tuples, DateTime, literal types, and union types
- **LSP test hardening** — `col_of` helper computes UTF-16 column offsets from source text, eliminating 16 magic column numbers; `assert_goto_def_line` helper for go-to-definition assertions; 3 vacuous `is_some()` assertions strengthened
- **CLI parsing tests** — 26 characterisation tests for command-line argument parsing

### Changed

- **CLI options refactored** — duplicated fields between `EucalyptCli` and `RunArgs` extracted into `CommonArgs` struct; `From<EucalyptCli>` simplified by eliminating the `cmd_foo.unwrap_or(cli.foo)` reconciliation pattern
- **Dead `strict` field removed** — `EucalyptOptions.strict` was always `false` and never read; the actual `--strict` functionality uses `check_strict`

### Fixed

- **GC performance** — end-of-run garbage collection was unconditional, running a full mark/sweep after every `machine.run()` call (including each IO step). Now guarded by `policy_requires_collection()` so it only runs when the heap is under memory pressure. For IO-heavy programs this eliminates the dominant source of GC overhead

## [0.9.0] - 2026-06-16

### Added

- **Pre-compiled prelude blob (W6)** — the prelude is pre-compiled at build time into a binary blob, eliminating parse/desugar/cook on every invocation. ~40% faster startup for short programs
- **Prelude inline cores** — combinator prelude functions (arithmetic, comparisons, `if`, `head`, `tail`, etc.) are pre-expanded and injected as inlinable Let bindings, restoring direct BIF call performance on the blob path
- **Incremental query-based LSP pipeline (W7)** — per-stage caching via `QueryStore` replaces the monolithic `CachedPipeline`. Editing file A no longer re-parses file B; cross-file invalidation triggers re-checking of importers
- **Demand annotations on core bindings (W9)** — `CoreBinding` carries cardinality and strictness metadata through the pipeline for future update-elision optimisations
- **`eu doc --output-dir`** — multi-file categorised documentation output with namespace docstrings, unit-level documentation, and supplement merging
- **Prelude docs freshness CI check** — CI verifies that `docs/reference/prelude/` matches `eu doc --prelude --output-dir` output
- **Declaration-level parser error recovery (W4)** — syntax errors in one declaration no longer prevent parsing of subsequent declarations; errors are wrapped in ERROR nodes with real token spans
- **RcExpr property tests (W5)** — render-parse round-trip property tests for core expressions using `proptest` arbitrary generators
- **Fuzz targets** — `cargo-fuzz` targets for parser and loader with seed corpora and regression tests
- **`--statistics` timing for render and IO phases** — `stg-eval`, `stg-render`, and `io-run` timings now correctly reflect all execution phases (previously only the initial headless eval was timed)

### Changed

- **Test harness uses prelude blob** — the test runner now exercises the same blob code path as the default `eu` binary, ensuring blob-specific regressions are caught. `EU_SOURCE_PRELUDE=1` continues to test the source prelude path
- **`test`/`plan_only` flag split** — the overloaded `test` flag is split into `test` (invocation context) and `plan_only` (skip cook in prepare), preventing the test runner from accidentally short-circuiting the pipeline
- **Deep combinator tagging** — the inline pass's combinator detection now accepts nested intrinsic application trees (not just flat ones), capturing functions like `abs`, `max`, `min`
- **Fixed-point inline core collection** — the blob generation iteratively discovers inlinable prelude bindings and pre-expands all free variable references at build time

### Fixed

- **Monad specs in prelude blob** — `:for` and `:random` monadic blocks now work correctly with the blob path. The blob carries monad namespace specifications and seeds them into the desugarer
- **Assignment-style false positive on prelude constants** — `null = null`, `true = x` etc. no longer trigger the assignment-style declaration diagnostic
- **Demand analysis performance regression** — the prune pass no longer emits `AtMostOnce` for core bindings (which caused catastrophic re-evaluation in recursive functions like naive fib: 6s → 60s+)
- **`eu doc` UTF-8 panic** — multi-byte em-dash/en-dash characters in doc comments no longer cause a slice panic
- **`UnitInterface.demands` not populated in eval path** — `extract_demands()` is now called after the final eliminate pass in the main evaluation pipeline

## [0.8.1] - 2026-06-12

### Fixed

- **Type checker: docstrings on type aliases no longer break the alias** — adding a docstring to a `types:` alias entry previously caused the alias to silently resolve to `any`, disabling all type-checking through it (#810)
- **Type checker: interpolated strings no longer vanish from record types** — a block field with an interpolated value was dropped from the synthesised record type, producing spurious missing-field warnings (#811)

## [0.8.0] - 2026-06-12

### Added

- **Declaration trace metadata** — annotate declarations with `` ` :trace ``, `{ trace: :strict }`, `{ trace: :exit }`, or `{ trace: :strict-exit }` to trace entry arguments and/or exit values to stderr. Lazy mode peeks without forcing; strict mode forces arguments to WHNF before rendering
- **Deprecation metadata** — mark declarations deprecated with `` ` :deprecated ``, `{ deprecated: "message" }`, and optionally `{ replaced-by: "new-fn" }`. Emits compile-time warnings visible in `eu check` and LSP; `--strict` mode treats them as errors
- **Deprecation LSP quick-fix** — when a deprecated function has a `replaced-by` field, the LSP offers a code action to replace the old name with the new one
- **Prelude selection mechanism** — units can specify an alternative prelude via `{ prelude: "path/to/alt.eu" }` metadata. The prelude type cache is keyed per selection
- **`requires` unit metadata** — units can declare a minimum version via `{ requires: ">=0.8" }` in their metadata block, checked at load time before evaluation. Replaces the `_ : eu.requires(...)` binding pattern. Shipped libraries updated to use the metadata form
- **Stability policy** — published `docs/reference/stability-policy.md` defining three tiers (Stable, Experimental, Not covered) and semver field meanings
- **Conformance corpus** — `tests/conform/` directory with 20 conformance files and `.golden` sidecars pinning rendered output bytes across all export formats. Separate `conform_test.rs` runner with `BLESS=1` regeneration and unified diff on mismatch
- **GC-verified CI job** — full harness under `EU_GC_VERIFY=2` + `EU_GC_STRESS=1` + `EU_GC_POISON=1` on x86-64
- **Static self-assignment diagnostic** — `eu check` now flags always-divergent self-referential bindings (`{ x: x }`, `{ f: f(...) }`) as errors. Argument-position self-reference (`ones: cons(1, ones)`) is not flagged
- **`select` and `dissoc` prelude functions** — `block select[:a, :c]` returns a sub-block containing only the listed keys; `block dissoc[:b]` returns a sub-block with the listed keys removed
- **`type-def: true` shorthand** — `type-def: true` in declaration metadata uses the binding name as the type alias (instead of requiring an explicit string). Bare `:type-def` symbol expands to `{ type-def: true }`. New `result-def` metadata key registers the function's return type as a type alias

### Changed

- **Semver-compliant build versioning** — release tags now use base semver (`0.8.0`) instead of four-dot build numbers (`0.8.0.1685`). The CI build number appears as `+build` metadata in `eu version` output only. Bug fix releases bump the patch version (`0.8.1`)
- **Resilient parser pipeline** — the all-or-nothing parse shim is removed; a file with syntax errors now produces a partial tree that reaches the desugarer, type-checker, and `eu dump` commands. Valid declarations in a file with errors still get diagnostics
- **`eu dump ast` shows Rowan syntax tree** — default output is now the indented Rowan node tree (kinds, ranges, token text) instead of re-rendered source. `--embed` gives the old behaviour

### Fixed

- **Black-holing in function position** — `{ f: f(1) }` now correctly raises "infinite loop detected" instead of hanging until heap exhaustion. The `App` handler mirrors the `Atom` handler's black-hole logic for local-ref callables

## [0.7.1] - 2026-06-09

### Added

- **`export: :internal` declaration visibility** — mark declarations as unit-private with `export: :internal` metadata (or the `` ` :internal `` shorthand). Internal bindings remain accessible within their own unit but are invisible to importers, mergers, and rendered output. Two units with same-named internal helpers no longer conflict

### Changed

- **Cross-import bracket pairs** — bracket pairs defined in an imported file now work correctly in the importing file. Previously, a block-mode bracket pair (e.g. `⟦{}⟧:`) defined in a library was silently mis-parsed when used in a file that imported it
- **Empty block-mode brackets are now an error** — a block-mode bracket pair used with no declarations produces a clear error instead of silently misbehaving

### Performance

- **Plain-document evaluation** — plain (non-IO) documents now evaluate ~15–20% faster by eliminating a redundant compilation pass

### Fixed

- **Format specifiers on arithmetic results** — `"{n:%02d}"` now works correctly when `n` is the result of arithmetic (e.g. from `iota`)
- **Several internal panics converted to proper errors** — malformed expressions that previously crashed the process now produce diagnostic error messages with source locations

## [0.7.0] - 2026-06-04

### Added

- **Higher-kinded type variables** — type-constructor variables (`m :: * -> *`) with `Type::Con`/`Type::App`, explicit `Kind` system (`*`, `* -> *`), `forall` quantification, and kind annotations in the type DSL
- **Higher-order pattern unification** — `Type::Lam` (type-level lambda) and Miller-pattern unification: when a `* -> *` variable is applied to a type variable and unified against a concrete type, the unifier abstracts the variable out to construct a type-level function. This makes `monad()` work for any monad — including those with non-constructor action types like `stream -> {value: a, rest: stream}` — via pure unification, with no special-casing
- **Monad namespace typing via HKT** — `monad()` carries a `forall (m :: * -> *)` type; calling it with `{bind: ..., return: ...}` infers `m` automatically and derives all nine combinator types (`map`, `then`, `join`, `sequence`, `map-m`, `filter-m`, etc.)
- **Dependent record indexed access** — `lookup(:k, b)` with a literal symbol returns the exact field type; absent key produces a static warning; non-literal key falls back to `any`. `ProjectionShape` classifier for `head`/`tail` on tuples
- **Prelude type-summary cache** — the prelude is type-checked once per process and cached; user files are seeded with the cached types, improving LSP responsiveness
- **Partial(T) / T? opaque type** — `ExecutionError` type and `T?` postfix sugar for fallible functions; warning when partial results flow into total positions; `nth`, `lookup`, `lookup-in`, `parse-as` annotated
- **Full row-variable inference** — unannotated parameters used as blocks infer row-polymorphic types instead of `any`
- **Structural operator constraints** — `<(a, a) => a -> a -> a` syntax constraining type variables by operator requirements; gradual when arguments are `any`
- **Tree-sitter t-string support** — `t"..."` ZDT literal rule in grammar, with Emacs and VS Code highlighting
- **VS Code type annotation snippets** — comprehensive snippet set for type annotations

### Changed

- **Monad namespaces no longer carry explicit type annotations** — `io`, `for`, `random`, `let`, `state` inherit their types from `monad()` via HKT unification. The `monad:` metadata is retained only for LSP element-type hints
- **Type representation** — six dedicated type variants (`List`, `IO`, `Dict`, `NonEmpty`, `Lens`, `Traversal`) replaced by `Con`/`App` constructor application

### Performance

- **HeapSyn clone avoidance** — raw pointer reference replaces 56-byte clone per VM tick (~9% faster on compute-heavy workloads)
- **Uninitialised array backing** — skip redundant zero-fill in `RawArray` allocation (~10% faster on allocation micro-benchmarks)
- **Partial application Vec elimination** — direct `Array` push replaces temporary `Vec` (~7.5% faster on curried calls)

### Fixed

- **Misleading string function hints** — `str.replace`, `str.starts-with?`, `str.ends-with?`, `str.contains?` all exist; error hints now point to them correctly
- **NotCallable / NotValue source locations** — errors now include the source span instead of a synthetic location
- **NumericDomainError source location** — NaN comparison errors now include the source span
- **BadTimeZone source location** — timezone parse errors now include the source span
- **Set type errors** — `Panic` replaced with proper `TypeMismatch` for set element and argument errors
- **Broken bench tests** — `fib(500)` overflow and `deep-find-perf` symbol/string key mismatch corrected

## [0.6.2] - 2026-06-02

### Added

- **Gradual type system — Dict types** — `Dict(a)` type for homogeneous key-value blocks with covariant subtyping; closed records widen to `Dict(T)` when all values share a type
- **Gradual type system — equirecursive types** — `type-def: { Json: "number | string | bool | null | [Json] | Dict(Json)" }` with `Mu` binder and coinductive subtyping for recursive aliases
- **Gradual type system — literal string types** — string literal expressions synthesise as `"hello"` (a singleton subtype of `string`); union smart-constructor deduplicates and absorbs
- **Gradual type system — flow-sensitive narrowing** — `x nil? then(a, b)` and `if(x nil?, a, b)` narrow `x` to `List(never)` in the then-branch and `NonEmpty` in the else-branch; works with `nil?`, `number?`, `string?`, `block?`, and user-defined branchers
- **Gradual type system — NonEmpty refinement** — `NonEmpty([a])` type for provably non-empty lists; `cons` and `‖` return `NonEmpty`; branch narrowing refines `[a]` to `NonEmpty` in else-branch of `nil?`
- **Gradual type system — first-class alias references** — type aliases are resolved in annotations; LSP provides hover (shows resolved type), go-to-definition, and rename for alias references
- **Gradual type system — monadic element-type hints** — `for.bind(m, f)` and similar monadic combinators extract the element type from the monad spec, enabling better inlay hints
- **`cond` multi-way conditional** — new `cond[c1 => r1, c2 => r2, default]` syntax using `=>` clause operator and `__COND`/`__CLAUSE` intrinsics
- **`nil?` intrinsic** — `nil?` is now a `NILP` intrinsic (direct tag check) instead of `= []`; semantically equivalent but faster
- **Cross-type equality** — comparing values of different types (e.g. `1 = [1]`) now returns `false` instead of erroring

### Changed

- **`cond` API (BREAKING)** — `cond(list_of_pairs, default)` is replaced by `cond[clause_list]`.  The old two-argument form `cond([[c1, v1], [c2, v2]], default)` must be rewritten as `cond[c1 => v1, c2 => v2, default]`.  The `=>` operator (precedence 15) builds clause pairs.  Internal callers (`max-of`, `min-of`, `parse-args`) have been updated
- **Prelude type annotations** — `lookup`, `keys`, `values`, `map-values`, `group-by`, `merge`, `cons`, `||` now have precise `Dict`/`NonEmpty`/row-polymorphic type annotations
- **Arithmetic native returns** — arithmetic operations return native atoms directly, avoiding one allocation per result (PR #720)

### Fixed

- **Source location for `BitwiseIntegerRequired` errors** — now includes the source span
- **`render-as` unknown format** — produces `UnknownRenderFormat` error instead of a panic
- **`cal.zdt` year overflow** — produces a proper error instead of a panic

## [0.6.1] - 2026-05-16

### Added

- **Named row variables** — `{k: T, ..r}` syntax in type annotations.  Row variables express "a record with at least these fields, plus unknown extra fields that are preserved through a transformation"
- **Record type propagation** — blocks applied to blocks (catenation) now propagate field types through the merge.  The type checker understands that blocks are callable
- **Monad namespace annotations** — `for`, `io`, `random`, and `state` have explicit record type annotations declaring all combinator types (bind, return, map, etc.)
- **Monadic bound variable type hinting** — LSP inlay hints show the unwrapped element type (e.g. `x: number`) instead of the raw wrapper type (`x: [a]`) for monadic block bindings
- **Symbol metadata shortcut for targets** — bare symbols in declaration metadata become targets: `` ` :test `` is equivalent to `` ` { target: :test } ``.  `:target` uses the declaration's own name
- **LSP pipeline backend** — the LSP server uses the SourceLoader pipeline as its primary semantic backend with debounced background type checking, replacing AST-level scraping
- **LSP incremental text sync** — the LSP uses incremental text document synchronisation with proper UTF-16 offset handling
- **LSP import resolution** — `{ import: "file.eu" }` declarations are resolved by the pipeline; go-to-definition, hover, and completion work for imported names
- **LSP bracket pair support** — semantic tokens, hover, go-to-definition, document highlight (matching), and inlay hints for idiot bracket pairs
- **LSP code actions** — structural editing: wrap as namespace (single or multi-declaration with reference prefixing), promote/demote metadata shortcuts, add metadata fields, let-block toggle
- **LSP prelude go-to-definition** — prelude functions resolve to a temp file with the prelude source, enabling go-to-definition navigation
- **LSP pipeline error diagnostics** — pipeline errors (e.g. invalid monad spec) surface as visible editor diagnostics with source locations
- **Prelude operator annotations** — ~30 remaining unannotated operators now have `type:` metadata
- **`eu` with no inputs shows help** — running `eu` with no files, no `-e`, and terminal stdin shows the clap help text instead of crashing

### Changed

- **LSP architecture** — per-document caching with background pipeline, green node change detection, `didClose` cleanup.  Type checking works on unsaved buffers

### Removed

- **Eufile support** — the Eufile project file mechanism and `Ergonomic`/`Batch` `CommandLineMode` distinction are removed.  `eu` now always behaves as former batch mode.  The `-B`/`--batch` flag is removed.  Scripts using `-B` should remove the flag

### Fixed

- **Bracket pair inline monad definitions** — `⟦{}⟧: { :monad bind(m, f): f(m) return(a): a }` now works; falls back to namespace monad when inline definitions can't be extracted as names
- **Row variable closedness** — row variable absorption uses `row.is_some()` for openness instead of inheriting anonymous openness from synthesised blocks
- **Parser bare colon recovery** — `{ : }` (typing a monad tag) no longer crashes the parser; the LSP can offer completion

## [0.6.0] - 2026-04-25

### Added

- **Gradual type system** — optional, structural type checking for eucalypt. Types are never required; all existing code continues to work unchanged.
  - `eu check file.eu` — type-check a file, report warnings
  - `eu check --strict file.eu` — treat warnings as errors
  - `eu --type-check file.eu` — type-check then evaluate (warnings to stderr)
  - `eu --type-check --strict file.eu` — type-check (abort on warnings) then evaluate
- **Type annotation syntax** — `type:` metadata on declarations: `` ` { type: "number → number" } ``
  - Primitives: `number`, `string`, `symbol`, `bool`, `null`, `datetime`
  - Composites: `[T]` lists, `(A, B)` tuples, `{k: T, ..}` open records, `A → B` functions, `A | B` unions
  - Special types: `any` (gradual), `top`, `never`, `set`, `vec`, `array`
  - Type constructors: `IO(T)`, `Lens(A, B)`, `Traversal(A, B)`
  - Type variables: `a`, `b`, etc. for polymorphic functions
  - `→` (U+2192) as alternative to `->` in type strings
  - `block` keyword as shorthand for `{..}` (open empty record)
  - Asserted annotations: `type: "!T"` prefix trusts the type without verifying the body
- **Typed monad metadata** — `monad:` metadata field on namespace declarations optionally declares the monadic wrapper type (e.g. `monad: "[a]"` instead of `monad: true`). The desugarer injects type hints on binding values, enabling the type checker to catch wrong-type bindings in monadic blocks (e.g. `{ :for x: 42 }` warns "expected [a], found number")
  - `for` typed as `[a]`, `io` as `IO(a)`, `random` and `state` also typed
  - `let` remains `monad: true` (untyped) for backward compatibility
- **LSP monad support** — completion for monad tags after `{ :`, inlay hints showing expected binding types, hover on monad tags showing description and binding type
- **Literal symbol types** — `:name` in type annotations as singleton types matching specific symbols. `:active | :inactive` for discriminated unions
- **Type aliases** — `type-def:` metadata derives an alias from a declaration's value; `types:` in unit metadata for standalone aliases
- **Prelude type annotations** — ~200 functions annotated with `type:` metadata covering arithmetic, comparison, string, list, block, IO, lens, set, vec, arr, random, and monad operations
- **Bidirectional type checker** — synthesis for literals, lists, blocks, variables, applications; checking mode for annotated functions; catenation/pipeline type flow; polymorphic instantiation via unification; union overload resolution with subtype fallback
- **LSP type integration** — hover shows type annotations and inferred types; completion from record field types; inlay hints for inferred types; type warnings as `DiagnosticSeverity::WARNING`
- **Warning diagnostic infrastructure** — `Diagnostic::warning()` in CLI (codespan-reporting) and `DiagnosticSeverity::WARNING` in LSP; warnings don't cause non-zero exit; `--strict` promotes to errors
- **Desugarer type hints** — lens bracket expressions `‹ :items 0 :meta ›` carry `Lens(any, any)` type hints via `Expr::Meta`
- **`arr.unit-arrays(shape)`** — list of arrays with a single 1 at each coordinate position (standard basis vectors for 1D, elementary matrices for 2D)
- **Type check message tests** — integration tests for `eu check --strict` validating exit codes and stderr message content

### Changed

- **`arr.slice` and `arr.neighbours` parameter order** — reordered via prelude wrappers for pipeline style: `a arr.slice(axis, idx)`, `a arr.neighbours(coords, offsets)`

### Fixed

- **Dedicated `head`/`tail` of empty list errors** — `head` and `tail` on empty lists now produce clear "empty list" errors instead of generic panics
- **Dedicated `head`/`tail` of non-list errors** — `head` and `tail` on non-list values produce specific "expected a list" errors with suggestions
- **User `panic()` vs internal errors** — `panic("message")` in user code now shows "panic: message" without the "internal error" framing used for VM-level failures
- **`NotValue` diagnostic improvements** — type-specific messages for bool, list, and block contexts; helpful notes for null values
- **List index out of bounds** — `nth` raises `ListIndexOutOfBounds` with the index and list length instead of a generic panic
- **User-code source location as primary error site** — runtime errors now show the user's source location as the primary site, not the prelude internals

## [0.5.4] - 2026-04-19

### Added

- **`EU_GC_VERIFY=2`** — full multi-checkpoint structural verification of the GC heap: header validity, pointer validity, line consistency, forwarding pointer lifecycle, and block list integrity across four checkpoints during collection. Level 1 unchanged
- **Ceiling/floor bracket notation** — `⌈n⌉` for ceiling and `⌊n⌋` for floor, using idiot bracket pairs. `⌈3.2⌉` → `4`, `⌊3.8⌋` → `3`
- **Debugging tools guide** — `docs/development/debugging.md` documenting all debug environment variables, dump commands, and recommended debugging workflows
- **Editor Unicode coverage** — `⌈⌉⌊⌋` (ceiling/floor) and `‹›` (lens brackets) added to Emacs quail/transient and VS Code quick-pick. Bracket pairs group in Emacs transient menu with auto-pairing

### Changed

- **Unified stream producers** — `StreamProducer`/`StreamTable`/`STREAM_NEXT` replaced by `LazyProducer` trait, `ProducerTable`, and `PRODUCER_NEXT` BIF. All handle-based lazy producers (file imports, future IO streams) use one registration mechanism. `Native::Stream(u64)` renamed to `Native::Prng(u64)`, `Native::Producer(u32)` added for all producer handles

### Fixed

- **Lens brackets `‹›` in tree-sitter grammar** — added to `BRACKET_OPEN_RE`/`BRACKET_CLOSE_RE` so lens path expressions parse and highlight correctly
- **`▶` and `⊝` in tree-sitter** — added to `OPER_CHARS` for correct operator highlighting
- **`•` in VS Code TextMate grammar** — added to unicode-operator character class

## [0.5.3] - 2026-04-17

### Added

- **State monad library** — optional import (`{ import: "state.eu" }`) providing `{ :state ... }` monadic blocks for threading block-valued state. Includes `state.get`, `state.put`, `state.lift`, `state.query`, `state.modify`, `state.run`/`eval`/`exec`, and lens-based operators `=!` and `%!`
- **Eucalypt export format** — `eu -x eu` and `render-as(:eu)` preserving type distinctions: symbols as `:name`, strings quoted, numbers bare. Uses `pretty` crate for layout
- **Import guards** — include-once deduplication for diamond imports. Same file imported multiple times is desugared once; different-name imports of the same file emit alias bindings
- **Deep nested destructuring** — list and block destructuring now supports arbitrary depth: `f([[a, b], [c, d]])`, `g({x: {y: inner}})`
- **IntrinsicMachine thunk-forcing** — `Machine::evaluate_to_whnf` enables Rust intrinsics to force lazy thunks. `MachineCore`/`MachineBifContext` split eliminates aliased `&mut` UB. `evaluate_to_whnf_for_io` refactored to delegate
- **`deep-transform(rule, data)`** — recursive structural rewrite: apply `rule` at each node, return non-null to replace or null to recurse into children
- **`map-elements(f, block)`** — apply `f([key, value])` to each element of a block, returning a new block
- **`unzip(pairs)`** — list of pairs to pair of lists, inverse of `zip`
- **`interleave(a, b)`** — alternate elements from two lists, appending remainder when one is exhausted
- **`window-all` / `partition-all`** — like `window`/`partition` but include trailing incomplete chunks
- **`random.run` / `random.eval` / `random.exec`** — convenience methods matching the state monad API
- **Set membership operators** — `v ∈ s` and `v ∉ s` at precedence 40; sections work as predicates: `when(∈ ks, f)`
- **Editor Unicode support** — `∈`, `∉`, `⊝`, `▶` added to Emacs quail/transient and VS Code quick-pick
- **List monad (`:for` blocks)** — `{ :for x: xs y: ys [x, y] }` for list comprehensions with monadic bind over lists
- **`parts-of(traversal)`** — lens combinator turning a traversal into a lens on the list of all foci. `view` collects; `over` applies list transforms and distributes back
- **`each-element` / `filtered-elements(p?)`** — block traversals for the lens library, analogous to `each`/`filtered` for lists. Traverse all or matching kv pairs with `to-list-of`, `over`, and composition with `_key`/`_value`
- **`EU_IO_TRACE=1`** — debug environment variable tracing all `io.shell` and `io.exec` commands to stderr, showing command strings, stdin piping, and exit codes

### Changed

- **Unified assertion/expectation operators** — `//=` and `//!` now use a single `__EXPECT` BIF with stderr diagnostics on failure, replacing separate `__ASSERT` and `__CHECK` implementations
- **`dbg` and `▶` rendering** — switched from `render-as(:json)` to `render-as(:eu)`, preserving symbol syntax in debug output
- **Simple lookup semantics** — `.name` is now consistently key lookup restricted to block bindings, never extending to outer scope. Previously, `.name` on a static block literal resolved through the block scope and fell through to outer scope
- **Monadic blocks in generalised lookup** — `A.{ :monad ... }` now evaluates the monadic block in `A`'s scope with implicit return. Previously the monadic block was desugared independently, losing the lookup scope
- **Monadic return left-associativity** — `{ :monad ... }.{ block }.(expr)` now parses as `(({ :monad }).{ block }).(expr)`. The return expression is a single element; subsequent `.` operations are separate lookups on the result
- **State monad representation** — state actions return `{ value: v, state: s }` blocks (matching random monad's `{ value: v, rest: stream }` pattern) instead of `[v, s]` lists
- **Quoted identifier handling** — `NormalIdentifier::value()` strips single quotes from quoted names like `'x/z'` in all desugarer paths

### Fixed

- **Compiler panic on consecutive metadata blocks** — `{ a: 1 } { b: 2 } c: 3` no longer panics. Root cause: `mark_body` in prune pass now marks metadata as reachable. Belt-and-braces `InternalCompilerError` diagnostic replaces the `expect()` panic
- **Deep merge panic with list-valued keys** — `{a: 1, b: []} << {a: 2}` no longer panics. `deconstruct` uses `HeapNavigator::resolve_in_closure` which handles `Ref::G` (global constants like `[]`) and `Ref::V` (inline natives)
- **Merge with dynamically-created symbol keys** — `[[:b str.of sym, 0]] block` now merges correctly. `ExtractKey` handles raw symbol atoms; `BlockPair` normalises keys via `ExtractKey`
- **`set.contains?` with non-primitives** — returns `false` instead of panicking when given lists, blocks, or other non-primitive arguments
- **`head`/`tail` error messages** — now show the actual argument: `"head requires a list argument, got 42"` instead of a generic message
- **TypeMismatch error values** — error messages include the actual runtime value with char-safe truncation
- **Parser stray colon recovery** — `f(2, 2:)` produces a parse error instead of an assertion panic
- **`str.of` on quoted symbols** — symbols with special characters (e.g. `'x/z'`) no longer include quotes in string conversion

### Performance

- **Env-var lookup caching** — `EU_STACK_DIAG` and `EU_GC_STRESS` checked once at startup instead of every VM step / GC cycle
- **Exact-arity fast path** — `saturate_with_array` avoids an `Array` copy for exact-arity function application
- **Native arithmetic fast path** — binary operators skip unbox/force chains when both arguments are already unboxed natives

## [0.5.1] - 2026-03-24

### Added

- **Vec type** — `vec.of`, `vec.len`, `vec.nth`, `vec.slice`, `vec.sample`, `vec.shuffle`, `vec.to-list` for O(1) indexed access on large primitive collections
- **Set sampling** — `set.sample(k, s, stream)` for random monad sampling from sets
- **Unified test expectations** — `//=` and `//!` now emit stderr diagnostics on failure via `__EXPECT` BIF; `__DBG_REPR` renders values for diagnostic output
- **Debug tracing** — `dbg(opts, v)` function and `▶` prefix operator for stderr debug output
- **Structured argument parsing** — `parse-args(defaults, args)` with short flags, type coercion, combined options, and `--help` generation
- **Monadic blocks** — `monad: true` metadata registers namespaces; implicit return from non-underscore bindings; identity monad (`:let` blocks)
- **Bracket registry** — proper content-type registry replaces parser heuristic for bracket pairs
- **Idiot brackets collect as list** — `⟦ a b c ⟧` now collects items as `[a, b, c]`; bracket parameter definitions support destructuring patterns
- **Multi-label diagnostics** — secondary source labels from env trace; stack trace reversed to read top-down with name-first formatting
- **Error source locations** — all `ExecutionError` variants now carry `Smid` for source location
- **WASM API** — `evaluate(source, format)` via wasm-bindgen for browser/Node.js use
- **Browser playground** — CodeMirror-based eucalypt playground (separate repo)
- **Markdown docstrings** — tree-sitter grammar identifies docstrings; Emacs mode highlights inline markdown
- **VS Code extension** — feature parity with Emacs mode: improved highlighting, Unicode input, snippets, render command
- **Windows support** — crash handler gated with `cfg(unix)`, PowerShell shell dispatch, Windows CI and release binary
- **Deep merge metadata** — merge and deep merge now preserve block metadata (RHS wins)
- **`coalesce(xs)`** — return first non-null element from a list
- **`update-nth(n, f, l)`** — apply function to element at index n in a list
- **`update-first(p?, f, l)`** — apply function to first matching element in a list
- **`eu.os` / `eu.arch`** — platform constants for cross-platform test portability
- **Nested list destructuring** — `f([a, [b: c]])` now works in function parameters
- **AddressSanitizer CI** — ASAN job (continue-on-error) for catching memory safety issues

### Changed

- **Moniker dependency removed** — replaced with custom binding module; simplified type signatures throughout core pipeline (22 files)
- **`:suppress` documentation** — clarified as data-only; not needed on functions
- **Type predicates** — `number?`, `string?`, `symbol?`, `bool?` intrinsics added
- **`list-update` removed** — replaced by `update-nth` with pipeline-friendly arg order

### Fixed

- **Array growth bug** — `default_array_growth(1)` returned 1 (no growth) due to integer division truncation; caused heap-buffer-overflow on Linux (detected by ASAN)
- **Monadic implicit return self-reference** — synthesised `{a: a}` used `Expr::Block` (letrec) causing self-reference; fixed with manual `Let + Block` scope
- **`-e` monad registry** — `monad: true` registrations from prelude now persist across translation units so `-e` expressions see them
- **`split-after` no-match crash** — crashed when predicate never matched; separated nil check from predicate check
- **`head`/`tail` on empty list** — now panics with "head of empty list" / "tail of empty list" instead of cryptic type mismatch (fixed `Panic.global` to use `BoxedString`)
- **Stack traces show function names** — `new_smid` inherits declaration name from desugarer stack; `intrinsic_display_name` catch-all no longer masks user function names
- **Graceful cwd error** — warns instead of panicking when current directory is inaccessible
- **String interpolation** — pipelines inside interpolation braces were silently producing wrong results; fixed in prelude
- **Windows c-string test** — newline comparison uses c-string instead of literal to avoid `\r\n` conversion

## [0.5.0] - 2026-03-13

### Added

- **IO Monad** — Execute shell commands and system processes from eucalypt
  - `{ :io r: io.shell("cmd") }.(r.stdout)` — monadic block syntax with bind/return desugaring
  - `io.shell(c)`, `io.shell-with(opts, c)` — run shell commands via `sh -c`
  - `io.exec([cmd : args])`, `io.exec-with(opts, [cmd : args])` — exec processes directly
  - `io.check(r)`, `io.checked`, `io.bind`, `io.return`, `io.map`, `io.and-then`, `io.fail`
  - `--allow-io` / `-I` CLI flag required to enable IO operations
  - Results as `{stdout, stderr, exit-code}` blocks
  - Spawn failures return result blocks (exit-code 127) rather than hard errors

- **`render-as(fmt, value)`** — Serialise any eucalypt value to a string at runtime
  - Supports `:json`, `:yaml`, `:toml`, `:text`, `:edn`, `:html`

- **`parse-as(fmt, str)`** — Pure inverse of `render-as`; converts strings to eucalypt data structures
  - Supports `:json`, `:yaml`, `:toml`, `:csv`, `:xml`, `:edn`, `:jsonl`
  - Data-only mode: untrusted input (e.g. shell output) never executes embedded code

- **`monad(m)`** — Derive standard monad combinators from a block with `bind` and `return` fields
  - Returns a block with `map`, `and-then`, `then`, `join`, `sequence`, `map-m`, `filter-m`
  - `and-then(f, action)` — bind with flipped args for pipeline use
  - Compose with `{ ... }` to build monadic namespaces: `monad(m) { extra-field: ... }`

- **Monadic `random:` namespace** — State-monad interface to the PRNG
  - `random.stream(seed)` — create initial stream; each action is a function `stream → {value, rest}`
  - `random.float`, `random.int(n)`, `random.choice(xs)`, `random.shuffle(xs)`, `random.sample(n, xs)`
  - `random.map`, `random.sequence`, `random.map-m`, `random.bind`, `random.return`
  - Legacy `random-stream`, `random-int`, `random-choice`, `random-shuffle`, `random-sample` retained

### Fixed

- **`render-as` argument order** — Changed from `render-as(value, fmt)` to
  `render-as(fmt, value)` for pipeline-friendly partial application
  (e.g. `data render-as(:json)`)
- **`render` / `render-as` nested block null** — Nested block values inside
  `render` or `render-as` were serialised as null; now correctly traverses
  unevaluated Let/LetRec thunks in the heap walk
- **GC correctness** — Multiple garbage collector fixes addressing crashes on aarch64-linux and macOS ARM:
  - 16-byte alignment for evacuation allocations
  - Per-heap mark state (global `MARK_STATE` moved into `Heap` struct), fixing parallel test crashes
  - Backing arrays of `Cons`/`App`/`Bif`/`Case` nodes now evacuated correctly
  - Line marking extended to evacuation target blocks, preventing lazy sweep from recycling live data
  - Full allocation span (header + object) now marked when straddling Immix line boundaries
  - Heap string corruption in release builds prevented
  - Cross-line array backing mark coverage corrected

- **Error diagnostics** — Comprehensive error message improvements:
  - Source locations for operator errors, function calls, lookup failures, dot-on-non-block, intrinsic type mismatches, comparison errors, datetime/timezone errors, regex errors, and base64 decode errors
  - Available keys shown on lookup failure when no close match exists
  - Contextual hints: `map(.field)` for dot on list of blocks, `count` for list-used-as-block, block/list in string interpolation
  - Panics replaced with structured errors: `ComparisonTypeMismatch`, `BitshiftRangeError`, `BitwiseIntegerRequired`, `AssertionFailed`, `VersionRequirementFailed`, dotted metadata keys
  - Improved messages for partial application, datetime components, numeric format types, symbol-vs-string mismatches

- **Block-dot metadata** — `AllocationPruner` letrec strip index adjustment corrected, fixing incorrect evaluation when accessing fields of metadata-tagged blocks

- **Emacs mode** — Backtick auto-pairing, closing brace indentation, docstring indentation, smartparens compatibility, new Unicode chars in Quail input method and transient menu

## [0.4.0] - Destructuring, Monadic Blocks, Arrays, Error Messages

### Added

- **`deep-merge-at`** — New prelude function to merge a value into a nested path

- **`✓` Postfix Non-nil Predicate Operator**
  - Also useful for expanding scope of expression anaphora eg. filter(\_0✓ && fn(\_0))

- **Destructuring Parameters** - Pattern matching in function parameters
  - Block destructuring: `f({x y}): x + y`
  - Fixed-length list destructuring: `f([a, b]): a + b`
  - Head/tail cons destructuring: `f([h : t]): h` with `‖` operator
  - Juxtaposed call syntax: `f{x: 1 y: 2}` and `f[1, 2]`
  - Juxtaposed definition syntax: `f{x y}: x + y` and `f[a, b]: a + b`
  - Destructure fusion pass to elide intermediate allocations

- **N-dimensional Arrays** - `arr.*` namespace for tensor operations
  - `arr.from-flat`, `arr.reshape`, `arr.map`, `arr.fold`, `arr.neighbours`
  - Polymorphic arithmetic: `+`, `-`, `*`, `/` work element-wise on arrays
  - Heap-backed `HeapNdArray` with GC integration

- **Relative Imports** - Resolve imports relative to source file directory

- **Power Operator** - `^` for exponentiation with `pow` intrinsic

- **Division Semantics** - `/` is floor division, `÷` is exact division

- **Unicode Operator Aliases** - `≤`, `≥`, `≠` for comparison operators

- **`product`** - Multiply elements in a list (complement to `sum`)

- **Contextual Error Messages** - Comprehensive error improvement programme
  - Did-you-mean suggestions for key lookup failures
  - Expected vs actual type in type mismatch errors
  - Structured error output with `--error-format=json`
  - Multiple parse/translate errors reported in one pass
  - Hints for common mistakes: `==` → `=`, `->` is const not lambda,
    `import`/`use`/`require` as unresolved variables, camelCase function
    names, missing parity functions, string method patterns
  - Source locations in parse errors and BlackHole (infinite loop) errors
  - Contextual help for operator precedence issues

- **(Experimental) Idiot Brackets** - User-defined handling for Unicode bracket pairs
  - Unicode Ps/Pe category detection for bracket support
  - Custom evaluation semantics via bracket metadata
  - Allows "customising catenation"

- **(Experimental) Monadic Blocks** - Blocks as a "do notation" for monads
  - Several syntactic forms all desugar to `bind` / `return` expressions
  - Inline monad definition `{ { :monad bind: ... return: ...} declarations... }.expr`
  - Referencing a namespace with `bind` and `return`: `{ { :monad namespace: ns } declarations... }.expr`
  - Via monad key in block metadata: `{ { monad: ns } ... }.expr`
  - Short form using only symbol metadata for namespace reference: `{ :ns ... }.expr`
  - User-defined bracket pairs with allowing `⟦ a: ma  b: mb ⟧.expr` 

- **Documentation**
  - Eucalypt Guide (15 tutorial chapters)
  - Eucalypt by Example (15 worked examples)
  - FAQ (20 common questions)
  - Agent reference page for AI coding agents
  - Syntax cheat sheet
  - `llms.txt` and `llms-full.txt` for LLM context
  - mdBook migration with syntax highlighting
  - Documentation example testing (`scripts/test-doc-examples.py`)

- **Editor Support**
  - Unified Emacs mode with tree-sitter and traditional variants
  - Tree-sitter grammar updates for 0.4.0 syntax
  - VS Code extension improvements

- **Platform**
  - aarch64-linux release binary
  - Curl-installable install script
  - WASM compilation gate in CI

### Changed

- **`assert` Refactoring** — `assert` now accepts a predicate; moved adjacent to
  assertion operators in the prelude
- **Default heap limit** reduced from 64 GiB to 32 GiB managed heap
- **Assertion operators** reorganised; falsy variants deprecated
- **Stack traces** - Lazy iterators, pre-allocated buffers, auto-filtered
  intrinsic frames, suppressed empty traces

### Performance

- **NdArray arithmetic dispatch** (eu-76sv) — Array type dispatch moved from
  interpreted prelude `is-array?` checks to Rust intrinsics, giving approximately
  10× performance improvement for array operations
- **VM execution hot loop** optimisation
- **Continuations** stored inline in Vec, off the eucalypt heap
- **Boolean returns** use pre-allocated global closures
- **`return_native`** reuses existing Atom closures
- **Thunk memoisation** preserved through shared constructor env backing
- **Update accumulation** prevented in IF branches via `suppress_update`
- **`str_arg_ref()`** zero-copy string borrowing for intrinsics

### Fixed

- **Depth-aware `beta_reduce`** (eu-5pe9) — Substitution in `beta_reduce` now
  tracks binder depth correctly for destructuring lambdas, fixing incorrect
  variable capture in certain patterns
- **`deep-find` symbol keys** (eu-9vzc) — `deep-find`, `deep-find-first`, and
  `deep-find-paths` now accept symbol keys only (previously accepted strings,
  which was inconsistent with the block key model)
- **Deep-query prelude** — Fixed nested conditional in `match-sym`; refactored
  deep-fold abstraction to unify deep-query functions
- **Emacs mode** — Corrected indentation of backtick metadata at top-level
  declarations
- Expression anaphor scoping for `_`, `_0`, `_1` in arg positions
- Cons pattern mangling in EU formatter
- `HeapNdArray` GC evacuation correctness
- `u8` overflow for large frames in constructor env
- `set.add` for computed values
- Deep merge handling of boxed symbols in dynamic blocks
- Unclosed string interpolation converted from panic to proper error
- `::` converted from panic to proper error
- `#` inside string literals no longer parsed as comment (tree-sitter, Emacs)
- Rainbow-delimiters restored with string-aware syntax-propertize
- Stray debug `println` corrupting CI version output
- Block-level DCE handling of dynamise fallbacks

## [0.3.0] - Runtime v2, GC, Random Numbers, Streaming Imports

### Added

- **Random Number Facilities** - Pure functional SplitMix64 PRNG
  - `__PRNG_NEXT` / `__PRNG_FLOAT` built-in functions
  - Seed from environment (`RANDOM_SEED`) or default
  - No mutable state - deterministic and reproducible

- **Streaming File Imports** - Eager drain via `__STREAM_NEXT` intrinsic
  - Thread-local `StreamTable` for import stream management
  - Process large files without loading entirely into memory

- **Sets Data Type** - New `Native::Set` with heap-backed storage
  - Set literal syntax and set operations in prelude
  - Deterministic output via sorted rendering

- **Symbol Interning** - Runtime `SymbolPool` for efficient symbol handling
  - `Native::Sym` changed from `RefPtr<HeapString>` to `SymbolId`

- **Deep-Query DSL** - Pattern-based data querying
  - `deep-find` functions and type predicates (`ISBLOCK`, `ISLIST`)
  - Path wildcard support for nested data access

- **Block Indexing** - O(1) key lookup for blocks
  - `Native::Index` variant for block index storage
  - `LOOKUPOR` modified for lazy block indexing
  - Block-level dead code elimination

- **RAWMETA Intrinsic** - Non-recursive metadata access
  - Doc metadata preserved at runtime for doc generation library

- **GC Evacuation** - Full Immix evacuating collector
  - `scan_and_update` for pointer fixup during evacuation
  - Lazy sweeping optimisation
  - O(1) block lookup for line marking
  - GC stress benchmarks and Criterion benchmarks
  - GC benchmarking script (`scripts/gc-bench.sh`)

- **Command-Line Args** - `__args` pseudo-block and `io.args` in prelude

- **C-String Literals** - `c"..."` syntax with escape sequences

- **ZDT Literal Syntax** - `t"..."` for zoned datetime values

- **Polymorphic Comparison** - Equality and ordering for strings, symbols, datetimes

- **Cartesian Product** - `cross` function in prelude

- **SHA-256 Hash Intrinsic** and **Base64 Encode/Decode**

- **Version Assertion Intrinsic**

- **Self-Referential Thunk Detection**

- **Tight-Binding Head Operator** - `↑` for list head access

- **JSONL Import** - JSON Lines format support

- **Nullary Operators**

- **YAML Import Enhancements** - Anchor/alias resolution, merge keys, timestamp-to-ZDT

- **Source Code Formatter** (`eu fmt`)
  - Conservative and full reformat modes
  - Configurable line width and indent size
  - Check mode (`--check`) for CI, in-place modification (`--write`)

- **LSP Server** - Language Server Protocol implementation
  - Diagnostics, completion, hover, go-to-definition
  - Find references, semantic tokens, formatting
  - Code actions, inlay hints, rename, document symbols

- **Editor Support**
  - Emacs major mode (`eucalypt-mode.el`) with tree-sitter variant
  - VS Code extension with TextMate grammar
  - Tree-sitter grammar for Eucalypt

- **CLI Rationalisation** - clap v4 subcommand architecture
  - `eu run`, `eu test`, `eu dump`, `eu fmt`, `eu version`, `eu explain`, `eu list-targets`

- **CI/CD Improvements**
  - Consolidated lint job, `cargo audit` security audit
  - SHA-based concurrency groups for builds
  - Error test `.expect` sidecar validation

- **Testing Expansion** - 106 harness tests (up from ~50)
  - GC stress tests, error tests, benchmark validation

- **Prelude Extensions**
  - List sorting (`sort`, `sort-by`), string comparison
  - Streaming string intrinsic returns
  - Extended block and list functions

### Changed

- **Parser Rewrite** - Complete replacement of LALRPOP parser with Rowan-based implementation
  - Better error recovery and diagnostics
  - Foundation for IDE tooling support

- **Runtime v2** - STG machine rewrite with new BIF system
  - Case-of-known-constructor folding
  - O(1) tag dispatch for case branches
  - Redundant branch elimination
  - Performance: lazy stack trace iterators, pre-allocated trace buffers, reduced Vec cloning

- **Dependencies** - Security updates, replaced unmaintained crates, clap v4 migration

### Fixed

- Large object allocation sizing for improved memory efficiency
- Object alignment for double-word boundaries
- Array bounds checking guards
- Deprecated chrono API usage
- YAML tag output, merge key spans, scalar conversion error handling
- Unicode support in TextMate grammar and VS Code
- UTF-16 offset handling in LSP
- Formatter unary operator spacing and tab-to-space alignment
- `-e` evaluand blocking on stdin in non-TTY contexts

## [0.2.0] - Rust Implementation

### Added

- Complete rewrite in Rust (from Haskell)
- Immix-style garbage collector with:
  - Block hierarchy (32KB blocks, 128B lines)
  - Size class allocation
  - Fragmentation detection and collection strategy selection
  - Comprehensive performance metrics and telemetry
  - Graceful OOM handling
  - Per-heap mark state architecture

- New prelude functions:
  - `group-by(k, xs)` - Group elements by key function
  - `qsort(lt, xs)` - Quicksort with custom comparison
  - `discriminate(pred, xs)` - Split list by predicate
  - Modulus operator `%`

- EDN (Extensible Data Notation) import and export support
- Heap statistics output with `-S` flag

### Fixed

- `head-or` function behavior
- Missing `__UPPER` and `__LOWER` string intrinsics
- YAML tag output formatting
- Large object allocation

## [0.1.x] - Haskell Implementation

Initial implementation in Haskell. See git history for detailed changes.
