# Change log

All notable changes to eucalypt are documented here.

## [Unreleased]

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
- **`eu test` fails a target with no checks, and one that stops with an error** (see *Fixed*): the second passed if its `verify` function did not look at `exit`.
- **An import is looked for beside the importing file first** (see *Fixed*), then in the working directory, then in the `-L` directories. The working directory and `-L` came first. The directory of a file further up the chain of imports is no longer searched. The browser build follows the same order.
- **`import` is an import only in metadata** (see *Fixed*): the metadata of a file, a block or a declaration.
- **`eu -e` reads piped input when no input is named** (see *Fixed*). It therefore waits for standard input to end: a program that runs `eu -e` with standard input left open, or in a shell `while read` loop whose lines it would take, should redirect it from `/dev/null`.
- **Importing standard input or a pipe as a stream in two declarations is an error** (see *Fixed*): the first to be read got the lines and the other got none.
- **`-t` with `-e` is a usage error** (see *Fixed*).
- **The first file found is the one read** (see *Fixed*): one that is not UTF-8 text is an error, where the search went on to the next of that name.
- **`eu x.xml` and an import of `x.xml` read XML** (see *Fixed*): without `xml@` the file was read as eucalypt.
- **`:key =! value` adds a key that the state does not have** (see *Fixed*): it did nothing.
- **A merge keeps the metadata of both blocks** (see *Changed*): `left right` kept only the left's, and `left << right` and `merge(left, right)` only the right's. Where either block is a `:suppress` declaration, the result is now left out of the output, and where either has a YAML tag, the result is written with it. Declare the result with `{ export: :normal }` to show it. The exception is a right-hand block whose metadata is not a block, such as `{ :draft b: 2 }`: that metadata stands alone, so `base { :draft b: 2 }` is now written out, contents of a `:suppress` `base` included. `<<` combines the metadata of the values that both blocks have too: a field that is `:suppress` on the left stays hidden when the value that replaces it has a doc string.
- **A name given twice in one place is an error** (see *Fixed*): a key repeated in one block or file (`{ a: 1 a: 2 }`) was a warning, with the first used; a repeated parameter (`f(x, x)`, in patterns too) and a repeated step of a monadic block (`{ :let a: 1 a: 2 }`) were accepted. Repeated `_` parameters and steps are still accepted.
- **The last of two values for one key wins** (see *Fixed*): `([[:a, 1], [:a, 2]] block).a` was 1, though the block was written out with 2. So reading any entry of a block made with `block` now calculates all of its keys: `[[:a, 1], [panic("x"), 2]] block` fails when `a` is read, and a key that depends on another entry of the same block is an infinite loop. Making the block still calculates nothing, and values are calculated only when they are used.
- **`block` turns a string key into a symbol** (see *Fixed*), and so do `kv-block`, `zip-kv`, `with-keys`, `map-keys`, `map-elements`, `tongue` and `group-by`, which are built on it. `keys` and `elements` of such a block now give `:a` where they gave `"a"`, so code that compares those keys with strings, such as `by-key(= "a")` or `dissoc(["a"])`, no longer matches: compare with symbols, or turn each key into a string with `str.of`. A string and a symbol with the same text are one key. EDN output writes such a key as a keyword where it can: `:Rome`, not `"Rome"`. Metadata on the string is not kept. Numbers and other keys stay as they are.
- **A block with its own `•` inside another with its own is an error** (see *Fixed*): the function it made depended on the order of the two. A `•` in the `.( … )` after a block counts as that block's own.
- **A step of a monadic block with parameters is an error, and so is a `:monad` that names no monad** (see *Fixed*): `f(y): …` in the block, and `{ :monad bind: my.bind return: my.return }`.
- **An integer that does not fit in 64 bits is an error** (see *Fixed*), in source and in JSON, JSON Lines and YAML. It was rounded to a float: `99999999999999999999` became `1e+20`. Write it with a decimal point (`99999999999999999999.0`) to accept the rounding, or as a string to keep its digits. YAML output keeps the point of a float that large, so that it can be read back.
- **`eu check` checks every file it is given** (see *Fixed*): `eu check --strict *.eu` can fail on a mistake in a file other than the last, or in a declaration that nothing uses, that it passed over before.
- **`--strict` with `--suppress-type-warnings` fails when there are type warnings** (see *Fixed*): the second option turned the first off.
- **YAML output has some tags in new places** (see *Fixed*): the contents of a tagged list or block in a list start on the line after the tag, and the tag of a set, a vec or an array is written.
- **YAML output quotes strings that read as dates or numbers** (see *Fixed*): `2024-03-15`, `0o17`, `0b11` and `1_000`, as values and as keys, were written bare.
- **`eu test` skips what has `requires-io: true` when it is run without `--allow-io`** (see *Fixed*): it was run.
- **The type checker finds more mistakes** (see *Fixed*), so `--strict` can fail on code that passed: a misspelt type name, a condition that is not a boolean, a wrong argument to `lookup`, a function annotated as something else, and a wrong call through a type alias.
- **A closed record type rejects extra fields in the type checker too** (see *Fixed*): `--strict` can fail on a value with a field that its annotation does not name. Add `..` to the type to allow more fields.
- **`T?` means null or `T`, and `T!` is new**: in an annotation, `T?` meant a `T` whose evaluation might fail, while `validate` and `as-spec` read it as null or `T`. It is now null or `T` everywhere, and `T!` is a `T` that may fail. Change `T?` to `T!` where the function can fail, as in `number → [a] → a!`. The prelude's `nth`, `lookup`, `lookup-in` and `parse-as` now have `T!` types. Warnings write `T | null` as `T?`, and `to-data` gives `[:t-partial, T]` for it and `[:t-fallible, T]` for `T!`.
- **The operands of the prelude's operators are type checked** (see *Fixed*): `--strict` can fail on `1 + "a"`, on an operand that may fail, such as `nth(0, xs) + 1`, and on the result of an operator that is used as another type.
- **The bodies of functions without annotations are type checked** (see *Fixed*): `--strict` can fail on a mistake in one that it passed over before.
- **An open record type that does not end is an error**: `s"{a: number, .."` was accepted.
- **TOML output of anything but a block is an error** (see *Fixed*): a list or a number was written bare, with exit code 0. `render-as(:toml)` follows the same rule.
- **The keys of a TOML or EDN input or import with no name are names in scope** (see *Fixed*), as those of YAML and JSON are. One called `map`, for example, takes the place of the prelude's `map` in what reads it.
- **A second value after a number, `true`, `false` or `null` on a line of JSON Lines is an error** (see *Fixed*): `1 2` was read as the string `1 2`.
- **`eu` warns about mistakes in metadata and about an expression at the start of a file or block** (see *Fixed*): these passed in silence, so `eu check --strict` can fail on a file that it accepted.
- **`deprecated: false` means not deprecated** (see *Fixed*): it marked the declaration as deprecated.
- **An unknown `associates:` value is ignored, with a warning** (see *Fixed*): anything but `:left` was taken as `:right`.
- **`meta` does not show `associates:` and `verify:`** (see *Fixed*): `eu` uses them up when it reads the file, as it does `precedence:` and `target:`, which were hidden already. On a block they, and the other keys that `eu` reads only before a declaration, are your own, so `meta` now shows them there.
- **`random.int` refuses a bound that is not a whole number above 0 and below 2^64** (see *Fixed*): 0, a negative number and a fraction were taken as 1, so the result was always 0. `random.choice` of an empty list gives the same error.
- **`seq` and the functions that use it find an error in any built-in** (see *Fixed*): `seq(1 % 0, 5)` was 5, and is now the error that `seq(1 / 0, 5)` already was. The type predicates do too: `number?(1 % 0)` was true and `list?(1 % 0)` false, and both are errors.
- **`eu doc --check` fails when a doc string gives a call that differs from the definition** (see *Changed*): `` ` "`f(x)` - …" `` on `f(x, y)` now exits with 1. A file that does not parse is an error for `eu doc` in every mode; it documented what it could read.
- **`eu doc` lists declarations marked `:suppress`**, and `--check` counts them (see *Changed*).
- **The prelude's own helpers can no longer be called** (see *Changed*): names such as `__take` and `_block`, which were never documented, are now `:internal`.
- **`eu doc --prelude` and `--output-dir` do not take a file** (see *Changed*): one that was named was ignored, and is now a usage error.

### Changed

- **`eu doc` documents every declaration but `:internal` ones** — a declaration marked `:suppress`, every operator in the prelude among them, was left out of the pages and of the coverage that `--check` reports, which said 100%. A doc string that held `{` or `}` was dropped, and one that began with its own signature showed it twice.
- **The prelude reference shows the parameters of every function** — a function defined without them, or as an alias of a built-in, was listed by its bare name; the signature now comes from its doc string. `eu doc --check` compares each such signature with the definition, and 24 in the prelude are corrected.
- **One generated table of operator precedence** — the [Operator Precedence Table](docs/reference/prelude/operators.md) is made from the prelude, and the hand-written tables that disagreed with it and with each other now link to it. `eu doc --check --output-dir DIR` fails if a page in `DIR` is out of date.
- **The prelude's helpers, such as `__take` and `_block`, are `:internal`** — they were `:suppress`, so a program could call them.
- **`eu doc --output-dir` writes only the prelude's pages**, and says so if a file is named with it or with `--prelude`; the file was ignored.
- **A merge combines the metadata of both blocks** — `left right`, `left << right`, `merge(left, right)` and `deep-merge(left, right)` give the result all the metadata of both, key by key, and the right's wins, as its values do. When both blocks had metadata, `left right` kept only that of the left and the others only that of the right; when only the right had any, `left right` dropped it. Every layer counts: a doc string on a declaration no longer displaces a `//` on its value. Metadata that is not a block cannot be combined, so then the right's stands alone, or the left's if the right has none. `e //<< m` merges `m` into the metadata of `e`, so that metadata now has any metadata that `m` itself has, as with `e // m`. Combining evaluates the metadata, though not the values in it. So merging two blocks whose metadata refers back to themselves, such as `a: { x: 1 } // b` and `b: { y: 1 } // a`, never finishes. A loop that merges in a block with metadata written out at each step, such as `st ({ a: 1 } // { step: i })`, can use memory that grows, as it already could with `<<` and `merge`.

### Fixed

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
- **More arguments are type checked** — the conditions of `if`, `then` and `cond`, both sides of `and` and `or`, the key and block of `lookup` and `lookup-in`, and references in an interpolated string.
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
- **Type checking monadic blocks nested in each other's values does not double with each level** — 18 levels took over 20 seconds (`docs/superpowers/reports/2026-12-26-inputs-out-of-proportion.md`).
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
- **Strings with unclosed interpolations do not slow the parser** — each one looked ahead through the rest of the file.
- **Git imports check what they pass to `git`** — a `git` URL or `commit` that began with `-` was read by the `git` command as an option, and a `commit` could name a file or branch in the cached clone. The URL and commit may now not begin with `-`, a commit may not name a place in the cache outside its own directory, and the path must stay within the repository. An `ext::` or `fd::` URL, which runs a command or reads a descriptor, is refused whatever git's own configuration says, and an HTTP or HTTPS clone that stalls for a minute is given up.
- **An anaphor numbered too high is an error, not a crash** — `_300000000` or `"{300000000}"` made a function of that many parameters, and `eu` ran out of memory. The highest number is now 254, the most parameters a function can have. A negative number, as in `"{-1}{2}"`, was an internal panic and is now an error too.
- **A long string or a large width in a format spec no longer panics** — `%s` of a string longer than 65,535 characters stopped with an internal panic, as did a width or precision above 65,535. The string is now written, and the width is an error.
- **A timestamp out of range is an error, not a panic** — a number of seconds too large for a date, in a conversion from an epoch time, stopped with an internal panic. It is now `bad timestamp`.
- **The heap limit holds within one built-in call** — nothing is collected while a built-in function runs, so one that builds a long list, such as `str.letters` of a long string or `arr.indices` of a large array, could take all the machine's memory whatever `--heap-limit-mib` said. A call that itself allocates more than the limit, and takes the heap to twice the limit, now stops with `heap limit exceeded`, as does one that asks for a single object larger than the limit. Garbage left by earlier calls, or by what a call evaluates, is now collected as soon as it presses on the limit rather than some steps later.
- **Nested brackets parse in linear time** — at each bracket such as `⟦` the parser read ahead to its close, to tell a block from an expression, so nested ones cost their depth times the length of the text: 9,000 around a 2 MB file took over half a minute. One pass over the text now settles them all.
- **`par-map` of a value nested too deeply is an error, not a crash** — copying the value to or from a worker overflowed the native stack. More than 10,000 levels of lists and blocks now stops with `the value is nested too deeply`, located at the call.
- **`par-map` no longer uses up a stream its function returns** — when a function gave back a stream (such as a `jsonl-stream` import) that it did not make itself, alone or inside a list or block, and the work was not shared among processes, a later reader of that stream found only its first element, or failed. The stream can now be read again.
- **`par-map` frees memory as it goes** — nothing it made was freed until it returned. A large one usually holds much less at its peak, but takes longer if it returns records: up to 27% in the slowest case measured (`docs/superpowers/reports/2026-12-30-cx-par-map.md`). One whose results come to more than `--heap-limit-mib` stops at the limit rather than at twice it.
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

### Added

- **A datetime can be turned into text** — `t"2024-03-15" str.of`, and a datetime in an interpolated string or formatted with `%s`, were errors. Each now gives `2024-03-15T00:00:00+00:00`, the text that `cal.format` and output write.
- **`without-meta(e)`** — `e` with every layer of its metadata removed: doc string, `:suppress`, YAML tag and any other. `e // {}` only adds a layer, and leaves the rest for `meta`, a merge and output to find. It takes any value, and metadata on the values inside a block or list stays.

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
- **Rendering a large block is linear in its size** — JSON, YAML, TOML, EDN and eucalypt output copied a block's entries rendered so far, values included, on every key and value, so a 20,000-key block took about 25 s to render and a 100,000-key one over a minute. The entries are now moved rather than copied: the 20,000-key block renders in about 0.6 s (`docs/superpowers/reports/2026-12-21-block-render-quadratic.md`). Output is unchanged.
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
- **Linear algebra (EXPERIMENTAL): `linalg.rref`, `linalg.rref-tol` and `linalg.solve`** — a new `linalg` namespace, marked EXPERIMENTAL (names and results may change), written in eucalypt on the `arr` functions. `linalg.rref(a)` reduces a matrix to reduced row echelon form by Gauss-Jordan elimination with partial pivoting and gives `{ rref, pivots, rank }`: the pivots are 0-based column indices, each pivot column of `rref` is exactly a unit column, and the rows after `rank` are exactly zero. An entry counts as zero within 0.000000001 times the largest magnitude in the matrix; `linalg.rref-tol(tol, a)` sets an absolute tolerance instead. `linalg.solve(a, b)` gives `{ status, x, free }`: `status` is `:unique`, `:underdetermined` (then `free` lists the free variables and `x` is the solution with them 0) or `:inconsistent` (then `x` is `null`). Its pivots use a tolerance relative to the largest magnitude in `a` and its consistency check one relative to the largest in `a` and `b` together, so a large right-hand side such as `[1000000000000]` solves correctly. An infinite or NaN entry, or an elimination that overflows, is an error naming the function called. On a generated 834 × 943 system with redundant rows, the reduction takes about 8 s where a hand-written eucalypt Gauss-Jordan function takes about 57 s (measured-single; `docs/superpowers/reports/2026-12-09-linalg-rref-performance.md`).
- **`set.min`, `set.max`, `set.pop-min` and `set.pop-max`** — the least or greatest element of a set, and `[elem, rest]` with `rest` the set without it, each in O(log n) and an error on an empty set, as `dict.min` and `dict.pop-min` are. A worklist kept as a set can take its next element with `pending set.pop-min` instead of `pending set.to-list head`, which walked and boxed the whole set at every step. On an 8,100-state grid search, `set.pop-min` took the walk from 1.58 s to 1.02 s (measured-single, `docs/superpowers/reports/2026-12-09-set-pop-min-worklist.md`).
- **`result-def` infers more aliases, and `→ _` in its annotation infers the alias**: `` ` { result-def: "State"  type: s"vec → number → _" } `` types the parameters and registers `State` as the type inferred for the body, with each parameter at its annotated type, so the record the function builds need not be written out. `_` is allowed only as the final return type of a `result-def` binding's `type:`; elsewhere it is an error. Callers see the inferred return type (`vec → number → State`), so a caller misusing the result warns, wherever it is in the block; this can fail `--strict` on callers that passed before. A function carrying `result-def` with no `type:` keeps type `any` for its callers. `result-def` on a function annotated `→ any` now warns that it registers nothing, where it used to register `any` silently. Without a `type:` annotation, `result-def` now captures the function's inferred return type even when no parameter is used as a block, so `` ` { result-def: "State" } `` on `state(v, n): { kind: :state  size: n }` registers `State` and annotations using it are checked; the function's body is now type-checked, and an annotation through the alias warns on a mismatch, either of which can fail `--strict`. A body inferred as `any` registers nothing and warns, as a non-function binding always did, and the warning suggests a `type:` annotation.
- **`round` and `trunc`** — `round(x)` is the integer nearest to `x`, with a half rounded away from zero (as Rust's `f64::round` does, not to even): `round(2.5)` is 3 and `round(-2.5)` is -3. `trunc(x)` is the integer part of `x`, truncating towards zero: `trunc(-2.7)` is -2. An integer argument is returned unchanged; a result within the 64-bit signed integer range is an integer, and a float beyond that range, which is already whole, is returned as it is.

### Changed

- **Overriding a few fields of a block is cheaper** — when both blocks' entries are already evaluated, as they are for block literals and earlier merge results, `st { a: x }` now merges them natively instead of walking both blocks in interpreted code. Overriding one field of a four-field block took 3.9 times the steps of building it afresh and now takes 1.5 times (about 2 times in wall time; measured-single, `docs/superpowers/reports/2026-12-09-merge-fast-path.md`). Results, key order, metadata, laziness and errors are unchanged.
- **`update-value`, `set-value` and `update-value-or` are cheaper** — each rebuilt every field of the block, through `map-kv` or a fold, to change one; for a symbol key each now merges a single-key block into it, as `b { k: v }` does. On a 4-field block, evaluation steps per loop step fall from 759 to 305 for `set-value`, from 791 to 472 for `update-value-or` and from 546 to 472 for `update-value` (measured-single; `docs/superpowers/reports/2026-12-08-update-value-merge.md`). Most of what remains for `update-value` is the `lookup-or` that tests for the key. `update`, `merge-at`, `deep-merge-at` and `alter` (except at its last key) are built on them and gain the same. `alter-value`, which never needs the old value, keeps its pass over every field and stays lazy, and `alter` uses it for the last key of its path; a key that is not a symbol, and `group-by`, whose keys can be anything, keep the old pass too.
- **`set.union` of a small set into a large one is cheaper** — it rebuilt the paths through the large set to every element of the small one, even when they were all members already, so a loop of `big set.union(small)`, `big ∪ small` or `set.union(big, small)` did several times the garbage collection of the same loop of `set.add`. The parts of the larger set that gain nothing are now shared, whichever operand it is, so such a loop costs no more than the `set.add` loop. `dict.merge-with` shares the parts of the larger dict that the other does not touch in the same way. Results are unchanged (measured-single; `docs/superpowers/reports/2026-12-08-set-union-sharing.md`).
- **An inlined argument used once inside a lambda is computed once** — when the compiler inlined a call whose argument was used once, but inside an inner lambda, it copied the argument into that lambda, so it was recomputed on every application. Such an argument is now bound once and shared, unless it is cheap to copy or is itself a lambda. Results are unchanged.

### Fixed

- **A block passed to a function checks against a closed record parameter when its field types are subtypes of the parameter's** — `g({ index: [1, 2] })` against `{ index: [number] } -> number`, or `m({ edge: :w })` against `{ edge: :n | :w } -> number`, warned `expected {index: [number]}, found {index: (number, number), ..}`, failing `--strict`, though a tuple is accepted as a list and a symbol as a union containing it at top level, and the same block checked against the same type as an annotated binding. A call argument now gets depth subtyping on record fields, through nested blocks, blocks in a list literal (`[{ edge: :w }]` against `[{ edge: :n | :w }]`) and catenation. A field of the wrong type, and a field the closed record lacks, still warn.
- **`filter`, `concat`, `group-consecutive` and `uniq` run in constant stack** — `filter` (and so `remove` and `find`) entered one more nested evaluation for each rejected element before it produced the next kept one, and `concat` (and so `mapcat` and `cross`) did the same for each empty sublist, so a long unbroken run of them grew the stack, and the heap, in proportion to the run: `range(0, 400000) filter(_ < 0) count` reached a stack depth of 400,012. `group-consecutive-by` (and so `group-consecutive` and `uniq`) recursed once per element of the list, so `range(0, 400000) uniq count` reached 2,400,005 and 51,234 heap blocks. All now skip by a direct loop and stay at a depth of under 30, in about 1,000 heap blocks, however long the list or run, and take fewer evaluation steps over such runs: up to 22% fewer for `uniq` and `group-consecutive`, and up to 7% fewer for `concat` (measured-single, release build; a `filter` that keeps every element takes up to 2.5% more, see `docs/superpowers/reports/2026-12-14-filter-cell-frames.md`). For `filter`, `concat` and `uniq` the heap stays steady whether the result is counted, filtered again or walked by a strict recursive loop, with the pre-compiled or the source prelude (but see *Known limits* for `group-consecutive`). Results are unchanged. A kept element is still produced without testing later ones, and infinite lists still work with `take`; `group-consecutive` and `uniq` are now lazier, producing a group's first element without first comparing it with the next, and an error from the key function inside `group-consecutive-by` no longer carries the `while evaluating (outermost first)` note (see *Upgrade-visible changes*). This lifts a known limit listed in 0.16.1.
- **A stray colon or backtick after an empty declaration body is a parse error, not a crash** — `x: : 1`, `{ x: : 1 }`, `:` followed by a backtick, and `x:` followed directly by a backtick made the parser drop the first declaration and abort on an internal assertion, in `eu`, `eu check` and the language server. The first declaration is now kept with its empty body, and the stray part is reported as `malformed declaration head` (or the empty body as `empty expression where a value was expected`) at its source location. The label of a `malformed declaration head` error now covers only the malformed declaration, where it ran on over trailing blank lines and the head of the next declaration. `eu check` no longer adds `internal compiler error: variable 'x' references an eliminated binding` after the parse error for a declaration with an empty body (`x:`).
- **A lazily built list no longer keeps the part already walked alive while its rest is evaluated** — when a thunk is evaluated, the record that stores its value back held the whole frame the thunk was reached from, and through that frame's parent and its other slots, data the thunk no longer needed. A list built by a loop that keeps an element and then skips a long run, as `filter` does, so held every cell of the run until the run ended: `cons(0, range(1, 100000)) filter(= 0) count` peaked at about 1.7 times the heap of the same at 25,000, and a hand-written filter or de-duplicating loop at up to 4.9 times (measured-single; `docs/superpowers/reports/2026-12-14-update-weak-slot.md`). The record now names only the slot it writes, and the garbage collector drops it when nothing else can read that slot, so such walks run in a steady heap. Results and laziness are unchanged.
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
- **A loop counter merged into loop state no longer keeps earlier states alive** — an evaluated number, string or symbol passed to a function was passed as a reference into the caller's frame, so a block built from a loop counter and merged into the loop's state kept every earlier version. Such arguments are now passed by value, so the loop runs in a steady heap of about 1,030 peak heap blocks however many steps it takes (measured-single; `docs/superpowers/reports/2026-12-04-merge-retention.md`). This lifts the part of 0.16.2's known limit about a merged field computed by a call, such as `st { a: upd(i) }`.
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

- **Merging blocks in a loop no longer keeps every earlier version alive, when the merged fields don't refer to loop state.** Each merge (`st { a: 1 }`, `merge`, and deep merge with `<<`, with or without metadata) built its result in a frame that still held both operands, so a block threaded through a loop of merges kept every earlier version reachable. Results are now built without the operands' frames. Live heap for 100,000 merges falls from 565 MiB to 15 MiB, the same as building the block fresh, at a cost of 3 evaluation steps per merge (measured-single; `docs/superpowers/reports/2026-12-04-merge-retention.md`).
- **`nub-by` is linear for number, string and symbol keys** — it kept its seen keys and its result by appending to lists and scanned the seen keys on every element, so its cost grew with the square of the list's length (about 120,000 evaluation steps per element at 4,000 elements). Those keys now go in a set and the result is built in reverse, at a constant 311 steps per element (measured-single; `docs/superpowers/reports/2026-12-04-nub-by-linear.md`). Results, order, equality, and what is evaluated and when are unchanged. Keys other than numbers, strings and symbols (lists, blocks, booleans, `null`, datetimes, …) are still compared one by one with `=`, so that only the parts of a key that `=` needed are evaluated.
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

- **`dict.merge-with-strict` is native** — same name and results, and the same evaluation order (`b`, then `a`, then the combined values in `b`'s key order), now the `DICT.MERGE_WITH_STRICT` intrinsic rather than a prelude fold. One edge case changes: `a` is now evaluated even when `b` is empty, so a non-dict `a` merged with an empty `b`, returned unchanged before, is now a type error, as it is for `dict.merge-with`. It runs in constant stack however large `b` is, and on the counting benchmark takes about half the time of the fold, level with the lazy `dict.merge-with` (measured-single, `docs/superpowers/reports/2026-11-18-native-merge-with-strict.md`).
- **Variable reads no longer build a discarded error value.** The bytecode engine's variable lookups constructed an out-of-range error eagerly on every successful read; they now build it only on failure. Results and error messages are unchanged. Instruction counts on two lookup-heavy benches, including prelude compilation, fall by about 0.7–0.9 % (measured-single, callgrind, reproduced independently; wall-time change within noise; `docs/superpowers/reports/2026-12-03-resolve-ref-lazy-errors.md`).

### Fixed

- **`--statistics-file` failures are errors** — when the statistics file cannot be written (for example, its directory does not exist), `eu` now reports an error naming the path and exits 2, instead of printing a warning and exiting 0. A run that has already failed keeps its own exit code.

- **Lists built with `append`, `concat`, `mapcat`, `cross`, `combinations` or `map` no longer keep their consumed prefix alive while they are walked**, so they are walked in constant heap. Results, laziness and errors are unchanged. On 500,000-element lists, peak heap falls from 16k–108k blocks to about 1,100–1,300, and `combinations(2)` takes 8.4 s rather than 26.1 s (measured-single; `docs/superpowers/reports/2026-12-03-append-retention.md`).

- **A filtered list (`… filter(p?)`, and so `remove`) no longer keeps its input's consumed prefix alive**, so it is walked in constant heap as long as the predicate keeps an element every so often (a long unbroken run of rejected elements still needs stack in proportion to the run). Results, laziness and errors are unchanged. `range(0, 1000) combinations(2) filter(…) count` peaks at about 1,200 heap blocks rather than 85,000 and takes 9.6 s rather than 26.4 s (measured-single, against the `append` fix above; `docs/superpowers/reports/2026-12-03-append-retention.md`).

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

- **One engine: the HeapSyn tree-walk engine is deleted (BV1 Phase 4, eu-oufc)** — the bytecode engine has been the default since 0.12, and the eu-7oshh A/B study (`docs/superpowers/reports/2026-08-03-engine-ab-study.md`) found it at parity or ahead everywhere that mattered, so the fallback engine is gone. Output is unchanged; programs that already ran on the default engine run exactly as before. What you might notice: the engine-select environment variables **`EU_HEAPSYN` and `EU_BYTECODE` are removed and now silently ignored** — setting either no longer changes anything and raises no error, so a script or CI job that set `EU_HEAPSYN=1` to pick the old engine now runs on bytecode. `EU_PREDECODE=0` (byte-dispatch within the bytecode engine) is unaffected. Internally this removes ~8,600 lines — the tree-walk VM, its loader and the `HeapSyn` representation, the bc/hs differential tests and `cargo xtask engine-ab`'s live A/B run (`--check` and the ledger remain). Verified under `EU_GC_VERIFY=2`/`EU_GC_POISON=1` and the full test suite. Full detail: `docs/superpowers/reports/2026-08-06-eu-oufc-phase4-collapse.md`.

### Security

- **`webbrowser` bumped 0.8 → 1.2.4 for RUSTSEC-2026-0257** — `webbrowser` 0.8.15's handling of the Unix `BROWSER` environment variable allowed browser argument injection. Its only call site in eucalypt is `eu test --open`, which opens the generated test report in a browser; nothing else in `eu` launches a browser. The call is unchanged in 1.x, so `eu test --open` behaves as before.

## [0.14.1] - 2026-08-07

Maintenance patch release off the 0.14.0 tag, with one change backported from master (PR #1119).

### Changed

- **`par-*` no longer gates on a predicted-benefit element-count threshold (eu-2obtj)** — owner decision, 2026-08-04: `par-*` is already an explicit caller opt-in (writing it instead of the sequential form already says "fork this"), so the runtime should not second-guess that with a size heuristic. `DEFAULT_THRESHOLD` in `src/eval/stg/parallel/driver.rs` moves from 1024 to 2, so the only remaining count condition is the degenerate `n < 2` (nothing to parallelise); the AoC-2025 corpus findings that drove this (`examples/aoc25/PERFORMANCE.md`) showed the old 1024-element gate rejecting exactly the workloads where forking paid most — 185 heavy elements at 7.2×, 4 very heavy elements at 3.8×, both far below the threshold. Feasibility fallbacks (worker fault, per-element arena cap, single core, non-Unix) are unchanged; `par-*` remains advisory and semantically identical to its sequential form either way. `EU_PP_THRESHOLD` remains as a tuning/testing escape hatch. Measured fixed per-call fork overhead: ~2–3ms on macOS ARM64 (measured-single; `docs/superpowers/reports/2026-08-04-eu-2obtj-fork-overhead.md`), now documented in the prelude advisory and `docs/guide/parallelism.md` so callers can judge whether a cheap tiny list is worth forking.

## [0.14.0] - 2026-08-02

### Breaking changes

Three changes in this release can turn a program that succeeded under 0.13
into one that fails. Read these before upgrading.

- **`eu -x toml` on data containing a null now exits 1 where it previously succeeded (eu-1tkk.7.28)** — TOML has no null, and the emitter rendered one as `""`, so `{ a: null b: "" }` produced two identical empty strings: indistinguishable to any reader and on re-import. It is now `error[EU-RENDER-UNREPRESENTABLE]: cannot represent this value in TOML output: TOML has no null; every key must have a value`, exit 1, and the partial document is discarded rather than flushed. **Any pipeline exporting nullable data as TOML and treating exit 0 as success will now fail.** To keep a successful export: give the key a value the format can carry, or drop it from the block before rendering; alternatively render to a format that has a null — `-x yaml` and `-x json` both do, and `-x edn` renders it as `nil`. Erroring was chosen over TOML's own idiom of omitting the key because omission is lossy in eucalypt terms too (re-import yields a *missing* key, so `data.a` becomes a lookup failure rather than null) and it silently changes the document's shape. Nobody can have been relying on the old output correctly, since `""` was not distinguishable from a genuine empty string. Gated by `tests/harness/errors/216_toml_null.eu`, whose `exit: 1` is the load-bearing assertion

- **A bare scalar rendered as html now exits 1 with a diagnostic; it previously produced empty output and exit 0 (eu-1tkk.7.24)** — a unit whose selected value is a scalar (`` ` { target: :main format: :html } `` over `main: 42`) wrote zero bytes and reported success, so a build step could write an empty file and see nothing wrong. html output renders *hiccup* markup — a list whose first item is the tag, optionally followed by an attribute block and then contents — and a scalar is not that, so the same document-shape check that replaces the block-root panic (see Fixed, below) now reports `error[EU-RENDER-SHAPE]: cannot render this document as html: the value to render is a single scalar, but markup output needs a hiccup element`, code **`EU-RENDER-SHAPE`**. **A script that rendered a scalar as html and checked only the exit code will now fail** — where before it silently produced nothing. To keep it working, build the value as hiccup markup and select it with a target or `-e`, or render to a format that accepts any shape (`yaml`, `json`, `text`). Gated by `tests/harness/errors/215_html_scalar_shape.eu`, whose `exit: 1` assertion is what turns "silently rendered nothing" into a failure

- **`state.exec` and `random.exec` are deprecated and now warn, so `--strict` fails a program that passed under 0.13 (eu-1tkk.2)** — upgrade-visible rather than strictly breaking: a type warning never affects stdout or the exit code unless `--strict` is passed. Both runners are redundant — `state.run(a, i).state` and `random.run(a, s).rest` say the same thing — and deprecating them makes `exec` mean execute-a-command everywhere, so they gain `deprecated` metadata here. Two supporting changes in the same work (see the EF1 entry under Added) are what let that metadata warn at all, and they are why a deprecation you *have* declared may start firing too: the deprecation checker previously matched only *bare* top-level variable references, so a `.`-lookup such as `state.exec` was unmatchable; and the shipped (blob) configuration built its injected prelude unit with an empty deprecation table, so `lib/prelude.eu`'s own deprecations — including the one this change adds for `random.exec` — would have been inert in the configuration users actually run. Consequently **`eu --strict f.eu` and `eu check --strict f.eu` now exit 1** on a file mentioning either runner where they exited 0 before. Plain `eu f.eu` is unaffected apart from the warning on stderr — stdout and exit 0 are unchanged — and `--suppress-type-warnings` silences it entirely (both verified). Migration: `state.run(a, i).state` for `state.exec`, `random.run(a, s).rest` for `random.exec`. Only those two paths match: `io.exec`, `do.exec` and a user's own top-level `exec` do not, and neither does a lambda parameter or a local block that merely shares a deprecated namespace's name

### Changed

- **CI now runs all mode-sensitive test targets under both prelude modes, up from four (eu-1tkk.7.43)** — `lib/prelude.blob` is gitignored, so which prelude mode a `cargo test` target ran under was previously an emergent property of which job happened to list it. `harness_test.rs` and `wire_format_enforcement_test.rs` both named `diagnostics-blob-mode` as their blob supplier while that job never actually ran them, so their `cfg(prelude_blob_ok)` tests executed in **no CI job at all** — exactly the hole PR #1104 (eu-1tkk.7.21) landed in, its four new blob-mode tests passing locally and failing on both blob-less `Test Suite` jobs (ubuntu and windows). A new `scripts/blob-mode-tests.sh` derives the target list *from the tree* instead of an allowlist — mode-sensitive means a target spawns `eu` or is gated on `cfg(prelude_blob_ok)` — giving 17 targets (up from 4), each run through the existing `diagnostics-gate.sh` ratchet with an empty exclusion list. `gate_liveness.rs`'s supplier check now requires the job to *run* the target, not just build a blob, drops comments from its job-body scan (a comment naming a command was previously satisfying it), and checks that a blob job runs the sweep with markers matching this file's model. CI job names now state the mode explicitly: `Test Suite (source-prelude fallback, no blob)` and `Blob-mode cargo tests (all mode-sensitive targets)`, the latter setting `EU_REQUIRE_PRELUDE_BLOB=1` so a blob that silently failed to take effect is a red job rather than a green one. In passing, found and fixed a vacuous assertion: `test_config_matrix_blob_vs_source_prelude_byte_equal` compared `eu check --strict` runs, but `eu check` returns before `maybe_load_prelude_blob` runs, so `EU_SOURCE_PRELUDE` was a no-op for it in every configuration, and it was ungated besides — now drives the eval path and is gated on `cfg(prelude_blob_ok)`. Demonstrated against PR #1104's pre-fix head in a scratch worktree: with a blob, reverting the eu-1tkk.7.21 fix fails all four gated tests and the gate script reports the failure; the same revert without a blob leaves `cargo test --test harness_test` green at 546 passed with those four tests contributing nothing — master's prior CI state. Measured cost: +8m9s of ubuntu runner time (3m24s → 11m33s); wall-clock CI is unchanged since Test Suite remains the ~19-minute critical path. `docs/development/prelude-blob.md` documents the matrix and how to write a mode-sensitive test

- **The `stack trace:` diagnostic note is renamed to `while evaluating (outermost first):` (eu-1tkk.7.36)** — the old name is inherited from imperative languages and promises four things the list does not deliver: it is curated rather than the raw continuation stack (`--debug-trace` shows that), its entries mix two different kinds of thing (a declaration mid-evaluation vs. a named combinator boundary kept as context), laziness means the entries need not reflect the call nesting written in source, and the ordering (outermost-first, opposite to Python) was previously unstated. `while evaluating` is true of both entry kinds and the parenthetical states the ordering explicitly. Purely presentational: the JSON `trace` array is unaffected. While here, a bundled-library frame (e.g. the prelude) is now rendered as `in 'nth' (prelude)` rather than `in 'nth' at [prelude]:1439:3` — the precise line:column is useful to maintainers of the library but the user cannot edit or act on it and may reasonably think they are being asked to; a user-file frame is unaffected and still carries its `file:line:col`. Roughly 114 golden snapshots reblessed; see `docs/reference/cli.md` ("Error Traces") and `docs/reference/error-messages.md` for the updated reference text

### Added

- **The combined effect monad `do` (EF1, eu-1tkk.2)** — the headline feature of this release. A new `lib/do.eu` resource threads a `{ state, seed }` context over IO, so a single `{ :do … }` block can use IO, state and randomness together as native `do.*` actions instead of nesting three monads by hand. Import it with `` ` { import: "do.eu" } ``. A `do` action is `ctx → IO({value, ctx})` and `do-bind` composes over the existing `io.bind` — the context rides IO's value channel — so IO's world-token sequencing is reused untouched and the genuinely new code is `bind`/`return` plus three lift functions; every effect still lives in `io`/`state`/`random`, and `map`, `then`, `and-then`, `join`, `sequence`, `map-m` and `filter-m` are derived by `monad(do)`. The capability surface is `do.shell`/`shell-with`/`exec`/`exec-with` (io), `do.get`/`put`/`modify`/`query`/`lift`/`st` (state), `do.float`/`int`/`choice`/`rnd` (random), `do.pure`, the lifts `do.lift-io`/`lift-state`/`lift-random`, and the runners `do.run` (value *and* final context) and `do.eval` (value only) — with the `=!`/`%!` state lens operators usable inline through the terse `do.st` lift. **No new intrinsic, no engine change, and no desugarer change for `do`**: the existing monad-block machinery that `{ :io … }` already uses carries it. The design also deprecates the redundant `state.exec`/`random.exec` runners so that `exec` means execute-a-command everywhere, and two supporting changes were needed to make that deprecation warn at all — both described under Breaking changes above: the deprecation checker now resolves namespace-member paths such as `state.exec` (previously only bare top-level names matched; the new walk is resolution-based, tracking binder scopes and resolving each variable's de Bruijn index back to its binding frame, which also fixes a pre-existing false positive on a parameter shadowing a deprecated declaration), and `PreludeBlob` gains a `deprecations` table so the prelude's own deprecations reach the shipped blob configuration — a new `#[serde(default)]` field, and the only wire-format change in 0.14, taking `BYTECODE_WIRE_FORMAT_VERSION` from 7 to 8. Per the owner-approved design `docs/superpowers/specs/2026-07-24-ef1-combined-effect-monad-design.md`; documented in `docs/guide/monads.md` ("The combined effect monad"), with `docs/guide/state-monad.md`, `docs/appendices/cheat-sheet.md` and `docs/reference/agent-reference.md` updated. Gated by `tests/harness/203_ef1_do_monad.eu` (one pipeline exercising io + state + random, with `RESULT` computed from seven checks that assert the returned values, the threaded final **state** and the threaded final **seed** — two successive draws must match two draws through the `random` monad run directly), by `tests/blob_deprecation_test.rs` (`cfg(prelude_blob_ok)`, wired into the blob-mode CI job because the blob-mode harness jobs run `eu test`, which never reaches a `cargo test` integration test), by typecheck fixtures 113/114/115 — 114 being a precision guard whose six cases must all stay silent — and by 13 checker unit tests; all fault-injection verified, including the seed-threading gate

- **A runtime type-mismatch error now carries the type-checker's own findings for the same call, as secondary carets (eu-1tkk.7.40)** — the evaluate path's type checker runs in a *separate* `SourceLoader` (`run_type_checker*` in `bin/eu.rs`) with its own `SourceMap`, so a `TypeWarning` and the runtime error it foreshadows share no `Smid`; the only thing stable across both is the source text. `TypeWarning` gains an optional `CallSite { head, app }`, populated only for argument/overload mismatches via a new `emit_arg_mismatch`; `driver::warning_link` resolves those to `(file, byte span)` coordinates and indexes them while the check pass's map is alive; `Executor` then adds a secondary caret — carrying the checker's own `expected …, found …` — on each flagged argument of the call an error is blamed on, in both the human and JSON output. Matching is by byte-identical span, same file, against the error's primary label **or a frame of the curated stack trace** — the trace frames are what let a finding cross a call boundary, so in a four-file chain the caret still lands on the call in the root file even though the error is raised in the leaf. 11 of 214 golden diagnostic snapshots gain a caret on the argument responsible (e.g. `"not_a_list" sort-nums` now marks the receiver that supplied the string); none lose anything. A "see the type warning above" note was deliberately **not** added — outside notes/hints remit and unnecessary once the finding is carried onto the error itself; this also means `--suppress-type-warnings` needs no special case, since the checker does not run at all on the evaluate path under that flag, so no findings exist and errors are unchanged either way. A related case (eu-1tkk.7.39 — a specimen with no type warning at all, because the mismatching value comes from data rather than a literal) was investigated and found not tractable by this mechanism and left open; full evidence in `docs/superpowers/reports/2026-08-01-eu-1tkk-7-39-7-40-argument-blame.md`. Regression-gated by `tests/harness/errors/228_type_warning_argument_span.eu`, whose sidecar demands the finding text twice — once from the warning, once from the error — so severing either half fails it; fault-injection verified twice (an early return in `promote_type_findings`, and dropping `.at_call()` in the checker)

- **Process parallelism: `par-map`/`par-sum`/`par-max`/`par-min`/`par-concat` (eu-u9xj.6) — HIGHLY EXPERIMENTAL, macOS/Linux only** — a new advisory vocabulary for evaluating a map over independent elements in parallel worker processes. Each combinator is semantically identical to its sequential form (`xs par-map(f)` = `xs map(f)`, and so on): adding one is a pure performance decision, never a semantic one, and every result is round-tripped through the same serialise/deserialise codec on both the parallel and sequential paths so a program cannot behave differently depending on whether it forked. The mechanism is a POSIX copy-on-write `fork()` — above a size threshold (1024 elements by default, `EU_PP_THRESHOLD`), with more than one worker (`EU_PP_WORKERS`), and only inside a host that has declared itself fork-safe (the `eu` CLI; not the language server, the WASM build, or the test harness) — so it does not exist on Windows: there, and everywhere the fork path declines or is not attempted, `par-*` transparently falls back to the identical sequential map, silently and correctly, with no error and no user-visible difference beyond the absence of speed-up (`EU_PP_TRACE=1` reports which path a call took, unix-only). `par-*` is strict (it forces the spine of `xs` and every result, unlike `map`) and `f` must be pure and return serialisable data — a function, an IO action or any other opaque value crossing the boundary is a boundary error naming the combinator and the value kind, on the sequential fallback too. New guide chapter `docs/guide/parallelism.md`; design and verification in `docs/superpowers/plans/2026-07-25-pp-parallelism.md` and the fork-safety spike `docs/superpowers/reports/2026-07-25-pp-fork-safety-spike.md`. Tested by harness fixtures asserting value-equivalence with `map`/`sum`/`max-of`/`min-of`/`concat` including metadata-carrying results, an out-of-process test that the COW-fork path is byte-identical to the sequential oracle on both engines under `EU_GC_VERIFY=2`, a GC-stress test that a collection occurring mid-map does not corrupt results, and a streaming-import boundary test that a merely-registered or partially-consumed lazy import does not disable `par-*`. Semantics may change without notice ahead of stabilisation

### Fixed

- **`eu -x html` aborted the process on any ordinary document (eu-1tkk.7.24)** — `eu -x html file.eu` with no target renders the whole unit, whose root is a block, and the markup emitter's state machine hit `panicked at src/export/markup.rs: unexpected block end event` — so **every default html invocation exited 101** with no diagnostic, no code and no location. A new `Emitter::unacceptable(&Event)` hook lets an emitter reject an event given what it has already received — document *shape*, where the `unrepresentable` hook added by eu-1tkk.7.20 is about a single value — and the markup emitter now reports `error[EU-RENDER-SHAPE]: cannot render this document as html: the value to render is a block, but markup output needs a hiccup element`, exit 1, with notes naming the hiccup form and how to select the markup value with a target or `-e`. Both `panic!`s in `markup.rs` are gone; the arms they guarded now drop the event and are unreachable behind the check. The mirror case — a bare scalar, which was exit 0 and zero bytes — is covered by the same check and is a **breaking change**, described above. **The coverage gap that let this survive**: there was no test of `-x html` of any kind, success or failure. Now `tests/harness/212_html_export.eu` pins the success path (exact serialised html for four hiccup shapes through `render-as(:html)`, which also covers the capture-emitter path) and `tests/harness/errors/214_html_block_shape.eu`/`215_html_scalar_shape.eu` pin the two failures. This diagnostic usually carries no source location and none has been manufactured: the document root events come from the render pipeline rather than a user expression, so the error's `Smid` is invalid and both traces are empty (confirmed with `EU_ERROR_TRACE_DUMP=1`); the sidecars say so explicitly and point readers at `171_yaml_large_uint.eu.expect` as the location-anchoring pattern instead. Fault-injection verified per guard, including a full pre-fix reconstruction (both guards off *and* the `panic!` restored) that reproduces exit 101

- **An integer above `i64::MAX` aborted the process on YAML or TOML export (eu-1tkk.7.20)** — `data.n` holding `9999999999999999999` panicked at `src/export/yaml.rs` with `number … is too large to represent as a YAML integer (max i64)`, exit 101, no location, no code, no trace, and a thread id that changed every run; TOML integers are signed 64-bit too and the identical input hit an `unreachable!` in `src/export/toml.rs`. `Emitter` gains `format_name()` and `unrepresentable(&Primitive)`, which the emit intrinsics consult before emitting any scalar, so the failure becomes `ExecutionError::UnrepresentableValue` carrying the machine's annotation and flows through the ordinary diagnostic path with a primary label, notes and a curated trace under the new stable code **`EU-RENDER-UNREPRESENTABLE`** (catalogued in `docs/reference/error-codes.md` and in `eu error <CODE>`). `OwnedCaptureEmitter` forwards both methods, so `render-as :yaml` is covered too — without that the guard would have had a hole. Erroring rather than coercing follows the eu-odkp reasoning: silently changing a number's magnitude on export means the document claims something the user never evaluated, and `json`, `text` and `eu` all carry the value fine, so YAML and TOML are the only formats with a limit here. Removing the abort exposed a second defect — the driver calls `stream_end()` on the error path, so `TableAccumulator` flushed a half-built document and `eu -x yaml big.eu > out.yaml` wrote `--- {}` into the file alongside the error; the accumulator now tracks `OutputDocumentEnd` and discards a document abandoned mid-render. Gated by `tests/harness/errors/171_yaml_large_uint.eu` and `211_toml_large_uint.eu`

- **EDN export silently corrupted large integers (eu-1tkk.7.23)** — `9999999999999999999` was exported as `10000000000000000000`: a wrong number, no panic, and nothing in the output to notice it by. The exporter fell back to `as_f64`. Fixed **losslessly rather than by erroring**, because EDN integers are arbitrary precision: `Value::BigInt` now emits the exact digits with EDN's `N` suffix, and an integer that fits `i64` keeps the plain form. `num-bigint` becomes a direct dependency, already in the tree via `edn-format`, so no new supply-chain surface. The same `as_f64` pattern was audited across every exporter: json passes the `serde_json::Number` straight through, text and eu format it directly, and yaml and toml short-circuit on the eu-1tkk.7.20 range predicate before reaching it — **EDN was the last lossy one**, and the integer guidance in the error-code catalogue, which had claimed EDN was safe before it actually was, is corrected to match. Gated by `tests/harness/213_edn_large_integer.eu`, six checks feeding `RESULT`, including the `i64::MAX` boundary; the `t-edn-not-rounded` check is a substring test rather than a comparison against the suffixed form, because the first draft was satisfied *by the bug* (which emitted no `N` suffix)

- **A write failure on the output stream aborted the process; `eu … | head` did too (eu-1tkk.7.25)** — every emitter's write path used `.expect`, so `eu -x yaml big.eu | head -2` panicked at `src/export/yaml.rs` with `failed to write YAML output: … BrokenPipe` and exited 101, and a genuine failure such as a full disk did the same with no diagnostic. The two are now separate `ExecutionError` variants and are handled differently: `OutputStreamClosed` (EPIPE) exits **0 silently** in all six document formats, because a reader closing the pipe is normal and not a failure; `OutputWriteFailed` renders `error: failed writing output: …` and exits 1. The non-IO `.expect`s on the same path — yaml and json serialisation, the eu renderer's UTF-8 decode, markup serialisation — become a new `RenderError::Serialisation`, since in those cases nothing is wrong with the stream: the document could not be turned into bytes. `stream_end` is where the document-producing emitters actually write, so `finish_stream` folds a failure there into the run's result rather than losing it because evaluation itself succeeded — that is how a truncated file gets reported as success. Verified that nothing in the tree depended on the old behaviour: no sidecar asserts 101 or 141, and `SIGPIPE`/`BrokenPipe`/`141` appear nowhere in `tests/`, `.github/`, `scripts/` or `xtask/`. Gated by `tests/broken_pipe_test.rs`, which drives the real binary per format, and by unit tests in `src/export/mod.rs` driving every emitter through a `Write` that fails with a chosen `ErrorKind` — the only way to cover the ENOSPC case at all, and what pins `OutOfMemory`/`PermissionDenied`/`WriteZero` as *not* broken pipes. Fault-injection verified per site; notably, **the first version of the end-to-end test could not fail for two formats** — it read a *line*, and EDN renders a document as a single line while TOML rendered the fixture as two, so restoring the pre-fix `.expect` left it passing; reading a fixed 64-byte prefix instead leaves over 200 KB unwritten in every format

- **A block key that is not text aborted the process on JSON, TOML or eu export (eu-1z503)** — `kv-block(1, "a")` and `block([[1, "a"]])` accept any key, and JSON object keys, TOML keys and eucalypt's own syntax all need text, so `as_str().unwrap()` in `src/export/json.rs`/`toml.rs` and an explicit `panic!` in `src/export/eu.rs` aborted with exit 101 on a numeric, boolean, list or block key. Not reachable through any importer — every importer normalises or rejects such a key, and EDN's `value_to_key` returns `InvalidBlockKey` outright — which is why it survived: the way in is the documented prelude constructors. `TableAccumulator::expecting_key` now exposes what the accumulator already knows, so the three emitters reject the key through the `unacceptable` hook added for eu-1tkk.7.24, reporting `error[EU-RENDER-SHAPE]: cannot render this document as JSON: a block key is the number 1, but JSON object keys must be text` with notes suggesting symbol keys or `str`. Reported rather than coerced to `"1"`, for the eu-1tkk.7.28 reason: a string key is not the key that was evaluated, and the difference survives into anything re-reading the output. **`yaml` and `edn` are deliberately unchanged** — both genuinely represent such keys (`1: a`, `{1 "a"}`) — and `tests/harness/217_non_text_block_keys.eu` pins that, so hardening the other three cannot quietly take these with it; `tests/harness/errors/218_json_block_key.eu`, `219_toml_block_key.eu` and `220_eu_block_key.eu` pin the three rejections. Fault-injection verified per site, and the injections themselves had to be corrected: deleting a `Primitive::Sym` or `Primitive::Str` match arm is a **no-op**, since those keys fall through to the catch-all and are still accepted — rejecting them *explicitly* is what makes 217 fail. That correction settled a real question too: the `Str` arm is live code, not dead, because `kv-block("a", 1)` emits a string key distinct from the symbol keys a literal block produces
- **`eu error EU-RENDER-SHAPE` described only the html shape case, not non-text block keys (eu-1tkk.7.46)** — eu-1z503 extended `EU-RENDER-SHAPE` to also cover a block key that JSON/TOML/`eu` output cannot carry as text, but updated **neither** catalogue — its commits touch `src/export/` and test fixtures only. `docs/reference/error-codes.md` was brought up to date later, by eu-v129i's release-notes pass; the `eu error` catalogue in `src/driver/error_codes.rs` still described the html case alone. Both catalogues now cover both cases, and a new unit test asserts the two files document the same set of `EU-*` codes — it cannot catch stale prose (the two are deliberately different in form: markdown with links vs. plain terminal text), but it catches a code added to one and not the other, fault-injection verified by deleting the `EU-RENDER-SHAPE` entry from one side

- **A lazy pipeline blamed the declaration that consumed a value, not the one that rejected it (eu-1tkk.7.34)** — given `xs: [1, 2, "three", 4]`, `step-one(l): l map(_ + 1)`, `step-two(l): l filter(_ > 0)` and `result: xs step-one step-two sum`, the caret landed on `step-two`'s `>`. That line is correct code: it neither introduced the offending `"three"` nor rejected it. The `+` in `step-one` is what rejects it, and is where 0.13.2 pointed. The bug is invisible on a one-line pipeline and appears only once a lazily built value crosses a declaration boundary before anything forces it. Root cause, established by bisection rather than inspection: `b70b27bd` (which gave `Update` continuations a force-site `Smid`) is **not** implicated — the fault reproduces unchanged at its parent — and neither is any property of the `Update` continuation itself, since in both engines a `Branch`/`FusedPrimopLeft` frame carries the same `Smid`. The sole cause is `e37b9996`'s decision to let the stack trace outrank the env trace, which is correct in general and is retained. What was missing is that a stack trace only *deserves* that precedence while its innermost user frame is genuinely the call site nearest the failure. `curate_stack_trace` now tests that: when one or more library frames sit **outside** the innermost user frame — further from the failure — the user did not call anything, a combinator such as `filter` or `map` invoked that frame as a callback while forcing a lazily built value. The frame is labelled with a new `FrameKind::Force`, the stack contributes no primary candidate, and blame falls to the env trace — the lexical scope of the code that actually failed. Library frames *inside* the user frame are the ordinary called-into-a-combinator shape and keep the primary, so `[1, 2, 3] foldl(+, "zero")` still blames `foldl`. The demand site stays in the rendered trace, where "this was forced here" is the one thing laziness makes genuinely informative. `FrameKind::Force` is a fourth value in the JSON `trace[].kind` field; consumers matching exhaustively will see it. Confined to `src/eval/error.rs` — neither engine is touched — and it shares its pass with eu-1tkk.7.38's identical-position collapse, keyed to the raw frame index so the two rules commute. Exactly one pre-existing golden snapshot moves: `042_map_non_list`, from the `+` inside an argument section onto the `map` call that actually failed. Gated by `tests/harness/errors/230_lazy_demand_site_blame.eu`, by `tests/diagnostics/corpus/lazy_demand_site.eu` (whose sole trace frame is `force`, making invariant (iv)'s `user`-or-`force` reading load-bearing), by narrowing `metadata_span`'s region from `2..3` to `3..3` so the invariant gate itself pins the opposing direction, and by six unit tests; all fault-injection verified on the default, `EU_HEAPSYN=1` and `EU_PREDECODE=0` engines in both prelude modes

- **The caret under a call covered the function's name, never the call (eu-1tkk.7.38)** — `n: xs foldl(+, 0) + 1` underlined the five columns of `foldl` where the thing that is actually under-applied is the eleven columns of `foldl(+, 0)`. Cause: one line of the shunting yard. When cook turned a juxtaposed call into an `App` it stamped the node with `f.smid()` — the *callee's* location — and discarded the argument tuple's own location in a `_` pattern, so an `App`'s span could never reach past the function name, in any diagnostic, ever. The fix mints the union: a new `SourceMap::merge` hands back a location spanning both operands (same file, real spans, first operand's annotation carried over), and `cook`/`shunt`/`form_apply` take the `&mut SourceMap` needed to call it. Doing the merge *after* precedence resolution rather than at desugar time is what makes it correct without re-deriving the parse: the callee is whatever the shunter decided it is, so `a.b(x)` widens from `a`, `f(a)(b)` widens twice, and a call spread over several lines widens to its closing parenthesis — all without the desugarer needing to see through a flat soup. An error *about the callee* is untouched: `text str.gsub("o", "0")` still underlines `str` alone, because the missing key is `str`'s, not the call's. 59 of the 213 golden diagnostic snapshots move, every one of them a primary or secondary label growing from a function name to the whole call — **no fixture's primary `file:line:col` changes**, only the extent. Sixteen fixtures newly appear in `DIVERGENCE.md` because of this change: an *unmasking* rather than a new blob-vs-source-prelude difference, since the two modes were already blaming different nodes (the `App` under the blob, the callee `Lookup` under `--source-prelude`) and those nodes previously shared a `Smid`, so the divergence had nowhere to show — the same family as eu-7x0r/eu-9wq0s. The shipped (blob) path is the one that widens. The settled figure on master is **29 of 215 fixtures**, tracked as **eu-1tkk.7.42**, and these sixteen are only part of it: the inventory stood at 4 of 213 until eu-1tkk.7.21 landed, which added ten of its own and closed one (`143_bitwise_float`) for a net 13. That rise has a different cause — a blob-path-only fix improves the blob rendering while `--source-prelude` correctly stays as it was, which is a divergence by construction. eu-1tkk.7.40 added none. These sixteen then take it from 13 to 29. Also fixed in passing: the VM's raw trace suppresses a frame whose `Smid` equals its predecessor's, which stopped suppressing once the callee node and the call node had distinct `Smid`s, printing a single call's frame twice; `curate_trace` now collapses consecutive frames that would *render* identically, keeping the innermost, so primary selection is unchanged. Gated by `tests/harness/errors/229_1tkk_7_38_underapplied_call_span.eu`, whose `.expect` pins the caret run to exactly eleven characters, by cook unit tests asserting the widened span for a simple and a chained call, by `SourceMap::merge` unit tests, and by the snapshot corpus; all fault-injection verified

- **Six IO-permission diagnostics lost their user call-site location under the shipped (blob) prelude (eu-1tkk.7.21)** — `072_io_fail`, `094_io_no_flag`, `106_io_check_fail`, `124_dbg_io_map`, `125_dbg_io_function_wrap` and `168_io_shell_missing_cmd` (three found from the plain default invocation the bead started from; re-verifying against each fixture's *designated* target, recorded in its `.snap` header, turned up three more that run their IO-permission path under a non-`:main` target). Root cause: a blob-mode prelude global carries a `Smid::global_slot(i)` identity (eu-1tkk.7.11) that is deliberately `is_valid()` (needed for blame classification) but resolves to no source position; `set_annotation`'s gate for updating `last_annotation` was `is_valid()`, so entering `io.shell`/`io.fail`/`io.check`'s global-slot-stamped closure clobbered the real user call-site `Smid` recorded moments earlier. `IoNotAllowed` is raised outside `ExecutionError::Traced`, so `to_diagnostic`'s trace-based rescue never runs and `last_annotation` was the only lever available. A new `Smid::is_source_location()` (valid **and** not a global-slot identity) is what `set_annotation` (both engines) now gates on, and both io-run drivers pass `last_annotation()` rather than `annotation()` into `IoNotAllowed`. **Blob-path only.** Checked directly against the released 0.13.2 binary: `--source-prelude` mode has no `Smid::global_slot` identity to clobber `last_annotation` in the first place, and already showed a *prelude* location there (`[prelude]:84:14`), not a user one — the eu-1tkk.7.8 prelude-suppression invariant then correctly drops a non-user-file primary label, so 0.14 showing no location under `--source-prelude` is unchanged behaviour, not a regression; the two modes were never at parity here. The four location-asserting regression tests are gated on `#[cfg(prelude_blob_ok)]` accordingly, `cargo test --release` verified green both with a blob present (gated tests run) and absent (gated tests compiled out, zero clippy dead-code warnings), and fault-injection verified in blob mode by reverting the `set_annotation` gate

- **`panic:` prefix dropped for library-raised errors; a misfiring head/tail note removed; `UnexpectedFunction` gains `EU-EVAL-TYPE` (eu-1tkk.7.33 / eu-1tkk.7.35 / eu-1tkk.7.37)** — three related fixes to `to_diagnostic` (`src/eval/error.rs`), batched because they touch the same file. (1) `UserPanic`'s `panic: ` prefix is meant to flag the user's own explicit `panic()` call, but the prelude raises its own errors through the same intrinsic (e.g. `nth`'s out-of-range check, `lib/prelude.eu:1435`); `to_diagnostic` now reuses `SourceMap::is_user_file` on the panic call site's `Smid`, so the prefix shows only when the call site is genuinely in a user file — `009_panic.eu`/`137_user_panic.eu` (direct user `panic()`) keep it, `nth(10)`, `parse-args` misuse and `validate` bad-spec (all prelude-internal panics) lose it. (2) The leading "head and tail require a list" note on `HeadOfNonList`/`TailOfNonList` is deleted: it misfired in four of six carrying snapshots (reached via `nth`/`map`/`++`, not `head`/`tail` directly) and was tautological in the other two; the conditional value-shaped notes that follow it (string `++`/`str.letters` advice, "wrap it: `[n]`") are kept. (3) `UnexpectedFunction` gains the `EU-EVAL-TYPE` code, joining the rest of the "type mismatch: expected X, found Y" message family it has belonged to since eu-1tkk.7.9 introduced the code but missed this variant — `ComparisonTypeMismatch`, which shares similar wording but a different message shape ("cannot compare incompatible types with '...'"), is deliberately left uncoded. 22 golden diagnostic snapshots reblessed (13 lose the panic prefix, 6 lose the head/tail note, 3 gain the code); `docs/guide/contracts.md`'s hardcoded `panic: validate: ...` example and `202_sv3_contract_bad_spec.eu.expect` updated to match. Fault-injection verified: reverting `src/eval/error.rs` to its pre-PR state fails all 22 snapshot fixtures with exactly the expected diffs

- **`NoBranchForDataTag` gains `EU-EVAL-TYPE` (eu-1tkk.7.44)** — eu-1tkk.7.37 added `UnexpectedFunction` to the code on the criterion "same message family as `TypeMismatch`" but left `NoBranchForDataTag` uncoded despite it sharing that exact "type mismatch: expected X, found Y" text and `display_expected_tags`/`display_data_tag` vocabulary. Investigated rather than assumed: it fires for a `.field` lookup on a non-block (`n.foo`), a case/branch table with no arm for a value's tag (a block passed to arithmetic), and — the most common trigger in practice — a prelude/native function's declared-argument-type check (`str.letters(42)`), all ordinary "wrong type" mistakes; it never fires for function values, which get the differently-shaped `CannotReturnFunToCase` instead, kept deliberately uncoded here. 16 golden diagnostic snapshots reblessed, each gaining only the code and its header bracket — no message text changes

- **A shipped library imported by filename was classified as user code, so a diagnostic could blame its internals for the user's mistake (eu-8a49h)** — `mark_resource_file` fires only for `Locator::Resource`, which needs an explicit `resource:` prefix; the ordinary form `{ import: "reflect.eu" }` yields `Locator::Fs`, and `read_fs_input` serves the baked-in resource *text* while leaving the locator `Fs`, so the file was never marked and `is_user_file` reported **true** for it. A frame inside a shipped library could then win `to_diagnostic`'s "prefer a user-file location" test and become the **primary label** — `[:t-record, 42] from-data` blamed `lib/reflect.eu:74`, excerpting thirty lines of library internals the user did not write and cannot change, with the user's own call site demoted to a `stack trace:` note; `data view(:not-a-lens)` likewise blamed `lib/lens.eu:17` and excerpted `view`'s body instead of naming the user's `view` call. `read_fs_input` now reports whether it fell back to a baked-in resource and `load_source` marks the file when it did. A library the user has genuinely **shadowed on disk** is deliberately *not* marked — at that point they are editing it and blaming a location inside it is exactly right — and both halves of that judgement carry their own unit test. Regression-tested by an error-harness case whose regex anchors on the `┌─` primary-label line rather than merely finding the file name somewhere in the output: before the fix the user's file still appeared in the trace note, so a looser pattern would pass either way and gate nothing. Found while implementing SV3 contracts (eu-u9xj.1), where the misclassification was mode-dependent and therefore easy to miss — in source-prelude mode the frame at the head of the stack trace happened to be a properly-marked *prelude* frame so blame landed correctly, while in **blob mode, the shipped path**, the head frame was a library frame and blame moved into the library

- **An invalid embedding in an *imported* `.eu` file aborted the process with a panic (exit 101) instead of producing a diagnostic (eu-mqlkv)** — three `.expect("failure translating import")` call sites in `src/core/desugar/rowan_ast.rs` (the `Unit` impl, the `Block` impl, and `rowan_declaration_to_binding`'s scoped-import loop) unwrapped the result of `translate_import`, so *any* `CoreError` raised while translating an import — an invalid embedding such as a malformed `s"…"` type annotation, an unsatisfiable `requires:` constraint — killed the process rather than flowing to the caller's codespan renderer. The asymmetry was the tell: the *same* malformed file diagnosed cleanly with exit 1 when evaluated directly, and panicked with exit 101 when imported. All three enclosing functions already return `Result<_, CoreError>` (the `Unit` impl returns `Err(CoreError::VersionRequirementFailed(..))` nine lines above the panic it replaced), so the fix is `.expect(…)` → `?` and the existing diagnostic path takes over. Regression-tested by four error-harness cases: one **per fixed site** (`206_mqlkv_import_bad_embedding` for the unit-metadata loop, `208_mqlkv_scoped_import_bad_embedding` for a declaration-scoped `` ` { import: … } ``, `209_mqlkv_block_import_bad_embedding` for leading metadata on a nested block) plus one covering a *non-annotation* `CoreError` variant through the same machinery (`207_mqlkv_import_bad_requires`, an unsatisfiable `requires:`). Fault-injection verified **per site**: reverting each `.expect` individually fails exactly the test for that site and no other, so no part of the fix can regress with the suite green

### Added

- **Structural contracts: `validate` and `ensure` guard the ingress boundary (SV3 / W16, eu-u9xj.1)** — a new opt-in `lib/contract.eu` resource turns a spec written as an ordinary `s"…"` type literal into a *located* account of what does not conform. `validate(spec, data)` is the reporting dual of `as-spec`: where `as-spec` collapses a type to a predicate and loses the reason, `validate` walks spec and value together carrying a path and emits one entry per mismatch — `{path, kind, expected, found}` with `kind ∈ {:type-mismatch, :missing, :unexpected, :length}` — as plain eucalypt data that can be filtered, grouped, counted or emitted like anything else. It is pure, and no *shape* of data makes it raise — however malformed, a non-conformant value yields violations rather than an error. Two things do still raise, neither about shape: a malformed **spec** (through `panic`, a distinct `ExecutionError` variant, so a schema typo cannot masquerade as bad input), and forcing a value the spec **names** if evaluating that value raises — the unavoidable flip side of spec-directed forcing, so `validate` is total with respect to shape, not with respect to evaluation. `ensure(spec, data)` returns the data **unchanged** on success — so it drops into a pipeline without restructuring the code around it — and otherwise raises the new `ExecutionError::ContractViolation`, code **`EU-EVAL-CONTRACT`**, whose notes are one rendered line per violation and whose primary label is the `ensure` call site under both prelude modes and is anchored by a regression assertion in `tests/harness/errors/201_sv3_contract_violation.eu` (the Rust/eucalypt marshalling boundary is deliberately strings, so the report's presentation lives in eucalypt where it is readable and harness-testable). Paths are format-independent and chosen to be readable at a glance — `servers[2].port`, `""` at the root, `'my key'` for a non-identifier key — but they are not eucalypt source: an indexed path does not evaluate as written, since `[2]` is a list literal and `servers[2]` reads as catenation (the guide shows the `(xs nth(2)).port` and lens translations). Forcing is **spec-directed**, taking ROADMAP §667-671's "cost paid only where written" literally: a record spec enumerates keys without forcing any value (so closedness detection is a key-set comparison, never a value forcing), `any`/`top`/type variables force nothing at all, and a spec is safe to apply to a value with expensive or diverging subtrees it does not name — gated by a harness test whose checks would raise or diverge under any regression in that discipline. `as-spec` and `match?` are untouched. Per the owner-approved design `docs/superpowers/specs/2026-07-26-sv3-structural-contracts-design.md`; new guide chapter `docs/guide/contracts.md`

- **The `t-*` projection carries record closedness (eu-u9xj.1)** — `[:t-record, <fields>]` gains a trailing boolean, so `s"{a: number}"` (closed) and `s"{a: number, ..}"` (open) are no longer indistinguishable at runtime. Named row variables collapse into the same flag (`open || !rows.is_empty()`), keeping type variables out of runtime data that no runtime consumer could interpret. This is the sanctioned **additive** growth of the versioned `t-*` surface (ROADMAP §717-724): `reflect`'s renderer reads the flag through an arity guard, so a hand-written two-element `[:t-record, {…}]` — an advertised use — keeps working and is read as closed. It fixes two pre-existing round-trip losses in `from-data ∘ to-data`: open records (`{a: number, ..}` previously came back as `{a: number}`) and literal string types (`"prod"` previously came back as `any`). The change is what makes a runtime validator able to report surplus keys at all, and it is why a spec literal now means the same thing statically and at runtime. `as-spec` is unaffected — it reads only the fields element. Adding the `CONTRACT_FAIL` intrinsic shifts `INTRINSIC_COUNT`, and the blob bakes global slots in as `INTRINSIC_COUNT + prelude slot`, so a pre-existing blob would otherwise pass the freshness check carrying an off-by-one slot map. No version bump is needed for that: eu-3skeg now hashes `src/eval/intrinsics.rs` into the blob source hash directly, so this class of staleness is detected mechanically rather than by remembering to bump a constant

- **`reflect.type-str` (eu-u9xj.1)** — the canonical `t-*` renderer, previously a local binding inside `from-data`'s block and so unreachable from outside, is now a top-level exported function: `type-str(td)` renders a tagged list to its canonical type-DSL string, and `from-data` is exactly that plus the type-data wrap. A runtime consumer walking `t-*` data needs it to name the type it expected, and type-data values do not render through `str.of`. Record rendering now matches `Type`'s `Display` impl exactly (no inner padding), which was previously invisible because `from-data` re-parsed and canonicalised the result

- **Prelude blame-table plumbing reaches the shipped (blob-based) release binary (eu-1tkk.7.11 Phase 2)** — `` ` :transparent ``/`` ` :boundary `` blame declarations (merged in #1051) now flow through to the pre-compiled `lib/prelude.blob`: `map`/`filter`/`foldl`/`foldr`/`drop`/`mapcat` are declared `:transparent`, `nth`/`head`/`tail`/`lookup`/`lookup-or` are declared `:boundary`; `cargo xtask prelude-compile` reconciles the desugar-time `BlameSpec` vocabulary into a new `PreludeBlob.blame: HashMap<String, FrameKind>` table. A new `Smid::global_slot`/`Smid::as_global_slot` pair reserves a disjoint sub-range of the `Smid` `u32` space for "which prelude global slot", stamped onto each blob global's reconstructed lambda form at the two blob-mode reconstruction chokepoints (`StandardRuntime::globals()`, xtask's bytecode pre-encode loop) instead of the historical `Smid::default()` — restoring enough identity for a blob-mode error trace to name the prelude combinator responsible, without resurrecting a raw xtask-sourced Smid that would index into the wrong `SourceMap`. `PreludeBlob::classify`/`slot_name`/`blame_for` give the Phase 2 frame classifier (eu-1tkk.7.12, not yet implemented) the trace-Smid → declared-blame-class lookup it needs. Verified live: the design spec's own flagship specimen (`xs nth(10)` on a 3-element list) now carries a global-slot Smid in its blob-mode trace that resolves to `nth`, declared `Boundary` — exactly the case `[prelude]:NNNN`-with-zero-user-frames was meant to fix. Load-time/build-time only; the VM tick/allocation hot path is unaffected. Bumps `BYTECODE_WIRE_FORMAT_VERSION` to v5 (stale-blob fallback to source-compile still applies to old blobs)

### Fixed

- **Error traces from the shipped (blob-based) binary named no library combinator at all, and could blame an unrelated user declaration for an error raised inside the prelude (eu-7x0r)** — two distinct defects in how prelude `Smid`s survive the blob, neither of them in trace *curation*: the classifier added in Phase 2 above was working correctly all along and its frames were being discarded downstream of it. (1) A `Smid::global_slot` identity deliberately has no `SourceMap` entry, and both trace renderers resolved names by indexing the `SourceMap` — `SourceMap::resolve_trace_entry` (shared by the raw `--debug-trace` and curated human traces) and `Executor::json_trace` (the `--error-format json` trace) — so every prelude frame in a blob-mode trace was classified and then silently dropped, and the named boundary combinator that is the centrepiece of a curated trace never appeared on the path that actually ships. A new `SourceMap::global_slot_info` gives both renderers a second resolution step for these identities; it is deliberately kept *out* of `source_info_for_smid`, so every primary-location selector keeps rejecting them (a prelude declaration site is never a valid primary label). Naming a slot needed no new data, but giving it a *location* did, since blob mode never loads prelude source: a new `PreludeBlob::binding_spans` carries each binding's declaration span in `lib/prelude.eu` (349 of 352 — the three misses are the `__build`/`__io`/`__args` pseudoblocks, which have no prelude declaration), and the prelude text (embedded in the binary regardless) is registered as a resource file lazily, only when a diagnostic is actually rendered, so the happy path pays nothing. Blob mode now emits `- in 'nth' at [prelude]:1386:1` where the source-compiled path emits `- in 'nth' at [prelude]:1391:3`. (2) `Ann` nodes are elided and `Lambda` annotations replaced at blob reconstruction, but `ArenaStgSyn::DirectApp` and `ArenaStgSyn::LookupLit` carry a `Smid` in a *data* field that the machine uses as a live annotation (`DirectApp` → the call-site annotation an `ApplyTo` continuation records; `LookupLit` → the location a failed lookup reports), and those were copied verbatim. They are indices into `xtask`'s own `SourceMap`: in a short map they merely fail to resolve, which is why the symptom presented as missing frames, but in any program whose own `SourceMap` grows past them they resolve against unrelated *user* declarations — on a 900-declaration fixture, `xs nth(10)` produced a primary label and two trace frames blaming arbitrary lines the user never called. `StgArena::rebase_baked_smid` now rebases both onto the enclosing global's slot identity, the one thing about them that is true at runtime; the plain `reconstruct_form` path (pretty-printer, `__args`/`__io` runtime overrides) is untouched, since those forms are flattened in-process and their `Smid`s are genuine. Gated by a structural invariant over the whole embedded blob (every `Smid` reachable from a prelude global is invalid or a global-slot identity, so a future arena variant carrying a `Smid` cannot reintroduce the class silently) plus end-to-end rendering and aliasing tests, and `SourceMap`/`StgArena` unit tests that run in blob-less builds too. Verified across all four configurations — blob and blob-less, bytecode and `EU_HEAPSYN=1` — and fault-injection verified once per defect. `EU_ERROR_TRACE_DUMP=1` now also reports the `SourceMap` entry count, which is the difference between "this `Smid` is meaningless" and "this `Smid` is meaningful but belongs to something else". Bumps `BYTECODE_WIRE_FORMAT_VERSION` to v6
- **In a unit with more than one binding, an error was blamed on the wrong declaration (eu-og3u6)** — the primary label and the curated trace anchor named the *first annotated declaration in the file* rather than the one that made the failing call, for every error raised anywhere after it. A three-line file was enough: `xs: [1, 2, 3]` / `pad0: 0 + 0` / `result: xs nth(10)` reported `pad0: 0 + 0` as the site of "index 10 out of range for list of length 3". Since essentially every real eucalypt file has several bindings, this was the common case, and it looked well-behaved while being confidently wrong — the label pointed at a real line of the user's own source, just not the responsible one. Root cause: the bytecode engine's `state.annotation` register had become sticky. eu-0lvf had guarded the `SeqBind` restore with `is_valid()` so that a `force` completing in synthetic code could not wipe a live call-site annotation before a deferred intrinsic argument check raised; but the render loop's per-item `force` is exactly such a synthetic frame, so once any binding's body established an annotation, the guard preserved it across the item boundary and every continuation created for every later binding was stamped with it. The HeapSyn engine, which restores unconditionally, was correct throughout — this was a pure engine divergence, and the fix converges the two (cross-engine differences across the 179-fixture error corpus drop from 16 files to 7). The restore is unconditional again; the location eu-0lvf recovered is preserved by a new, separate `last_annotation` register — the most recent *valid* annotation, monotone in execution time — carried on `ExecutionError::Traced` and consulted in `to_diagnostic` **only** after the error's own Smid, the stack trace and the env trace have all failed to yield a user-file location, so it can never displace a real frame. Added to both engines, which also gives HeapSyn a primary label it previously lacked on `090_bad_format_string`. Nine error fixtures lose a single-frame `stack trace:` note whose one frame duplicated the primary label exactly and existed only because of the leak. Gated by `tests/harness/errors/195_og3u6_trace_anchor.eu` (ten intervening bindings; the `.expect` regex pins the primary label's own `file:line:col` ahead of the `stack trace:` marker) and by `tests/diagnostics_trace_anchor_test.rs`, a 900-declaration fixture asserted on both engines and in both prelude modes — deliberately large, because no small fixture can see this bug. Both fault-injection verified against unmodified master
- **Adding or removing an intrinsic no longer silently produces wrong answers (eu-3skeg)** — the pre-compiled prelude blob bakes every prelude global in as `Ref::G(INTRINSIC_COUNT + prelude slot)`, so a change to the intrinsic catalogue shifts the entire global slot map; but the blob's freshness hash covered only `lib/prelude.eu`, which an intrinsic-adding change need not touch. A blob generated before the new intrinsic was therefore accepted as fresh with an off-by-N slot map, and the binary returned wrong answers with no warning at all — demonstrated during the SV3 work, where adding a `CONTRACT_FAIL` intrinsic made `eu -e '[1,2,3] map(inc)'` evaluate to `[0, 1, 2]`. The only mitigation was a doc comment asking future authors to hand-bump `BYTECODE_WIRE_FORMAT_VERSION` — a tripwire made of paper, since whoever forgets is by definition not reading it. `src/eval/intrinsics.rs` is now hashed into the blob freshness hash directly, so the invalidation is mechanical and no human step remains: the build emits `prelude blob is stale … run \`cargo xtask prelude-compile\`` and falls back to the source prelude, which is correct rather than merely slower. `build.rs` also now declares `rerun-if-changed` for the catalogue, without which cargo would never re-run the check at all. The constant itself is de-duplicated in the same change: it and the hash recipe were declared separately in `build.rs` and `xtask/src/main.rs`, kept in step only by a comment saying "MUST match" (two concurrent PRs then collided on bumping it within a single day), and now live once in `src/eval/stg/wire_format.rs`, which `build.rs` `include!`s and `xtask` imports. The single surviving `BYTECODE_WIRE_FORMAT_VERSION` was set to **7** by this change (in `5a9ef70c`, the consolidating commit — its first commit still carries the old 5, so checking this at commit rather than PR granularity misleads), absorbing the v6 bump eu-7x0r made to the two now-deleted declarations and reserving v7 for the SV3 contract field; it stands at **8** on release, bumped once more by EF1's blob `deprecations` field (eu-1tkk.2 — see Added, above), which is the only other wire-format change in 0.14. The version is for readers' benefit only, since the new hash recipe invalidates every pre-existing blob on its own. Enforcement is regression-tested by `tests/wire_format_enforcement_test.rs` (one definition of the constant; `build.rs` and `xtask` share it; the catalogue is in the rerun set; the embedded blob matches the working tree) and unit tests in `wire_format.rs`, all fault-injection verified — removing the intrinsic-table term from the recipe reproduces `[0, 1, 2]` exactly and fails three tests

- **The inliner duplicated a non-atomic argument across every use of its binder, making any recursive caller of a two-use helper exponential (eu-gua64)** — `beta_reduce` (`src/core/inline/reduce.rs`) substituted a call's arguments into the callee body with no occurrence count and no work-duplication guard. When the callee mentioned a parameter more than once, the argument *expression* was copied per occurrence, and separate copies become separate thunks that share nothing; when the argument was the caller's own recursive call, cost went from T(n) = T(n−1) to T(n) = 2·T(n−1). Pure user code, no prelude combinator involved, exponential on both the blob and source-prelude paths: `mymax(a, b): if(a > b, a, b)` with `mymax-of(l): if(l tail nil?, l head, mymax(l head, mymax-of(l tail)))` produced `mymax-of(TAIL(l))` twice verbatim in `eu dump inlined`. An argument is now substituted directly only when that duplicates no work — when it is *duplicable* (a variable, which already names one shared thunk; a literal; an intrinsic reference) or its binder occurs at most once — and is otherwise bound once in a `Let` wrapped round the reduced body, under a fresh name chosen disjoint from every free name in the body and in all the arguments, so the occurrences share a single thunk. The sharing bindings are never mutually recursive: each holds a call-site expression and no binding can reference a sibling, so the non-recursive reading of the group is correct rather than accidentally correct. The reduced application keeps the call site's `Smid` and the sharing `Let` carries the same one, preserving the user-call-site blame the 0.7.1 diagnostics work depends on (eu-1tkk.7 / eu-og3u6). Deterministic ticks on the reproduction (HeapSyn `-S`, machine-independent) — baseline exactly ×4 per +2 in N, i.e. 2^N; fixed exactly linear at +206 ticks per list element:

  | N | ticks before | ticks after | allocs before | allocs after |
  |--:|--:|--:|--:|--:|
  | 16 | 1,460,505 | 3,257 | 246,050 | 417 |
  | 18 | 5,835,325 | 3,669 | 983,356 | 459 |
  | 20 | 23,333,729 | 4,081 | 3,932,502 | 501 |
  | 22 | 93,326,469 | 4,493 | 15,729,008 | 543 |
  | 24 | 373,296,553 | 4,905 | 62,914,954 | 585 |

  The canonical `bench/{015..022}` suite is neutral-or-better on ticks, never worse. Re-measured independently at merge on deterministic VM ticks and allocation counts (`eu -S`, which are build-profile-independent): `hof_fold` −7.8% ticks and −17.2% allocations, `string_scale` −6.6% allocations, `lookup_curve` −0.7% allocations, `block_merge` within 75 ticks, and `import_export_yaml`, `import_export_toml`, `list_scale` and `io_loop` byte-for-byte identical — sharing removes duplicated thunk allocation rather than adding cost. (An earlier draft of this entry claimed −12.4% ticks on `lookup_curve`; the re-measurement puts it at −0.09%, so that figure has been corrected rather than carried into the release notes.) Regression-tested by `tests/harness/210_gua64_inline_arg_sharing.eu` (ten checks feeding `RESULT`, run under a wall-clock deadline that the duplicating compiler cannot meet) plus three `core::inline::reduce` unit tests pinning the reduced core shape, the no-over-sharing boundary, and the call-site `Smid`; fault-injection verified at four sites independently

- **`xs map(f) sum` — and every `data map(f) reduce` pipeline — was quadratic in list length (eu-wpswc)** — folding a lazily-*mapped* list was O(N²) while folding the same list directly was linear; neither `map` alone (`xs map(f) count`) nor the fold alone (`xs sum`) was affected, only the combination, because only a fold forces the mapped *elements*. `map`'s self-recursive call is written in catenation form (`map(f, l): if(l nil?, l, cons(l head f, l tail map(f)))`), so it compiles to a partial application plus an apply rather than a saturated self-call, and the `eager_args` countermeasure added for self-recursive call sites (eu-e3c3i) could not fire. Every recursion level then wrapped the function parameter in a fresh `Atom{Ref::L}` alias closure over the caller's frame — twice, once at the partial application and once in the PAP trampoline. Those alias closures are non-updateable, so the machine pushes no `Update` continuation for them and nothing ever collapsed the chain: resolving `f` at depth k walked 2k links. Fixed in the three argument-array builders (`machine::env_builder::create_arg_array`, `bytecode::machine::make_arg_array` and `make_arg_array_pd`) by passing an argument that names a *settled* slot — a lambda/PAP, or an `Atom` node, neither of which can ever change — straight through to the callee instead of re-aliasing it; update thunks keep their alias, so nothing that was memoised stops being memoised, and every other argument's representation is bit-identical to before. Deterministic VM ticks, fitting every measured point exactly: bytecode pre-decoded `0.875N² + 248.25N − 6` → `230.75N − 21`; byte dispatch `0.875N² + 259.25N − 10` → `241.75N − 25`; HeapSyn `0.875N² + 271.25N − 5` → `248.75N − 17`. Allocations were exactly linear throughout, before and after — this was re-evaluation, not re-allocation. The prelude's own victims `max-map`/`min-map` (`l map(f) max-of`) go from `0.5N² + 356.5N − 166` to `325N − 166` ticks. Regression-gated on tick *growth* rather than wall time (`tests/fold_over_map_growth_test.rs`, two arms, fault-injection verified at merge against each of the three dispatch paths independently) plus a semantics harness test (`tests/harness/221_wpswc_settled_slot_passthrough.eu`, sixteen checks all feeding `RESULT`). That injection also corrected a claim made while the fix was being written: the two clauses of the predicate are **not** separately gated. The `Atom` clause is — breaking it alone fails the thunk arm — but breaking the `arity > 0` clause alone leaves the whole suite green on all three paths, because a re-aliased lambda becomes an `Atom` node that the next level passes through, so the chain still cannot grow beyond depth 1. The `arity > 0` clause is a constant-factor saving (−1,599 ticks on the fixture's large lambda arm, −3,198 on its large thunk arm, identical on the byte and HeapSyn paths) rather than a second half of the complexity fix, and it is retained on that basis

## [0.13.2] - 2026-07-22

### Fixed

- **XML import silently dropped entity and character references in text content** — a regression since 0.12.0's quick-xml 0.25→0.41 upgrade (commit 8bad2841). The five predefined entities (`&amp;`, `&lt;`, `&gt;`, `&quot;`, `&apos;`) and numeric character references (`&#NN;`, `&#xNN;`) inside element text were discarded, and the surrounding text was split into separate trimmed nodes — for example `<r>a &amp; b</r>` imported as `["r", {}, "a", "b"]` instead of `["r", {}, "a & b"]`. Root cause: newer quick-xml emits entity/character references in text as separate `Event::GeneralRef` events rather than inline in `Event::Text`, and the import event loop's wildcard match arm discarded them. `src/import/xml.rs::parse()` now accumulates literal text and resolved references into one per-run string buffer and flushes a single trimmed text node at each element boundary, so the whole coalesced run is trimmed rather than each fragment individually — which is also what preserves interior whitespace either side of a reference. Attribute-value entity handling (eu-cgys) was unaffected. Cut as a maintenance patch off tag 0.13.1 while master had already moved to 0.14.0-dev; this entry ports the release to master's changelog (eu-odkp, PR #1045)

## [0.13.1] - 2026-07-20

### Changed

- **Pre-decoded bytecode dispatch is now the default execution mode (`EU_PREDECODE` default flip, Lever (a) Phase 2)** — mirrors how BV1 itself flipped from opt-in bytecode to opt-out `EU_HEAPSYN` in 0.12.0: unset or `EU_PREDECODE=1` now selects pre-decoded dispatch; `EU_PREDECODE=0` is the explicit opt-out, retaining the byte-dispatch path (the byte stream remains the on-disk/blob wire format regardless of dispatch mode); `EU_HEAPSYN=1` takes precedence over both, `EU_PREDECODE` being a no-op under HeapSyn. The retained byte-dispatch path is kept exercised through this release by a new `test-byte-dispatch-baseline` CI job (mirroring `test-heapsyn-baseline`), and its physical deletion (Phase 3) is deliberately deferred to 0.14 (eu-1hcw) so the `EU_PREDECODE=0` escape hatch survives the release that flips the default. Gated on two entry conditions, both closed first: the tick-parity tripwire caps halved (1.12→1.06 byte-path, 1.13→1.065 pre-decoded — a pure regression-tripwire tightening, distinct from the separate documented source-prelude handicap below), and a genuine single-mechanism 3-mode differential gate (byte-path/pre-decoded/HeapSyn agreement in one assertion, replacing two disjoint pairwise comparisons — see the test-infrastructure note below). Soak evidence at flip time: full `cargo test` green in all three engine configurations; 3-mode differential gate 26/26; tick-parity tripwire green against a genuinely blob-embedded binary in all three configs; `EU_GC_VERIFY=2 EU_GC_STRESS=1 EU_GC_POISON=1` full harness green in all three configs; fault-injection confirmed the opt-out is a genuinely independent code path (corrupting the pre-decoded dispatch's instruction ordinal broke only the default path, leaving `EU_PREDECODE=0` correct). No wall-clock performance claim is made here — the accompanying canonical-suite engine-ab session is recorded **measured-single**, not **measured-verified**, per `docs/superpowers/engine-ab/PROTOCOL.md` (background CPU load during the run did not meet the protocol's quiet-machine bar); a measured-verified confirmation is scheduled for a coordinated quiet window ahead of the Phase 3 deletion decision (eu-vcr8, PR #1031)
- **Test-infrastructure hardening across the 0.13.1 cycle** — the byte-path/pre-decoded/HeapSyn differential harness now asserts genuine 3-way agreement in a single mechanism (`assert_three_way`) instead of two disjoint pairwise comparisons, precisely localising which engine configuration diverges when a fault is found (#1023, eu-ntwg.3); the harness test verdict is now also gated on any `EXPECT FAILED` diagnostic appearing in captured stderr, closing a gap where a hardcoded `RESULT: :PASS` could mask a genuinely failing inline (`//=`/`//!`/`//=>`) assertion forever, plus a root-cause fix so `EXPECT FAILED` diagnostics reach the captured-output evidence at all rather than bypassing it via a bare `eprintln!` (#1025); `tests/harness/typecheck/`'s 111 fixtures are now also exercised on the plain eval path, not just `eu check --strict`, closing the coverage gap that let the eu-5q08 divergence above ship silently (#1026); the three GC-internal unit tests failing under `EU_GC_STRESS=1` were root-caused (test-assumption gaps interacting with the flag's own documented force-evacuate-everything behaviour, not GC bugs) and fixed, and `cargo test --lib` under `EU_GC_STRESS=1` is now CI-gated for the first time — previously only the harness-level stress jobs ran the flag, never the GC unit tests (#1032, eu-swbz); a frozen dual-engine golden-output corpus (174 harness sources, bytecode/HeapSyn confirmed byte-identical at capture time, ~67 KB) and the design note for HeapSyn's replacement as differential-testing oracle ahead of its eventual Phase-4 retirement landed and were owner-signed-off (2026-07-16) (#1030, eu-2sa6.14); the production capture tool and gating conformance-test suite that consume this corpus are tracked as follow-up work (eu-f35u)

### Fixed

- **A malformed `type:` annotation was a hard error under `eu check --strict` but silently discarded (exit 0, no diagnostic) under plain `eu` evaluation** — despite type checking running unconditionally on every invocation (per the documented contract). Three call sites in `core/typecheck/check.rs` and `driver/check.rs` (`extract_annotation`, used for ordinary declarations, and `parse_operator_overloads`, used for operator definitions whose `Meta` wrapper is stripped before the checker's normal per-node walk ever sees it) discarded the `parse_scheme` parse error via `.ok()?`, treating the annotation as though it were simply absent. Parse failures now surface as an `invalid type annotation: <parse error>` `TypeWarning`, flowing through the same unconditional warning pipeline as every other type diagnostic — visible on stderr under plain `eu`, promoted to a hard error under `--strict`, silenced by `--suppress-type-warnings`. Deduplicated by source location (`Smid`) so the same malformed annotation, which the checker's `Let` pre-seeding and synthesis passes each visit independently, is not reported twice. The prelude remains warning-free (`cargo xtask prelude-compile` unaffected; the prelude's cached type-check path discards operator-annotation warnings the same way it already discarded its primary check warnings). Regression-tested via `tests/harness_test.rs`'s `test_typecheck_004_invalid_annotation_eval_path_warns`, fault-injection verified (eu-5q08)
- **`eu check --strict` exited 0 despite a genuine parse error** — `check_annotation_syntax` (`driver/check.rs`) printed rowan parse errors (`eu check: parse error: ...`) to stderr via `eprintln!` but never counted them towards the exit-code decision, so a file that failed to parse at all could still report success. Found via `tests/harness/typecheck/038_literal_string_annotation_widens.eu`, which had contained unparseable inline syntax (`x: "hello" : "string"`) since its introduction, silently passing its `exit: 0` assertion for the wrong reason and never actually exercising its stated purpose (annotation widening). That syntax was never valid: `docs/development/gradual-typing-spec.md` §10 proposed and explicitly **deferred** an inline type-assertion syntax, but as double-colon `expr :: "T"` (which has its own dedicated parser rejection, `ParseError::InvalidDoubleColon`) — the single colon 038 actually used was never proposed anywhere and simply collided with declaration-head grammar. `check_annotation_syntax` now returns the file-level parse-error count alongside the annotation-syntax-error count, and `check()` treats a non-zero parse-error count as an unconditional hard error — like content-verifier errors, **regardless of `--strict`** — consistent with the plain `eu` eval path, which already aborts unconditionally on a parse error. 038 is rewritten to use the actual supported mechanism (a `` ` { type: "string" } `` metadata annotation on the binding, not inline ascription) and now asserts a genuine warning (passing the widened value to a `number`-typed function still warns), joining the eval/check parity harness's covered set instead of being an exit-0-only check. Regression-tested via a new `driver::check::tests` case exercising `check()` end-to-end for both `--strict` and non-strict, fault-injection verified (eu-3621)
- **HeapSyn's `evaluate_to_whnf` sub-evaluation propagated a caller-visible error before restoring caller state** — both `evaluate_to_whnf_impl` (used by BIF-triggered `force`, e.g. `debug::boxed_native`'s inner-field force, `block::collect_block_keys`) and the sibling `Machine::evaluate_to_whnf` (used by `evaluate_to_whnf_for_io`) propagated a sub-run's error via `run_result?` **before** restoring the caller's closure/continuation stack — the same latent ordering bug eu-apn7 already fixed on the bytecode engine (`exit_whnf_subrun`: restore state, then propagate). A BIF that swallows the force error (`debug.rs`'s `.ok()`, `block.rs collect_block_keys`'s `Err(_) =>`) would resume stepping on the truncated sub-run state instead of the caller's. Not observed in the current corpus, but HeapSyn is the differential-testing oracle until Phase 4 (eu-oufc) — a caller-state corruption bug in the oracle itself undermines byte-identical validation against the bytecode engine. Two Rust unit tests added mirroring eu-apn7's own regression-test structure, fault-injection verified independently for each site (eu-dy96, PR #1029)
- **`lib/prelude.eu` and `lib/lens.eu` now parse cleanly in tree-sitter-based editor tooling (zero ERROR nodes)** — the parser-equivalence audit's remaining blockers resolved across three PRs (eu-2sa6.17): a missing immediate-adjacency check plus two independently drifted operator/identifier-character-set copies in the external scanner's declaration-boundary lookahead (`scanner.c`'s `at_declaration_start()`), which had been silently corrupting the *preceding* declaration's value rather than raising a visible error, not — as first suspected — a "prefix collision" (#1033); `unit_metadata`'s block form gaining permission for trailing soup content (`{ :for x: 42 }.(x)`-shaped block-dot access) plus a companion missing `\` in `grammar.js`'s `OPER_CHARS` (#1034); `bracket_expr` wired into `declaration_head` (`⟦x⟧:`/`⌈[x]⌉:` notation), string-interpolation content broadened to a comma-separated `$.soup` (the row-polymorphic `{..r}` type-DSL idiom), a brace-aware `format_spec` (nested `{ }` no longer confused with the interpolation's own closing brace), recursive destructuring through `list_pattern`/`cons_pattern`/`block_pattern` (multi-head cons, nested lists, nested blocks), and Letterlike Symbols (U+2100–U+214F, e.g. `ℕ`) added to the identifier character class (#1036). Corpus divergence: 30 → 4 of the corpus (~354 files; the 4 remaining are unrelated pre-existing gaps, documented in `corpus-expected-failures.txt`); verified not just by parse exit code but by cross-checking tree-sitter's declaration/block-metadata node counts against `eu dump ast`'s counts exactly, plus structural spot-checks of each construct fixed

## [0.13.0] - 2026-07-15

### Added

- **Prefix-list type `[A, B, C…]`** — a new type-DSL form sitting between the fixed tuple `(A, B)` and the homogeneous list `[T]`: a fixed-shape prefix followed by a homogeneous variable tail (an `A`, then a `B`, then zero or more `C`). This types the canonical hiccup/markup element shape `[tag, attrs, …content]` = `[Symbol, Block, (String | Element)…]` that `lib/markup.eu` is built on. Both `…` (U+2026, canonical) and ASCII `...` are accepted as the tail marker; `[C…]` normalises to the plain list `[C]`. Subtyping is covariant — a literal element (which synthesises to a tuple) checks against a prefix-list annotation via `Tuple <: PrefixList`, prefix widening and tail covariance hold, and a prefix-list widens to a homogeneous list; an unstructured `[T]` is deliberately **not** a subtype of a non-empty-prefix prefix-list. `head`/`second`/`tail` project the fixed prefix precisely (including through a recursive `Mu` alias), and a named projection past the fixed prefix returns `T?`, honest about the tail possibly being empty. The type flows through the full SV surface — `to-data`/`from-data` (`:t-prefix-list`), `as-spec`/`match?` runtime validation, and JSON-Schema export (the 2020-12 `prefixItems` + open `items` idiom). Per the owner-signed design `docs/superpowers/specs/2026-07-13-sv-prefix-list-design.md` (eu-2sa6.3)

### Changed

- **Recursive higher-order combinators (`foldl`, `map`, `foldr`, `scanl`, `scanr`, `map2`, `drop-while`, `iterate`) are now copy-specialised at every call site, on both the blob (default) and source-prelude paths — unconditional, default-on codegen, no flag** — `tag_combinators` (the shared inline-pass criterion) admits a self-recursive lambda as inlinable when it applies one of its own parameters, recurses on its own name, and stays within a 48-node size cap (design doc `docs/superpowers/specs/2026-07-13-recursive-combinator-copy-specialisation-design.md`, owner-signed). The inline pass then distributes the combinator into each call site as a local, self-recursive specialised copy with the concrete operator baked in, and demand analysis specialises that copy's now-concrete operator strict — collapsing what was previously a quadratic count of shallow environment lookups (not growing walk depth — measured directly via `EU_ENV_DEPTH_HISTOGRAM=1`) to linear. Landed in two stages: **blob path** (PR #1010, eu-dp0k) shipped this as default-on behaviour with no CHANGELOG entry at the time — corrected here; **source-prelude path** (`EU_SOURCE_PRELUDE=1`, PR #1016, eu-rb5n) closes the divergence PR #1010 knowingly left open, where three independent `Meta`-wrapper blind spots (in the inline pass's distribution step, in demand analysis's per-binding signature recording, and in the STG compiler's self-recursion detection — every source-path prelude binding is `Meta(Lam, {doc, type})`, invisible to code that only matched a bare `Lam`) meant the same criterion was tagging the copies correctly but never activating the optimisation at compile time. `distribute`'s new compile-time pre-expansion fixed point (`pre_expand_inlines`) only ever fires on bindings collected into the source-path's `inlines` list; the blob's own `inlinable_bindings` are baked pre-peeled and matched by the pre-existing `inlinable()` check already, so they were never subject to the Meta-blindness bug and this fix leaves blob-path codegen untouched. Canonical bench `tests/harness/bench/022_hof_fold.eu` (`range(0,10000) foldl((_+_), 0)`), ticks (deterministic — **measured-verified** per `docs/superpowers/engine-ab/PROTOCOL.md` §5, no wall-clock re-run needed; re-measured from a `cargo clean` build on both engines, corrects an earlier version of this table that mixed bytecode- and HeapSyn-engine figures under a single "bytecode engine" label, and a subsequent incorrect revision that reported the blob row as improved — that revision was itself an artefact of a stale, non-clean incremental build, not a real effect; a clean rebuild shows the blob path genuinely unchanged):

  | path | engine | before | after | Δ |
  |---|---|--:|--:|--:|
  | blob (default) | bytecode | 2,085,398 | 2,085,398 | unchanged |
  | blob (default) | HeapSyn | 2,185,410 | 2,185,410 | unchanged |
  | source-prelude (`EU_SOURCE_PRELUDE=1`) | bytecode | 51,885,361 | 1,500,319 | **−97.11%** |
  | source-prelude (`EU_SOURCE_PRELUDE=1`) | HeapSyn | 51,985,369 | 1,640,321 | **−96.84%** |

  The blob path is untouched by this fix, as expected (it never exercised the Meta-blindness bug). Source-prelude not only closes the quadratic-vs-linear divergence, it now runs *fewer* ticks than blob on both engines — 28.06% fewer on bytecode, 24.94% fewer on HeapSyn — because `pre_expand_inlines` (source-path-only, per above) gives the source path an extra depth of pre-expansion the blob path's simpler bake-once `inlinable_bindings` snapshot doesn't have. Type-annotation safety unaffected on either path — the pre-inline type check (eu-rb5n Q1) runs, and captures any warnings, on the un-transformed core before either the tagging or distribution passes touch it; harness test 104 is the standing tripwire and passes identically before and after on both paths. First-order self-recursion (`fib`, `take`, `iota`, …) is deliberately excluded by the criterion (no parameter application) and unaffected by either stage — that remains eu-npp9's separate domain (tracking bead eu-2sa6.22 records this combined entry's provenance)

### Fixed

- **`tests/harness/183_widen_type_def_literals.eu`'s `result-def` case was silently red, masked by a hardcoded `RESULT: :PASS`** — found by Wicket's pre-release silent-assertion audit (eu-ntwg.2, PR #1017 review). The test's second half put `` `{result-def: true}` `` on `make-tag(x): { tag: :default, value: x }` with no `type:` annotation; a plain lambda with no block-destructured parameter synthesises to `any` (`synthesise_lam`'s documented fast path), so the checker had no function type to extract a return type from — it correctly warned (`` `result-def` on a non-function binding has no return type to capture``) and `s"Tag" as-spec` correctly degraded to `any?`, silently accepting the `t-result-reject` case the test meant to exercise. A second, independent mistake compounded it: `result-def: true` registers the alias under the binding's own name (`make-tag`), not `Tag`, so even a working synthesis would not have populated the alias the test queried. Triaged as a test-authoring bug, not an implementation gap — every `result-def` unit test in `check.rs`, and the already-correct `parse-nums` example in `tests/harness/182_typedata_alias_resolution.eu`, use an explicit `type:` annotation; there is no code path that was ever meant to synthesise a concrete return type for an unannotated function. Fixed by annotating `make-tag` (`` ` { result-def: "Tag", type: s"any → { tag: symbol, value: any }" } ``, naming the alias explicitly) and converting the whole file's `RESULT` from a hardcoded `:PASS` to a computed aggregate (`[...] all-true? then(:PASS, :FAIL)`, matching 182's idiom), so a regression here fails the build instead of being masked again. Fault-injection verified: reintroducing the unannotated metadata against the new aggregate `RESULT` correctly fails (eu-2sa6.23)
- **`as-spec` on a union type (`A | B`) always produced an always-false predicate** — `union-spec(ts, v): ts map(to-spec-td) any(v match?)` wrote `v match?` as a bare catenation with no explicit spec argument, which partially applies `match?(pat, target)` with `v` bound as the **pattern** (`pat`), not the value being matched — the opposite of the intended `match?(sub-spec, v)`. Every sub-spec test was therefore nonsensical and `union-spec` always returned `false`, regardless of which branch of the union the value actually matched. `union-spec` now uses a named helper (`matches-v(s): v match?(s)`, mirroring `partial-spec`'s existing correct catenation) so each sub-spec is tested as the pattern against the fixed value `v`. Regression-tested via `tests/harness/189_r9oy_union_as_spec.eu` (accept/reject across primitive, list-nested, and record-nested unions) and extended AC4 coverage in `tests/harness/175_sv2_to_spec.eu` (eu-r9oy)
- **Type diagnostics are now computed pre-inline, so inlining can no longer hide a type warning** — the `eu` evaluate path previously ran the warning-emitting type check on the *post-inline* core, so any inlining that eliminated the application a mismatch hangs on (e.g. inlining `wrap("hello")` to `"hello"` when `wrap` is `` `{type:"number->number"} ``) silently dropped the warning. Warnings are now captured on the pruned, pre-inline core inside `prepare()` and emitted by the binary, matching `eu check` (which already checked pre-inline) — inlining is an optimisation and must not change diagnostics. **`--strict` implication:** a programme that inlined away a genuine type mismatch and previously passed `--strict` will now correctly fail it; run `eu check` to see the warning. A full-corpus sweep (harness + `lib/`) found **zero** programmes whose warnings change from this alignment alone. Prerequisite for source-prelude combinator fusion (eu-rb5n)
- **Eval-path type check now sees the prelude's actual definitions, not just its declared type schemes, without paying the prelude-source compile** — the blob path's eval-time check silently missed record-membership constraints (e.g. `lookup(:naem, person)` against a closed record type) because verifying them needs `lookup`'s actual body, not just its declared signature. The journey: an initial pre-inline capture missed this case (false negative on the record-key-typo harness test); a post-inline capture introduced three new false positives; falling back to the fully merged `run_type_checker` (the same pipeline `eu check` runs) was correct but added ~22ms of prelude-source-compile startup cost on every invocation; seeding the checker from only the blob's prelude type *summary* was fast but fundamentally cannot see record-membership constraints, since those need the prelude's bindings, not their types (a source-built summary fails the same case, ruling out a blob-generation bug). The blob now additionally bakes each prelude-side unit's post-translate core (`__build`, `__io`, `__args`, and the prelude itself — postcard-encoded, ~132 KiB, decoded lazily only when a warning-emitting check actually runs) so `run_type_checker_from_blob_core` can reproduce `run_type_checker`'s merge → cook → eliminate → type-check pipeline exactly while skipping only the prelude source load + translate. Verified byte-equal `eu check --strict` output between the blob-core and source-prelude (`EU_SOURCE_PRELUDE=1`) paths across the full harness and `lib/` corpus (515 unique files — 509 recursively under `tests/harness/`, including the 111 in `tests/harness/typecheck/`, plus 6 in `lib/` — zero diffs); against the true prior fallback (blob active for eval, `run_type_checker` only for the check itself — not the strictly harder `EU_SOURCE_PRELUDE=1`, which also disables the blob for eval), the eval-path check overhead drops from ~23–30ms to ~10–17ms, a ~1.8–2.4x reduction — short of an initial ~2ms aspiration (the remaining cost is the merge/cook/eliminate/type-check pipeline itself, not the postcard decode), but it never approaches the refused ~22ms-adding compromise. A blob without a baked core (stale wire format, or generated before this field existed) falls back explicitly and correctly to `run_type_checker` for that invocation (eu-rb5n)
- **Source-prelude path now fuses recursive higher-order combinators (`foldl`, `map`, …) exactly like the blob path, closing a source-vs-blob divergence that left `EU_SOURCE_PRELUDE=1` quadratic on the same workload the blob path made linear** — three independent meta-blindness bugs, each in a different pipeline stage, combined to silently disable the eu-dp0k copy-specialisation criterion on the source path (the blob path was unaffected because `xtask` peels `Meta` wrappers before baking `inlinable_bindings`, so the blob path never exercised these code paths at all): (1) `reduce::distribute`'s inline-collection step only recognised a bare `Lam(_, true, _)`/`Intrinsic`, so a documented/annotated combinator (`Meta(Lam, {doc, type})` — the shape of every prelude binding on the source path) was never collected for distribution to call sites at all; (2) even once distributed, `analyse_demand`'s named-signature recording had the same bare-`Lam` blind spot, so the STG compiler never learned the distributed copy's own per-argument demand signature; (3) `compiler::compile_binding`'s own `Expr::Meta` case explicitly discarded the `self_recurse` context (passed `None`) when descending into the wrapped value, so even a canonical, correctly-`demand.recursive`-flagged combinator's own recursive self-call was never recognised as self-recursive at compile time — silently losing the eager-argument evaluation that prevents an O(n) thunk-chain from building up over the recursion, which is what actually produces the O(n²) forcing cost. Fixed all three (peeling `Meta` in `distribute`'s inline collection and `analyse_demand`'s signature check; threading `self_recurse` through `compile_binding`'s `Meta` case), plus added a compile-time pre-expansion fixed point in `distribute` (mirroring the blob path's xtask-baked pre-expansion) so a self-recursive copy's non-recursive helper calls resolve to their own bodies before distribution, matching blob's pre-expanded shape. Verified via `EU_SOURCE_PRELUDE=1`: the canonical `range(0,10000) foldl((_+_),0)` benchmark drops from ~52.0M ticks (effectively unfused; the criterion was landing but never activating) to 1,500,319 ticks on the bytecode engine (1,640,321 on `EU_HEAPSYN=1`) — linear scaling confirmed on the bytecode engine across N=5,000/10,000/20,000 (750,319/1,500,319/3,000,319, ratios 1.9996×/1.9998×), beating the blob-path figures of 2,085,398 (bytecode) / 2,185,410 (HeapSyn), which this fix leaves unchanged — see the combined table above under "Changed" for the full before/after/engine breakdown. `--suppress-type-warnings`/type-annotation safety unaffected (type checking already runs pre-inline, per eu-rb5n Q1, before any of these passes execute; harness 104 unchanged on both paths) — a naive `Meta`-strip would have been type-unsafe, but peeling only within the inline/fusion machinery (never before the type check has already run and captured its diagnostics) avoids that hazard entirely. Compile-time impact measured negligible (within noise, ±3%) on both configs. First-order self-recursion (`fib`, `take`, `iota`, …) is unaffected by design (the copy-specialisation criterion only admits *higher-order* self-recursion) — the separate eu-npp9 fib-based tick-parity tripwire is untouched by this change, and its own ratio (currently ~1.000002, effectively at parity already) is reported for visibility but not claimed as fixed here (eu-rb5n)
- **Documented and tripwired the source-prelude fallback's performance handicap** — root-caused the +10.6% tick regression on arithmetic-dense, strictly-recursive code (`fib(30)`: 88,853,885 blob-path ticks vs 98,277,770 on `--source-prelude`/`EU_SOURCE_PRELUDE=1`) to demand-analysis strictness divergence, *not* a fused-primop gap (`emit_fixtures_and_globals` already emits byte-identical fused encodings on both paths). The blob path keeps prelude references `Var::Free` until `inject_prelude_inline_cores` exposes their strict shape to demand analysis before the general inline pass; the source-prelude path merges the prelude directly, resolving every reference to `Var::Bound` before `cook()` runs, so no free-variable name is left for an equivalent injection to catch (confirmed via `eu dump cooked --debug-format`: zero `Var::Free` nodes on that path). A full unification of the two prelude-loading pipelines is deferred to a follow-on bead so it doesn't run ahead of the 0.13 lever-(a) predecoded-IR work. This is **not a fix** — it adds `tests/tick_parity_test.rs`, a tripwire asserting the source-prelude handicap on a small fused/strict-recursion fixture stays within its documented bound (capped at 12%), and `docs/development/prelude-blob.md`, documenting the handicap and its cause. Released binaries are unaffected — they always embed the pre-compiled blob (eu-2sa6.5)
- **Windows absolute paths misparsed as URLs, failing every fully-qualified `eu C:\path\file.eu` invocation** — `Locator::from(&str)` attempted `Url::parse` before falling back to a filesystem path; a Windows drive letter (`C:\...`) is syntactically a valid single-letter URL scheme under RFC 3986, so every absolute Windows path became `Locator::Url` instead of `Locator::Fs`. No code path actually reads a `Locator::Url` back other than `resource:`/`file:` schemes (`SourceLoader::load_source`'s catch-all rejects anything else as `FileCouldNotBeRead("unsupported locator: ...")`), so this silently broke every real Windows user passing a fully-qualified path — it went undetected because no existing test fed a raw absolute Windows path through the CLI-string parsing route. `Locator::from` now recognises a drive-letter prefix (single ASCII letter, `:`, then `\` or `/`) and routes it straight to `Locator::Fs` before attempting URL parsing; none of eucalypt's actual supported schemes are a single letter, so this cannot misclassify a genuine URL. Regression-tested via `Locator::from("C:\\foo\\bar.eu")`/lowercase/forward-slash variants (deliberately not `#[cfg(windows)]` — pure string parsing, must be caught on any CI platform), alongside a sanity check that real URLs still parse as `Locator::Url`. Found via a Windows CI failure surfaced by the eu-rb5n Smid regression test (eu-2sa6.19)
- **Debug test-suite stack overflow from broader-than-scoped `Meta`-aware self-recursion detection (Wicket review of PR #1016)** — extending eager-argument resolution to `Meta`-wrapped self-recursive combinators (the fix above) legitimately applies to nearly every prelude binding, since almost all of them carry a `doc`/`type` annotation; the debug build's larger per-frame footprint then needed more native stack depth than `cargo test`'s in-process worker threads provide by default. Investigated per Wicket's explicit direction: a targeted repro (a `cond`-gated self-recursive local function, structurally identical to `lib/reflect.eu`'s `to-str[tag:rest]`, with a branch that references neither of two locally-bound recursive calls) confirmed laziness is preserved — the unreferenced branch's recursive call, whose argument is not list-shaped and would fail destructuring if forced, is never forced. The actual cause is that `tester::test()` (what harness tests call in-process) never goes through the production `eu` binary's `main()`, which already spawns a dedicated 64 MiB thread (`src/bin/eu.rs`) for exactly this class of native-stack-depth workload — `cargo test`'s own worker threads have no equivalent provision, a pre-existing gap `test_bench_021_io_loop` already documents and works around for a single test. Rather than whack-a-mole per-test stack overrides, `.cargo/config.toml` now sets `RUST_MIN_STACK=67108864` (64 MiB, matching `eu`'s own `STACK_SIZE`) so every `cargo test` worker thread gets the same headroom the production binary already has; this only affects test-thread sizing (the production binary already explicitly overrides its own stack size, unaffected by this env var) and does not mask genuinely unbounded recursion, since 64 MiB is the same fixed, already-accepted budget `eu` ships with, not an escalating one. Verified: all 499 harness tests pass under `cargo test` (debug), on all three engines (bytecode, `EU_SOURCE_PRELUDE=1`, `EU_HEAPSYN=1`), and under `EU_GC_VERIFY=2 EU_GC_STRESS=1`. Regression-tested via `tests/harness/189_branch_gated_self_recursion.eu`, which panics loudly if the unreferenced branch is ever forced (eu-rb5n, PR #1016)

  **Known limitation**: compiling a scope containing many mutually-referencing, documented (`Meta`-wrapped), self-recursive higher-order combinators now needs meaningfully more native stack than before — quantified by Wicket via `RUST_MIN_STACK` binary search on a direct (non-`cargo test`) `eu` invocation: debug needs 4–8 MiB versus master's <512 KiB (8–16×), release needs ~800 KiB–1 MiB versus master's ~48 KiB (17–21×). The mechanism is `pre_expand_inlines`'s O(N²) pre-expansion over N Meta-wrapped self-recursive bindings in one scope (N=143 for the whole prelude, matching xtask's own "inlinable bindings total (fixed-point): 143" figure) — a largely fixed, one-time cost tied to *scope size*, not to input data size (`range(0,1000000) foldr((_+_),0)` completes without incident on this branch, confirming it is not a growing-with-input-size risk). Production's `eu` binary has substantial absolute headroom against this (its 64 MiB thread against a worst-case low-single-digit-MiB need), so this is not expected to affect real programmes, but a user writing an unusually large set of mutually-referencing documented recursive functions in one scope of their own code could see a real, if narrow, native-stack-depth increase
- **`lib/markup.eu` accessors (`tag`, `attrs`, `content`) silently undefined** — the three declarations used `=` instead of `:` (e.g. `tag = head`), which Rowan's lenient parser accepted as declaration metadata rather than raising a parse error, so the names were never actually bound. In combination with a further malformed doc string on the `content` declaration, the whole file in fact failed to load at all (`empty expression where a value was expected`), masking the underlying typo. All three declarations are now proper `:` bindings and `lib/markup.eu` loads and evaluates correctly; `markup.eu` is now also available as a baked-in resource import (matching `lens.eu`/`state.eu`/`reflect.eu`), consistent with its documented status as a shipped library. Found by the parser-equivalence audit (PR #995). Regression-tested via `tests/harness/186_markup_accessors.eu` (eu-2sa6.16)
- **`deconstruct_head` dropped repeated `.class` fragments** — the hiccup-style tag shorthand parser in `lib/markup.eu` (e.g. `:'a.red.big'`) folded per-fragment qualifier blocks with a shallow `merge`, so a later `{class: "big"}` fragment silently overwrote an earlier `{class: "red"}` instead of the two combining. Multiple `.class` fragments are now space-joined (`"red big"`), matching hiccup convention; a single `#id` is still taken. The bug was latent and undetectable until the `=`/`:` typo above was fixed, since the file failed to parse at all beforehand. Regression-tested via `markup.eu`'s own embedded `test-deconstruct-head` target, now auto-discovered and run by the harness (eu-8t2j)

### Changed

- **Removed the dead `PreludeBlob::type_summary` field (internal, pre-release)** — Wicket-verified during PR #1012 re-review that `type_summary` (a baked `PreludeSummary`: type schemes, aliases, branch shapes) was write-only, with `xtask/src/main.rs` its sole writer and zero readers anywhere in the runtime; its only consumer (the interim summary-seeded eval-path check) was deleted in PR #1012 in favour of the `desugared_unit_cores`-based merged check. Removed the field, its bake logic in `xtask` (the now-pointless `PreludeSummary` extraction, and the `operator_overloads` plumbing that only existed to populate it — `xtask` now runs a plain `type_check` as a build-time sanity pass instead), and the corresponding row in `blob.rs`'s module-doc anatomy table. `UnitInterface::type_summary` (`driver/unit_interface.rs`) and the `PreludeSummary` type itself are unrelated and untouched — that's a live, separate consumer (`driver/check.rs`'s `build_prelude_interface_for`, which derives its own summary by re-running the type checker over freshly-loaded prelude source, independent of the blob). `BYTECODE_WIRE_FORMAT_VERSION` bumped 3 → 4 (postcard is positional; removing a field shifts every subsequent field's byte offset) — following the same precedent as the v1→v2 bump for the `u16`→`u32` binding-count width change. `lib/prelude.blob` regenerated (598,398 → 596,625 bytes, −1,773 bytes / −0.30%; two independent regenerations byte-identical). Free to do pre-release: wire v3 has never shipped in a release, so there is no on-disk v3 blob to be backwards-compatible with (eu-2sa6.20)

## [0.12.1] - 2026-07-13

### Fixed

- **Bytecode panic on very large imported literals** — importing a document that splices into a single recursive binding group of more than 65,535 bindings (e.g. a TOML array-of-tables above ~2,500 full-schema records) truncated the `LetRec` binding count (`u16`), desynchronising the byte stream and crashing the VM with `bytecode: invalid opcode`. The binding count is now 32-bit (bytecode wire format v2; the embedded prelude blob auto-regenerates via a format-version hash), and the one residual hard limit — a compiled code section exceeding the 32-bit offset space — is now reported as a proper compile error instead of a panic. Regression-tested at the previously failing size on both engines (eu-2sa6.11)

### Changed

- **Bytecode-vs-HeapSyn decode-bound gap substantially narrowed (not closed)** — primop fusion (`Op::FusedPrimop`, inlined at strict-binary-primop call sites) cuts VM ticks materially on arithmetic-heavy code (naive `fib`: −23% ticks); per-op transient system-heap `malloc`/`free` was removed from the `LET`/`BIF` hot paths; `ExecutionError`'s hot-path payload was boxed (128 → 40 bytes). A residual per-tick decode/dispatch envelope on allocation- and call-dense workloads remains — it is architectural (re-reading the byte stream on every step) rather than fusion-addressable, and is characterised, not eliminated, by this work. Its removal (decode-once into a pre-decoded, off-heap execution IR) is the ratified plan of record for 0.13; see `docs/superpowers/specs/2026-07-12-bytecode-transition-review.md`. (The W3 block index was evaluated and deferred — eu-4zhi, PR #985 — pending real static-large-block evidence; it is not part of this release.)
- **Per-op system-heap `malloc`/`free` removed from the `LET`/`BIF` hot paths (eu-cj1h.3)** — completes the transient-allocation reduction begun in eu-w2oy. `Op::Let` now decodes its form headers straight into the managed env-frame `Array` (mirroring the shipped `Op::Case` branch-table read) instead of buffering a transient `Vec<FormHeader>` on the system heap on **every** thunk/closure allocation; `Op::LetRec`, which must fill its array in a second pass over the frame it closes over, buffers the headers in an inline `SmallVec` (decoded once, off the system heap for the common small-arity case). BIF dispatch recycles its resolved-args `Vec<Ref>` through a per-machine free-list rather than `malloc`ing a fresh buffer per call — the buffer stays a heap-stable `Vec` (not an inline `SmallVec`) so the GC-rooted `BifFrame` args slice the dispatch tail aliases across `execute` cannot dangle when a nested dispatch reallocates the frame stack. Layout/allocation-strategy only: the whole harness is byte-identical on both engines, and GC behaviour is unchanged. On the `drop_cons` alloc-bound probe the system `malloc`/`free`/`memset` profile share falls from ~4.6% to ~0.2% of mutator self-time (~8% mutator wall). A **partial** win on allocation-bound workloads (the residual bytecode↔HeapSyn gap is dominated by fusion-immune byte-stream *decode*, which is architectural and out of scope here). See `docs/superpowers/reports/2026-07-12-allocation-gap-spike.md`.
- **`Op::FusedPrimop` superinstruction (eu-9mvh, lever a)** — a single generic bytecode opcode that force-and-binds both operands of a strict binary primop VM-natively and defers all arithmetic/comparison/type-check/error handling to the existing, unmodified `Op::Bif` dispatch tail. Emitted by the encoder in place of the `binary_wrapper` force-dispatch `Case`-of-`Case` tree for a whitelisted set of intrinsic *global forms* (`ADD`/`SUB`/`MUL`/`DIV`/`GT`/`GTE`/`LT`/`LTE`), intercepted by intrinsic identity — `StgSyn`/HeapSyn are untouched, so the full harness stays byte-identical on both engines. Modestly faster (~7%) on first-class-operator-heavy, allocation-light workloads that route through the intrinsic global form (e.g. `foldl(+, …)`, `qsort(<)`); neutral elsewhere with no regressions. See `docs/superpowers/specs/2026-07-10-fused-primop-superinstruction-design.md`.
- **Direct-arithmetic fusion — inline `Op::FusedPrimop` at the call site (eu-9mvh, Option C)** — direct strict-binary-primop call sites (`n <= 1`, `a + b`, …) are compiled by inlining the `binary_wrapper` body at the call site, so they previously bypassed the fused global form and kept the 25-leaf `Case`-of-`Case` decode. The STG compiler now wraps the inlined body of a whitelisted primop in a new `StgSyn::FusedPrimop` marker carrying the intrinsic identity and the two operand refs; the bytecode encoder collapses the marker to a single inline `Op::FusedPrimop` reading the operands straight from the enclosing environment — no App+enter and no operand env frame. HeapSyn and every other `StgSyn` consumer transparently execute the wrapped wrapper body, so both engines stay byte-identical (whole harness green under `EU_HEAPSYN=1` too). The whitelist and force-dispatch shape guard are shared with the encoder's global-form path. Naive `fib(30)`: **−23% VM ticks (115.8M → 88.9M)** and **−34% bytecode wall** versus master, with **no regression** on the previously inline-cheap cases (`drop_cons`, AoC day07-p2) — reusing #980's already-GC-verified opcode, continuations, and dispatch tail.
- **Bytecode hot-path error payload boxed** — `ExecutionError`'s heavy variants (`Traced`, `LookupFailure`, `TypeMismatch`, `BadDateTimeComponents`, `BadRegex`, `ParseError`, `VersionRequirementFailed`, `AssertionFailed`, `FormatError`) now carry their string/vector/tuple payloads behind a single `Box`, shrinking `size_of::<ExecutionError>()` from 128 to 40 bytes (68.75%). This retires the oversized `Result<_, ExecutionError>` the bytecode VM's per-instruction dispatch loop was moving and dropping on every step. Layout-only change: error messages, diagnostics, and harness output are byte-identical on both engines (eu-adnu).

## [0.12.0] - 2026-07-04

### Changed

- **The bytecode VM is now the default execution engine (BV1)** — evaluation runs on the new bytecode interpreter: code lives in an off-heap arena as a flat opcode stream and is no longer allocated into, scanned by, or evacuated through the garbage collector. The full test harness is byte-identical on both engines. The legacy HeapSyn tree-walk engine remains fully supported via `EU_HEAPSYN=1` and is retained as the performance baseline and differential-testing reference (`EU_BYTECODE=1` is now a redundant no-op). Known trade-off, to be closed in 0.12.1: allocation- and call-dense programs currently run ≈1.2–2.1× slower than HeapSyn (instruction-stream decode cost; the extant worst measured ratio was fib at 2.14×), pure-dispatch and higher-order/env-walk workloads are at parity or faster. See `docs/superpowers/reports/2026-07-03-bytecode-vs-heapsyn-ab.md` for the full engine comparison
- **XML attribute values are now whitespace-normalised (BEHAVIOUR CHANGE)** — following the `quick-xml` 0.25→0.41 security bump, XML import now applies XML 1.0 §3.3.3 attribute-value normalisation, as required of a conforming processor. Each **literal** whitespace character (tab, carriage return, line feed) inside an attribute value is replaced by a single space. Raw newlines/tabs in attribute values therefore no longer survive import verbatim as they did in every previous release (which was non-conformant). To carry literal whitespace in an attribute value, use character references: `&#10;` for a newline, `&#9;` for a tab — these are resolved before normalisation and survive intact. **Element text content is unaffected.** (eu-cgys)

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
- **Stability policy** — published `docs/development/stability-policy.md` defining three tiers (Stable, Experimental, Not covered) and semver field meanings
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
