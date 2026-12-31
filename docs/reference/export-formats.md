# Export Formats

<!-- description: The output formats and the flag for each, how each one writes values, and what each cannot hold -->

Eucalypt can export to the following formats:

<!-- The one full list of output formats; tests/doc_lists_test.rs checks it. -->
| Format | Flag | Notes |
|--------|------|-------|
| YAML | `-x yaml` | The default |
| JSON | `-x json` or `-j` | Indented |
| TOML | `-x toml` | Of a block only |
| EDN | `-x edn` | Symbols are keywords |
| Text | `-x text` | Plain text |
| HTML | `-x html` | Of [markup](#html) only |
| Eucalypt | `-x eu` | [Eucalypt syntax](#eucalypt), with symbols as `:name` |

Every format writes the keys of a block in the order the block has them, except
that TOML puts a block's plain values first, then its lists of blocks, then its
blocks.

A TOML document is a table, so TOML output needs a block at the top: a list, a
number or any other value is an error, also in `render-as(:toml)`. Give it a
name, as in `{ value: … }`.

A date-time is written in ISO 8601 form, such as `2024-03-15T14:30:00+01:00`:
as a date-time where the format has one (YAML, TOML, EDN and eucalypt), and
as text in JSON, HTML and plain text.

Every format writes a float with a decimal point or an exponent, `1.0` for a
whole one, so that it reads back as a float. An integer has neither.

Output leaves out a field whose value is a function. If the value is an IO
action that nothing performed, or a YAML file gives it with an `!eu` tag, a
warning on standard error names the field and shows where it is written.
There is no warning if the field's metadata has `export: :suppress`. Nor is
there if `eu` would have to evaluate the metadata to find out: if it is the
result of a function or a merge, for example. If a deep merge (`<<`) combines
two values of the field, the warning shows no place, and there is none for an
`!eu` function.

EDN output writes a symbol as a keyword (`:name`), or as a string if that
could not be read back. A keyword cannot hold a space, for example. EDN
allows a `:` or `#` inside one, but eucalypt's own EDN import does not, so
the key `xmlns:foo` is written `"xmlns:foo"`.

The output format can also be inferred from the output file extension
when using `-o`:

<!-- doctest file=input.eu
a: 1
-->
```sh
eu input.eu -o output.json  # infers JSON format
eu input.eu -o output.toml  # infers TOML format
```

## Eucalypt

`-x eu` writes a value as a eucalypt expression that stands for the same
value. A key or symbol that is not a plain name is quoted, and a string that
needs escapes is a c-string:

```eu
{
  'hello world': 1,
  greeting: c"say \"hi\"",
  braces: "{{}}",
  at: t"2024-03-15T14:30:00+01:00"
}
```

A few values have no literal and are written with intrinsics: a symbol or a
key with a `'` in it, and `true`, `false` or `null` inside a block that has a
key of that name.

The output is an expression, so name it to use it in a file, as in
`data: { … }`. A file that holds only a block, with no name, is read as
metadata for an empty unit.

## HTML

HTML output renders an element written as a list: its tag, a block of
attributes if it has any, and its contents.

```eu
[:div, [:p, { class: "note" }, "Read ", [:a, { href: "/more" }, "more"]], [:p, "No attributes"]]
```

```html
<!DOCTYPE html><div><p class="note">Read <a href="/more">more</a></p><p>No attributes</p></div>
```

A block anywhere but straight after the tag is an error.

## TOML

A list of blocks renders as `[[key]]` sections. TOML has no such form for a
list that holds a block beside anything else, or for a list of lists of
blocks, so there each block renders as an inline table:

```eu
servers: ["localhost", { host: "example.com", port: 80 }]
```

```toml
servers = ["localhost", { host = "example.com", port = 80 }]
```

TOML has no null, so a null anywhere in the output is an error.

## Dicts

A [dict](../guide/dicts.md) renders in every format as a mapping of its
entries in key order, exactly as the block `dict.to-block` would give: a
symbol key renders as its name, a string key as its text, and a number key
as its rendered text (`1`, `2.5`). Values are evaluated and rendered as
block values are. Two cases are errors, since a mapping key in these formats
is a single string-like scalar and appears once:

- a list key (`[x, y]`), and
- two keys with the same text, such as `1` and `"1"`, or `"x"` and `:x`.

Render `d dict.to-list` instead to output such a dict as `[key, value]`
pairs.
