# Working with Data

<!-- description: Processing JSON/YAML/TOML/CSV/XML, named inputs, combining sources, evaluands, collecting inputs, and output formats -->

In this chapter you will learn:

- How to process JSON, YAML, TOML, CSV, and XML data
- How to convert between formats on the command line
- Patterns for querying and transforming structured data
- How to combine multiple data sources

## Format Conversion

The simplest use of eucalypt is converting between data formats. By
default, output is YAML:

<!-- doctest file=data.json
{"items": [{"name": "lamp", "price": 120}, {"name": "pen", "price": 2}]}
-->
<!-- doctest file=data.yaml
a: 1
-->
```sh
# JSON to YAML
eu data.json

# YAML to JSON
eu data.yaml -j

# JSON to TOML
eu data.json -x toml
```

## Processing JSON

Pipe JSON from other tools into eucalypt. `-` reads standard input, and
`users=` names it, which a top-level list needs:

```sh
curl -s https://api.example.com/users | eu users=- -e 'users map(.name)'
```

Or process a JSON file:

```json,file=users.json
{
  "users": [
    { "name": "Alice", "email": "alice@example.com", "active": true },
    { "name": "Bob", "email": "bob@example.com", "active": false }
  ]
}
```

```sh
eu users.json -e 'users filter(.active) map(.email)'
```

```yaml
- alice@example.com
```

## Processing YAML

YAML files are read natively. All YAML features including anchors,
aliases, and merge keys are supported:

```yaml,file=config.yaml
# config.yaml
defaults: &defaults
  timeout: 30
  retries: 3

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

### YAML Timestamps

YAML timestamps are automatically converted to date-time values:

```yaml,file=dates.yaml
created: 2024-03-15
updated: 2024-03-15T14:30:00Z
```

Quote the value to keep it as a string: `created: "2024-03-15"`.

## Processing TOML

```toml,file=config.toml
[database]
host = "localhost"
port = 5432
```

```sh
eu config=config.toml -e 'config.database.port'
```

```yaml
5432
```

## Processing CSV

CSV files are imported as a list of blocks, where each row becomes a
block with column headers as keys:

```csv,file=people.csv
name,age
Alice,30
Charlie,35
```

```sh
eu rows=people.csv -e 'rows filter((.age) ; num ; (> 30))'
```

```yaml
- name: Charlie
  age: "35"
```

CSV values are always strings. Use `num` to convert to numbers when
needed. `_.age num > 30` would compare `num` with 30, not the age, so
compose the steps with `;` instead.

## Processing XML

XML is imported as a nested list structure. Each element is
represented as `[tag, attributes, ...children]`:

```xml,file=data.xml
<note lang="en"><to>Alice</to><body>Hello</body></note>
```

```sh
eu root=xml@data.xml -e 'root'
```

```yaml
- note
- lang: en
- - to
  - {}
  - Alice
- - body
  - {}
  - Hello
```

A CDATA section is read as text. A document with no element, or that ends
before its elements are closed, is an error.

Use list functions to navigate the structure:

```eu
{ import: "root=xml@data.xml" }

# Get the tag name (first element)
tag: root first  # => :note

# Get attributes (second element)
attrs: root second  # => { lang: "en" }

# Get the tags of the child elements (everything after the first two)
children: root drop(2) map(first)  # => [:to, :body]
```

## Named Inputs

Use named inputs to make data available under a specific name:

<!-- doctest file=people.json
[{"name": "Alice"}, {"name": "Bob"}]
-->
<!-- doctest file=roles.json
["admin", "reader"]
-->
```sh
eu users=people.json roles=roles.json -e 'users map(.name)'
```

Named inputs are essential for list-based formats (CSV, JSON Lines,
text):

<!-- doctest file=log.txt
INFO started
ERROR no disk
-->
```sh
eu lines=text@log.txt -e 'lines filter(str.matches?("ERROR")) count'
```

## Combining Multiple Sources

A powerful pattern is combining data from multiple sources:

<!-- doctest file=users.yaml
users: [Alice, Bob]
-->
<!-- doctest file=roles.yaml
roles: [admin, reader, writer]
-->
<!-- doctest file=merge.eu
summary: { user-count: users count role-count: roles count }
-->
```sh
eu users.yaml roles.yaml merge.eu
```

Where `merge.eu` contains logic that uses names from both inputs:

<!-- doctest setup
users: ["Alice", "Bob"]
roles: ["admin", "reader", "writer"]
-->
```eu,file=merge.eu
# merge.eu
summary: {
  user-count: users count
  role-count: roles count
}
```

```yaml
summary:
  user-count: 2
  role-count: 3
```
<!-- doctest setup none -->

## Using Evaluands

The `-e` flag specifies an expression to evaluate against the loaded
inputs:

```sh
# Select a nested value
eu config=config.toml -e 'config.database.host'

# Transform and filter
eu data.json -e 'items filter(.price > 100) map(.name)'

# Aggregate
eu data.json -e 'items map(.price) foldl(+, 0)'
```

## Collecting Inputs

The `--collect-as` (`-c`) flag gathers multiple files into a list:

<!-- doctest file=a.yaml
name: alpha
-->
<!-- doctest file=b.yaml
name: beta
-->
```sh
eu -c configs a.yaml b.yaml -e 'configs map(.name)'
```

Add `--name-inputs` (`-N`) to get a block keyed by filename:

```sh
eu -c configs -N a.yaml b.yaml
```

```yaml
configs:
  a.yaml:
    name: alpha
  b.yaml:
    name: beta
```

## Output Formats

Output is YAML unless you ask for another format with `-x`, as in `-x toml`.
`-j` is short for `-x json`. [Export Formats](../reference/export-formats.md)
lists them all.

The format can also be inferred from the output file:

```sh
eu data.yaml -o output.json
```

## Practical Example: Data Pipeline

Suppose you have a CSV of sales data and want to generate a JSON
summary:

```csv,file=sales.csv
region,amount
north,100
south,250
north,40
```

```sh
eu sales=sales.csv -j -e '{
  total: sales map(.amount num) foldl(+, 0)
  sales-count: sales count
  regions: sales map(.region) set.from-list set.to-list
}'
```

```json
{
  "total": 390,
  "sales-count": 3,
  "regions": [
    "north",
    "south"
  ]
}
```

Or as a reusable eucalypt file:

```eu,file=report.eu
# report.eu
{ import: "sales=sales.csv" }

` :suppress
amounts: sales map(.amount num)

report: {
  total: amounts foldl(+, 0)
  sales-count: sales count
  average: total / sales-count
}
```

```sh
eu report.eu -j -e report
```

```json
{
  "total": 390,
  "sales-count": 3,
  "average": 130
}
```

## Key Concepts

- Eucalypt reads JSON, YAML, TOML, CSV, XML, EDN, JSON Lines, and
  plain text
- Output defaults to YAML; use `-j` for JSON or `-x` for other
  formats
- **Named inputs** (`name=file`) give data a name for reference
- The `-e` flag evaluates expressions against loaded data
- `--collect-as` gathers multiple files into a list or block
- CSV values are strings; use `num` to convert to numbers
- Combine multiple sources with the command line input system or
  imports
