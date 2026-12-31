# Navigating Nested Data

<!-- description: Safe key access with `~`, type predicates, shape checks with `match?`, and searching at any depth with `deep-find` and `deep-query` -->

In this chapter you will learn:

- How to safely access keys that may not exist using `~`
- How to check data shape with `match?`
- How to search a structure at any depth with `deep-find` and `deep-query`
- How to change a value deep inside a structure
- When to use each approach

## The Problem

Structured data from YAML, JSON, or TOML is often deeply nested,
with optional fields that may or may not be present. Eucalypt
provides several complementary tools for working with this data,
from simple safe navigation to powerful lens-based transformations.

## Safe Navigation with `~`

The dot operator (`.`) looks up a key in a block but errors if
the key is missing or the value is not a block. The `~` operator
is the safe alternative: it returns `null` instead of erroring.

```eu
config: { server: { host: "localhost", port: 5432 } }

# Dot lookup — errors if key missing
host: config.server.host

# Safe navigation — returns null if any step fails
host2: config ~ :server ~ :host
missing: config ~ :cache ~ :host
```

```yaml
config:
  server:
    host: localhost
    port: 5432
host: localhost
host2: localhost
missing: ~
```

`~` takes a symbol on the right and returns the value at that key
if the left-hand side is a block containing the key, or `null`
otherwise. Crucially, `null ~ :anything` returns `null`, so chains
propagate failure naturally.

### Sections for Pipelines

Because `~` is a regular operator (left-associative, precedence
90), sections work:

```eu
people: [
  { name: "Alice", email: "alice@example.com" },
  { name: "Bob" },
  { name: "Charlie", email: "charlie@example.com" }
]

emails: people map(~ :email)
have-email: people filter(_ ~ :email ✓)
```

```yaml
people:
  - name: Alice
    email: alice@example.com
  - name: Bob
  - name: Charlie
    email: charlie@example.com
emails:
  - alice@example.com
  - ~
  - charlie@example.com
have-email:
  - name: Alice
    email: alice@example.com
  - name: Charlie
    email: charlie@example.com
```

### Mixing `~` and `.`

Both `~` and `.` have the same precedence (90). Use `.` for keys
you know exist and `~` for keys that might not:

```eu
config: { server: { db: { host: "localhost" } } }

# Known structure, optional leaf
config.server.db ~ :ssl-cert  # => null

# Entirely optional path
config ~ :cache ~ :host       # => null
```

If `~` returns `null` and you then use `.` on it, you get an error
— `.` is not safe. Use `~` for the entire uncertain portion of the
path.

## Type Predicates

Test the type of a value:

```sh
eu -e '{ a: 1 } block?'
```

```yaml
true
```

```sh
eu -e '[1, 2] list?'
```

```yaml
true
```

## Structural Matching with `match?`

`match?(pattern, target)` checks whether a value conforms to a structural
pattern, returning `true` or `false`. With a single block or list
argument, use juxtaposed call syntax: `match?{...}` or `match?[...]`.

### Pattern Language

Pattern values are interpreted by type:

| Pattern value | Interpretation |
|---------------|----------------|
| Block | Sub-pattern: keys must exist, values matched recursively |
| List | Positional sub-pattern: length must match, elements matched |
| Function | Applied as predicate |
| Literal | Exact equality check |

```eu
data: { host: "10.0.0.1", port: 8080, name: "api" }

# Key existence (any? matches any value)
has-host: data match?{host: any?}

# Value predicates
high-port: data match?{port: (> 1000)}

# Type checking
typed: data match?{host: string?, port: number?}

# Exact literal
specific: data match?{port: 8080}

# Nested sub-patterns
nested: {server: data} match?{server: {host: any?}}
```

```yaml
data:
  host: 10.0.0.1
  port: 8080
  name: api
has-host: true
high-port: true
typed: true
specific: true
nested: true
```

### Open Matching

Block patterns are *open*: extra keys in the target are ignored.
`{host: any?}` matches any block that has a `:host` key, regardless
of what other keys it contains.

### List Patterns

List patterns check length and match elements positionally:

```eu
pair: [1, "hello"] match?[number?, string?]
wrong-len: [1, 2, 3] match?[any?, any?]
```

```yaml
pair: true
wrong-len: false
```

### Composing `match?` with `when` and `filter`

`match?` is pattern-first, so `match?{pattern}` is a partially
applied predicate — perfect for `filter` and `when`:

```eu
servers: [
  { host: "10.0.0.1", port: 8080 },
  { name: "cache" },
  { host: "10.0.0.2", port: 5432 }
]

with-host: servers filter(match?{host: any?})
```

```yaml
servers:
  - host: 10.0.0.1
    port: 8080
  - name: cache
  - host: 10.0.0.2
    port: 5432
with-host:
  - host: 10.0.0.1
    port: 8080
  - host: 10.0.0.2
    port: 5432
```

Use `when` for conditional transformation — apply a function only
when the data matches a pattern, otherwise pass through unchanged:

```eu
address({host port}): "{host}:{port}"
endpoint?: match?{host: any?, port: any?}

{host: "10.0.0.1", port: 8080} when(endpoint?, address)  # => "10.0.0.1:8080"
{name: "cache"} when(endpoint?, address)                 # => {name: "cache"}
```

### Deep Structural Queries

Combine `match?` with `deep-fold` to find matching nodes at any
depth:

```eu
# Find all blocks with both host and port keys
find-endpoints(data): {
  emit(s, v): if(v match?{host: any?, port: any?}, [v], [])
  next(s, k): null
}.(deep-fold(emit, next, null, data))

services: {
  web: { host: "10.0.0.1", port: 8080 }
  stores: { db: { host: "10.0.0.2", port: 5432 } }
}

services find-endpoints map(.host)  # => ["10.0.0.1", "10.0.0.2"]
```

## Deep Find

`deep-find` recursively searches a nested block structure for all
values of a given key, which is a symbol:

```sh
eu -e 'deep-find(:host, { server: { host: "10.0.0.1" db: { host: "10.0.0.2" } } })'
```

```yaml
- 10.0.0.1
- 10.0.0.2
```

### `deep-find-first`

Return just the first match, or a default:

```sh
eu -e 'deep-find-first(:host, "unknown", { server: { host: "10.0.0.1" } })'
```

```yaml
10.0.0.1
```

### `deep-find-paths`

Return the key paths to each match:

```sh
eu -e 'deep-find-paths(:host, { server: { host: "a" db: { host: "b" } } })'
```

```yaml
- - server
  - host
- - server
  - db
  - host
```

## Deep Query

`deep-query` provides a more powerful pattern-based search using
dot-separated patterns with wildcards. The pattern is a string, where
`deep-find` takes a symbol. It searches nested blocks only, not lists.

### Bare Key (Recursive Search)

A bare key name searches recursively (equivalent to `**.key`):

```sh
eu -e 'deep-query("port", { web: { port: 80 } db: { port: 5432 } })'
```

```yaml
- 80
- 5432
```

### Dotted Path

A dotted path matches those keys one inside the other. It need not start at
the top: a pattern that does not begin with `**` matches at any depth, as if
it did:

```sh
eu -e 'deep-query("server.host", { server: { host: "10.0.0.1" port: 80 } })'
```

```yaml
- 10.0.0.1
```

### Wildcard `*`

`*` matches exactly one level, whatever its key:

```sh
eu -e 'deep-query("*.port", { web: { port: 80 } db: { port: 5432 } name: "app" })'
```

```yaml
- 80
- 5432
```

### Double Wildcard `**`

`**` matches any depth:

```sh
eu -e 'deep-query("config.**.port", { config: { port: 9090 nested: { deep: { port: 3000 } } } })'
```

```yaml
- 9090
- 3000
```

### Variants

- `deep-query-first(pattern, default, block)` -- first match or
  default
- `deep-query-paths(pattern, block)` -- key paths of matches

## Changing Nested Data

`~` and `.` *read* nested data. To *change* a value deep inside a structure
and get the whole structure back, use a lens. A lens describes a position
once, and the same lens reads the value there, replaces it or applies a
function to it:

```eu
{ import: "lens.eu" }

# Define a lens once — it describes WHERE to look, not WHAT to do
db-host: ‹:server :db :host›

config: { server: { db: { host: "localhost", port: 5432 }, cache: { host: "redis" } } }

# Read with view
current: config view(db-host)
# => "localhost"

# Update with over (returns the WHOLE config, not just the changed part)
migrated: config over(db-host, -> "10.0.0.5")
# => { server: { db: { host: "10.0.0.5", port: 5432 }, cache: { host: "redis" } } }
```

A *traversal* does the same for several positions at once, such as one
field of every element of a list. [Lenses](lenses.md) explains both.

## Choosing the Right Tool

| Task | Tool | Example |
|------|------|---------|
| Access an optional key | `~` | `data ~ :host` |
| Chain through optional keys | `~` chain | `data ~ :server ~ :host` |
| Check if data has a shape | `match?` | `data match?{host: any?}` |
| Filter by shape | `match?` + `filter` | `items filter(match?{host: any?})` |
| Conditional transform | `match?` + `when` | `data when(match?{host: any?}, f)` |
| Find by key at any depth | `deep-find` | `data deep-find(:host)` |
| Find by a path pattern | `deep-query` | `data deep-query("server.*.port")` |
| Get a value deep in a known structure | `view` + lens | `data view(‹:server :host›)` |
| Modify a value deep in a structure | `over` + lens | `data over(‹:server :port›, + 1)` |
| Transform all elements | `over` + `each` | `items over(each ∘ at(:name), str.to-upper)` |
| Collect values from all elements | `to-list-of` + `each` | `items to-list-of(each ∘ at(:name))` |
| Sort/reverse/replace all foci | `parts-of` + traversal | `items over(parts-of(each ∘ at(:score)), sort-nums)` |

**Rules of thumb:**

- Use `~` for quick, safe extraction where you don't need to
  modify the structure.
- Use `match?` when you need to check shape before acting.
- Use lenses when you need to *modify* values deep inside a
  structure and get the whole structure back.
- Use `deep-find`, `deep-query` or `deep-fold` when you need to search at
  arbitrary depth.
