# Stability Policy

<!-- description: What will not change without warning, what may, and what a version number promises -->

This document defines eucalypt's stability tiers and the meaning of
each semver field. The enumerated Stable surface is frozen at 1.0. Until then a
MINOR release may change stable behaviour, as 0.16 did, and a PATCH release may
where a fix needs it. The
[change log](https://github.com/curvelogic/eucalypt/blob/master/CHANGELOG.md)
lists each such change under *Upgrade-visible changes*. The table says what
holds from 1.0.

## Semver field meanings

| Field | Meaning |
|-------|---------|
| **MAJOR** | A change an unmodified `.eu` file can observe in its output, or a removal from the Stable surface. Requires a documented deprecation path. |
| **MINOR** | A backwards-compatible addition to the Stable surface. |
| **PATCH** | No observable semantic change to any input/output or CLI behaviour. |

Build metadata (`+N`, e.g. `0.8.0+1685`) is ignored by
`VersionReq::matches()`. Put `requires: ">=0.8"` in a file's
unit metadata to pin against a minimum version.

## Stability tiers

| Tier | Contents | Promise |
|------|----------|---------|
| **Stable** | Core syntax and semantics; prelude API (all exported names and their signatures); block-merge and lookup semantics; the commands `eu`, `run`, `test`, `check`, `fmt`, `list-targets`, `error`, `version` and `dump`, and the options `-t`, `-x`, `-j`, `-o`, `-e`, `-L`/`--lib-path`, `--strict`, `--allow-io`, `--help` and `--version`; all import formats (YAML, JSON, JSON Lines, TOML, EDN, CSV, XML, text) and export formats (YAML, JSON, TOML, EDN, HTML, text, eucalypt); error codes and source-location accuracy; exit codes | Will not break in a MINOR or PATCH. Breaking changes require a MAJOR with a deprecation path. |
| **Experimental** | The type language in annotations, and which warnings the type checker gives; the commands `explain`, `doc` and `lsp`; anything whose documentation says it is experimental, such as `linalg` and process parallelism | May change in a MINOR. The type checker runs on every evaluation, but it only advises: unless `--strict` is given, its warnings change neither the output nor the exit code. |
| **Not covered** | Internal IR (Core, STG); GC internals and `EU_GC_*` env variables; `eu dump` output format; the exact layout that `eu fmt` gives; exact prose of error messages; names with `` ` :internal `` metadata | No promise. These may change in any release. |

A command or option that no row names is Experimental.

## `requires:` pinning convention

Every `.eu` file that depends on features introduced in a specific
release should declare a version requirement in its unit metadata:

```eu
{ requires: ">=0.8" }
a: 1
```

Shipped library files (`lib/lens.eu`, `lib/state.eu`, `lib/markup.eu`)
serve as exemplars of this pattern.

Loading a file on an incompatible version is an error that names the
constraint and the running version.

## Applying this policy

When considering a change to eucalypt:

1. **Identify the tier.** Is the affected surface Stable, Experimental,
   or Not covered?
2. **If Stable:** the change must not break existing files that rely on
   the current behaviour. If a breaking change is necessary, deprecate
   in a MINOR and remove in the next MAJOR.
3. **If Experimental:** a MINOR bump with a changelog entry is
   sufficient. No deprecation path is required.
4. **If Not covered:** any version bump is sufficient. Document changes
   in the changelog if they may affect debugging workflows.
