# Internal documents

Working papers for people and agents who change eucalypt. None of this is part of
the published documentation, which is built from `docs/`, and none of it is a
promise. `docs/architecture.md` and `docs/development/` describe the
implementation as it is.

| Directory | Holds |
|---|---|
| `reports/` | Dated reports: measurements, investigations, audits. Each says what was true on its date, and is not updated |
| `plans/`, `specs/` | Designs for work that is agreed or waiting. **Delete one once it is built**, and move what is still open to a bead or `ROADMAP.md` |
| `engine-ab/` | `PROTOCOL.md`, how to compare two builds for speed, and `results.jsonl`, the ledger of results |
| `diagnostics/` | `PROTOCOL.md`, how error messages are judged |

## Reading a deleted document

Specs and plans that have been built are in the history. Those deleted after
0.16.4 are at that tag, under their old path:

```sh
git show 0.16.4:docs/superpowers/specs/2026-07-13-sv-prefix-list-design.md
git ls-tree --name-only 0.16.4 docs/superpowers/specs/ docs/superpowers/plans/
```

Comments in the source still cite their sections, as "spec §4.2" or "design
§3". The document depends on the module:

| Where | Document at 0.16.4, under `docs/superpowers/` |
|---|---|
| `src/eval/bytecode/`, `src/eval/machine/`, `src/eval/stg/materialise.rs` | `specs/2026-07-01-bv1-bytecode-vm-design.md` ("spec", "BV1") |
| `src/eval/bytecode/predecode.rs`, and "BV2" elsewhere | `specs/2026-07-13-predecoded-execution-ir-design.md` |
| Fused primops: `opcode.rs`, `encode.rs`, `machine.rs`, `src/eval/stg/syntax.rs` ("design") | `specs/2026-07-10-fused-primop-superinstruction-design.md` |
| `src/core/inline/tag.rs` | `specs/2026-07-13-recursive-combinator-copy-specialisation-design.md` |
| `src/core/typecheck/`, prefix lists ("design §2.1" to "§4.3") | `specs/2026-07-13-sv-prefix-list-design.md` |
| Error traces, and `tests/diagnostics*` ("design spec") | `specs/2026-07-21-diagnostics-overhaul-design.md` |
| `lib/do.eu`, `tests/harness/203_do_monad.eu` | `specs/2026-07-24-ef1-combined-effect-monad-design.md` |
| `src/eval/stg/parallel/` | `specs/2026-07-25-pp-parallelism-design.md` |
| `lib/contract.eu`, `src/eval/stg/contract.rs`, `typedata.rs` ("SV3") | `specs/2026-07-26-sv3-structural-contracts-design.md` |
| Dicts and sets, here and in `memory/` ("design note") | `plans/2026-11-12-dict-design.md` |

"§A5", "§B6" and the like, in the type checker and the language server, are
sections of older specs. `git show 0.7.0.1851:docs/development/NAME` shows one:

| Section | Document |
|---|---|
| A1, A2 | `row-polymorphism-and-dict-spec.md` |
| A3 | `recursive-types-spec.md` |
| A4, A5, A6 | `literal-types-and-narrowing-spec.md` |
| A7 | `alias-reference-tooling-spec.md` |
| A10 | `monad-type-checking-spec.md` |
| B1 | `higher-kinded-types-spec.md` |
| B2, B8 | `operator-constraints-and-monad-types-spec.md` |
| B5, B6 | `partiality-and-indexed-access-spec.md` |
| B7 | `prelude-type-cache-spec.md` |
| B9 | `row-inference-spec.md` |
