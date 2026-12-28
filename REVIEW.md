# REVIEW.md — eucalypt

Criteria `rig-review` applies to every PR, read from `master`. They come on
top of its own gates; where this file and the reviewer's definition differ,
the stricter rule applies.

## Blocking

**CI first.** Read the checks on the PR's current head before anything
else. Never merge on a failing or pending check — no exceptions. A failing
check is named first in the send-back.

**Code review skill.** Run a code-review skill (`/code-review`) on the diff
as well as reading it yourself. It is mandatory here, not optional.

**The check.** In your worktree, all clean:

```bash
cargo fmt --all -- --check
cargo clippy --workspace --all-targets -- -D warnings
cargo test
```

`--workspace` matters: without it the `xtask` crate is silently unlinted.

For a PR from outside (from a fork, or opened by another account, Dependabot
included), CI's result on the current head stands in for the check, and
nothing of the PR is built, tested or run in the session: it holds the
session's credentials. This wins over every section below that has you run
something yourself, fault injection and the evidence for engine fixes
included: say in the verdict that such evidence is unproven.

**Panics are P1.** A panic, failed assertion or `expect()` reachable from a
user program is a P1 defect. A fix converts it to an `ExecutionError` or
`CoreError` diagnostic or removes its cause, and carries a regression test.
A PR that adds a user-reachable panic path is sent back.

**Regression tests are proved by breaking the code they guard.** For every
bug fix, repeat the fault injection yourself: break the code under test,
confirm the test FAILs, restore it, confirm it PASSes. Do not take the
author's word for it; the PR must also state that it was done (a Markdown-only
PR is exempt, see *Harness tests*). A test that cannot fail blocks the PR.

**Harness tests.** Every PR includes harness tests in `tests/harness/`. No
tests is a send-back. Each test must gate
— a failing assertion fails `cargo test` — with each target's `RESULT`
computed from its checks (`docs/guide/testing.md`; the pattern in
`tests/harness/174_spec_validation.eu` (target `test-union-as-spec`) and
`tests/harness/182_typedata_alias_resolution.eu`). A target with checks
must run: name it `test-*` or give it `verify:` metadata.

Three exceptions. A lockfile-only change (dependency versions, no source
change) needs no harness test. A PR whose changes are all Markdown files
(`*.md`) needs no harness test and no fault-injection statement; a version
bump touches `Cargo.toml`, so is not covered. A change no `.eu` program can
reach (an internal layer, or a path no program can currently trigger) is gated
instead by unit tests that are fault-injection verified, and the PR says
why no harness test is possible.

**Language server requests.** A PR that adds or changes a language server
request type includes, for each such type, one smoke test that sends the
request to a running `eu lsp` over a real stdio connection and checks the
response (`tests/lsp_stdio_test.rs`). The in-process tests call the handlers
directly, so they cannot see a request that is never routed. A PR without
one is sent back.

**Harness layout.** New checks go into an existing topic file in
`tests/harness/` (a new target, or new checks in an existing one) wherever
one fits. A new file is only for a new topic: it is named by topic, uses a
number no other file in its directory uses, and is never named after a bead
or plan phase. Cite the bead in doc metadata instead. A misplaced,
bead-named or duplicate-numbered file is a presentation finding (*Findings
are finished in the PR*).

**Eucalypt style.** Every `.eu` file in the diff, harness tests and error
fixtures included, follows `docs/eucalypt-style.md`. In particular: `then`
rather than `if` (or a two-way `cond`) for a simple two-way test;
juxtaposed `f[…]` and `g{…}` calls rather than `f([…])` and `g({…})`; and
backtick doc metadata rather than `#` comments to document a declaration.
A violation is a presentation finding (*Findings are finished in the PR*).

**No clippy suppression.** A new `#[allow(...)]`, `#![allow(...)]` or
`#[expect(...)]` for a clippy lint, or a lint relaxed in configuration, is a
send-back unless the owner permitted that suppression explicitly. Fix the
warning instead.

**Engine performance claims.** A performance number comparing execution
configurations, in the PR or anything it adds (CHANGELOG, ROADMAP, a
release gate, a bead, a report), cites a dated report or a ledger row
produced under `docs/superpowers/engine-ab/PROTOCOL.md` or a protocol like
it, and carries a confidence label (measured-verified, measured-single or
projected). Benchmark numbers an agent reports are verified independently
from a clean build (`cargo clean && cargo build --release`) before they are
accepted. See `CLAUDE.md` "Engine Performance Claims — Mandatory Protocol".

**PR bodies under 50 lines.** State what changed, why, how it was verified
and what is open. Analysis, measurements and narrative belong in
`docs/superpowers/reports/` or `docs/superpowers/plans/`, linked.

**Specs and beads.** If the bead references a spec in
`docs/superpowers/specs/`, every phase, deliverable and success criterion
it lists is implemented, verified against the code. A PR that skips a
phase is incomplete: send it back.

**Semantic equivalence**, for any optimisation, refactor or backend change:
no `Smid::default()` in new code; edge-case inputs tested; error paths,
evaluation order and source locations unchanged; observable behaviour
identical.

**Evidence for fixes in GC, memory or the engine.** An unchanged
`tests/harness/errors/` corpus across both prelude modes (source, and blob
via `cargo xtask prelude-compile` / `scripts/blob-mode-tests.sh`),
reproduced by you rather than taken from the author, plus your own fault
injection on the regression test.

**Documentation.** New features have docs; changed behaviour has its docs
changed. Generated prelude reference pages are regenerated, not edited.

**Safety.** Memory management, GC interactions and signal safety are read
for correctness, not only exercised by tests.

**Architecture.** A domain-specific mechanism where a general one exists or
should — a hard-coded special case for particular types or functions,
metadata that bypasses the type system, duplicated logic that should be
unified — is a finding.

**Security alerts.** Dependabot and security alerts block like a build
failure, as `CLAUDE.md` says: a PR that introduces one is sent back, and
while an alert is open, a PR that is not its fix waits behind it.

**Language.** UK English in code, comments and docs.

## Findings are finished in the PR

A review finding is fixed in the PR that raised it, not deferred to a
follow-up bead. Where the reviewer's definition lets an author leave
non-blocking items for later, this section is the stricter rule.

**Never graded non-blocking.** These block, whatever their size, in code
the PR adds or changes or in behaviour its tests exercise:

- a correctness defect: a wrong result; behaviour that contradicts its
  doc string or docs, unless the reviewer has established that the code is
  right and the text wrong; a hang, abort or panic; a result that differs
  between source and blob prelude modes; a diagnostic that points at the
  wrong place;
- a test that can pass without exercising what it claims to: it does not
  gate, cannot fail under fault injection, or is never run.

When in doubt whether a finding is one of these, it is.

**Presentation findings never send a PR back.** A finding is presentation
when the code and tests are right, and fixing it changes neither what any
program does nor what any test checks: style, naming, wording, where a
test or a figure lives, a missing confidence label on a figure the reviewer
reproduced, the PR body, or a doc, comment or example that misdescribes
code the reviewer has confirmed is right. It is non-blocking even where
*Blocking* above asks for the thing it breaks; this rule wins over that
section and over the reviewer's definition. A missing test, missing docs
for a new feature and a figure the reviewer cannot reproduce are not
presentation.

**Non-blocking findings are fixed before merge.** Every other finding
(presentation, a small refactor, an edge case worth a check) is fixed in
this PR, or answered on the PR with the reason it does not apply. A review
that finds no blocking items but some non-blocking ones posts the verdict
`pass after fixes` and does not merge. Once the author has pushed, one
**fixes check** by a fresh `rig-review` confirms each item is fixed or
answered and that the new commits add nothing blocking, then merges under
this file as usual. There is one check for the PR, not one per reviewer,
even where two reviewed it. It reads only the changed lines: CI on the new
head stands in for *The check*, and the code-review skill is not run
again. A small push after a pass, such as a merge of `master`, gets the
same check. A push that changes what the code does beyond the listed
findings gets a re-review instead, or the confirm review if round 2 has
run; after a confirm review it goes to the owner. A fixes check is not a
review round (*Review rounds*).

**Follow-up beads are for separate work only.** A finding becomes a new
bead only when it cannot reasonably be done in this PR: it lies in another
subsystem, needs a design or an owner decision, or is larger than the PR
itself. The bead says why, and the PR body lists it. Neither reviewers nor
coordinators file a bead for each leftover by default, and a finding
already listed above as never non-blocking cannot be split off this way.

## Owner review filter

The owner reviews and merges these personally:

- **Any new intrinsic or new prelude API**, unless it is *specified in
  advance* (below).
- **Any new language feature, or any deliberate change to what a construct
  means** — a semantic change the PR set out to make.
- **A PR from an open-ended "find things to improve" dispatch** — work
  that went looking for docs, diagnostics or performance changes to make
  rather than being given a specific task. A PR is of this kind if its
  bead or body says so or its dispatch was open-ended. Directed work, given
  a specific task, is not in this filter.
- **A PR carrying "Do not merge — owner review"** or an equivalent explicit
  hold, from any account. The hold binds every agent regardless of later
  activity, review state or CI, and is released only by an owner decision.
  Agents post on GitHub as the owner's own login, so a comment from that
  login, including a "hold released" comment or any similar release or
  approval, does not count. An owner decision counts only when (1) the owner
  gives it first-hand in a session's chat and the coordinator records it as
  a numbered decision, or (2) the owner presses merge on the PR themselves.
  Agents never merge a PR that carries the `owner-review` label or a "Do not
  merge — owner review" hold, and never remove or release a hold. They
  never post one either, with one exception: the confirm reviewer that
  escalates under *Review rounds* posts one.

**Specified in advance.** A new intrinsic, a new prelude function or
namespace, or a deliberate change to an existing prelude function's
behaviour (such as a rename with an alias, or a deprecation) is not in this
filter when its names, signatures and behaviour are fixed in advance by the
owner: in an owner-merged plan of record under `docs/superpowers/plans/`,
or in owner decisions recorded on the PR's bead. Such a PR:

- implements what the plan or bead fixes, exactly. Any deviation, or any
  observable choice the plan and bead leave open (a name, an argument order,
  an error case, a rendering), puts the PR back in the filter. Say which in
  the review; don't decide it yourself.
- needs a **second independent review**, as for the sensitive areas below.
- carries the `api-review` label, so the owner can review every such change
  before the next release. The PR body links the plan section or bead
  decision it implements.

A new language feature or a change to what a construct means is never
specified in advance this way: it stays in the filter.

**Bug fixes proceed; intentional semantic changes stop.** That is the line.
A bug fix restores intended behaviour, so it is reviewed and merged under
the normal gates however deep it reaches — the engine, the GC, the
allocator, the memory layout. Depth is not the test; intent is. A PR that
fixes a defect in `return_meta` is reviewed here; a PR that changes what
`return_meta` is *for* is the owner's. When you genuinely cannot tell
whether a change is a fix or a deliberate semantic change, ask the
dispatching session; do not hold by default.

## Sensitive areas

| Area | Rule |
|---|---|
| GC or memory management (`src/eval/memory/`, and allocation or object layout elsewhere) | second independent review |
| Unsafe code (any `unsafe` block, function, impl or trait added or changed) | second independent review |
| The prelude blob wire format (`src/eval/stg/wire_format.rs`, `src/eval/stg/blob.rs`, the blob's encoding) | second independent review |
| Engine defaults (default engine, dispatch mode, heap limit, GC parameters, demand analysis on or off) | second independent review |
| Release machinery not run by a workflow holding write access or a secret (`install.sh`, `build-meta.yaml`, version bumps) | second independent review |
| Release machinery that is, or is run by, a workflow holding write access or a secret (release jobs, `build.eu` in them, `scripts/generate-homebrew-formula.sh`, `homebrew-bump.yml`, `docs.yaml`) | the owner merges |
| Any new intrinsic; new language feature or deliberate semantic change; open-ended "find things to improve" PRs; held PRs | the owner merges |
| A new intrinsic or prelude API specified in advance (see *Owner review filter*), implemented exactly as specified and labelled `api-review` | second independent review |
| `.github/`, `.beads/` configuration, `.claude/`, `.rig/`, `REVIEW.md`, `AGENTS.md`, and the parts of `CLAUDE.md` that say who merges | the owner merges |
| CI that gates merging: workflows, the scripts CI runs (`scripts/blob-mode-tests.sh`, `scripts/diagnostics-gate.sh`, `scripts/test-doc-examples.py`, `scripts/check-tree-sitter-corpus.py`, …), lint and test-runner configuration | the owner merges |
| A PR from outside (from a fork, or opened by another account) | the owner merges |
| A Dependabot PR that bumps one existing dependency, a tool CI or the check runs among them, to a patch or minor release, and changes nothing but that dependency's version and the lockfile entries the bump brings: no package added to the lockfile, none moved across a major version, none fetched from a different source (registry, URL or git repository), and no change to a tool's configuration or to how the check invokes it. For a tool, every workflow that runs it declares read-only `permissions:` and uses no secrets, and nothing in its release notes from the old version to the new disables, skips or loosens a check or changes a default so it checks less. On a 0.x version, a change to the first non-zero part (0.3 to 0.4, 0.0.3 to 0.0.4) is a major bump. This class wins over the outside-PR row and, for a tool, the gating-CI row. | agent-merged after review |
| A Dependabot PR that fits the Dependabot row of this table in every respect but one: the dependency it bumps, or a package whose lockfile entry the bump brings, moves across a major version (on 0.x, a change to the first non-zero part). Neither reviewer runs the PR's code, and CI's result on the current head stands in for the check. Each reviewer reads, for itself, the upstream release notes for every version the bump crosses, of the dependency and of each package the lockfile moves across a major version, and checks where this repository uses what they break; a breaking change that reaches code CI does not exercise blocks the PR. This class wins over the outside-PR row and, for a tool, the gating-CI row. | second independent review |
| Only external actions' `uses:` refs change, in workflows that declare read-only `permissions:` and use no secrets. This class wins over the `.github/` and gating-CI rows and, for a Dependabot PR, the outside-PR row. | agent-merged after review |

A second independent review is one by a separately dispatched `rig-review`
that formed its verdict without reading the first, recorded as a comment on
the PR. Two reviewers are for the first round only: one `rig-review` does
each later re-review, confirm review or fixes check, and its pass stands
for both once every finding either reviewer raised is resolved. If the
second review had not run when the first sent the PR back, or the fixes
bring the PR into one of these areas, it is still due, on the fixed head,
and nothing merges until it has passed or its findings are resolved. The
owner sees these changes at release rather than per PR. Where release
machinery is a workflow holding write access or a secret, or a script such
a workflow runs, the owner-merges row above applies.

## Review rounds

This section sets the review round limit that the reviewer's definition
defers to; it replaces that definition's default rather than competing with
it as a stricter or looser rule. A PR gets two review rounds, the first
review and one re-review, and then at most one **confirm review**. When
round 2 still finds blocking items, its reviewer sends the PR back as in
round 1 and posts no owner hold. Once the author has pushed fixes, a fresh
`rig-review` runs the confirm review on the new head; its verdict line reads
`rig-review round 3 (confirm): <verdict> at <head SHA>`:

- **Scope.** It checks that each blocking finding raised in round 2, or
  by a second independent review still open, is fixed: "round-2 blocker"
  below means either. It also reviews the diff between round 2's head and
  the new head; if that head is no longer an ancestor (a rebase, a
  force-push), it compares the PR's own changes at the two heads (as `git
  range-diff` does), and anything master brought in is out of scope. It
  is not a new open-ended review: anything else is out of scope this
  round. CI on the new head is read first, as in every round.
- **One reviewer**, as for every review after the first round, also where
  this file requires a second independent review (*Sensitive areas*).
- **Pass.** If every round-2 blocker is fixed, nothing the fix commits
  changed is blocking, and CI on the new head is green, an agent may merge
  under this file as usual.
- **Escalate.** If a round-2 blocker is still open (unfixed, or disputed
  rather than fixed), or the confirm review finds a new blocking item, the
  confirm reviewer posts one comment listing each open blocker for the
  owner, with the hold "Do not merge — owner review", and leaves the PR
  open. This is the only hold an agent posts (*Owner review filter*). No
  further round runs.

Unchanged: a PR this file reserves for the owner still goes to the owner
after any pass, and an explicit hold still binds every agent and is
released only by an owner decision (*Owner review filter*).

## Merging

Method: merge commit, to `master` only. On a pass agents may merge,
`rig-review` switches auto-merge on with `merge_method=merge` (never
`squash`), then posts its `pass` verdict line; the `rig-review status`
workflow turns that line into the `rig-review` commit status, and GitHub
merges once it and CI pass under the `master` ruleset. Wherever this file
says an agent merges, it means exactly this: no agent calls a merge
endpoint.

Every verdict comment ends in its verdict line. A PR the owner merges
(*Owner review filter*, the owner-merges rows of *Sensitive areas*, a held
PR) gets `wait owner` or `wait held`, a first review that needs a second
gets `wait second-review`, and `pass after fixes` gets `fail fixes`: none
of those statuses lets GitHub merge, and the owner merges by hand.

Before switching auto-merge on, confirm the PR's base is `master`: a PR
based on another branch merges cleanly, reports MERGED with CI green, and
never reaches `master`. Once GitHub has merged, the dispatching session
fetches and confirms `origin/master` contains the reviewed head's changes.

## Worth flagging, not blocking

- New or bumped dependencies, and changes to `Cargo.lock` beyond them
- Changes to a spec or protocol under `docs/superpowers/`
- Performance figures added to CHANGELOG or ROADMAP
- A bug fix that changes observable output, even to correct it
- Anything reserved for the owner that this PR only borders on
