# How the harness tests reach a verdict

[Testing with Eucalypt](../guide/testing.md) describes `eu test` and the
default verdict. This page holds what matters only to eucalypt's own tests,
in `tests/harness/`.

- **Compute `RESULT` from the checks**, so that each one is in the verdict.
  `tests/harness/174_spec_validation.eu` (its `test-union-as-spec` target)
  and `tests/harness/182_typedata_alias_resolution.eu` gather their checks
  into a list and finish with `all-true? then(:PASS, :FAIL)`.
- **Assertions meant to fail** need `verify: ["unguarded-expectation"]`.
  `tests/harness/125_expectations.eu` checks that `//=` and `//!` return
  `false` on a mismatch, so it prints `EXPECT FAILED` as part of passing.
- **A check that expects `false`** goes into the list as the raw result of the
  predicate, not wrapped in `//=>`: see
  `tests/harness/182_typedata_alias_resolution.eu` and
  `tests/harness/183_widen_type_def_literals.eu`.

The verdict machinery itself — `compute-verdict`, the `EXPECT FAILED`
check and the overall verdict over every target — is written in
`lib/test.eu` against intrinsics only, through its `verdict-kernel`
helpers, and calls no prelude function. The harness tests the prelude
with this library, so a fault in a prelude function such as `all`,
`all-true?` or `any` can make a target's own checks wrong, but cannot
turn a failing verdict into a passing one.
