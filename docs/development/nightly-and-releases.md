# The nightly run and releases

`.github/workflows/build-rust.yaml` checks every pull request and every push to
master. The checks that are too slow for that, and the release builds, are in
`.github/workflows/nightly.yaml`:

- the GC-verified harness and AddressSanitizer;
- the harness under `EU_GC_STRESS=1` on aarch64;
- the harness on the byte-dispatch path, with and without a prelude blob;
- the release builds for Linux (x86-64 and aarch64), macOS and Windows, each
  of which runs the harness on the binary it built.

It runs every night on the head of master, and by hand on any commit. A nightly
run never makes or changes a release.

## What this means for a change

A fault that only these checks can find reaches master, and shows up the next
night. So run the GC-verified harness yourself, on the files your change
affects, before you open a pull request that touches memory management, a
built-in or the engine ([GC-Verified Harness](gc-implementation.md#gc-verified-harness)),
or start a run on your branch:

1. Open [the workflow](https://github.com/curvelogic/eucalypt/actions/workflows/nightly.yaml)
   and press **Run workflow**.
2. Choose the branch. To check another commit, give its SHA or tag as `commit`.

## A red run

GitHub emails the person who last changed the workflow's schedule, and the
badge in the README turns red (it ignores runs started by hand). Treat it as a
failure on master: compare the run's commit with that of the last green run to
find what changed, and fix it before the next release.

## Making a release

1. Merge the release pull request, which raises the version and adds
   `docs/release-notes/<version>.md`.
2. Wait for `build-rust.yaml` to pass on master for that commit.
3. Start the nightly workflow from master with **draft-release** ticked, and the
   release commit's SHA as `commit` if master has moved on. It takes about 45
   minutes.
4. The run makes the draft release if every check in it passes. It stops
   without changing anything if the commit is not on master, if `build-rust.yaml`
   has not passed for it, or if the version is already published.
5. Publish the draft. That starts `homebrew-bump.yml`, which opens a pull
   request for the Homebrew formula.
