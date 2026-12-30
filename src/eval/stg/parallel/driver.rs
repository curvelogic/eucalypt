//! The engine-neutral parallel-map driver shared by the `par-*` intrinsics.
//!
//! `par-map` is the sole parallel primitive; the reduction combinators
//! (`par-sum`/`par-max`/`par-min`/`par-concat`) are prelude wrappers that pipe
//! `par-map` into the exact sequential prelude reducer, so they are
//! byte-for-byte identical to their sequential forms by construction.
//!
//! The driver runs entirely against [`Cx`]. On unix, above a
//! size threshold and with more than one worker, it forks workers who each
//! deep-force and serialise their contiguous index chunk into a shared arena;
//! the parent deserialises in index order. Below threshold, with W ≤ 1, on a
//! non-unix platform, or if the fork path fails for any reason, it evaluates
//! sequentially — and, crucially, the sequential path shares the same
//! serialise/deserialise codec, so both paths produce the identical value and
//! the identical boundary error.
//!
//! Because both paths share the codec, the sequential path is a *fallback*
//! and not an oracle: comparing the two cannot detect a codec defect. The
//! oracle is `map`, which is what the tests compare against.
//!
//! The driver has to hold N results while it makes each one, so it is a
//! `Rooted` built-in: what it holds is in slots of its [`Cx`], which the
//! collector keeps up to date.

#[cfg(unix)]
use crate::common::sourcemap::Smid;
use crate::eval::{
    error::ExecutionError,
    machine::cx::{Cx, Handle},
    stg::parallel::serialise,
};

/// Default minimum element count before forking is even considered.
///
/// `par-*` is an explicit caller opt-in: writing `par-map` over `map` already
/// says "I want this forked", so the runtime no longer second-guesses that
/// with a predicted-benefit gate. The corpus evidence that retired the old
/// 1024-element gate (eu-2obtj) showed it rejecting exactly the workloads
/// where forking pays most — 185 heavy elements at 7.2x, 4 very heavy
/// elements at 3.8x — both far below the old threshold. The only remaining
/// count condition is the degenerate `n < 2`, where there is nothing to
/// parallelise. `EU_PP_THRESHOLD` remains as a tuning/testing escape hatch
/// (chiefly so tests can force, or suppress, the fork path deterministically);
/// it is not needed for ordinary use. See `docs/guide/parallelism.md` for the
/// measured fixed per-call fork overhead callers should weigh against very
/// cheap tiny workloads.
#[cfg(unix)]
const DEFAULT_THRESHOLD: usize = 2;

/// Per-element arena byte budget used to size the (virtual, demand-zero)
/// mapping; a worker whose serialised result set overflows its segment simply
/// fails and the driver falls back to sequential.
///
/// The budget is per *input* element, which is the right measure for
/// `par-map`/`par-sum`/`par-max`/`par-min`, whose results are one value each.
/// It is only a heuristic for `par-concat`, whose results are lists of
/// unrelated size: a `par-concat` that expands each element into more than
/// ~4 KiB of serialised data overflows its segment and degrades to a silent
/// sequential run — correct, but never parallel. Raising the cap (or sizing it
/// from a sampled first result) is the fix if that becomes a real workload
/// rather than a hypothetical one; `EU_PP_TRACE=1` reports the fallback, so it
/// is at least visible.
#[cfg(unix)]
const PER_ELEM_CAP: usize = 4096;

/// Ceiling on the arena's virtual size.
#[cfg(unix)]
const ARENA_MAX: usize = 256 << 20;

#[cfg(unix)]
fn env_usize(name: &str, default: usize) -> usize {
    std::env::var(name)
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(default)
}

/// Whether `EU_PP_TRACE=1` asked us to report which path each `par-*` took.
///
/// The parallel path is invisible by construction — same value, same errors —
/// so without this there is no way for a user (or a test) to tell a fork from
/// the sequential fallback, and a silently-never-forking build looks exactly
/// like a working one.
#[cfg(unix)]
fn trace_enabled() -> bool {
    std::env::var("EU_PP_TRACE").as_deref() == Ok("1")
}

/// Whether `EU_PP_STRICT=1` asked us to treat a fork-path fault as an error
/// rather than falling back to sequential evaluation.
#[cfg(unix)]
fn strict_mode() -> bool {
    std::env::var("EU_PP_STRICT").as_deref() == Ok("1")
}

/// A fork-path fault: normally "quietly fall back to sequential"
/// (`Ok(false)`), but a hard error under `EU_PP_STRICT=1`.
///
/// The fallback is what makes `par-*` a transparent advisory, and it is also
/// what makes worker code untestable by comparing output: a worker that dies
/// produces the *right* answer, because the parent re-runs the whole map
/// sequentially. Any defect confined to the worker loop — a stale heap handle,
/// a serialiser fault, a bad chunk bound — is therefore invisible to every
/// equivalence test by construction, which is exactly the shape of gate that
/// cannot fail. `EU_PP_STRICT=1` removes the safety net so a test can see it.
/// It is a diagnostic switch: production code wants the fallback.
#[cfg(unix)]
fn fork_fault(smid: Smid, combinator: &str, what: &str) -> Result<bool, ExecutionError> {
    if strict_mode() {
        Err(ExecutionError::Panic(
            smid,
            format!(
                "{combinator}: the parallel path failed ({what}) and EU_PP_STRICT=1 \
                 forbids the sequential fallback"
            ),
        ))
    } else {
        Ok(false)
    }
}

#[cfg(unix)]
fn trace(combinator: &str, n: usize, what: std::fmt::Arguments<'_>) {
    if trace_enabled() {
        eprintln!("{combinator}: {n} elements — {what}");
    }
}

/// Decide the worker count. Returns 1 to mean "run sequentially".
#[cfg(unix)]
fn decide_workers(n: usize) -> usize {
    let threshold = env_usize("EU_PP_THRESHOLD", DEFAULT_THRESHOLD);
    if n < threshold || n < 2 {
        return 1;
    }
    let default_w = std::thread::available_parallelism()
        .map(|p| p.get().saturating_sub(1))
        .unwrap_or(1);
    let w = env_usize("EU_PP_WORKERS", default_w);
    w.min(n).max(1)
}

/// `par-map(f, xs)` — the parallel map primitive. `f` is argument `f` of the
/// call, which must be something that can be called, and `xs` is argument
/// `xs`, already evaluated by the wrapper's strictness.
///
/// Sets the machine result to the mapped list in index order — identical to
/// `xs map(f)` for the finite, fully-consumed lists these workloads use.
///
/// The wrapper (`super::intrinsic::ParMap`) has already evaluated the whole
/// spine of `xs`. [`Cx::elements`] would write each cell back if it had not,
/// so the list's next reader never finds a stream already consumed (eu-14ya9).
pub fn par_map(
    cx: &mut Cx<'_, '_>,
    f: usize,
    xs: usize,
    combinator: &str,
) -> Result<(), ExecutionError> {
    let f = cx.callable(f)?;
    let xs = cx.arg(xs)?;
    let xs = cx.force(xs)?;
    let elems = cx.elements(xs)?;

    #[cfg(unix)]
    {
        // Forking is only safe where a host has vouched for the process
        // (spec §2/§4): a child inherits every lock in whatever state the
        // threads that no longer exist left it in. The `eu` CLI opts in
        // for evaluation; the LSP server, the WASM API and the libtest
        // harness do not, and simply do not fork — the sequential path
        // gives the identical answer.
        let n = elems.len();
        let w = decide_workers(n);
        if w < 2 {
            trace(combinator, n, format_args!("sequential (below threshold)"));
        } else if super::fork::in_worker() {
            trace(combinator, n, format_args!("sequential (inside a worker)"));
        } else if !super::fork::process_is_fork_safe() {
            trace(
                combinator,
                n,
                format_args!("sequential (process is not a declared fork-safe host)"),
            );
        } else if try_parallel(cx, f, &elems, w, combinator)? {
            trace(combinator, n, format_args!("forked {w} workers"));
            return Ok(());
        } else {
            trace(
                combinator,
                n,
                format_args!("sequential (fork path declined)"),
            );
        }
    }

    sequential_map(cx, f, &elems, combinator)
}

/// Apply `f` to one element and byte-encode the result into `out`, evaluating
/// it fully.
fn map_and_serialise(
    cx: &mut Cx<'_, '_>,
    f: Handle<'_>,
    elem: Handle<'_>,
    combinator: &str,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    cx.frame(|cx| {
        let call = cx.alloc(|nc| nc.apply(nc.peek(f), nc.peek(elem)))?;
        serialise::force_and_serialise(cx, call, combinator, out)
    })
}

/// Sequential fallback (also the parallel path's fallback): map every element
/// and set the result list.
///
/// Each result goes through the serialisation codec, so the sequential path
/// normalises values and raises the boundary error as the parallel path does.
fn sequential_map(
    cx: &mut Cx<'_, '_>,
    f: Handle<'_>,
    elems: &[Handle<'_>],
    combinator: &str,
) -> Result<(), ExecutionError> {
    let mut results = Vec::with_capacity(elems.len());
    let mut buf = Vec::new();
    for elem in elems {
        buf.clear();
        map_and_serialise(cx, f, *elem, combinator, &mut buf)?;
        results.push(serialise::deserialise_value(cx, &mut &buf[..])?);
    }
    let list = cx.list(&results)?;
    cx.give(list)
}

/// Contiguous even partition of `0..n` into `w` chunks; chunk `i` is
/// `[start, end)`. The first `n % w` chunks are one longer.
#[cfg(unix)]
fn chunk_bounds(n: usize, w: usize, i: usize) -> (usize, usize) {
    let base = n / w;
    let rem = n % w;
    let start = i * base + i.min(rem);
    let len = base + if i < rem { 1 } else { 0 };
    (start, start + len)
}

/// Attempt the COW-fork parallel path. Returns `Ok(true)` if it completed and
/// set the machine result, `Ok(false)` if the caller should fall back to the
/// sequential path (fork/serialisation issue). A genuine user error surfaces on
/// the sequential re-run, so this never returns `Err` for a worker fault.
#[cfg(unix)]
fn try_parallel(
    cx: &mut Cx<'_, '_>,
    f: Handle<'_>,
    elems: &[Handle<'_>],
    w: usize,
    combinator: &str,
) -> Result<bool, ExecutionError> {
    use super::arena::Arena;
    use super::fork::run_workers;

    let n = elems.len();
    let smid = cx.annotation();
    // An explicit floor/ceiling rather than `clamp`, which panics when the
    // computed minimum exceeds the maximum (absurd `EU_PP_WORKERS`).
    let floor = (w.saturating_mul(16 + 64)).min(ARENA_MAX);
    let size = n.saturating_mul(PER_ELEM_CAP).max(floor).min(ARENA_MAX);
    let arena = match Arena::new(size, w) {
        Ok(a) => a,
        Err(_) => return fork_fault(smid, combinator, "could not map the shared arena"),
    };

    // Workers run in their own COW address space; mutating the machine there is
    // private to each child (spec §4). We serialise into disjoint segments.
    let worker = |wi: usize| -> Result<(), ExecutionError> {
        // Mark this child a PP worker so that any attempt to advance an impure
        // streaming producer fails here rather than stealing the parent's
        // shared fd offset (spike R2). Failing the worker costs only a
        // sequential re-run in the parent, which consumes the producer
        // correctly — so `par-*` stays a transparent advisory.
        crate::eval::stg::stream::enter_parallel_worker();
        cx.forked();
        let (start, end) = chunk_bounds(n, w, wi);
        let mut writer = arena.writer(wi);
        let mut buf = Vec::new();
        for elem in &elems[start..end] {
            buf.clear();
            map_and_serialise(cx, f, *elem, combinator, &mut buf)?;
            writer
                .push(&buf)
                .map_err(|_| arena_overflow_error(smid, combinator))?;
        }
        writer.finish();
        Ok(())
    };

    // The worker closure holds `&mut cx`; `run_workers` consumes it and
    // invokes it only inside forked children (one call per child address
    // space), so the aliasing the borrow checker cannot see never occurs at
    // runtime. Moving it into `run_workers` releases the borrow on return, so
    // the parent can reuse `cx` for reassembly below.
    let join = run_workers(w, worker);

    if let Err(e) = join {
        // Any worker fault → sequential re-run, which surfaces the real error
        // with a proper source location if there is one.
        return fork_fault(smid, combinator, &e.to_string());
    }

    // Parent reassembles in worker-index (= global index) order, in a frame of
    // its own so that a fault lets the partial results go before the
    // sequential re-run.
    //
    // Each segment is checked against the chunk length the parent assigned it,
    // not merely the total: a short read in one segment compensated by a long
    // read in another would pass a total-only check and silently reassemble
    // the results in the wrong order — the one thing the design promises
    // cannot happen. A corrupt count header can produce exactly that shape
    // (see the arena's own `reader_rejects_corrupt_count` test).
    cx.frame(|cx| {
        let mut results = Vec::with_capacity(n);
        for wi in 0..w {
            let (start, end) = chunk_bounds(n, w, wi);
            let expected = end - start;
            for mut rec in arena.reader(wi) {
                match serialise::deserialise_value(cx, &mut rec) {
                    Ok(v) => results.push(v),
                    // Neither is a fault in the arena. The copies did not fit
                    // the heap limit, and the sequential path would build the
                    // same values; or the user stopped the program.
                    Err(e) if e.is_heap_limit() || matches!(e, ExecutionError::Interrupted) => {
                        return Err(e)
                    }
                    Err(_) => return fork_fault(smid, combinator, "corrupt record in the arena"),
                }
            }
            let got = results.len() - start;
            if got != expected {
                let what = format!("worker {wi} produced {got} records, expected {expected}");
                trace(combinator, n, format_args!("{what}"));
                return fork_fault(smid, combinator, &what);
            }
        }
        let list = cx.list(&results)?;
        cx.give(list)?;
        Ok(true)
    })
}

#[cfg(unix)]
fn arena_overflow_error(smid: Smid, combinator: &str) -> ExecutionError {
    // Surfaced only inside a worker; it becomes a non-zero exit and the parent
    // falls back to sequential, so this message is diagnostic only.
    ExecutionError::Panic(
        smid,
        format!("{combinator}: worker result set overflowed its arena segment"),
    )
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn chunk_bounds_partition_exactly() {
        for &(n, w) in &[(10usize, 3usize), (12, 4), (7, 4), (1, 1), (5, 5), (0, 3)] {
            let mut covered = Vec::new();
            let mut last_end = 0;
            for i in 0..w {
                let (s, e) = chunk_bounds(n, w, i);
                assert_eq!(s, last_end, "contiguous for n={n} w={w} i={i}");
                assert!(e >= s);
                for k in s..e {
                    covered.push(k);
                }
                last_end = e;
            }
            assert_eq!(last_end, n, "covers all of 0..{n} for w={w}");
            covered.sort_unstable();
            assert_eq!(covered, (0..n).collect::<Vec<_>>());
        }
    }
}
