#![cfg(not(target_arch = "wasm32"))]
//! GC trigger policy gates (beads eu-oaz72.4, eu-oaz72.73).
//!
//! Before eu-oaz72.4 the collector ran only once the heap reached its
//! limit: with the 32 GiB default it never ran at all (programs grew until
//! the kernel killed them), and under a small `--heap-limit-mib` it ran on
//! nearly every poll once at the limit, growing past it rather than
//! failing. Collections are now triggered by allocation volume since the
//! last collection, and live data the limit cannot hold is an error.
//!
//! Medium objects (more than a line, less than a block) once always took a
//! fresh block, so the heap grew with their allocation volume however
//! little was live, and past `--heap-limit-mib`, which only checked live
//! data (eu-oaz72.73). They now reuse swept blocks, and the blocks held
//! answer to the limit too.
//!
//! These spawn the compiled `eu` binary and use `tempfile`, so they are
//! excluded from the wasm32 target.

use std::path::Path;
use std::process::Command;
use std::time::Duration;

mod common;
use common::run_with_deadline;

fn eu_binary() -> &'static Path {
    Path::new(env!("CARGO_BIN_EXE_eu"))
}

/// Read a numeric statistic, wherever it is nested, from the JSON
/// `--statistics-file` wrote.
fn statistic(stats: &Path, key: &str) -> u64 {
    fn walk(v: &serde_json::Value, key: &str) -> Option<u64> {
        match v {
            serde_json::Value::Object(m) => m
                .get(key)
                .and_then(|x| x.as_u64())
                .or_else(|| m.values().find_map(|x| walk(x, key))),
            serde_json::Value::Array(a) => a.iter().find_map(|x| walk(x, key)),
            _ => None,
        }
    }
    let json: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(stats).unwrap()).unwrap();
    walk(&json, key).unwrap_or_else(|| panic!("no {key} in statistics"))
}

/// Run the medium-object churn fixture under `heap_limit_mib` and return
/// its peak heap blocks.
fn medium_churn_peak_blocks(heap_limit_mib: &str) -> u64 {
    let dir = tempfile::tempdir().unwrap();
    let stats = dir.path().join("stats.json");
    let mut cmd = Command::new(eu_binary());
    cmd.arg("--heap-limit-mib")
        .arg(heap_limit_mib)
        .arg("--statistics-file")
        .arg(&stats)
        .arg("tests/fixtures/medium_object_churn.eu")
        .env("EU_PP_THRESHOLD", "999999999");
    let out = run_with_deadline(cmd, Duration::from_secs(600)).expect("eu timed out");
    assert!(
        out.status.success(),
        "eu failed under --heap-limit-mib {heap_limit_mib}: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(String::from_utf8_lossy(&out.stdout).contains("r: 1000"));
    statistic(&stats, "peak_heap_blocks")
}

/// Medium-object churn with one set live at a time keeps the heap near
/// the minimum trigger (1,030 blocks measured) instead of growing with
/// the medium allocation volume (26,063 measured before eu-oaz72.73).
#[test]
fn medium_object_churn_reuses_swept_blocks() {
    let peak = medium_churn_peak_blocks("0");
    assert!(
        peak <= 2048,
        "medium-object churn grew the heap to {peak} blocks: medium \
         allocations are not reusing swept blocks (HeapState::replace_overflow)"
    );
}

/// Under a heap limit the blocks held, not only the live data, stay within
/// it: 32 MiB is 1,024 blocks. Measured: 901 blocks; 1,026 with medium
/// blocks reused but the footprint not enforced; 25,976 before
/// eu-oaz72.73. The bound, 15/16 of the limit, sits between.
#[test]
fn medium_object_churn_respects_heap_limit_footprint() {
    let peak = medium_churn_peak_blocks("32");
    assert!(
        peak <= 960,
        "medium-object churn held {peak} blocks under a 32 MiB (1,024-block) \
         heap limit: the footprint is not held to the limit"
    );
}

/// Run the volume-trigger loop fixture under `--heap-limit-mib limit_mib`
/// and return its `(collections, peak heap blocks)` statistics.
fn loop_fixture_stats(limit_mib: &str) -> (u64, u64) {
    let dir = tempfile::tempdir().unwrap();
    let stats = dir.path().join("stats.json");
    let mut cmd = Command::new(eu_binary());
    cmd.arg("--heap-limit-mib")
        .arg(limit_mib)
        .arg("--statistics-file")
        .arg(&stats)
        .arg("tests/fixtures/gc_volume_trigger_loop.eu")
        .env("EU_PP_THRESHOLD", "999999999");
    let out = run_with_deadline(cmd, Duration::from_secs(300)).expect("eu timed out");
    assert!(
        out.status.success(),
        "eu failed under --heap-limit-mib {limit_mib}: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(String::from_utf8_lossy(&out.stdout).contains("r: 300000"));

    (
        statistic(&stats, "collections_count"),
        statistic(&stats, "peak_heap_blocks"),
    )
}

/// With no heap limit, a program allocating far more than the minimum
/// trigger collects, and its heap stays near that trigger rather than
/// growing with total allocation.
#[test]
fn unbounded_heap_collects_on_allocation_volume() {
    let (collections, peak) = loop_fixture_stats("0");
    assert!(
        collections > 0,
        "no collection ran without a heap limit (peak {peak} blocks)"
    );
    // The minimum trigger is 1024 blocks (32 MiB); the loop's live data is
    // tiny, so the heap must stay within a small multiple of it.
    assert!(
        peak <= 4096,
        "heap grew to {peak} blocks over {collections} collections; \
         collection is not keeping pace with allocation"
    );
}

/// A heap limit well above the live data does not make the collector run
/// more often: a capped run collects about as often as an unbounded one,
/// rather than on nearly every poll (the thrashing eu-oaz72.4 reported:
/// 39,326 collections under `--heap-limit-mib 1024` against 0 unbounded).
#[test]
fn heap_limit_above_live_data_does_not_thrash() {
    let (unbounded, _) = loop_fixture_stats("0");
    let (capped, peak) = loop_fixture_stats("1024");
    assert!(
        capped <= unbounded * 2,
        "{capped} collections under --heap-limit-mib 1024 against {unbounded} \
         unbounded (peak {peak} blocks): the limit makes the collector thrash"
    );
}

/// Live data that exceeds a small heap limit is reported as an eucalypt
/// error — not grown past, thrashed on, or left to the kernel.
#[test]
fn heap_limit_exhaustion_is_an_error() {
    let mut cmd = Command::new(eu_binary());
    cmd.arg("--heap-limit-mib")
        .arg("32")
        .arg("tests/fixtures/heap_limit_exhaustion.eu")
        .env("EU_PP_THRESHOLD", "999999999");
    let out = run_with_deadline(cmd, Duration::from_secs(300))
        .expect("eu did not stop within 300s under a 32 MiB heap limit");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        !out.status.success(),
        "eu succeeded under a 32 MiB limit; expected a heap-limit error"
    );
    assert!(
        stderr.contains("heap limit exceeded") && stderr.contains("32 MiB"),
        "expected a heap-limit-exceeded diagnostic, got: {stderr}"
    );
}

/// A heap fragmented by deep recursions is compacted rather than held
/// past the limit (eu-oaz72.90). `test-compaction` in
/// `gc/gc_004_fragmentation.eu` leaves hundreds of thinly occupied blocks
/// in the unswept and recycled lists, which evacuation once never
/// considered: at 10 MiB the footprint stayed over the tolerated 15 MiB
/// (16 MiB reported) and the run failed with a heap-limit error. With
/// those blocks evacuated it passed down to 9 MiB (measured). The limit is
/// now 11 MiB: closed bindings (eu-oaz72.175) carry a slotless annotation
/// spine so error traces are unchanged, which costs about 8% more peak
/// blocks in this deep-recursion shape (1,372 to 1,482); 10 MiB no longer
/// fits, 11 MiB does.
///
/// Since eu-rskpd the limit also counts the continuation stack, the
/// collector's working memory and the evacuation copy space, which the
/// 11 MiB run held on top (65 MiB resident). The limit is now 21 MiB, the
/// least that passes in both prelude modes (56 MiB resident); with
/// evacuation disabled the run fails at 21 MiB and passes from 22.
#[test]
fn fragmented_heap_is_compacted_under_heap_limit() {
    let mut cmd = Command::new(eu_binary());
    cmd.arg("test")
        .arg("--heap-limit-mib")
        .arg("21")
        .arg("tests/harness/gc/gc_004_fragmentation.eu")
        .env("EU_PP_THRESHOLD", "999999999")
        // Stress mode evacuates every block on every collection, which is
        // not the policy under test: see
        // `stress_evacuation_compacts_fragmented_heap_under_limit`.
        .env_remove("EU_GC_STRESS");
    let out = run_with_deadline(cmd, Duration::from_secs(600))
        .expect("eu did not finish within 600s under a 21 MiB heap limit");
    assert!(
        out.status.success(),
        "gc_004_fragmentation.eu failed under a 21 MiB heap limit: fragmented \
         blocks are not being evacuated (Heap::analyze_collection_strategy)\n\
         stdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
}

/// Run `file` with `eu test` under `EU_GC_STRESS=1` (every block
/// evacuated on every collection) and `--heap-limit-mib limit_mib`.
fn stress_run_under_limit(file: &str, limit_mib: &str) -> std::process::Output {
    let mut cmd = Command::new(eu_binary());
    cmd.arg("test")
        .arg("--heap-limit-mib")
        .arg(limit_mib)
        .arg(file)
        .env("EU_PP_THRESHOLD", "999999999")
        .env("EU_GC_STRESS", "1");
    run_with_deadline(cmd, Duration::from_secs(600)).unwrap_or_else(|| {
        panic!("{file} did not finish within 600s under EU_GC_STRESS at {limit_mib} MiB")
    })
}

/// The heap limit both stress gates below run under, in MiB.
const STRESS_LIMIT_MIB: u64 = 28;

/// Assert that `file` passes under `EU_GC_STRESS=1` at
/// [`STRESS_LIMIT_MIB`], and that the heap's blocks peak at no more than a
/// quarter over that limit.
///
/// Since eu-rskpd the limit counts the memory held off the heap, so
/// passing at a tight limit no longer separates freed evacuated lines from
/// lines left marked: the smallest limit that passed was also the largest
/// at which the fault failed, and a platform's small difference (Windows
/// needed 22 MiB where Linux passed at 21) broke the gate. The peak blocks
/// separate them widely instead (debug binary, both fixtures at 28 MiB):
/// 822 to 838 blocks with the lines freed, 1,411 to 1,419 with them left
/// marked, against a bound of 1,120.
fn assert_stress_frees_evacuated_lines(file: &str) {
    let limit = STRESS_LIMIT_MIB.to_string();
    let out = stress_run_under_limit(file, &limit);
    assert!(
        out.status.success(),
        "{file} failed under EU_GC_STRESS at {limit} MiB\nstdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let dir = tempfile::tempdir().unwrap();
    let stats = dir.path().join("stats.json");
    let mut cmd = Command::new(eu_binary());
    cmd.args(["run", "--heap-limit-mib", &limit, "--statistics-file"])
        .arg(&stats)
        .arg(file)
        .env("EU_PP_THRESHOLD", "999999999")
        .env("EU_GC_STRESS", "1");
    let run = run_with_deadline(cmd, Duration::from_secs(600))
        .unwrap_or_else(|| panic!("{file} did not finish within 600s under EU_GC_STRESS"));
    assert!(
        run.status.success(),
        "{file} failed under eu run: {}",
        String::from_utf8_lossy(&run.stderr)
    );
    let block_bytes = eucalypt::eval::memory::bump::BLOCK_SIZE_BYTES as u64;
    let limit_blocks = STRESS_LIMIT_MIB * (1 << 20) / block_bytes;
    let bound = limit_blocks + limit_blocks / 4;
    let peak = statistic(&stats, "peak_heap_blocks");
    assert!(
        peak <= bound,
        "{file} peaked at {peak} heap blocks under EU_GC_STRESS at {limit} MiB, \
         over the bound of {bound}: evacuated blocks are not freed until the \
         next collection (HeapState::release_evacuated_lines)"
    );
}

/// An evacuated block is freed in the collection that evacuates it
/// (eu-oaz72.108). Its objects were line-marked before they were
/// evacuated, and those lines once stayed marked until the next
/// collection, so under `EU_GC_STRESS` the heap held about twice the live
/// data: 228 failed with a heap-limit error at 12-16 MiB. With the lines
/// freed it passed down to 10 MiB. Since eu-rskpd the gate is the peak
/// blocks (see [`assert_stress_frees_evacuated_lines`]): 822 with the
/// lines freed, 1,419 with them left marked.
#[test]
fn stress_evacuation_frees_blocks_in_the_same_collection() {
    assert_stress_frees_evacuated_lines("tests/harness/228_meta_body_memoisation.eu");
}

/// As above, for a heap fragmented by deep recursions:
/// `gc_004_fragmentation.eu` failed under `EU_GC_STRESS` at 10 MiB before
/// the lines were freed. Peak blocks at 28 MiB: 838 with them freed, 1,411
/// with them left marked.
#[test]
fn stress_evacuation_compacts_fragmented_heap_under_limit() {
    assert_stress_frees_evacuated_lines("tests/harness/gc/gc_004_fragmentation.eu");
}

/// Run `eu` with `args`, waiting for it with `wait4` so that the peak
/// resident size reported is this child's alone (other tests' children
/// run concurrently, so `RUSAGE_CHILDREN` would mix them in). Returns the
/// exit status, stderr and peak RSS in MiB. Linux reports `ru_maxrss` in
/// KiB.
#[cfg(target_os = "linux")]
fn run_measuring_rss(args: &[&str], deadline: Duration) -> (i32, String, u64) {
    use std::os::unix::process::ExitStatusExt;
    use std::time::Instant;

    let dir = tempfile::tempdir().unwrap();
    let stderr_path = dir.path().join("stderr");
    let mut child = Command::new(eu_binary())
        .args(args)
        .env("EU_PP_THRESHOLD", "999999999")
        .stdout(std::process::Stdio::null())
        .stderr(std::fs::File::create(&stderr_path).unwrap())
        .spawn()
        .unwrap();
    let pid = child.id() as libc::pid_t;
    let start = Instant::now();
    let mut status: libc::c_int = 0;
    // SAFETY: `rusage` is plain data, valid when zeroed.
    let mut usage: libc::rusage = unsafe { std::mem::zeroed() };
    loop {
        // SAFETY: `pid` is our unreaped child; `status` and `usage` are
        // valid for writes.
        let r = unsafe { libc::wait4(pid, &mut status, libc::WNOHANG, &mut usage) };
        assert!(r >= 0, "wait4 failed");
        if r == pid {
            break;
        }
        if start.elapsed() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("eu {args:?} did not stop within {deadline:?}");
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    // `wait4` has reaped the child; this only settles `Child`'s own state.
    let _ = child.wait();
    let code = std::process::ExitStatus::from_raw(status)
        .code()
        .unwrap_or(-1);
    let stderr = std::fs::read_to_string(&stderr_path).unwrap();
    (code, stderr, usage.ru_maxrss as u64 / 1024)
}

/// The memory the evaluator holds off the heap — its continuation stack,
/// the collector's working memory, the blocks an evacuating collection
/// copies into, and the allocator's padding around blocks — answers to
/// `--heap-limit-mib` (eu-rskpd). A deep right fold under a 64 MiB limit
/// once reached 208 MiB resident before the heap-limit error, which
/// counted only the heap's blocks (2.9 GiB under 1024 MiB at ten times
/// the depth). It must now stop with that error within what the limit
/// allows: the blocks held may reach the limit plus the fragmentation
/// tolerance (half the limit), and the process's fixed footprint — the
/// binary, the compiled program and the prelude — is measured from a
/// trivial program under the same limit. Measured: 103 MiB with a 29 MiB
/// baseline, against a bound of 125 MiB.
#[cfg(target_os = "linux")]
#[test]
fn off_heap_memory_answers_to_heap_limit() {
    let deadline = Duration::from_secs(300);
    let dir = tempfile::tempdir().unwrap();
    let trivial = dir.path().join("trivial.eu");
    std::fs::write(&trivial, "x: 1\n").unwrap();
    let (code, _, baseline) = run_measuring_rss(
        &["--heap-limit-mib", "64", trivial.to_str().unwrap()],
        deadline,
    );
    assert_eq!(code, 0, "trivial program failed under a 64 MiB limit");

    let (code, stderr, peak) = run_measuring_rss(
        &[
            "--heap-limit-mib",
            "64",
            "tests/fixtures/deep_recursion_heap_limit.eu",
        ],
        deadline,
    );
    assert_ne!(
        code, 0,
        "deep fold succeeded under 64 MiB; expected a heap-limit error"
    );
    assert!(
        stderr.contains("heap limit exceeded") && stderr.contains("64 MiB"),
        "expected a heap-limit-exceeded diagnostic, got: {stderr}"
    );
    let allowed = 64 + 64 / 2 + baseline;
    assert!(
        peak <= allowed,
        "deep fold peaked at {peak} MiB resident under a 64 MiB limit; at most \
         {allowed} MiB allowed (limit 64 + tolerance 32 + baseline {baseline}): \
         memory outside the heap's blocks is escaping the limit"
    );
}

/// Heap blocks cost little more resident memory than their own size
/// (eu-rskpd). Each 32 KiB block, aligned to its size, was a separate
/// allocation from the global allocator, whose alignment padding left the
/// process about a third larger than its blocks, outside anything the heap
/// limit counted: without the pool, this fixture peaks at 600 MiB resident
/// for 430 MiB of blocks and a 28 MiB baseline (the debug binary the tests
/// run). Blocks now come from mapped 1 MiB chunks without padding: 495 MiB,
/// the collector's working memory making up most of the rest. The bound,
/// a fifth over the blocks plus the baseline (544 MiB here), sits about
/// 50 MiB from each.
#[cfg(target_os = "linux")]
#[test]
fn heap_blocks_are_resident_without_padding() {
    let deadline = Duration::from_secs(600);
    let dir = tempfile::tempdir().unwrap();
    let trivial = dir.path().join("trivial.eu");
    std::fs::write(&trivial, "x: 1\n").unwrap();
    let (code, _, baseline) = run_measuring_rss(
        &["--heap-limit-mib", "0", trivial.to_str().unwrap()],
        deadline,
    );
    assert_eq!(code, 0, "trivial program failed");

    let stats = dir.path().join("stats.json");
    let (code, stderr, peak) = run_measuring_rss(
        &[
            "--heap-limit-mib",
            "0",
            "--statistics-file",
            stats.to_str().unwrap(),
            "tests/fixtures/heap_blocks_resident.eu",
        ],
        deadline,
    );
    assert_eq!(code, 0, "fixture failed: {stderr}");
    let block_bytes = eucalypt::eval::memory::bump::BLOCK_SIZE_BYTES as u64;
    let block_mib = statistic(&stats, "peak_heap_blocks") * block_bytes / (1 << 20);
    let allowed = block_mib + block_mib / 5 + baseline;
    assert!(
        peak <= allowed,
        "{block_mib} MiB of heap blocks peaked at {peak} MiB resident; at most \
         {allowed} MiB allowed (blocks + 1/5 + baseline {baseline}): blocks are \
         costing allocator padding"
    );
}
