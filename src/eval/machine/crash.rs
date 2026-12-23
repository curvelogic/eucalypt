//! Crash diagnostics for SIGSEGV / SIGBUS signal handling.
//!
//! One static snapshot of the VM and the collector, updated as evaluation
//! goes and read from the signal handler. It is made wholly of atomics, which
//! are async-signal-safe: a report may mix values from two updates, but
//! reading it is always sound.

use crate::eval::memory::heap::HeapStats;
use std::sync::atomic::{
    AtomicBool, AtomicU64, AtomicUsize,
    Ordering::{Acquire, Relaxed, Release},
};

// ---------------------------------------------------------------------------
// GC event ring buffer
// ---------------------------------------------------------------------------

/// Ring buffer capacity: the last 21 collections or so.
const GC_EVENT_RING_SIZE: usize = 64;

/// A stage of a collection. What the detail recorded with it counts is part
/// of its label.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum GcEventKind {
    /// Marking starts; the detail counts the blocks to be evacuated.
    Start = 1,
    /// Marking is complete; the detail counts live objects.
    Marked = 2,
    /// The collection is complete; the detail counts blocks held.
    End = 3,
}

#[cfg(any(unix, test))]
impl GcEventKind {
    fn label(self) -> &'static [u8] {
        match self {
            Self::Start => b"gc start, blocks to evacuate: ",
            Self::Marked => b"gc marked, live objects: ",
            Self::End => b"gc end, blocks: ",
        }
    }

    fn from_u64(v: u64) -> Option<Self> {
        [Self::Start, Self::Marked, Self::End]
            .into_iter()
            .find(|kind| *kind as u64 == v)
    }
}

/// One recorded GC event; `kind` is 0 in a slot never written.
struct GcEventSlot {
    kind: AtomicU64,
    detail: AtomicU64,
    tick: AtomicU64,
}

/// Fixed-size ring buffer of GC events.
struct GcEventRing {
    events: [GcEventSlot; GC_EVENT_RING_SIZE],
    /// How many events have ever been recorded.
    pushed: AtomicUsize,
}

impl GcEventRing {
    const fn new() -> Self {
        GcEventRing {
            events: [const {
                GcEventSlot {
                    kind: AtomicU64::new(0),
                    detail: AtomicU64::new(0),
                    tick: AtomicU64::new(0),
                }
            }; GC_EVENT_RING_SIZE],
            pushed: AtomicUsize::new(0),
        }
    }

    fn push(&self, kind: GcEventKind, detail: u64, tick: u64) {
        let slot = &self.events[self.pushed.fetch_add(1, Relaxed) % GC_EVENT_RING_SIZE];
        slot.detail.store(detail, Relaxed);
        slot.tick.store(tick, Relaxed);
        slot.kind.store(kind as u64, Relaxed);
    }

    /// The events held, oldest first, as (kind, detail, tick).
    #[cfg(any(unix, test))]
    fn iter(&self) -> impl Iterator<Item = (GcEventKind, u64, u64)> + '_ {
        let pushed = self.pushed.load(Relaxed);
        (pushed.saturating_sub(GC_EVENT_RING_SIZE)..pushed).filter_map(|i| {
            let slot = &self.events[i % GC_EVENT_RING_SIZE];
            let kind = GcEventKind::from_u64(slot.kind.load(Relaxed))?;
            Some((kind, slot.detail.load(Relaxed), slot.tick.load(Relaxed)))
        })
    }
}

// ---------------------------------------------------------------------------
// Crash diagnostics snapshot
// ---------------------------------------------------------------------------

/// VM and GC state as last recorded.
struct CrashDiagnostics {
    /// Whether anything has been recorded.
    recorded: AtomicBool,

    vm_ticks: AtomicU64,
    vm_allocs: AtomicU64,
    vm_max_stack: AtomicUsize,
    vm_stack_depth: AtomicUsize,

    gc_collections: AtomicU64,
    gc_blocks: AtomicUsize,
    gc_peak_blocks: AtomicUsize,
    gc_lobs: AtomicUsize,

    gc_events: GcEventRing,
}

/// The process's snapshot. Static, so there is nothing to register and no
/// machine whose lifetime it depends on. Evaluation is single-threaded; where
/// a test process runs several machines it holds a mixture of them.
static DIAGNOSTICS: CrashDiagnostics = CrashDiagnostics::new();

impl CrashDiagnostics {
    const fn new() -> Self {
        CrashDiagnostics {
            recorded: AtomicBool::new(false),
            vm_ticks: AtomicU64::new(0),
            vm_allocs: AtomicU64::new(0),
            vm_max_stack: AtomicUsize::new(0),
            vm_stack_depth: AtomicUsize::new(0),
            gc_collections: AtomicU64::new(0),
            gc_blocks: AtomicUsize::new(0),
            gc_peak_blocks: AtomicUsize::new(0),
            gc_lobs: AtomicUsize::new(0),
            gc_events: GcEventRing::new(),
        }
    }
}

/// Record the VM's counters and the heap's, for a crash report.
///
/// The drive loops call it at each GC poll, so a report is at most one poll
/// interval out of date.
pub fn record_vm(ticks: u64, allocs: u64, max_stack: usize, stack_depth: usize, heap: &HeapStats) {
    let d = &DIAGNOSTICS;
    d.vm_ticks.store(ticks, Relaxed);
    d.vm_allocs.store(allocs, Relaxed);
    d.vm_max_stack.store(max_stack, Relaxed);
    d.vm_stack_depth.store(stack_depth, Relaxed);
    record_heap(heap);
    d.recorded.store(true, Release);
}

fn record_heap(heap: &HeapStats) {
    let d = &DIAGNOSTICS;
    d.gc_collections.store(heap.collections_count, Relaxed);
    d.gc_blocks.store(heap.blocks_allocated, Relaxed);
    d.gc_peak_blocks.store(heap.peak_heap_blocks, Relaxed);
    d.gc_lobs.store(heap.lobs_allocated, Relaxed);
}

/// Record that a collection is about to mark, evacuating `candidates` blocks.
pub fn record_gc_start(candidates: usize) {
    record_gc_event(GcEventKind::Start, candidates);
}

/// Record that a collection has marked `live_objects`.
pub fn record_gc_marked(live_objects: usize) {
    record_gc_event(GcEventKind::Marked, live_objects);
}

/// Record that a collection is complete, leaving the heap as `heap`.
pub fn record_gc_end(heap: &HeapStats) {
    record_heap(heap);
    record_gc_event(GcEventKind::End, heap.blocks_allocated);
}

/// The tick given to an event is the last recorded. A collection normally
/// follows a poll, which has just recorded it; one forced at an allocation
/// safepoint (`EU_GC_SAFEPOINT_COLLECT`) does not, so its tick may be a poll
/// interval old, and before the first poll its events are not reported.
fn record_gc_event(kind: GcEventKind, detail: usize) {
    let d = &DIAGNOSTICS;
    d.gc_events
        .push(kind, detail as u64, d.vm_ticks.load(Relaxed));
}

// ---------------------------------------------------------------------------
// Stack guards of the threads that run eucalypt (signal-safe)
// ---------------------------------------------------------------------------

/// How many threads can have their stack guard recorded at once. The command
/// line needs one; the language server also runs a thread for each document it
/// is checking.
const STACK_GUARDS: usize = 32;

/// The region a stack overflow of one thread faults in. `start` is 0 in a slot
/// not in use, and `end` (exclusive) is 0 in one not filled in.
struct GuardSlot {
    start: AtomicUsize,
    end: AtomicUsize,
}

static GUARD_SLOTS: [GuardSlot; STACK_GUARDS] = [const {
    GuardSlot {
        start: AtomicUsize::new(0),
        end: AtomicUsize::new(0),
    }
}; STACK_GUARDS];

/// Keeps a thread's stack guard on record until dropped, as the thread ends:
/// its addresses may then be used for something else.
#[must_use = "the stack guard is forgotten when this is dropped"]
pub struct StackGuardRecord(Option<&'static GuardSlot>);

impl Drop for StackGuardRecord {
    fn drop(&mut self) {
        if let Some(slot) = self.0 {
            slot.end.store(0, Release);
            slot.start.store(0, Release);
        }
    }
}

/// Record where the calling thread's stack ends, so that the crash handler can
/// name a stack overflow.
///
/// Call it at the start of a thread that runs eucalypt, and keep the result
/// for as long as the thread runs. The bounds are looked up here because the
/// lookup is not async-signal-safe. Where they cannot be found, or every slot
/// is taken, the handler reports the fault without naming its cause.
pub fn record_stack_guard() -> StackGuardRecord {
    let Some((start, end)) = current_stack_guard() else {
        return StackGuardRecord(None);
    };
    // Acquire pairs with the release in `drop`, so that the slot's last owner
    // cannot clear the `end` stored below.
    let slot = GUARD_SLOTS.iter().find(|slot| {
        slot.start
            .compare_exchange(0, start, Acquire, Relaxed)
            .is_ok()
    });
    if let Some(slot) = slot {
        slot.end.store(end, Release);
    }
    StackGuardRecord(slot)
}

/// The region an overflow of the calling thread's stack faults in.
#[cfg(target_os = "linux")]
fn current_stack_guard() -> Option<(usize, usize)> {
    let mut low: *mut libc::c_void = std::ptr::null_mut();
    let mut size: libc::size_t = 0;
    let mut guard: libc::size_t = 0;
    // SAFETY: `attr` is initialised by `pthread_getattr_np` before it is read,
    // is read only if that succeeded, and is destroyed once.
    unsafe {
        let mut attr: libc::pthread_attr_t = std::mem::zeroed();
        if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) != 0 {
            return None;
        }
        let found = libc::pthread_attr_getstack(&attr, &mut low, &mut size) == 0
            && libc::pthread_attr_getguardsize(&attr, &mut guard) == 0;
        libc::pthread_attr_destroy(&mut attr);
        if !found {
            return None;
        }
    }
    // glibc before 2.27 counts the guard as part of the stack and later
    // versions put it below, so take both sides, as the Rust runtime does.
    let low = low as usize;
    Some((low.checked_sub(guard)?, low.checked_add(guard)?))
}

/// The region an overflow of the calling thread's stack faults in.
#[cfg(target_os = "macos")]
fn current_stack_guard() -> Option<(usize, usize)> {
    // SAFETY: these only read attributes of the calling thread, and `sysconf`
    // only reads a system constant.
    let (top, size, page) = unsafe {
        let this = libc::pthread_self();
        (
            libc::pthread_get_stackaddr_np(this) as usize,
            libc::pthread_get_stacksize_np(this),
            libc::sysconf(libc::_SC_PAGESIZE),
        )
    };
    // The guard is the page below the stack's lowest address.
    let low = top.checked_sub(size)?;
    Some((low.checked_sub(usize::try_from(page).ok()?)?, low))
}

/// Stack bounds are not looked up on other platforms.
#[cfg(not(any(target_os = "linux", target_os = "macos")))]
fn current_stack_guard() -> Option<(usize, usize)> {
    None
}

/// Whether a fault at `addr` is an overflow of a recorded stack.
#[cfg(any(unix, test))]
fn in_stack_guard(addr: usize) -> bool {
    GUARD_SLOTS
        .iter()
        .any(|slot| (slot.start.load(Acquire)..slot.end.load(Acquire)).contains(&addr))
}

// ---------------------------------------------------------------------------
// Signal handler (native platforms only)
// ---------------------------------------------------------------------------

/// Install the SIGSEGV and SIGBUS signal handlers.
///
/// This should be called once, early in `main()`, before any
/// evaluation begins. On WASM and Windows this is a no-op.
///
/// The handler runs on the alternate signal stack (`SA_ONSTACK`), because
/// after a stack overflow the thread's own stack has no room for it. The Rust
/// runtime gives the original thread and every `std::thread` one; a thread
/// without one still takes the signal on its own stack.
#[cfg(unix)]
pub fn install_crash_handler() {
    unsafe {
        let mut action: libc::sigaction = std::mem::zeroed();
        action.sa_sigaction = crash_signal_handler as *const () as usize;
        action.sa_flags = libc::SA_SIGINFO | libc::SA_ONSTACK;
        libc::sigemptyset(&mut action.sa_mask);

        libc::sigaction(libc::SIGSEGV, &action, std::ptr::null_mut());
        libc::sigaction(libc::SIGBUS, &action, std::ptr::null_mut());
    }
}

/// No-op on WASM — signals are not available.
#[cfg(target_arch = "wasm32")]
pub fn install_crash_handler() {}

/// No-op on Windows — SIGSEGV/SIGBUS signal handlers are Unix-specific.
#[cfg(not(any(unix, target_arch = "wasm32")))]
pub fn install_crash_handler() {}

/// Signal-safe integer formatting into a fixed buffer.
///
/// Returns the number of bytes written.
#[cfg(any(unix, test))]
fn format_u64(mut val: u64, buf: &mut [u8]) -> usize {
    if val == 0 {
        if !buf.is_empty() {
            buf[0] = b'0';
            return 1;
        }
        return 0;
    }
    let mut tmp = [0u8; 20]; // max digits for u64
    let mut len = 0;
    while val > 0 {
        tmp[len] = b'0' + (val % 10) as u8;
        val /= 10;
        len += 1;
    }
    let write_len = len.min(buf.len());
    for i in 0..write_len {
        buf[i] = tmp[len - 1 - i];
    }
    write_len
}

/// Signal-safe hex formatting into a fixed buffer.
///
/// Returns the number of bytes written.
#[cfg(any(unix, test))]
fn format_hex(mut val: u64, buf: &mut [u8]) -> usize {
    const HEX: &[u8; 16] = b"0123456789abcdef";
    if val == 0 {
        if buf.len() >= 3 {
            buf[0] = b'0';
            buf[1] = b'x';
            buf[2] = b'0';
            return 3;
        }
        return 0;
    }
    let mut tmp = [0u8; 16];
    let mut len = 0;
    while val > 0 {
        tmp[len] = HEX[(val & 0xf) as usize];
        val >>= 4;
        len += 1;
    }
    if buf.len() < len + 2 {
        return 0;
    }
    buf[0] = b'0';
    buf[1] = b'x';
    for i in 0..len {
        buf[2 + i] = tmp[len - 1 - i];
    }
    len + 2
}

/// Write a byte slice to stderr (signal-safe).
///
/// # Safety
///
/// Uses `libc::write` which is async-signal-safe.
#[cfg(unix)]
unsafe fn write_stderr(data: &[u8]) {
    libc::write(libc::STDERR_FILENO, data.as_ptr().cast(), data.len());
}

/// Write a labelled u64 value to stderr (signal-safe).
#[cfg(unix)]
unsafe fn write_field(label: &[u8], value: u64) {
    let mut buf = [0u8; 20];
    let len = format_u64(value, &mut buf);
    write_stderr(b"  ");
    write_stderr(label);
    write_stderr(b": ");
    write_stderr(&buf[..len]);
    write_stderr(b"\n");
}

/// The actual signal handler.
///
/// # Safety
///
/// This is called from the OS signal delivery mechanism. It must
/// only use async-signal-safe operations (no heap allocation, no
/// locks, no stdio). We use `libc::write` for all output.
#[cfg(unix)]
unsafe extern "C" fn crash_signal_handler(
    sig: libc::c_int,
    info: *mut libc::siginfo_t,
    _ctx: *mut libc::c_void,
) {
    // Banner
    write_stderr(b"\n=== EUCALYPT CRASH DIAGNOSTICS ===\n");

    // Signal info
    let sig_name = match sig {
        libc::SIGSEGV => b"SIGSEGV" as &[u8],
        libc::SIGBUS => b"SIGBUS" as &[u8],
        _ => b"UNKNOWN" as &[u8],
    };
    write_stderr(b"Signal: ");
    write_stderr(sig_name);
    write_stderr(b"\n");

    // Faulting address
    if !info.is_null() {
        let addr = (*info).si_addr() as u64;
        let mut buf = [0u8; 20];
        let len = format_hex(addr, &mut buf);
        write_stderr(b"Faulting address: ");
        write_stderr(&buf[..len]);
        write_stderr(b"\n");
        if in_stack_guard(addr as usize) {
            write_stderr(b"Cause: stack overflow (the thread ran out of stack)\n");
        }
    }

    let diag = &DIAGNOSTICS;
    if diag.recorded.load(Acquire) {
        write_stderr(b"\nVM state (at the last GC poll):\n");
        write_field(b"ticks", diag.vm_ticks.load(Relaxed));
        write_field(b"allocs", diag.vm_allocs.load(Relaxed));
        write_field(b"max stack", diag.vm_max_stack.load(Relaxed) as u64);
        write_field(b"stack depth", diag.vm_stack_depth.load(Relaxed) as u64);

        write_stderr(b"\nGC state:\n");
        write_field(b"collections", diag.gc_collections.load(Relaxed));
        write_field(b"blocks", diag.gc_blocks.load(Relaxed) as u64);
        write_field(b"peak blocks", diag.gc_peak_blocks.load(Relaxed) as u64);
        write_field(b"large objects", diag.gc_lobs.load(Relaxed) as u64);

        write_stderr(b"\nRecent GC events (oldest first):\n");
        let mut none = true;
        for (kind, detail, tick) in diag.gc_events.iter() {
            let mut buf = [0u8; 20];
            write_stderr(b"  [tick ");
            let len = format_u64(tick, &mut buf);
            write_stderr(&buf[..len]);
            write_stderr(b"] ");
            write_stderr(kind.label());
            let len = format_u64(detail, &mut buf);
            write_stderr(&buf[..len]);
            write_stderr(b"\n");
            none = false;
        }
        if none {
            write_stderr(b"  (none)\n");
        }
    } else {
        write_stderr(b"(no VM diagnostics: evaluation had not reached its first GC poll)\n");
    }

    write_stderr(b"\n=== END CRASH DIAGNOSTICS ===\n");

    // Re-raise the signal with default handler to get the core dump / exit
    let mut action: libc::sigaction = std::mem::zeroed();
    action.sa_sigaction = libc::SIG_DFL;
    libc::sigemptyset(&mut action.sa_mask);
    libc::sigaction(sig, &action, std::ptr::null_mut());
    libc::raise(sig);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn format_u64_zero() {
        let mut buf = [0u8; 20];
        let len = format_u64(0, &mut buf);
        assert_eq!(&buf[..len], b"0");
    }

    #[test]
    fn format_u64_large() {
        let mut buf = [0u8; 20];
        let len = format_u64(123456789, &mut buf);
        assert_eq!(&buf[..len], b"123456789");
    }

    #[test]
    fn format_hex_zero() {
        let mut buf = [0u8; 20];
        let len = format_hex(0, &mut buf);
        assert_eq!(&buf[..len], b"0x0");
    }

    #[test]
    fn format_hex_value() {
        let mut buf = [0u8; 20];
        let len = format_hex(0xdeadbeef, &mut buf);
        assert_eq!(&buf[..len], b"0xdeadbeef");
    }

    #[test]
    fn gc_events_are_read_oldest_first() {
        let ring = GcEventRing::new();
        assert_eq!(ring.iter().count(), 0);
        ring.push(GcEventKind::Start, 0, 100);
        ring.push(GcEventKind::Marked, 5, 101);
        ring.push(GcEventKind::End, 3, 102);

        let events: Vec<_> = ring.iter().collect();
        assert_eq!(
            events,
            [
                (GcEventKind::Start, 0, 100),
                (GcEventKind::Marked, 5, 101),
                (GcEventKind::End, 3, 102),
            ]
        );
    }

    #[test]
    fn gc_event_ring_keeps_the_newest() {
        let ring = GcEventRing::new();
        for i in 0..100 {
            ring.push(GcEventKind::End, i, i);
        }
        let ticks: Vec<_> = ring.iter().map(|(_, _, tick)| tick).collect();
        assert_eq!(ticks, (36..100).collect::<Vec<_>>());
    }

    /// Each thread's guard is on record while its record is held, and no
    /// longer: the address may be ordinary memory once the thread is gone.
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn stack_guards_are_recorded_per_thread() {
        fn record() -> (usize, StackGuardRecord) {
            let (start, _) = current_stack_guard().expect("the stack's bounds");
            (start, record_stack_guard())
        }
        let (here, record_here) = record();
        std::thread::scope(|scope| {
            scope.spawn(|| {
                let (there, record_there) = record();
                assert_ne!(here, there);
                assert!(in_stack_guard(here));
                assert!(in_stack_guard(there));
                drop(record_there);
                assert!(!in_stack_guard(there));
            });
        });
        assert!(in_stack_guard(here));
        drop(record_here);
        assert!(!in_stack_guard(here));
    }
}
