//! Heap blocks cost little more resident memory than their own size
//! (eu-rskpd).
//!
//! Each 32 KiB block, aligned to its size, was a separate allocation from
//! the global allocator, whose alignment padding cost about a quarter
//! more resident memory than the blocks themselves (80 MiB for 64 MiB,
//! measured below), outside anything `--heap-limit-mib` counted. On Unix the blocks now come from mapped 1 MiB chunks with no
//! padding. This measures the padding directly, in a process of its own (a
//! test binary with this one test), so neither the prelude mode nor the
//! collector's working memory moves the figure, as they did when the gate
//! measured a whole `eu` run.

#[cfg(target_os = "linux")]
#[test]
fn heap_blocks_are_resident_without_padding() {
    use eucalypt::eval::memory::block::Block;
    use eucalypt::eval::memory::bump::BLOCK_SIZE_BYTES;

    /// The process's resident size in bytes, from `/proc/self/statm`.
    fn resident_bytes() -> usize {
        let statm = std::fs::read_to_string("/proc/self/statm").unwrap();
        let pages: usize = statm.split_whitespace().nth(1).unwrap().parse().unwrap();
        // SAFETY: sysconf has no preconditions.
        let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as usize;
        pages * page
    }

    const BLOCKS: usize = 2048; // 64 MiB
    let before = resident_bytes();
    let blocks: Vec<Block> = (0..BLOCKS)
        .map(|_| Block::new(BLOCK_SIZE_BYTES).unwrap())
        .collect();
    for b in &blocks {
        // SAFETY: each block is owned here and BLOCK_SIZE_BYTES long.
        unsafe { std::ptr::write_bytes(b.as_ptr() as *mut u8, 0xab, BLOCK_SIZE_BYTES) };
    }
    let grown = resident_bytes().saturating_sub(before);
    let size = BLOCKS * BLOCK_SIZE_BYTES;
    let mib = |b: usize| b / (1 << 20);
    // Measured: without the pool, 80 MiB for 64 MiB of blocks (1.25
    // times); with it, 64 MiB. The bound is about half way, at 1.15.
    assert!(
        grown <= size + size * 15 / 100,
        "{} MiB of blocks grew the resident size by {} MiB, over the bound of \
         {} MiB: blocks are costing allocator padding",
        mib(size),
        mib(grown),
        mib(size + size * 15 / 100)
    );
    drop(blocks);
}
