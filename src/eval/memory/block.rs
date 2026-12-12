//! Blocks of memory acquired from the OS
//!
//! Heavily based on https://rust-hosted-langs.github.io/

use std::alloc::{alloc, dealloc, Layout};
use std::ptr::NonNull;

use super::bump::BLOCK_SIZE_BYTES;

/// A block of memory allocated by the OS / upstream allocator
#[derive(Debug, PartialEq, Eq)]
pub struct Block {
    /// Pointer to memory
    ptr: NonNull<u8>,
    /// Size of block
    size: usize,
}

#[derive(Debug, PartialEq, Eq)]
pub enum BlockError {
    BadSize,
    OOM,
}

impl Block {
    /// Defer to global allocatore to create new block of given size
    pub fn new(size: usize) -> Result<Self, BlockError> {
        if !size.is_power_of_two() {
            Err(BlockError::BadSize)
        } else {
            Ok(Block {
                ptr: Self::alloc_block(size)?,
                size,
            })
        }
    }

    pub fn size(&self) -> usize {
        self.size
    }

    pub fn as_ptr(&self) -> *const u8 {
        self.ptr.as_ptr()
    }

    fn alloc_block(size: usize) -> Result<NonNull<u8>, BlockError> {
        #[cfg(unix)]
        if size == BLOCK_SIZE_BYTES {
            let ptr = pool::acquire().ok_or(BlockError::OOM)?;
            if cfg!(debug_assertions) {
                // SAFETY: `acquire` hands out a whole, exclusively owned,
                // writable block of BLOCK_SIZE_BYTES.
                unsafe { std::slice::from_raw_parts_mut(ptr.as_ptr(), size).fill(0xff) };
            }
            return Ok(ptr);
        }
        // SAFETY: The layout is valid because:
        // - `size` is a power of two (checked by caller in `Block::new`)
        // - Alignment equals size, which is valid for power-of-two sizes
        // - The returned pointer is checked for null before use
        // - Memory is owned exclusively by this Block instance
        unsafe {
            let ptr = alloc(Layout::from_size_align_unchecked(size, size));
            if ptr.is_null() {
                Err(BlockError::OOM)
            } else {
                if cfg!(debug_assertions) {
                    // fill memory with 0xff to aid debugging
                    let mem = std::slice::from_raw_parts_mut(ptr, size);
                    mem.fill(0xff);
                }
                Ok(NonNull::new_unchecked(ptr))
            }
        }
    }

    /// Fill areas that are meant to be dead with 0xff to aid debugging
    pub fn fill(&self, offset_bytes: usize, size_bytes: usize) {
        let _ = (&offset_bytes, &size_bytes);
        #[cfg(debug_assertions)]
        // SAFETY: This is only called from bump allocation with valid offsets:
        // - `offset_bytes` is within the block (cursor position from bump())
        // - `offset_bytes + size_bytes` <= block size (hole boundaries from find_hole)
        // - The Block owns this memory exclusively
        // - Only called in debug builds for memory debugging
        unsafe {
            let start = self.ptr.as_ptr().add(offset_bytes);
            let mem = std::slice::from_raw_parts_mut(start, size_bytes);
            mem.fill(0xff);
        }
    }

    fn dealloc_block(ptr: NonNull<u8>, size: usize) {
        #[cfg(unix)]
        if size == BLOCK_SIZE_BYTES {
            // SAFETY: `ptr` came from `pool::acquire` (see `alloc_block`)
            // and the Block that owned it is being dropped.
            unsafe { pool::release(ptr) };
            return;
        }
        // SAFETY: The deallocation is valid because:
        // - `ptr` was allocated by `alloc_block` with the same layout
        // - `size` matches the original allocation size (stored in Block)
        // - Layout uses size==alignment, matching the allocation
        // - Block owns this memory exclusively and is being dropped
        unsafe { dealloc(ptr.as_ptr(), Layout::from_size_align_unchecked(size, size)) }
    }

    pub fn byte_offset_of<T>(&self, ptr: NonNull<T>) -> Option<usize> {
        if ptr.cast() >= self.ptr {
            let offset = (ptr.as_ptr() as usize).abs_diff(self.ptr.as_ptr() as usize);
            if offset < BLOCK_SIZE_BYTES {
                return Some(offset);
            }
        }
        None
    }
}

impl Drop for Block {
    fn drop(&mut self) {
        Self::dealloc_block(self.ptr, self.size);
    }
}

/// Heap blocks carved from 1 MiB chunks mapped from the system (eu-rskpd).
///
/// A block is aligned to its own size, so the heap can find the block of
/// any object by masking its address. The global allocator served each
/// block as a separate aligned allocation, whose alignment padding cost
/// about 29% more resident memory than the blocks themselves (measured:
/// 312 MiB of blocks resident in 402 MiB) — memory outside anything
/// `--heap-limit-mib` could count. A chunk aligned to its own size holds
/// [`pool::CHUNK_BLOCKS`] blocks with no padding between them.
///
/// A released block's pages are handed back with `MADV_DONTNEED`. On Linux
/// that drops them at once, so releasing blocks under a heap limit lowers
/// the resident size and not only the heap's own count. On macOS and the
/// BSDs it is only advice: the kernel reclaims the pages when memory is
/// short, so resident size may stay high until then. A chunk whose blocks
/// are all released is unmapped, except that one such chunk is kept
/// mapped (its pages already handed back) so that a heap hovering at a
/// chunk boundary does not map and unmap a chunk every cycle. Each chunk is
/// advised `MADV_NOHUGEPAGE` on Linux, so transparent huge pages cannot
/// make a partly used chunk wholly resident, even when the kernel merges
/// neighbouring chunks into one mapping.
///
/// The pool is process-wide behind a mutex: a heap is single-threaded,
/// but tests run heaps on several threads at once, and a block is taken or
/// returned only once per 32 KiB of heap, so the lock costs nothing
/// measurable.
#[cfg(unix)]
mod pool {
    use std::collections::{BTreeMap, BTreeSet};
    use std::ptr::NonNull;
    use std::sync::{Mutex, PoisonError};

    use super::BLOCK_SIZE_BYTES;

    /// Blocks per chunk: one bit each in a `u32` free mask.
    pub const CHUNK_BLOCKS: usize = 32;
    /// Bytes per chunk, also its alignment.
    pub const CHUNK_BYTES: usize = CHUNK_BLOCKS * BLOCK_SIZE_BYTES;
    /// Free mask of a chunk none of whose blocks is in use.
    const ALL_FREE: u32 = u32::MAX;

    struct Pool {
        /// Mapped chunks by base address, with a bit set for each block
        /// not in use.
        chunks: BTreeMap<usize, u32>,
        /// Base addresses of the chunks with a free block. Blocks are taken
        /// from the lowest, which keeps the heap in as few chunks as it can.
        with_free: BTreeSet<usize>,
        /// A chunk none of whose blocks is in use, kept mapped rather than
        /// unmapped so that the next chunk the heap needs costs no system
        /// call. At most one.
        idle: Option<usize>,
    }

    static POOL: Mutex<Pool> = Mutex::new(Pool::new());

    fn lock() -> std::sync::MutexGuard<'static, Pool> {
        // No code under the lock panics between updating the free masks
        // and `with_free`, which change together, so a poisoned lock still
        // guards a consistent pool. A chunk is mapped before it is entered
        // in the pool; one is removed before it is unmapped, and if the
        // unmapping fails the chunk is leaked, which wastes address space
        // but cannot hand out memory twice.
        POOL.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Take a free block, mapping a new chunk if none has one. `None` if
    /// the system refuses the mapping.
    pub fn acquire() -> Option<NonNull<u8>> {
        lock().take()
    }

    /// Return a block to its chunk, handing its pages back to the system,
    /// and unmap the chunk once none of its blocks is in use, unless it can
    /// be kept as the idle chunk.
    ///
    /// # Safety
    ///
    /// `ptr` must have come from [`acquire`], must not have been released
    /// since, and nothing may use the block's memory afterwards.
    pub unsafe fn release(ptr: NonNull<u8>) {
        // SAFETY: the caller's guarantee, passed on.
        unsafe { lock().give(ptr) }
    }

    impl Pool {
        const fn new() -> Self {
            Pool {
                chunks: BTreeMap::new(),
                with_free: BTreeSet::new(),
                idle: None,
            }
        }

        /// Take a free block, mapping a new chunk if none has one.
        fn take(&mut self) -> Option<NonNull<u8>> {
            let pool = self;
            let base = match pool.with_free.first() {
                Some(&base) => base,
                None => {
                    let base = map_chunk()?;
                    pool.chunks.insert(base, ALL_FREE);
                    pool.with_free.insert(base);
                    base
                }
            };
            if pool.idle == Some(base) {
                pool.idle = None;
            }
            let mask = pool.chunks.get_mut(&base)?;
            let index = mask.trailing_zeros() as usize;
            *mask &= !(1 << index);
            if *mask == 0 {
                pool.with_free.remove(&base);
            }
            NonNull::new((base + index * BLOCK_SIZE_BYTES) as *mut u8)
        }

        /// [`release`] on this pool.
        ///
        /// # Safety
        ///
        /// `ptr` must have come from [`Pool::take`] on this pool, must not have
        /// been given back since, and nothing may use the block afterwards.
        unsafe fn give(&mut self, ptr: NonNull<u8>) {
            let pool = self;
            let addr = ptr.as_ptr() as usize;
            let base = addr & !(CHUNK_BYTES - 1);
            let bit = 1u32 << ((addr - base) / BLOCK_SIZE_BYTES);
            let Some(mask) = pool.chunks.get_mut(&base) else {
                debug_assert!(false, "released block {addr:#x} is in no chunk");
                return;
            };
            debug_assert!(*mask & bit == 0, "block {addr:#x} released twice");
            *mask |= bit;
            if *mask == ALL_FREE && pool.idle.is_some_and(|idle| idle != base) {
                pool.chunks.remove(&base);
                pool.with_free.remove(&base);
                // SAFETY: the chunk was mapped by `map_chunk` at `base` with
                // length CHUNK_BYTES, and none of its blocks is in use.
                unsafe { libc::munmap(base as *mut libc::c_void, CHUNK_BYTES) };
            } else {
                if *mask == ALL_FREE {
                    pool.idle = Some(base);
                }
                pool.with_free.insert(base);
                // SAFETY: the range is one whole block of a mapped chunk, and
                // the caller guarantees nothing uses it any more. Advice only:
                // on failure the pages simply stay resident.
                unsafe {
                    libc::madvise(
                        addr as *mut libc::c_void,
                        BLOCK_SIZE_BYTES,
                        libc::MADV_DONTNEED,
                    )
                };
            }
        }
    }

    /// Map a chunk of CHUNK_BYTES aligned to CHUNK_BYTES: map twice that,
    /// then unmap the unaligned head and the tail.
    fn map_chunk() -> Option<usize> {
        let len = 2 * CHUNK_BYTES;
        // SAFETY: an anonymous private mapping at an address of the
        // system's choosing; the result is checked before use.
        let raw = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                len,
                libc::PROT_READ | libc::PROT_WRITE,
                libc::MAP_PRIVATE | libc::MAP_ANON,
                -1,
                0,
            )
        };
        if raw == libc::MAP_FAILED {
            return None;
        }
        let start = raw as usize;
        let base = (start + CHUNK_BYTES - 1) & !(CHUNK_BYTES - 1);
        let end = start + len;
        // SAFETY: both ranges lie inside the mapping just made and outside
        // the aligned chunk kept; a zero-length head is skipped.
        unsafe {
            if base > start {
                libc::munmap(start as *mut libc::c_void, base - start);
            }
            libc::munmap(
                (base + CHUNK_BYTES) as *mut libc::c_void,
                end - (base + CHUNK_BYTES),
            );
        }
        // Keep transparent huge pages out of the chunk, so a released
        // block's pages can always be handed back one block at a time.
        // Advice only: on failure the chunk works the same.
        #[cfg(target_os = "linux")]
        // SAFETY: the range is the chunk just mapped.
        unsafe {
            libc::madvise(
                base as *mut libc::c_void,
                CHUNK_BYTES,
                libc::MADV_NOHUGEPAGE,
            )
        };
        Some(base)
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        /// A released block of a chunk still in use is the next one taken.
        #[test]
        fn a_released_block_is_reused() {
            let mut pool = Pool::new();
            let kept = pool.take().unwrap();
            let freed = pool.take().unwrap();
            let addr = freed.as_ptr();
            // SAFETY: taken from this pool above and given back once.
            unsafe { pool.give(freed) };
            let again = pool.take().unwrap();
            assert_eq!(again.as_ptr(), addr, "the released block was not reused");
            assert_eq!(pool.chunks.len(), 1);
            let base = kept.as_ptr() as usize & !(CHUNK_BYTES - 1);
            // SAFETY: as above; the chunk becomes the idle chunk.
            unsafe {
                pool.give(again);
                pool.give(kept);
            }
            assert_eq!(pool.idle, Some(base));
            // SAFETY: mapped by `map_chunk` and no block is in use.
            unsafe { libc::munmap(base as *mut libc::c_void, CHUNK_BYTES) };
        }

        /// One wholly free chunk stays mapped as the idle chunk, and is
        /// reused before any new chunk is mapped; a second wholly free chunk
        /// is unmapped.
        #[test]
        fn one_idle_chunk_is_kept_mapped_and_reused() {
            let mut pool = Pool::new();
            let first: Vec<_> = (0..CHUNK_BLOCKS).map(|_| pool.take().unwrap()).collect();
            let second: Vec<_> = (0..CHUNK_BLOCKS).map(|_| pool.take().unwrap()).collect();
            assert_eq!(pool.chunks.len(), 2);
            let first_base = first[0].as_ptr() as usize & !(CHUNK_BYTES - 1);
            for p in first {
                // SAFETY: taken from this pool above and given back once.
                unsafe { pool.give(p) };
            }
            assert_eq!(pool.idle, Some(first_base), "the free chunk is kept");
            assert_eq!(pool.chunks.len(), 2);
            for p in second {
                // SAFETY: as above.
                unsafe { pool.give(p) };
            }
            assert_eq!(pool.chunks.len(), 1, "a second free chunk is unmapped");
            assert_eq!(pool.idle, Some(first_base));
            // The idle chunk serves the next block, which is writable, and
            // stops being idle.
            let again = pool.take().unwrap();
            assert_eq!(again.as_ptr() as usize & !(CHUNK_BYTES - 1), first_base);
            assert_eq!(pool.idle, None);
            // SAFETY: the block is BLOCK_SIZE_BYTES of a mapped chunk.
            unsafe { std::ptr::write_bytes(again.as_ptr(), 0xab, BLOCK_SIZE_BYTES) };
            // SAFETY: as above.
            unsafe { pool.give(again) };
            assert_eq!(pool.idle, Some(first_base));
            // Leave nothing mapped: unmap the idle chunk by hand.
            // SAFETY: mapped by `map_chunk` and no block is in use.
            unsafe { libc::munmap(first_base as *mut libc::c_void, CHUNK_BYTES) };
        }
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    #[test]
    fn test_bad_sizealign() {
        assert_eq!(Block::new(999), Err(BlockError::BadSize))
    }

    #[test]
    fn test_32k() {
        let block = Block::new(0x8000).unwrap();

        let mask = 0x7fff;
        let loc = block.ptr.as_ptr() as usize;
        assert!((loc & mask) ^ mask == mask);

        drop(block);
    }

    /// Blocks from the shared pool are aligned, distinct and writable
    /// end to end (eu-rskpd). Reuse is tested on a pool of the test's own
    /// (`pool::tests`), where other test threads cannot take the block.
    #[cfg(unix)]
    #[test]
    fn pool_blocks_are_aligned_and_distinct() {
        let blocks: Vec<Block> = (0..2 * pool::CHUNK_BLOCKS + 3)
            .map(|_| Block::new(BLOCK_SIZE_BYTES).unwrap())
            .collect();
        let mut addrs: Vec<usize> = blocks.iter().map(|b| b.as_ptr() as usize).collect();
        assert!(addrs.iter().all(|a| a % BLOCK_SIZE_BYTES == 0));
        addrs.sort_unstable();
        addrs.dedup();
        assert_eq!(addrs.len(), blocks.len(), "a block was handed out twice");
        // Every block is writable end to end.
        for b in &blocks {
            // SAFETY: the block is owned here and BLOCK_SIZE_BYTES long.
            unsafe { std::ptr::write_bytes(b.as_ptr() as *mut u8, 0xab, BLOCK_SIZE_BYTES) };
        }
        drop(blocks);
        let again = Block::new(BLOCK_SIZE_BYTES).unwrap();
        // SAFETY: as above.
        unsafe { std::ptr::write_bytes(again.as_ptr() as *mut u8, 0, BLOCK_SIZE_BYTES) };
    }
}
