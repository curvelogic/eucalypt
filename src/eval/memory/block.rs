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
/// A released block's pages are returned to the system at once
/// (`MADV_DONTNEED`), so releasing blocks under a heap limit lowers the
/// resident size and not only the heap's own count; a chunk whose blocks
/// are all released is unmapped. A 1 MiB chunk never contains an aligned
/// 2 MiB range, so transparent huge pages cannot make a partly used chunk
/// wholly resident.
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
    }

    static POOL: Mutex<Pool> = Mutex::new(Pool {
        chunks: BTreeMap::new(),
        with_free: BTreeSet::new(),
    });

    fn lock() -> std::sync::MutexGuard<'static, Pool> {
        // The pool's state is updated only after each system call has
        // succeeded, so a panic elsewhere cannot leave it inconsistent.
        POOL.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Take a free block, mapping a new chunk if none has one. `None` if
    /// the system refuses the mapping.
    pub fn acquire() -> Option<NonNull<u8>> {
        let mut pool = lock();
        let base = match pool.with_free.first() {
            Some(&base) => base,
            None => {
                let base = map_chunk()?;
                pool.chunks.insert(base, ALL_FREE);
                pool.with_free.insert(base);
                base
            }
        };
        let mask = pool.chunks.get_mut(&base)?;
        let index = mask.trailing_zeros() as usize;
        *mask &= !(1 << index);
        if *mask == 0 {
            pool.with_free.remove(&base);
        }
        NonNull::new((base + index * BLOCK_SIZE_BYTES) as *mut u8)
    }

    /// Return a block to its chunk, giving its pages back to the system,
    /// and unmap the chunk once none of its blocks is in use.
    ///
    /// # Safety
    ///
    /// `ptr` must have come from [`acquire`], must not have been released
    /// since, and nothing may use the block's memory afterwards.
    pub unsafe fn release(ptr: NonNull<u8>) {
        let addr = ptr.as_ptr() as usize;
        let base = addr & !(CHUNK_BYTES - 1);
        let bit = 1u32 << ((addr - base) / BLOCK_SIZE_BYTES);
        let mut pool = lock();
        let Some(mask) = pool.chunks.get_mut(&base) else {
            debug_assert!(false, "released block {addr:#x} is in no chunk");
            return;
        };
        debug_assert!(*mask & bit == 0, "block {addr:#x} released twice");
        *mask |= bit;
        if *mask == ALL_FREE {
            pool.chunks.remove(&base);
            pool.with_free.remove(&base);
            // SAFETY: the chunk was mapped by `map_chunk` at `base` with
            // length CHUNK_BYTES, and none of its blocks is in use.
            unsafe { libc::munmap(base as *mut libc::c_void, CHUNK_BYTES) };
        } else {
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
        Some(base)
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

    /// Blocks from the pool are aligned, distinct, and reused once
    /// released (eu-rskpd).
    #[cfg(unix)]
    #[test]
    fn pool_blocks_are_aligned_distinct_and_reused() {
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
