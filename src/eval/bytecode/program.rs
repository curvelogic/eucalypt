//! Bytecode program: the flat opcode buffer, constant pool, and global
//! entry table (spec §4.1).
//!
//! The `code` buffer lives outside the GC heap for the whole run — it is
//! never allocated per node, marked, evacuated or forwarded. Heap-backed
//! literals (strings, symbols) cannot live in the byte stream, so they are
//! hoisted once into the constant pool and rooted for the run (spec §4.4).

use serde::{Deserialize, Serialize};
use std::collections::HashMap;

use crate::eval::{
    error::ExecutionError,
    memory::{
        alloc::ScopedAllocator,
        mutator::MutatorHeapView,
        string::HeapString,
        symbol::SymbolPool,
        syntax::{Native, Ref},
    },
    stg::syntax::Native as StgNative,
};

use super::CodeRef;
use crate::common::sourcemap::Smid;

/// A compiled bytecode program: a flat opcode stream plus the constant
/// pool and per-global entry offsets it refers to.
///
/// Derives `Serialize`/`Deserialize` (postcard) so the pre-encoded prelude
/// program can be embedded in the prelude blob (BV5, eu-amp9). Every field
/// is a plain `Vec<u8>`, `Vec<u32>`, `u32`, or `Vec<StgNative>` (whose
/// `Number`s serialise via their decimal-string form), so no field needs
/// special handling.
#[derive(Debug, Default, Clone, Serialize, Deserialize)]
pub struct BytecodeProgram {
    /// Flat opcode + inline-operand stream (non-GC).
    pub code: Vec<u8>,
    /// Constant pool: STG-level native values referenced by `REF_V`
    /// operands (index into this vector).
    pub constants: Vec<StgNative>,
    /// Global slot index -> bytecode entry offset (spec §5).
    pub global_entries: Vec<CodeRef>,
    /// Data-constructor templates (spec §5.5): `templates[tag]` is the
    /// offset of a pre-encoded `OP_CONS tag [L0..L(arity-1)]` node. A
    /// runtime data value is a `BcClosure(templates[tag], env{fields…})`,
    /// so intrinsics/return-helpers construct data with no per-call code
    /// allocation. Indexed by `DataConstructor` tag.
    pub templates: Vec<CodeRef>,
    /// Offset of a shared `OP_BLACKHOLE` node, used to overwrite a thunk's
    /// env slot while it is being forced (cycle detection).
    pub blackhole: CodeRef,
    /// Offset of a pre-encoded `OP_META L0 L1` node. A runtime
    /// metadata-annotated value is a `BcClosure(meta_template, env{[meta,
    /// body]})`, letting intrinsics rebuild `Meta` values (e.g. from parsed
    /// YAML `!tag` scalars) with no per-call code allocation.
    pub meta_template: CodeRef,
    /// Partial-application (PAP) trampoline templates, indexed
    /// `(supplied-1) * PAP_MAX_ARITY + (pending-1)`. Each is an
    /// `App(L(pending), [supplied+pending refs])` node used to build the
    /// closure that resumes a partially-applied function (spec §6.1 / the
    /// `pap_syn` analogue). Use `pap_offset` to index.
    pub pap: Vec<CodeRef>,
    /// Fixed-shape apply-one template: an `App(L0, [L1])` node. A runtime
    /// `f(a)` application thunk is a closure over this template and an env
    /// `{f, a}`, with no per-call arena growth (the env frame is GC-heap
    /// allocated). Two builders use it:
    ///
    /// - `IntrinsicMachine::apply1_thunk` (`DICT.UPDATE`, the `par-*`
    ///   driver) builds an **updatable** thunk, since an intrinsic may store
    ///   it as a value and every read must share one evaluation (eu-282w4).
    /// - `BytecodeMachine::build_apply1` (the io-run driver: the world token
    ///   applied to an IO action, the unit token to an IO function, the
    ///   `RENDER_DOC` global to the final value) builds a non-updatable one:
    ///   the driver forces it once through `resume` and never stores it. A
    ///   caller that stores the thunk must use `apply1_thunk` instead.
    pub apply1_template: CodeRef,
    /// Fixed-shape apply-two template: an `App(L0, [L1, L2])` node. A runtime
    /// `f(a0, a1)` application thunk is a closure over this template and an
    /// env `{f, a0, a1}`. As for `apply1_template`:
    /// `IntrinsicMachine::apply2_thunk` (`MERGEWITH`, `DICT.MERGE_WITH`)
    /// builds an **updatable** thunk, which a block pair or dict stores and
    /// must memoise (eu-282w4); `BytecodeMachine::build_apply2` (the io-run
    /// driver applying an IO continuation to (result, world)) builds a
    /// non-updatable one, forced once through `resume` and never stored.
    pub apply2_template: CodeRef,
    /// Fixed-shape producer-tail template: an `AppBif(PRODUCER_NEXT, [L0])`
    /// node. The `PRODUCER_NEXT` tail thunk is an updatable
    /// `BcClosure(producer_tail_template, env{handle})`; forcing it advances
    /// the producer once, memoised by the machine's `Update` continuation.
    pub producer_tail_template: CodeRef,
    /// Fixed-shape dict value-cell template: an `Atom(L0)` node. A lazy dict
    /// value is stored as `BcClosure(cell_template, env{thunk})` with the
    /// thunk's update flag set, so entering it memoises the value in the
    /// shared frame (eu-oaz72.21; design note §5).
    pub cell_template: CodeRef,
    /// Fixed-shape argument-cell template: an `Atom(L0)` node distinct from
    /// `cell_template`. An unevaluated thunk passed as a lazy argument is
    /// moved into a one-slot frame and both the caller's slot and the callee
    /// receive `BcClosure(arg_cell_template, frame)`, so the argument no
    /// longer keeps the caller's frame alive (eu-j9mbo).
    pub arg_cell_template: CodeRef,
    /// Where the source gives the values that the compiler says that for
    /// (block pairs), by the offset of their nodes. Not in the prelude blob.
    #[serde(skip)]
    pub value_sites: HashMap<CodeRef, Smid>,
}

/// Maximum function arity supported by the PAP trampoline table.
pub const PAP_MAX_ARITY: usize = 16;

impl BytecodeProgram {
    /// The PAP trampoline offset for a function partially applied to
    /// `supplied` args with `pending` still required (both `>= 1`).
    pub fn pap_offset(&self, supplied: usize, pending: usize) -> Option<CodeRef> {
        if supplied == 0 || pending == 0 || supplied > PAP_MAX_ARITY || pending > PAP_MAX_ARITY {
            return None;
        }
        self.pap
            .get((supplied - 1) * PAP_MAX_ARITY + (pending - 1))
            .copied()
    }
}

impl BytecodeProgram {
    /// Convert the constant pool from STG-level `Native` to heap-level
    /// `Ref` values, allocating/interning heap literals exactly once
    /// (spec §4.4). The returned vector is indexed by `REF_V` payloads
    /// and must be registered as a GC root set for the run.
    ///
    /// Must be called after the machine's heap and symbol pool exist.
    ///
    /// Fails if the heap cannot hold the literals: a string longer than the
    /// heap limit, for one.
    pub fn prepare_constants(
        &self,
        view: MutatorHeapView<'_>,
        pool: &mut SymbolPool,
    ) -> Result<Vec<Ref>, ExecutionError> {
        self.constants
            .iter()
            .map(|n| {
                Ok(match n {
                    StgNative::Num(num) => Ref::V(Native::Num(num.clone())),
                    StgNative::Str(s) => {
                        let ptr = view
                            .alloc(HeapString::from_str(&view, s.as_str())?)?
                            .as_ptr();
                        Ref::V(Native::Str(ptr))
                    }
                    StgNative::Sym(s) => {
                        let id = pool.intern(s.as_str());
                        Ref::V(Native::Sym(id))
                    }
                    StgNative::Zdt(dt) => Ref::V(Native::Zdt(*dt)),
                })
            })
            .collect()
    }
}

// ── Little-endian read helpers ──────────────────────────────────────

/// Read a `u8` from `code` at `*pc` and advance `*pc` by 1.
#[inline(always)]
pub fn read_u8(code: &[u8], pc: &mut usize) -> u8 {
    let v = code[*pc];
    *pc += 1;
    v
}

/// Read a little-endian `u16` from `code` at `*pc` and advance `*pc` by 2.
#[inline(always)]
pub fn read_u16(code: &[u8], pc: &mut usize) -> u16 {
    let v = u16::from_le_bytes([code[*pc], code[*pc + 1]]);
    *pc += 2;
    v
}

/// Read a little-endian `u32` from `code` at `*pc` and advance `*pc` by 4.
#[inline(always)]
pub fn read_u32(code: &[u8], pc: &mut usize) -> u32 {
    let v = u32::from_le_bytes([code[*pc], code[*pc + 1], code[*pc + 2], code[*pc + 3]]);
    *pc += 4;
    v
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn readers_are_little_endian() {
        // 0xAA, then u16 0x2211, then u32 0x44332211.
        let code = [0xAA, 0x11, 0x22, 0x11, 0x22, 0x33, 0x44];
        let mut pc = 0usize;
        assert_eq!(read_u8(&code, &mut pc), 0xAA);
        assert_eq!(pc, 1);
        assert_eq!(read_u16(&code, &mut pc), 0x2211);
        assert_eq!(pc, 3);
        assert_eq!(read_u32(&code, &mut pc), 0x4433_2211);
        assert_eq!(pc, 7);
    }
}
