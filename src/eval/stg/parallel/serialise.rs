//! Value serialiser for the process-parallelism boundary (spec §6).
//!
//! Only the **serialisable-data subset** crosses the arena: numbers, strings,
//! symbols, booleans, null, type-data, lists of serialisable, and blocks of
//! serialisable. A function, IO action, or any opaque value (set, vector,
//! PRNG, producer handle, …) is a programmer error at the boundary —
//! surfaced as [`ExecutionError::NotSerialisable`] naming the value's kind
//! and the combinator, rather than silently mishandled.
//!
//! [`force_and_serialise`] forces a value, deep-forces it (driving the machine
//! to force nested thunks) and byte-encodes it; [`deserialise_value`] rebuilds
//! an equivalent WHNF value on the parent's heap.
//!
//! Metadata travels with its value. Forcing a value *strips* any metadata
//! nothing consumes (`return_meta`), so a copying boundary
//! that ignored it would silently drop a `:suppress` or `:doc` annotation and
//! change what the value renders as — `map` preserves it, and `par-map`
//! promises to be identical to `map`. [`force_and_serialise`] recovers it
//! through [`Cx::take_stripped_meta`] and encodes it ahead of
//! the body, through the same path as any other value — including a
//! `type: s"…"` field, which round-trips faithfully as `TAG_TYPEDATA` (see
//! below) rather than raising. That matters because *whether* a Meta wrapper
//! is even seen here is an implementation detail of the compiler's own
//! choosing: a prelude global's own documentation (e.g. `null: `` ` {doc:
//! ..., type: s"null"} `` __NULL`) is stripped and inlined away when the
//! global's reference is inlined at its call site, but forced through this
//! exact path when it is left as a genuine global — a decision that can flip
//! merely because an unrelated, unused declaration elsewhere in the same
//! unit changed the inliner's budget (eu-pkgoo). The boundary contract must
//! not depend on that, so `type:` metadata is treated as ordinary
//! serialisable data rather than a special case to reject.
//!
//! Everything held while something is evaluated or allocated is in a slot of
//! the [`Cx`], which the collector keeps up to date.
//!
//! Wire format (little-endian, self-describing):
//! ```text
//!   0x00 null            0x01 true            0x02 false
//!   0x03 number   1-byte kind (0=u64,1=i64,2=f64) + 8-byte LE payload
//!   0x04 symbol   u32 length + UTF-8 bytes
//!   0x05 string   u32 length + UTF-8 bytes
//!   0x06 zdt      u32 length + RFC 3339 UTF-8 bytes
//!   0x07 list     u32 count + `count` encoded values
//!   0x08 block    u32 count + `count` × (encoded key scalar, encoded value)
//!   0x09 meta     encoded metadata value + encoded body value
//!   0x0A type-data u32 length + UTF-8 bytes (the type-DSL text, e.g. "null")
//! ```

use chrono::DateTime;
use serde_json::Number;

use crate::common::depth::MAX_PARALLEL_DEPTH;
use crate::common::sourcemap::Smid;
use crate::eval::{
    error::ExecutionError,
    machine::cx::{Cx, Handle, PeekNative, Walked},
    stg::tags::DataConstructor,
};

const TAG_NULL: u8 = 0x00;
const TAG_TRUE: u8 = 0x01;
const TAG_FALSE: u8 = 0x02;
const TAG_NUM: u8 = 0x03;
const TAG_SYM: u8 = 0x04;
const TAG_STR: u8 = 0x05;
const TAG_ZDT: u8 = 0x06;
const TAG_LIST: u8 = 0x07;
const TAG_BLOCK: u8 = 0x08;
const TAG_META: u8 = 0x09;
const TAG_TYPEDATA: u8 = 0x0A;

const NUM_U64: u8 = 0;
const NUM_I64: u8 = 1;
const NUM_F64: u8 = 2;

fn not_serialisable(smid: Smid, combinator: &str, kind: &str) -> ExecutionError {
    ExecutionError::NotSerialisable(smid, Box::new((combinator.to_string(), kind.to_string())))
}

/// A corrupt/short byte stream from the arena — an internal invariant
/// violation (we produced the bytes ourselves), surfaced as a panic-class
/// execution error rather than a silent misread.
fn corrupt(smid: Smid, what: &str) -> ExecutionError {
    ExecutionError::Panic(smid, format!("par: corrupt arena record ({what})"))
}

// ── pure wire-format codec (unit-testable without a machine) ────────────

fn write_u32(out: &mut Vec<u8>, v: u32) {
    out.extend_from_slice(&v.to_le_bytes());
}

fn write_len_bytes(out: &mut Vec<u8>, bytes: &[u8]) {
    write_u32(out, bytes.len() as u32);
    out.extend_from_slice(bytes);
}

fn encode_number(out: &mut Vec<u8>, n: &Number) {
    out.push(TAG_NUM);
    if let Some(u) = n.as_u64() {
        out.push(NUM_U64);
        out.extend_from_slice(&u.to_le_bytes());
    } else if let Some(i) = n.as_i64() {
        out.push(NUM_I64);
        out.extend_from_slice(&i.to_le_bytes());
    } else {
        // serde_json guarantees one of u64/i64/f64 for a finite number.
        let f = n.as_f64().unwrap_or(f64::NAN);
        out.push(NUM_F64);
        out.extend_from_slice(&f.to_le_bytes());
    }
}

fn take<'a>(cur: &mut &'a [u8], n: usize, smid: Smid) -> Result<&'a [u8], ExecutionError> {
    if cur.len() < n {
        return Err(corrupt(smid, "short read"));
    }
    let (head, tail) = cur.split_at(n);
    *cur = tail;
    Ok(head)
}

fn read_u8(cur: &mut &[u8], smid: Smid) -> Result<u8, ExecutionError> {
    Ok(take(cur, 1, smid)?[0])
}

fn read_u32(cur: &mut &[u8], smid: Smid) -> Result<u32, ExecutionError> {
    let b = take(cur, 4, smid)?;
    Ok(u32::from_le_bytes([b[0], b[1], b[2], b[3]]))
}

fn read_u64(cur: &mut &[u8], smid: Smid) -> Result<u64, ExecutionError> {
    let b = take(cur, 8, smid)?;
    Ok(u64::from_le_bytes(b.try_into().unwrap()))
}

fn read_len_bytes<'a>(cur: &mut &'a [u8], smid: Smid) -> Result<&'a [u8], ExecutionError> {
    let len = read_u32(cur, smid)? as usize;
    take(cur, len, smid)
}

fn read_str(cur: &mut &[u8], smid: Smid) -> Result<String, ExecutionError> {
    let bytes = read_len_bytes(cur, smid)?;
    std::str::from_utf8(bytes)
        .map(|s| s.to_string())
        .map_err(|_| corrupt(smid, "invalid utf-8"))
}

fn decode_number(cur: &mut &[u8], smid: Smid) -> Result<Number, ExecutionError> {
    match read_u8(cur, smid)? {
        NUM_U64 => Ok(Number::from(read_u64(cur, smid)?)),
        NUM_I64 => Ok(Number::from(read_u64(cur, smid)? as i64)),
        NUM_F64 => {
            let f = f64::from_bits(read_u64(cur, smid)?);
            Number::from_f64(f).ok_or_else(|| corrupt(smid, "non-finite float"))
        }
        other => Err(corrupt(smid, &format!("bad number kind {other}"))),
    }
}

// ── deep-force serialise ────────────────────────────────────────────────

/// Force `value`, then deep-force and byte-encode it into `out`.
///
/// This is the only entry point: forcing must happen *here* rather than in the
/// caller, because forcing is what strips metadata, and the stripped metadata
/// is only recoverable immediately afterwards (see the module header).
///
/// The value's slot is reused as the value is taken apart, so it holds
/// something else afterwards.
///
/// Errors with [`ExecutionError::NotSerialisable`] on a non-data value.
pub fn force_and_serialise<'f>(
    cx: &mut Cx<'f, '_>,
    value: Handle<'f>,
    combinator: &str,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    let nesting = Nesting {
        depth: 0,
        smid: cx.annotation(),
    };
    force_and_serialise_at(cx, value, combinator, nesting, out)
}

/// Where a value lies in the one being copied: how many lists, blocks and
/// metadata wrappers hold it.
///
/// The codec recurses over what it copies, so it stops at
/// [`MAX_PARALLEL_DEPTH`]. Decoding needs no check of its own: a record made
/// here is never deeper.
#[derive(Clone, Copy)]
struct Nesting {
    depth: usize,
    /// Where the copy began. Forcing a part of the value moves the machine's
    /// annotation to whatever made that part.
    smid: Smid,
}

impl Nesting {
    /// One level further in, or an error past the limit.
    fn deeper(self, combinator: &str) -> Result<Self, ExecutionError> {
        if self.depth == MAX_PARALLEL_DEPTH {
            return Err(ExecutionError::ParallelValueTooDeep(
                self.smid,
                combinator.to_string(),
            ));
        }
        Ok(Nesting {
            depth: self.depth + 1,
            ..self
        })
    }
}

/// [`force_and_serialise`] for a value `nesting` levels in: force it, encode
/// any metadata the force stripped, then the value itself.
fn force_and_serialise_at<'f>(
    cx: &mut Cx<'f, '_>,
    value: Handle<'f>,
    combinator: &str,
    nesting: Nesting,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    cx.force_into(value, value)?;
    serialise_with_meta(cx, value, combinator, nesting, out)
}

/// [`force_and_serialise_at`] for field `i` of the data value `holder`, which
/// something else may read later: what the field evaluates to is written back
/// to it, so that a stream it holds is read once. Says whether there is such a
/// field. `holder`'s slot holds the field's value afterwards.
fn force_field_and_serialise_at<'f>(
    cx: &mut Cx<'f, '_>,
    holder: Handle<'f>,
    i: usize,
    combinator: &str,
    nesting: Nesting,
    out: &mut Vec<u8>,
) -> Result<bool, ExecutionError> {
    if !cx.force_field_into(holder, holder, i)? {
        return Ok(false);
    }
    serialise_with_meta(cx, holder, combinator, nesting, out)?;
    Ok(true)
}

/// Encode any metadata the evaluation of `value`, which has only just been
/// made, took off it, then `value`.
fn serialise_with_meta<'f>(
    cx: &mut Cx<'f, '_>,
    value: Handle<'f>,
    combinator: &str,
    nesting: Nesting,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    if let Some(meta) = cx.take_stripped_meta() {
        out.push(TAG_META);
        // The metadata is itself an unforced value, and may in principle carry
        // metadata of its own, so it goes through the same path. A prelude
        // global's OWN documentation (e.g. `null: `` ` {doc: ..., type:
        // s"null"} `` __NULL`) is Meta-wrapped exactly like user
        // `:suppress`/`:doc` metadata is, and its `type: s"..."` field is a
        // `TypeData` value — round-tripped faithfully (see `TAG_TYPEDATA`
        // below), which is what makes this path safe regardless of whether
        // the compiler happened to inline the global's reference (inlining
        // discards the Meta wrapper before this code ever runs) or left it
        // as a genuine global forced here — an implementation detail the
        // boundary contract must not be sensitive to (eu-pkgoo).
        force_and_serialise_at(cx, meta, combinator, nesting.deeper(combinator)?, out)?;
    }
    serialise_forced(cx, value, combinator, nesting, out)
}

/// Byte-encode the already-forced `value`.
fn serialise_forced<'f>(
    cx: &mut Cx<'f, '_>,
    value: Handle<'f>,
    combinator: &str,
    nesting: Nesting,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    let smid = cx.annotation();
    let Some(constructor) = cx.constructor(value) else {
        // A bare native atom, or something that is not data.
        return encode_scalar(cx, value, combinator, "function", out);
    };
    match constructor {
        DataConstructor::Unit => {
            out.push(TAG_NULL);
            Ok(())
        }
        DataConstructor::BoolTrue => {
            out.push(TAG_TRUE);
            Ok(())
        }
        DataConstructor::BoolFalse => {
            out.push(TAG_FALSE);
            Ok(())
        }
        DataConstructor::BoxedNumber
        | DataConstructor::BoxedString
        | DataConstructor::BoxedSymbol
        | DataConstructor::BoxedZdt => {
            // A box's payload (field 0) may still be an unevaluated thunk
            // even once the box constructor is at WHNF — force it before
            // reading the scalar native.
            if !cx.force_field_into(value, value, 0)? {
                return Err(corrupt(smid, "boxed scalar payload"));
            }
            encode_scalar(cx, value, combinator, "opaque boxed value", out)
        }
        DataConstructor::ListNil | DataConstructor::ListCons => {
            serialise_list(cx, value, combinator, nesting, out)
        }
        DataConstructor::Block => serialise_block(cx, value, combinator, nesting, out),
        DataConstructor::BoxedTypeData => {
            // A closed, statically-known shape (a single type-DSL string
            // field: `s"…"` compiles to `BoxedTypeData(str)`), so it
            // round-trips faithfully rather than raising — see the
            // module doc (eu-pkgoo) for why treating it as an ordinary
            // serialisable value, not a special-cased rejection, is what
            // makes the boundary contract hold regardless of whether the
            // compiler happened to inline the reference that produced it.
            if !cx.force_field_into(value, value, 0)? {
                return Err(corrupt(smid, "boxed type-data payload"));
            }
            match cx.native(value) {
                Some(PeekNative::Str(text)) => {
                    out.push(TAG_TYPEDATA);
                    write_len_bytes(out, text.as_bytes());
                    Ok(())
                }
                Some(_) => Err(not_serialisable(smid, combinator, "type-data value")),
                None => Err(not_serialisable(smid, combinator, "opaque boxed value")),
            }
        }
        DataConstructor::IoReturn
        | DataConstructor::IoBind
        | DataConstructor::IoAction
        | DataConstructor::IoFail => Err(not_serialisable(smid, combinator, "IO action")),
        DataConstructor::Clause => Err(not_serialisable(smid, combinator, "conditional clause")),
        DataConstructor::BlockPair | DataConstructor::BlockKvList => Err(not_serialisable(
            smid,
            combinator,
            "bare block-internal value",
        )),
    }
}

/// Byte-encode the native `value`. `otherwise` is what to call it in the error
/// if it is not one.
fn encode_scalar(
    cx: &Cx<'_, '_>,
    value: Handle<'_>,
    combinator: &str,
    otherwise: &str,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    let kind = match cx.native(value) {
        Some(PeekNative::Num(n)) => {
            encode_number(out, &n);
            return Ok(());
        }
        Some(PeekNative::Str(text)) => {
            out.push(TAG_STR);
            write_len_bytes(out, text.as_bytes());
            return Ok(());
        }
        Some(PeekNative::Sym(id)) => {
            out.push(TAG_SYM);
            write_len_bytes(out, cx.symbols().resolve(id).as_bytes());
            return Ok(());
        }
        Some(PeekNative::Zdt(dt)) => {
            out.push(TAG_ZDT);
            write_len_bytes(out, dt.to_rfc3339().as_bytes());
            return Ok(());
        }
        Some(PeekNative::Set) => "set",
        Some(PeekNative::Dict) => "dict",
        Some(PeekNative::NdArray) => "array",
        Some(PeekNative::Vec) => "vec",
        Some(PeekNative::Prng) => "random number generator",
        Some(PeekNative::Producer) => "stream",
        None => otherwise,
    };
    Err(not_serialisable(cx.annotation(), combinator, kind))
}

/// Encode the elements of `list` after `tag` and their number, each as
/// `encode` does, given the cell that holds it. `list` is moved along as they are encoded.
fn serialise_elements<'f>(
    cx: &mut Cx<'f, '_>,
    tag: u8,
    list: Handle<'f>,
    out: &mut Vec<u8>,
    mut encode: impl for<'i> FnMut(
        &mut Cx<'i, '_>,
        Handle<'i>,
        &mut Vec<u8>,
    ) -> Result<(), ExecutionError>,
) -> Result<Walked, ExecutionError> {
    out.push(tag);
    let count_pos = out.len();
    write_u32(out, 0); // placeholder, backpatched below
    let mut count: u32 = 0;
    let walked = cx.each_cell(list, |cx, cell| {
        encode(cx, cell, out)?;
        count += 1;
        Ok(())
    })?;
    out[count_pos..count_pos + 4].copy_from_slice(&count.to_le_bytes());
    Ok(walked)
}

/// Encode a list, deep-forcing each element.
fn serialise_list<'f>(
    cx: &mut Cx<'f, '_>,
    list: Handle<'f>,
    combinator: &str,
    nesting: Nesting,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    let smid = cx.annotation();
    let walked = serialise_elements(cx, TAG_LIST, list, out, |cx, cell, out| {
        let nesting = nesting.deeper(combinator)?;
        if force_field_and_serialise_at(cx, cell, 0, combinator, nesting, out)? {
            Ok(())
        } else {
            Err(corrupt(smid, "list element"))
        }
    })?;
    match walked {
        Walked::ToEnd => Ok(()),
        Walked::ToNonList => Err(not_serialisable(smid, combinator, "improper list")),
    }
}

/// Encode a block, deep-forcing each value.
fn serialise_block<'f>(
    cx: &mut Cx<'f, '_>,
    block: Handle<'f>,
    combinator: &str,
    nesting: Nesting,
    out: &mut Vec<u8>,
) -> Result<(), ExecutionError> {
    let smid = cx.annotation();
    // Field 0 is the list of its pairs.
    if !cx.force_field_into(block, block, 0)? {
        return Err(corrupt(smid, "block kv list"));
    }
    let walked = serialise_elements(cx, TAG_BLOCK, block, out, |cx, pair, out| {
        if !cx.force_field_into(pair, pair, 0)? {
            return Err(corrupt(smid, "block pair"));
        }
        // Field 0 is an unboxed symbol (or string).
        let key = cx
            .field(pair, 0)
            .filter(|key| cx.constructor(*key).is_none())
            .ok_or_else(|| not_serialisable(smid, combinator, "non-scalar block key"))?;
        encode_scalar(cx, key, combinator, "non-scalar block key", out)?;
        // Field 1 is where a `:suppress`/`:doc` annotation is recovered.
        let nesting = nesting.deeper(combinator)?;
        if force_field_and_serialise_at(cx, pair, 1, combinator, nesting, out)? {
            Ok(())
        } else {
            Err(corrupt(smid, "block value"))
        }
    })?;
    match walked {
        Walked::ToEnd => Ok(()),
        Walked::ToNonList => Err(not_serialisable(smid, combinator, "malformed block")),
    }
}

// ── deserialise / rebuild ───────────────────────────────────────────────

/// Rebuild a WHNF value from `cur`, advancing it past the value's bytes.
pub fn deserialise_value<'f>(
    cx: &mut Cx<'f, '_>,
    cur: &mut &[u8],
) -> Result<Handle<'f>, ExecutionError> {
    let smid = cx.annotation();
    match read_u8(cur, smid)? {
        TAG_NULL => cx.alloc(|nc| nc.data(DataConstructor::Unit, &[])),
        TAG_TRUE => cx.alloc(|nc| nc.data(DataConstructor::BoolTrue, &[])),
        TAG_FALSE => cx.alloc(|nc| nc.data(DataConstructor::BoolFalse, &[])),
        TAG_NUM => {
            let n = decode_number(cur, smid)?;
            cx.alloc(|nc| nc.boxed(nc.num(n)))
        }
        TAG_STR => {
            let s = read_str(cur, smid)?;
            cx.alloc(|nc| nc.boxed(nc.str(&s)?))
        }
        TAG_SYM => {
            let id = cx.intern(&read_str(cur, smid)?);
            cx.alloc(|nc| nc.boxed(nc.sym(id)))
        }
        TAG_ZDT => {
            let s = read_str(cur, smid)?;
            let dt = DateTime::parse_from_rfc3339(&s).map_err(|_| corrupt(smid, "bad rfc3339"))?;
            cx.alloc(|nc| nc.boxed(nc.zdt(dt)))
        }
        TAG_TYPEDATA => {
            let s = read_str(cur, smid)?;
            cx.alloc(|nc| nc.data(DataConstructor::BoxedTypeData, &[nc.str(&s)?]))
        }
        TAG_LIST => cx.scope(|cx| {
            let mut items = Vec::new();
            for _ in 0..read_u32(cur, smid)? {
                items.push(deserialise_value(cx, cur)?);
            }
            cx.list(&items)
        }),
        TAG_BLOCK => cx.scope(|cx| {
            let mut pairs = Vec::new();
            for _ in 0..read_u32(cur, smid)? {
                pairs.push(cx.scope(|cx| {
                    let key = deserialise_key(cx, cur)?;
                    let value = deserialise_value(cx, cur)?;
                    cx.alloc(|nc| {
                        nc.data(DataConstructor::BlockPair, &[nc.peek(key), nc.peek(value)])
                    })
                })?);
            }
            let pairs = cx.list(&pairs)?;
            // The second field says where the block's index is. Zero says that
            // it has none.
            cx.alloc(|nc| nc.data(DataConstructor::Block, &[nc.peek(pairs), nc.num(0.into())]))
        }),
        // Metadata first, then the body it annotates — rebuilt as a `Meta`
        // value so the reader sees the annotation `map` would have preserved.
        TAG_META => cx.scope(|cx| {
            let meta = deserialise_value(cx, cur)?;
            let body = deserialise_value(cx, cur)?;
            cx.alloc(|nc| nc.meta(nc.peek(meta), nc.peek(body)))
        }),
        other => Err(corrupt(smid, &format!("unknown value tag {other}"))),
    }
}

/// Rebuild a block's key, which is an unboxed symbol or string.
fn deserialise_key<'f>(cx: &mut Cx<'f, '_>, cur: &mut &[u8]) -> Result<Handle<'f>, ExecutionError> {
    let smid = cx.annotation();
    match read_u8(cur, smid)? {
        TAG_SYM => {
            let id = cx.intern(&read_str(cur, smid)?);
            Ok(cx.root(|nc| nc.sym(id)))
        }
        TAG_STR => {
            let s = read_str(cur, smid)?;
            cx.alloc(|nc| nc.str(&s))
        }
        other => Err(corrupt(smid, &format!("bad block key tag {other}"))),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn number_wire_round_trips_all_kinds() {
        for n in [
            Number::from(0u64),
            Number::from(u64::MAX),
            Number::from(-5i64),
            Number::from(i64::MIN),
            Number::from_f64(3.5).unwrap(),
            Number::from_f64(-2.25e10).unwrap(),
        ] {
            let mut out = Vec::new();
            encode_number(&mut out, &n);
            let mut cur = &out[..];
            assert_eq!(read_u8(&mut cur, Smid::default()).unwrap(), TAG_NUM);
            let decoded = decode_number(&mut cur, Smid::default()).unwrap();
            assert_eq!(decoded, n, "number {n} did not round-trip");
            assert!(cur.is_empty(), "trailing bytes after {n}");
        }
    }

    #[test]
    fn length_prefixed_bytes_round_trip() {
        let mut out = Vec::new();
        write_len_bytes(&mut out, b"hello world");
        write_len_bytes(&mut out, b"");
        let mut cur = &out[..];
        assert_eq!(read_str(&mut cur, Smid::default()).unwrap(), "hello world");
        assert_eq!(read_str(&mut cur, Smid::default()).unwrap(), "");
        assert!(cur.is_empty());
    }

    #[test]
    fn short_read_is_reported() {
        let bytes = [TAG_NUM, NUM_U64, 1, 2, 3]; // truncated 8-byte payload
        let mut cur = &bytes[1..];
        assert!(decode_number(&mut cur, Smid::default()).is_err());
    }
}
