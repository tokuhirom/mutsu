//! Loop kernels: constant-key `nqp::bindkey` / `existskey` / `atkey` on a
//! carried `nqp::hash()` storage (ADR-9291 D7 and Amendment 2 D8, stage K4).
//!
//! # Shapes
//!
//! The receiver is a `GetLocal` of a carried local that held a raw `VMHash`
//! with bare values at entry (`kernel_nqp_hash_ok`); the typing pass types it
//! `K::HashRef(slot)`, which only these ops consume, so the region reaches
//! the hash through no other op. A key is a `Str` constant, or for a
//! `bindkey` also `nqp::if(c, 'a', 'b')` over two `Str` constants (the
//! `JumpIfFalse; LoadConst; Jump; LoadConst` run, typed as one select,
//! `K::HashKey`). Keys are compared as ids: the index of the first constant
//! of the chunk with the same text (`canon_key`).
//!
//! # Why a bail after a write is safe (ADR-9291 §A1.3, D8)
//!
//! A `bindkey` does not write when it runs: it puts its key id, its value
//! and a flag in its buffer variables. The iteration's commit
//! (`vm_loop_kernel_nqp_commit`) re-checks the hash and then inserts the key,
//! as the generic `nqp::bindkey` does; it bails before its first write. So
//! every bail of an iteration happens before the iteration wrote anything.
//!
//! The typing pass keeps the buffer exact: one `bindkey` site per hash, in
//! the kernel's own body (not a nested loop). A read typed after that site
//! first compares its key id with the buffered one: on a match `existskey`
//! answers 1 and `atkey` the buffered value, which is what the generic path
//! answers right after its own write. A read before the site reads the hash.
//! Every other use of the hash's local declines (`K::HashRef` has no other
//! consumer), and the entry declines a hash that two carried locals hold.

use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::vm_loop_kernel_compile::LoopCtx;
use super::vm_loop_kernel_nqp_write::with_object;
use super::*;
use crate::opcode::kernel_slot::SlotKind;
use crate::value::HashData;

/// A constant-key nqp hash op the kernel takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum HashOp {
    Bind,
    Exists,
    At,
}

/// The nqp hash op at `i`, when it is one of the kernel's.
// Cost: O(1).
pub(super) fn nqp_hash_op(code: &CompiledCode, i: usize) -> Option<HashOp> {
    let OpCode::NqpOp { id, arity } = code.ops.get(i)? else {
        return None;
    };
    match (crate::runtime::nqp_op_ids::nqp_op_name(*id), *arity) {
        ("bindkey", 3) => Some(HashOp::Bind),
        ("existskey", 2) => Some(HashOp::Exists),
        ("atkey", 2) => Some(HashOp::At),
        _ => None,
    }
}

/// `nqp::add_i` / `sub_i` / `mul_i` at `i` whose operands the compiler did
/// not lower to native ops (an `atkey` result is not known to be an `int`
/// there): the kernel adds two `Int`s with the op's wrapping semantics.
// Cost: O(1).
pub(super) fn nqp_int_op(code: &CompiledCode, i: usize) -> Option<&'static str> {
    let OpCode::NqpOp { id, arity: 2 } = code.ops.get(i)? else {
        return None;
    };
    let name = crate::runtime::nqp_op_ids::nqp_op_name(*id);
    matches!(name, "add_i" | "sub_i" | "mul_i").then_some(name)
}

/// The id of the `Str` constant `c` as a key: the first constant of the
/// chunk with the same text.
// Cost: O(c), c = constants of the chunk; typing and emission only.
pub(super) fn canon_key(code: &CompiledCode, c: u32) -> Option<u32> {
    let ValueView::Str(text) = code.constants.get(c as usize)?.view() else {
        return None;
    };
    let text = text.as_str();
    code.constants
        .iter()
        .position(|v| matches!(v.view(), ValueView::Str(s) if s.as_str() == text))
        .and_then(|p| u32::try_from(p).ok())
}

/// `nqp::if(c, 'a', 'b')` at `i` (its `JumpIfFalse`): the ids of `'a'` (the
/// true branch) and `'b'`, and the ip after the run.
// Cost: O(c), c = constants of the chunk.
pub(super) fn key_select(code: &CompiledCode, i: usize) -> Option<(u32, u32, usize)> {
    let ops = &code.ops;
    let (OpCode::JumpIfFalse(t), OpCode::LoadConst(a), OpCode::Jump(j), OpCode::LoadConst(b)) = (
        ops.get(i)?,
        ops.get(i + 1)?,
        ops.get(i + 2)?,
        ops.get(i + 3)?,
    ) else {
        return None;
    };
    if *t as usize != i + 3 || *j as usize != i + 4 {
        return None;
    }
    Some((canon_key(code, *a)?, canon_key(code, *b)?, i + 4))
}

/// Whether a carried local's value is a hash the kernel's hash ops serve:
/// a raw `VMHash` with bare values and none of a typed or object hash's
/// extras.
// Cost: O(1).
pub(super) fn kernel_nqp_hash_ok(v: &Value) -> bool {
    v.is_vm_hash() && matches!(v.view(), ValueView::Hash(h) if plain(&h))
}

/// The shape every kernel access re-checks.
// Cost: O(1).
fn plain(h: &HashData) -> bool {
    h.bare_values
        && h.key_type.is_none()
        && !h.has_typed_keys()
        && !h.has_type_meta()
        && h.default.is_none()
        && !h.storage_cells
        && !h.pseudo_stash_6e
}

/// `f` on the hash storage local `slot` holds (in its own word or inside
/// the immutable binding cell of `$h := nqp::hash()`), when it is still the
/// shape the entry admitted.
// Cost: O(1) plus `f`; one lock for a binding cell.
pub(super) fn with_hash<R>(
    interp: &Interpreter,
    slot: u32,
    f: impl FnOnce(&crate::gc::Gc<HashData>) -> Option<R>,
) -> Option<R> {
    let held = interp.locals.get(slot as usize)?;
    with_object(held, |v| match v.view() {
        ValueView::Hash(h) if v.is_vm_hash() && plain(&h) => f(&h),
        _ => None,
    })
}

/// `f` on the text of key id `key` of the run's chunk.
///
/// # Safety
/// `ctx` is the live loop context, whose `code` is the running chunk.
// Cost: O(1) plus `f`.
unsafe fn with_key_text<R>(
    ctx: *const LoopCtx,
    key: i64,
    f: impl FnOnce(&str) -> Option<R>,
) -> Option<R> {
    // SAFETY: see the function's safety contract; the chunk outlives the run.
    let code = unsafe { &*(*ctx).code };
    match code.constants.get(usize::try_from(key).ok()?)?.view() {
        ValueView::Str(s) => f(s.as_str()),
        _ => None,
    }
}

impl Interpreter {
    /// The carried locals the region's hash ops act on, each holding a hash
    /// no other carried local holds. `None` declines the region.
    // Cost: O(s * c), s = hash sites, c = carried locals; once per entry.
    pub(super) fn loop_nqp_hashes(
        &self,
        code: &CompiledCode,
        sites: &[u32],
        carried: &[(u32, SlotKind)],
    ) -> Option<Vec<u32>> {
        if !sites
            .iter()
            .any(|&ip| nqp_hash_op(code, ip as usize).is_some())
        {
            return Some(Vec::new());
        }
        let node_of = |slot: u32| -> Option<usize> {
            let held = self.locals.get(slot as usize)?;
            with_object(held, |v| match v.view() {
                ValueView::Hash(h) => Some(crate::gc::Gc::as_ptr(&h) as usize),
                _ => None,
            })
        };
        let mut out: Vec<u32> = Vec::new();
        for &(slot, kind) in carried {
            if kind != SlotKind::Obj {
                continue;
            }
            let Some(held) = self.locals.get(slot as usize) else {
                continue;
            };
            if with_object(held, |v| kernel_nqp_hash_ok(v).then_some(())).is_some() {
                out.push(slot);
            }
        }
        // One name per hash: a second carried local holding the same
        // storage would read past the buffer.
        for &s in &out {
            let node = node_of(s)?;
            for &(other, _) in carried {
                if other != s && node_of(other) == Some(node) {
                    return None;
                }
            }
        }
        out.sort_unstable();
        Some(out)
    }
}

/// `existskey` on the carried hash in `slot` with key id `key`: `*out` is 1
/// or 0. Declines when the local no longer holds an admitted hash.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in; `out` is writable.
// Cost: O(m) expected, m = chars of the key (one probe).
pub(super) unsafe extern "C" fn nqp_hash_exists(
    interp: *mut Interpreter,
    ctx: *const LoopCtx,
    slot: u32,
    key: i64,
    _b: i64,
    out: *mut u64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let interp = unsafe { &*interp };
    // SAFETY: as above.
    let yes = unsafe {
        with_key_text(ctx, key, |text| {
            with_hash(interp, slot, |h| Some(h.map.contains_key(text)))
        })
    };
    match yes {
        Some(yes) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = u64::from(yes) };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// `atkey` on the carried hash in `slot` with key id `key`, for a value
/// that is a plain `Int` (`b` 0) or `Num` (`b` 1), as a word in `*out`.
/// Declines for anything else (a missing key, another kind).
///
/// # Safety
/// As [`nqp_hash_exists`].
// Cost: O(m) expected, m = chars of the key (one probe).
pub(super) unsafe extern "C" fn nqp_hash_at(
    interp: *mut Interpreter,
    ctx: *const LoopCtx,
    slot: u32,
    key: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let interp = unsafe { &*interp };
    // SAFETY: as above.
    let word = unsafe {
        with_key_text(ctx, key, |text| {
            with_hash(interp, slot, |h| match h.map.get(text)?.view() {
                ValueView::Int(n) if b == 0 => Some(n as u64),
                ValueView::Num(f) if b == 1 => Some(f.to_bits()),
                _ => None,
            })
        })
    };
    match word {
        Some(w) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = w };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// The commit's check of one buffered `bindkey` (`b`: bit 0 a `Num`, bit 1
/// the flag; an unflagged write checks nothing): the local still holds an
/// admitted hash.
///
/// # Safety
/// As [`nqp_hash_exists`].
// Cost: O(1).
pub(super) unsafe extern "C" fn nqp_hash_write_check(
    interp: *mut Interpreter,
    _ctx: *const LoopCtx,
    slot: u32,
    _key: i64,
    b: i64,
    _out: *mut u64,
) -> u32 {
    if b & 2 == 0 {
        return KERNEL_ELEM_OK;
    }
    // SAFETY: see the function's safety contract.
    let interp = unsafe { &*interp };
    match with_hash(interp, slot, |_| Some(())) {
        Some(()) => KERNEL_ELEM_OK,
        None => KERNEL_ELEM_DECLINE,
    }
}

/// The commit's write of one buffered `bindkey`: the value word `*out`
/// under key id `key`, as `nqp::bindkey` stores it (bare, not itemized).
/// It re-checks the hash and writes nothing when that fails, so it is also
/// the whole commit of a region's only write.
///
/// # Safety
/// As [`nqp_hash_exists`]; `out` points at the buffered word.
// Cost: O(m) expected, m = chars of the key; a new key copies its text.
pub(super) unsafe extern "C" fn nqp_hash_write(
    interp: *mut Interpreter,
    ctx: *const LoopCtx,
    slot: u32,
    key: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    if b & 2 == 0 {
        return KERNEL_ELEM_OK;
    }
    // SAFETY: see the function's safety contract.
    let (interp, word) = unsafe { (&*interp, *out) };
    let value = if b & 1 != 0 {
        Value::num(f64::from_bits(word))
    } else {
        Value::int(word as i64)
    };
    // SAFETY: `ctx` is the live loop context (contract).
    let stored = unsafe { with_key_text(ctx, key, |text| bind_key(interp, slot, text, value)) };
    match stored {
        Some(()) => KERNEL_ELEM_OK,
        None => KERNEL_ELEM_DECLINE,
    }
}

/// `nqp::bindkey`'s store of `value` under `text` into the hash local
/// `slot` holds: `None` (nothing stored) when it is not an admitted hash.
// Cost: O(m) expected, m = chars of the key; a new key copies its text.
fn bind_key(interp: &Interpreter, slot: u32, text: &str, value: Value) -> Option<()> {
    with_hash(interp, slot, |h| {
        // SAFETY: the audited in-place write `nqp::bindkey` makes
        // (`nqp_ops_str.rs`; value::gc_contents_mut and
        // docs/gc-contents-mut-inventory.md): no borrow into the hash is
        // live across it, and the kernel runs no other code meanwhile.
        let data = unsafe { crate::value::gc_contents_mut(h) };
        match data.map.get_mut(text) {
            Some(v) => *v = value,
            None => {
                data.map.insert(text.to_owned(), value);
            }
        }
        Some(())
    })
}
