//! Append-only `Str` slots for loop kernels (ADR-19681, on ADR-19288 D5).
//!
//! `for ^n { $s ~= 'x' }` kept the loop on the interpreter: a kernel carried
//! only `Int`/`Num` slots, so every iteration paid the loop driver, a JIT body
//! re-entry and the fused `~=` opcode's gates (~1,090 instructions against
//! rakupp's few dozen, #19681). A kernel now carries a `Str` slot the region
//! only appends literals to:
//!
//! - **The string stays in its local slot.** The kernel's machine word for it
//!   is the buffer's byte length (`SlotKind::StrLen`), and [`kernel_str_append`]
//!   pushes the literal into the slot's buffer, in place when the slot holds it
//!   alone, as `OpCode::ConcatAssignLocal` does.
//! - **The gates the opcode asks per append are asked once, at entry**
//!   ([`Interpreter::kernel_str_slot_ok`]): they are latches, chunk metadata
//!   and the env binding of the name, and each changes only when code runs; a
//!   kernel runs none.
//! - **A bail undoes the iteration's appends by truncation.** The length word
//!   is snapshotted at each iteration start like any carried word; the entry
//!   truncates the buffer back to it ([`Value::truncate_str_to`]). Only a
//!   literal whose join cannot compose is admitted
//!   ([`str_append_const`]), so the bytes before the join
//!   are untouched and the prefix is exactly the earlier string.

use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::vm_loop_kernel_compile::LoopCtx;
use super::*;
use crate::value::StrAppendPlan;
use std::borrow::Cow;

impl Interpreter {
    /// Whether the loop kernel about to run may append in place to the `Str`
    /// in local `slot`: the gates `OpCode::ConcatAssignLocal`'s in-place path
    /// asks per append, for a slot without an env mirror (whose store would
    /// also write the mirror) and that is not an attribute's.
    ///
    /// An `Int` appended to the slot (`$s ~= $i`) is stringified by the
    /// built-in decimal formatting only while no user `^find_method` exists,
    /// which `infix:<~>`'s plain-operand path also asks; the latch is asked
    /// here for every `Str` slot rather than per append kind (#19751).
    // Cost: O(1), as `concat_in_place_gates`.
    pub(super) fn kernel_str_slot_ok(&self, code: &CompiledCode, slot: u32) -> bool {
        code.local_attr_key(slot as usize).is_none()
            && !crate::runtime::find_method_intercept::any_user_find_method()
            && matches!(self.concat_in_place_gates(code, slot as usize), Some(None))
    }

    /// Undo the appends a bailed kernel iteration made to the `Str` in local
    /// `slot`, cutting it back to `len` bytes.
    // Cost: O(1) for the slot's own buffer.
    pub(super) fn kernel_str_rollback(&mut self, slot: u32, len: u64) {
        if let Some(v) = self.locals.get_mut(slot as usize) {
            let undone = v.truncate_str_to(len as usize);
            debug_assert!(undone, "kernel Str slot rollback past its buffer");
        }
    }
}

/// The buffer of an append-only `Str` slot that a kernel run has moved out of
/// the slot (ADR-19681 D6).
///
/// `Arc::get_mut` locks the weak count with a compare-exchange, and on a
/// one-byte append that single serializing instruction costs more than
/// everything else. So the run asks it once: the first append moves the
/// slot's flat buffer out (`Value::take_unique_flat_str`, which leaves the
/// slot an empty `Str`), and every later append to that slot is a plain
/// `String` push on the buffer held here. Nothing is `unsafe`: if anything
/// read the slot while the buffer is out, it would see `""`, not freed
/// memory, and the put-back would notice (`Value::restore_taken_str`).
///
/// The buffer goes back into its slot at every point where anything but the
/// region could look at the slot: the run's end (normal or bailed, before
/// the rollback), every poll, and every append the held buffer cannot serve
/// (another slot, an unexpected length), before the general path runs.
pub(crate) struct HeldStr {
    /// The local slot the buffer belongs to; `u32::MAX` when none is held.
    pub(super) slot: u32,
    buf: String,
}

impl HeldStr {
    /// Nothing held: every run's context starts with this.
    pub(super) const NONE: HeldStr = HeldStr {
        slot: u32::MAX,
        buf: String::new(),
    };

    /// Move the held buffer, if any, back into its slot.
    // Cost: O(1).
    #[inline]
    pub(super) fn put_back(&mut self, vm: &mut Interpreter) {
        if self.slot == u32::MAX {
            return;
        }
        let slot = std::mem::replace(&mut self.slot, u32::MAX);
        let buf = std::mem::take(&mut self.buf);
        match vm.locals.get_mut(slot as usize) {
            Some(v) => v.restore_taken_str(buf),
            None => debug_assert!(false, "a held Str buffer's slot is gone"),
        }
    }
}

/// `$s ~= "lit"`: push the run's code's constant `index` onto the `Str` in
/// local `slot`, which the kernel knows to be `len` bytes long. Declines with
/// no mutation when the slot no longer holds a `Str` of that length or the
/// constant is not a `Str`. A literal of at most [`SHORT_LIT_MAX`] bytes
/// goes through [`kernel_str_append_short`] instead.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the live loop context of the
/// kernel run making the call, `kernel_str_slot_ok` answered true for this
/// slot at the run's entry, and no other borrow of either is live during the
/// call.
// Cost: amortized O(m), m = the constant's bytes.
pub(super) unsafe extern "C" fn kernel_str_append(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    index: i64,
    len: i64,
) -> u32 {
    // SAFETY: see the function's safety contract; `ctx.code` is the chunk
    // the run's entry received, live for the whole run.
    let (vm, ctx) = unsafe { (&mut *interp, &mut *ctx) };
    let code = unsafe { &*ctx.code };
    let Some(ValueView::Str(suffix)) = code.constants.get(index as usize).map(Value::view) else {
        return KERNEL_ELEM_DECLINE;
    };
    kernel_str_push(vm, &mut ctx.str_held, slot, &suffix, len)
}

/// The longest literal [`kernel_str_append_short`] carries in its immediate:
/// the low 7 bytes of the word hold the text, the top byte its length.
pub(super) const SHORT_LIT_MAX: usize = 7;

/// The immediate [`kernel_str_append_short`] decodes for `text`, when it is
/// at most [`SHORT_LIT_MAX`] bytes long.
// Cost: O(1).
pub(super) fn pack_short_lit(text: &str) -> Option<i64> {
    let bytes = text.as_bytes();
    if bytes.len() > SHORT_LIT_MAX {
        return None;
    }
    let mut word = [0u8; 8];
    word[..bytes.len()].copy_from_slice(bytes);
    word[7] = bytes.len() as u8;
    Some(i64::from_le_bytes(word))
}

/// [`kernel_str_append`] for a literal packed into the call's immediate by
/// [`pack_short_lit`]: the text arrives in a register, so the constant pool
/// is not read and no `Str` view of the constant is built per append.
///
/// # Safety
/// As [`kernel_str_append`], and `packed` is [`pack_short_lit`]'s word for a
/// literal the kernel compile admitted ([`str_append_const`]).
// Cost: amortized O(m), m = the literal's bytes (at most 7).
pub(super) unsafe extern "C" fn kernel_str_append_short(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    packed: i64,
    len: i64,
) -> u32 {
    // SAFETY: see the function's safety contract; only the loop context is
    // borrowed here, the interpreter not at all.
    let held = unsafe { &mut (*ctx).str_held };
    // The steady state: the run holds this slot's buffer, and it has room
    // for the whole word. The word is stored as it is, the text in its low
    // `n` bytes, and the length grows by `n` only; the rest of the word lands
    // in spare capacity, which is not part of the string. No register needs
    // saving and no `memcpy` is called on this path.
    if held.slot == slot
        && held.buf.len() as i64 == len
        && held.buf.capacity() - held.buf.len() >= std::mem::size_of::<i64>()
    {
        let word = packed.to_le_bytes();
        let n = (word[7] as usize).min(SHORT_LIT_MAX);
        // SAFETY: the buffer has at least 8 bytes of spare capacity, so the
        // unaligned 8-byte store stays inside its allocation; `pack_short_lit`
        // copied a whole `&str` of `n` bytes into `word[..n]`, so the `n`
        // bytes the new length takes in are valid UTF-8 and the `String`
        // stays valid.
        unsafe {
            let bytes = held.buf.as_mut_vec();
            let end = bytes.len();
            bytes
                .as_mut_ptr()
                .add(end)
                .cast::<[u8; 8]>()
                .write_unaligned(word);
            bytes.set_len(end + n);
        }
        return KERNEL_ELEM_OK;
    }
    // SAFETY: the caller's contract, passed on unchanged.
    unsafe { kernel_str_append_short_slow(interp, ctx, slot, packed, len) }
}

/// [`kernel_str_append_short`] when its fast path does not apply: the run
/// does not hold this slot's buffer, or the buffer must grow.
///
/// # Safety
/// As [`kernel_str_append_short`].
// Cost: amortized O(m), m = the literal's bytes (at most 7); O(n) once when
// the slot's buffer is shared or a strand list, n = bytes already held.
#[cold]
#[inline(never)]
unsafe extern "C" fn kernel_str_append_short_slow(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    packed: i64,
    len: i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, ctx) = unsafe { (&mut *interp, &mut *ctx) };
    let word = packed.to_le_bytes();
    let n = (word[7] as usize).min(SHORT_LIT_MAX);
    // SAFETY: `pack_short_lit` copied the whole of a `&str` of `n` bytes
    // into `word[..n]`, so those bytes are valid UTF-8.
    let text = unsafe { std::str::from_utf8_unchecked(&word[..n]) };
    kernel_str_push(vm, &mut ctx.str_held, slot, text, len)
}

/// Push the admitted literal `text` onto the `Str` in local `slot`, which the
/// kernel knows to be `len` bytes long; declines with no mutation otherwise.
// Cost: amortized O(m), m = bytes of `text`; O(n) once when the slot's
// buffer is shared or a strand list, n = bytes already held.
#[inline(always)]
fn kernel_str_push(
    vm: &mut Interpreter,
    held: &mut HeldStr,
    slot: u32,
    text: &str,
    len: i64,
) -> u32 {
    // The steady state: the run already holds this slot's buffer.
    if held.slot == slot && held.buf.len() as i64 == len {
        crate::value::append_direct(&mut held.buf, text);
        return KERNEL_ELEM_OK;
    }
    kernel_str_take(vm, held, slot, text, len)
}

/// [`kernel_str_push`] when the run does not hold this slot's buffer: put
/// back whatever it holds, then take this slot's buffer when the slot holds
/// a flat one of the expected length alone, or append through the general
/// path.
// Cost: amortized O(m), m = bytes of `text`; O(n) when the buffer is copied,
// n = bytes already held.
#[cold]
#[inline(never)]
fn kernel_str_take(
    vm: &mut Interpreter,
    held: &mut HeldStr,
    slot: u32,
    text: &str,
    len: i64,
) -> u32 {
    held.put_back(vm);
    let Some(v) = vm.locals.get_mut(slot as usize) else {
        return KERNEL_ELEM_DECLINE;
    };
    if let Some(mut buf) = v.take_unique_flat_str(len as usize) {
        crate::value::append_direct(&mut buf, text);
        *held = HeldStr { slot, buf };
        return KERNEL_ELEM_OK;
    }
    if !matches!(v.view(), ValueView::Str(s) if s.len() as i64 == len) {
        return KERNEL_ELEM_DECLINE;
    }
    // Admitted literals append unchanged (`str_append_const`), which is the
    // plan `StrAppendPlan::for_suffix` gives them; built directly, the
    // per-append classification is skipped. The copy this makes is unique,
    // so the next append takes it.
    let plan = StrAppendPlan::Direct(Cow::Borrowed(text));
    if !v.try_append_str_nfc_in_place(&plan) {
        let lhs = std::mem::replace(v, Value::NIL);
        *v = lhs.str_appended_nfc(&plan);
    }
    KERNEL_ELEM_OK
}

/// The byte length of constant `idx` when it is a `Str` that a kernel may
/// append to an append-only `Str` slot: one whose append is a plain push
/// ([`StrAppendPlan::Direct`] with the text unchanged), so the join cannot
/// compose and truncating to the earlier length undoes it exactly.
///
/// [`StrAppendPlan::Direct`]: crate::value::StrAppendPlan::Direct
// Cost: O(m), m = the constant's length; once per kernel compile.
pub(super) fn str_append_const(code: &CompiledCode, idx: u32) -> Option<usize> {
    let ValueView::Str(s) = code.constants.get(idx as usize)?.view() else {
        return None;
    };
    let text: &str = &s;
    match crate::value::StrAppendPlan::for_suffix(text) {
        crate::value::StrAppendPlan::Direct(std::borrow::Cow::Borrowed(_)) => Some(text.len()),
        _ => None,
    }
}

/// How a kernel emits the append of admitted constant `idx`: the literal's
/// byte length (what the length word moves by), the helper to call and its
/// immediate — the packed text for a short literal, the constant's index
/// otherwise.
// Cost: O(m), m = the constant's length; once per kernel compile.
pub(super) fn str_append_call(code: &CompiledCode, idx: u32) -> Option<(usize, usize, i64)> {
    let added = str_append_const(code, idx)?;
    let ValueView::Str(s) = code.constants.get(idx as usize)?.view() else {
        return None;
    };
    Some(match pack_short_lit(&s) {
        Some(packed) => (added, kernel_str_append_short as *const () as usize, packed),
        None => (added, kernel_str_append as *const () as usize, idx as i64),
    })
}

/// The typing of `ConcatAssignLocal(slot, _)` with `rhs` on the stack:
/// admitted (`Some`) when `slot` is an append-only `Str` slot of the region
/// (`SlotKind::StrLen`; a loop variable never is one) and `rhs` is
///
/// - a literal [`str_append_const`] admits (`$s ~= 'x'`),
/// - an `Int` (`$s ~= $i`: its decimal text, ASCII, never composes),
/// - an interpolation of admitted literals around an `Int` (`"k$i"`,
///   `"<$i>"`), appended piece by piece, or
/// - another append-only `Str` slot (`$s ~= $sep`), whose text the helper
///   checks per append ([`kernel_str_append_slot`]) (#19751).
// Cost: O(log s + m), s = slots the region touches, m = the literals' length.
pub(super) fn append_typed(
    code: &CompiledCode,
    slot_kind: &std::collections::BTreeMap<u32, crate::opcode::kernel_slot::SlotKind>,
    slot: u32,
    rhs: super::vm_loop_kernel_types::K,
) -> Option<()> {
    use super::vm_loop_kernel_types::K;
    use crate::opcode::kernel_slot::SlotKind;
    let str_slot = |s: u32| slot_kind.get(&s) == Some(&SlotKind::StrLen);
    let lit = |c: u32| str_append_const(code, c).is_some();
    let ok = str_slot(slot)
        && match rhs {
            K::StrConst(c) | K::IntKey(c) => lit(c),
            K::Int => true,
            K::IntWrap(a, b) => lit(a) && lit(b),
            K::StrSlot(src) => src != slot && str_slot(src),
            _ => false,
        };
    ok.then_some(())
}

/// The typing of `StringConcat(n)`: `"k$i"` (`n` = 2) is `K::IntKey`, a hash
/// key or an append; `"<$i>"` (`n` = 3) is `K::IntWrap`, an append only.
/// Any other interpolation declines.
// Cost: O(1).
pub(super) fn interpolation_typed(
    stack: &mut Vec<super::vm_loop_kernel_types::K>,
    n: u32,
) -> Option<super::vm_loop_kernel_types::K> {
    use super::vm_loop_kernel_types::K;
    let suffix = if n == 3 {
        let K::StrConst(b) = stack.pop()? else {
            return None;
        };
        Some(b)
    } else {
        None
    };
    let (K::Int, K::StrConst(a)) = (stack.pop()?, stack.pop()?) else {
        return None;
    };
    Some(match suffix {
        Some(b) => K::IntWrap(a, b),
        None => K::IntKey(a),
    })
}

/// `$s ~= $i`: push the decimal text of `value` onto the `Str` in local
/// `slot`, which the kernel knows to be `len` bytes long. Answers the new
/// byte length, or `-1` (decline, nothing appended) when the slot no longer
/// holds a `Str` of that length. The text is formatted by the same
/// `IntDecimal` that `infix:<~>` uses; the kernel entry checked that no user
/// `^find_method` could stringify an `Int` differently
/// ([`Interpreter::kernel_str_slot_ok`]).
///
/// # Safety
/// As [`kernel_str_append`].
// Cost: amortized O(d), d = decimal digits of `value`.
pub(super) unsafe extern "C" fn kernel_str_append_int(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    value: i64,
    len: i64,
) -> i64 {
    // SAFETY: see the function's safety contract.
    let (vm, ctx) = unsafe { (&mut *interp, &mut *ctx) };
    let digits = crate::builtins::str_prim::IntDecimal::of(value);
    let text = digits.as_str();
    if kernel_str_push(vm, &mut ctx.str_held, slot, text, len) != KERNEL_ELEM_OK {
        return -1;
    }
    len + text.len() as i64
}

/// `$s ~= $sep`: push the text of the append-only `Str` slot `src` onto the
/// `Str` in local `slot`, which the kernel knows to be `len` bytes long.
/// Answers the new byte length, or `-1` (decline, nothing appended) when
/// either slot no longer holds a `Str` as expected or the text's append could
/// compose with the text before it (a combining first character): only a
/// non-composing append is undone exactly by the bail's truncation.
///
/// # Safety
/// As [`kernel_str_append`].
// Cost: amortized O(m), m = bytes of `src`'s text; O(n) once when the run
// held `src`'s own buffer, n = its bytes.
pub(super) unsafe extern "C" fn kernel_str_append_slot(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    src: i64,
    len: i64,
) -> i64 {
    // SAFETY: see the function's safety contract.
    let (vm, ctx) = unsafe { (&mut *interp, &mut *ctx) };
    let src = src as u32;
    // A buffer the run holds leaves its slot an empty `Str`: put it back
    // before reading the slot.
    if ctx.str_held.slot == src {
        ctx.str_held.put_back(vm);
    }
    // A second holder of the text (a refcount, not a copy), so the slot's
    // value can be read while `vm` is borrowed for the push.
    let Some(text) = vm.locals.get(src as usize).cloned() else {
        return -1;
    };
    let Some(body) = text.as_str_body() else {
        return -1;
    };
    let text: &str = body.as_str();
    if !matches!(
        StrAppendPlan::for_suffix(text),
        StrAppendPlan::Direct(Cow::Borrowed(_))
    ) {
        return -1;
    }
    if kernel_str_push(vm, &mut ctx.str_held, slot, text, len) != KERNEL_ELEM_OK {
        return -1;
    }
    len + text.len() as i64
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn short_literals_pack_into_the_immediate() {
        for text in ["", "x", "ab", "é☃é", "abcdefg"] {
            let word = pack_short_lit(text).unwrap().to_le_bytes();
            let n = word[7] as usize;
            assert_eq!(&word[..n], text.as_bytes());
        }
        assert_eq!(pack_short_lit("abcdefgh"), None);
    }
}
