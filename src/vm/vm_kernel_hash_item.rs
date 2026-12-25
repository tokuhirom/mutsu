//! `%h{$_} = $v` and `%h{$_}++` in a loop kernel over a `Str` list (ADR-19288
//! D5, #7549).
//!
//! A `Str` list loop's variable is the item's index (`K::StrItem`), which a
//! hash element's `++`/`--` (`kernel_hash_incdec_item`) and its plain store
//! consume. The plain store `%h{$k} = 1 for @keys` is the
//! same shape with an assignment instead of a step: the key is the item, read
//! in place from the list the driver holds, and the value a machine `Int` or
//! `Num`. It follows the `vm_kernel_hash` contract -- status 0 = OK, 1 =
//! DECLINE; every check before the write, so a decline mutates nothing; no
//! user code, no polling, no GC allocation -- and stores what the lean
//! `%h{$k} = $v` store (`vm_var_assign_element_lean`) stores for the same
//! hash, key and value.

use super::vm_decimal_key::DecimalKey;
use super::vm_kernel_elem::KERNEL_ELEM_DECLINE;
use super::vm_kernel_hash::{incdec_value, kernel_hash_incdec_int, uncount_value};
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::K;
use super::vm_loop_kernel_undo::{CountKey, UndoLog};
use super::*;

use crate::opcode::OpCode;
use cranelift_codegen::ir::{InstBuilder, MemFlagsData, Value as ClValue, types};

/// `flags` bit of [`kernel_hash_store_item`]: the value word is the bits of a
/// `Num`, not an `Int`.
const STORE_ITEM_NUM: u32 = 1;

/// `%h{$item} = $v`: store `value` (an `Int`, or the bits of a `Num` when
/// `flags` has [`STORE_ITEM_NUM`]) under the key that is item `index` of a
/// `Str` list loop's items. An item that is not a plain `Str` declines, as
/// does every hash or entry shape `vm_kernel_hash`'s keyed store declines.
///
/// # Safety
/// `interp` and `code` are the live interpreter and chunk the kernel entry
/// received, and `kernel_hash_entry_ok` answered true for this slot (as a
/// store) at this kernel entry; `items` points to the list loop's items,
/// which the driver holds alive for the run, and `index` is in range (the
/// loop test bounds the counter by the list's length). No other borrow of
/// the interpreter is live during the call.
// Cost: O(1) expected, plus O(k) to hash the key and copy a new one, k = key
// bytes.
pub(super) unsafe extern "C" fn kernel_hash_store_item(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    slot: u32,
    items: *const Value,
    index: i64,
    value: i64,
    flags: u32,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, item) = unsafe { (&*interp, &*items.add(index as usize)) };
    let ValueView::Str(key) = item.view() else {
        return KERNEL_ELEM_DECLINE;
    };
    let value = if flags & STORE_ITEM_NUM != 0 {
        Value::num(f64::from_bits(value as u64))
    } else {
        Value::int(value)
    };
    super::vm_kernel_hash::store_value_keyed(vm, slot, key.as_str(), value)
}

/// `%h{$w}++` / `--` (pre or post, sunk) keyed by item `index` of a `Str`
/// list loop's items (`flags` bit 0: increment). An item that is not a plain
/// `Str` declines.
///
/// # Safety
/// As `vm_kernel_hash::kernel_hash_store_int`; `items` points to the list loop's items,
/// which the driver holds alive for the run, and `index` is in range (the
/// loop test bounds the counter by the list's length); `undo` points to the
/// run's log, to which no other reference is live.
// Cost: O(1) expected, plus a new key's copy.
pub(super) unsafe extern "C" fn kernel_hash_incdec_item(
    interp: *mut Interpreter,
    undo: *mut UndoLog,
    slot: u32,
    items: *const Value,
    index: i64,
    flags: u32,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, undo, item) = unsafe { (&*interp, &mut *undo, &*items.add(index as usize)) };
    let logged = CountKey::Item(index);
    match item.view() {
        ValueView::Str(key) => incdec_value(vm, slot, key.as_str(), flags & 1 != 0, undo, logged),
        _ => KERNEL_ELEM_DECLINE,
    }
}

/// Take back one logged step of an element of the hash in `slot`; `items` is
/// the list the loop runs over.
// Cost: O(1) expected.
pub(super) fn uncount(
    vm: &Interpreter,
    slot: u32,
    key: CountKey,
    items: &[Value],
    step: (bool, bool),
) {
    match key {
        CountKey::Int(n) => uncount_value(vm, slot, DecimalKey::of(n).as_str(), step),
        CountKey::Item(i) => {
            if let Some(ValueView::Str(key)) = items.get(i as usize).map(Value::view) {
                uncount_value(vm, slot, key.as_str(), step);
            }
        }
    }
}

impl Em<'_, '_> {
    /// `%h{key}++` / `--` (pre or post: the value is sunk) on the stored hash
    /// in `slot`, keyed by a `Str` list item (`K::StrItem`, `key` its index)
    /// or an Int.
    pub(super) fn hash_incdec(&mut self, op: &OpCode, slot: u32, key: ClValue, key_kind: K) {
        let increment = matches!(
            op,
            OpCode::PreIncrementIndex(..) | OpCode::PostIncrementIndex(..)
        );
        let (interp, _) = self.elem_ptrs();
        let undo = self
            .b
            .ins()
            .iadd_imm_s(self.ctxp, self.elem.undo_offset as i64);
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let flags = self.b.ins().iconst(types::I32, increment as i64);
        let call = if key_kind == K::StrItem {
            let items = self.b.ins().load(
                self.ptr,
                MemFlagsData::trusted(),
                self.ctxp,
                self.elem.items_offset,
            );
            let f = self.b.ins().iconst(
                self.ptr,
                kernel_hash_incdec_item as *const () as usize as i64,
            );
            self.b.ins().call_indirect(
                self.elem.incdec_item,
                f,
                &[interp, undo, slot_v, items, key, flags],
            )
        } else {
            let f = self.b.ins().iconst(
                self.ptr,
                kernel_hash_incdec_int as *const () as usize as i64,
            );
            self.b
                .ins()
                .call_indirect(self.elem.incdec_int, f, &[interp, undo, slot_v, key, flags])
        };
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }

    /// `%h{$_} = value` for the stored hash in `slot`, keyed by a `Str` list
    /// item (`K::StrItem`, `index` its position); a decline bails.
    pub(super) fn hash_store_item(&mut self, slot: u32, index: ClValue, value: ClValue, k: K) {
        let (interp, code) = self.elem_ptrs();
        let items = self.b.ins().load(
            self.ptr,
            MemFlagsData::trusted(),
            self.ctxp,
            self.elem.items_offset,
        );
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let (word, flags) = if k == K::Int {
            (value, 0)
        } else {
            let bits = self.b.ins().bitcast(types::I64, MemFlagsData::new(), value);
            (bits, STORE_ITEM_NUM)
        };
        let flags = self.b.ins().iconst(types::I32, i64::from(flags));
        let f = self.b.ins().iconst(
            self.ptr,
            kernel_hash_store_item as *const () as usize as i64,
        );
        let call = self.b.ins().call_indirect(
            self.elem.store_item,
            f,
            &[interp, code, slot_v, items, index, word, flags],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }
}
