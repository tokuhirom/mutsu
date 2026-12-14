//! Captured-variable reads for loop kernels (#18274, bench-threads).
//!
//! A loop kernel (ADR-19288 D5) used to decline any region that read a
//! closure's captured variable -- `$s += @alias[$i +& 255] + $sref` in a
//! `start` block -- so the loop paid the interpreter's per-iteration cost
//! (~1,500-2,200 instructions) instead of the kernel's (~30). These helpers
//! let a kernel do the read itself, through a call on every iteration, under
//! the kernel element helpers' contract (`vm_kernel_elem`):
//!
//! - **status 0 = OK, 1 = DECLINE.** A declined read reruns its iteration on
//!   the generic path, the authority on every shape served here.
//! - **The cell is read on every iteration**, exactly as `GetUpvalue` /
//!   `IndexUpvalue` read it: a write another thread makes to the captured
//!   variable is seen by the next read, as it is on the generic path. No
//!   value is hoisted out of the loop.
//! - **No user code, no polling, no GC allocation.** A read copies an `Int`
//!   out of the cell or out of a plain array element; every shape that could
//!   reach user code (a lazy thunk, a `Proxy`, a user
//!   `postcircumfix:<[ ]>`, a typed or defaulted miss) declines first.
//!
//! Each helper answers exactly what the interpreter op answers in the case it
//! serves, by asking the same functions the op asks
//! (`exec_get_upvalue_op`'s cell read, `exec_index_upvalue_op`'s snapshot and
//! `plain_positional_element`).

use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::*;

impl Interpreter {
    /// The value `GetUpvalue { index }` reads, when it reads one without
    /// running anything: the captured cell's value, or the captured plain
    /// value. `None` for every shape the op's general path must answer.
    // Cost: O(1) (one cell read).
    fn kernel_upvalue_value(&self, index: u32) -> Option<Value> {
        if !self.lexicals.escaping_our_lexical_names.is_empty() {
            return None;
        }
        let v = self.upvalues.get(index as usize)?.as_ref()?;
        let val = if v.is_container_ref() {
            v.deref_clone()
        } else {
            v.clone()
        };
        if val.is_lazy_thunk_value() || val.is_proxy_value() {
            return None;
        }
        Some(val.into_deref())
    }
}

/// Whether a kernel about to run may serve captured arrays' element reads:
/// the core subscript answers them (no `rw` return context, no core-subscript
/// re-entry, no user `postcircumfix:<[ ]>` candidate). Each answer changes
/// only when code runs -- a declaration, an `EVAL`, a call returning `is rw`
/// -- and a kernel runs none, so the kernel asks once per entry.
// Cost: O(1) expected (a function-table probe).
pub(super) fn upvalue_index_entry_ok(interp: &Interpreter) -> bool {
    !(interp.rw_return_context
        || interp.dispatch.skip_postcircumfix_overload
        || interp.user_subscript_routine_may_answer(true))
}

/// `GetUpvalue { index }` (`slot` = the upvalue index) for a captured value
/// that is a plain `Int`; `_key` is unused.
///
/// # Safety
/// `interp` is the live interpreter the kernel entry received; `out` points to
/// a writable `i64`. No other borrow of the interpreter is live during the
/// call.
// Cost: O(1), one cell read.
pub(super) unsafe extern "C" fn kernel_upvalue_read_int(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    slot: u32,
    _key: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let vm = unsafe { &*interp };
    // The common read: a captured cell whose value is a published
    // payload-free word, read with one atomic load and no lock, as
    // `deref_clone` reads it first (ADR-8069 §2 D1). An `Int` is the same
    // value itemized or not. Cells publish their word only once a second
    // mutator thread exists (`cell_publish`), so before that the general read
    // below is the one that answers.
    if crate::value::container_lock::multi_mutator_threads_live()
        && vm.lexicals.escaping_our_lexical_names.is_empty()
        && let Some(Some(v)) = vm.upvalues.get(slot as usize)
        && let ValueView::ContainerRef(cell) = v.view()
        && let Some(published) = cell.published_value()
        && let ValueView::Int(n) = published.view()
    {
        // SAFETY: `out` is writable (contract).
        unsafe { *out = n };
        return KERNEL_ELEM_OK;
    }
    match vm.kernel_upvalue_value(slot).as_ref().map(Value::view) {
        Some(ValueView::Int(n)) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = n };
            KERNEL_ELEM_OK
        }
        _ => KERNEL_ELEM_DECLINE,
    }
}

/// `GetLexFree { slot }` of a scalar whose slot's binding holds a plain
/// `Int`: the value the op's filled-slot read answers. The op's guards
/// (`lex_free_slot_served`) were checked at kernel entry: each changes only
/// when code runs, and a kernel runs none. The binding is fixed for the call,
/// so what is left per iteration is the cell read, which sees another
/// thread's write as the op's read does. Any other content declines, and the
/// generic op answers.
///
/// # Safety
/// As [`kernel_upvalue_read_int`].
// Cost: O(1), one cell read.
pub(super) unsafe extern "C" fn kernel_lex_free_read_int(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    slot: u32,
    _key: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let vm = unsafe { &*interp };
    let Some(binding) = vm.locals.get(slot as usize) else {
        return KERNEL_ELEM_DECLINE;
    };
    let n = match binding.view() {
        // A read-only parameter the alias holds as a plain value.
        ValueView::Int(n) => n,
        ValueView::ContainerRef(cell) => {
            // `deref_clone`'s read without the clone: the published word once
            // a second mutator thread exists (a payload-free `Int` is
            // published), else the slot under its mutex. An `Int` reads the
            // same itemized or not.
            if let Some(published) = cell.published_value() {
                match published.view() {
                    ValueView::Int(n) => n,
                    _ => return KERNEL_ELEM_DECLINE,
                }
            } else {
                let guard = cell.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
                match guard.view() {
                    ValueView::Int(n) => n,
                    _ => return KERNEL_ELEM_DECLINE,
                }
            }
        }
        _ => return KERNEL_ELEM_DECLINE,
    };
    // SAFETY: `out` is writable (contract).
    unsafe { *out = n };
    KERNEL_ELEM_OK
}

/// `IndexUpvalue { index }` (`slot` = the upvalue index) with the `Int`
/// subscript `key`, for an element that is a plain `Int`: the captured cell's
/// published snapshot when it has one (as the op reads it), else a plain
/// positional read of the captured array.
///
/// # Safety
/// As [`kernel_upvalue_read_int`].
// Cost: O(1), one snapshot or cell read and one element read.
pub(super) unsafe extern "C" fn kernel_upvalue_index_read_int(
    interp: *mut Interpreter,
    _code: *const CompiledCode,
    slot: u32,
    key: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let vm = unsafe { &*interp };
    // The subscript-dispatch conditions were checked at the kernel's entry
    // (`upvalue_index_entry_ok`), and nothing the kernel runs changes them.
    let elem = match vm.with_shared_upvalue_cell(slot, |cell| cell.snapshot_element(key)) {
        Some(elem) => elem,
        None => {
            let Some(target) = vm.kernel_upvalue_value(slot) else {
                return KERNEL_ELEM_DECLINE;
            };
            let Some(elem) = Interpreter::plain_positional_element(&target, &Value::int(key))
            else {
                return KERNEL_ELEM_DECLINE;
            };
            // The op's unfused read counts itself, so a read-mostly array
            // shared across threads earns a snapshot; so does this one.
            vm.with_shared_upvalue_cell(slot, |cell| {
                cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Array);
                Some(())
            });
            elem
        }
    };
    match elem.view() {
        ValueView::Int(n) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = n };
            KERNEL_ELEM_OK
        }
        _ => KERNEL_ELEM_DECLINE,
    }
}

/// `@name[$index] = $value` (`IndexAssignExprNamed`, `slot` = the name
/// constant) for a plain `Int` value, through the shared in-range store the
/// op itself tries first (`try_shared_in_range_store`, ADR-18752): a celled
/// `@name` that several threads share, an in-range index. That store either
/// writes or leaves everything as it was, so a decline here mutates nothing.
///
/// # Safety
/// `interp` and `code` are the live interpreter and chunk the kernel entry
/// received. No other borrow of the interpreter is live during the call.
// Cost: O(1), one stripe pair and one word store.
pub(super) unsafe extern "C" fn kernel_named_shared_store_int(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    slot: u32,
    index: i64,
    value: i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, code) = unsafe { (&mut *interp, &*code) };
    // A package-qualified `@Pkg::name` persists through the package store,
    // which this store is blind to.
    if crate::qualified::is_package_array(code.const_sym(slot)) {
        return KERNEL_ELEM_DECLINE;
    }
    let Ok(index) = usize::try_from(index) else {
        return KERNEL_ELEM_DECLINE;
    };
    if vm.shared_in_range_store_word(code, slot, None, index, &Value::int(value)) {
        KERNEL_ELEM_OK
    } else {
        KERNEL_ELEM_DECLINE
    }
}
