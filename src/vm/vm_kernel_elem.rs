//! Array element reads and stores for loop kernels (ADR-19288 D5; campaign B,
//! #19294).
//!
//! A loop kernel runs whole iterations over machine words. A body that reads
//! or writes `@a[$i]` used to decline the kernel outright, so the loop around
//! the access kept paying the interpreter's per-iteration cost (2,000-3,000
//! instructions against rakupp's ~150). These helpers let a kernel do the
//! access itself, through a call, under the kernel's own contract:
//!
//! - **status 0 = OK, 1 = DECLINE.** A declined access reruns its iteration
//!   on the generic path (D5), which is the authority on every shape these
//!   helpers do not serve. There is no error status: nothing here can throw.
//! - **A store checks everything before it writes**, so a DECLINE leaves no
//!   mutation and the rerun sees exactly the state the kernel saw.
//! - **No user code, no polling, no GC allocation.** A read copies a machine
//!   word out of an element; a store writes an `Int`/`Num` value word.
//!
//! The checks are split by when their answer can change:
//!
//! - [`kernel_elem_slot_ok`]: settled by the chunk (the slot is a plain user
//!   `@` lexical the chunk declares, not `our`/`state`, no attribute key). The
//!   kernel's typing asks it once, at compile time.
//! - [`kernel_elem_entry_ok`]: settled by process latches and by-name variable
//!   records (no user `postcircumfix:<[ ]>`, no `$CALLER::`/atomic spoiler; for a store, not
//!   readonly, no `is default`, no constraint, no `:=` pair or alias that
//!   moves the store). Each of them changes only when code runs -- a `BEGIN`,
//!   an `EVAL`, a thread start, a declaration -- and a kernel runs none, so
//!   the kernel asks once per entry for each element slot it touches.
//! - the per-access helpers: what the container holds right now (its kind and
//!   metadata, the index, the element).
//!
//! Every condition mirrors one the interpreter's own fast lanes already rely
//! on: the aggregate `GetLocal` fast path (#19299) plus
//! `Interpreter::index_fast_path_element` for a read, and the lean
//! `IndexAssignLocal` store (`vm_var_assign_element_lean`, #19306) for a
//! store. Those lanes are the generic path's answer for these shapes, so a
//! kernel access equals the generic one whenever it does not decline.

use super::vm_container_lane::LeanLane;
use super::vm_element_type::ElementType;
use super::vm_var_assign_element_lean::LeanStoreNode;
use super::*;

/// The access succeeded.
pub(super) const KERNEL_ELEM_OK: u32 = 0;
/// The access is not one this lane serves; rerun the iteration generically.
pub(super) const KERNEL_ELEM_DECLINE: u32 = 1;

/// Whether local slot `slot` of `code` can be a kernel element slot at all:
/// the chunk-settled half of the conditions.
// Cost: O(1) (memoized per chunk by `local_read_class`).
pub(super) fn kernel_elem_slot_ok(code: &CompiledCode, slot: u32) -> bool {
    code.lean_element_store_slot(slot as usize)
}

/// Whether the kernel about to run may serve element accesses to the `@`
/// local in `slot` (`name_idx` is the store's `IndexAssignLocal` name
/// operand; a read does not consult it). Asked once per kernel entry for each
/// element slot; every answer here stays true until code runs, and a kernel
/// runs none.
// Cost: O(1) expected: a few latch loads, plus a few symbol-keyed probes for a
// store.
pub(super) fn kernel_elem_entry_ok(
    interp: &Interpreter,
    code: &CompiledCode,
    slot: u32,
    name_idx: u32,
    store: bool,
) -> bool {
    let idx = slot as usize;
    if !kernel_elem_slot_ok(code, slot) || idx >= interp.locals.len() {
        return false;
    }
    if !local_read_unspoiled_for(code, idx) || !core_subscript_answers(interp, true) {
        return false;
    }
    let Some(LeanLane {
        guard,
        node: LeanStoreNode::Array(items),
        cell,
    }) = interp.lean_store_slot_lane(idx)
    else {
        return false;
    };
    drop(guard);
    if !store {
        return true;
    }
    let node = crate::gc::Gc::as_ptr(&items) as usize;
    // The variable's constraint and the array's own element type must say the
    // same; each store then checks its value against that type.
    let typed = match interp.lean_store_variable_constraint(code, idx, name_idx) {
        Some(None) => !items.has_type_meta(),
        Some(Some(name)) => {
            items.value_type.as_deref() == Some(name.as_str()) && ElementType::of(&items).is_some()
        }
        None => false,
    };
    typed && interp.lean_store_alias_agrees(code.const_sym(name_idx), node, cell.as_ref())
}

/// The aggregate `GetLocal` fast path's dynamic half for slot `idx`: no
/// atomic variable could answer this name instead of
/// the slot.
// Cost: O(1) (a latch load; a name probe once such a name exists).
pub(super) fn local_read_unspoiled_for(code: &CompiledCode, idx: usize) -> bool {
    crate::local_read_names::slot_is_whole(&code.locals, idx)
}

/// Whether the core subscript answers a kernel's accesses: no user
/// `postcircumfix:<[ ]>` that takes a plain array (`positional`; a kernel
/// serves no other, `array_node_served`) or `postcircumfix:<{ }>`, no `rw`
/// return context, no core-subscript re-entry.
// Cost: O(1) (latch loads).
pub(super) fn core_subscript_answers(interp: &Interpreter, positional: bool) -> bool {
    !(interp.dispatch.skip_postcircumfix_overload
        || interp.rw_return_context
        || if positional {
            !interp.core_subscripts_plain_arrays()
        } else {
            interp.user_subscript_routine_may_answer(false)
        })
}

pub(super) use super::vm_element_cell::array_node_served;
pub(super) use super::vm_kernel_elem_node::with_plain_array_node;

/// The identity of the array node the slot holds, when the lane serves it:
/// the kernel entry compares a stored array against every other element
/// array, so a store never reaches an array the region also reads through
/// another name.
// Cost: O(1).
pub(super) fn kernel_elem_node_id(interp: &Interpreter, slot: u32) -> Option<usize> {
    with_plain_array_node(interp, slot, |items| {
        Some(std::ptr::from_ref(items) as usize)
    })
}

/// The kind of the first element of the slot's array, which a kernel
/// compiles its reads of that array for (a read of another kind declines).
// Cost: O(1).
pub(super) fn kernel_elem_kind_hint(
    interp: &Interpreter,
    slot: u32,
) -> Option<crate::opcode::kernel_slot::SlotKind> {
    use crate::opcode::kernel_slot::SlotKind;
    with_plain_array_node(interp, slot, |items| match items.first()?.view() {
        ValueView::Int(_) => Some(SlotKind::Int),
        ValueView::Num(_) => Some(SlotKind::Num),
        _ => None,
    })
}

/// How many element arrays a loop kernel may read through views (the loop
/// kernel's `MAX_ELEMS`).
pub(super) const ELEM_VIEWS: usize = 8;

/// A read-only array's elements as one loop-kernel run sees them: the slot
/// they belong to and the element slice, resolved once at kernel entry
/// ([`kernel_elem_view`]). `slot == u32::MAX` marks an unused entry.
#[derive(Clone, Copy)]
#[repr(C)]
pub(super) struct ElemView {
    pub(super) slot: u32,
    pub(super) ptr: *const Value,
    pub(super) len: usize,
}

impl ElemView {
    pub(super) const EMPTY: ElemView = ElemView {
        slot: u32::MAX,
        ptr: std::ptr::null(),
        len: 0,
    };
}

/// The view of the slot's array for a kernel run that only reads it.
///
/// The slice stays valid for the whole run: the node is held by the slot
/// (or its binding cell), the region stores into no array it reads under any
/// name (the entry compares node identities), a kernel runs no user code, a
/// sub kernel it calls touches no array, and no second mutator thread exists
/// (`None` once one has: the reads then go through the run's `StoreTable`),
/// so nothing can resize, replace or free it. A
/// poll only reaches the cycle collector, which neither moves nor mutates a
/// reachable node.
// Cost: O(1).
pub(super) fn kernel_elem_view(interp: &Interpreter, slot: u32) -> Option<ElemView> {
    if crate::value::container_lock::multi_mutator_threads_live() {
        return None;
    }
    with_plain_array_node(interp, slot, |items| {
        let elems = items.as_slice();
        Some(ElemView {
            slot,
            ptr: elems.as_ptr(),
            len: elems.len(),
        })
    })
}

/// The element at `index` through the run's views, when `slot` has one and
/// `index` is in range.
///
/// # Safety
/// `views` points to the run's [`ELEM_VIEWS`] entries, each filled by
/// [`kernel_elem_view`] at this kernel entry (or [`ElemView::EMPTY`]).
// Cost: O(v), v <= ELEM_VIEWS = views scanned.
#[inline(always)]
unsafe fn view_element<'a>(views: *const ElemView, slot: u32, index: i64) -> Option<&'a Value> {
    // SAFETY: `views` holds `ELEM_VIEWS` initialized entries (contract).
    let views = unsafe { std::slice::from_raw_parts(views, ELEM_VIEWS) };
    let view = views.iter().find(|v| v.slot == slot)?;
    let i = usize::try_from(index).ok().filter(|&i| i < view.len)?;
    // SAFETY: `i < len`, and the slice is live and unmodified for the whole
    // run (see `kernel_elem_view`).
    Some(unsafe { &*view.ptr.add(i) })
}

/// `@a[$i]` for an element that is a plain `Int`, read through the run's
/// element views. A slot with no view, an index out of range or any other
/// element declines.
///
/// # Safety
/// As [`view_element`]; `out` points to a writable `i64`. The second
/// argument is unused (the helper shares the read signature).
// Cost: O(1).
pub(super) unsafe extern "C" fn kernel_elem_read_int_view(
    views: *const ElemView,
    _unused: *const u8,
    slot: u32,
    index: i64,
    out: *mut i64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    match unsafe { view_element(views, slot, index) }.and_then(Value::as_int) {
        Some(n) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = n };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

/// `@a[$i]` for an element that is a plain `Num`, through the run's views.
///
/// # Safety
/// As [`kernel_elem_read_int_view`], with `out` a writable `f64`.
// Cost: O(1).
pub(super) unsafe extern "C" fn kernel_elem_read_num_view(
    views: *const ElemView,
    _unused: *const u8,
    slot: u32,
    index: i64,
    out: *mut f64,
) -> u32 {
    // SAFETY: see the function's safety contract.
    match unsafe { view_element(views, slot, index) }.and_then(Value::as_num) {
        Some(f) => {
            // SAFETY: `out` is writable (contract).
            unsafe { *out = f };
            KERNEL_ELEM_OK
        }
        None => KERNEL_ELEM_DECLINE,
    }
}

#[cfg(test)]
mod tests {
    use super::super::vm_kernel_elem_store::{
        StoreTable, kernel_elem_read_int_live, kernel_elem_read_num_live, kernel_elem_store_int,
        kernel_elem_store_num,
    };
    use super::*;

    /// The mainline of `src`, with the slot and store name operand of its
    /// first `IndexAssignLocal`.
    fn compile(src: &str) -> (CompiledCode, u32, u32) {
        let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("source parses");
        let (code, _) = crate::compiler::Compiler::new().compile(&stmts);
        let (slot, name_idx) = code
            .ops
            .iter()
            .find_map(|op| match op {
                OpCode::IndexAssignLocal { slot, name_idx, .. } => Some((*slot, *name_idx)),
                _ => None,
            })
            .expect("an element store");
        (code, slot, name_idx)
    }

    /// An interpreter whose root frame holds `value` in every slot of `code`.
    fn interp_with(code: &CompiledCode, slot: u32, value: Value) -> Interpreter {
        let mut interp = Interpreter::new();
        let mut slots = vec![Value::NIL; code.locals.len()];
        slots[slot as usize] = value;
        interp.locals.install_root_frame(&slots);
        interp
    }

    /// Read through the run's views as a kernel entry would resolve them, or
    /// through its store table once another test has started a thread.
    fn read_int(interp: &mut Interpreter, slot: u32, index: i64) -> Option<i64> {
        let mut out = 0i64;
        let status = match kernel_elem_view(interp, slot) {
            Some(view) => {
                let mut views = [ElemView::EMPTY; ELEM_VIEWS];
                views[0] = view;
                // SAFETY: `views` holds `ELEM_VIEWS` entries resolved just now,
                // over an array nothing mutates before the call; `out` is
                // writable.
                unsafe {
                    kernel_elem_read_int_view(
                        views.as_ptr(),
                        std::ptr::null(),
                        slot,
                        index,
                        &mut out,
                    )
                }
            }
            None => store_with(interp, slot, |table| {
                // SAFETY: `table` was built just now; `out` is writable.
                unsafe { kernel_elem_read_int_live(table, std::ptr::null(), slot, index, &mut out) }
            }),
        };
        (status == KERNEL_ELEM_OK).then_some(out)
    }

    fn read_num(interp: &mut Interpreter, slot: u32, index: i64) -> Option<f64> {
        let mut out = 0f64;
        let status = match kernel_elem_view(interp, slot) {
            Some(view) => {
                let mut views = [ElemView::EMPTY; ELEM_VIEWS];
                views[0] = view;
                // SAFETY: as `read_int`.
                unsafe {
                    kernel_elem_read_num_view(
                        views.as_ptr(),
                        std::ptr::null(),
                        slot,
                        index,
                        &mut out,
                    )
                }
            }
            None => store_with(interp, slot, |table| {
                // SAFETY: as `read_int`.
                unsafe { kernel_elem_read_num_live(table, std::ptr::null(), slot, index, &mut out) }
            }),
        };
        (status == KERNEL_ELEM_OK).then_some(out)
    }

    fn store_int(interp: &mut Interpreter, slot: u32, index: i64, value: i64) -> u32 {
        store_with(interp, slot, |table| {
            // SAFETY: `table` was built just now from handles that outlive
            // the call, over an array nothing else touches meanwhile.
            unsafe { kernel_elem_store_int(table, std::ptr::null(), slot, index, value) }
        })
    }

    /// `f` called with the store table a kernel entry would build for
    /// `slot`; a slot holding no served array gets an empty table.
    fn store_with(interp: &Interpreter, slot: u32, f: impl FnOnce(*mut StoreTable) -> u32) -> u32 {
        let mut table = StoreTable::resolve(interp, std::iter::once(slot), std::iter::empty())
            .unwrap_or_default();
        f(&raw mut table)
    }

    fn elements(interp: &Interpreter, slot: u32) -> Vec<Value> {
        match interp.locals[slot as usize].view() {
            ValueView::Array(items, _) => items.items().to_vec(),
            _ => panic!("slot holds an array"),
        }
    }

    const SRC: &str = "my @a = 1, 2; @a[0] = 5;";

    fn plain() -> Value {
        Value::real_array(vec![Value::int(10), Value::num(2.5), Value::str_from("x")])
    }

    #[test]
    fn a_plain_declared_array_slot_qualifies() {
        let (code, slot, name_idx) = compile(SRC);
        assert!(kernel_elem_slot_ok(&code, slot));
        let interp = interp_with(&code, slot, plain());
        // The process latches are shared by every test in this binary (a
        // test elsewhere may have declared an atomic or started a thread), so
        // the positive answer is only required while they are all clear.
        let latches_clear = !crate::local_read_names::any();
        if latches_clear {
            assert!(kernel_elem_entry_ok(&interp, &code, slot, name_idx, false));
            assert!(kernel_elem_entry_ok(&interp, &code, slot, name_idx, true));
        }
        // A slot that holds no array never qualifies, whatever the latches.
        let not_array = interp_with(&code, slot, Value::int(1));
        assert!(!kernel_elem_entry_ok(
            &not_array, &code, slot, name_idx, false
        ));
    }

    #[test]
    fn a_scalar_slot_does_not_qualify() {
        let (stmts, _) = crate::parse_dispatch::parse_source("my $x = 1;").expect("parses");
        let (code, _) = crate::compiler::Compiler::new().compile(&stmts);
        assert!(!kernel_elem_slot_ok(&code, 0));
    }

    #[test]
    fn reads_take_only_an_element_of_the_asked_kind() {
        let (code, slot, _) = compile(SRC);
        let mut interp = interp_with(&code, slot, plain());
        assert_eq!(read_int(&mut interp, slot, 0), Some(10));
        assert_eq!(read_num(&mut interp, slot, 1), Some(2.5));
        // The other kind, a Str, out of range, negative: all declined.
        assert_eq!(read_num(&mut interp, slot, 0), None);
        assert_eq!(read_int(&mut interp, slot, 1), None);
        assert_eq!(read_int(&mut interp, slot, 2), None);
        assert_eq!(read_int(&mut interp, slot, 3), None);
        assert_eq!(read_int(&mut interp, slot, -1), None);
    }

    #[test]
    fn stores_write_in_range_and_append_only() {
        let (code, slot, _) = compile(SRC);
        let mut interp = interp_with(&code, slot, plain());
        assert_eq!(store_int(&mut interp, slot, 1, 7), KERNEL_ELEM_OK);
        // One past the end appends; the next read sees the new length.
        assert_eq!(store_int(&mut interp, slot, 3, 8), KERNEL_ELEM_OK);
        assert_eq!(read_int(&mut interp, slot, 3), Some(8));
        let status = store_with(&interp, slot, |table| {
            // SAFETY: as `store_int`.
            unsafe { kernel_elem_store_num(table, std::ptr::null(), slot, 0, 1.5) }
        });
        assert_eq!(status, KERNEL_ELEM_OK);
        assert_eq!(read_num(&mut interp, slot, 0), Some(1.5));
        let before = elements(&interp, slot);
        // A gap and a negative index decline and change nothing.
        assert_eq!(store_int(&mut interp, slot, 9, 1), KERNEL_ELEM_DECLINE);
        assert_eq!(store_int(&mut interp, slot, -1, 1), KERNEL_ELEM_DECLINE);
        let after = elements(&interp, slot);
        assert_eq!(before.len(), after.len());
        assert_eq!(after.len(), 4);
    }

    #[test]
    fn a_slot_that_no_longer_holds_an_array_declines_every_access() {
        let (code, slot, _) = compile(SRC);
        let mut interp = interp_with(&code, slot, Value::int(3));
        assert_eq!(read_int(&mut interp, slot, 0), None);
        assert_eq!(store_int(&mut interp, slot, 0, 1), KERNEL_ELEM_DECLINE);
        assert!(matches!(
            interp.locals[slot as usize].view(),
            ValueView::Int(3)
        ));
    }

    #[test]
    fn a_list_value_in_the_slot_declines() {
        let (code, slot, _) = compile(SRC);
        let mut interp = interp_with(&code, slot, Value::array(vec![Value::int(1)]));
        assert_eq!(read_int(&mut interp, slot, 0), None);
        assert_eq!(store_int(&mut interp, slot, 0, 1), KERNEL_ELEM_DECLINE);
    }
}
