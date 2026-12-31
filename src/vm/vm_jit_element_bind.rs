//! The JIT shim for an element bind statement, `$d[$i] := &f;` (#17429).
//!
//! The statement compiles to `IndexBindValue`, which packs the bound value and
//! its source names into a marker pair, `IndexAssignLocal`, which takes the
//! marker apart, and `SinkPopAssign`, which drops the answer. A bind of a
//! code variable has a `WrapVarRef` and the `LoadConst` of its source names in
//! front, which only tell the bind where the value came from. The shim runs
//! the statement as one call: the value goes into the element, with no
//! marker, no reference box and no answer built.
//!
//! It serves what the slot lane of the store
//! (`Interpreter::try_fast_slot_array_element_store`) serves, through the same
//! parts, and asks on its own what the layers in front of that lane ask. For
//! anything else it touches nothing and runs the ops one by one through
//! `step`, so it adds no semantics of its own.

use super::vm_jit::JIT_STATUS_OK;
use super::*;

/// How many ops from `i` on are one element bind statement for
/// [`element_bind_sunk`], or `None`.
// Cost: O(1).
pub(super) fn element_bind_at(code: &CompiledCode, i: usize, end: usize) -> Option<usize> {
    let ops = code.ops.get(i..end)?;
    let len = match ops.first()? {
        OpCode::IndexBindValue => 3,
        OpCode::WrapVarRef { slot, .. }
            if *slot != u32::MAX && matches!(ops.get(1), Some(OpCode::LoadConst(_))) =>
        {
            5
        }
        _ => return None,
    };
    matches!(
        ops.get(len - 3..len)?,
        [
            OpCode::IndexBindValue,
            OpCode::IndexAssignLocal {
                is_positional: true,
                index_first: true,
                concat_append: false,
                element_share: false,
                held_key: None,
                ..
            },
            OpCode::SinkPopAssign
        ]
    )
    .then_some(len)
}

/// `extern "C"` shim: the element bind statement at `op_idx`
/// ([`element_bind_at`]).
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(d) for a served bind, d = env depth; the generic ops' cost otherwise.
pub(super) unsafe extern "C" fn element_bind_sunk(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    let at = op_idx as usize;
    let len = {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        let len = element_bind_at(chunk, at, chunk.ops.len()).unwrap_or(1);
        if vm.try_bind_slot_element(chunk, at, len) {
            // What the `SinkPopAssign` arm does, with no answer to drop.
            vm.sync_source_line(chunk, at + len - 1);
            vm.topic_state.container_ref_var = None;
            return JIT_STATUS_OK;
        }
        len
    };
    for op in 0..len as u32 {
        // SAFETY: the same pointers, passed on unchanged, for each op in turn.
        let status = unsafe { super::vm_jit_helpers::step(interp, code, op_idx + op, fns) };
        if status != JIT_STATUS_OK {
            return status;
        }
    }
    JIT_STATUS_OK
}

/// The most new slots one bind on this lane may add to its array.
const MAX_GROWTH: usize = 1 << 16;

impl Interpreter {
    /// Run the element bind statement of `len` ops at `at` on the slot lane.
    /// `false`, with nothing touched, for a shape the lane does not serve.
    // Cost: O(d), d = env depth.
    fn try_bind_slot_element(&mut self, code: &CompiledCode, at: usize, len: usize) -> bool {
        let depth = self.stack.len();
        // `[index, value]`, with the source names on top once they are loaded.
        let operands = if len == 3 { 3 } else { 2 };
        if len < 3 || depth < operands {
            return false;
        }
        let Some(OpCode::IndexAssignLocal { slot, name_idx, .. }) = code.ops.get(at + len - 2)
        else {
            return false;
        };
        let ValueView::Int(index) = self.stack[depth - operands].view() else {
            return false;
        };
        let Ok(index) = usize::try_from(index) else {
            return false;
        };
        // A user `postcircumfix` decides which element is addressed.
        if self.user_subscript_routine_may_answer(true)
            || code.compound_store_at(at + len - 2).is_some()
        {
            return false;
        }
        let value = &self.stack[depth - operands + 1];
        let bound = match &code.ops[at] {
            OpCode::WrapVarRef { name_idx, slot, .. } => {
                let source = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                // The variable holds the code object itself, not a cell.
                let holds_code = matches!(value.view(), ValueView::Sub(_))
                    && self
                        .locals
                        .get(*slot as usize)
                        .is_some_and(|held| matches!(held.view(), ValueView::Sub(_)));
                (holds_code && source.starts_with('&'))
                    .then(|| self.slot_bind_element(value, Some(source)))
                    .flatten()
            }
            _ => self.bind_element_of_operands(value, &self.stack[depth - 1]),
        };
        let Some((element, plain)) = bound else {
            return false;
        };
        let Some((items, guard)) = self.slot_store_array(code, *name_idx, Some(*slot)) else {
            return false;
        };
        // A node with composed roles answers with their methods. An index far
        // past the end may need more room than there is, and that failure is
        // an exception only on the ordinary path: a shim must not unwind.
        if items.composition.is_composed()
            || index.saturating_sub(items.items().len()) > MAX_GROWTH
            || !super::vm_var_assign_element_slot_fast::store_slot_element(
                &items, guard, index, element, plain,
            )
        {
            return false;
        }
        self.stack.truncate(depth - operands);
        true
    }

    /// What the bind of `value` with the source names `sources` leaves in the
    /// element, as `IndexBindValue` and the store make it out between them.
    // Cost: O(d), d = env depth.
    fn bind_element_of_operands(&self, value: &Value, sources: &Value) -> Option<(Value, bool)> {
        if value.is_readonly_cell() {
            return None;
        }
        let ValueView::Array(names, ..) = sources.view() else {
            return None;
        };
        let source = names.first().map(Value::view);
        let source = match &source {
            Some(ValueView::Str(name)) if !name.is_empty() => Some(name.as_str()),
            _ => None,
        };
        // A parameter or a bound value has no container to share, and a term
        // names the one it was bound to.
        if source.is_some_and(|name| {
            !name.starts_with('&') && (name.contains('\0') || self.name_is_readonly_binding(name))
        }) {
            return None;
        }
        match value.as_varref() {
            Some((name, inner, _)) => {
                if crate::runtime::term_names::term_spelling(name.as_str()).is_some() {
                    return None;
                }
                self.slot_bind_element(inner, source)
            }
            None => self.slot_bind_element(value, source),
        }
    }
}
