//! The store lane of a destructuring's staging array: `my ($a, $b) = f()`
//! lowers to `my @__destructure_tmp__ = f()` and one read `[i]` per target.
//!
//! When those reads are all that uses the array
//! ([`ENV_FREE_DECL_STAGING`](crate::opcode::ENV_FREE_DECL_STAGING)), nobody
//! can tell an Array in its slot from the List that `f` returned, and nobody
//! can ask for the array by name. So its declaration op does nothing, and the
//! store puts the list itself in the slot (#24087: about 14k instructions a
//! destructuring went into making, naming and mirroring the Array).
//!
//! A list the lane does not take (a Seq, a Range, an element that is a
//! container of its own) gets the declaration it was spared and the general
//! store.

use super::vm_spec_exec_nested::plain_element;
use super::*;
use crate::value::ArrayKind;

/// The longest list copied element by element.
const MAX_COPIED: usize = 16;

/// `list` as the staging slot can hold it: a List of plain values. The
/// elements of an Array are copied, so that nothing else holds the Array.
// Cost: O(e), e = the elements of a list of at most `MAX_COPIED`, else O(1).
fn staged(list: &Value) -> Option<Value> {
    // Another thread may restructure the Array meanwhile; nothing below runs
    // user code (ADR-0068 §16).
    let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, list);
    let ValueView::Array(items, kind) = list.view() else {
        return None;
    };
    if !matches!(kind, ArrayKind::List | ArrayKind::Array)
        || items.is_lazy()
        || items.composition.is_composed()
        || items.len() > MAX_COPIED
    {
        return None;
    }
    if matches!(kind, ArrayKind::List) && items.iter().all(plain_element) {
        return Some(list.clone());
    }
    let copied: Option<Vec<Value>> = items
        .iter()
        .map(|item| {
            let item = item.deref_container();
            plain_element(&item).then_some(item)
        })
        .collect();
    copied.map(Value::array)
}

impl Interpreter {
    /// Whether slot `idx` is a staging array the lane may serve.
    // Cost: O(1).
    #[inline]
    pub(super) fn is_staging_slot(&self, code: &CompiledCode, idx: usize) -> bool {
        code.env_free_decl_static(idx) & crate::opcode::ENV_FREE_DECL_STAGING != 0
    }

    /// The store of the staging array in slot `idx`: `true` when the value on
    /// top of the stack went into the slot. Otherwise the declaration op that
    /// did nothing has run now, and the caller stores.
    // Cost: `staged`; O(n) for a list it declines, n = the chunk's ops.
    pub(super) fn exec_set_local_staging(&mut self, code: &CompiledCode, idx: usize) -> bool {
        if self.mark_ctx.only_declaration_marks()
            && let Some(list) = self.stack.last().and_then(staged)
            && let Some(local) = self.locals.get_mut(idx)
        {
            *local = list;
            self.stack.pop();
            self.mark_ctx.consume_for_store();
            return true;
        }
        let declaration = code.ops.iter().find(|op| {
            matches!(op, OpCode::SetVarDynamic { local_slot: Some(slot), .. }
                if *slot as usize == idx)
        });
        if let Some(op) = declaration {
            self.declare_variable(code, op);
        }
        false
    }
}
