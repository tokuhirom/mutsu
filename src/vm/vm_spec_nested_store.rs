//! `root[a][b] = v` in a compiled body (ADR-22989): the store into an element
//! of a row that an own variable or an attribute of the receiver holds. The
//! frame's lane for the same store is `vm_var_assign_nested_fast`.

use super::vm_spec_body::SOp;
use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::SpecRun;
use super::vm_spec_exec_hash::{plain_hash_node, storable};
use super::vm_spec_run::SpecStores;
use super::vm_spec_stack::SpecStack;
use super::*;
use crate::value::ArrayKind;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::container_node_addr;

/// Where the chain of a [`SOp::ChainStore`] starts.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum ChainRoot {
    /// The body's own `my` `.0`.
    Own(u8),
    /// The receiver's attribute behind local slot `.0`.
    Attr(u32),
}

/// The compiled form of the chained store at body op `at`.
// Cost: O(d), d = the body's own variables.
pub(super) fn chain_store_op(
    body: &CompiledCode,
    at: usize,
    sc: &MakeScope<'_>,
) -> Option<(SOp, usize)> {
    let OpCode::IndexAssignExprNested {
        outer_positional,
        inner_positional,
        target_slot: Some(slot),
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let root = if matches!(body.local_attr_key(*slot as usize), Some((_, true, _))) {
        ChainRoot::Attr(*slot)
    } else {
        // `my $m`, or the body's own `my %h`. An own `@` has its own ops.
        let plain = body
            .locals
            .get(*slot as usize)?
            .starts_with(|c: char| c.is_alphabetic() || c == '_');
        if !(sc.hashes.contains(slot) || (plain && sc.declared.contains(slot))) {
            return None;
        }
        ChainRoot::Own(local_index(sc.declared, *slot)?)
    };
    let op = SOp::ChainStore {
        root,
        row_positional: *inner_positional,
        elem_positional: *outer_positional,
    };
    Some((op, 1))
}

impl Interpreter {
    /// `root[a][b] = v` (value, `b`, `a` on the stack), leaving the stored
    /// value: an effect, as [`Self::spec_hash_row_store`]. The row has to
    /// exist; making one is the frame's.
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub(super) fn spec_chain_store(
        &mut self,
        run: &SpecRun<'_>,
        (root, row_positional, elem_positional): (ChainRoot, bool, bool),
        own: Option<&Value>,
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let [val, elem, row_key] = stack.top(3)? else {
            return None;
        };
        if !self.spec_element_store_ok()
            || self.user_subscript_routine_may_answer(true)
            || !storable(val)
        {
            return None;
        }
        let (val, elem, row_key) = (val.clone(), elem.clone(), row_key.clone());
        let holder = match root {
            ChainRoot::Own(_) => own?.clone(),
            ChainRoot::Attr(slot) => {
                // The attribute may have a new container that only the body
                // has seen so far.
                if run.held_back {
                    return None;
                }
                match stores.get(slot) {
                    Some(held) => held.clone(),
                    None => self.spec_attr_read(run, slot as usize)?,
                }
            }
        };
        let row = chain_row(holder.descalarize(), &row_key, row_positional)?;
        if elem_positional {
            let i = usize::try_from(elem.as_int()?).ok()?;
            let val = Self::itemize_value(val);
            self.spec_store_elem(run, &row, (i, val.clone()), (stores, effected))?;
            stack.pop()?;
            stack.pop()?;
            return stack.set_top(val);
        }
        plain_hash_node(&row)?;
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let stored = self.spec_store_hash_entry(&row, &elem, val)?;
        stack.pop()?;
        stack.pop()?;
        stack.set_top(stored)
    }
}

/// The row that `holder`, an ordinary Array or Hash, has at `key`.
// Cost: O(1) expected.
fn chain_row(holder: &Value, key: &Value, positional: bool) -> Option<Value> {
    let _look = LaneGuard::node(container_node_addr(holder)?)?;
    if positional {
        let i = usize::try_from(key.as_int()?).ok()?;
        return match holder.view() {
            ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray)
                if !items.has_type_meta()
                    && !items.has_native_backing()
                    && items.shape.is_none()
                    && !items.is_lazy() =>
            {
                items.items().get(i).cloned()
            }
            _ => None,
        };
    }
    let map = plain_hash_node(holder)?;
    let key = key.view();
    let ValueView::Str(key) = &key else {
        return None;
    };
    map.map.get(key.as_str()).cloned()
}
