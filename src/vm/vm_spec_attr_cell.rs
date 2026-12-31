//! `($!x, 1)` and `a => $!x` in a compiled body (ADR-22739): the list or the
//! Pair holds the attribute's own container, as the frame's `MakeArray` and
//! `MakePair` make it hold (`try_promote_attr_container`).
//!
//! Giving an attribute its container changes nothing a program sees, so the op
//! is no effect of the body: a run that stops after it makes the same
//! container again. A store the body still holds back would not be in the
//! container, so a body that stores into an attribute does not use the op.

use super::vm_rw_attr_container::attr_bound_value;
use super::vm_spec_body::SOp;
use super::vm_spec_exec::SpecRun;
use super::vm_spec_run::SpecStores;
use super::vm_spec_stack::SpecStack;
use super::*;

/// Whether the variable that the `WrapVarRef` at body op `at` tags is an
/// element of a comma list, or the value of a Pair.
// Cost: O(e), e = the ops of the list.
pub(super) fn cell_goes_into_list(body: &CompiledCode, at: usize) -> bool {
    let mut held = 1usize;
    for op in body.ops.iter().skip(at + 1) {
        match op {
            OpCode::GetLocal(_) | OpCode::LoadConst(_) => held += 1,
            OpCode::WrapVarRef { .. } => {}
            OpCode::MakePair if held == 1 => return true,
            // A Pair of later operands is one more element.
            OpCode::MakePair if held > 2 => held -= 1,
            OpCode::MakeArray(n) => return *n as usize >= held,
            _ => return false,
        }
    }
    false
}

/// Leave the attributes' containers to the frame in a body that holds
/// attribute stores back.
// Cost: O(n), n = ops.
pub(super) fn cells_without_stores(ops: &mut [SOp]) {
    let stores = ops
        .iter()
        .any(|s| matches!(s, SOp::AttrStore(_) | SOp::AttrStep { .. }));
    if stores {
        for op in ops.iter_mut() {
            if matches!(op, SOp::AttrCell(_)) {
                *op = SOp::Deopt;
            }
        }
    }
}

impl Interpreter {
    /// `AttrCell`: the container of the attribute at local slot `idx` in
    /// place of its value on top of `stack`. `None`, with nothing changed, for
    /// an attribute that has no container of its own.
    // Cost: O(1) for an attribute that holds its container; else that of
    // `promote_instance_attr`.
    // Out of line: its buffers would sit in every level of a recursive call.
    #[inline(never)]
    pub(super) fn spec_attr_cell(
        &mut self,
        run: &SpecRun<'_>,
        idx: u32,
        stack: &mut SpecStack,
        stores: &SpecStores,
    ) -> Option<()> {
        // A Slip is spliced into the list.
        if stores.len != 0
            || run.held_back
            || matches!(
                stack.peek(0)?.view(),
                ValueView::Slip(_) | ValueView::Seq(_)
            )
        {
            return None;
        }
        let ValueView::Instance {
            attributes,
            class_name,
            ..
        } = run.receiver.view()
        else {
            return None;
        };
        let name = run.body.locals.get(idx as usize)?;
        let attr = name.strip_prefix('!')?;
        let held = {
            let map = attributes.as_map();
            let site = run
                .body
                .attr_sites
                .cached(run.body.attr_site_words(), idx as usize);
            site.filter(|(id, _)| map.layout().is_some_and(|l| l.id() == *id))
                .filter(|_| !map.has_undeclared() && attr_bound_value(&map, attr).is_none())
                .and_then(|(_, slot)| map.slot(slot))
                .filter(|v| v.is_container_ref() && !v.container_ref_is_itemized())
                .cloned()
        };
        let cell = match held {
            Some(cell) => {
                let ValueView::ContainerRef(own) = cell.view() else {
                    return None;
                };
                if own.readonly_kind().is_some() || Self::cell_binds_a_non_scalar(&own) {
                    return None;
                }
                cell
            }
            None => {
                let owner = run.target.owner;
                let is_role = self.types.is_role(owner.as_str());
                self.promote_instance_attr(
                    run.receiver,
                    (attributes.clone(), class_name),
                    (Some(owner), is_role),
                    attr,
                )?
            }
        };
        if !cell.is_container_ref() {
            return None;
        }
        crate::value::name_container_cell(&cell, name);
        stack.set_top(cell)
    }
}
