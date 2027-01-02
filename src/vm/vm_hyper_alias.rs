//! A hyper assignment can meet a target more than once: the left side or both
//! sides name it twice, or the left side is cycled (`@a <<+=>> (1, 2, 3)`).
//! In that case each pair sees all earlier stores.

use super::vm_hyper_ops::{
    as_pair_key_value, deitemize_hyper_operand, is_itemized_operand, is_listy, is_ordered_list,
};
use super::*;
use crate::compiled_operator::{InfixRef, InfixShape};
use crate::opcode::ThroughSource;
use crate::value::container_read::{read_operand, shared_snapshot};
use std::collections::HashSet;

/// Which containers and aggregates the operands of a hyper assignment hold.
#[derive(Default)]
struct HyperTargets {
    seen: HashSet<usize>,
    /// One of them is met twice.
    twice: bool,
    /// An operand has a list or a hash in it.
    nested: bool,
    /// The left side has something in it that is not stored pair by pair.
    other: bool,
}

/// Collect the elements of the shaped array `rows` at its last dimension.
// Cost: O(e), e = elements.
fn push_leaf_containers(rows: &Value, leaves: &mut Vec<Value>) {
    let ValueView::Array(items, _) = rows.view() else {
        return;
    };
    if crate::value::shaped_array::shaped_array_has_rows(rows) {
        for row in items.iter() {
            push_leaf_containers(row, leaves);
        }
    } else {
        leaves.extend(items.iter().cloned());
    }
}

impl HyperTargets {
    /// Note what the left operand `v` holds.
    // Cost: O(n), n = values in `v` at every depth.
    fn note_left(&mut self, v: &Value, top: bool) {
        if self.twice || self.other {
            return;
        }
        match v.view() {
            ValueView::ContainerRef(_) if v.is_proxy_value() => self.other = true,
            ValueView::ContainerRef(cell) => {
                if self.note(crate::gc::Gc::as_ptr(&cell) as usize) {
                    self.note_left(&cell.load(), top);
                }
            }
            ValueView::Scalar(inner) => self.note_left(inner, top),
            ValueView::Array(node, kind) => {
                self.nested |= !top;
                self.other |= node.lazy_tail.is_some();
                // The elements are read from a copy while other threads may
                // restructure the node (ADR-0068).
                let copy = shared_snapshot(v);
                let ValueView::Array(items, _) = copy.as_ref().unwrap_or(v).view() else {
                    return;
                };
                // An empty List is one value everywhere.
                if (kind.is_real_array() || !items.is_empty())
                    && self.note(crate::gc::Gc::as_ptr(&node) as usize)
                    && node.native_storage_node().is_none()
                {
                    for item in items.iter().filter(|item| !item.is_scalar_leaf()) {
                        self.note_left(item, false);
                    }
                }
            }
            ValueView::Hash(node) => {
                self.nested |= !top;
                if self.note(crate::gc::Gc::as_ptr(&node) as usize) {
                    let copy = shared_snapshot(v);
                    let ValueView::Hash(entries) = copy.as_ref().unwrap_or(v).view() else {
                        return;
                    };
                    for item in entries.values().filter(|item| !item.is_scalar_leaf()) {
                        self.note_left(item, false);
                    }
                }
            }
            ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => {
                self.note_left(value, false)
            }
            ValueView::Junction { .. } | ValueView::Instance { .. } | ValueView::Mixin(..) => {
                self.other = true
            }
            ValueView::HashEntryRef { .. } => self.other = true,
            _ => self.other |= is_listy(v),
        }
    }

    /// Note `id`; whether it is new.
    // Cost: O(1).
    fn note(&mut self, id: usize) -> bool {
        let new = self.seen.insert(id);
        self.twice |= !new;
        new
    }

    /// Note whether the right operand `v` holds one of the left's.
    // Cost: O(n), n = values in `v` at every depth.
    fn note_right(&mut self, v: &Value, top: bool, walked: &mut HashSet<usize>) {
        match v.view() {
            ValueView::ContainerRef(_) if v.is_proxy_value() => {}
            ValueView::ContainerRef(cell) => {
                let id = crate::gc::Gc::as_ptr(&cell) as usize;
                self.twice |= self.seen.contains(&id);
                if walked.insert(id) {
                    self.note_right(&cell.load(), top, walked);
                }
            }
            ValueView::Scalar(inner) => self.note_right(inner, top, walked),
            ValueView::Array(node, _) => {
                self.nested |= !top;
                let id = crate::gc::Gc::as_ptr(&node) as usize;
                self.twice |= self.seen.contains(&id);
                if walked.insert(id) && node.native_storage_node().is_none() {
                    let copy = shared_snapshot(v);
                    let ValueView::Array(items, _) = copy.as_ref().unwrap_or(v).view() else {
                        return;
                    };
                    for item in items.iter().filter(|item| !item.is_scalar_leaf()) {
                        self.note_right(item, false, walked);
                    }
                }
            }
            // Two hashes are matched by key, and one beside a list is refused.
            ValueView::Hash(_) => self.other = true,
            _ => self.nested |= !top && is_listy(v),
        }
    }
}

impl Interpreter {
    /// Return the number of instructions executed. Fuse the following
    /// store only when taking a snapshot would lose a write (#25607).
    // Cost: O(n) for n operands, plus the hyper operations.
    pub(super) fn run_hyper_instruction(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        op: Symbol,
        dl: bool,
        dr: bool,
    ) -> Result<usize, RuntimeError> {
        let assigning = code.compound_store_at(ip).is_some();
        let run = |vm: &mut Self| {
            // A left-cycling assignment reloads the saved right operand
            // for the merge that the per-cell loop already performs.
            let width = match &code.ops[ip + 1..] {
                [OpCode::AssignThroughTargets(ThroughSource::Hyper), ..] => 2,
                [
                    OpCode::GetGlobal(_, _),
                    OpCode::AssignThroughTargets(ThroughSource::Cycled(base)),
                    ..,
                ] if *base == op => 3,
                _ => 1,
            };
            if width > 1 && vm.store_each_hyper_pair(op, dl, dr, assigning)? {
                return Ok(width);
            }
            let right = (width == 2).then(|| vm.stack.last().cloned()).flatten();
            vm.exec_hyper_op(op, dl, dr, assigning)?;
            // After the operator, which may run a hyper assignment itself.
            vm.topic_state.hyper_assigned = right.map(|right| (right, op.as_str() == "="));
            Ok(1)
        };
        if self.hyper_names_operand(code, ip) {
            self.at_operand_site(code, ip, run)
        } else {
            run(self)
        }
    }

    /// Run the hyper assignment on the stack (`[targets, left, right]`) pair by
    /// pair, storing each result at once, when a later pair reads it again.
    /// Whether it did.
    // Cost: O(n + m) expected for n targets and m operands, plus the operators.
    fn store_each_hyper_pair(
        &mut self,
        op: Symbol,
        dl: bool,
        dr: bool,
        assigning: bool,
    ) -> Result<bool, RuntimeError> {
        let end = self.stack.len();
        let left = &self.stack[end - 3];
        let right = &self.stack[end - 1];
        // The common shapes: a plain operand beside an array that is no longer
        // than it.
        if !dl && right.is_scalar_leaf() && !right.is_container_ref() && left.is_scalar_leaf() {
            return Ok(false);
        }
        let mut targets = HyperTargets::default();
        targets.note_left(left, true);
        if targets.other {
            return Ok(false);
        }
        let left = left.clone();
        let mut right = right.clone();
        let held = read_operand(deitemize_hyper_operand(&right));
        if !targets.twice {
            targets.note_right(&right, true, &mut HashSet::new());
        } else if matches!(held.view(), ValueView::Hash(_)) {
            targets.other = true;
        }
        if targets.other
            || matches!(
                held.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            )
        {
            return Ok(false);
        }
        let whole = read_operand(deitemize_hyper_operand(&left));
        let endless = is_listy(&held) && crate::builtins::methods_0arg::is_value_lazy(&held);
        // The left side is cycled when the right one is longer, at some level.
        let cycled = dl
            && !endless
            && (targets.nested || {
                let targets = match whole.view() {
                    ValueView::Array(node, _) => node.len(),
                    ValueView::Hash(_) => usize::MAX,
                    _ => 1,
                };
                match held.view() {
                    ValueView::Array(node, _) => node.len() > targets,
                    _ if !is_listy(&held) => false,
                    ValueView::Seq(_) => true,
                    _ => crate::runtime::value_to_list(&held).len() > targets,
                }
            });
        if !(targets.twice || cycled) {
            return Ok(false);
        }
        if endless {
            let ValueView::Array(node, _) = whole.view() else {
                return Ok(false);
            };
            if dl || !dr || matches!(held.view(), ValueView::LazyList(_) | ValueView::Array(..)) {
                return Ok(false);
            }
            right = Value::array(super::vm_comparison_ops::expand_range_to_list(
                &held,
                node.len(),
            ));
        }
        self.read_hyper_seq(&right, crate::value::HyperRead::Cache)?;
        let shape = if assigning {
            InfixShape::lower_assigning(op.as_str())
        } else {
            InfixShape::lower(op.as_str())
        }
        .storing();
        let result = self.hyper_op_pair(shape.as_ref(), &left, &right, dl, dr)?;
        self.stack.truncate(end - 3);
        self.stack.push(if is_itemized_operand(&left) {
            Self::itemize_value(result)
        } else {
            result
        });
        Ok(true)
    }

    /// As [`Self::store_each_hyper_pair`], for a routine as the operator
    /// (`(@a, @a) »[&f]=» 1`): one call for each target of a list that names
    /// one twice, or is cycled by a longer right side.
    // Cost: O(n) for n targets or right items, plus the calls.
    pub(super) fn store_each_hyper_func_pair(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        (dl, dr): (bool, bool),
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let end = self.stack.len();
        let ValueView::Array(cells, kind) = self.stack[end - 3].view() else {
            return Ok(false);
        };
        if kind.is_real_array() || cells.len() < 2 {
            return Ok(false);
        }
        let mut targets = HyperTargets::default();
        targets.note_left(&self.stack[end - 3], true);
        if targets.other {
            return Ok(false);
        }
        let cells = cells.to_vec();
        let right = self.stack[end - 1].clone();
        let operand = read_operand(deitemize_hyper_operand(&right));
        let items = match operand.view() {
            ValueView::Array(items, _) => items.to_vec(),
            _ if is_listy(&operand) => return Ok(false),
            _ => vec![right],
        };
        let cycled = items.len() > cells.len();
        // Another length is an error.
        if items.is_empty()
            || !(targets.twice || cycled)
            || (cycled && !dl)
            || (items.len() < cells.len() && !dr)
        {
            return Ok(false);
        }
        let steps = items.len().max(cells.len());
        self.stack.truncate(end - 3);
        let mut results = Vec::with_capacity(steps);
        for (cell, item) in cells.iter().cycle().zip(items.iter().cycle()).take(steps) {
            self.stack.push(cell.deref_container());
            self.stack.push(item.deref_container());
            self.exec_hyper_func_op(code, name_idx, dl, dr, false, None, compiled_fns)?;
            let result = self.stack.pop().unwrap_or(Value::NIL);
            self.store_hyper_leaf(cell, &result)?;
            results.push(result);
        }
        self.stack.push(Value::array(results));
        Ok(true)
    }

    /// `hyper_op_pair` of an operator under `MetaLayer::Store`, `inner` being
    /// the operator without it: the result of each pair of leaves is stored in
    /// the left one, whose container is the answer.
    // Cost: as `hyper_op_pair`, plus the stores.
    pub(super) fn hyper_store_pair(
        &mut self,
        (op, inner): (InfixRef<'_>, InfixRef<'_>),
        left: &Value,
        right: &Value,
        (dl, dr): (bool, bool),
    ) -> Result<Value, RuntimeError> {
        let held = deitemize_hyper_operand(left);
        let operand = deitemize_hyper_operand(right);
        if !is_listy(&held) && as_pair_key_value(&held).is_none() {
            if !is_listy(&operand) {
                let result = self.hyper_op_pair(inner, left, right, dl, dr)?;
                self.store_hyper_leaf(left, &result)?;
                return Ok(left.clone());
            }
            // One target beside a list is stored once for each of its elements.
            if dl
                || self
                    .materialize_hyper_operand(&read_operand(operand.clone()))?
                    .len()
                    == 1
            {
                let one = Value::array(vec![left.clone()]);
                return self.hyper_op_pair_elements(op, &one, &operand, dl, dr);
            }
        }
        // The elements are walked in their containers, the operand's as well: a
        // store before their turn may be to one of them.
        let operand =
            if dr && is_ordered_list(&held) && right.is_container_ref() && !is_listy(&operand) {
                Value::array(vec![right.clone()])
            } else {
                let operand = Self::hyper_read_copy(operand, true);
                crate::value::shaped_array::shaped_array_leaves_list(&operand).unwrap_or(operand)
            };
        let native = crate::runtime::native_pos_ref::element_refs(&held);
        let targets = match native {
            Some(refs) => Value::array(refs),
            None => {
                let copy = Self::hyper_read_copy(held.clone(), true);
                // An array of several dimensions is the list of its leaves.
                match crate::value::shaped_array::shaped_array_has_rows(&copy) {
                    true => {
                        let mut leaves = Vec::new();
                        push_leaf_containers(&copy, &mut leaves);
                        Value::array(leaves)
                    }
                    false => copy,
                }
            }
        };
        let result = self.hyper_op_pair_elements(op, &targets, &operand, dl, dr)?;
        if crate::value::shaped_array::shaped_array_has_rows(&held) {
            return Ok(held);
        }
        // The answer for a native array is one of values.
        if super::vm_shaped_bounds::is_native_array(&held) {
            let values = crate::runtime::value_to_list(&result)
                .iter()
                .map(|v| self.auto_fetch_proxy(v))
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(self.hyper_list_result(&held, &operand, values));
        }
        Ok(result)
    }
}
