//! A list can name a target more than once, including on the right of
//! a hyper assignment. In that case each pair sees all earlier stores.

use super::vm_hyper_ops::{is_itemized_operand, is_listy};
use super::*;
use crate::opcode::ThroughSource;
use crate::value::container_read::read_operand;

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
            if width > 1 && vm.assign_shared_hyper_cells(op, dl, dr, assigning)? {
                return Ok(width);
            }
            vm.exec_hyper_op(op, dl, dr, assigning)?;
            Ok(1)
        };
        if self.hyper_names_operand(code, ip) {
            self.at_operand_site(code, ip, run)
        } else {
            run(self)
        }
    }

    // Cost: O(n + m) expected for n targets and m operands, plus the operators.
    fn assign_shared_hyper_cells(
        &mut self,
        op: Symbol,
        dl: bool,
        dr: bool,
        assigning: bool,
    ) -> Result<bool, RuntimeError> {
        let end = self.stack.len();
        // Other threads may restructure either operand (ADR-0068). A copy
        // holds the same element containers.
        let left = read_operand(self.stack[end - 2].clone());
        let ValueView::Array(cells, _) = left.view() else {
            return Ok(false);
        };
        // Plain arrays have no shared cells. Keep the ordinary numeric
        // loop and the aggregate store for those and for nested shapes.
        if cells.is_empty() || !cells[0].is_container_ref() {
            return Ok(false);
        }
        let mut seen = std::collections::HashSet::new();
        let mut shared = false;
        for target in cells.iter() {
            let ValueView::ContainerRef(cell) = target.view() else {
                return Ok(false);
            };
            if is_listy(&cell.load()) {
                return Ok(false);
            }
            shared |= !seen.insert(crate::gc::Gc::as_ptr(&cell));
        }
        let right = read_operand(self.stack[end - 1].clone());
        let operands = match right.view() {
            ValueView::Array(items, _) => items.to_vec(),
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
                if shared && !dl && dr =>
            {
                super::vm_comparison_ops::expand_range_to_list(&right, cells.len())
            }
            _ if !is_listy(&right.deref_container()) => vec![right.clone()],
            _ => return Ok(false),
        };
        let Some(len) = super::vm_hyper_numeric::hyper_pair_count(
            (cells.len(), true),
            (operands.len(), is_listy(&right)),
            (dl, dr),
        ) else {
            return Ok(false);
        };
        for operand in &operands {
            if matches!(operand.view(), ValueView::Whatever) || is_listy(&operand.deref_container())
            {
                return Ok(false);
            }
            if let ValueView::ContainerRef(cell) = operand.view() {
                shared |= seen.contains(&crate::gc::Gc::as_ptr(&cell));
            }
        }
        if !shared {
            return Ok(false);
        }
        let cells = cells.to_vec();
        let shape = if assigning {
            crate::compiled_operator::InfixShape::lower_assigning(op.as_str())
        } else {
            crate::compiled_operator::InfixShape::lower(op.as_str())
        };
        let op = shape.as_ref();
        for i in 0..len {
            let slot = i % cells.len();
            let cell = &cells[slot];
            let j = i % operands.len();
            let rhs = &operands[j];
            self.note_element_operands(op, [cell, rhs], [&left, &right], [slot, j]);
            let result = self.hyper_op_pair(op, cell, rhs, dl, dr);
            self.io.element_operand_names = None;
            self.store_hyper_leaf(cell, &result?)?;
        }
        let results = cells.into_iter().cycle().take(len).collect();
        let result = self.hyper_list_result(&left, &right, results);
        self.stack.truncate(end - 3);
        self.stack.push(if is_itemized_operand(&left) {
            Self::itemize_value(result)
        } else {
            result
        });
        Ok(true)
    }
}
