//! The refusal of a write to an element without a container, worded by what
//! wrote it (#23158; see `mutsu_core`'s `opcode/compound_store_sites.rs`).

use super::*;

impl Interpreter {
    /// The error of a store to an element that holds the bare value `held`:
    /// `infix:<=>`'s, which [`Self::worded_store_result`] rewords for a
    /// read-modify-write.
    // Cost: O(1).
    pub(crate) fn refuse_element_store(&mut self, held: Value) -> RuntimeError {
        self.dispatch.refused_element = Some(held);
        RuntimeError::immutable_value()
    }

    /// `result` of the element store at `ip`: a refused element is named when
    /// the store is a read-modify-write's (`@a[0] += 1`).
    // Cost: O(1) on success; else O(log s), s = marked sites, plus the
    // element's `.gist`.
    pub(super) fn worded_store_result(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        result: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let Err(err) = result else {
            return Ok(());
        };
        match self.dispatch.refused_element.take() {
            Some(held) if code.is_compound_store(ip) => Err(self.assignment_ro_error_for(held)),
            _ => Err(err),
        }
    }

    /// The first bare value among the elements of `operand`, which a hyper
    /// assignment (`@a >>+=>> 1`, `@a>>++`) is about to write.
    // Cost: O(1) in the common program (one flag load); else O(e), e =
    // elements.
    pub(crate) fn first_bare_element(operand: &Value) -> Option<Value> {
        if !crate::value::readonly_cells_possible() {
            return None;
        }
        let held = |element: &Value| match element.view() {
            ValueView::ContainerRef(cell) if cell.is_readonly() => Some(cell.load()),
            _ => None,
        };
        let operand = operand.deref_container();
        match operand.descalarize().view() {
            ValueView::Array(items, _) => items.iter().find_map(held),
            ValueView::Hash(map) => map.map.values().find_map(held),
            _ => None,
        }
    }

    /// Refuse the hyper method call at `ip` when it writes the elements of its
    /// invocant (`@a>>++`, `@a>>.=succ`) and one of them is a bare value.
    // Cost: as `first_bare_element`.
    pub(super) fn refuse_bare_hyper_target(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        arity: u32,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let steps = matches!(
            name,
            "postfix:<++>" | "postfix:<-->" | "prefix:<++>" | "prefix:<-->"
        );
        if !steps && !code.is_compound_store(ip) {
            return Ok(());
        }
        let Some(target) = self
            .stack
            .len()
            .checked_sub(arity as usize + 1)
            .map(|at| &self.stack[at])
        else {
            return Ok(());
        };
        match Self::first_bare_element(target) {
            Some(held) if steps => {
                Err(crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(name, Some(&held)))
            }
            Some(held) => Err(self.assignment_ro_error_for(held)),
            None => Ok(()),
        }
    }
}
