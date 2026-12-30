//! The env-free lane for a sigilless term bound to a scalar variable
//! (`my \z = $w`, `my \z := $w`), beside `vm_bind_decl_lane.rs`.
use super::*;

/// Where the container of [`Interpreter::exec_set_local_term_alias_decl_fast`]
/// comes from.
enum TermAliasSource {
    /// The variable in this slot, shared as the plan says.
    Slot(usize, super::vm_bind_decl_lane::ScalarAliasBind),
    /// `MarkSigillessBindSource` already took the variable's own cell.
    Cell,
}

impl Interpreter {
    /// The `SetLocalDecl` store of `my \z = $w`, whose term is another name of
    /// `$w`: one shared cell in both slots, as
    /// [`Self::exec_set_local_bind_decl_var_fast`] seats it for `my $z := $w`.
    /// The term's reads and stores find the cell in its slot, so nothing needs
    /// the alias and env records the general store makes.
    ///
    /// Declines (`false`, nothing consumed) for a term that code can reach by
    /// name or share through a closure, a typed one, a source the scalar lane
    /// declines, and any pending store flavour beyond the declaration's bind.
    // Cost: O(1).
    pub(super) fn exec_set_local_term_alias_decl_fast(
        &mut self,
        code: &CompiledCode,
        idx: usize,
    ) -> bool {
        if !self.mark_ctx.only_term_alias_declaration_marks()
            || self.array_share_source_pending()
            || !self
                .locals
                .get(idx)
                .is_some_and(Value::is_plain_scalar_store_slot)
        {
            return false;
        }
        let Some(source) = self.term_alias_source(code) else {
            return false;
        };
        if !self.term_alias_target_ok(code, idx) {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let bound = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        match source {
            TermAliasSource::Slot(src, plan) => self.commit_scalar_alias_bind(code, idx, src, plan),
            TermAliasSource::Cell => {
                self.bind_decl_clear_steps(code, idx);
                if let ValueView::ContainerRef(cell) = bound.view()
                    && cell.binding_decision().is_none()
                {
                    cell.set_binding_decision(None);
                }
                self.locals[idx] = bound;
            }
        }
        true
    }

    /// The variable the bind source on the stack names.
    // Cost: O(1).
    fn term_alias_source(&self, code: &CompiledCode) -> Option<TermAliasSource> {
        let top = self.stack.last()?;
        if top.is_container_ref() {
            return (!top.container_ref_is_itemized() && Self::binding_cell_of(top).is_none())
                .then_some(TermAliasSource::Cell);
        }
        let (ValueView::VarRef { name, .. }, Some(src)) = (top.view(), top.varref_slot()) else {
            return None;
        };
        let src = src as usize;
        if code.locals_sym.get(src).copied() != Some(name) || src >= self.locals.len() {
            return None;
        }
        Some(TermAliasSource::Slot(
            src,
            self.alias_source_plan(code, src)?,
        ))
    }

    /// Whether the term in slot `idx` lives in its slot alone and is untyped.
    // Cost: O(1) expected (hash-set probes).
    fn term_alias_target_ok(&self, code: &CompiledCode, idx: usize) -> bool {
        let (Some(name), Some(desc)) = (code.locals.get(idx), code.binding_descs.get(idx)) else {
            return false;
        };
        code.term_lives_in_slot(idx)
            && code.declared_constraint(idx) == crate::binding_desc::DeclaredConstraint::Untyped
            && !self.slot_holds_hoist_pending_cell(idx)
            && self.env_free_name_checks(code, name, idx, (false, true))
            && self.set_local_plain_cell_metadata_lanes_clear(code, idx, desc)
    }
}
