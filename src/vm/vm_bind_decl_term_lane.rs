//! The env-free lane for a sigilless term bound to a scalar variable
//! (`my \z = $w`, `my \z := $w`), beside `vm_bind_decl_lane.rs`.
use super::*;

/// Where the container of [`Interpreter::exec_set_local_term_alias_decl_fast`]
/// comes from.
enum TermAliasSource {
    /// The variable in this slot, shared as the plan says.
    Slot(usize, super::vm_bind_decl_lane::ScalarAliasBind),
    /// This cell: `MarkSigillessBindSource` already took the variable's own,
    /// or the source is an element, an attribute or the topic.
    Cell(Value),
}

impl Interpreter {
    /// The `SetLocalDecl` store of `my \z = $w`, whose term is another name of
    /// `$w`: one shared cell in both slots, as
    /// [`Self::exec_set_local_bind_decl_var_fast`] seats it for `my $z := $w`.
    /// The term's reads and stores find the cell in its slot, so nothing needs
    /// the alias and env records the general store makes.
    ///
    /// Declines (`false`, nothing consumed) for a term that code can reach by
    /// name or share through a closure, a typed one, a type object, a source the scalar lane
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
        if !self.term_alias_target_ok(code, idx) {
            return false;
        }
        // A term for a type object names the type (`my \T = $type; my T $x`),
        // and a type is looked up by its name.
        if self.stack.last().is_none_or(|source| {
            let held = source.as_varref().map_or(source, |(_, held, _)| held);
            matches!(held.deref_container().view(), ValueView::Package(_))
        }) {
            return false;
        }
        // Asked last: it may turn the topic's element into a container, which
        // the general store would do itself and then not find done.
        let Some(source) = self.term_alias_source(code) else {
            return false;
        };
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        match source {
            TermAliasSource::Slot(src, plan) => self.commit_scalar_alias_bind(code, idx, src, plan),
            TermAliasSource::Cell(cell) => self.seat_bound_cell(code, idx, cell),
        }
        true
    }

    /// The cell the bind source on the stack denotes when nothing about its
    /// name matters to the bind: a bare cell (an attribute's), or the cell of an element or of
    /// a topic that can be assigned to, which `WrapVarRef` tags with a name
    /// that is no variable of the frame.
    // Cost: O(1); O(d) for the topic, d = env chain depth.
    pub(super) fn unnamed_source_cell(&mut self, code: &CompiledCode) -> Option<Value> {
        let source = self.stack.last()?;
        let cell = match source.as_varref() {
            None => source,
            Some((tag, held, _)) => {
                if source.varref_slot().is_some_and(|slot| slot != u32::MAX) {
                    return None;
                }
                if tag.with_str(|tag| tag.starts_with("__mutsu_bind_index_ref_")) {
                    held
                } else if tag == crate::symbol::wk::topic()
                    && self.lexicals.readonly_kind_sym(tag).is_none()
                {
                    // The tag holds what `$_` reads. Its container is in the
                    // env, or is the element a `.map` block runs for.
                    // The general store hands a type or default of the array on.
                    let held = held.clone();
                    if self.topic_element_is_constrained() {
                        return None;
                    }
                    if let Some(cell) = self.capture_topic_element(code, &held) {
                        return Some(cell);
                    }
                    self.env().get_sym(tag)?
                } else {
                    return None;
                }
            }
        };
        (cell.is_container_ref()
            && !cell.container_ref_is_itemized()
            && Self::binding_cell_of(cell).is_none())
        .then(|| cell.clone())
    }

    /// Bind slot `idx` of a `my` declaration to `cell`, after the declaration
    /// steps the general store runs.
    // Cost: O(1).
    pub(super) fn seat_bound_cell(&mut self, code: &CompiledCode, idx: usize, cell: Value) {
        self.bind_decl_clear_steps(code, idx);
        if let ValueView::ContainerRef(held) = cell.view()
            && held.binding_decision().is_none()
        {
            held.set_binding_decision(None);
        }
        if self.locals[idx].nanbox_bits() != cell.nanbox_bits() {
            self.locals[idx] = cell;
        }
    }

    /// The variable the bind source on the stack names, or the cell it is.
    // Cost: O(1).
    fn term_alias_source(&mut self, code: &CompiledCode) -> Option<TermAliasSource> {
        if let Some(cell) = self.unnamed_source_cell(code) {
            return Some(TermAliasSource::Cell(cell));
        }
        let top = self.stack.last()?;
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
