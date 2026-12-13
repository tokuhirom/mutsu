//! The env-free lane for a `$` scalar's `:=` declaration (`my $x := EXPR`),
//! split from `vm_decl_lane.rs`, whose slot predicate it shares
//! ([`Interpreter::env_free_bind_decl_slot`]). ADR-18244 stage B (#18274).
use super::*;

impl Interpreter {
    /// The `SetLocal` store of a `$` scalar's `:=` declaration
    /// (`my $x := EXPR`) whose slot is its variable's only home and whose
    /// value has no container of its own (an `Int`, `Str`, object or code
    /// value) or is a Proxy.
    ///
    /// Such a bind makes the name readonly (rakudo: "Cannot assign to an
    /// immutable value"), and that is all it does. The general store reaches the same verdict through its
    /// cascade -- the Proxy/Seq/decont/alias/array-share arms, the env
    /// mirrors, a by-name probe for other bindings of the name -- every one
    /// of which is inert for this shape on an env-free slot. What it leaves
    /// behind is reproduced here exactly: the name's readonly mark in the
    /// registry and the value seated in a binding cell that carries the kind
    /// (`readonly_value_binding`, ADR-11142), plus the declaration's own
    /// clearing steps (`exec_set_local_decl_fast`'s).
    ///
    /// Declines (`false`, nothing consumed) for anything else: a variable
    /// source (`my $x := $y`, which arrives as a `VarRef`), a container,
    /// Proxy or aggregate to alias, a list-like value, `Nil`, a type object,
    /// a typed declaration, or any pending store flavour beyond the
    /// declaration's.
    // Cost: O(1).
    pub(super) fn exec_set_local_bind_decl_fast(&mut self, code: &CompiledCode, idx: u32) -> bool {
        let idx = idx as usize;
        if !self.mark_ctx.only_scalar_bind_declaration_marks() || self.array_share_source_pending()
        {
            return false;
        }
        let Some(name) = code.locals.get(idx) else {
            return false;
        };
        let Some(desc) = code.simple_scalar_local_desc(idx) else {
            return false;
        };
        if code.declared_constraint(idx) != crate::binding_desc::DeclaredConstraint::Untyped
            || self.env_free_bind_decl_slot(code, name, idx).is_none()
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
        {
            return false;
        }
        let Some(v) = self.stack.last() else {
            return false;
        };
        // The value shapes the general store binds as the value itself and
        // seats in a readonly binding cell: no container to alias, nothing
        // list-like a cell would itemize, and not `Nil` or a lazy thunk,
        // which take their own arms.
        // A type object is left to the general store too: its assignment
        // error names the type by reading the binding back through the env
        // (`type_object_assign_error`), so that bind keeps its env mirror.
        //
        // A Proxy is bound as itself: the name becomes the Proxy, writable
        // through its STORE, with no readonly mark and no binding cell, and
        // the general store's one Proxy step is
        // `update_proxy_closure_envs` (below).
        let is_proxy = matches!(v.view(), ValueView::Proxy { .. });
        let kind = if is_proxy {
            None
        } else if v.is_nil()
            || v.is_lazy_thunk_value()
            || !Self::binding_cell_keeps_value_semantics(v)
            || Self::bind_source_is_type_object(v)
            || !Self::bind_source_has_no_container(v)
        {
            return false;
        } else {
            Some(crate::ast::ReadonlyKind::Immutable)
        };
        // An object that decomposes on array assignment (`does Iterable`)
        // binds as a non-container: the general store records the decont
        // marker that makes `@a = $bound` iterate it.
        if matches!(v.view(), ValueView::Instance { .. }) {
            let v = v.clone();
            if self.instance_decomposes_on_array_assign(&v) {
                return false;
            }
        }
        if !self.locals[idx].is_plain_scalar_store_slot() {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        // The declaration steps the general store runs for every `my`.
        self.clear_var_default(name);
        let sym = code.locals_sym.get(idx).copied();
        if !self.no_readonly_vars()
            && let Some(sym) = sym
        {
            self.unmark_readonly_sym(sym);
        }
        if !self.lexicals.constant_var_names_seen.is_empty()
            && self
                .lexicals
                .constant_var_names_seen
                .contains(name.as_str())
        {
            self.clear_constant_marker(name);
        }
        self.clear_bind_decl_name_keys(code, idx);
        self.drop_stale_env_binding(sym, name);
        // The bind's own verdict, as the general store applies it.
        let Some(kind) = kind else {
            self.locals[idx] = Self::update_proxy_closure_envs(v, name);
            return true;
        };
        match sym {
            Some(sym) => self.mark_readonly_sym_with(sym, kind),
            None => self.mark_readonly_with(name, kind),
        }
        self.locals[idx] = Self::readonly_value_binding(v, kind);
        true
    }

    /// Clear the name-keyed binding metadata a fresh `my $x := ...` drops,
    /// as the general declaration store does: a sigilless-readonly marker
    /// and a forward `:=` alias key of the name visible from this frame
    /// describe an earlier binding, not this one.
    // Cost: O(d) env probe per key, d = env chain depth; O(1) when no key of
    // the name ever existed.
    fn clear_bind_decl_name_keys(&mut self, code: &CompiledCode, idx: usize) {
        if crate::env::sigilless_readonly_keys_possible()
            && let Some(sym) = code.readonly_sym(idx)
            && crate::symbol::maybe_env_key(sym)
            && self.env().contains_key_sym(sym)
        {
            self.env_mut().remove_sym(sym);
        }
        self.clear_lean_term_alias(code, idx);
    }

    /// A cell or Proxy an earlier binding of the name left in the visible
    /// env must not outlive a fresh binding: a later `$x = v` lazy-syncs a
    /// Proxy from env and would run ITS STORE (#9244). The general
    /// declaration store replaces it the same way; a name that was never an
    /// env key cannot have one.
    // Cost: O(d) env probe, d = env chain depth; O(1) when the name was
    // never an env key.
    fn drop_stale_env_binding(&mut self, sym: Option<crate::symbol::Symbol>, name: &str) {
        if let Some(sym) = sym
            && crate::symbol::maybe_env_key(sym)
            && matches!(
                self.env().get_sym(sym).map(Value::view),
                Some(ValueView::ContainerRef(_) | ValueView::Proxy { .. })
            )
        {
            if self.lexicals.our_scalar_cell_names.contains(name) {
                self.env_mut().remove_sym(sym);
            } else {
                self.env_mut().insert_sym(sym, Value::NIL);
            }
        }
    }

    /// The `SetLocal` store of `my $x := $y` (#17874): a `$` scalar's `:=`
    /// declaration whose source is another `$` scalar of this frame, both
    /// slots their variables' only homes (no closure, named sub, reflective
    /// lookup or thread reaches either name; `env_free_scalar_bind_static`).
    ///
    /// The general store binds such a pair by seating one shared
    /// `ContainerRef` cell in both slots: the source's own cell when it has
    /// one, else a fresh cell around its value, decided writable. Everything
    /// else it does is name-keyed -- the env mirrors of both names, the
    /// ancestor-frame splice, the sigilless alias key -- and nothing reads
    /// those for env-free slots. So the lane does the declaration's own
    /// clearing steps (`exec_set_local_bind_decl_fast`'s) and seats the cell.
    ///
    /// Declines (`false`, nothing consumed) for anything else: a typed or
    /// readonly source or target, a source that is an attribute, the topic,
    /// an aggregate, a code value or holds a binding cell, a source cell
    /// another variable reached by name, or any pending store flavour beyond
    /// the declaration's bind.
    // Cost: O(1).
    pub(super) fn exec_set_local_bind_decl_var_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> bool {
        let idx = idx as usize;
        if !self.mark_ctx.only_scalar_var_bind_declaration_marks()
            || self.array_share_source_pending()
        {
            return false;
        }
        let Some(top) = self.stack.last() else {
            return false;
        };
        // The compile-time slot `WrapVarRef` resolved for the source.
        let (ValueView::VarRef { name: src_sym, .. }, Some(src)) = (top.view(), top.varref_slot())
        else {
            return false;
        };
        let src = src as usize;
        if code.locals_sym.get(src).copied() != Some(src_sym)
            || !self
                .locals
                .get(idx)
                .is_some_and(Value::is_plain_scalar_store_slot)
        {
            return false;
        }
        let Some(reuse_cell) = self.scalar_alias_bind_plan(code, idx, src) else {
            return false;
        };
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        self.commit_scalar_alias_bind(code, idx, src, reuse_cell);
        true
    }

    /// The checks [`Self::exec_set_local_bind_decl_var_fast`] and
    /// [`Self::try_fused_scalar_alias_bind_decl`] share for binding slot
    /// `idx` to slot `src`'s container: `None` declines; `Some(true)` reuses
    /// the source's own cell, `Some(false)` boxes its plain value in a fresh
    /// one. The caller checks the store flavour and the target slot's value.
    // Cost: O(1).
    fn scalar_alias_bind_plan(&self, code: &CompiledCode, idx: usize, src: usize) -> Option<bool> {
        if src == idx || src >= self.locals.len() || idx >= self.locals.len() {
            return None;
        }
        let src_sym = *code.locals_sym.get(src)?;
        if crate::symbol::wk::is_topic_slot_sym(src_sym) {
            return None;
        }
        let (name, src_name) = (code.locals.get(idx)?, code.locals.get(src)?);
        // A plain lexical: no topic, twigil (attribute, dynamic, `our`) or
        // sigil'd aggregate name.
        if src_name == "_" || !src_name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
            return None;
        }
        // A readonly source (a parameter) makes its alias readonly too, which
        // the general store records by name.
        if !self.no_readonly_vars() && self.readonly_kind_sym(src_sym).is_some() {
            return None;
        }
        let desc = code.simple_scalar_local_desc(idx)?;
        code.simple_scalar_local_desc(src)?;
        if code.declared_constraint(idx) != crate::binding_desc::DeclaredConstraint::Untyped
            || code.declared_constraint(src) != crate::binding_desc::DeclaredConstraint::Untyped
            || self.env_free_bind_decl_slot(code, name, idx).is_none()
            || self.env_free_bind_decl_slot(code, src_name, src).is_none()
            || !self.set_local_plain_cell_metadata_lanes_clear(code, idx, desc)
        {
            return None;
        }
        // The source's container: its own cell (not a binding cell, whose
        // rebind semantics the general store keeps), or its plain value,
        // which a fresh cell boxes. An aggregate or code value is aliased by
        // the general store's whole-container arm instead.
        let source = &self.locals[src];
        match source.view() {
            ValueView::ContainerRef(_) => {
                if source.container_ref_is_itemized() || Self::binding_cell_of(source).is_some() {
                    return None;
                }
                Some(true)
            }
            ValueView::Array(..) | ValueView::Hash(..) | ValueView::Sub(..) => None,
            _ if source.is_plain_scalar_store_slot() && !source.is_nil() => Some(false),
            _ => None,
        }
    }

    /// Seat the shared cell [`Self::scalar_alias_bind_plan`] chose in both
    /// slots, after the declaration steps the general store runs for every
    /// `my`.
    // Cost: O(1).
    fn commit_scalar_alias_bind(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        src: usize,
        reuse_cell: bool,
    ) {
        let (Some(name), Some(src_name)) = (code.locals.get(idx), code.locals.get(src)) else {
            return;
        };
        self.clear_var_default(name);
        let sym = code.locals_sym.get(idx).copied();
        if !self.no_readonly_vars()
            && let Some(sym) = sym
        {
            self.unmark_readonly_sym(sym);
        }
        if !self.lexicals.constant_var_names_seen.is_empty()
            && self
                .lexicals
                .constant_var_names_seen
                .contains(name.as_str())
        {
            self.clear_constant_marker(name);
        }
        self.clear_bind_decl_name_keys(code, idx);
        self.drop_stale_env_binding(sym, name);
        // The fresh cell around the source's plain value replaces it in the
        // source slot; a reused cell is already there, and is read in place
        // (a clone would cost a reference count and its release).
        if !reuse_cell {
            let fresh = self.locals[src].clone().into_container_ref();
            if let ValueView::ContainerRef(arc) = fresh.view() {
                self.register_container_cell_default_for_name(&arc, src_name);
            }
            self.mark_fresh_cell_declared_untyped(&fresh, src_name);
            self.locals[src] = fresh;
        }
        let container = &self.locals[src];
        // `.VAR.name` of either name reports the source variable (#16931),
        // which the general store answers from the alias key it writes.
        crate::value::name_container_cell(container, src_name);
        // The alias is exactly as writable as the source's container, which
        // a writable source leaves decided writable (see the general store).
        if let ValueView::ContainerRef(cell) = container.view()
            && cell.binding_decision().is_none()
        {
            cell.set_binding_decision(None);
        }
        // A loop body's target still holds the cell the previous iteration
        // bound: rewriting it would only trade one reference for another.
        if self.locals[idx].nanbox_bits() != self.locals[src].nanbox_bits() {
            self.locals[idx] = self.locals[src].clone();
        }
    }

    /// The whole `my $x := $y` statement at `op_idx` (#17874), for the JIT:
    /// the eight ops `SetVarDynamic` (bind declaration), `GetLocal(src)`,
    /// `ContainerizePair`, `WrapVarRef(src)`, the three marks and
    /// `SetLocal(dst)`, as one step. It is the env-free declaration branch of
    /// `exec_set_var_dynamic_op` followed by
    /// [`Self::exec_set_local_bind_decl_var_fast`], with `WrapVarRef`'s
    /// readonly hand-on cases checked up front; the intermediate stack values
    /// and marks are never observed. `false` = declined before any change:
    /// the caller runs the eight ops.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(super) fn try_fused_scalar_alias_bind_decl(
        &mut self,
        code: &CompiledCode,
        op_idx: usize,
    ) -> bool {
        let Some(
            &[
                OpCode::SetVarDynamic {
                    name_idx,
                    dynamic: false,
                    local_slot: Some(dst),
                    reset: crate::opcode::DeclReset::Fresh,
                    type_follows: false,
                    bind_declaration: true,
                    shadows_by_name: false,
                },
                OpCode::GetLocal(src),
                OpCode::ContainerizePair,
                OpCode::WrapVarRef {
                    name_idx: src_name_idx,
                    slot: wrap_slot,
                },
                OpCode::MarkBindContext,
                OpCode::MarkVarDeclContext,
                OpCode::MarkScalarBindContext,
                OpCode::SetLocal(store_slot),
            ],
        ) = code.ops.get(op_idx..op_idx + 8)
        else {
            return false;
        };
        let (dst, src) = (dst as usize, src as usize);
        if wrap_slot as usize != src
            || store_slot as usize != dst
            || !self.mark_ctx.store_flags_clear()
            || self.array_share_source_pending()
            || code.locals_sym.get(dst).copied() != Some(code.const_sym(name_idx))
        {
            return false;
        }
        let src_sym = code.const_sym(src_name_idx);
        if code.locals_sym.get(src).copied() != Some(src_sym)
            || code.container_ref_capture_syms.contains(&src_sym)
            || self.readonly_term_holds_value(code, src as u32)
            || self.marked_readonly_term(code, src as u32, src_sym)
        {
            return false;
        }
        // `WrapVarRef`'s third hand-on case, `wrap_source_readonly_binding`,
        // cannot hold for a source the plan accepts: that source is a binding
        // cell of none (so carries no rebind decision) and has no readonly
        // registry entry.
        let Some(reuse_cell) = self.scalar_alias_bind_plan(code, dst, src) else {
            return false;
        };
        // -- committed --
        // `SetVarDynamic`'s env-free declaration branch.
        let name = Self::const_str(code, name_idx);
        self.set_var_dynamic(name, false);
        self.vm_set_var_type_constraint_for(name, Some(code.const_sym(name_idx)), None);
        self.commit_scalar_alias_bind(code, dst, src, reuse_cell);
        true
    }
}
