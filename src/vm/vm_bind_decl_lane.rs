//! The env-free lane for a `$` scalar's `:=` declaration (`my $x := EXPR`),
//! split from `vm_decl_lane.rs`, whose slot predicate it shares
//! ([`Interpreter::env_free_bind_decl_slot`]). ADR-18244 stage B (#18274).
use super::*;

/// How `my $x := $y` binds: [`Interpreter::scalar_alias_bind_plan`].
#[derive(Clone, Copy)]
pub(super) struct ScalarAliasBind {
    /// The source slot already holds its own cell; else a fresh cell boxes
    /// its plain value.
    reuse_cell: bool,
    /// The source is a parameter, so the alias refuses assignment as it does.
    readonly: bool,
}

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
            || !crate::vm::vm_value_binding::binding_cell_keeps_value_semantics(v)
            || crate::vm::vm_value_binding::bind_source_is_type_object(v)
            || !crate::vm::vm_value_binding::bind_source_has_no_container(v)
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
        if !self.bind_decl_replaces(code, idx) {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        // The declaration steps the general store runs for every `my`.
        let sym = code.locals_sym.get(idx).copied();
        self.clear_decl_name_markers(name, sym);
        self.clear_bind_decl_name_keys(code, idx);
        self.drop_stale_env_binding(sym, name);
        // The bind's own verdict, as the general store applies it.
        let Some(kind) = kind else {
            self.locals[idx] = crate::vm::vm_var_ops::update_proxy_closure_envs(v, name);
            return true;
        };
        match sym {
            Some(sym) => self.lexicals.mark_readonly_sym_with(sym, kind),
            None => self.lexicals.mark_readonly_with(name, kind),
        }
        self.locals[idx] = Self::readonly_value_binding(v, kind);
        true
    }

    /// Whether a `:=` declaration only replaces what slot `idx` still holds: a
    /// value, or the cell the declaration itself bound a turn before. The body
    /// of an `nqp::while` is no block, so its slots are not reset between turns
    /// (#15786). A cell that other code reaches by the name is no such cell:
    /// the slot of a variable that a `use` imports holds the one the module's
    /// routines write, and the general store binds the name with the slot.
    // Cost: O(1), a tag probe; for a slot that holds a cell also O(d), d =
    // depth of the env chain.
    #[inline]
    pub(super) fn bind_decl_replaces(&self, code: &CompiledCode, idx: usize) -> bool {
        self.locals.get(idx).is_some_and(|held| {
            held.is_plain_scalar_store_slot()
                || held.is_container_ref()
                    && !code.locals_sym.get(idx).is_some_and(|name| {
                        self.env()
                            .get_sym(*name)
                            .is_some_and(|named| named.same_binding(held))
                    })
        })
    }

    /// The `SetLocal` store that binds a call's result to the temporary
    /// `$o.a[1] += 1` and `f()<k>++` change it through
    /// (`ast::call_result::is_result_temporary`), when the result is an array,
    /// a hash or a container cell.
    ///
    /// No source names the temporary, so nothing can assign to it, capture it
    /// or have left a marker on its name: the bind seats the container in the
    /// slot. The env binding follows, because the general element store finds
    /// a temporary by its name.
    ///
    /// Declines (`false`, nothing consumed) for any other value.
    // Cost: O(1) expected.
    pub(super) fn exec_set_local_bind_result_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> bool {
        let idx = idx as usize;
        if !code.is_result_temporary_slot(idx)
            || !self.mark_ctx.only_result_bind_marks()
            || self.array_share_source_pending()
        {
            return false;
        }
        let Some(v) = self.stack.last() else {
            return false;
        };
        let bindable = match v.view() {
            ValueView::ContainerRef(_) => {
                !v.container_ref_is_itemized() && Self::binding_cell_of(v).is_none()
            }
            ValueView::Array(_, kind) => kind.is_real_array() && !kind.is_itemized(),
            ValueView::Hash(_) => !v.hash_is_itemized(),
            _ => false,
        };
        let (Some(sym), true, true) = (
            code.locals_sym.get(idx).copied(),
            bindable,
            idx < self.locals.len(),
        ) else {
            return false;
        };
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        self.env_mut().insert_sym(sym, v.clone());
        self.locals[idx] = v;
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
    /// A parameter's alias is readonly: its cell stays undecided and its name
    /// gets the parameter's mark, as in the general store.
    ///
    /// Declines (`false`, nothing consumed) for anything else: a typed source
    /// or target, a source bound to a value, a source that is an attribute, the topic,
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
        if code.locals_sym.get(src).copied() != Some(src_sym) || !self.bind_decl_replaces(code, idx)
        {
            return false;
        }
        let Some(plan) = self.scalar_alias_bind_plan(code, idx, src) else {
            return false;
        };
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        self.commit_scalar_alias_bind(code, idx, src, plan);
        true
    }

    /// The `SetLocal` store of `my $x := @a[EXPR]` / `my $x := %h{EXPR}`
    /// (#17874) whose subscript has already run: the stack holds the
    /// per-site `__mutsu_bind_index_ref_N` tag around the element's own
    /// promoted cell. The cell of an attribute (`my $x := $!a`) or of the
    /// topic is bound the same way ([`Self::unnamed_source_cell`]). This is the tail of
    /// `Self::try_fused_element_bind_decl` for a subscript the fused step
    /// does not take (a computed key, `@ch[$i]`): the tag names no source
    /// (`scalar_index_bind_names_no_source`), so on an env-free untyped slot
    /// the general store's whole effect is the declaration steps and seating
    /// the cell.
    ///
    /// Declines (`false`, nothing consumed) for anything else: another store
    /// flavour, a non-builtin typed or env-visible target, or a result that is not a
    /// plain element cell (a deferred missing-key entry, an immutable
    /// element, a binding cell).
    // Cost: O(1).
    pub(super) fn exec_set_local_bind_decl_elem_fast(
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
        let (Some(name), Some(desc)) = (code.locals.get(idx), code.simple_scalar_local_desc(idx))
        else {
            return false;
        };
        match code.declared_constraint(idx) {
            crate::binding_desc::DeclaredConstraint::Untyped => {}
            // `my Str $chunk := @ch[$i]`: a baked builtin constraint whose
            // type the element's current value has exactly; anything else
            // (a subtype, a failing check) takes the general binder.
            crate::binding_desc::DeclaredConstraint::NonNative => {
                let Some(value) = self.stack.last().map(|source| match source.as_varref() {
                    Some((_, held, _)) => held.deref_container(),
                    None => source.deref_container(),
                }) else {
                    return false;
                };
                if !self.baked_slot_constraint(code, idx).is_some_and(|tc| {
                    super::vm_var_assign_set_local::builtin_value_type_exact(&tc, &value)
                }) {
                    return false;
                }
            }
            _ => return false,
        }
        if self.env_free_bind_decl_slot(code, name, idx).is_none()
            || !self.set_local_plain_cell_metadata_lanes_clear(code, idx, desc)
            || !self.bind_decl_replaces(code, idx)
        {
            return false;
        }
        // Asked last: it may turn the topic's element into a container, which
        // the general store would do itself and then not find done.
        let Some(cell) = self.unnamed_source_cell(code) else {
            return false;
        };
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        self.seat_bound_cell(code, idx, cell);
        true
    }

    /// The checks [`Self::exec_set_local_bind_decl_var_fast`] and
    /// `Self::try_fused_scalar_alias_bind_decl` share for binding slot
    /// `idx` to slot `src`'s container: `None` declines. The caller checks the
    /// store flavour and the target slot's value.
    // Cost: O(1); as `source_readonly_kind` for a source marked readonly.
    fn scalar_alias_bind_plan(
        &self,
        code: &CompiledCode,
        idx: usize,
        src: usize,
    ) -> Option<ScalarAliasBind> {
        if src == idx || src >= self.locals.len() || idx >= self.locals.len() {
            return None;
        }
        let name = code.locals.get(idx)?;
        let desc = code.simple_scalar_local_desc(idx)?;
        if code.declared_constraint(idx) != crate::binding_desc::DeclaredConstraint::Untyped
            || self.env_free_bind_decl_slot(code, name, idx).is_none()
            || !self.set_local_plain_cell_metadata_lanes_clear(code, idx, desc)
        {
            return None;
        }
        self.alias_source_plan(code, src)
    }

    /// The half of [`Self::scalar_alias_bind_plan`] that asks the source: how
    /// slot `src`'s container is shared, `None` when only the general store
    /// can.
    // Cost: O(1); as `source_readonly_kind` for a source marked readonly.
    pub(super) fn alias_source_plan(
        &self,
        code: &CompiledCode,
        src: usize,
    ) -> Option<ScalarAliasBind> {
        let src_sym = *code.locals_sym.get(src)?;
        if crate::symbol::wk::is_topic_slot_sym(src_sym) {
            return None;
        }
        let src_name = code.locals.get(src)?;
        // A plain lexical: no topic, twigil (attribute, dynamic, `our`) or
        // sigil'd aggregate name.
        if src_name == "_" || !src_name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
            return None;
        }
        // A parameter makes its alias readonly too. A source bound to a value
        // hands that value on (`WrapVarRef`), so it is no alias at all.
        let readonly = if !self.lexicals.no_readonly_vars()
            && self.lexicals.readonly_kind_sym(src_sym).is_some()
        {
            self.source_readonly_kind(src_name)
        } else {
            None
        };
        if readonly.is_some_and(|kind| kind != crate::ast::ReadonlyKind::Alias) {
            return None;
        }
        code.simple_scalar_local_desc(src)?;
        // A native source (`my int $i`) keeps its type on the shared cell
        // (`commit_scalar_alias_bind` seeds it), as the general store does.
        use crate::binding_desc::DeclaredConstraint as Dc;
        if !matches!(
            code.declared_constraint(src),
            Dc::Untyped | Dc::NativeInt | Dc::NativeNum | Dc::NativeStr
        ) || self.env_free_bind_decl_slot(code, src_name, src).is_none()
        {
            return None;
        }
        // The source's container: its own cell (not a binding cell, whose
        // rebind semantics the general store keeps), or its plain value,
        // which a fresh cell boxes. An aggregate or code value is aliased by
        // the general store's whole-container arm instead.
        let source = &self.locals[src];
        let reuse_cell = match source.view() {
            ValueView::ContainerRef(_) => {
                if source.container_ref_is_itemized() || Self::binding_cell_of(source).is_some() {
                    return None;
                }
                true
            }
            ValueView::Array(..) | ValueView::Hash(..) | ValueView::Sub(..) => return None,
            _ if source.is_plain_scalar_store_slot() && !source.is_nil() => false,
            _ => return None,
        };
        Some(ScalarAliasBind {
            reuse_cell,
            readonly: readonly.is_some(),
        })
    }

    /// The declaration steps the general store runs for every `my $x := ...`
    /// whose slot is env-free: the name's inherited default, readonly mark,
    /// constant marker, binding keys and stale env cell describe an earlier
    /// binding, not this one.
    // Cost: O(1) when no such metadata of the name exists.
    pub(super) fn bind_decl_clear_steps(&mut self, code: &CompiledCode, idx: usize) {
        let Some(name) = code.locals.get(idx) else {
            return;
        };
        let sym = code.locals_sym.get(idx).copied();
        self.clear_decl_name_markers(name, sym);
        self.clear_bind_decl_name_keys(code, idx);
        self.drop_stale_env_binding(sym, name);
    }

    /// Seat the shared cell [`Self::scalar_alias_bind_plan`] chose in both
    /// slots, after the declaration steps the general store runs for every
    /// `my`.
    // Cost: O(1).
    pub(super) fn commit_scalar_alias_bind(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        src: usize,
        ScalarAliasBind {
            reuse_cell,
            readonly,
        }: ScalarAliasBind,
    ) {
        let Some(src_name) = code.locals.get(src) else {
            return;
        };
        self.bind_decl_clear_steps(code, idx);
        // The fresh cell around the source's plain value replaces it in the
        // source slot; a reused cell is already there, and is read in place
        // (a clone would cost a reference count and its release).
        if !reuse_cell {
            let fresh = self.locals[src].clone().into_container_ref();
            if code.declared_constraint(src) == crate::binding_desc::DeclaredConstraint::Untyped {
                if let ValueView::ContainerRef(arc) = fresh.view() {
                    self.register_container_cell_default_for_name(&arc, src_name);
                }
                self.mark_fresh_cell_declared_untyped(&fresh, src_name);
            } else {
                self.register_held_slot_cell_constraint(code, src, &fresh, src_name);
            }
            self.locals[src] = fresh;
        }
        let container = &self.locals[src];
        // `.VAR.name` of either name reports the source variable (#16931),
        // which the general store answers from the alias key it writes.
        crate::value::name_container_cell(container, src_name);
        // The alias is exactly as writable as the source's container, which
        // a writable source leaves decided writable (see the general store).
        // A readonly one leaves it undecided and marks the alias's name, which
        // the assignment check asks.
        if readonly {
            let kind = crate::ast::ReadonlyKind::Alias;
            match code.locals_sym.get(idx).copied() {
                Some(sym) => self.lexicals.mark_readonly_sym_with(sym, kind),
                None => self.lexicals.mark_readonly_with(&code.locals[idx], kind),
            }
        } else if let ValueView::ContainerRef(cell) = container.view()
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
                    ..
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
        // cell of none (so carries no rebind decision) and is writable or
        // readonly as a parameter is, which `WrapVarRef` names all the same.
        let Some(plan) = self.scalar_alias_bind_plan(code, dst, src) else {
            return false;
        };
        // -- committed --
        // `SetVarDynamic`'s env-free declaration branch.
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        self.set_var_dynamic(name, false);
        self.vm_set_var_type_constraint_for(name, Some(code.const_sym(name_idx)), None);
        self.commit_scalar_alias_bind(code, dst, src, plan);
        true
    }

    /// The whole `my $x := %h<k>` / `my $x := @a[i]` statement at `op_idx`
    /// (#17874), for the JIT: `SetVarDynamic` (bind declaration),
    /// `GetLocal(agg)`, `LoadConst(key)`, `IndexAutovivifyLazyTerminal`,
    /// `ContainerizePair`, `WrapVarRef` (the per-site
    /// `__mutsu_bind_index_ref_N` tag), the three marks and `SetLocal(dst)`.
    ///
    /// The subscript runs as the op does, promoting the element to its own
    /// cell. When the target slot is env-free and the result is a plain
    /// element cell, the general store's whole effect is to seat that cell
    /// (the tag names no source, `scalar_index_bind_names_no_source`), which
    /// this does after `SetVarDynamic`'s env-free branch and the declaration
    /// steps. See [`ElementBindDecl`] for what the caller still runs.
    // Cost: O(1) plus the subscript's own cost.
    #[cfg(feature = "jit")]
    pub(super) fn try_fused_element_bind_decl(
        &mut self,
        code: &CompiledCode,
        op_idx: usize,
    ) -> Result<ElementBindDecl, RuntimeError> {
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
                OpCode::GetLocal(agg),
                OpCode::LoadConst(key_idx),
                OpCode::IndexAutovivifyLazyTerminal {
                    is_positional,
                    raw_list_elem: true,
                },
                OpCode::ContainerizePair,
                OpCode::WrapVarRef {
                    name_idx: tag_idx,
                    slot: u32::MAX,
                    ..
                },
                OpCode::MarkBindContext,
                OpCode::MarkVarDeclContext,
                OpCode::MarkScalarBindContext,
                OpCode::SetLocal(store_slot),
            ],
        ) = code.ops.get(op_idx..op_idx + 10)
        else {
            return Ok(ElementBindDecl::Declined);
        };
        let (dst, agg) = (dst as usize, agg as usize);
        if store_slot as usize != dst
            || agg == dst
            || agg >= self.locals.len()
            || !code
                .const_sym(tag_idx)
                .as_str()
                .starts_with("__mutsu_bind_index_ref_")
            || !self.bind_decl_target_ok(code, dst, name_idx)
        {
            return Ok(ElementBindDecl::Declined);
        }
        // A plain local aggregate read straight from its slot, and a literal
        // key of the subscript's kind.
        let aggregate = &self.locals[agg];
        let key = &code.constants[key_idx as usize];
        if !element_bind_shape_ok(aggregate, key, is_positional) {
            return Ok(ElementBindDecl::Declined);
        }
        self.stack.push(aggregate.clone());
        self.stack.push(key.clone());
        self.seat_element_bind_decl(code, name_idx, dst, is_positional)
    }

    /// The fused element bind declaration's subscript and store, with the
    /// aggregate and the key on the stack ([`element_bind_shape_ok`] holds
    /// for them, and [`Self::bind_decl_target_ok`] for `dst`): the subscript
    /// runs as `IndexAutovivifyLazyTerminal` does, and a plain element cell
    /// is seated in `dst` after the declaration steps. Anything else is
    /// left on the stack for the general ops ([`ElementBindDecl::IndexedOnly`]).
    // Cost: O(1) plus the subscript's own cost.
    #[cfg(feature = "jit")]
    pub(super) fn seat_element_bind_decl(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        dst: usize,
        is_positional: bool,
    ) -> Result<ElementBindDecl, RuntimeError> {
        self.exec_index_autovivify_lazy_op_raw_list_elem(true, is_positional, true)?;
        // The element's own promoted cell: the binding. Anything else (a
        // deferred missing-key entry, an immutable element) is left on the
        // stack for the general ops.
        let plain_cell = self.stack.last().is_some_and(|v| {
            v.is_container_ref()
                && !v.container_ref_is_itemized()
                && Self::binding_cell_of(v).is_none()
        });
        if !plain_cell {
            return Ok(ElementBindDecl::IndexedOnly);
        }
        let cell = self.stack.pop().unwrap_or(Value::NIL);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        self.set_var_dynamic(name, false);
        self.vm_set_var_type_constraint_for(name, Some(code.const_sym(name_idx)), None);
        self.bind_decl_clear_steps(code, dst);
        if self.locals[dst].nanbox_bits() != cell.nanbox_bits() {
            self.locals[dst] = cell;
        }
        Ok(ElementBindDecl::Done)
    }

    /// The checks both fused bind-declaration lanes make on the declared
    /// slot `dst` of a `SetVarDynamic` naming `name_idx`: no pending store
    /// flavour, an untyped plain `$` scalar whose slot is its only home.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(super) fn bind_decl_target_ok(
        &self,
        code: &CompiledCode,
        dst: usize,
        name_idx: u32,
    ) -> bool {
        if dst >= self.locals.len()
            || !self.mark_ctx.store_flags_clear()
            || self.array_share_source_pending()
            || code.locals_sym.get(dst).copied() != Some(code.const_sym(name_idx))
        {
            return false;
        }
        let (Some(name), Some(desc)) = (code.locals.get(dst), code.simple_scalar_local_desc(dst))
        else {
            return false;
        };
        code.declared_constraint(dst) == crate::binding_desc::DeclaredConstraint::Untyped
            && self.env_free_bind_decl_slot(code, name, dst).is_some()
            && self.set_local_plain_cell_metadata_lanes_clear(code, dst, desc)
    }
}

/// Whether a fused element bind declaration takes `aggregate[key]`: an
/// unitemized `Array` with a non-negative `Int` index, or an unitemized
/// `Hash` with a `Str` key, the aggregate a plain local read.
// Cost: O(1).
#[cfg(feature = "jit")]
pub(super) fn element_bind_shape_ok(aggregate: &Value, key: &Value, is_positional: bool) -> bool {
    let shape_ok = if is_positional {
        matches!(aggregate.view(), ValueView::Array(_, kind) if !kind.is_itemized())
            && matches!(key.view(), ValueView::Int(i) if i >= 0)
    } else {
        matches!(aggregate.view(), ValueView::Hash(_))
            && !aggregate.hash_is_itemized()
            && key.is_str_value()
    };
    shape_ok && aggregate.is_plain_local_read()
}

/// What [`Interpreter::try_fused_element_bind_decl`] did.
#[cfg(feature = "jit")]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum ElementBindDecl {
    /// Nothing ran: the statement's ops run as compiled.
    Declined,
    /// The subscript ran and its result is on the stack; the declaration
    /// (`SetVarDynamic`) and the ops after the subscript remain.
    IndexedOnly,
    /// The whole statement ran.
    Done,
}
