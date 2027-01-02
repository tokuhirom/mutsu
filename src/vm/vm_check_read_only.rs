//! `OpCode::CheckReadOnly`: the check every whole-variable assignment runs
//! before its store. One implementation, shared by the interpreter's dispatch
//! arm and the JIT's dedicated shim (#10955).

pub(super) use super::vm_check_read_only_binding::FreeVarBinding;
use super::*;

impl Interpreter {
    /// Refuse an assignment to the readonly variable `code.constants[name_idx]`,
    /// or let it through. A sigilless/`constant` term bound to an object with a
    /// user `STORE` is let through with the `SIGILLESS_STORE` mark set, so the
    /// store that follows calls that `STORE`.
    ///
    /// This runs on every whole-variable assignment, per iteration in a tight
    /// loop, so the common case is kept to the gated probes: the name string is
    /// only fetched by the paths that use it.
    // Cost: O(1) (gated hashed probes; the error path is cold).
    #[inline]
    pub(super) fn exec_check_read_only_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        if self.read_only_check_clear(code, name_idx) {
            return Ok(());
        }
        self.exec_check_read_only_op_gated(code, name_idx)
    }

    /// Whether the readonly check of `code.constants[name_idx]` has nothing to
    /// refuse and nothing to mark: every branch of
    /// [`Self::exec_check_read_only_op_gated`] is gated off. No readonly
    /// binding cell exists anywhere, the name is no readonly term of this
    /// chunk, it carries no readonly mark, and no sigilless readonly marker can
    /// exist for it. That is the plain variable's case, answered with a few
    /// loads and without the full check's frame.
    // Cost: O(1).
    #[inline]
    pub(super) fn read_only_check_clear(&self, code: &CompiledCode, name_idx: u32) -> bool {
        let sym = code.const_sym(name_idx);
        (!crate::value::readonly_binding_cells_possible()
            || code
                .sole_local_slot_of_const(name_idx)
                .is_some_and(|slot| self.local_slot_holds_no_cell_at(slot))
                && !(crate::vm::vm_rw_attr_container::attr_bound_to_value_possible()
                    && crate::vm::vm_value_helpers::const_str(code, name_idx).starts_with('!')))
            && self.read_only_check_clear_rest(code, sym)
    }

    /// [`Self::read_only_check_clear`] for an already-resolved name.
    // Cost: O(1).
    #[inline]
    pub(super) fn read_only_check_clear_sym(
        &self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
    ) -> bool {
        (!crate::value::readonly_binding_cells_possible()
            || self.local_slot_holds_no_cell(code, sym))
            && self.read_only_check_clear_rest(code, sym)
    }

    /// The gates of [`Self::read_only_check_clear_sym`] after the
    /// readonly-binding-cell one.
    // Cost: O(1).
    #[inline]
    fn read_only_check_clear_rest(&self, code: &CompiledCode, sym: crate::symbol::Symbol) -> bool {
        !crate::env::sigilless_readonly_key_possible_for(sym)
            && !lean_readonly_term_named(code, sym)
            && !self.lexicals.is_readonly_sym(sym)
            && !self.light_sigilless_readonly_live()
    }

    /// Whether `sym` names exactly one local slot of `code` and that slot holds
    /// no cell: the gated path's readonly-binding-cell question
    /// ([`Self::slot_rebind_decision`]) then has no answer, so a readonly
    /// binding cell existing elsewhere in the program does not send this
    /// check down that path. Upstream `Test` makes such cells, so every
    /// `$x += ...` of a file that loads it took the full check (#7565).
    // Cost: O(1) expected (one probe of the chunk's slot index).
    #[inline]
    fn local_slot_holds_no_cell(&self, code: &CompiledCode, sym: crate::symbol::Symbol) -> bool {
        match code.local_slots_of(sym) {
            [slot] => self.local_slot_holds_no_cell_at(*slot),
            _ => false,
        }
    }

    /// Whether local `slot` exists and holds no cell.
    // Cost: O(1).
    #[inline]
    fn local_slot_holds_no_cell_at(&self, slot: u32) -> bool {
        self.locals
            .get(slot as usize)
            .is_some_and(|value| !value.is_container_ref())
    }

    /// [`Self::exec_check_read_only_op`] once its gates did not all clear.
    // Cost: O(1) (gated hashed probes; the error path is cold).
    #[inline(never)]
    pub(super) fn exec_check_read_only_op_gated(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        // A readonly sigilless term (ADR-17376): the slot decides, exactly as
        // the marker branch below would.
        if lean_readonly_term_named(code, code.const_sym(name_idx)) {
            return self.lean_readonly_term_assign(code, name_idx);
        }
        // A light-bound sigilless parameter whose verdict the frame's record
        // keeps (#19455): readonly decides as the marker branch below would,
        // writable lets the store through (it shadows any same-named marker
        // an outer frame left visible).
        match self.light_sigilless_sym_mark(code, code.const_sym(name_idx)) {
            Some(true) => return self.lean_readonly_term_assign(code, name_idx),
            Some(false) => return Ok(()),
            None => {}
        }
        // A free variable (not a local of this code) resolves to a binding in
        // another frame. When that binding is a readonly binding cell, the
        // cell's kind is the answer: the registry below is keyed by name and
        // may hold a same-named mark of whichever frame called this one
        // (ADR-11142, #11142). Gated on any such cell existing at all.
        // A binding its declaring frame decided is writable answers too: the
        // registry is then not asked at all (#11165).
        let mut binding_decided_writable = false;
        if Self::free_binding_may_decide(crate::vm::vm_value_helpers::const_str(code, name_idx)) {
            // One probe of the chunk's slot index settles both questions: a name
            // that owns a slot is never a free variable, and a name that does
            // not has no slot to hold a rebound cell.
            let sym = code.const_sym(name_idx);
            let decision = match code.local_slots_of(sym) {
                [] => match self.lexsub_frame_cell(code, name_idx) {
                    Some(cell) => {
                        crate::vm::vm_check_read_only_binding::binding_chain_decision(cell.clone())
                    }
                    None => self.free_var_nonlocal_decision(
                        crate::vm::vm_value_helpers::const_str(code, name_idx),
                        sym,
                    ),
                },
                [slot] => self.slot_rebind_decision(*slot),
                _ => None,
            };
            let decision = decision.or_else(|| {
                self.attr_bound_decision(crate::vm::vm_value_helpers::const_str(code, name_idx))
            });
            match decision {
                Some(FreeVarBinding::Readonly(kind, bound)) => {
                    let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
                    return self.store_into_readonly_binding(name, kind, &bound);
                }
                // The marks below are those of whichever same-named term the
                // calling frame binds.
                Some(FreeVarBinding::Writable)
                    if code.local_slots_of(code.const_sym(name_idx)).is_empty()
                        && crate::vm::vm_value_helpers::const_str(code, name_idx)
                            .starts_with('\\') =>
                {
                    self.mark_store_into_free_object(code.const_sym(name_idx));
                    return Ok(());
                }
                Some(FreeVarBinding::Writable) => binding_decided_writable = true,
                None => {}
            }
        }
        // Probe through the pre-interned constant Symbol:
        // `check_readonly_for_modify(name)` would re-intern the name on each
        // execution just to miss the set. The error construction (readonly
        // hit) is the cold path.
        if !binding_decided_writable && self.lexicals.is_readonly_sym(code.const_sym(name_idx)) {
            let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
            if self.whole_store_decided_by_value(name, code.const_sym(name_idx))
                || self
                    .bound_positional_store_holder(code, name, code.const_sym(name_idx))
                    .is_some()
            {
                return Ok(());
            }
            // A store to the constant `K::@B` that holds a List goes to its
            // elements, and the first one that is a value refuses it.
            let sym = code.const_sym(name_idx);
            if crate::qualified::is_qualified(sym)
                && let Some(held) = self.variable_or_package_constant(sym)
                && let ValueView::Array(items, crate::value::ArrayKind::List) =
                    held.deref_container().view()
                && let Some(first) = items.first()
                && !first.is_container_ref()
            {
                return Err(RuntimeError::assignment_to_bound_value(first.clone()));
            }
            // A term that IS its value (`constant term:<$x> =
            // Obj.new`, `constant x = ...`) bound to an object with a
            // user `STORE` is assignable, as a sigilless `my \x` is
            // below (#9566).
            if self.lexicals.readonly_kind(name) == Some(crate::ast::ReadonlyKind::ImmutableValue)
                && self.sigilless_value_has_store(code, name)
            {
                self.sigilless_store_context().set(true);
                return Ok(());
            }
            self.check_readonly_for_modify(name)?;
        }
        // Also check env-based readonly status set by cross-scope
        // `:=` binding (e.g. binding to a readonly sub parameter
        // in a closure).  The readonly_vars set is scope-local
        // and gets restored on frame pop, but the env key persists.
        if crate::env::sigilless_readonly_key_possible_for(code.const_sym(name_idx)) {
            let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
            let readonly_key = crate::runtime::sigilless_readonly_key(name);
            if matches!(
                self.env().get_sym(readonly_key).map(Value::view),
                Some(ValueView::Bool(true))
            ) {
                // An object with a user `STORE` is its own container
                // (rakudo's p6store falls back to `.STORE`): let the
                // assignment through and have the store that follows
                // call it (#9551, FixedInt).
                if self.sigilless_value_has_store(code, name) {
                    self.sigilless_store_context().set(true);
                    return Ok(());
                }
                // A sigilless term (`my \\c = 5`) IS the value, so
                // rakudo names the value in the error: "Cannot modify
                // an immutable Int (5)". A slot-only term (a lean bound
                // term, ADR-17376) has no env mirror to read it from.
                if let [slot] = code.local_slots_of(code.const_sym(name_idx))
                    && let Some(value) = self.locals.get(*slot as usize)
                    && !value.is_nil()
                {
                    return Err(RuntimeError::assignment_to_bound_value(
                        value.deref_container(),
                    ));
                }
                return Err(self.immutable_value_error(name));
            }
        }
        Ok(())
    }

    /// Whether local `slot` is a readonly sigilless term holding a plain value
    /// (not a container a call result handed back): the term IS that value, so
    /// it passes the value where a variable would pass its container, and its
    /// `.VAR` is the value (ADR-17376). A sigilless parameter the light frame's
    /// record keeps as readonly is one too (#19455).
    // Cost: O(1).
    #[inline]
    pub(super) fn readonly_term_holds_value(&self, code: &CompiledCode, slot: u32) -> bool {
        let plain = |v: &Value| !v.is_container_ref() && !v.is_proxy_value() && !v.is_varref();
        if code.readonly_term_slot(slot as usize) {
            return self.locals.get(slot as usize).is_some_and(plain);
        }
        // A readonly parameter bound to an itemized Array (`f($[1, 2])`)
        // still has that item's Scalar for its `.VAR`, as the by-name
        // `.VAR` path decides for a marked parameter.
        self.light_sigilless_slot_mark(code, slot as usize) == Some(true)
            && self.locals.get(slot as usize).is_some_and(|v| {
                plain(v) && !matches!(v.view(), ValueView::Array(_, kind) if kind.is_itemized())
            })
    }

    /// Whether local `slot` is a sigilless name (`-> \e`, `my \x`) bound to a
    /// value: a name bound to a container holds its cell, a name bound to a
    /// missing element (`f(%h<k>)`) the entry a store will create, and an
    /// itemized aggregate stands for the `Scalar` around it (#24412).
    // Cost: O(1).
    pub(super) fn term_slot_has_no_container(&self, code: &CompiledCode, slot: u32) -> bool {
        code.locals
            .get(slot as usize)
            .is_some_and(|name| crate::term_names::term_spelling(name).is_some())
            && self.locals.get(slot as usize).is_some_and(|v| {
                !v.is_container_ref()
                    && !v.is_proxy_value()
                    && !v.is_varref()
                    && !v.is_hash_entry_ref_value()
                    && !v.hash_is_itemized()
                    && !matches!(v.view(), ValueView::Array(_, kind) if kind.is_itemized())
            })
            // A term that aliases a variable by name (`t` of `w($_)` for a
            // topic held in the env) leaves that variable's value in its slot.
            && !(self.lexicals.sigilless_alias_seen
                && self.env().contains_key_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(
                    code.locals_sym[slot as usize],
                )))
    }

    /// Whether local `slot` is a slot-closed `given` topic (ADR-19613) bound
    /// to a value rather than a container: `given 3`, `given (3, 4)`,
    /// `given @a`, a routine's decontainerized result. Such a topic has no
    /// `Scalar`, so its `.VAR` is the value itself, as in rakudo (#20049). A
    /// topic over a variable or an element holds that container's cell.
    // Cost: O(1).
    pub(super) fn given_topic_slot_holds_value(&self, code: &CompiledCode, slot: u32) -> bool {
        code.locals_sym
            .get(slot as usize)
            .is_some_and(|sym| *sym == crate::symbol::wk::given_topic())
            && self.locals.get(slot as usize).is_some_and(|v| {
                !v.is_container_ref()
                    && !v.is_proxy_value()
                    && !v.is_varref()
                    && !matches!(v.view(), ValueView::Array(_, kind) if kind.is_itemized())
            })
    }

    /// Whether local `slot` is a slot-closed `for` topic (ADR-19613 D1)
    /// holding a plain value while the loop marks `$_` read-only (a literal
    /// list's, a range's or an immutable source's item): it has no container
    /// to hand on, so a callee receives the value.
    // Cost: O(1) unless the slot is a `for` topic holding a plain value; then
    // one readonly-set probe.
    #[inline]
    pub(super) fn for_topic_slot_is_readonly_value(&self, code: &CompiledCode, slot: u32) -> bool {
        code.locals_sym.get(slot as usize).is_some_and(|sym| {
            *sym == crate::symbol::wk::for_topic() || *sym == crate::symbol::wk::loop_topic()
        }) && self
            .locals
            .get(slot as usize)
            .is_some_and(|v| !v.is_container_ref() && !v.is_proxy_value() && !v.is_varref())
            && self.lexicals.is_readonly("_")
    }

    /// [`Self::for_topic_slot_is_readonly_value`] for the topic named by a
    /// code that has no slot for it (`slot` is `u32::MAX`): a nested block
    /// reading the enclosing `for` loop's `$_` through the env. A plain value
    /// there that the loop marked read-only has no container to hand on.
    // Cost: O(1) unless `sym` is the topic; then one env probe and one
    // readonly-set probe.
    #[inline]
    pub(super) fn env_topic_is_readonly_value(
        &self,
        slot: u32,
        sym: crate::symbol::Symbol,
    ) -> bool {
        slot == u32::MAX
            && sym == crate::symbol::wk::topic()
            && self.lexicals.is_readonly("_")
            && self.env().get_sym(sym).is_some_and(|v| {
                // The loop's captured topic cell holds the item.
                let v = v.deref_container();
                !v.is_proxy_value() && !v.is_varref()
            })
    }

    /// Whether the sigiled variable `sym` in local `slot` is bound straight to
    /// a value (`my $i := 5`): it has no container to hand on, so a callee
    /// receives its value, an `is rw` parameter refuses it and a multi's
    /// `is rw` candidate does not match it, as in rakudo (ADR-19693 D2,
    /// #19694). The verdict is the one the assignment check
    /// (`exec_check_read_only_op_gated`) reaches for the same name.
    ///
    /// A readonly *alias* ([`ReadonlyKind::Alias`]: a readonly parameter, a
    /// pointy `for` parameter) is not handed on. The binders already refuse
    /// it by name (#19713), and a bind of it (`my $c := $ro`) must keep the
    /// alias, so that `$c = 3` still reports a readonly variable rather than
    /// an immutable value.
    ///
    /// [`ReadonlyKind::Alias`]: crate::ast::ReadonlyKind::Alias
    // Cost: O(1) when the gates clear; else O(c) for a binding cell's chain,
    // c bounded by `MAX_BINDING_CHAIN`, plus one readonly-set probe.
    pub(super) fn wrap_source_readonly_binding(
        &self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
        slot: u32,
    ) -> bool {
        if slot == u32::MAX || self.read_only_check_clear_sym(code, sym) {
            return false;
        }
        // A `$` variable's name carries no sigil. Aggregates are their own
        // containers, the topic has its own rules (`for_topic_slot_is_readonly_value`)
        // and a sigilless term is `marked_readonly_term`'s.
        let name = sym.as_str();
        if name.is_empty()
            || name == "_"
            || name.starts_with(['@', '%', '!', '.', '*', '?', '\\'])
            || crate::runtime::term_names::term_spelling(name).is_some()
        {
            return false;
        }
        if crate::value::readonly_binding_cells_possible() {
            match self.slot_rebind_decision(slot) {
                Some(FreeVarBinding::Readonly(kind, _)) => {
                    return kind != crate::ast::ReadonlyKind::Alias;
                }
                Some(FreeVarBinding::Writable) => return false,
                None => {}
            }
        }
        // Otherwise the readonly registry decides, as it does for the
        // assignment check. A value-bound slot may still hold a cell (mutsu's
        // representation of the bind), which is not a container the program
        // can write through.
        self.lexicals
            .readonly_kind_sym(sym)
            .is_some_and(|kind| kind != crate::ast::ReadonlyKind::Alias)
            && !self
                .locals
                .get(slot as usize)
                .is_some_and(|v| v.is_proxy_value())
    }

    /// `WrapVarRef`'s arm for [`Self::wrap_source_readonly_binding`]: when the
    /// source has no container, leave its value (not a cell) on the stack
    /// and say so.
    // Cost: as `wrap_source_readonly_binding`.
    pub(super) fn hand_on_readonly_binding_value(
        &mut self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
        slot: u32,
    ) -> bool {
        if !self.wrap_source_readonly_binding(code, sym, slot) {
            return false;
        }
        if let Some(top) = self.stack.last_mut()
            && top.is_container_ref()
        {
            *top = top.deref_container();
        }
        true
    }

    /// Whether local `slot`, a sigilless term named `sym`, carries the
    /// `__mutsu_sigilless_readonly::` marker its bind writes when the bound
    /// source was not a writable container (`MarkSigillessBind`). Such a term
    /// IS its value: a callee receives that value, not a container. A slot
    /// that holds a container, a Proxy or a variable reference is excluded.
    // Cost: O(1): a flag-word read when no sigilless marker exists anywhere,
    // else one env probe.
    pub(super) fn marked_readonly_term(
        &self,
        code: &CompiledCode,
        slot: u32,
        sym: crate::symbol::Symbol,
    ) -> bool {
        slot != u32::MAX
            && (crate::env::sigilless_readonly_keys_possible()
                || self.light_sigilless_readonly_live())
            && crate::runtime::term_names::term_spelling(sym.as_str()).is_some()
            // The slot holds the value itself: a term bound to a container,
            // a Proxy (a sigilless `\SELF` parameter) or a variable keeps
            // handing that on, as `readonly_term_holds_value` decides.
            && self
                .locals
                .get(slot as usize)
                .is_some_and(|v| !v.is_container_ref() && !v.is_proxy_value() && !v.is_varref())
            && match self.light_sigilless_slot_mark(code, slot as usize) {
                Some(readonly) => readonly,
                None => code.readonly_sym(slot as usize).is_some_and(|key| {
                    matches!(
                        self.env().get_sym(key).map(Value::view),
                        Some(ValueView::Bool(true))
                    )
                }),
            }
    }

    /// An assignment to a lean readonly term: what the env-marker branch of
    /// [`Self::exec_check_read_only_op`] decides for a marked term. A term
    /// bound to a mutable aggregate or to an object with a user `STORE`
    /// assigns through it; anything else is an immutable value.
    // Cost: O(1).
    fn lean_readonly_term_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if self.sigilless_value_has_store(code, name) {
            self.sigilless_store_context().set(true);
            return Ok(());
        }
        Err(self.readonly_term_error(code, code.const_sym(name_idx), name))
    }

    /// "Cannot modify an immutable Int (5)" for the readonly term `name`,
    /// worded from the value its slot holds: a lean term has no env entry for
    /// [`Self::immutable_value_error`] to read it from.
    // Cost: O(1), or that of the `.gist` of a code object.
    pub(super) fn readonly_term_error(
        &mut self,
        code: &CompiledCode,
        name_sym: crate::symbol::Symbol,
        name: &str,
    ) -> RuntimeError {
        let held = match code.local_slots_of(name_sym) {
            [slot] => self
                .locals
                .get(*slot as usize)
                .map(|held| held.deref_container()),
            _ => None,
        };
        match held {
            // Only the interpreter can write the signature of a code object.
            Some(value) if value.is_sub_value() => self.assignment_ro_error_for(value),
            Some(value) => RuntimeError::assignment_to_bound_value(value),
            None => self.immutable_value_error(name),
        }
    }

    /// The `X::Multi::NoMatch` for `op` stepping the readonly variable `name`,
    /// naming its current value's type.
    // Cost: O(1) env lookup plus the message build.
    // Cost: O(l) to find the slot by name, l = the chunk's locals; O(d) for
    // the env read otherwise, d = env tiers.
    fn incdec_readonly_error(&self, code: &CompiledCode, op: &str, name: &str) -> RuntimeError {
        // The variable's own slot first: a slotted `++`/`--` keeps no env
        // mirror of it (`compute_needs_env_sync`), so the env copy can be stale.
        let current = code
            .locals
            .iter()
            .position(|local| local == name)
            .and_then(|slot| self.locals.get(slot).cloned())
            .or_else(|| self.env().get(name).cloned())
            .map(|v| v.deref_container());
        crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(op, current.as_ref())
    }

    /// Refuse an in-place `++`/`--`/`OP=` on the named variable `name`
    /// (`code`'s constant-pool name, interned as `name_sym`) when its binding
    /// is readonly. A free variable whose binding was decided by its declaring
    /// frame answers from that decision, as in `CheckReadOnly`; anything else
    /// asks the registry and the sigilless marker (#11165).
    // Cost: as `free_var_binding_decision` when a decided binding cell exists;
    // O(1) otherwise.
    pub(super) fn check_named_incdec_readonly(
        &self,
        code: &CompiledCode,
        name: &str,
        name_sym: crate::symbol::Symbol,
        slot: Option<u32>,
        op: &str,
    ) -> Result<(), RuntimeError> {
        if slot.is_none()
            && let Some(decision) = self.free_term_decision(name, name_sym)
        {
            return match decision {
                FreeVarBinding::Readonly(_, bound) => Err(
                    crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                        op,
                        Some(&bound.deref_container()),
                    ),
                ),
                FreeVarBinding::Writable => Ok(()),
            };
        }
        if lean_readonly_term_named(code, name_sym) {
            return Err(self.incdec_readonly_error(code, op, name));
        }
        // A light-bound sigilless parameter's verdict (#19455).
        match self.light_sigilless_sym_mark(code, name_sym) {
            Some(true) => return Err(self.incdec_readonly_error(code, op, name)),
            Some(false) => return Ok(()),
            None => {}
        }
        let decision = if Self::free_binding_may_decide(name) {
            self.free_var_binding_decision(code, name, name_sym)
                .or_else(|| self.own_slot_rebind_decision(code, name_sym))
        } else {
            None
        };
        match decision {
            Some(FreeVarBinding::Readonly(..)) => Err(self.incdec_readonly_error(code, op, name)),
            // The marker of the frame's own term: a free one is decided by
            // what it is bound to.
            Some(FreeVarBinding::Writable) => {
                if !code.local_slots_of(name_sym).is_empty()
                    && crate::env::sigilless_readonly_key_possible_for(name_sym)
                    && matches!(
                        self.env()
                            .get_sym(crate::runtime::utils::sigilless_readonly_key(name))
                            .map(Value::view),
                        Some(ValueView::Bool(true))
                    )
                {
                    return Err(self.incdec_readonly_error(code, op, name));
                }
                Ok(())
            }
            None => self
                .check_readonly_for_incdec_for(name, Some(name_sym), op)
                .map_err(|_| self.incdec_readonly_error(code, op, name)),
        }
    }

    /// Refuse an in-place `OP=` on the named variable when its binding is
    /// readonly. Same decision as [`Self::check_named_incdec_readonly`], but
    /// a compound assignment is an assignment, so it raises what plain
    /// assignment raises, not the `postfix:<++>` dispatch failure.
    // Cost: as `check_named_incdec_readonly`.
    pub(super) fn check_named_compound_readonly(
        &mut self,
        code: &CompiledCode,
        name: &str,
        name_sym: crate::symbol::Symbol,
    ) -> Result<(), RuntimeError> {
        if let Some(decision) = self.free_term_decision(name, name_sym) {
            return match decision {
                FreeVarBinding::Readonly(kind, bound) => Err(readonly_binding_error(kind, &bound)),
                FreeVarBinding::Writable => Ok(()),
            };
        }
        if lean_readonly_term_named(code, name_sym) {
            return Err(self.readonly_term_error(code, name_sym, name));
        }
        // A light-bound sigilless parameter's verdict (#19455).
        match self.light_sigilless_sym_mark(code, name_sym) {
            Some(true) => return Err(self.readonly_term_error(code, name_sym, name)),
            Some(false) => return Ok(()),
            None => {}
        }
        if self
            .check_named_incdec_readonly(code, name, name_sym, None, "postfix:<++>")
            .is_ok()
        {
            return Ok(());
        }
        let sigilless = crate::env::sigilless_readonly_keys_possible()
            && matches!(
                self.env()
                    .get_sym(crate::runtime::utils::sigilless_readonly_key(name))
                    .map(Value::view),
                Some(ValueView::Bool(true))
            );
        if sigilless {
            return Err(self.immutable_value_error(name));
        }
        // A constant or a `:=` of a value has no container to be read-only.
        let bound = Self::free_binding_may_decide(name)
            .then(|| self.free_var_binding_decision(code, name, name_sym))
            .flatten();
        Err(match bound {
            Some(FreeVarBinding::Readonly(kind, bound)) => readonly_binding_error(kind, &bound),
            _ => RuntimeError::readonly_variable(),
        })
    }
}

/// The `X::Assignment::RO` a whole assignment to the `%` variable `name`
/// raises when it holds an immutable associative (a `Map`, or a `Set`,
/// `Bag` or `Mix`). Assignment coerces to a `Hash`, so such a value is one
/// a `:=` bind or an `is Map` declaration put there, and rakudo refuses to
/// reassign it. The value decides, not a by-name readonly mark: a bind to
/// a mutable `Hash` stays assignable, writing through to its source.
// Cost: O(1), plus the value's text on the error path.
pub(super) fn immutable_associative_assignment(
    name: &str,
    current: &Value,
) -> Option<RuntimeError> {
    if !name.starts_with(['%', '@']) {
        return None;
    }
    let current = current.deref_container();
    let type_name = match current.view() {
        ValueView::Mix(_, false) => "Mix",
        ValueView::Set(_, false) => "Set",
        ValueView::Bag(_, false) => "Bag",
        _ if current.is_immutable_map() => "Map",
        _ => return None,
    };
    Some(immutable_value_refusal(type_name, &current))
}

/// `Cannot modify an immutable Map (Map.new((a => 1)))`, naming `current` as
/// `type_name`.
// Cost: O(g), g = length of the gist.
fn immutable_value_refusal(type_name: &str, current: &Value) -> RuntimeError {
    RuntimeError::assignment_ro_typename(
        type_name,
        &crate::value::exception_message::shorten_assignment_ro_gist(
            &crate::value::gist::gist_value(current),
        ),
    )
}

/// Rakudo's refusal of `undefine %h` where the `%` variable `name` holds a Map
/// or a quant hash, mutable or not: only a `Hash` is emptied.
// Cost: O(1) (O(g) for a refusal, g = length of the gist).
pub(super) fn undefine_refusal(name: &str, current: &Value) -> Option<RuntimeError> {
    let held = current.deref_container();
    if name.starts_with('%') && held.is_quanthash() {
        return Some(immutable_value_refusal(
            crate::runtime::value_type_name(&held),
            &held,
        ));
    }
    immutable_associative_assignment(name, current)
}

/// Whether `name` is this chunk's own readonly sigilless term, readonly by
/// its slot's compile-time flags whether or not an env marker was written
/// (ADR-17376, [`CompiledCode::readonly_term_slot`]).
// Cost: O(1) (one probe of the chunk's slot index).
#[inline]
pub(super) fn lean_readonly_term_named(code: &CompiledCode, name: crate::symbol::Symbol) -> bool {
    code.names_readonly_term(name)
}

/// The error an assignment through a binding readonly for the reason
/// `kind` raises, worded from the value `bound` the binding holds (not
/// from a by-name lookup, which may see another frame's same-named
/// variable).
pub(super) fn readonly_binding_error(
    kind: crate::ast::ReadonlyKind,
    bound: &Value,
) -> RuntimeError {
    use crate::ast::ReadonlyKind;
    match kind {
        ReadonlyKind::Alias => RuntimeError::readonly_variable(),
        ReadonlyKind::Immutable | ReadonlyKind::ImmutableDeep => RuntimeError::immutable_value(),
        ReadonlyKind::ImmutableValue => RuntimeError::assignment_to_bound_value(bound.clone()),
        ReadonlyKind::TypeObject => {
            // A closure that captured the variable holds it in a cell.
            let type_name = match bound.deref_container().view() {
                ValueView::Package(sym) => sym.to_string(),
                _ => "Any".to_string(),
            };
            RuntimeError::assign_requires_concrete_object(&type_name)
        }
    }
}

impl Interpreter {
    /// The refusal of a positional store into the Range `range`: X::Assignment::RO,
    /// or for a `:=` bind (a bind-marked RHS beside the index) rakudo's
    /// target-less X::Bind, as a Range has no BIND-POS slot.
    /// The index is on top of the stack.
    // Cost: O(1), plus the Range's gist on the assignment path.
    pub(super) fn range_element_store_refusal(&mut self, range: Value) -> RuntimeError {
        let mut top_two = self.stack.iter().rev().take(2);
        if top_two.any(Self::is_bind_index_value) {
            return RuntimeError::typed("X::Bind", crate::value::ValueMap::default());
        }
        let index = self.stack.last().cloned().unwrap_or(Value::NIL);
        self.refuse_list_store(&range, &index)
    }
}
