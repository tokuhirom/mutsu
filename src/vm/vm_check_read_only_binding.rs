//! The binding-cell half of the readonly check: what a variable's binding
//! cell chain says about its writability (ADR-0097 §14, #11142), split out of
//! `vm_check_read_only.rs`.

use super::*;

/// How many cells of a binding-cell chain a readonly probe follows. A binding
/// cell holds a container (ADR-0097 §14), so a real chain is 1-2 cells long.
const MAX_BINDING_CHAIN: usize = 8;

impl Interpreter {
    /// What the binding of the free variable `name` resolves to says about its
    /// own writability, for a caller that holds the (possibly rewritten) name
    /// itself: a by-name `SetGlobal` store. `None` for one of `code`'s own
    /// locals and for a binding no frame decided for.
    // Cost: O(d), d = env tiers walked to resolve the name; the cell chain is
    // bounded by `MAX_BINDING_CHAIN`.
    pub(super) fn free_var_binding_decision(
        &self,
        code: &CompiledCode,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> Option<FreeVarBinding> {
        if !code.local_slots_of(sym).is_empty() {
            return None;
        }
        // The constant of the package body the code is written in, where the
        // env can show a variable of the name around the call.
        if let Some(record) = self.package_scope_lexical_in(code, name)
            && let Some(decision @ FreeVarBinding::Readonly(..)) = binding_chain_decision(record)
        {
            return Some(decision);
        }
        self.free_var_nonlocal_decision(name, sym)
    }

    /// [`Self::free_var_binding_decision`] for a name that is not a local of
    /// the running chunk.
    // Cost: as `free_var_binding_decision`.
    pub(super) fn free_var_nonlocal_decision(
        &self,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> Option<FreeVarBinding> {
        let binding = self.free_scalar_binding(name, sym)?;
        if crate::runtime::term_names::term_spelling(name).is_some() {
            return Some(match term_binding_decision(binding) {
                FreeVarBinding::Readonly(..) if self.term_names_writable(name) => {
                    FreeVarBinding::Writable
                }
                decision => decision,
            });
        }
        binding_chain_decision(binding)
    }

    /// Whether the term `name`, which holds a plain value, stands for a
    /// writable variable that it is linked to by name: the `nn` of a
    /// pattern's `:my \nn = $p` (#25706).
    // Cost: O(1), plus the read-only lookup of the variable.
    fn term_names_writable(&self, name: &str) -> bool {
        // Anywhere else the link can be that of a caller's term of the name.
        if !self.regex_state.in_regex_code_block || !self.lexicals.sigilless_alias_seen {
            return false;
        }
        match self
            .env()
            .get_sym(crate::runtime::sigilless_alias_key(name))
            .map(Value::view)
        {
            Some(ValueView::Str(source)) => {
                !source.starts_with('\\') && !self.name_is_readonly_binding(&source)
            }
            _ => false,
        }
    }

    /// What the sigilless term `name` of an enclosing scope says about a store
    /// to it, for an op that knows it means that one: the running chunk can
    /// have a term of the name in a nested scope (#25644). `None` for a
    /// variable.
    // Cost: O(1) for a variable; else as `free_scalar_binding`.
    pub(super) fn free_term_decision(
        &self,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> Option<FreeVarBinding> {
        name.starts_with('\\')
            .then(|| self.free_var_nonlocal_decision(name, sym))
            .flatten()
    }

    /// The read-only check of an assignment to the term of an enclosing scope
    /// that `code.constants[name_idx]` names.
    // Cost: as `free_term_decision`.
    pub(super) fn check_free_term_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let sym = code.const_sym(name_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let decision = match self.lexsub_frame_cell(code, name_idx) {
            Some(cell) => Some(term_binding_decision(cell.clone())),
            None => self.free_term_decision(name, sym),
        };
        match decision {
            Some(FreeVarBinding::Readonly(kind, bound)) => {
                self.store_into_readonly_binding(name, kind, &bound)
            }
            Some(FreeVarBinding::Writable) => {
                self.mark_store_into_free_object(sym);
                Ok(())
            }
            None => self.exec_check_read_only_op(code, name_idx),
        }
    }

    /// A store to `name`, whose binding `bound` is read-only for the reason
    /// `kind`: refused, unless a sigilless name is bound to a mutable
    /// Array/Hash, which takes it (see `vm_sigilless_aggregate_store`).
    // Cost: O(1), plus a method lookup for an object.
    pub(super) fn store_into_readonly_binding(
        &mut self,
        name: &str,
        kind: crate::ast::ReadonlyKind,
        bound: &Value,
    ) -> Result<(), RuntimeError> {
        use crate::ast::ReadonlyKind;
        // A sigilless name of a bare element is the value itself.
        let kind = if kind == ReadonlyKind::Immutable && name.starts_with('\\') {
            ReadonlyKind::ImmutableValue
        } else {
            kind
        };
        if kind == ReadonlyKind::ImmutableValue && self.sigilless_store_goes_into_bound(bound) {
            self.sigilless_store_context().set(true);
            return Ok(());
        }
        Err(super::vm_check_read_only::readonly_binding_error(
            kind, bound,
        ))
    }

    /// A store to the writable free name `sym`: an object with its own `STORE`
    /// takes the assignment.
    // Cost: as `free_scalar_binding`, plus a method lookup for an object.
    pub(super) fn mark_store_into_free_object(&mut self, sym: crate::symbol::Symbol) {
        let bound = self
            .free_scalar_binding(sym.as_str(), sym)
            .filter(boxes_bare_object);
        if let Some(bound) = bound
            && self.sigilless_store_goes_into_bound(&bound)
        {
            self.sigilless_store_context().set(true);
        }
    }

    /// What the scalar or sigilless term `name`, no local of the running
    /// chunk, is bound to there.
    // Cost: O(d), d = env tiers walked to resolve the name.
    pub(super) fn free_scalar_binding(
        &self,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        // The order a by-name read resolves a scalar in (a unit lexical the
        // running routine captured, then the env chain), but on the raw
        // binding: the read itself derefs the unit lexical's cell.
        match self.unit_lexical_slot(name, Some(sym)) {
            Some(v) => Some(v),
            None => match self.our_package_scalar_cell(name) {
                Some((_, cell)) => Some(Value::container_ref(cell)),
                None => name
                    .starts_with('\\')
                    .then(|| self.package_scope_lexical_in(self.running_code()?, name))
                    .flatten()
                    .or_else(|| self.env().get_sym(sym).cloned())
                    .or_else(|| self.term_of_left_scope(name)),
            },
        }
    }

    /// What the sigilless term `name` of a package or module block that has
    /// ended stands for (`module K { constant B = 4; our sub f { B = 5 } }`).
    // Cost: O(1) for a variable, else as `term_binding`.
    pub(super) fn term_of_left_scope(&self, name: &str) -> Option<Value> {
        let spelling = crate::runtime::term_names::term_spelling(name)?;
        // `Int = 5` beside `{ constant Int = 5 }` means the type.
        if self.has_type(spelling) {
            return None;
        }
        self.term_binding(spelling)
    }

    /// The cell the local `name` in `slot` shares with the routines that
    /// capture it, `boxed` being a fresh one around its plain value. For a
    /// variable that is `boxed`. A sigilless term is what it was bound to: the
    /// container of the frame's variable it names (`my \s = $z`), which then
    /// moves into the cell, or a value, for which the cell says that it is no
    /// container of the program.
    // Cost: O(1) for a variable; O(p), p = bound pairs of the frame, for a term.
    pub(super) fn cell_of_captured_local(
        &mut self,
        code: Option<&CompiledCode>,
        slot: usize,
        name: &str,
        boxed: Value,
    ) -> Value {
        if !name.starts_with('\\') || !boxed.is_container_ref() {
            return boxed;
        }
        // A term the declaration found bound to a value has no container to
        // share, though it was read from a variable (a parameter).
        let source = self
            .local_bind_pairs
            .iter()
            .find(|&&(_, target)| target == slot)
            .map(|&(source, _)| source)
            .filter(|_| !self.term_marked_as_value(name));
        let (Some(code), Some(source)) = (code, source) else {
            // A Proxy stores what it is assigned.
            if let ValueView::ContainerRef(cell) = boxed.view()
                && (code.is_some_and(|code| code.param_locals.contains(&code.locals_sym[slot]))
                    || !self.term_awaits_its_value(name, &cell.load()))
            {
                mark_term_value_cell(&cell);
            }
            return boxed;
        };
        if self.locals[source].is_container_ref() {
            return self.locals[source].clone();
        }
        let source_name = &code.locals[source];
        self.register_held_slot_cell_constraint(code, source, &boxed, source_name);
        self.mark_fresh_held_slot_cell_declared_untyped(code, source, &boxed, source_name);
        crate::value::name_container_cell(&boxed, source_name);
        if let ValueView::ContainerRef(cell) = boxed.view() {
            cell.set_binding_decision(self.lexicals.readonly_kind(source_name));
        }
        self.locals[source] = boxed.clone();
        self.env_mut().insert(source_name.clone(), boxed.clone());
        boxed
    }

    /// Whether the term `name`, which holds `value`, is captured by its own
    /// initializer (`my \s = gather { take s }`): the declaration's store,
    /// still to come, decides the cell (`settle_self_captured_term`).
    // Cost: O(1), one env probe while the slot holds what the reset left.
    fn term_awaits_its_value(&self, name: &str, value: &Value) -> bool {
        matches!(value.view(), ValueView::Package(p) if p == crate::symbol::wk::any())
            && !self.term_marked_as_value(name)
    }

    /// After the declaration of a readonly term in `slot`: a cell its store
    /// made around `Any` was left undecided ([`Self::term_awaits_its_value`]),
    /// and `Any` is the value.
    // Cost: O(1).
    pub(super) fn settle_term_of_type_object(&self, slot: usize) {
        if let Some(held) = self.locals.get(slot)
            && let ValueView::ContainerRef(cell) = held.view()
            && cell.binding_decision().is_none()
            && matches!(cell.load().view(), ValueView::Package(p) if p == crate::symbol::wk::any())
        {
            mark_term_value_cell(&cell);
        }
    }

    /// Whether the declaration of the running frame's term `name` found it
    /// bound to a value.
    // Cost: O(1), one env probe.
    fn term_marked_as_value(&self, name: &str) -> bool {
        self.lexicals.readonly_kind(name) == Some(crate::ast::ReadonlyKind::ImmutableValue)
            || self
                .env()
                .get_sym(crate::runtime::sigilless_readonly_key(name))
                .is_some_and(Value::truthy)
    }

    /// The cell the initializer of the term in `slot` captured, when its
    /// declaration is about to store there.
    // Cost: O(1).
    pub(super) fn self_captured_term_cell(
        &self,
        code: &CompiledCode,
        slot: usize,
    ) -> Option<Value> {
        self.locals
            .get(slot)
            .filter(|held| {
                held.is_container_ref()
                    && self.vardecl_context().get()
                    && code.locals[slot].starts_with('\\')
                    // The container the term was bound to the last time round
                    // the loop is none of this declaration's.
                    && held.with_deref(Value::is_any_type_object)
                    && !self.stack.last().is_some_and(|new| {
                        matches!((new.view(), held.view()),
                            (ValueView::ContainerRef(new), ValueView::ContainerRef(held))
                                if crate::gc::Gc::ptr_eq(&new, &held))
                    })
            })
            .cloned()
    }

    /// After that store: the cell holds the term's value now.
    // Cost: O(1).
    pub(super) fn settle_self_captured_term(&self, slot: usize, captured: &Value) {
        if let ValueView::ContainerRef(cell) = captured.view()
            && let ValueView::ContainerRef(held) = self.locals[slot].view()
            && crate::gc::Gc::ptr_eq(&cell, &held)
        {
            mark_term_value_cell(&cell);
        }
    }

    /// After the declaration of the sigilless term in `slot` found that it names a
    /// container: the declaration's store may have boxed the term for its
    /// captures before it knew.
    // Cost: O(1) while the term is in no cell; else as
    // `cell_of_captured_local`.
    pub(super) fn settle_term_cell(&mut self, code: &CompiledCode, slot: usize) {
        let Some(held) = self.locals.get(slot).filter(|v| v.is_container_ref()) else {
            return;
        };
        let held = held.clone();
        if !self
            .local_bind_pairs
            .iter()
            .any(|&(_, target)| target == slot)
        {
            return;
        }
        let name = &code.locals[slot];
        let shared = self.cell_of_captured_local(Some(code), slot, name, held);
        self.locals[slot] = shared.clone();
        self.env_mut().insert(name.clone(), shared);
    }

    /// Whether the sigilless term `name` of an enclosing scope is bound to a
    /// value, which refuses a store, rather than to a container. `None` when
    /// `name` is no term, or one the running code declares itself: that one's
    /// marker answers.
    // Cost: O(1) for a variable; else as `free_scalar_binding`.
    pub(crate) fn free_term_is_value(&self, name: &str) -> Option<bool> {
        if !name.starts_with('\\') {
            return None;
        }
        let code = self.running_code()?;
        let decision =
            self.free_var_binding_decision(code, name, crate::symbol::Symbol::intern(name))?;
        Some(matches!(decision, FreeVarBinding::Readonly(..)))
    }

    /// Whether the decision of the free variable `name` has to be looked up:
    /// always for a sigilless term, which is what it is bound to; for a
    /// variable once any cell carries a decision.
    // Cost: O(1).
    #[inline]
    pub(super) fn free_binding_may_decide(name: &str) -> bool {
        crate::value::readonly_binding_cells_possible() || name.starts_with('\\')
    }

    /// Whether an assignment to a sigilless name bound to `bound` stores into
    /// that value: a mutable Array or Hash, or an object with its own `STORE`.
    // Cost: O(1), plus a method lookup for an object.
    pub(super) fn sigilless_store_goes_into_bound(&mut self, bound: &Value) -> bool {
        let value = bound.deref_container();
        Self::sigilless_store_goes_into(&value) || self.instance_is_tied(&value)
    }

    /// Say on the cell of the variable `name`, which a sub captures while the
    /// frame that declares it runs, that the variable is writable. One that is
    /// marked read-only stays undecided: its cell can be the container of
    /// another, writable variable.
    // Cost: O(c), c = cells on the chain, bounded by `MAX_BINDING_CHAIN`.
    pub(super) fn decide_captured_cell(&self, name: &str, cell: &Value) {
        if !name.starts_with(['@', '%', '&', '\\'])
            && let ValueView::ContainerRef(held) = cell.view()
            && self.lexicals.readonly_kind(name).is_none()
            && Self::binding_chain_readonly_kind(cell).is_none()
        {
            held.decide_writable_if_undecided();
        }
    }

    /// Whether the read-only mark the registry holds for `name` is that of a
    /// same-named parameter of a routine further up the call chain: the running
    /// code has no such local, and the binding it closes over was decided
    /// writable by the frame that declared it (ADR-11142 §2.3).
    // Cost: as `free_var_binding_decision`; asked only once a mark was found.
    #[cold]
    pub(crate) fn readonly_mark_is_a_callers(
        &self,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> bool {
        if self
            .running_code()
            .is_some_and(|code| code.writable_free_scalars.contains(&sym))
            || self.package_lexical_mark_is_a_callers(name, sym)
        {
            return true;
        }
        self.running_code().is_some_and(|code| {
            // `my $x := 3; sub g { $x := my $ }`: the sub gave the variable of
            // this frame another container, and its cell says so.
            if let &[slot] = code.local_slots_of(sym) {
                return self.locals.get(slot as usize).is_some_and(|binding| {
                    !code.param_locals.contains(&sym)
                        && Self::binding_cell_of(binding).is_some()
                        && Self::binding_chain_readonly_kind(binding) == Some(None)
                });
            }
            // The capture of a sub says on the cell that the variable is
            // writable (`decide_captured_cell`): the registry's mark is then
            // another variable's.
            code.local_slots_of(sym).is_empty()
                && (self
                    .unit_lexical_slot(name, Some(sym))
                    .is_some_and(|cell| Self::binding_chain_readonly_kind(&cell) == Some(None))
                    // Undecided: the mark is a caller's when a routine still
                    // running made it (#25620).
                    || self.own_unit_variable(name, sym).is_some_and(|cell| {
                        Self::binding_chain_readonly_kind(&cell)
                            .map_or_else(|| self.lexicals.unmarked_outside_routines(sym), |kind| {
                                kind.is_none()
                            })
                    }))
                // The capture of a regex or a rule decides its variables too.
                || (crate::value::readonly_binding_cells_possible()
                    || self.regex_state.in_regex_code_block)
                    && matches!(
                        self.free_var_binding_decision(code, name, sym),
                        Some(FreeVarBinding::Writable)
                    )
        })
    }

    /// [`Self::readonly_mark_is_a_callers`] for a `my` variable of a package
    /// block the running code is in (`module M { my $x; sub f { $x = 1 } }`).
    /// Its store records a read-only binding on the variable's cell, and a
    /// writable one only while a statement of the body shadows the variable
    /// (`share_shadowed_lexical`): the mark is then that statement's. Without a
    /// decision, the registry's mark is another variable's when a routine still
    /// running made it, over a name that was not marked.
    /// A routine can also declare its own variable of that name in a block
    /// (`$x //= do { my $x; ... }`): the mark is a caller's once the running
    /// code's own marks are gone.
    // Cost: O(j), j = journal entries of the running frames; asked only once a
    // mark was found.
    fn package_lexical_mark_is_a_callers(&self, name: &str, sym: crate::symbol::Symbol) -> bool {
        let decision = self.running_code().and_then(|code| {
            (code.local_slots_of(sym).is_empty()
                || (!code.param_locals.contains(&sym) && self.lexicals.marked_by_a_caller(sym)))
            .then(|| self.package_scope_lexical_in(code, name))
            .flatten()
            .map(binding_chain_decision)
        });
        match decision {
            None | Some(Some(FreeVarBinding::Readonly(..))) => false,
            Some(Some(FreeVarBinding::Writable)) => true,
            Some(None) => self.lexicals.unmarked_outside_routines(sym),
        }
    }

    /// Why the variable `name` the running code binds from is read-only, or
    /// `None` when it is writable. A mark of a caller's same-named parameter
    /// says nothing about it ([`Self::readonly_mark_is_a_callers`]).
    // Cost: O(1) without a mark; as `free_var_binding_decision` with one.
    pub(crate) fn source_readonly_kind(&self, name: &str) -> Option<crate::ast::ReadonlyKind> {
        if let Some(FreeVarBinding::Readonly(kind, _)) = self.attr_bound_decision(name) {
            return Some(kind);
        }
        let kind = self.lexicals.readonly_kind(name)?;
        (!self.readonly_mark_is_a_callers(name, crate::symbol::Symbol::intern(name)))
            .then_some(kind)
    }

    /// What the binding in one of `code`'s own local slots says about its
    /// writability, when that binding is a rebound binding cell: a `:=`
    /// rebind made by another frame (a routine rebinding the captured
    /// variable) decided it on the cell, while this frame's registry mark is
    /// still the one from before the rebind (#9277). `None` for a name with
    /// several slots, a slot holding no rebound cell, or no decision.
    // Cost: O(1); the cell chain is bounded by `MAX_BINDING_CHAIN`.
    pub(super) fn own_slot_rebind_decision(
        &self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
    ) -> Option<FreeVarBinding> {
        let [slot] = code.local_slots_of(sym) else {
            return None;
        };
        self.slot_rebind_decision(*slot)
    }

    /// [`Self::own_slot_rebind_decision`] for the slot already found.
    // Cost: as `own_slot_rebind_decision`.
    pub(super) fn slot_rebind_decision(&self, slot: u32) -> Option<FreeVarBinding> {
        let binding = self.locals.get(slot as usize)?;
        // The tag test settles the overwhelmingly common plain value without
        // the cell walk.
        if !binding.is_container_ref() {
            return None;
        }
        Self::binding_cell_of(binding)?;
        binding_chain_decision(binding.clone())
    }

    /// The binding's own kind for consumers that do not need an error value.
    /// `Some(None)` means the binding was explicitly decided writable.
    ///
    /// The walk of [`crate::vm::vm_check_read_only_binding::binding_chain_decision`] without its values: a
    /// cell's decision is an atomic of the cell itself, so the walk reads it
    /// in place and copies a cell's content only when it is the next cell of
    /// the chain. A cell holding a plain value -- the whole chain, for the
    /// usual one-cell binding -- is read under its lock without a clone.
    // Cost: O(c), c = cells on the chain, bounded by `MAX_BINDING_CHAIN`.
    pub(crate) fn binding_chain_readonly_kind(
        binding: &Value,
    ) -> Option<Option<crate::ast::ReadonlyKind>> {
        let mut next: Option<Value> = None;
        let mut writable = false;
        for _ in 0..MAX_BINDING_CHAIN {
            let cur = next.as_ref().unwrap_or(binding);
            let ValueView::ContainerRef(cell) = cur.view() else {
                break;
            };
            match cell.binding_decision() {
                Some(Some(kind)) => return Some(Some(kind)),
                Some(None) => writable = true,
                None => {}
            }
            let inner = {
                let held = cell
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if !held.is_container_ref() {
                    break;
                }
                held.clone()
            };
            next = Some(inner);
        }
        writable.then_some(None)
    }
}

/// The decision recorded along the binding-cell chain starting at
/// `binding`: a readonly kind anywhere on it wins, else a writable
/// decision, else `None`.
// Cost: O(c), c = cells on the chain, bounded by `MAX_BINDING_CHAIN`.
pub(super) fn binding_chain_decision(binding: Value) -> Option<FreeVarBinding> {
    // A binding cell (ADR-0097 §14) holds the variable's container: the
    // kind is on whichever cell of the chain was seated for the bind.
    // Bounded: no Raku container contains itself, but a cell cycle left by
    // a bug elsewhere must not hang a store (see `value_is_defined`).
    let mut cur = binding;
    let mut writable = false;
    for _ in 0..MAX_BINDING_CHAIN {
        let ValueView::ContainerRef(cell) = cur.view() else {
            break;
        };
        let inner = cell
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        match cell.binding_decision() {
            Some(Some(kind)) => return Some(FreeVarBinding::Readonly(kind, inner)),
            Some(None) => writable = true,
            None => {}
        }
        cur = inner;
    }
    writable.then_some(FreeVarBinding::Writable)
}

/// What the binding of a sigilless term says about a store to it. A term is
/// what it was bound to: a container takes the store, a value refuses it. A
/// value that a cell carries to the routines that capture the term is marked
/// on that cell ([`Interpreter::cell_of_captured_local`]).
// Cost: as `binding_chain_decision`.
fn term_binding_decision(binding: Value) -> FreeVarBinding {
    if !binding.is_container_ref() && !binding.is_proxy_value() && !binding.is_varref() {
        return FreeVarBinding::Readonly(crate::ast::ReadonlyKind::ImmutableValue, binding);
    }
    binding_chain_decision(binding).unwrap_or(FreeVarBinding::Writable)
}

/// See [`Interpreter::free_var_binding_decision`].
pub(crate) enum FreeVarBinding {
    /// Refused for this reason; the value is what the binding holds, for the
    /// error's wording.
    Readonly(crate::ast::ReadonlyKind, Value),
    /// Its declaring frame decided it is writable.
    Writable,
}

/// Say on `cell`, which holds what a sigilless term is bound to, that it is no
/// container of the program, unless it holds one. A Proxy stores what it is
/// assigned, and so does the place of a missing hash element.
// Cost: O(1).
pub(super) fn mark_term_value_cell(cell: &crate::value::ContainerCell) {
    let held = cell.load();
    if !held.is_proxy_value() && !held.is_container_ref() && !held.is_hash_entry_ref_value() {
        cell.set_binding_decision(Some(crate::ast::ReadonlyKind::ImmutableValue));
    }
}

/// Whether `binding`, what a sigilless term is bound to, is only the cell that
/// carries an object to the routines capturing the term, and no container of
/// the program: an object that takes a store itself (`class A is Array`) has
/// no mark that says so ([`mark_term_value_cell`]).
// Cost: O(1).
pub(super) fn boxes_bare_object(binding: &Value) -> bool {
    matches!(binding.view(), ValueView::ContainerRef(cell)
        if matches!(cell.load().view(), ValueView::Instance { .. }))
        && binding_chain_decision(binding.clone()).is_none()
}
