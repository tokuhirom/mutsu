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
        // The order a by-name read resolves a scalar in (a unit lexical the
        // running routine captured, then the env chain), but on the raw
        // binding: the read itself derefs the unit lexical's cell.
        let binding = match self.unit_lexical_slot(name, Some(sym)) {
            Some(v) => v.clone(),
            None => match self.our_package_scalar_cell(name) {
                Some((_, cell)) => Value::container_ref(cell),
                None => self.env().get_sym(sym)?.clone(),
            },
        };
        binding_chain_decision(binding)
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
        crate::value::readonly_binding_cells_possible()
            && self.running_code().is_some_and(|code| {
                matches!(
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
    /// decision, the registry's mark is another variable's when a routine still running made it, over a name that was not marked.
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

/// See [`Interpreter::free_var_binding_decision`].
pub(super) enum FreeVarBinding {
    /// Refused for this reason; the value is what the binding holds, for the
    /// error's wording.
    Readonly(crate::ast::ReadonlyKind, Value),
    /// Its declaring frame decided it is writable.
    Writable,
}
