//! A local's type constraint, read from the code that declares it before the
//! by-name record (ADR-13757).
//!
//! A store's type check used to ask only for the record under the variable's
//! name (`__mutsu_type::x`). When the running frame had none, that walk went
//! on into the frames that called it and found a caller's unrelated
//! same-named variable. A slot this code declares without a constraint
//! (`DeclaredConstraint::Untyped`) has no record to find: the store skips the
//! probe. A slot this code declares otherwise (`BindingDesc::declared_here`)
//! reads its record in the running frame only: a typed declaration of this
//! code wrote it there. Only a slot the code does not declare (a free
//! variable, an aliasing parameter) asks by name through the whole lookup.

use crate::binding_desc::DeclaredConstraint;
use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{Value, VarRefDeclared};

/// The slot an element / compound / push-family store holds for its target,
/// when the running code declares that variable (`BindingDesc::declared_here`).
/// `None` for a target the code does not declare (a free variable, an `EVAL`'d
/// or symbolic name, a global): those ask the by-name record.
pub(crate) type StoreDecl<'a> = Option<(&'a CompiledCode, usize)>;

impl Interpreter {
    /// The slot a named element store targets, when it is one the running
    /// code declares: the compiler-baked `target_slot` (resolved at emit time
    /// from `local_map`), valid only when no sigilless alias redirected the
    /// store to another variable. A private aggregate attribute's slot is
    /// held too: it holds the instance's own container, refreshed from the
    /// cell before the store (ADR-18356 D2, `vm_attr_aggregate_slot`).
    // Cost: O(1).
    pub(super) fn store_decl<'a>(
        &self,
        code: &'a CompiledCode,
        target_slot: Option<u32>,
        aliased: bool,
    ) -> StoreDecl<'a> {
        let idx = target_slot? as usize;
        (!aliased
            && idx < self.locals.len()
            && (code.declares_slot(idx) || code.is_private_aggregate_attr_slot(idx)))
        .then_some((code, idx))
    }

    /// [`Self::store_decl`] for a store that addresses `code`'s slot `idx`
    /// itself (`SetLocal`, `AssignExprLocal`): no alias can redirect it.
    // Cost: O(1).
    pub(super) fn local_store_decl<'a>(&self, code: &'a CompiledCode, idx: usize) -> StoreDecl<'a> {
        (idx < self.locals.len() && code.declares_slot(idx)).then_some((code, idx))
    }

    /// The value constraint a store into `name` checks against: the declaring
    /// slot's record when the store holds one, else the by-name record.
    // Cost: O(1) for a held slot declared untyped; else the record probe,
    // O(d), d = the running frame's tiers (held slot) or the env tiers walked.
    pub(crate) fn decl_type_constraint(&self, decl: StoreDecl<'_>, name: &str) -> Option<String> {
        let Some((code, idx)) = decl else {
            return self.var_type_constraint(name);
        };
        if code.declared_constraint(idx) == DeclaredConstraint::Untyped {
            return None;
        }
        if code.declares_slot(idx)
            && let Some(baked) = self.baked_slot_constraint(code, idx)
        {
            return baked.as_str().map(str::to_owned);
        }
        match self
            .own_var_type_constraint_value_sym(Symbol::intern(name))?
            .view()
        {
            crate::value::ValueView::Str(tc) => Some(tc.as_str().to_owned()),
            _ => None,
        }
    }

    /// [`Self::element_constraint_for`] with the by-name fallback replaced by
    /// the declaring slot's record when the store holds one.
    // Cost: O(1) metadata read; else `decl_type_constraint`'s.
    pub(crate) fn element_constraint_for_decl(
        &self,
        decl: StoreDecl<'_>,
        var_name: &str,
        value: &Value,
    ) -> Option<String> {
        if let Some(info) = self.container_type_metadata(value) {
            return (!info.value_type.is_empty()).then_some(info.value_type);
        }
        self.decl_type_constraint(decl, var_name)
    }

    /// Whether a store into the variable `name_sym` has a value constraint,
    /// slot-first as [`Self::decl_type_constraint`] without building the text.
    // Cost: as `decl_type_constraint`, without the copy.
    pub(crate) fn decl_has_type_constraint(&self, decl: StoreDecl<'_>, name_sym: Symbol) -> bool {
        match decl {
            Some((code, idx)) => {
                code.declared_constraint(idx) != DeclaredConstraint::Untyped
                    && self.own_var_type_constraint_value_sym(name_sym).is_some()
            }
            None => self.var_type_constraint_sym(name_sym).is_some(),
        }
    }

    /// The object-hash key constraint of `name`: the key type of the hash
    /// the declaring slot holds when the store holds one, else of the hash the
    /// name resolves to (#21148).
    // Cost: O(1) for a held slot; else `var_hash_key_constraint`'s lookup.
    pub(crate) fn decl_hash_key_constraint(
        &self,
        decl: StoreDecl<'_>,
        name: &str,
    ) -> Option<String> {
        match decl {
            Some((_, idx)) if name.starts_with('%') => self.declared_slot_hash_key_type(idx, name),
            Some(_) => None,
            None => self.var_hash_key_constraint(name),
        }
    }

    /// The key type of the hash the declared slot `idx` (named `name`) holds.
    /// A declaration's store can find its slot emptied: the declaration
    /// bookkeeping clears a slot that held a cell, such as the one a hoisted
    /// sub seeded for it (#9911), whose binding then lives in the env alone.
    /// A slot that holds no hash therefore asks the binding by name.
    // Cost: O(1) for a slot holding a hash; else O(d), d = env tiers walked.
    fn declared_slot_hash_key_type(&self, idx: usize, name: &str) -> Option<String> {
        let held = &self.locals[idx];
        if held.with_deref(|v| matches!(v.view(), crate::value::ValueView::Hash(..))) {
            return crate::runtime::hash_key_type_of(held);
        }
        crate::runtime::hash_key_type_of(self.env().get(name)?)
    }

    /// The constraint a store into `code`'s slot `idx` (named `name`)
    /// checks against.
    // Cost: O(1) for a slot the code declares untyped; else
    // `slot_type_constraint_value`'s probe.
    pub(super) fn slot_type_constraint(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<String> {
        match self
            .slot_type_constraint_value(code, idx, name, name_sym)?
            .view()
        {
            crate::value::ValueView::Str(tc) => Some(tc.as_str().to_owned()),
            _ => None,
        }
    }

    /// [`Self::slot_type_constraint`] as the env's own `Str` value
    /// (`var_type_constraint_value_for`).
    // Cost: O(1) for a slot the code declares untyped; else the record
    // probe, O(d), d = the running frame's tiers for a slot the code declares
    // and the env tiers walked for any other.
    pub(super) fn slot_type_constraint_value(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<Value> {
        if code.declared_constraint(idx) == DeclaredConstraint::Untyped {
            return None;
        }
        if code.declares_slot(idx) {
            if let Some(baked) = self.baked_slot_constraint(code, idx) {
                // A `CATCH` runs before the stack unwinds, in the env of the
                // routine that threw (`$*d` there is the thrower's, as in
                // rakudo), so the env may hold no record for this frame's slot
                // at all; the baked text is the declaration's (#21880).
                #[cfg(debug_assertions)]
                {
                    let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
                    let record = loan_env!(self, own_var_type_constraint_value_sym(sym));
                    debug_assert!(
                        record.is_none()
                            || record
                                .as_ref()
                                .and_then(|r| r.as_str().map(str::to_owned))
                                .as_deref()
                                == baked.as_str(),
                        "baked constraint {:?} of slot {idx} ({name}) differs from its record {:?}",
                        baked.as_str(),
                        record.as_ref().and_then(|r| r.as_str().map(str::to_owned)),
                    );
                }
                return Some(baked);
            }
            let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
            return loan_env!(self, own_var_type_constraint_value_sym(sym));
        }
        loan_env!(self, var_type_constraint_value_for(name, name_sym))
    }

    /// [`Self::register_container_cell_constraint_for_name`] for a cell an
    /// escape point (an `is rw` argument, a List alias) boxed: when `value`
    /// is the very container of `code`'s slot `slot_hint`, a slot the code
    /// declares, its constraint is the slot's (ADR-21148 stage 1) -- the bake,
    /// or none for a slot declared untyped -- not whatever the name finds.
    /// Any other cell asks by name, as before.
    // Cost: O(1) for a held, declared slot (baked or untyped); else the
    // record probe, O(d), d = the frame's tiers.
    pub(crate) fn register_slot_cell_constraint(
        &mut self,
        code: &CompiledCode,
        slot_hint: Option<u32>,
        value: &Value,
        name: &str,
    ) {
        let held = slot_hint
            .map(|s| s as usize)
            .filter(|&idx| {
                idx < self.locals.len()
                    && code.declares_slot(idx)
                    && !name.starts_with(['@', '%', '&'])
                    && code.locals.get(idx).map(String::as_str) == Some(name)
            })
            .and_then(|idx| match (value.view(), self.locals[idx].view()) {
                (
                    crate::value::ValueView::ContainerRef(cell),
                    crate::value::ValueView::ContainerRef(own),
                ) if crate::gc::Gc::ptr_eq(&cell, &own) => Some((idx, cell)),
                _ => None,
            });
        let Some((idx, cell)) = held else {
            self.register_container_cell_constraint_for_name(value, name);
            return;
        };
        // A package cell received its declaration's metadata when created.
        if self
            .our_package_scalar_cell(name)
            .is_some_and(|(_, own)| crate::gc::Gc::ptr_eq(&own, &cell))
        {
            return;
        }
        let constraint = self
            .slot_type_constraint_value(code, idx, name, None)
            .and_then(|v| v.as_str().map(str::to_owned));
        // Stage 1 keeps the record: the slot must say what the name says.
        #[cfg(debug_assertions)]
        {
            let record = self.declared_scalar_type(name);
            debug_assert!(
                record == constraint,
                "slot {idx} ({name}) constraint {constraint:?} differs from its record {record:?}",
            );
        }
        self.seed_container_cell_constraint(&cell, name, constraint);
    }

    /// The constraint text slot `idx`'s declarations baked into `code`
    /// ([`CompiledCode::local_constraint`], #14702), while the declaration
    /// site's run-time fact holds: the spelling still names the builtin type,
    /// with no user type, type capture or package alias shadowing it
    /// ([`Self::type_decl_constraint_is_plain_builtin`]).
    // Cost: O(1) for an unbaked slot; else the site memo's O(|name|).
    pub(super) fn baked_slot_constraint(&self, code: &CompiledCode, idx: usize) -> Option<Value> {
        let tc_idx = code.local_constraint(idx)?;
        let text = code.constants.get(tc_idx as usize)?;
        let tc = text.as_str()?;
        self.type_decl_constraint_is_plain_builtin(code, tc_idx, tc)
            .then(|| text.clone())
    }

    /// The object-hash key type a store into `code`'s slot `idx` (named
    /// `name`) checks against: the key type of the hash a slot the code
    /// declares holds, else of the hash the name resolves to (#21148).
    // Cost: O(1) for a slot the code declares; else
    // `var_hash_key_constraint_sym`'s lookup, O(d), d = the env tiers walked.
    pub(super) fn slot_hash_key_constraint(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<String> {
        if !name.starts_with('%') {
            return None;
        }
        if code.declares_slot(idx) && idx < self.locals.len() {
            return self.declared_slot_hash_key_type(idx, name);
        }
        let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
        loan_env!(self, var_hash_key_constraint_sym(name, sym))
    }

    /// The declared type of the variable a `WrapVarRef` in `code` tags, for
    /// the `VarRef` to carry: resolved here, in the variable's own frame, so
    /// the binder and the multi dispatcher never probe for it by name from
    /// the callee's frame. `slot` is the site's local slot, `u32::MAX` for a
    /// variable that is not a local of `code`.
    // Cost: O(1) for a slot the code declares untyped or a name no typed
    // declaration has used; else the record probe, O(d), d = the running
    // frame's tiers for a slot the code declares, the env tiers walked else.
    pub(super) fn wrap_var_ref_declared(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_sym: Symbol,
    ) -> VarRefDeclared {
        if slot == u32::MAX
            && let Some((_, cell)) = self.our_package_scalar_cell(name_sym.as_str())
        {
            return VarRefDeclared::Resolved(
                crate::value::lookup_cell_constraint(&cell).map(|c| Value::str(c.ty)),
            );
        }
        if slot != u32::MAX
            && code.declared_constraint(slot as usize) == DeclaredConstraint::Untyped
        {
            return VarRefDeclared::Resolved(None);
        }
        if slot != u32::MAX && code.declares_slot(slot as usize) {
            return VarRefDeclared::Resolved(self.slot_type_constraint_value(
                code,
                slot as usize,
                name_sym.as_str(),
                Some(name_sym),
            ));
        }
        VarRefDeclared::Resolved(loan_env!(self, var_type_constraint_value_sym(name_sym)))
    }

    /// The declared type of the variable the `VarRef` argument `varref`
    /// (named `name_sym`) names: what its `WrapVarRef` site resolved, or the
    /// by-name record for a `VarRef` built without one.
    // Cost: O(1) for a resolved `VarRef`; else the record probe, O(d).
    pub(crate) fn varref_type_constraint_value(
        &self,
        varref: &Value,
        name_sym: Symbol,
    ) -> Option<Value> {
        match varref.varref_declared() {
            Some(VarRefDeclared::Resolved(declared)) => declared,
            _ => self.var_type_constraint_value_sym(name_sym),
        }
    }

    /// [`Self::varref_type_constraint_value`] as an owned `String`.
    // Cost: as `varref_type_constraint_value`, plus a copy of the name.
    pub(crate) fn varref_type_constraint(
        &self,
        varref: &Value,
        name_sym: Symbol,
    ) -> Option<String> {
        match self.varref_type_constraint_value(varref, name_sym)?.view() {
            crate::value::ValueView::Str(tc) => Some(tc.as_str().to_owned()),
            _ => None,
        }
    }

    /// The constraint a store into the binding `name` checks against, for a
    /// method-table row that writes a receiver's binding (`Any.push`
    /// autovivifying `my Int $x`, #13823): read off the slot `code`
    /// declares when the call came through the VM (ADR-13757), else by name.
    // Cost: as `slot_type_constraint`, plus a slot lookup by name, O(l),
    // l = `code`'s locals.
    pub(crate) fn binding_store_constraint(
        &mut self,
        code: Option<&CompiledCode>,
        name: &str,
    ) -> Option<String> {
        if let Some(code) = code
            && let Some(idx) = self.find_local_slot(code, name)
        {
            return self.slot_type_constraint(code, idx, name, None);
        }
        self.var_type_constraint(name)
    }
}
