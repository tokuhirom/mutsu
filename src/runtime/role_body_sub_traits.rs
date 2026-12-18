//! A `sub` declared in a role body has its traits applied once (#18097).
//!
//! In rakudo a role-body `sub g is probe { }` is a compile-time declaration
//! of the role body: `trait_mod:<is>` runs once, and every composition,
//! parameterization or pun gets a clone of the already-traited routine. mutsu
//! re-runs the role body at the role's declaration and at each composition,
//! which re-registered the sub and ran its custom traits again every time
//! (NativeCall's `is native` sanity check warned once per composition).
//!
//! The first registration that runs the traits records under (role, routine)
//! the routine they left: its registry def (a `.wrap` or a rebound `$!do`
//! applies to the routine that def builds) and the mixin a trait bound on
//! `&g`, if any. A later registration of the same declaration skips the trait
//! handlers, keeps the routine's wrap chain, puts the traited def back and
//! carries the mixin over, as rakudo's clone of the traited routine keeps
//! them.

use crate::value::{FunctionDefHostExt};
use crate::value::{Value, ValueView};

use super::Interpreter;

/// The first half of a nested sub's record key (`nested_sub_trait_key`),
/// which no role name can start with.
const NESTED_KEY_PREFIX: &str = "\0nested\0";

impl Interpreter {
    /// The (role, routine) key a role-body `sub` named `name`, with body
    /// identity `identity`, records its traited routine under; `None` outside
    /// a role body.
    // Cost: O(n), n = the length of the role and routine names.
    pub(crate) fn role_body_sub_trait_key(
        &self,
        name: &str,
        identity: u64,
    ) -> Option<(String, String)> {
        // A role body runs with the role as its current package.
        let role = self.current_package();
        let routine = format!("{name}\0{identity}");
        if self.types.registry().roles.contains_key(&role) {
            return Some((role, routine));
        }
        // A role body's sub re-declared in a composing class's package
        // (`register_role_body_subs_per_composer`) answers to the role's
        // record (#18721).
        self.types.registry()
            .role_body_traited_subs
            .keys()
            .find(|(role, r)| *r == routine && !role.starts_with(NESTED_KEY_PREFIX))
            .cloned()
    }

    /// Whether role `role`'s traited body `sub` `name` can be re-declared
    /// over a composing class's cells: its traits ran (a record exists) and
    /// did not wrap the routine or rebind its body (a `.wrap`, NativeCall's
    /// `$!do`), which belong to the role's one routine (#18721).
    // Cost: O(t), t = recorded traited role-body subs.
    pub(crate) fn role_body_sub_reclosable(&self, role: &str, name: &str) -> bool {
        let root = |r: &str| r.split(['[', '\0']).next().unwrap_or(r).to_string();
        let role = root(role);
        let prefix = format!("{name}\0");
        let package = self
            .types.registry()
            .role_body_traited_subs
            .iter()
            .find(|((r, routine), _)| root(r) == role && routine.starts_with(&prefix))
            .and_then(|(_, record)| record.def.as_ref().map(|def| def.package));
        package.is_some_and(|package| {
            !self.routine_is_wrapped(&super::code_do_attr::wrap_ledger_name(package, name))
                && !self.routine_is_wrapped(name)
        })
    }

    /// Give the routine just registered under `name` what its traits left at
    /// the first registration. `false` when this is the first registration
    /// (the caller runs the traits).
    // Cost: O(1) amortized (map lookups and inserts), plus a clone of the
    // recorded mixin's overrides.
    pub(crate) fn replay_role_body_sub_traits(
        &mut self,
        key: &(String, String),
        name: &str,
    ) -> bool {
        let Some(first) = self.types.registry().role_body_traited_subs.get(key).cloned() else {
            return false;
        };
        let fq = crate::symbol::Symbol::intern(self.current_package_qualified(name));
        // Re-declared over a composing class's cells, the routine keeps its
        // own def (it closes over the class's cells); only a mixin is
        // carried over.
        let composer = self.current_package() != key.0;
        let first = if composer {
            super::registry::RoleBodyTraitedSub {
                def: None,
                callable_id: None,
                ..first
            }
        } else {
            first
        };
        // The traited def is the routine: a trait that wrapped it or rebound
        // its `$!do` (NativeCall's `setup-nativecall`) did so to the routine
        // this def builds, so it replaces the one just registered.
        // The routine keeps the registration id its wrap chain was built
        // under, or the chain reads as a redefinition's and is dropped.
        if let Some(id) = first.callable_id {
            let key = crate::meta_ns::MetaNs::CallableId
                .key_pair_for_strs(&self.current_package(), name);
            self.env.insert_sym_noting(key, Value::int(id));
        }
        if let Some(def) = first.def {
            // The registration may also have bound `&name` itself; that code
            // object is the traited routine too.
            let code_var_key = format!("&{name}");
            if self
                .env
                .get(&code_var_key)
                .is_some_and(|v| matches!(v.view(), ValueView::Sub(_)))
            {
                let routine = self.sub_value_from_function_def((*def).clone());
                self.env.insert(code_var_key, routine);
            }
            self.types.routines_mut().functions_mut().insert(fq, def);
            self.invalidate_fn_resolution_for_keys([fq]);
        }
        // A role a trait mixed in is carried over onto the routine, cloned
        // over this composition's scope as rakudo clones the traited routine.
        if let Some(mixin) = first.mixin
            && let ValueView::Mixin(traited, mixins) = mixin.view()
        {
            let code_var_key = format!("&{name}");
            let fresh = self.env.get(&code_var_key).cloned();
            let routine = match (traited.view(), fresh.as_ref().map(Value::view)) {
                (ValueView::Sub(traited), Some(ValueView::Sub(fresh))) => {
                    let mut clone = (**traited).clone();
                    clone.env = fresh.env.clone();
                    Value::sub_value(crate::gc::Gc::new(clone))
                }
                _ => traited.as_ref().clone(),
            };
            self.env
                .insert(code_var_key, Value::mixin_with_state(routine, (**mixins).clone()));
        }
        true
    }

    /// Record what a role-body `sub`'s traits left: its registry def and the
    /// mixin a trait bound under `&name`, if any.
    // Cost: O(1) amortized (one env lookup, one registry lookup and one map
    // insert).
    pub(crate) fn record_role_body_sub_traits(&mut self, key: (String, String), name: &str) {
        let mixin = self
            .env
            .get(&format!("&{name}"))
            .filter(|v| matches!(v.view(), ValueView::Mixin(..)))
            .cloned();
        let def = self
            .types.routines()
            .functions
            .get(&crate::symbol::Symbol::intern(
                self.current_package_qualified(name),
            ))
            .cloned();
        let callable_id = self.registration_callable_id(
            crate::meta_ns::MetaNs::CallableId.key_pair_for_strs(&self.current_package(), name),
        );
        self.types.registry_mut()
            .role_body_traited_subs
            .entry(key)
            .or_insert(super::registry::RoleBodyTraitedSub {
                def,
                mixin,
                callable_id,
            });
    }

    /// The key a nested (non-role-body) `sub` named `name`, with body
    /// identity `identity`, records its BEGIN-time traited routine under.
    // Cost: O(n), n = the length of the package and routine names.
    pub(crate) fn nested_sub_trait_key(&self, name: &str, identity: u64) -> (String, String) {
        (
            format!("{NESTED_KEY_PREFIX}{}", self.current_package()),
            format!("{name}\0{identity}"),
        )
    }

    /// Record what a nested `sub`'s BEGIN-time traits left (#22290). Each
    /// compilation of the declaration (a unit run, an `EVAL`) records afresh.
    // Cost: as [`Self::record_role_body_sub_traits`].
    ///
    /// A trait that wrapped the routine or rebound its body (NativeCall's
    /// `is native` binds `$!do`) leaves no record: the chain sits on the
    /// BEGIN-time copy's own cell, which a fresh routine does not share, so
    /// each registration runs the traits itself.
    pub(crate) fn record_nested_sub_traits(&mut self, key: (String, String), name: &str) {
        self.types.registry_mut().role_body_traited_subs.remove(&key);
        if self
            .env
            .get(&format!("&{name}"))
            .and_then(crate::runtime::routine_identity::routine_cell_of)
            .is_some_and(|cell| cell.has_wrappers())
        {
            return;
        }
        self.record_role_body_sub_traits(key, name);
    }

    /// A nested `sub` registered again at its block's entry, after its traits
    /// ran at BEGIN time: the traits are not run again. The fresh routine
    /// (which closes over this frame) stands, with the roles a trait mixed
    /// into the BEGIN-time copy (`$r does R`) composed onto its own cell
    /// (ADR-11827), as rakudo's clone of the traited routine keeps them.
    /// `false` when no BEGIN-time run recorded it, and when a trait wrapped
    /// the copy: the caller then runs the traits for this routine.
    // TODO(#22290): carry a trait's wrap over too.
    // Cost: O(1) amortized, plus a clone of the recorded mixin's overrides.
    pub(crate) fn replay_nested_sub_traits(&mut self, key: &(String, String), name: &str) -> bool {
        let Some(first) = self.types.registry().role_body_traited_subs.get(key).cloned() else {
            return false;
        };
        if first.def.as_ref().is_some_and(|def| def.routine_cell().has_wrappers()) {
            return false;
        }
        let Some(mixin) = first.mixin else {
            return true;
        };
        let ValueView::Mixin(_, mixins) = mixin.view() else {
            return true;
        };
        let code_var_key = format!("&{name}");
        let fq = crate::symbol::Symbol::intern(self.current_package_qualified(name));
        let fresh = match self
            .env
            .get(&code_var_key)
            .filter(|v| matches!(v.view(), ValueView::Sub(_)))
            .cloned()
        {
            Some(fresh) => fresh,
            None => {
                let Some(def) = self.types.routines().functions.get(&fq).cloned() else {
                    return false;
                };
                self.sub_value_from_function_def((*def).clone())
            }
        };
        let composed = Value::mixin_with_state(fresh.clone(), (**mixins).clone());
        if let Some(def) = self.types.routines().functions.get(&fq)
            && crate::runtime::routine_identity::routine_cell_of(&fresh).is_none_or(|cell| !cell.same(def.routine_cell()))
        {
            crate::runtime::routine_identity::store_composition(def.routine_cell(), composed.clone(), None);
        }
        let composed = crate::runtime::routine_identity::note_routine_composition(composed, None);
        self.env.insert(code_var_key, composed);
        true
    }
}
