//! Row skipping (ADR-21132 D5): whether a method call bypasses the built-in
//! method-table rows and goes to the interpreter's own resolution.
//!
//! The method table answers a call unless something at the call site takes
//! it away: a declaration of the program that shadows the built-in row (the
//! one shadow query, ADR-11276 §2.3), a callback that must write back into a
//! named container, a hash pun whose role declares the method, a typed-key
//! hash, or a carried-state owner whose rows answer through the interpreter.
//! Both call-method ops asked these questions inline, testing method names;
//! they are decided here once, so the ops hold no method-name tests for them
//! (ADR-21132 D6 condition 2).

use super::vm_receiver_classify::{is_pseudo_method, reflects_container};
use super::*;

/// The callbacks that bind `$_` rw: on a named array (`@a.map({ $_++ })`)
/// or hash (`%h.map({ .value++ })`, through each Pair's value) each element
/// they change is written back, so the interpreter's rw-writeback dispatch
/// must see the call (ADR-11276 §9.60).
// Cost: O(1).
#[inline]
pub(super) fn writes_back_through_callback(method: &str) -> bool {
    matches!(method, "map" | "grep" | "first")
}

/// The method that answers a hash's keys in its declared key type
/// (`my %h{Int}; %h.keys`): the variable's key constraint lives in the
/// interpreter's variable metadata, not in the hash value.
// Cost: O(1).
#[inline]
fn reads_declared_key_type(method: &str) -> bool {
    method == "keys"
}

impl Interpreter {
    /// Whether a `CallMethod` call skips the built-in rows: `.VAR` (never a
    /// row), a declaration of the program that shadows the row, or a
    /// carried-state owner that declares the method. A quoted pseudo-method
    /// that skips is remembered so the reflection macro defers to the
    /// class's method (`$obj."WHAT"()`).
    // Cost: O(1) for most calls; the shadow query and owner lookup are hash
    // probes.
    pub(crate) fn call_skips_rows(
        &mut self,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
        quoted: bool,
    ) -> Result<bool, RuntimeError> {
        let method = method_sym.as_str();
        let skip = reflects_container(method)
            || self.user_shadows_builtin(target, method_sym, args, quoted)?
            || Self::carried_state_owner_declares(target, method_sym);
        self.note_quoted_pseudo_skip(method, quoted, skip);
        Ok(skip)
    }

    /// Whether a `CallMethodMut` call on the variable `target_name` skips the
    /// built-in rows. Beyond the `CallMethod` questions: a quoted `.VAR`
    /// always skips (an unquoted one is the container view), a rw callback on
    /// a named array or hash writes back, a `role R is Hash` pun whose role declares
    /// the method answers it, and `.keys` on a hash with a declared key type
    /// reads that type from the variable.
    // Cost: O(1) for most calls; the shadow query, role lookup and variable
    // metadata are hash probes.
    pub(crate) fn mut_call_skips_rows(
        &mut self,
        target_name: &str,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
        quoted: bool,
    ) -> Result<bool, RuntimeError> {
        let method = method_sym.as_str();
        let skip = (quoted && reflects_container(method))
            || self.user_shadows_builtin(target, method_sym, args, quoted)?
            || (writes_back_through_callback(method)
                && (target_name.starts_with('@') || target_name.starts_with('%')))
            || self.hash_pun_role_declares(target, method)
            || (reads_declared_key_type(method)
                && target_name.starts_with('%')
                && loan_env!(self, var_hash_key_constraint(target_name)).is_some())
            || Self::carried_state_owner_declares(target, method_sym);
        self.note_quoted_pseudo_skip(method, quoted, skip);
        Ok(skip)
    }

    /// A `role R is Hash` pun (a Mixin around its storage instance) whose
    /// role declares `method keys`/`elems`/...: the role's method wins over
    /// the native Hash one.
    fn hash_pun_role_declares(&mut self, target: &Value, method: &str) -> bool {
        let inner = Self::hash_pun_inner(target).unwrap_or_else(|| target.clone());
        let ValueView::Instance { class_name, .. } = inner.view() else {
            return false;
        };
        // A pun keeps the name of a role declared `is Hash`/`is Map`, so its
        // class has an entry of its own in the declared role parents: any
        // other instance (a `Buf`, a plain class) is decided by two probes,
        // not by the role walk (#17429).
        let cn = class_name.as_str();
        let base = cn.split_once('[').map_or(cn, |(base, _)| base);
        let is_pun = {
            let registry = self.registry();
            (registry.role_parents.contains_key(cn) || registry.role_parents.contains_key(base))
                && registry.role_associative_base(cn).is_some()
        };
        is_pun && self.has_user_method_including_role(class_name.as_str(), method)
    }

    /// `Proc::Async`'s rows answer through the interpreter's owner lookup
    /// (ADR-11276 §9.128); the cascades must not. Tag-probed, so a lazy
    /// `Match` receiver is not materialized (#12917).
    fn carried_state_owner_declares(target: &Value, method_sym: Symbol) -> bool {
        crate::builtins::method_table::carried_state_owners_of(target).is_some_and(|owners| {
            owners
                .iter()
                .any(|owner| crate::builtins::method_table::owner_declares(owner, method_sym))
        })
    }

    /// `skip_pseudo_method_native` exists for exactly one purpose: a *quoted*
    /// MOP pseudo-method call (`$obj."WHAT"()`) must dispatch a user-defined
    /// method of that name instead of the reflection macro
    /// (`dispatch_method_by_name_1` consumes it). It is NOT a general "this
    /// receiver skips native dispatch" signal: setting it for every skip
    /// leaked the flag into the *first* nested dispatch of the same method
    /// name (`my $r = any("5","6"); $r.raku` rendered `any(5, "6")`).
    fn note_quoted_pseudo_skip(&mut self, method: &str, quoted: bool, skip: bool) {
        if quoted && skip && is_pseudo_method(method) {
            self.dispatch.skip_pseudo_method_native = Some(method.to_string());
        }
    }
}
