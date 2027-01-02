//! The declared vs. bound element type of an `@`/`%` variable after `:=`.
//!
//! A `:=` bind aliases the RHS container, and element operations through the
//! variable must then obey the *bound container's* element type
//! (`my @a := Array[Int].new; @a[0] = "x"` dies). The by-name lane
//! (`__mutsu_type::<name>`) is what those operations consult, so the bind
//! paths propagate the container's type into it.
//!
//! A later rebind, however, is checked against the variable's *declaration*,
//! not against whatever it happens to be bound to right now: an untyped
//! `my @a` only constrains to `Positional`, so `@a := Array[Str].new` after
//! `@a := Array[Int].new` is fine, while `my Cool @c` still refuses
//! `Array[Any]` whatever it was bound to before.
//!
//! When a bind makes the two differ, the lane value becomes
//! `Pair(declared => current)` instead of the plain `Str` constraint:
//! `declared` is the declaration's element type (`""` for an untyped
//! declaration) and `current` the bound container's (a `Str`, or `Nil` when
//! the bound container is untyped). Keeping both halves in the one env entry
//! means every mechanism that scopes, saves, restores or captures the lane
//! (block exit, closure capture, routine return) carries the declaration with
//! it, and a re-declaration — which writes a plain `Str` or removes the key —
//! drops the override for free.

use super::*;

impl Interpreter {
    /// The element type `name` was DECLARED with, for checking a `:=` rebind.
    ///
    /// Differs from [`Self::var_type_constraint`] only after a bind replaced
    /// the in-effect constraint with the bound container's element type.
    // Cost: O(1) for a name no typed declaration has used; else as
    // `declared_meta_lane_of`.
    pub(crate) fn var_declared_type_constraint(&self, name: &str) -> Option<String> {
        if !crate::runtime::runtime_var_meta::env_type_constraint_seen() {
            return None;
        }
        let name_sym = Symbol::intern(name);
        if !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(name_sym) {
            return None;
        }
        // The record of the variable the running code means: the env shows a
        // module's code that of its caller's variable of the name.
        let lane = crate::runtime::runtime_var_meta::type_meta_key_for_sym(name_sym);
        declared_half(&self.declared_meta_lane_of(name_sym, lane)?)
    }

    /// [`Self::var_declared_type_constraint`] of the variable a bind stores
    /// into. A slot the code declares is the code's own variable: one of its
    /// name outside the routine has no say (`my Int @v; sub f { my @v := ["x"] }`
    /// in a module).
    // Cost: O(1) for a slot declared untyped; else O(d), d = the running
    // frame's tiers; by name as `var_declared_type_constraint`.
    pub(crate) fn decl_declared_type_constraint(
        &self,
        decl: crate::vm::StoreDecl<'_>,
        name: &str,
    ) -> Option<String> {
        let Some((code, idx)) = decl else {
            return self.var_declared_type_constraint(name);
        };
        if code.declared_constraint(idx) == crate::binding_desc::DeclaredConstraint::Untyped {
            return None;
        }
        let lane = crate::runtime::runtime_var_meta::type_meta_key_for_sym(Symbol::intern(name));
        declared_half(self.env.get_record_in_frame(lane)?)
    }

    /// Install the element type of the container `name` was just `:=`-bound
    /// to as its in-effect constraint, preserving its declared one (see the
    /// module docs). `constraint` is in [`Self::set_var_type_constraint`]'s
    /// format; `None` means the bound container is untyped.
    // Cost: O(1).
    pub(crate) fn set_var_bound_type_constraint(
        &mut self,
        decl: crate::vm::StoreDecl<'_>,
        name: &str,
        constraint: Option<String>,
    ) {
        let declared = self.decl_declared_type_constraint(decl, name);
        self.set_var_type_constraint(name, constraint);
        // The record just written, in the frame: by name, a file's variable
        // still answers with the container it held before the bind.
        let current = self
            .own_var_type_constraint_record(Symbol::intern(name))
            .and_then(|c| c.as_str().map(str::to_owned));
        if current == declared {
            // The plain `Str` (or absent) lane already says both.
            return;
        }
        let name_sym = Symbol::intern(name);
        let current = match current {
            Some(c) => crate::runtime::constraint_meta::constraint_meta_value_str(&c),
            None => Value::NIL,
        };
        self.env.insert_sym(
            crate::runtime::runtime_var_meta::type_meta_key_for_sym(name_sym),
            Value::pair(declared.unwrap_or_default(), current),
        );
        crate::runtime::runtime_var_meta::mark_env_type_constraint_seen_for(name_sym);
    }
}

/// The declared type a variable's type record holds (see the module docs).
// Cost: O(n) to copy the type's name.
fn declared_half(record: &Value) -> Option<String> {
    match record.view() {
        ValueView::Str(tc) => Some(tc.as_str().to_owned()),
        ValueView::Pair(declared, _) => (!declared.is_empty()).then(|| declared.clone()),
        _ => None,
    }
}
