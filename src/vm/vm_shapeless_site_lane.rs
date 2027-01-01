//! The method-table lane for a receiver with no dispatch shape (#17331).
//!
//! [`vm_method_site_lane`] answers a built-in
//! method on a receiver of a built-in shape from the method table, past the
//! full `CallMethodMut` path's probes. A type object or an instance of a user
//! class, a role type object and `Any`/`Mu` themselves have no shape, so their
//! `.WHICH` ran the whole probe chain (~30 lanes, each answering "no") before
//! `answer_shapeless` found `Mu.WHICH`: ~16k instructions, against ~1.5k for
//! the same row on an `Int`. Monad builds its type-cache keys from
//! `M.WHICH ~ '|' ~ T.WHICH` on every constructor call.
//!
//! # The guard
//!
//! The lane takes every guard of the shaped lane (it runs after them), and:
//!
//! - the call has no arguments and names one of [`SHAPELESS_LANE_METHODS`],
//!   the identity and definedness methods every object inherits from `Mu`;
//! - the receiver is a plain type object (no `but` mixin), a plain instance
//!   of a class (not a `Failure`, whose definedness handles it, nor a lazy
//!   `Match`), a code object (`$!test.defined` on a stored closure), or `Nil`
//!   for its definedness and truth (`@a.first(...).defined`);
//! - the receiver's type does not declare or inherit a user method of that
//!   name (`user_shadows_builtin`, the probe the full path asks), nor has
//!   user code `augment`ed it;
//! - for `item`, `self`, `so`, `not` and `Bool`, an object's class has no built-in
//!   ancestor but `Any` and `Mu` (`object_has_only_user_ancestors`);
//! - `answer_shapeless`'s row for the call is a pure one, or the row of `so`,
//!   `not` or `Bool` for a type without a user `Bool` or `defined`: its pure half
//!   declines a receiver that carries its truth, which takes the full path.
//!
//! # The memo
//!
//! Everything but the first two checks depends only on the receiver's type,
//! the method and the registry, so it is remembered per
//! `(type, type-object bit, method)` for one registry write generation in the
//! `caches` subsystem (per interpreter, so per thread: no lock). A remembered
//! miss sends later calls straight to the full path.
//!
//! In debug builds the answer is cross-checked against the full path exactly
//! as the shaped lane's is (`check_method_site_lane`).

use super::*;
use crate::builtins::method_table;

/// The `Mu` methods the lane answers for a receiver with no shape.
pub(super) const SHAPELESS_LANE_METHODS: [&str; 8] = [
    "WHICH", "defined", "DEFINITE", "item", "self", "so", "not", "Bool",
];

/// The methods of the lane a `Nil` receiver has: `Mu`'s definedness and truth.
/// `Nil` declares none of them, so its own rows, its refusals and its
/// `FALLBACK` (`Interpreter::nil_protocol_step`) never answer one.
// Cost: O(1).
fn nil_inherits(method: crate::symbol::Symbol) -> bool {
    asks_truth(method) || method == crate::sym!("defined")
}

/// The methods whose answer is the receiver's truth, which `Mu` finds by
/// calling its `Bool`, and that by calling `defined`.
fn asks_truth(method: crate::symbol::Symbol) -> bool {
    method == crate::sym!("so") || method == crate::sym!("not") || method == crate::sym!("Bool")
}

/// The methods that answer the object itself or its truth, which an object of
/// a class derived from a built-in one may leave to the value it carries.
fn answers_the_object(method: crate::symbol::Symbol) -> bool {
    asks_truth(method) || method == crate::sym!("item") || method == crate::sym!("self")
}

/// The row of `Mu`'s built-in truth, for a receiver whose `method` resolved
/// to `row`. `Mu` lists the row that asks a user `Bool` ahead of it, and the
/// caller has established that there is none. `None` for another owner's row.
// Cost: O(m), m = the rows `Mu` declares for `method`.
fn pure_truth_row(
    row: method_table::RowId,
    method: crate::symbol::Symbol,
) -> Option<method_table::RowId> {
    use method_table::RowFlags;
    if method_table::row(row).owner() != "Mu" {
        return None;
    }
    method_table::owner_rows_at(crate::sym!("Mu"), method, 0).find(|&id| {
        !method_table::row(id)
            .flags
            .contains(RowFlags::PREEMPTS_PURE)
    })
}

impl Interpreter {
    /// The row that answers the zero-argument `CallMethodMut` (on the
    /// variable `target_name_idx` names) or `CallMethod` (on an inline
    /// expression, `None`) whose receiver sits at `self.stack[base]` and has
    /// no dispatch shape, or `None` to run the full path. The caller has
    /// applied the shaped lane's guards.
    // Cost: O(1) on a memo hit (one hash probe); a miss adds the memoized
    // user-method probe and one table lookup.
    pub(super) fn shapeless_site_lane_row(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_name_idx: Option<u32>,
        base: usize,
    ) -> Option<method_table::RowId> {
        let method = code.const_sym(name_idx);
        if !SHAPELESS_LANE_METHODS.contains(&method.as_str()) {
            return None;
        }
        let (type_sym, type_object) = match self.stack[base].view() {
            ValueView::Package(name) => {
                if name.with_str(|s| s.contains("+{")) {
                    return None;
                }
                (name, true)
            }
            ValueView::Instance { class_name, .. } => {
                if crate::value::failure_class::is_failure_class(class_name)
                    || self.stack[base].is_lazy_match_value()
                {
                    return None;
                }
                (class_name, false)
            }
            // `@a.first(...)` that found nothing.
            ValueView::Nil if nil_inherits(method) => (crate::sym!("Nil"), true),
            // A code object's `defined`/`WHICH` is `Mu`'s unless its type
            // declares one (`augment`), which the probe below asks.
            ValueView::Sub(_) => {
                let name = crate::value::type_name::value_type_name(&self.stack[base]);
                (code_type_sym(name)?, false)
            }
            _ => return None,
        };
        if target_name_idx.is_some_and(|idx| {
            crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(
                crate::vm::vm_value_helpers::const_str(code, idx),
            )
        }) {
            return None;
        }
        let generation = self.types.registry_write_generation();
        let key = (type_sym, type_object, method);
        if let Some(&(memo_gen, row)) = self.caches.shapeless_site_lane.get(&key)
            && memo_gen == generation
        {
            return row;
        }
        let target = self.stack[base].clone();
        // A probe: a dying resolution declines the lane; the generic call
        // path resolves the method again and reports it.
        let row = if self
            .user_shadows_builtin(&target, method, &[])
            .unwrap_or(true)
            || self.native_lever_a_user_override_sym(&target, method)
            || (asks_truth(method) && self.truth_is_user_code(&target))
            || (answers_the_object(method) && !self.object_has_only_user_ancestors(&target))
        {
            None
        } else {
            method_table::shapeless_row(Some(self), &target, method, 0).and_then(|row| {
                if asks_truth(method) {
                    pure_truth_row(row, method)
                } else {
                    method_table::row(row).is_pure().then_some(row)
                }
            })
        };
        if self.dispatch.native_base_bypass.is_none() {
            self.caches
                .shapeless_site_lane
                .insert(key, (generation, row));
        }
        row
    }

    /// Whether the object `target` is of a class with no built-in ancestor but
    /// `Any` and `Mu`. An object of an `is Int` class carries an `Int`, whose
    /// methods answer before `Mu`'s (`native_base::redirect`): the truth of
    /// such a zero is `False`. True for anything but an object.
    // Cost: O(m), m = MRO length.
    fn object_has_only_user_ancestors(&self, target: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return true;
        };
        self.types.mro_is_user_declared(class_name.as_str())
    }

    /// Whether the truth of `target` can run a `Bool` or `defined` that user
    /// code declared for its type.
    // Cost: two memoized probes.
    fn truth_is_user_code(&mut self, target: &Value) -> bool {
        [crate::sym!("Bool"), crate::sym!("defined")]
            .into_iter()
            .any(|method| {
                self.user_shadows_builtin(target, method, &[])
                    .unwrap_or(true)
                    || self.native_lever_a_user_override_sym(target, method)
            })
    }
}

/// The symbol of a code object's type as `value_type_name` spells it, from
/// the well-known names alone (no intern per call); `None` for anything else.
// Cost: O(1).
fn code_type_sym(name: &str) -> Option<crate::symbol::Symbol> {
    Some(match name {
        "Sub" => crate::sym!("Sub"),
        "Operator" => crate::sym!("Operator"),
        "Block" => crate::sym!("Block"),
        "Method" => crate::sym!("Method"),
        "Submethod" => crate::sym!("Submethod"),
        "WhateverCode" => crate::sym!("WhateverCode"),
        _ => return None,
    })
}
