//! `cas $v, $seen, $new`, `⚛$v`, `$v ⚛= 1`, `$v ⚛+= 1`, `$v⚛++` and their kin
//! on a scalar that has a shared cell (#12120).
//!
//! The cell of the variable is the atomic primitive whichever way the
//! operation is reached (`Interpreter::atomic_scalar_cell`). What remains to be
//! asked is whether the variable may be written and whether its type takes the
//! new value as it is: a machine integer, or an object where the variable has
//! no type. Everything else (an attribute, an element, a value of another kind,
//! a variable that has no cell yet) is declined before anything is changed.

use super::*;
use crate::binding_desc::DeclaredConstraint;
use std::borrow::Cow;

/// An atomic helper the lane answers.
pub(super) enum AtomicOp {
    Fetch,
    Store,
    Cas,
    /// Add `delta`, or the operand when there is none.
    Add {
        delta: Option<i64>,
        answers_old: bool,
        wraps: bool,
    },
}

impl AtomicOp {
    /// The operation helper `name` performs with `arity` arguments.
    // Cost: O(1).
    pub(super) fn of(name: Symbol, arity: usize) -> Option<Self> {
        let step = |delta, answers_old| {
            Some(AtomicOp::Add {
                delta: Some(delta),
                answers_old,
                wraps: true,
            })
        };
        let add = |answers_old, wraps| {
            Some(AtomicOp::Add {
                delta: None,
                answers_old,
                wraps,
            })
        };
        match arity {
            3 if name == crate::sym!("__mutsu_cas_var") => Some(AtomicOp::Cas),
            1 if name == crate::sym!("__mutsu_atomic_fetch_var") => Some(AtomicOp::Fetch),
            1 if name == crate::sym!("__mutsu_atomic_post_inc_var") => step(1, true),
            1 if name == crate::sym!("__mutsu_atomic_pre_inc_var") => step(1, false),
            1 if name == crate::sym!("__mutsu_atomic_post_dec_var") => step(-1, true),
            1 if name == crate::sym!("__mutsu_atomic_pre_dec_var") => step(-1, false),
            2 if name == crate::sym!("__mutsu_atomic_store_var") => Some(AtomicOp::Store),
            2 if name == crate::sym!("__mutsu_atomic_add_var") => add(false, true),
            2 if name == crate::sym!("__mutsu_atomic_fetch_add_var") => add(true, true),
            2 if name == crate::sym!("__mutsu_cas_add_var") => add(false, false),
            _ => None,
        }
    }
}

/// Whether a cell that holds `held` hands its reads and stores on to another
/// container.
// Cost: O(1).
fn is_container(held: &Value) -> bool {
    held.is_proxy_value() || held.is_container_ref()
}

impl Interpreter {
    /// Performs the call of the atomic helper `helper` whose arguments are the
    /// stack from `start` on, and answers its result; `None`, with nothing
    /// changed, when the general helper has to run.
    // Cost: O(1); as `atomic_outer_binding` for a variable of an enclosing scope.
    pub(super) fn atomic_cell_lane(
        &self,
        code: &CompiledCode,
        helper: Symbol,
        start: usize,
    ) -> Option<Value> {
        let args = self.stack.get(start..)?;
        let op = AtomicOp::of(helper, args.len())?;
        let (name, slot) = match args[0].as_varref() {
            Some((name, ..)) => (name, args[0].varref_slot().filter(|slot| *slot != u32::MAX)),
            None => (Symbol::lookup(args[0].as_str()?)?, None),
        };
        // No attribute, dynamic variable or temporary of the compiler.
        if name.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL == 0
            || (!matches!(op, AtomicOp::Fetch) && self.lexicals.readonly_kind_sym(name).is_some())
        {
            return None;
        }
        let held;
        let bound = match slot {
            Some(slot) => {
                let slot = slot as usize;
                if code.locals_sym.get(slot) != Some(&name) {
                    return None;
                }
                self.locals.get(slot)?
            }
            None => {
                held = self.atomic_outer_binding(code, name)?;
                &*held
            }
        };
        let ValueView::ContainerRef(cell) = bound.view() else {
            return None;
        };
        match op {
            AtomicOp::Fetch => Some(cell.load()).filter(|held| !is_container(held)),
            AtomicOp::Store => {
                let new = self.atomic_stored_value(code, name, slot, &cell, &args[1])?;
                let mut held = cell.lock().unwrap_or_else(|e| e.into_inner());
                if is_container(&held) {
                    return None;
                }
                // What it held is dropped after the lock is released.
                let old = std::mem::replace(&mut *held, new.clone());
                drop(held);
                drop(old);
                Some(new)
            }
            AtomicOp::Cas => {
                let seen = &args[1];
                if seen.is_varref() || seen.is_container_ref() {
                    return None;
                }
                let new = self.atomic_stored_value(code, name, slot, &cell, &args[2])?;
                let mut held = cell.lock().unwrap_or_else(|e| e.into_inner());
                if is_container(&held) {
                    return None;
                }
                let current = held.clone();
                if crate::runtime::builtins_atomic::cas_retry_matches(&current, seen) {
                    *held = new;
                }
                Some(current)
            }
            AtomicOp::Add {
                delta,
                answers_old,
                wraps,
            } => {
                let delta = delta.or_else(|| args.get(1)?.as_int())?;
                let mut held = cell.lock().unwrap_or_else(|e| e.into_inner());
                let current = held.as_int()?;
                let next = match wraps {
                    true => current.wrapping_add(delta),
                    false => current.checked_add(delta)?,
                };
                *held = Value::int(next);
                Some(Value::int(if answers_old { current } else { next }))
            }
        }
    }

    /// What the plain variable `name` of an enclosing scope is bound to: the
    /// one of a routine around `code`, else a class body's or a module's own
    /// before the env, which holds the same-named one of the program that
    /// called the module.
    // Cost: O(1), as `package_scope_lexical` and `unit_scope_lexical`.
    fn atomic_outer_binding(&self, code: &CompiledCode, name: Symbol) -> Option<Cow<'_, Value>> {
        // A closure has the variable of a routine around it in its env. The
        // running code need not be `code`, which a light call enters no frame
        // for, so the stores cannot tell by themselves.
        if code.is_routine_scoped_free(name) && !code.declared_in_routine {
            return self.env().get_sym(name).map(Cow::Borrowed);
        }
        // An `our` variable of the package is left to the general path.
        if self.our_package_scalar_cell(name.as_str()).is_some() {
            return None;
        }
        self.package_scope_lexical_in(code, name.as_str())
            .or_else(|| self.unit_scope_lexical(name.as_str(), Some(name)))
            .map(Cow::Owned)
            .or_else(|| self.env().get_sym(name).map(Cow::Borrowed))
    }

    /// The machine integer that the plain variable `name` of an enclosing scope
    /// holds in its shared cell, which is what an atomic read of it answers.
    // Cost: as `atomic_outer_binding`.
    pub(super) fn atomic_outer_int(&self, code: &CompiledCode, name: Symbol) -> Option<Value> {
        if name.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL == 0 {
            return None;
        }
        let bound = self.atomic_outer_binding(code, name)?;
        let ValueView::ContainerRef(cell) = bound.view() else {
            return None;
        };
        Some(cell.load()).filter(|held| held.as_int().is_some())
    }

    /// The same for the running frame's own variable at `slot`.
    // Cost: O(1).
    pub(super) fn atomic_slot_int(&self, name: Symbol, slot: usize) -> Option<Value> {
        if name.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL == 0 {
            return None;
        }
        let ValueView::ContainerRef(cell) = self.locals.get(slot)?.view() else {
            return None;
        };
        Some(cell.load()).filter(|held| held.as_int().is_some())
    }

    /// What a store of `new` puts into the variable `name`, in the running
    /// code's `slot` or of an enclosing scope, with the container `cell`:
    /// an object as an item. `None` for a value to be checked or converted.
    // Cost: O(1).
    fn atomic_stored_value(
        &self,
        code: &CompiledCode,
        name: Symbol,
        slot: Option<u32>,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        new: &Value,
    ) -> Option<Value> {
        self.atomic_target_takes(code, name, slot, cell, new)
            .then(|| Self::itemize_scalar_store(name.as_str(), new.clone()))
    }

    /// Whether that variable takes `new`, a machine integer or an object, as
    /// it is.
    // Cost: O(1).
    fn atomic_target_takes(
        &self,
        code: &CompiledCode,
        name: Symbol,
        slot: Option<u32>,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        new: &Value,
    ) -> bool {
        let is_int = new.as_int().is_some();
        if !is_int && !new.is_instance_view_value() {
            return false;
        }
        let takes = |ty: &str| {
            matches!(ty, "Any" | "Mu") || is_int && matches!(ty, "atomicint" | "int" | "Int")
        };
        if let Some(constraint) = crate::value::lookup_cell_constraint_unless_trivial(cell) {
            return constraint.where_check.is_none()
                && constraint.hook.is_none()
                && takes(&constraint.ty);
        }
        if let Some(slot) = slot.map(|slot| slot as usize)
            && code.declares_slot(slot)
        {
            if code.declared_constraint(slot) == DeclaredConstraint::Untyped {
                return true;
            }
            if let Some(baked) = self.baked_slot_constraint(code, slot) {
                return baked.as_str().is_some_and(takes);
            }
        }
        match self.var_type_constraint_value_sym(name) {
            Some(constraint) => constraint.as_str().is_some_and(takes),
            None => true,
        }
    }
}
