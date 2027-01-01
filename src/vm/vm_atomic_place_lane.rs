//! Atomic operations with machine integers on an attribute (`cas $!v, $seen,
//! $new`, `$!v⚛++`) and `cas` on an array element (#12120).
//!
//! As `vm_atomic_cell_lane` does for a scalar variable: the place that holds the
//! value is the one the general helper works on, and what is asked first is only
//! whether it takes the new value as it is. Everything but a machine integer in
//! a place declared `atomicint`, `int`, `Int` or without a type is declined
//! before anything is changed.

use super::vm_atomic_cell_lane::AtomicOp;
use super::*;

impl Interpreter {
    /// Performs the call of the atomic helper `helper` on an attribute or an
    /// element, whose arguments are the stack from `start` on, and answers its
    /// result; `None`, with nothing changed, when the general helper has to run.
    // Cost: O(1).
    pub(super) fn atomic_place_lane(&mut self, helper: Symbol, start: usize) -> Option<Value> {
        if helper == crate::sym!("__mutsu_cas_array_elem") {
            return self.atomic_elem_cas(start);
        }
        if helper == crate::sym!("__mutsu_cas_array_multidim") {
            return self.atomic_multidim_cas(start);
        }
        let args = self.stack.get(start..)?;
        let op = AtomicOp::of(helper, args.len())?;
        let spelled = args[0].as_str()?;
        let bare = spelled.strip_prefix('!')?;
        if !bare.starts_with(|c: char| c.is_alphabetic() || c == '_') {
            return None;
        }
        let name = Symbol::lookup(spelled)?;
        let bare = Symbol::lookup(bare)?;
        if self.lexicals.readonly_kind_sym(name).is_some() {
            return None;
        }
        // A method of the object's class, or a block that took `self` along and
        // runs under no method (a `start`), as `self_attr_cell_target` has it.
        let invocant = self.frame_invocant()?;
        let object = invocant.as_instance()?;
        // The class the code is written in decides whose `$!v` it is
        // (`lexical_attr_owner`); only the object's own class is answered here.
        let owner = self.lexical_attr_owner(Some(object.class_name));
        if owner != Some(object.class_name) {
            return None;
        }
        if self
            .class_attr_where_constraint(object.class_name.as_str(), bare.as_str(), '$')
            .is_some()
        {
            return None;
        }
        if let Some(ty) = self.self_attr_type_constraint_of(&invocant, name.as_str(), name)
            && !matches!(ty.as_str(), "atomicint" | "int" | "Int")
        {
            return None;
        }
        let declared = crate::qualified::qualified_attr_key(object.class_name, bare);
        let keys = [declared, bare];
        let (answer, now) = match op {
            AtomicOp::Cas => {
                let (seen, new) = (args[1].as_int()?, args[2].as_int()?);
                let (held, _) = object
                    .attributes
                    .update_int(keys, |held| (held == seen).then_some(new))?;
                (held, if held == seen { new } else { held })
            }
            AtomicOp::Add {
                delta,
                answers_old,
                wraps: true,
            } => {
                let delta = delta.or_else(|| args.get(1)?.as_int())?;
                let (held, next) = object
                    .attributes
                    .update_int(keys, |held| Some(held.wrapping_add(delta)))?;
                let next = next?;
                (if answers_old { held } else { next }, next)
            }
            _ => return None,
        };
        // The copy that readers by name see.
        self.env_mut().insert_sym_noting(name, Value::int(now));
        Some(Value::int(answer))
    }

    /// `cas @a[$i], $seen, $new` on an element that has its cell already.
    // Cost: O(1).
    fn atomic_elem_cas(&self, start: usize) -> Option<Value> {
        let [name, array, index, seen, new] = self.stack.get(start..)? else {
            return None;
        };
        let (index, seen, new) = (index.as_int()?, seen.as_int()?, new.as_int()?);
        let name = name.as_str()?;
        if self.container_lane_applies(name) {
            return None;
        }
        let cell = crate::runtime::builtins_atomic_elem_cell::int_elem_cell(
            array,
            usize::try_from(index).ok()?,
            || self.var_type_constraint(name).is_none(),
        )?;
        let mut held = cell.lock().unwrap_or_else(|e| e.into_inner());
        let current = held.as_int()?;
        if current == seen {
            *held = Value::int(new);
        }
        Some(Value::int(current))
    }
}
