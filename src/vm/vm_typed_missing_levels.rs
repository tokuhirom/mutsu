//! The levels a deferred element creates inside a typed container
//! (`my Array[Int] %h; my $x := %h<a>[1]; $x = 3`). The walk that creates them
//! (`Value::hash_entry_terminal`) makes plain Arrays and Hashes; a level that
//! goes into a container with an element type is made here first, as that type,
//! or refused by it as the direct store `%h<a>[1] = 3` is (#25468).

use super::vm_typed_scalar_vivify::mu_subscript_refusal;
use super::*;
use crate::value::{EntryStep, EntryTerminal};

impl Interpreter {
    /// The container that a subscript below a missing element of type `ty`
    /// needs, when `ty` says what to make; `None` when a plain Array or Hash
    /// is one. `slot` names the element in the refusal of a type that neither
    /// is.
    // Cost: O(|ty|), plus one type check.
    pub(super) fn fresh_level_of_type(
        &mut self,
        ty: &str,
        positional: bool,
        slot: &str,
    ) -> Result<Option<Value>, RuntimeError> {
        if let Some(made) = Self::fresh_typed_element(ty, positional) {
            return Ok(Some(made));
        }
        if ty == "Mu" {
            return Err(mu_subscript_refusal(positional, None));
        }
        let (made, of_type) = self.vivified_container(ty, positional)?;
        if of_type {
            return Ok(Some(made));
        }
        if loan_env!(self, declared_type_matches(ty, &made)) {
            return Ok(None);
        }
        Err(self.type_check_element_failure(slot, ty, &made))
    }

    /// The container that a multi-dimensional store makes for the element `key`
    /// of `target`, when `target` declares the type of its elements and has no
    /// such element; `None` when a plain one will do or nothing is missing.
    // Cost: O(1) without an element type or for the last dimension; else as
    // `fresh_level_of_type`.
    pub(super) fn missing_level_of_type(
        &mut self,
        target: &Value,
        key: &Value,
        rest: &[Value],
        positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        if rest.is_empty() {
            return Ok(None);
        }
        let (ty, held) = match target.view() {
            ValueView::Array(array, _) => {
                let index = crate::vm::vm_var_multidim_helpers::index_to_usize(key);
                let held = index.and_then(|index| array.items().get(index).cloned());
                (array.value_type.clone(), held)
            }
            ValueView::Hash(map) => {
                let held = if map.key_type.is_some() {
                    map.get(crate::runtime::utils::value_which_key(key).as_str())
                } else {
                    map.get(Value::hash_key_encode(key).as_str())
                };
                (map.value_type.clone(), held.cloned())
            }
            _ => return Ok(None),
        };
        let Some(ty) = ty.filter(|ty| !matches!(ty.as_str(), "Any" | "Mu")) else {
            return Ok(None);
        };
        let missing = held.is_none_or(|held| {
            matches!(
                held.deref_container().view(),
                ValueView::Nil | ValueView::Package(..)
            )
        });
        if !missing {
            return Ok(None);
        }
        Ok(self
            .fresh_level_of_type(&ty, positional, "element")?
            .map(Value::itemize_for_element_store))
    }

    /// Create the missing levels of `token` that go into a typed container.
    /// They are put in place once all of them are made, so a refused one leaves
    /// nothing behind. `below` says that a method is about to make the element
    /// itself an Array (`true`) or a Hash (`false`).
    // Cost: O(1) for a path of one step; else O(k^2), k = length of the path,
    // and only for the write that creates the element.
    pub(crate) fn vivify_typed_levels(
        &mut self,
        token: &Value,
        below: Option<bool>,
    ) -> Result<(), RuntimeError> {
        let ValueView::HashEntryRef { root, path, .. } = token.view() else {
            return Ok(());
        };
        let step_is_positional = |at: usize| match path.get(at) {
            Some(step) => matches!(step, EntryStep::Index(_)),
            None => below == Some(true),
        };
        let levels = path.len() + usize::from(below.is_some());
        // The first level that is not there.
        let mut missing = None;
        for depth in 1..levels {
            let level = Value::hash_entry_ref(root.clone(), path[..depth].to_vec());
            let Some(slot) = level.hash_entry_locate() else {
                return Ok(());
            };
            if slot
                .peek()
                .is_none_or(|held| crate::value::is_container_hole(&held))
            {
                missing = Some((depth, slot));
                break;
            }
        }
        let Some((depth, slot)) = missing else {
            return Ok(());
        };
        let Some(outermost) = self.fresh_level_in(&slot, step_is_positional(depth))? else {
            return Ok(());
        };
        let mut container = outermost.clone();
        for depth in depth + 1..levels {
            let Some(inner) = EntryTerminal::of(container.descalarize(), &path[depth - 1]) else {
                break;
            };
            let Some(made) = self.fresh_level_in(&inner, step_is_positional(depth))? else {
                break;
            };
            inner.insert(made.clone().itemize_for_element_store());
            container = made;
        }
        slot.insert(outermost.itemize_for_element_store());
        Ok(())
    }

    /// Store `val` in the element that the deferred `token` stands for, which is
    /// created here with the levels above it, under the element type of the
    /// container that holds it. Answers what is stored.
    // Cost: as `vivify_typed_levels`, plus one type check of `val`.
    pub(crate) fn write_missing_element(
        &mut self,
        token: &Value,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        self.vivify_typed_levels(token, None)?;
        let constraint = (!val.is_nil())
            .then(|| token.hash_entry_locate()?.element_constraint())
            .flatten();
        let val = match constraint {
            Some((ty, owner)) => {
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::NIL));
                crate::value::register_element_constraint(&cell, &ty, &owner);
                self.coerce_container_cell_store(&cell, val)?
            }
            None => val,
        };
        token.hash_entry_write(val.clone());
        Ok(val)
    }

    /// The container to create at `slot`; `None` when a plain one will do.
    // Cost: as `fresh_level_of_type`.
    fn fresh_level_in(
        &mut self,
        slot: &EntryTerminal,
        positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        match slot.element_constraint() {
            Some((ty, _)) if ty != "Any" => {
                self.fresh_level_of_type(&ty, positional, &slot.slot_name())
            }
            _ => Ok(None),
        }
    }

    /// [`super::vm_call_method_ops::hash_entry_invocant`], whose push into a
    /// missing element creates the levels above it.
    // Cost: as `hash_entry_invocant` and `vivify_typed_levels`.
    pub(super) fn missing_entry_invocant(
        &mut self,
        method: &str,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        if crate::builtins::method_table::appends_elements(method) {
            self.vivify_typed_levels(target, Some(true))?;
        }
        Ok(super::vm_call_method_ops::hash_entry_invocant(
            method, target,
        ))
    }
}
