//! `is implementation-detail` on a type, read back with
//! `.^is-implementation-detail`.
//!
//! A type's own mark: neither a subclass nor a class that does the role has
//! it. The parser cannot tell the trait from a parent of that name, so a class
//! or role header carries it among its parents and the registration takes it
//! out there. With an argument it is one of the declaration's custom traits.

use super::*;
use crate::opcode::DeclTraitArg;

pub(crate) const TRAIT_NAME: &str = "implementation-detail";

impl crate::runtime::type_state::TypeState {
    /// Mark the type `name`, or take its mark away.
    // Cost: O(1).
    pub(crate) fn set_implementation_detail(&mut self, name: &str, marked: bool) {
        if marked == self.registry().implementation_detail_types.contains(name) {
            return;
        }
        let mut registry = self.registry_mut();
        if marked {
            registry.implementation_detail_types.insert(name.to_string());
        } else {
            registry.implementation_detail_types.remove(name);
        }
    }
}

impl Interpreter {
    /// `is implementation-detail(ARG)` among the traits of a class or role.
    // Cost: O(t), t = traits on the declaration, plus evaluating the argument.
    pub(crate) fn apply_implementation_detail_argument(
        &mut self,
        type_name: &str,
        traits: &[(String, Option<DeclTraitArg>)],
    ) -> Result<(), RuntimeError> {
        let Some((_, arg)) = traits.iter().find(|(name, _)| name == TRAIT_NAME) else {
            return Ok(());
        };
        let marked = match arg {
            Some(arg) => self.eval_decl_trait_arg(arg)?.truthy(),
            None => true,
        };
        self.types.set_implementation_detail(type_name, marked);
        Ok(())
    }

    /// `T.^is-implementation-detail`: 1 for a type with the mark, else 0.
    // Cost: O(1).
    pub(crate) fn mop_is_implementation_detail(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let marked = args.first().is_some_and(|invocant| {
            let name = self.mop_receiver_owner(invocant);
            self.types
                .registry()
                .implementation_detail_types
                .contains(&name)
        });
        Ok(Value::int(i64::from(marked)))
    }
}
