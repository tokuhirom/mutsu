//! The scope a class or role declaration takes its parents, its roles and the
//! types of its attributes from, when the routine that runs it was called from
//! a block with a type of the same name (#24597).

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::Value;

/// The bindings [`Interpreter::bind_outer_types`] replaced.
pub(super) type HiddenTypes = Vec<(Symbol, Option<Value>)>;

impl Interpreter {
    /// Bind each of `types` (a spelling and the registered name of the type it
    /// means where the declaration is written) that another lexical type of
    /// the program may hide, for [`Self::restore_hidden_types`].
    // Cost: O(t), t = `types`, plus a few registry probes for each.
    pub(super) fn bind_outer_types(&mut self, types: &[(String, String)]) -> HiddenTypes {
        let mut hidden = HiddenTypes::new();
        for (spelling, registered) in types {
            if self.written_type_spelling(registered, spelling).is_none() {
                continue;
            }
            let value = Value::package(Symbol::intern(registered));
            let spelled = Symbol::intern(spelling);
            for key in [spelled, crate::term_names::lexical_type_key_sym(spelled)] {
                hidden.push((key, self.env().get_sym(key).cloned()));
                self.env_mut().insert_sym(key, value.clone());
            }
        }
        hidden
    }

    /// Undo [`Self::bind_outer_types`].
    // Cost: O(h), h = `hidden`.
    pub(super) fn restore_hidden_types(&mut self, hidden: HiddenTypes) {
        for (key, value) in hidden {
            match value {
                Some(value) => self.env_mut().insert_sym(key, value),
                None => self.env_mut().remove_sym(key),
            };
        }
    }
}
