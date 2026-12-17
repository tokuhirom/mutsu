//! `Metamodel::Primitives.configure_destroy`.

use crate::value::{RuntimeError, Value, ValueView};

use super::Interpreter;

impl Interpreter {
}

impl crate::runtime::type_state::TypeState {
    /// `Metamodel::Primitives.configure_destroy($type, $destroy)`: whether
    /// instances of `$type` are finalized (their `DESTROY` run), as rakudo's
    /// `nqp::settypefinalize`. Returns the type. A true flag enables the
    /// DESTROY bookkeeping for instances built after the call; mutsu then
    /// runs the type's `DESTROY` methods found by the usual MRO walk. A false
    /// flag stops them from running.
    // Cost: O(1) (one set insert or removal).
    pub(super) fn mp_configure_destroy(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        let type_val = args
            .first()
            .cloned()
            .ok_or_else(|| RuntimeError::new("configure_destroy requires a type argument"))?;
        let enable = args.get(1).is_some_and(Value::truthy);
        let name = match type_val.view() {
            ValueView::Package(sym) => Some(sym),
            ValueView::Instance { class_name, .. } => Some(class_name),
            _ => None,
        };
        if let Some(name) = name {
            if enable {
                self.finalize_disabled.remove(&name);
                crate::value::note_destroy_method_declared();
            } else {
                self.finalize_disabled.insert(name);
            }
        }
        Ok(type_val)
    }
}
