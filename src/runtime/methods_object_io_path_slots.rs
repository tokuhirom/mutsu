use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

impl Interpreter {
    /// The attribute slots an `IO::Path` constructor starts a user subclass's
    /// instance from: every attribute the subclass declares, in its unset
    /// state (`CREATE`'s slots: the attribute's type object, an empty
    /// container). `IO::Path.new` runs no `BUILDALL`, so a declared default
    /// (`has $.z = 5`) is not applied, and an unset `$.w` reads `(Any)`, as in
    /// rakudo. `IO::Path` itself and its `IO::Path::*` SPEC variants declare
    /// no attributes of their own here and start empty.
    // Cost: as `Interpreter::create_instance`, O(a), a = the class's attributes.
    pub(super) fn io_path_subclass_slots(
        &mut self,
        class_name: Symbol,
        cn_resolved: &str,
    ) -> HashMap<String, Value> {
        if cn_resolved == "IO::Path" || cn_resolved.starts_with("IO::Path::") {
            return HashMap::new();
        }
        let bare = self.create_instance(class_name);
        match bare.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .iter()
                .map(|(key, value)| (key.resolve(), value.clone()))
                .collect(),
            _ => HashMap::new(),
        }
    }
}
