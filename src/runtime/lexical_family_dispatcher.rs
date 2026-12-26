//! A family dispatcher a lexical import bound is its captured candidates
//! alone (#19950): a by-name call must not trade them for the family the
//! name reaches from the caller (#20433).

use super::*;

impl Interpreter {
    /// Whether an import in force here binds the multi family `name`, also
    /// where the unit declares candidates of its own.
    // Cost: O(s + f), s = the import sets around the running code, f = the
    // family's candidates.
    pub(crate) fn imports_routine_family(&self, name: &str) -> bool {
        // An import that installed its candidates under the importing package.
        let package = Symbol::intern(&self.current_package());
        let family = crate::qualified::qualified(package, Symbol::intern(name));
        let routines = self.types.routines();
        let installed = routines.functions.family_keys(family.as_str()).iter().any(|key| {
            key.as_str().contains('/')
                && routines.functions.get(key).is_some_and(|def| def.package != package)
        });
        drop(routines);
        if installed {
            return true;
        }
        let chain = self.eval_lexical_import_chain();
        let imported = self.lexical_import_code_object(&chain, Symbol::intern(name));
        imported.is_some_and(|value| match value.view() {
            ValueView::Sub(data) => Self::is_lexical_family_dispatcher(&data),
            _ => false,
        })
    }

    /// Whether `data` is a dispatcher a lexical import bound
    /// ([`crate::symbol::wk::multi_dispatch_lexical_family`]). Its proto,
    /// when it does more than dispatch, travels with it
    /// (`with_dispatch_proto`). The proto the bare name reaches from the
    /// calling scope can be another module's same-named one: the program's
    /// later `use Y` beside a module's `use X` aliased it under the same
    /// registry name.
    // Cost: O(1).
    pub(crate) fn is_lexical_family_dispatcher(data: &crate::value::SubData) -> bool {
        data.env
            .get_sym(crate::symbol::wk::multi_dispatch_lexical_family())
            .is_some()
    }
}
