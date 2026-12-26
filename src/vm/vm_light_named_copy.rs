//! `is copy` on a plain named `$` scalar of a sub on the light named-call
//! plan (`light_named_copy_param`). The light bind already binds the
//! argument's value, not its container (a `$` copy of an `Array` still holds
//! that same `Array`, as in rakudo); what `is copy` adds is that the parameter
//! stays writable and owns its name's type metadata.

use super::*;

impl Interpreter {
    /// Leave `is copy` named parameter `i` of `cf` writable, owning its
    /// name's type metadata: a typed one registers its constraint (so a store
    /// into the copy is checked), and an untyped one drops an inherited
    /// same-named caller constraint, as the positional light bind does.
    // Cost: O(1).
    pub(super) fn light_named_copy_unmark(&mut self, cf: &CompiledFunction, i: usize) {
        let pd = &cf.param_defs[i];
        let name_sym = match cf.param_name_syms.get(i) {
            Some(&sym) => sym,
            None => Symbol::intern(&pd.name),
        };
        self.lexicals.unmark_readonly_sym(name_sym);
        let constraint = self.param_container_type(pd);
        if constraint.is_some()
            || crate::runtime::runtime_var_meta::env_type_constraint_seen_for(name_sym)
        {
            self.bind_param_type_constraint_sym(&pd.name, name_sym, constraint.as_deref());
        }
    }
}
