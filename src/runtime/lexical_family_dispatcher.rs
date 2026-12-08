//! A family dispatcher a lexical import bound is its captured candidates
//! alone (#19950): a by-name call must not trade them for the family the
//! name reaches from the caller (#20433).

use super::*;

impl Interpreter {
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
