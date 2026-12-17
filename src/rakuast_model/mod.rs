//! The RakuAST object model (ADR-21905 D5): the parts of RakuAST only the
//! runtime uses (the `EVAL` of a user-built tree, the declarations ahead of
//! it, the queries the method tables answer). It stays in `mutsu` when the
//! frontend moves to the syntax crate.
pub(crate) mod declared_ahead;
pub(crate) mod declared_ahead_vars;

use crate::value::HostValueExt;

static HOOKS: crate::rakuast::model_hooks::ModelHooks = crate::rakuast::model_hooks::ModelHooks {
    declared_type: |node| declared_ahead::declared_type(node).map(crate::ast::HostValue::new),
    unit_var_rewrite: declared_ahead_vars::rewrite,
};

/// Install the object model's answers to the frontend's questions.
// Cost: O(1).
pub(crate) fn install() {
    crate::rakuast::model_hooks::install(&HOOKS);
}
