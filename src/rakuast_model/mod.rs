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
pub(crate) mod doc_block;
pub(crate) mod doc_block_queries;
pub(crate) mod name_queries;
pub(crate) mod operator_props;
pub(crate) mod routine_stub;
pub(crate) mod statement_insert;
pub(crate) mod action_events;
pub(crate) mod apply_queries;
pub(crate) mod attr_bind;
pub(crate) mod eval_docs;
pub(crate) mod fresh_copy;
pub(crate) mod literal_queries;
pub(crate) mod literalize;
pub(crate) mod node_origin_debug;
pub(crate) mod operator_purity;
pub(crate) mod origin_range;
pub(crate) mod package_children;
pub(crate) mod parameter_queries;
pub(crate) mod pod_entities;
pub(crate) mod pod_nested;
pub(crate) mod pod_table;
pub(crate) mod regex_interpolation_origins;
pub(crate) mod sink_call;
pub(crate) mod type_queries;
pub(crate) mod var_queries;
pub(crate) mod visit_order;
