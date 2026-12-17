//! The RakuAST object model (ADR-21905 D5): the parts of RakuAST only the
//! runtime uses (the `EVAL` of a user-built tree, the declarations ahead of
//! it, the queries the method tables answer). It stays in `mutsu` when the
//! frontend moves to the syntax crate.
pub(crate) mod declared_ahead;
pub(crate) mod declared_ahead_vars;
pub(crate) mod construct;

use crate::value::HostValueExt;

static HOOKS: crate::rakuast::model_hooks::ModelHooks = crate::rakuast::model_hooks::ModelHooks {
    declared_type: |node| declared_ahead::declared_type(node).map(crate::ast::HostValue::new),
    unit_var_rewrite: declared_ahead_vars::rewrite,
    view_value_literal: literal_view::view_literal,
    literal_carried: literal_view::literal_carried,
    minted_stand_in: |node| minted::minted_stand_in(node).map(crate::ast::HostValue::new),
    note_begin_left: begin_left::record,
    host_regex_tree: |host| host.value().regex_source_tree_arc(),
    with_host_regex_tree: |host, tree| {
        crate::ast::Literal::from(host.value().with_regex_source_tree(tree))
    },
};

/// Install the object model's answers to the frontend's questions.
// Cost: O(1).
pub(crate) fn install() {
    crate::rakuast::model_hooks::install(&HOOKS);
}
pub(crate) mod doc_block_queries;
pub(crate) mod operator_props;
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
pub(crate) mod regex_interpolation_origins;
pub(crate) mod sink_call;
pub(crate) mod type_queries;
pub(crate) mod var_queries;
pub(crate) mod pragma_statics;
pub(crate) mod object_literal;
pub(crate) mod begin_left;
pub(crate) mod minted;
pub(crate) mod literal_view;
