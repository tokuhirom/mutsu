//! The RakuAST object model (ADR-21905 D5): the parts of RakuAST only the
//! runtime uses (the `EVAL` of a user-built tree, the declarations ahead of
//! it, the queries the method tables answer). It stays in `mutsu` when the
//! frontend moves to the syntax crate.
pub mod construct;
pub mod declared_ahead;
pub mod declared_ahead_vars;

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
pub fn install() {
    crate::rakuast::model_hooks::install(&HOOKS);
}
pub mod action_events;
pub mod apply_queries;
pub mod attr_bind;
pub mod begin_left;
pub mod doc_block_queries;
pub mod eval_docs;
pub mod fresh_copy;
pub mod literal_queries;
pub mod literal_view;
pub mod literalize;
pub mod minted;
pub mod object_literal;
pub mod operator_props;
pub mod operator_purity;
pub mod origin_range;
pub mod package_children;
pub mod parameter_queries;
pub mod pragma_statics;
pub mod sink_call;
pub mod statement_insert;
pub mod type_queries;
pub mod var_queries;

#[cfg(test)]
#[path = "frontend_tests.rs"]
mod frontend_tests;
