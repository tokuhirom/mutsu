//! Class / role / grammar / module / package declaration parsers.
//!
//! This module is a facade: the parsing logic is split across themed
//! submodules and re-exported here, preserving each function's original
//! visibility so external callers (`class::class_decl`, etc.) keep working.

mod attr_checks;
mod class_decl;
mod duplicate_names;
mod export_scan;
mod grammar_module;
mod is_clause;
mod package_block;
mod package_decl;
mod package_syntax;
mod package_traits;
mod package_unit_meta;
mod proto_decl;
mod repr_argument;
pub(in crate::parser) mod role_decl;
pub mod rule_ws;
mod rule_ws_quantified;
pub mod token_body;
pub mod token_heredoc;
mod unit_scope;

// Shared attribute / body validation helpers used across submodules.
pub use attr_checks::{
    AlsoParent, nested_type_names, null_regex_error, push_also_is_parent,
    reject_compound_type_defaults, reject_no_self_in_attr_where, reject_no_self_in_subs,
    reject_no_twigil_attr_at_body_level, role_parent_clauses, stmt_also_is, stmt_also_is_trait,
    stmt_also_parent, stmt_is_also_is_hidden, stmt_is_also_is_rw, take_package_also,
    written_also_traits,
};

pub(in crate::parser) use duplicate_names::check_role_metamethods;
pub use duplicate_names::{BodySource, reject_duplicate_attributes, reject_duplicate_methods};

// Shared token / braced-body helpers used across submodules.
pub use rule_ws::inject_implicit_rule_ws;
pub use token_body::{
    consume_raw_braced_body, inject_separator_ws, names_sym, normalize_token_pattern,
    parse_raw_braced_regex_body, parse_token_like_name, quoted_sym_adverb, sym_adverb_inner,
};

// Shared declarator helpers used across submodules.
pub use class_decl::{
    circumfix_argument, note_is, note_parent, parse_bracket_arg_exprs, parse_declarator_traits,
    parse_optional_bracket_suffix, reject_trailing_postfix, trait_argument,
};
pub use export_scan::{extract_exported_subs, find_export_name_clash};
pub use package_decl::{check_pseudo_package_in_decl, export_name_clash_error};
pub(in crate::parser) use repr_argument::repr_name;

// Public entry points — preserve each function's original visibility.
pub use class_decl::declare_term_decl;
pub(super) use class_decl::{also_trait_stmt, apply_supersede, class_decl_body};
pub use class_decl::{anon_class_decl, augment_class_decl, class_decl, declare_decl, native_decl};
pub(in crate::parser) use grammar_module::module_decl;
pub(super) use grammar_module::{
    does_decl, grammar_decl, grammar_decl_my, token_decl, token_decl_scoped, token_stmt,
    trusts_decl,
};
pub(in crate::parser) use package_decl::package_decl;
pub(super) use package_decl::{module_stmt, package_decl_my, package_stmt, unit_module_stmt};
pub(super) use package_syntax::{refuse_pseudo_package, require_block};
pub(super) use proto_decl::{
    proto_decl, proto_decl_scoped, proto_method_after_keyword, proto_sub_after_keyword,
};
pub(super) use role_decl::role_decl;
pub use role_decl::{parse_optional_role_type_params, role_decl_term, role_type_param_names};
pub(super) use unit_scope::{unit_sub_too_late, unit_takes_block};
