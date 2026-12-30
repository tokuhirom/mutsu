use super::super::expr::expression;
use super::super::helpers::{parse_trait_angle_arg, ws, ws1};
use super::super::parse_result::{PError, PResult, parse_char, take_while1};
use crate::token_kind::{TokenKind, lookup_unicode_char_by_name};

use crate::ast::{Expr, ParamDef, Stmt};
use crate::symbol::Symbol;

use super::{block_inner, ident, keyword, parse_raku_ident, routine_block};

mod also_traits;
mod bodiless;
mod colonpair_value;
mod export_trait;
mod immediate_call;
mod install_order;
mod op_name;
mod outer_slurpy;
mod param_list;
pub(in crate::parser) mod param_validate;
mod prec_traits;
mod return_type;
mod routine_spans;
pub(in crate::parser) mod signature_place;
mod sub_decl;
mod sub_name;
mod trait_target_value;
mod trait_type;
mod traits;

// --- Re-exports preserving each function's original visibility. ---

pub(in crate::parser) use bodiless::{is_declarator_of, require_routine_block, unit_scoped_sub};
pub use export_trait::parse_export_trait_tags;
pub use install_order::{is_operator_routine_name, note_proto_installed};

// Signature/parameter validation (param_validate.rs).
pub use outer_slurpy::enter_routine_body;
pub use param_validate::{
    is_builtin_param_trait, placeholder_overrides_pointy_error,
    placeholder_overrides_signature_error, placeholder_signature_exception,
};
pub(super) use param_validate::{
    literal_value_from_expr, param_trait_argument, refuse_broken_argument, typed_slurpy_error,
    validate_param_trait_pub,
};
pub use param_validate::{validate_pointy_params, validate_signature_params};
pub use routine_spans::{
    mark_only, name_as_written, note_written_name, note_written_spans, package_spans, routine_spans,
};
pub use sub_name::unescape_operator_symbol;

// Sub name / operator name parsing (sub_name.rs, op_name.rs).
pub(in crate::parser) use colonpair_value::awaited_value_error;
pub use colonpair_value::{
    DEFERRED_NAME_MARK, declared_paren_name, parse_colonpair_paren_value, resolve_deferred_name,
};
pub(in crate::parser) use op_name::interpolated_bracket_error;
pub use op_name::parse_bracket_op_name;
pub(in crate::parser) use sub_name::after_leading_name_colons;
pub(super) use sub_name::{
    null_operator_group_error, parse_method_sub_name, parse_sub_name, parse_sub_name_inner,
};
pub use sub_name::{refuse_special_form, validate_categorical_parts};

// Sub declaration parsing (sub_decl.rs).
pub(super) use sub_decl::{
    anon_multi_check, declared_or_known_name, parse_indirect_decl_name, refuse_unknown_name,
    register_parse_affecting_traits, sub_decl, sub_decl_body, sub_decl_with_semicolon_mode,
    top_level_main_semicolon_decl,
};

pub(in crate::parser) use prec_traits::refuse_on_non_operator;
pub use sub_decl::{INDIRECT_DECL_NAME, op_prec_trait};

// Trait parsing (traits.rs, also_traits.rs).
pub use also_traits::{anon_routine_with_also, hoist_nested_also};
pub use traits::{SubTraits, does_clause, will_trait};
pub(super) use traits::{experimental_cached_error, parse_sub_traits, parse_sub_traits_upto};
pub use traits::{
    invocant_not_allowed_at, invocant_not_allowed_error, reject_attr_params_in_sub,
    reject_invocant_in_sub,
};

// Parameter list parsing (param_list.rs, return_type.rs).
pub(in crate::parser) use param_list::after_param_comma;
pub(super) use param_list::parse_param_list;
pub(in crate::parser) use param_list::redeclared_variable;
pub(super) use param_list::{
    any_callable_param, any_sigilless, has_type_capture, register_body_type_captures,
    register_callable_param_terms, register_sigilless_terms,
};
pub use param_list::{check_duplicate_params, invalid_param_smiley_error};
pub(super) use return_type::{
    parse_param_list_with_return, parse_return_type_annotation, skip_return_type_annotation,
};
pub(in crate::parser) use return_type::{parse_routine_params, signature_mistake};

// --- Re-exports forwarded from the sibling `sub_param` module. ---

pub(super) use super::sub_param::{
    expr_position_method_decl, method_decl, method_decl_body, method_decl_body_my, submethod_decl,
    takes_postfix,
};
pub(super) use super::sub_param::{
    is_anonymous_sigil_param, mark_params_as_invocant, parse_implicit_invocant_marker,
    starts_with_sigil_param,
};
pub(super) use super::sub_param::{parse_single_param, parse_type_constraint_expr};

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    outer_slurpy::suspend_unit_state(unit);
}
