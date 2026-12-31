//! Sub/method parameter parsing: facade re-exporting themed submodules.
//!
//! Split from the original monolithic `sub_param.rs` (1915 lines, over the
//! 500-line limit). Each submodule owns a cohesive group of free functions;
//! this facade preserves every function's original visibility through explicit
//! named re-exports so external callers keep working unchanged.
//!
//! Submodules:
//! - `helpers` (85 lines): `make_param` and small parsing helpers
//! - `type_constraint` (193 lines): type constraint and smiley parsing
//! - `where_constraint` (238 lines): where-clause and placeholder validation
//! - `param_inner` (563 lines): `parse_single_param` and its inner helper
//! - `method_decl` (170 lines): method/submethod declaration parsing
//!
//! `param_inner` exceeds 500 lines because `parse_single_param_inner` is a
//! single indivisible function; it cannot be split at a function boundary.

mod helpers;
mod method_decl;
mod obsolete_marker;
mod param_inner;
mod two_types;
mod type_arguments;
mod type_constraint;
pub(in crate::parser) mod where_constraint;

// --- Re-exports preserving original visibilities ---

pub(in crate::parser::stmt) use obsolete_marker::refuse_marked_sigil;
// make_param is pub(crate): used from crate::parser::primary::misc::lambda
pub use helpers::{
    after_bare_plus, array_or_hash_slurpy, constant_literal, fold_parenthesised_pointy_params,
    in_param_default, literal_param_tail, literal_param_type, make_param,
    parse_literal_param_value, parse_param_default_expr,
};

// These were pub(super) in the original file (visible within `stmt`).
pub use helpers::forget_anonymous_param_state;
pub(super) use helpers::{is_anonymous_sigil_param, starts_with_sigil_param};
pub(super) use method_decl::{
    expr_position_method_decl, mark_params_as_invocant, method_decl, method_decl_body,
    method_decl_body_my, submethod_decl, takes_postfix,
};
pub(super) use param_inner::parse_single_param;
pub(in crate::parser) use param_inner::refuse_native_hash_param;
pub(super) use param_inner::reserved_shape;
pub use param_inner::{param_spans, refuse_non_scalar_rw, reject_shape_in_parens};
pub(in crate::parser::stmt) use type_arguments::refuse_type;
pub(in crate::parser) use type_constraint::check_invalid_type_smiley;
pub(in crate::parser) use type_constraint::drop_empty_type_arguments;
pub(super) use type_constraint::smiley_after_type_arguments;
pub(super) use type_constraint::{
    parse_implicit_invocant_marker, parse_of_type_constraint_chain, parse_type_constraint_expr,
    strip_type_capture,
};
pub(super) use where_constraint::parse_optional_where;
pub(super) use where_constraint::{
    reject_numeric_param, reject_placeholder_or_twigil_param, reserved_twigil,
};

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    helpers::suspend_unit_state(unit);
}
