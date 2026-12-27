//! Postfix expression parsing: facade re-exporting themed submodules.
//!
//! The original monolithic `postfix.rs` has been split into:
//! - `helpers`:    Small utility functions (negative literal detection, angle key chars, etc.)
//! - `adverb`:     Subscript adverb parsing (`:exists`, `:delete`, `:k`, `:kv`, etc.)
//! - `call_method`: Method call helpers (bracket indices, quoted method names, postfix operators)
//! - `dot_assign`: `.=` mutating method call parsing
//! - `named_adverb`: Subscript adverbs with a non-built-in name (`@a[0]:foo`)
//! - `loop_`:      Main postfix/prefix expression loops (`prefix_expr`, `postfix_expr`, etc.)

mod adverb;
mod call_method;
mod dot_assign;
mod helpers;
mod loop_;

// Re-exports preserving original visibility
pub(in crate::parser::expr) use helpers::colonpair_adverb_follows;
pub(in crate::parser::expr) use loop_::{postfix_expr_tight_pub, prefix_expr};

pub use call_method::{ParsedBracketIndex, parse_bracket_indices_inner};
pub use call_method::{
    QuotedMethodName, parse_called_quoted_method_name, quoted_method_call_follows,
    quoted_method_needs_arguments,
};
pub use dot_assign::{
    atomic_elem_update, is_atomic_elem_target, parse_dot_assign, parse_trailing_call_adverbs,
};
pub(in crate::parser) use helpers::arrow_postfix_error;
pub(in crate::parser) use helpers::is_angle_subscript_key_char;
pub(in crate::parser) use helpers::is_conservative_angle_key_char;
pub(in crate::parser) use helpers::is_subscript_expr;
pub(in crate::parser) use helpers::reject_modified_non_identifier;
pub(in crate::parser) use loop_::parse_superscript_exp;
pub use loop_::without_pending_prefix;
pub(in crate::parser) use loop_::{brace_newline_state, consumed_span};
pub(in crate::parser) use loop_::{postfix_expr_continue, postfix_expr_continue_from};

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    loop_::suspend_unit_state(unit);
}
