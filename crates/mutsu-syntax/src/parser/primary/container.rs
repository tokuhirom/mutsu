//! Container expression parsing: facade re-exporting themed submodules.
//!
//! Split from the original monolithic `container.rs` (1887 lines). Each submodule
//! owns a cohesive group of free functions; this facade preserves every function's
//! original visibility through explicit re-exports so external callers
//! (`container::<name>`) keep working unchanged. `primary/mod.rs` is untouched.
//!
//! - allomorph.rs (279)  - allomorphic value construction from angle-word strings
//! - angle_words.rs (357) - angle/french/double-angle quote-word list parsing
//! - array.rs (215)      - array composer `[...]`, `%(...)`, error helpers
//! - meta_ops.rs (354)   - zip/meta-op normalization helpers for paren lists
//! - paren.rs (498)      - core parenthesized expression / list parsing
//! - sigil_context.rs (179) - itemized/context forms: `$()`, `@()`, `%()`, `$[]`, `${}`

mod allomorph;
mod angle_words;
mod array;
mod meta_ops;
mod paren;
mod semilist_pragma;
mod sigil_context;

// pub(super) re-exports — visible within crate::parser::primary and its submodules
pub use angle_words::{angle_words_subscript_items, spelled_subscript_index_expr};
pub use angle_words::{
    colonpair_word, find_quote_word_close, starts_colonpair_word, starts_radix_word,
    unclosed_word_quote, word_list_end,
};
// `angle_list` is `pub(crate)` (not `pub(super)`) because declarator
// trait-argument sugar (`is TraitName<a b>`, in `parser::stmt::decl`) reuses
// it to parse the `<...>` word-list argument.
pub use angle_words::{angle_list, angle_words_expr};
pub(super) use angle_words::{
    angle_term, double_angle_list, double_angle_term, find_nested_angle_close_pub,
    french_quote_list, french_quote_term,
};
pub(super) use array::percent_hash_literal;
pub use array::{fail_goal_error, fail_goal_error_at};
// `is foo[1,2,3]` variable-trait argument sugar parses its bracket as an array
// literal, from `parser::stmt::decl::my_decl`.
pub(in crate::parser) use array::array_literal;
// `paren_expr` is `pub(crate)` (not `pub(super)`) because the `enum` declarator
// parses its `(...)` body with the very same parenthesized-term rule rakudo
// uses (`parser::stmt::decl::enum_decl`), which is what makes `;` a variant
// separator there.
pub(in crate::parser) use paren::finalize_paren_sections;
pub use paren::paren_expr;
pub(in crate::parser) use paren::{
    adverb_not_allowed_error, colonpair_run_item, looks_like_colonpair_start, refuse_adverb_of_term,
};
pub use sigil_context::{context_statements, context_statements_expr};
pub(super) use sigil_context::{
    hash_context_paren_expr, item_of_the_match, item_parens, itemized_brace_expr,
    itemized_bracket_expr, itemized_paren_expr, list_context_paren_expr, stacked_contextualizer,
};

// pub re-exports — visible throughout the crate
pub use crate::rakuast::list_infix::lift_list_infix_in_arg_list;
pub use allomorph::{angle_word_is_numeric_literal, angle_word_literal};
pub use meta_ops::try_parse_sequence_arg_list;
pub(in crate::parser) use meta_ops::{Operands, sequence_from_first_seed, try_parse_sequence_list};
// A colonpair's parenthesized value takes a statement modifier just as a plain
// parenthesized group does (`:t( $x.uc given $x )`), so the colonpair parser in
// `parser::primary::misc` needs the same helper `paren` uses.
pub use meta_ops::try_inline_modifier;
