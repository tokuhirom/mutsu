//! The Raku parser of mutsu: source text to a RakuAST tree (ADR-21905).
//!
//! The supported entry points are [`parse`], which reads source into the
//! RakuAST tree Rakudo's `Str.AST` builds without running any of it, [`walk`]
//! over its nodes, and [`Parsed::to_json`] (the shape is on [`json_dump`]).
//! See [`api`] for how to call them safely. The API is unstable and changes
//! without deprecation.
//!
//! The other modules are `pub` only for the `mutsu` interpreter, which builds
//! on this crate and installs its runtime services through the hook tables in
//! `parse_hooks`, `rakuast::item` and `ast::host_factory`. They are hidden from
//! the documentation and change without notice.

// Their documentation links to the private helpers it explains.
#![allow(rustdoc::private_intra_doc_links)]

#[doc(hidden)]
pub mod adverb_name;
#[doc(hidden)]
pub mod alias_key_log;
#[doc(hidden)]
pub mod anon_names;
pub mod api;
#[doc(hidden)]
pub mod ast;
#[doc(hidden)]
pub mod ast_visit;
#[doc(hidden)]
pub mod builtin_enum_consts;
#[doc(hidden)]
pub mod builtin_functions;
#[doc(hidden)]
pub mod builtin_types;
#[doc(hidden)]
pub mod bundle_paths;
#[doc(hidden)]
pub mod c_types;
#[doc(hidden)]
pub mod cache_files;
#[doc(hidden)]
pub mod chain_compare;
#[doc(hidden)]
pub mod char_escape;
#[doc(hidden)]
pub mod codepoint;
#[doc(hidden)]
pub mod compile_session;
#[doc(hidden)]
pub mod compile_time_loader;
#[doc(hidden)]
pub mod core_infix_names;
pub mod core_routine_names;
#[doc(hidden)]
pub mod core_type_names;
#[doc(hidden)]
pub mod decl_doc;
#[doc(hidden)]
pub mod env_key_names;
#[doc(hidden)]
pub mod grapheme_break;
#[doc(hidden)]
pub mod grapheme_break_data;
#[doc(hidden)]
pub mod grapheme_index;
#[doc(hidden)]
pub mod installed_repo_index;
#[doc(hidden)]
pub mod known_compound_types;
#[doc(hidden)]
pub mod known_types;
#[doc(hidden)]
pub mod lvalue_call;
#[doc(hidden)]
pub mod meta_ns;
#[doc(hidden)]
pub mod module_display_files;
#[doc(hidden)]
pub mod native_stack;
#[doc(hidden)]
pub mod native_types;
#[doc(hidden)]
pub mod numeral;
mod numeral_plain;
pub mod numeral_text;
#[doc(hidden)]
pub mod op_names;
#[doc(hidden)]
pub mod op_prec;
#[doc(hidden)]
pub mod packed_strs;
#[doc(hidden)]
pub mod param_destructure;
#[doc(hidden)]
pub mod parse_dispatch;
#[doc(hidden)]
pub mod parse_hooks;
#[doc(hidden)]
pub mod parser;
#[doc(hidden)]
pub mod placeholder_order;
#[doc(hidden)]
pub mod predicate_shape;
#[doc(hidden)]
pub mod qualified;
#[doc(hidden)]
pub mod raku_text;
#[doc(hidden)]
pub mod rakuast;
#[doc(hidden)]
pub mod rational_float;
#[doc(hidden)]
pub mod regex_atom_extent;
#[doc(hidden)]
pub mod regex_code_nested;
pub mod regex_comments;
#[doc(hidden)]
pub mod regex_named_lookup;
#[doc(hidden)]
pub mod regex_qq_atoms;
#[doc(hidden)]
pub mod regex_source_scan;
#[doc(hidden)]
pub mod regex_tree;
#[doc(hidden)]
pub mod scan_cache;
#[doc(hidden)]
pub mod scope;
#[doc(hidden)]
pub mod signal_table;
#[doc(hidden)]
pub mod slang_link;
#[doc(hidden)]
pub mod slang_replay;
#[doc(hidden)]
pub mod source_comments;
#[doc(hidden)]
pub mod source_excerpt;
#[doc(hidden)]
pub mod stack_budget;
#[doc(hidden)]
pub mod standalone_host;
#[doc(hidden)]
pub mod static_str_set;
#[doc(hidden)]
pub mod str_scan;
pub mod symbol;
#[doc(hidden)]
pub mod symbol_serde;
#[doc(hidden)]
pub mod symbol_set;
#[doc(hidden)]
pub mod term_names;
#[doc(hidden)]
pub mod text_indent;
#[doc(hidden)]
pub mod token_kind;
#[doc(hidden)]
pub mod trace;
#[doc(hidden)]
pub mod type_captures;
#[doc(hidden)]
pub mod type_id;
#[doc(hidden)]
pub mod type_smiley;
#[doc(hidden)]
pub mod ucd;
#[doc(hidden)]
pub mod unit_source_file;
#[doc(hidden)]
pub mod unit_source_text;
#[doc(hidden)]
pub mod unpack_check;
#[doc(hidden)]
pub mod var_trait_lift;
#[doc(hidden)]
pub mod whatever_curry;
#[doc(hidden)]
pub mod with_desugar;
#[doc(hidden)]
pub mod word_wrap;

pub use api::{Diagnostic, ParseOptions, Parsed, arm_stack_guard, parse, walk};
pub use rakuast::item::{Item, ItemView};
pub use rakuast::json_dump;
pub use rakuast::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
