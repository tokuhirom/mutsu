//! The mutsu compiler (ADR-22524): lowers the parser's AST to the bytecode of
//! `mutsu-core`, and hot routines to TRIR chunks. The evaluator that runs the
//! result is the `mutsu` crate; what the compiler needs from it goes through
//! `mutsu_core::compile_hooks`.
//!
//! This crate is an implementation detail of the `mutsu` library, published
//! only because `mutsu` depends on it. Its API has no stability guarantee and
//! changes without notice; depend on `mutsu` instead.

// Their documentation links to the private helpers it explains.
#![allow(rustdoc::private_intra_doc_links)]

use mutsu_core::binding_desc;
use mutsu_core::block_operator_set_id;
use mutsu_core::compile_hooks;
use mutsu_core::compile_shared;
use mutsu_core::compiled_operator;
use mutsu_core::env;
use mutsu_core::gc;
use mutsu_core::jit_flag;
use mutsu_core::lex_scope;
use mutsu_core::lexical_import_marks;
use mutsu_core::method_signature_shared;
use mutsu_core::nqp_istype_site;
use mutsu_core::nqp_op_ids;
use mutsu_core::nqp_pure;
use mutsu_core::opcode;
use mutsu_core::opcode_sites;
use mutsu_core::param_bind_shape;
use mutsu_core::param_code;
use mutsu_core::static_code_info;
use mutsu_core::static_str;
use mutsu_core::trir_ir;
use mutsu_core::value;
use mutsu_syntax::adverb_name;
use mutsu_syntax::ast;
use mutsu_syntax::ast_visit;
use mutsu_syntax::builtin_enum_consts;
use mutsu_syntax::builtin_functions;
use mutsu_syntax::builtin_types;
use mutsu_syntax::chain_compare;
use mutsu_syntax::decl_doc;
use mutsu_syntax::known_types;
use mutsu_syntax::lvalue_call;
use mutsu_syntax::meta_ns;
use mutsu_syntax::native_types;
use mutsu_syntax::param_destructure;
use mutsu_syntax::parse_dispatch;
use mutsu_syntax::parser;
use mutsu_syntax::placeholder_order;
use mutsu_syntax::predicate_shape;
use mutsu_syntax::qualified;
use mutsu_syntax::rakuast;
use mutsu_syntax::regex_qq_atoms;
use mutsu_syntax::regex_source_scan;
use mutsu_syntax::regex_tree;
use mutsu_syntax::str_scan;
use mutsu_syntax::symbol;
use mutsu_syntax::term_names;
use mutsu_syntax::token_kind;
use mutsu_syntax::type_smiley;
use mutsu_syntax::unit_source_file;
use mutsu_syntax::unit_source_text;
use mutsu_syntax::whatever_curry;
use mutsu_syntax::with_desugar;
use mutsu_syntax::{sym, sym_in};

#[doc(hidden)]
pub mod compiler;
#[doc(hidden)]
pub mod coverage_log;
#[doc(hidden)]
pub mod lexical_builtin_op;
#[doc(hidden)]
pub mod outer_frame_vars;
#[doc(hidden)]
pub mod trir_compile;
