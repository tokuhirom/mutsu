//! The value model, the cycle collector, environments and the bytecode data of
//! mutsu (ADR-22524): what the compiler emits and the evaluator runs on.
//!
//! This crate is an implementation detail of the `mutsu` library, published
//! only because `mutsu` depends on it. Its API has no stability guarantee and
//! changes without notice; depend on `mutsu` instead.

// Their documentation links to the private helpers it explains.
#![allow(rustdoc::private_intra_doc_links)]

pub use mutsu_syntax::anon_names;
use mutsu_syntax::ast;
pub(crate) use mutsu_syntax::ast_visit;
pub(crate) use mutsu_syntax::builtin_enum_consts;
use mutsu_syntax::builtin_types;
use mutsu_syntax::char_escape;
use mutsu_syntax::compile_session;
pub(crate) use mutsu_syntax::decl_doc;
pub(crate) use mutsu_syntax::env_key_names;
pub(crate) use mutsu_syntax::grapheme_break;
pub(crate) use mutsu_syntax::grapheme_index;
pub(crate) use mutsu_syntax::grow_and_reenter;
pub(crate) use mutsu_syntax::known_types;
use mutsu_syntax::lvalue_call;
pub(crate) use mutsu_syntax::meta_ns;
pub(crate) use mutsu_syntax::native_stack;
pub(crate) use mutsu_syntax::native_types;
pub(crate) use mutsu_syntax::op_names;
use mutsu_syntax::op_prec;
pub(crate) use mutsu_syntax::packed_strs;
use mutsu_syntax::parse_hooks;
use mutsu_syntax::parser;
pub(crate) use mutsu_syntax::predicate_shape;
pub(crate) use mutsu_syntax::qualified;
pub(crate) use mutsu_syntax::raku_text;
use mutsu_syntax::rakuast;
pub(crate) use mutsu_syntax::regex_atom_extent;
pub(crate) use mutsu_syntax::regex_code_nested;
pub(crate) use mutsu_syntax::regex_named_lookup;
pub(crate) use mutsu_syntax::regex_qq_atoms;
pub(crate) use mutsu_syntax::regex_source_scan;
pub(crate) use mutsu_syntax::regex_tree;
use mutsu_syntax::scope;
pub(crate) use mutsu_syntax::slang_link;
pub(crate) use mutsu_syntax::source_comments;
use mutsu_syntax::str_scan;
pub use mutsu_syntax::symbol;
pub(crate) use mutsu_syntax::symbol_serde;
pub(crate) use mutsu_syntax::term_names;
use mutsu_syntax::token_kind;
#[cfg(not(target_arch = "wasm32"))]
use mutsu_syntax::trace;
pub(crate) use mutsu_syntax::type_smiley;
use mutsu_syntax::ucd;
pub(crate) use mutsu_syntax::unit_source_file;
pub(crate) use mutsu_syntax::unit_source_text;
pub(crate) use mutsu_syntax::with_desugar;
pub(crate) use mutsu_syntax::word_wrap;
pub use mutsu_syntax::{sym, sym_in};
#[doc(hidden)]
pub mod alloc_stats;
mod ascii_scan;
#[doc(hidden)]
pub mod binding_desc;
#[doc(hidden)]
pub mod block_operator_set_id;
#[doc(hidden)]
pub mod builtin_enum_values;
#[doc(hidden)]
pub mod builtins;
#[doc(hidden)]
pub mod closure_entry_params;
#[doc(hidden)]
pub mod compile_hooks;
#[doc(hidden)]
pub mod compile_shared;
#[doc(hidden)]
pub mod compiled_lazy;
#[doc(hidden)]
pub mod compiled_operator;
#[doc(hidden)]
pub mod const_pool_stats;
#[doc(hidden)]
/// The Raku sources compiled into mutsu: the core library and the deparser.
pub mod core_library;
pub mod env;
#[doc(hidden)]
pub mod env_capture_view;
#[doc(hidden)]
pub mod env_dyn_base;
#[doc(hidden)]
pub mod env_tier;
#[doc(hidden)]
pub mod exit_handover;
#[doc(hidden)]
pub mod gc;
#[doc(hidden)]
pub mod jit_flag;
#[doc(hidden)]
pub mod lex_scope;
#[doc(hidden)]
pub mod lexical_import_marks;
#[doc(hidden)]
mod light_closure_loops;
mod light_closure_methods;
pub mod light_closure_shape;
pub mod light_closure_topic;
mod light_list_items;
#[doc(hidden)]
pub mod local_read_names;
#[doc(hidden)]
pub mod long_run;
#[doc(hidden)]
pub mod loop_depth;
#[doc(hidden)]
pub mod map_grep_plan_data;
#[doc(hidden)]
pub mod method_signature_shared;
#[doc(hidden)]
pub mod native_values;
#[doc(hidden)]
pub mod nqp_istype_site;
#[doc(hidden)]
pub mod nqp_op_ids;
#[doc(hidden)]
pub mod nqp_pure;
#[doc(hidden)]
pub mod op_frame_class;
#[doc(hidden)]
pub mod op_scan_index;
#[doc(hidden)]
pub mod op_scan_routine_state;
#[doc(hidden)]
pub mod opcode;
#[doc(hidden)]
pub mod opcode_native_int_step;
#[doc(hidden)]
pub mod opcode_param_fills;
#[doc(hidden)]
pub mod opcode_sites;
#[doc(hidden)]
pub mod operand_path;
#[doc(hidden)]
pub mod param_bind_shape;
mod param_capture_shape;
#[doc(hidden)]
pub mod param_code;
pub mod param_fill_shape;
pub mod param_parts_shape;
pub mod param_slurpy_shape;
#[doc(hidden)]
pub mod poll_state;
#[doc(hidden)]
pub mod precomp_codec;
#[doc(hidden)]
pub mod profile;
#[doc(hidden)]
pub mod rakuast_model;
#[doc(hidden)]
pub mod rakudo_data;
#[doc(hidden)]
pub mod regex_diagnostics;
#[doc(hidden)]
pub mod regex_sym;
pub mod regex_syntax;
#[doc(hidden)]
pub mod routine_frame;
#[doc(hidden)]
pub mod routine_scans;
#[doc(hidden)]
pub mod scheduler_host;
pub mod sigilless_alias_index;
#[doc(hidden)]
pub mod spec_gate;
#[doc(hidden)]
pub mod static_code_info;
#[doc(hidden)]
pub mod static_str;
#[doc(hidden)]
pub mod stats_gate;
#[doc(hidden)]
pub mod supply_serialize;
#[doc(hidden)]
pub mod syntax_host;
#[doc(hidden)]
pub mod thread_compat;
#[doc(hidden)]
pub mod trir_ir;
#[doc(hidden)]
pub mod unit_diagnostics;
#[doc(hidden)]
pub mod value;
/// Cooperative scheduler standing in for OS threads in the browser.
#[cfg(target_arch = "wasm32")]
#[doc(hidden)]
pub mod wasm_sched;

pub use value::{HashKey, RuntimeError, RuntimeErrorCode, Value};
