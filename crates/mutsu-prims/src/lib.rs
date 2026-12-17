//! The interpreter-free builtins of mutsu (ADR-22566 slice 1): the one home of
//! each arithmetic, string and Unicode primitive (ADR-0117, ADR-0118), the
//! Unicode property tables, the encoding decoders and the Rakudo snapshot
//! tables the method candidates are read from. Nothing here names the
//! `Interpreter`, the runtime or the VM; the `mutsu` crate re-exports each
//! module under `crate::builtins`.
//!
//! This crate is an implementation detail of the `mutsu` library, published
//! only because `mutsu` depends on it. Its API has no stability guarantee and
//! changes without notice; depend on `mutsu` instead.

// Their documentation links to the private helpers it explains.
#![allow(rustdoc::private_intra_doc_links)]

use mutsu_core::value;
use mutsu_syntax::builtin_types;
use mutsu_syntax::codepoint;
use mutsu_syntax::grapheme_break;
use mutsu_syntax::packed_strs;
use mutsu_syntax::sym;
use mutsu_syntax::symbol;
use mutsu_syntax::ucd;

#[doc(hidden)]
pub mod arith;
#[doc(hidden)]
pub mod buf_bits;
#[doc(hidden)]
pub mod builtin_method_sigs;
#[doc(hidden)]
pub mod cclass;
#[doc(hidden)]
pub mod comb;
#[doc(hidden)]
pub mod cross_product;
#[doc(hidden)]
pub mod encoding_label;
#[doc(hidden)]
pub mod grapheme_index;
#[doc(hidden)]
pub mod math_prim;
#[doc(hidden)]
pub mod method_snapshot_index_gen;
#[doc(hidden)]
pub mod mix_weight;
#[doc(hidden)]
pub mod numeric_errors;
#[doc(hidden)]
pub mod parse_base;
#[doc(hidden)]
pub mod primality;
#[doc(hidden)]
pub mod rakudo_candidates;
#[doc(hidden)]
pub mod rakudo_core_sub_names;
#[doc(hidden)]
pub mod range_bounds_int;
#[doc(hidden)]
pub mod rng;
#[doc(hidden)]
pub mod sha1;
#[doc(hidden)]
pub mod str_numeric_errors;
#[doc(hidden)]
pub mod str_prim;
#[doc(hidden)]
pub mod stream_decoder;
#[doc(hidden)]
pub mod string_pos;
#[doc(hidden)]
pub mod substr;
#[doc(hidden)]
pub mod temporal;
#[doc(hidden)]
pub mod transliterate;
#[doc(hidden)]
pub mod unicode;
#[doc(hidden)]
pub mod unicode_blocks;
#[doc(hidden)]
pub mod unicode_prop_class;
#[doc(hidden)]
pub mod unicode_script;
mod unicode_script_data;
// Test-only: the generator and verifier of `unicode_script_data`. The `#[path]`
// form keeps its `expect`/`panic!` scaffolding out of `check-panic-surface`.
#[cfg(test)]
#[path = "unicode_script_gen.rs"]
mod unicode_script_gen;
#[doc(hidden)]
pub mod uniprop;
mod uniprop_tables;
#[doc(hidden)]
pub mod utf8_c8;
