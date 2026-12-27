//! The built-in instance classes' rows (ADR-11276 §10, slice 3D).
//!
//! Owners: `Date`, `DateTime`, `Instant`, `Duration`, `Match`, `Mu`, `Code`,
//! `Backtrace`, `Exception`, `Failure`, `Signature`, `RakuAST::*`, `Unicode`, `Format`,
//! `Formatter`. A slice adds
//! a family module here and lists it in [`FAMILIES`]; no other file names it.

use super::{Handler, MethodRow, RowFlags};

/// A [`Handler::Narrow`] row of `owner` for `name` with `arity` positional
/// arguments, flagged nothing.
macro_rules! narrow_row {
    ($owner:literal, $name:literal, $arity:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Narrow($handler),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}
use narrow_row;

/// [`narrow_row!`] for a method whose invocant is `:D`: on the type object it
/// is refused with `X::Parameter::InvalidConcreteness`.
macro_rules! definite_row {
    ($owner:literal, $name:literal, $arity:literal, $handler:ident) => {
        MethodRow {
            flags: RowFlags::DEFINITE,
            ..super::narrow_row!($owner, $name, $arity, $handler)
        }
    };
}
use definite_row;

pub(crate) mod archetypes;
pub(crate) mod backtrace;
pub(crate) mod code;
pub(crate) mod code_accepts;
pub(crate) mod code_class;
pub(crate) mod code_methods;
pub(crate) mod code_regex;
mod code_render_rows;
pub(crate) mod collation;
pub(crate) mod compunit;
pub(crate) mod compunit_repo;
pub(crate) mod date;
pub(crate) mod dateish;
pub(crate) mod dateish_io;
pub(crate) mod datetime;
pub(crate) mod depspec;
pub(crate) mod distribution;
pub(crate) mod enumeration;
pub(crate) mod exception;
pub(crate) mod exception_control;
pub(crate) mod failure;
mod format;
pub(crate) mod hyper_seq;
pub(crate) mod instant;
pub(crate) mod iterator;
pub(crate) mod label;
pub(crate) mod objat;
pub(crate) mod parameter;
pub(crate) mod rakuast_accessors;
mod rakuast_apply_queries;
mod rakuast_arg_list_queries;
mod rakuast_block_queries;
mod rakuast_capture_var_queries;
mod rakuast_check_time_routine;
mod rakuast_compile_state;
mod rakuast_declaration_edits;
mod rakuast_declaration_scope;
mod rakuast_diagnostics;
mod rakuast_doc_edit;
mod rakuast_doc_row;
mod rakuast_dump;
mod rakuast_external_value;
pub(crate) mod rakuast_fileline;
mod rakuast_finish;
mod rakuast_literal_queries;
mod rakuast_locate;
mod rakuast_lookup_values;
mod rakuast_multi_candidate;
mod rakuast_name_queries;
pub(crate) mod rakuast_node;
mod rakuast_operand_queries;
mod rakuast_operator_props;
mod rakuast_operator_purity;
mod rakuast_origin_text;
mod rakuast_parameter_queries;
mod rakuast_phases;
mod rakuast_quoted_literal;
mod rakuast_rakudoc;
mod rakuast_replace_child;
mod rakuast_set_operands;
mod rakuast_set_origin;
mod rakuast_thunk;
mod rakuast_type_queries;
mod rakuast_var_queries;
mod rakuast_visit;
mod rakuast_walk;
mod rakuast_why;
pub(crate) mod rakudo_internals;
mod regex_bool;
pub(crate) mod regex_match;
pub(crate) mod routine;
pub(crate) mod runtime_objects;
pub(crate) mod scalar_view;
pub(crate) mod signature;
pub(crate) mod stash;
pub(crate) mod supply;
pub(crate) mod temporal;
pub(crate) mod temporal_class;
pub(crate) mod temporal_edit;
pub(crate) mod temporal_shift;
pub(crate) mod unicode_data;
mod walk_list;
pub(crate) mod wrapper_role;

/// Every family of this group.
pub(super) static FAMILIES: &[&[MethodRow]] = &[
    hyper_seq::HYPER_ROWS,
    hyper_seq::RACE_ROWS,
    walk_list::ROWS,
    runtime_objects::ROWS,
    archetypes::ROWS,
    temporal::DATE_ROWS,
    temporal::DATETIME_ROWS,
    dateish::DATE_ROWS,
    dateish::DATETIME_ROWS,
    dateish_io::ROWS,
    date::ROWS,
    datetime::ROWS,
    instant::INSTANT_ROWS,
    instant::DURATION_ROWS,
    instant::INSTANT_OWN_ROWS,
    instant::DURATION_OWN_ROWS,
    regex_match::ROWS,
    backtrace::ROWS,
    exception::ROWS,
    exception_control::ROWS,
    enumeration::ROWS,
    iterator::ROWS,
    collation::ROWS,
    label::ROWS,
    objat::ROWS,
    rakudo_internals::ROWS,
    code::ROWS,
    code::BLOCK_ROWS,
    code_accepts::ROWS,
    regex_bool::ROWS,
    code_methods::ROWS,
    code_render_rows::ROWS,
    routine::ROWS,
    failure::ROWS,
    signature::ROWS,
    parameter::ROWS,
    scalar_view::ROWS,
    stash::ROWS,
    wrapper_role::ROWS,
    supply::ROWS,
    rakuast_node::ROWS,
    &rakuast_accessors::ROWS,
    rakuast_visit::ROWS,
    rakuast_locate::ROWS,
    rakuast_rakudoc::ROWS,
    rakuast_walk::ROWS,
    rakuast_doc_edit::ROWS,
    rakuast_operand_queries::ROWS,
    rakuast_declaration_scope::ROWS,
    rakuast_operator_props::ROWS,
    rakuast_operator_props::DEFAULT_ROWS,
    rakuast_operator_purity::ROWS,
    rakuast_literal_queries::ROWS,
    rakuast_quoted_literal::ROWS,
    rakuast_doc_row::ROWS,
    rakuast_lookup_values::ROWS,
    rakuast_var_queries::ROWS,
    rakuast_phases::ROWS,
    rakuast_set_operands::ROWS,
    rakuast_replace_child::ROWS,
    rakuast_declaration_edits::ROWS,
    rakuast_set_origin::ROWS,
    rakuast_name_queries::ROWS,
    rakuast_dump::ROWS,
    rakuast_thunk::ROWS,
    rakuast_name_queries::ONE_ARG_ROWS,
    rakuast_name_queries::PART_ROWS,
    rakuast_type_queries::ROWS,
    rakuast_apply_queries::ROWS,
    rakuast_arg_list_queries::ROWS,
    rakuast_block_queries::ROWS,
    rakuast_capture_var_queries::ROWS,
    rakuast_why::ROWS,
    rakuast_finish::ROWS,
    rakuast_diagnostics::ROWS,
    rakuast_compile_state::ROWS,
    rakuast_external_value::ROWS,
    rakuast_parameter_queries::ROWS,
    compunit::ROWS,
    temporal_shift::ROWS,
    temporal_edit::ROWS,
    temporal_class::ROWS,
    unicode_data::ROWS,
    depspec::ROWS,
    compunit_repo::ROWS,
    distribution::ROWS,
    format::FORMAT_ROWS,
    format::FORMATTER_ROWS,
];
