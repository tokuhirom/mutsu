//! The built-in method table (ADR-11276): one registered row per built-in
//! method, and invocation through that row.
//!
//! # What a row is
//!
//! A [`MethodRow`] is `(owner, name, arity, handler)`. `owner` is the type
//! Rakudo declares the method on (`elems` is `List`'s, so an `Array` finds it
//! one MRO level up), and `handler` is the method's implementation. The row is
//! the definition: a method in this table has no second copy in a dispatch
//! cascade. A cascade arm that still has to answer the same method for
//! receivers the table does not cover (a `Seq`, a `Buf`, an instance) calls
//! the same handler, so there is one implementation however the call arrives.
//!
//! # How a call reaches a row
//!
//! `dispatch::try_dispatch_in` (the VM's native entry and
//! `call_method_with_values`), the call-site lane and the cascades' own prologue
//! (`answer`) all go through one guard step. It decodes the receiver as a
//! [`Receiver`]: an instance of a [`DispatchShape`](crate::value::DispatchShape)
//! (a tag probe that refuses everything the receiver-state checks in
//! `vm_native_dispatch::try_native_method_raw` exist for: user instances, mixins,
//! containers, lazy and shaped values), or the type object of a built-in type. It
//! looks `(receiver, method symbol, arity)` up in a map built once per process by
//! walking each shape's MRO (`builtin_types::catalog`) most-derived first; a shape
//! added after the first nine is closed to ancestor rows (see
//! `value::dispatch_shape`). The call's arguments are split into positional and
//! named ones (a string-keyed `Pair` is a named argument, ADR-0021), the row is
//! found by the positional arity, and each argument is admitted by the row's
//! [`RowFlags`]: a plain scalar by default, any plain argument for `ANY_ARGS`.
//! Junctions, Failures, lazy Seqs and the like need probes the table skips. A
//! miss, a name no row binds, an argument not admitted, or a
//! [`Handler::Narrow`] row that does not bind the arguments returns `None`, and
//! the call takes the cascades exactly as before; that fallback is what lets the
//! families migrate one at a time (ADR-11276 §6).
//!
//! # Adding a row
//!
//! Put the handler and its row in the family module of the type Rakudo
//! declares the method on, in the directory of the slice group that owns the
//! type (`scalars`, `collections`, `instances`, ...), and make any cascade arm that
//! answers the same method call the handler. A pair may be added only when no
//! probe the table skips can claim it for a plain receiver of that shape — the
//! probes are listed in `try_native_method_raw`, `native_method_0arg`'s prologue
//! and `dispatch_core`'s prologue. In debug builds every table hit of a pure row
//! is re-answered through the full pure path and the two must agree
//! (`dispatch::debug_assert_matches_full_path`); CI's `debug-tap` job runs that
//! over the whole TAP suite. `rows_are_declared_by_rakudo` checks each row's owner.

pub(crate) mod allomorph;
pub(crate) mod carried_state;
pub(crate) mod collections;
pub(crate) use collections::capture::value_at as capture_value_at;
pub(crate) use collections::positional::list as positional_list;
mod ctors_mop;
pub(crate) use ctors_mop::value_defined;
mod dispatch;
pub(crate) mod distribution_resource;
mod implicit_named;
pub(crate) mod index_arg;
mod instances;
pub(crate) use instances::dateish;
pub(crate) use instances::exception::begin_time_details;
pub(crate) use instances::exception::formatted as exception_formatted_message;
pub(crate) use instances::exception::no_message_text as exception_no_message_text;
pub(crate) use instances::objat::objat_str;
pub(crate) use instances::rakuast_node::child_items as rakuast_child_items;
pub(crate) use instances::temporal_shift::native_count as date_native_count;
pub(crate) mod io_concurrency;
pub(crate) mod lazy_pull;
mod lvalue;
pub(crate) use lvalue::{LvalueCall, has_lvalue_row, invoke_lvalue};
mod lazy_pull_hyper;
mod lazy_pull_truth;
mod lazy_pull_whole;
pub(crate) mod lazy_refusal;
pub(crate) mod lazy_role;
pub(crate) use lazy_refusal::error as lazy_refusal_error;
pub(crate) use lazy_refusal::sorted_range;
pub(crate) use scalars::numify::numeric_range_elems;
pub(crate) mod gist_str;
pub(crate) mod lazy_stream;
pub(crate) mod mutating;
pub(crate) mod native_array_result;
mod owner_pure;
mod packed_row;
mod place;
pub(crate) mod rakuast_reflection;
pub(crate) mod receiver_step;
mod row;
pub(crate) mod scalars;
pub(crate) mod seq_prefix;
pub(crate) mod seq_touch;
pub(crate) mod seq_touch_call;
mod seq_touch_late;
mod table;
mod table_const;
mod unadmitted;

// The family modules keep their historical paths
// (`method_table::str::tclc`), whichever group directory holds them.
pub(crate) use carried_state::owners_of as carried_state_owners_of;
pub(crate) use collections::any_interp::{ANY_VIA_ITERATOR, MAP_NAMED};
pub(crate) use collections::any_views::odd_pairup_error;
pub(crate) use collections::composed_real::is_user_real_instance;
pub(crate) use collections::composed_roles;
pub(crate) use collections::list_transform::flat_defers_long_list;
pub(crate) use collections::pair::{key as pair_key_row, value as pair_value_row};
pub(crate) use collections::positional::is_native_array;
pub(crate) use collections::sampling::callable_count as sampling_callable_count;
pub(crate) use collections::seq::{nil_to_any, nil_to_any_items, stored_element};
pub(crate) use collections::{
    any_enum_views, clone as collection_clone, lazy, list, list_aggregate, positional, quanthash,
    range, render as collection_render, render_names as collection_render_names,
    rotate as collection_rotate, terminals,
};
pub(crate) use ctors_mop::attribute::attribute_package;
pub(crate) use ctors_mop::identity_where;
pub(crate) use instances::archetypes::shared_how as shared_how_archetypes;
pub(crate) use instances::hyper_seq::answers_as_itself as hyper_seq_answers_as_itself;
pub(crate) use instances::hyper_seq::consumed_error as hyper_seq_consumed_error;
pub(crate) use instances::hyper_seq::declares as hyper_seq_declares;
pub(crate) use instances::hyper_seq::invocant as hyper_seq_invocant;
pub(crate) use instances::hyper_seq::owners_of as hyper_seq_owners_of;
#[cfg(test)]
pub(crate) use instances::instant::sample as instances_sample;
pub(crate) use instances::rakuast_accessors;
pub(crate) use instances::{code, exception, exception_control, failure, regex_match, supply};
pub(crate) use io_concurrency::encoding::{
    DECODER_OWNERS as ENCODING_DECODER_OWNERS, names as encoding_names,
};
pub(crate) use io_concurrency::handle_names;
pub(crate) use io_concurrency::io_path_lexical::basename as io_path_basename;
pub(crate) use io_concurrency::io_path_parts::pairs as io_path_parts_pairs;
pub(crate) use io_concurrency::io_special::raku_row as io_special_raku;
pub(crate) use io_concurrency::promise_channel;
pub(crate) use io_concurrency::promise_channel::{
    CHANNEL_LIST_COERCIONS, receiver_of as promise_channel_receiver_of,
};
pub(crate) use io_concurrency::supplier_scheduler;
pub(crate) use io_concurrency::systemic::names as systemic_names;
pub(crate) use mutating::autoviv::{
    appends_elements, assign_only_element, containerless_type_object, vivifies_as_hash,
    vivifies_undefined_receiver,
};
pub(crate) use mutating::subscript_bind::{bind_key_in, binds_argument_source};
pub(crate) use mutating::text::writes_receiver_value;
pub(crate) use scalars::{
    blob, coerce, complex_math, numeric_base, numeric_coerce, numify, real, real_misc, str,
    str_numeric, str_search, truth,
};
pub(crate) use table::mixin_role_owners_of;

pub(crate) use collections::accepts::pair_matcher_hint;
pub(crate) use collections::accepts_open::accepts_by_smartmatch;
pub(crate) use collections::map::hash_element_pairs;
pub(crate) use ctors_mop::{ENUM_HOW_OWNERS, MOP_OWNERS, is_constructor_name, mop_declares};
#[cfg(test)]
pub(crate) use dispatch::try_dispatch;
pub(crate) use dispatch::{
    admits, answer, answer_as, answer_shapeless, cool_text_for_shapeless, invoke, invoke_base,
    invoke_frame, invoke_in, invoke_mixin_self, invoke_mro, invoke_mro_late, invoke_mro_late_syms,
    invoke_mro_syms, invoke_mut, invoke_on_inert_scalar, invoke_owner, invoke_owner_raw,
    invoke_pure_half, reads_receiver_text, shapeless_row, try_dispatch_in,
};
pub(crate) use implicit_named::{
    strip_nameds_undeclared_by, strip_undeclared_nameds, strip_undeclared_nameds_sym,
};
pub(crate) use mutating::owners_of as mut_owners_of;
pub(crate) use mutating::type_object_owners as mut_type_object_owners;
pub(crate) use owner_pure::invoke_owner_pure;
pub(crate) use packed_row::{PackedRow, name_fact};
pub(crate) use place::ReceiverPlace;
pub(crate) use row::{CallFrameCtx, Handler, InterpFn, MethodRow, Named, NarrowFn, RowFlags};
#[cfg(test)]
use table::all_rows;
use table::names_any_row;
pub(crate) use table::{
    Receiver, RowId, base_row, max_row_arity, names_a_row, owner_binds_named, owner_declares,
    owner_declares_late, owner_declares_sym, owner_has_row, owner_row, owner_row_names,
    owner_rows_at, resolve, row, row_arity_range, seq_consumes, seq_lazy_ok, seq_pulls_one,
    seq_refuses_arity, seq_resolved_owner, shape_has_row, some_row_binds_named, walks_mro_early,
};
pub(crate) use table::{class_method_named, class_method_owner};
pub(crate) use table::{invoke_preemptive_any_row, preemptive_any_row, preemptive_mu_row};
pub(crate) use table::{names_a_frame_row, names_a_mut_row};
pub(crate) use unadmitted::invoke_unadmitted;

/// The owners an instance or the type object of an opaque shape (`DispatchShape::is_opaque`: a
/// lock, a socket, a scheduler, a compilation unit) has its rows under,
/// nearest first; `None` for any other value. The one owner chain the call
/// sites that used to ask a per-class hook now ask, for a call the guard step
/// declined.
// Cost: O(1), a tag probe and one hash lookup.
pub(crate) fn opaque_owners_of(target: &crate::value::Value) -> Option<&'static [&'static str]> {
    target.receiver_shape()?.opaque_owners()
}

/// [`opaque_owners_of`] for an instance of the class named `class`.
// Cost: O(1), one interning and one hash lookup.
pub(crate) fn opaque_class_owners(class: &str) -> Option<&'static [&'static str]> {
    crate::value::DispatchShape::from_instance_class(crate::symbol::Symbol::intern(class))?
        .opaque_owners()
}

#[cfg(test)]
mod tests;
