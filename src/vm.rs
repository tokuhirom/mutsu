use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::ast::Stmt;
use crate::env::Env;
use crate::interpreter::Interpreter;
use crate::opcode::{CompiledCode, CompiledFns, CompiledFunction, OpCode, SubscriptKind};
use crate::runtime;
use crate::symbol::Symbol;
use crate::value::{
    ArrayKind, AttrMap, EnumValue, GatherCoroutineState, JunctionKind, LazyList, RuntimeError,
    Value, ValueView,
};
use num_traits::{Signed, Zero};

pub(crate) type MethodResolveEntry = Option<(Symbol, Arc<crate::runtime::MethodDef>)>;

thread_local! {
    /// Set while execution is inside the `Interpreter::run` catch_unwind boundary, so the
    /// custom panic hook can stay quiet for panics that we are about to convert
    /// into a catchable `X::` error (instead of dumping a Rust backtrace).
    static IN_VM_PANIC_BOUNDARY: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

static VM_PANIC_HOOK_INIT: std::sync::Once = std::sync::Once::new();

/// Install (once) a panic hook that suppresses the default backtrace dump for
/// panics caught at the `Interpreter::run` boundary, unless the user opted into details
/// via `RUST_BACKTRACE`/`MUTSU_TRACE`. Panics outside the boundary (genuine
/// internal bugs) still print normally.
fn install_vm_panic_hook() {
    VM_PANIC_HOOK_INIT.call_once(|| {
        let default_hook = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |info| {
            let suppress = IN_VM_PANIC_BOUNDARY.with(|f| f.get());
            let want_details = std::env::var("RUST_BACKTRACE")
                .map(|v| !v.is_empty() && v != "0")
                .unwrap_or(false)
                || std::env::var("MUTSU_TRACE")
                    .map(|v| !v.is_empty())
                    .unwrap_or(false);
            if suppress && !want_details {
                return;
            }
            default_hook(info);
        }));
    });
}

/// Extract a human-readable message from a caught panic payload.
fn panic_payload_message(payload: &(dyn std::any::Any + Send)) -> String {
    if let Some(s) = payload.downcast_ref::<&str>() {
        (*s).to_string()
    } else if let Some(s) = payload.downcast_ref::<String>() {
        s.clone()
    } else {
        "unknown panic".to_string()
    }
}

/// Run a worker-thread body under the same panic->`X::AdHoc` boundary that
/// `run_inner_guarded`/`run_range_guarded` install for the main thread.
///
/// `start{}`/`Promise` bodies execute on a freshly spawned thread via
/// `call_value`, which does NOT route through `run_top` — so the main thread's
/// outer boundary does not cover them. Without this, a Rust panic
/// (overflow/index-OOB/capacity-overflow) raised by user code in a worker
/// terminates only that thread, leaving its `Promise` forever unresolved and
/// hanging the awaiter (or, under `panic=abort`, crashing the whole process).
/// Wrapping the body here converts such a panic into a catchable
/// `RuntimeError` (X::AdHoc) the caller can `break_with`, so `await` rethrows
/// it as a normal `X::Await::Died` instead of hanging.
pub(crate) fn guard_worker_panic<T>(
    body: impl FnOnce() -> Result<T, RuntimeError>,
) -> Result<T, RuntimeError> {
    install_vm_panic_hook();
    // The worker is a distinct thread, so its thread-local starts `false`;
    // setting it suppresses the default backtrace dump for the panic we are
    // about to convert (the panic hook reads the panicking thread's local).
    let prev = IN_VM_PANIC_BOUNDARY.with(|f| f.replace(true));
    let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(body));
    IN_VM_PANIC_BOUNDARY.with(|f| f.set(prev));
    match caught {
        Ok(r) => r,
        Err(payload) => Err(crate::vm::vm_run_loop::vm_panic_error(
            panic_payload_message(payload.as_ref()),
        )),
    }
}

/// Pre-computed fast dispatch entry for compiled methods.
/// Caches all the information needed to skip intermediate dispatch steps
/// (wrap chain check, compiled_code extraction, fast-path eligibility checks).
pub(crate) struct FastMethodCacheEntry {
    owner_class: Symbol,
    method_def: Arc<crate::runtime::MethodDef>,
    compiled_code: Arc<CompiledCode>,
    can_skip_merge: bool,
    positional_count: usize,
    /// The positional parameters a call must supply (no default, not `?`).
    /// A call short of them takes the full path, which raises the arity error.
    required_positional_count: usize,
    has_defaults: bool,
}

/// env-loan (CP-1 1e): call an interpreter carrier/helper that reads
/// `self.env`, lending the Interpreter-owned env for the duration.
///
/// Expands to: swap the real env into the interpreter's loan slot, run
/// `$self.<call>`, swap it back. Unlike a closure-based helper, the
/// call is inlined so it keeps the *partial* `self.interpreter` borrow — args may
/// still borrow other `self` fields (e.g. `self.locals[i]`) exactly as the
/// original `self.<call>` did, so no new borrow conflicts arise.
///
/// Only for **value/Result-returning** helpers: the post-call swap re-borrows
/// `self.interpreter`, so a returned reference into the interpreter cannot escape
/// (those few sites are handled individually). See docs/vm-state-ownership.md.
macro_rules! loan_env {
    ($self:ident, $($call:tt)+) => {{
        // CP-3 collapse: the Interpreter dissolved into the Interpreter, so env is no
        // longer loaned across a Interpreter->interpreter boundary — it is just `self.env`.
        // This macro is now a thin self-call kept so the ~350 call sites need no
        // edit; it will be removed in a later cosmetic pass.
        $self.$($call)+
    }};
}

mod vm_action_plan;
mod vm_amp_var_scope;
mod vm_arith_int_ops;
mod vm_arith_ops;
mod vm_array_grow_lane;
mod vm_array_incdec_lean;
pub(crate) mod vm_array_lazy_tail;
mod vm_atomic_cell_lane;
mod vm_atomic_place_lane;
mod vm_baggy_subclass_delegate;
mod vm_bitwise_ops;
mod vm_call_frame;
pub(crate) use vm_call_frame::{VmCallFrame, VmCallFrameSpill};
pub(crate) use vm_return_check_frame::{
    ReturningRoutine, frame_name, is_own_failed_check, last_line,
};
mod vm_begin_time_error;
pub(crate) use vm_begin_time_error::begin_time_exception;
pub(crate) use vm_hyper_method_ops::{settle_answered_entries, vacant_element};
mod vm_block_operator;
mod vm_call_atomic;
mod vm_call_autothread;
mod vm_call_dispatch;
mod vm_call_dispatcher_builtin;
mod vm_call_eligibility;
mod vm_frame_needs;
pub(crate) mod vm_named_param_keys;
pub(crate) use vm_call_eligibility::LightBindTrust;
pub(crate) use vm_call_eligibility::named_alias_inner;
pub(crate) use vm_call_helpers::CallArgKinds;
mod vm_activation_closure_capture;
mod vm_call_exec_ops;
mod vm_call_fast;
pub(crate) mod vm_call_func_ops;
mod vm_plain_call_front;
pub(crate) use vm_call_func_ops::def_is_otf_compilable_multi_candidate;
mod vm_call_helpers;
mod vm_call_lexical_override;
mod vm_call_light;
mod vm_call_light_cached_return;
mod vm_call_light_raw;
mod vm_call_light_runtime_names;
mod vm_call_light_sigilless;
mod vm_call_site_ops;
mod vm_call_state_seed;
mod vm_call_terminal_front;
mod vm_call_zero_param;
mod vm_callback_row_lane;
mod vm_core_routine_autothread;
mod vm_decimal_key;
pub(crate) mod vm_dispatch_protocol;
mod vm_eval_caller_capture;
mod vm_eval_unit_capture;
mod vm_frame_lexical;
mod vm_frame_lexical_front;
mod vm_frame_type_aliases;
mod vm_get_aggregate_var;
mod vm_get_global;
mod vm_get_global_chain;
mod vm_imported_multi_call;
mod vm_imported_proto_call;
mod vm_lean_store_value;
mod vm_lex_import_builtin_op;
mod vm_lex_import_call;
mod vm_lex_import_light_call;
mod vm_lexical_multi;
mod vm_lexical_role;
mod vm_lexsub_aliases;
mod vm_lexsub_call_cells;
mod vm_lexsub_capture;
mod vm_lexsub_free_cache;
mod vm_lexsub_free_slot;
pub(crate) mod vm_light_aggregate_params;
mod vm_light_capture_param;
mod vm_light_named_copy;
mod vm_light_named_slurpy;
mod vm_light_named_terms;
mod vm_light_sigilless_marks;
mod vm_maybe_call_miss_lane;
mod vm_module_own_type;
mod vm_nativecall_subscript_import;
mod vm_nil_absorb_lane;
mod vm_owed_call_args;
mod vm_sequence_role_delegate;
mod vm_static_view_call;
mod vm_upvalue_unit_memo;
pub(crate) use vm_for_loop_items::{for_live_array_item, has_lazy_tail};
use vm_frame_lexical::FrameLexicalCallSite;
pub(crate) use vm_frame_lexical::{FrameLexicalClosureBodies, FrameLexicalTarget};
pub(crate) use vm_helpers_lazy_adaptor::{
    is_infinite_operand, is_unbounded_operand, is_uniterable_list,
};
pub(crate) use vm_helpers_lazy_adaptor_build::{failing_stage, rotor_stage};
pub(crate) use vm_hoist_capture_cells::HoistPendingCell;
pub(crate) use vm_lexical_multi::LexicalFamilies;
pub(crate) use vm_lexsub_aliases::{
    EscapedOurSubs, LexSubAliasOwners, LexSubAliasTable, LexSubLatestCells, foreign_owner,
};
pub(crate) use vm_lexsub_call_cells::{LexSubActivation, LexSubCallCells, LexSubCodeCapture};
pub(crate) use vm_lexsub_free_cache::LexSubFreeCache;
pub(crate) use vm_map_whatever_reuse::SiteWhateverClosures;
pub(crate) use vm_method_return_spec::MethodReturnSpecMemo;
pub(crate) use vm_method_role_bindings::MethodRoleBindingsMemo;
pub(crate) use vm_mixin_type_new::MixinDefaultNewVerdict;
pub(crate) use vm_routine_reference::RoutineReferences;
pub(crate) use vm_upvalue_unit_memo::UnitReadMemo;
pub(crate) use vm_var_assign_coerce::hash_initializer_has_nil;
pub(crate) use vm_var_delete_ops::{
    delete_unnamed_array_slots, native_delete_refusal, refuse_list_removal,
};
mod vm_call_light_named_prologue;
mod vm_call_light_nominal;
mod vm_call_light_prologue;
mod vm_call_light_typed;
mod vm_call_light_uint;
mod vm_call_method_compiled;
mod vm_call_method_compiled_cache;
mod vm_call_method_compiled_direct;
mod vm_call_method_compiled_instance;
mod vm_call_method_compiled_interpret;
mod vm_call_method_compiled_io;
mod vm_call_token_args;
mod vm_caret_meta_dispatch;
mod vm_light_closure_frame;
mod vm_native_user_override;
pub(crate) use vm_native_user_override::method_owner_name;
mod vm_own_match_var;
mod vm_protect_region;
pub(crate) use vm_call_method_compiled_io::note_io_handle_user_method_declared;
mod vm_attr_aggregate_slot;
mod vm_attr_global_site;
use vm_attr_global_site::GlobalAttrSite;
mod vm_archetypes_lane;
mod vm_array_reassign_lane;
mod vm_attr_array_store_lane;
mod vm_attr_bind_lane;
pub(crate) mod vm_attr_param_slots;
mod vm_attr_site;
mod vm_attr_store_lane;
mod vm_attr_type_constraint;
mod vm_bareword_memo_hit;
mod vm_bareword_site;
mod vm_call_method_site_lane;
mod vm_call_nqp_list;
mod vm_collection_append_lane;
mod vm_collection_view_lane;
mod vm_cursor_match_lane;
mod vm_grammar_parse_site;
mod vm_held_cells_lane;
mod vm_iterator_site_lane;
mod vm_method_site_lane;
mod vm_method_site_receiver;
mod vm_method_site_static;
mod vm_native_call_site;
pub(crate) mod vm_native_routine_site;
mod vm_plain_builtin_call;
mod vm_qualified_method_lane;
pub(crate) use vm_qualified_method_lane::QualifiedMethodMemo;
mod vm_hyper_seq_read;
mod vm_hyper_source;
mod vm_seq_consumer_lane;
mod vm_seq_map_lane;
mod vm_seq_nested_store;
mod vm_seq_store_consume;
mod vm_shapeless_site_lane;
mod vm_var_reflection_lane;
pub(crate) use vm_attr_type_constraint::AttrTypeConstraintCache;
pub(crate) use vm_spec_attr_typed_store::AttrStoreAdmits;
mod vm_accessor_lane;
mod vm_accessor_read_plan;
mod vm_accessor_write_lane;
mod vm_alias_record_scope;
mod vm_array_attr_clear_lane;
pub(crate) mod vm_attr_bound_cell;
mod vm_bind_local_aggregate;
mod vm_bind_local_scalar;
mod vm_bind_local_value;
pub(crate) mod vm_bless_lane;
mod vm_block_alias_sync;
pub(crate) mod vm_block_env;
mod vm_call_method_compiled_mut;
mod vm_call_method_compiled_mut_tail;
mod vm_call_method_mut_ops;
mod vm_call_method_mut_prenative;
mod vm_call_method_mut_push_lane;
mod vm_call_method_ops;
mod vm_call_method_plain_early_lane;
mod vm_call_method_plain_lane;
mod vm_call_named;
mod vm_call_named_inner;
mod vm_call_nqp;
mod vm_call_resolve;
pub(crate) mod vm_call_state_guard;
mod vm_can_lane;
mod vm_captured_element_store;
mod vm_catch_dispatch;
mod vm_clone_lane;
mod vm_closure_capture_cell;
mod vm_closure_capture_install;
mod vm_closure_dispatch;
mod vm_fallback_lane;
mod vm_type_question_lane;
pub(crate) use vm_closure_dispatch::{TopicArgSite, refuse_named_for_topic_block};
mod vm_call_spread_light;
mod vm_closure_entry_bind;
mod vm_closure_light_bind;
mod vm_closure_light_call;
mod vm_closure_light_capture;
mod vm_closure_light_checks;
mod vm_closure_light_def_bind;
mod vm_closure_light_item;
mod vm_closure_light_methods;
mod vm_closure_light_primed;
mod vm_closure_light_routine;
mod vm_closure_light_spread;
mod vm_closure_light_terms;
mod vm_closure_light_upvalues;
mod vm_closure_topic_twin;
pub(crate) mod vm_coerce_concat_ops;
mod vm_comparison_container_ops;
mod vm_comparison_ops;
mod vm_comparison_order_ops;
mod vm_ctor_arg_scan;
mod vm_ctor_early_lane;
mod vm_ctor_lane;
mod vm_ctor_site_front;
mod vm_eqv_instances;
mod vm_family_value_call;
mod vm_frame_row;
mod vm_instance_method_front;
mod vm_istype_branch;
mod vm_key_method;
mod vm_lazy_named_args;
mod vm_light_first_front;
mod vm_light_list_item;
mod vm_light_map_front;
mod vm_light_map_pull;
mod vm_light_mapper;
mod vm_list_assign_step;
mod vm_list_row_front;
mod vm_list_self_lane;
mod vm_method_named_args;
mod vm_method_named_values;
mod vm_mop_macro;
mod vm_multi_light_call;
mod vm_multi_light_note;
mod vm_multi_trir_call;
pub(crate) use vm_multi_trir_call::multi_trir_enabled;
mod vm_gather_chain;
mod vm_loop_scope_suspend;
pub(crate) use vm_loop_scope_suspend::GatherBodyDynamics;
pub(crate) mod vm_named_param_bind;
mod vm_nqp_hash_key_ops;
mod vm_nqp_istype_site;
mod vm_operator_values;
mod vm_pair_new_lane;
pub(crate) mod vm_phase_step_kernel;
pub(crate) mod vm_phase_step_lean;
pub(crate) mod vm_protocol_verdicts;
mod vm_push_s_lexfree;
mod vm_range_subscript;
mod vm_ready_seq_lane;
mod vm_receiver_classify;
mod vm_redeclare_our_container;
mod vm_region_registry;
mod vm_render_guards;
mod vm_role_default_pun;
mod vm_row_skip;
mod vm_scalar_index_bind;
mod vm_scalar_row_front;
mod vm_seq_count_only;
mod vm_small_real_order;
mod vm_str_coercion_lane;
mod vm_str_eq_local_const;
mod vm_str_eval_method;
mod vm_string_concat_user;
mod vm_take_method_lane;
mod vm_task_park;
mod vm_task_park_chain;
mod vm_trailing_sub_decl;
mod vm_truthy_instance;
pub(crate) mod vm_user_new_forward;
pub(crate) mod vm_user_new_lane;
pub(crate) use vm_operator_values::StrCmp;
mod vm_cell_scalar_store;
mod vm_compile_diagnostics;
mod vm_concat_assign;
mod vm_cond_loop_take_resume;
mod vm_container_lane;
mod vm_control_ops;
mod vm_core_helpers;
mod vm_data_io_ops;
mod vm_lexsub_free_store;
mod vm_lexsub_thread_cells;
pub(crate) use vm_lexsub_thread_cells::LexSubThreadCells;
mod vm_set_upvalue;
pub(crate) use vm_data_io_ops::{OutputKind, refuse_joined_junction};
mod vm_array_share_mark;
mod vm_attr_share;
mod vm_backtrace;
mod vm_backtrace_text;
pub(crate) use vm_backtrace::BacktraceCapture;
pub(crate) use vm_backtrace::setting_frame;
mod vm_assign_through_local;
mod vm_attr_detach;
mod vm_backtrace_lazy;
pub(crate) mod vm_bareword_store;
pub(crate) mod vm_bound_list_store;
mod vm_call_defined;
mod vm_cell_descriptor_hook;
mod vm_check_read_only;
mod vm_check_read_only_binding;
mod vm_check_read_only_modify;
pub(crate) mod vm_class_body_static_types;
mod vm_class_sub_capture;
mod vm_client_code;
mod vm_closure_build;
mod vm_composed_aggregate_operand;
pub(crate) mod vm_compunit_lexicals;
mod vm_container_store;
mod vm_core_infix;
mod vm_core_sub_over_wrapped_method;
mod vm_data_ops;
mod vm_data_push_lean;
mod vm_data_push_ops;
mod vm_dispatch_helpers;
pub(crate) mod vm_do_block;
mod vm_dynamic_stash;
pub(crate) mod vm_element_callbacks;
pub(crate) mod vm_element_producers;
pub(crate) mod vm_element_reference;
mod vm_empty_collection_lane;
mod vm_env_helpers;
mod vm_eval_capture_cells;
mod vm_eval_unit_package_capture;
mod vm_exec_dispatch;
mod vm_exec_route;
mod vm_file_variable_capture;
pub(crate) mod vm_flipflop_ops;
mod vm_for_loop_alias;
mod vm_for_loop_autothread;
mod vm_for_loop_body;
mod vm_for_loop_dispatch;
mod vm_for_loop_growth;
mod vm_for_loop_intrange;
mod vm_for_loop_items;
mod vm_for_loop_lazy;
#[cfg(feature = "jit")]
mod vm_for_loop_list_kernel;
mod vm_for_loop_map_grep;
mod vm_for_loop_param_restore;
mod vm_for_loop_resume;
mod vm_for_loop_slot_bind;
mod vm_for_loop_topic_bind;
mod vm_for_loop_topic_source;
mod vm_for_source_detach;
pub(crate) use vm_for_source_detach::{LiveItems, hand_over_before_clear};
pub(crate) use vm_key_method::KeyMethod;
pub(crate) use vm_light_first_front::LightFirst;
pub(crate) use vm_light_map_front::{LightGrepRun, signature_block_runs_light};
pub(crate) use vm_light_mapper::LightMapper;
mod vm_accessor_element_store;
mod vm_bind_own_topic;
mod vm_buf_lane;
pub(crate) mod vm_element_read;
mod vm_enum_row_front;
mod vm_for_value_sequence;
pub(crate) mod vm_gather_seq;
mod vm_gist_prefix;
mod vm_given_topic_alias;
mod vm_given_topic_slot;
mod vm_given_when_gather;
mod vm_given_when_ops;
pub(crate) mod vm_handler_snapshot;
mod vm_hash_key_bind_assign;
mod vm_hash_subclass_delegate;
mod vm_helpers;
mod vm_helpers_junction;
mod vm_helpers_lazy;
mod vm_helpers_lazy_adaptor;
mod vm_helpers_lazy_adaptor_build;
mod vm_helpers_lazy_nested;
mod vm_helpers_lazy_pull;
mod vm_helpers_lazy_reentrant;
mod vm_helpers_lazy_reify;
mod vm_helpers_lazy_scan;
mod vm_helpers_lazy_seq_is_lazy;
mod vm_helpers_lazy_window;
mod vm_hoist_capture_cells;
mod vm_hyper_alias;
pub(crate) mod vm_hyper_func;
mod vm_hyper_iterable_instance;
mod vm_hyper_method_ops;
pub(crate) mod vm_hyper_modified_call;
mod vm_hyper_numeric;
mod vm_hyper_object_lane;
pub(crate) mod vm_hyper_ops;
mod vm_hyper_own_class;
pub(crate) mod vm_hyper_quanthash;
mod vm_hyper_race_parallel;
mod vm_hyper_result;
mod vm_index_assign_method_site;
mod vm_index_concat_append;
mod vm_index_lazy_match;
mod vm_index_upvalue;
mod vm_infix_fallback;
mod vm_infix_fallback_core;
mod vm_infix_shape;
pub(crate) mod vm_jit;
#[cfg(feature = "jit")]
mod vm_jit_bareword_step;
#[cfg(feature = "jit")]
mod vm_jit_bind_decl_step;
#[cfg(feature = "jit")]
mod vm_jit_block_local_step;
#[cfg(feature = "jit")]
mod vm_jit_borrowed_arm;
#[cfg(feature = "jit")]
mod vm_jit_call_count;
#[cfg(feature = "jit")]
mod vm_jit_compile;
#[cfg(feature = "jit")]
mod vm_jit_compound_step;
#[cfg(feature = "jit")]
mod vm_jit_concat_step;
#[cfg(feature = "jit")]
mod vm_jit_dump;
#[cfg(feature = "jit")]
mod vm_jit_element_bind;
#[cfg(feature = "jit")]
mod vm_jit_element_step;
#[cfg(feature = "jit")]
mod vm_jit_engine;
#[cfg(feature = "jit")]
mod vm_jit_heat;
#[cfg(feature = "jit")]
mod vm_jit_helpers;
#[cfg(feature = "jit")]
mod vm_jit_layout;
#[cfg(feature = "jit")]
mod vm_jit_loop_driver;
#[cfg(feature = "jit")]
mod vm_jit_native_int_step;
#[cfg(feature = "jit")]
mod vm_jit_range_scan;
#[cfg(feature = "jit")]
mod vm_jit_range_tier;
#[cfg(feature = "jit")]
mod vm_jit_scalar_row_arm;
#[cfg(feature = "jit")]
mod vm_jit_set_var_dynamic_step;
#[cfg(feature = "jit")]
mod vm_jit_site_arm;
#[cfg(feature = "jit")]
mod vm_jit_state_init_step;
#[cfg(feature = "jit")]
mod vm_jit_step_run;
#[cfg(feature = "jit")]
mod vm_jit_str_eq_step;
#[cfg(feature = "jit")]
mod vm_jit_support;
#[cfg(feature = "jit")]
mod vm_jit_tier_b;
#[cfg(feature = "jit")]
mod vm_jit_tier_b_bitop;
#[cfg(feature = "jit")]
mod vm_jit_tier_b_flow;
#[cfg(feature = "jit")]
mod vm_jit_tier_b_metaop;
#[cfg(feature = "jit")]
mod vm_jit_tier_b_stack;
#[cfg(feature = "jit")]
mod vm_jit_verify;
#[cfg(feature = "jit")]
mod vm_jit_while_driver;
mod vm_junction_operands;
mod vm_junction_threading;
pub(crate) mod vm_kernel;
#[cfg(feature = "jit")]
mod vm_kernel_admit;
#[cfg(feature = "jit")]
mod vm_kernel_compile;
#[cfg(feature = "jit")]
mod vm_kernel_elem;
#[cfg(feature = "jit")]
mod vm_kernel_elem_node;
#[cfg(feature = "jit")]
mod vm_kernel_elem_step;
#[cfg(feature = "jit")]
mod vm_kernel_elem_store;
#[cfg(feature = "jit")]
mod vm_kernel_hash;
#[cfg(feature = "jit")]
mod vm_kernel_hash_item;
#[cfg(feature = "jit")]
mod vm_kernel_str;
#[cfg(feature = "jit")]
mod vm_kernel_strv;
#[cfg(feature = "jit")]
mod vm_kernel_strv_cmp;
#[cfg(feature = "jit")]
mod vm_kernel_upvalue;
pub(crate) mod vm_lazy_index_prefix;
mod vm_lazy_slip;
mod vm_lazy_strict_force;
mod vm_let_save_elem;
mod vm_local_cell_adoption;
mod vm_loop_body_entry;
mod vm_loop_body_release;
mod vm_loop_cstyle_repeat;
mod vm_loop_exit_guard;
#[cfg(feature = "jit")]
mod vm_loop_kernel;
#[cfg(feature = "jit")]
mod vm_loop_kernel_bind;
#[cfg(feature = "jit")]
mod vm_loop_kernel_branch;
#[cfg(feature = "jit")]
mod vm_loop_kernel_call;
#[cfg(feature = "jit")]
mod vm_loop_kernel_call_emit;
#[cfg(feature = "jit")]
mod vm_loop_kernel_code_var;
#[cfg(feature = "jit")]
mod vm_loop_kernel_compile;
#[cfg(feature = "jit")]
mod vm_loop_kernel_decl;
#[cfg(feature = "jit")]
mod vm_loop_kernel_elems;
#[cfg(feature = "jit")]
mod vm_loop_kernel_emit;
#[cfg(feature = "jit")]
mod vm_loop_kernel_emit_elem;
#[cfg(feature = "jit")]
mod vm_loop_kernel_emit_live;
#[cfg(feature = "jit")]
mod vm_loop_kernel_emit_str;
#[cfg(feature = "jit")]
mod vm_loop_kernel_free_read;
#[cfg(feature = "jit")]
mod vm_loop_kernel_k;
#[cfg(feature = "jit")]
mod vm_loop_kernel_nqp_attr;
#[cfg(feature = "jit")]
mod vm_loop_kernel_nqp_commit;
#[cfg(feature = "jit")]
mod vm_loop_kernel_nqp_hash;
#[cfg(feature = "jit")]
mod vm_loop_kernel_nqp_hash_emit;
#[cfg(feature = "jit")]
mod vm_loop_kernel_nqp_virt;
#[cfg(feature = "jit")]
mod vm_loop_kernel_nqp_write;
#[cfg(feature = "jit")]
mod vm_loop_kernel_obj;
#[cfg(feature = "jit")]
mod vm_loop_kernel_obj_emit;
#[cfg(feature = "jit")]
mod vm_loop_kernel_obj_memo;
#[cfg(feature = "jit")]
mod vm_loop_kernel_rat;
#[cfg(feature = "jit")]
mod vm_loop_kernel_strv;
#[cfg(feature = "jit")]
mod vm_loop_kernel_strv_cmp;
#[cfg(feature = "jit")]
mod vm_loop_kernel_types;
#[cfg(feature = "jit")]
mod vm_loop_kernel_typing;
#[cfg(feature = "jit")]
mod vm_loop_kernel_undo;
#[cfg(feature = "jit")]
mod vm_loop_kernel_uniprop;
#[cfg(feature = "jit")]
mod vm_loop_kernel_val;
#[cfg(feature = "jit")]
mod vm_loop_kernel_virt;
mod vm_loop_writeback;
mod vm_loop_writeback_quant;
mod vm_loop_writeback_shaped;
mod vm_lvalue_object_subscript;
mod vm_lvalue_unit_redirect;
mod vm_make_ops;
mod vm_map_entry_store;
mod vm_map_grep_chain;
pub(crate) mod vm_map_grep_pull;
pub(crate) mod vm_map_kernel;
mod vm_map_rw_lane;
mod vm_map_whatever_reuse;
mod vm_multidim_lazy_rows;
mod vm_native_seq;
mod vm_nested_quanthash_store;
mod vm_optional_miss;
mod vm_outer_frame_vars;
mod vm_pair_accessor_lane;
pub(crate) mod vm_plain_value_element_store;
mod vm_positional_subclass_producers;
mod vm_refused_element;
mod vm_topic_element;
mod vm_topic_pair_value;
mod vm_topic_read_gate;
mod vm_var_delete_lean;
mod vm_var_incdec_lean;
mod vm_when_body;
mod vm_when_match;
mod vm_zip_rows;
pub(crate) use vm_map_grep_pull::{callback_positionals, map_group_size};
pub(crate) use vm_zip_rows::holds_an_item;
mod vm_args_handed_on;
mod vm_assign_targets;
mod vm_bareword_alias;
pub(crate) mod vm_begin_replay;
mod vm_borrowed_call;
mod vm_builtin_site_call;
pub(crate) mod vm_caller_scopes;
mod vm_closed_shape_sort;
mod vm_compound_head;
mod vm_core_coercion;
mod vm_data_push_by_value;
pub(crate) mod vm_deferred_call_plan;
pub(crate) mod vm_element_operand_name;
pub(crate) mod vm_indirect_symbol_bind;
mod vm_instance_native_owner_rows;
mod vm_lazy_pipe_stage;
pub(crate) mod vm_light_body;
mod vm_map_grep_pure;
pub(crate) mod vm_map_grep_silent;
pub(crate) mod vm_meta_ops;
pub(crate) mod vm_method_array_slurpy;
mod vm_method_attr_defaults;
pub(crate) mod vm_method_body_package;
pub(crate) mod vm_method_body_run;
pub(crate) mod vm_method_call_attrs;
pub(crate) mod vm_method_call_plan;
mod vm_method_call_plan_run;
pub(crate) mod vm_method_call_plan_where;
mod vm_method_capture_param;
pub(crate) mod vm_method_container_params;
pub(crate) mod vm_method_default_prologue;
pub(crate) mod vm_method_dispatch;
pub(crate) mod vm_method_fast_gate;
mod vm_method_finalize;
pub(crate) mod vm_method_frame_plan;
mod vm_method_identity_coercion;
pub(crate) mod vm_method_kernel;
mod vm_method_kernel_ctor;
mod vm_method_kernel_num;
mod vm_method_kernel_object;
mod vm_method_kernel_op;
mod vm_method_kernel_run;
mod vm_method_kernel_stack;
mod vm_method_kernel_value;
pub(crate) mod vm_method_lean_frame;
mod vm_method_lean_return;
mod vm_method_lean_shapes;
mod vm_method_named_slurpy;
pub(crate) mod vm_method_object_lane;
mod vm_method_object_plan;
mod vm_method_param_type_cache;
mod vm_method_plan_arg_kinds;
mod vm_method_return_spec;
mod vm_method_role_bindings;
pub(crate) mod vm_method_site_ic;
mod vm_method_site_ic_answer;
pub(crate) mod vm_method_site_ic_kernel;
mod vm_method_site_ic_late;
mod vm_method_site_ic_mixin;
mod vm_method_site_ic_proxy;
mod vm_method_site_ic_type_object;
pub(crate) mod vm_method_site_ic_value_mixin;
pub(crate) mod vm_method_slot_frame;
pub(crate) mod vm_method_slot_replay;
mod vm_method_straight;
mod vm_method_user_named;
pub(crate) mod vm_method_where_prologue;
pub(crate) mod vm_misc_assign;
pub(crate) mod vm_misc_block;
pub(crate) mod vm_misc_codevar;
pub(crate) mod vm_misc_coerce;
pub(crate) mod vm_misc_ops;
pub(crate) mod vm_misc_reduction_exec;
pub(crate) mod vm_misc_reduction_reversed;
pub(crate) mod vm_misc_reduction_scan;
pub(crate) mod vm_misc_reduction_setop;
pub(crate) mod vm_misc_scope;
pub(crate) mod vm_misc_typecheck;
pub(crate) mod vm_misc_typed_range;
mod vm_mixin_container_store;
pub(crate) mod vm_mixin_does_ops;
mod vm_mixin_does_var;
mod vm_module_ops;
mod vm_mu_method_lanes;
mod vm_multi_plan_light_call;
mod vm_named_method_binding;
mod vm_native_dispatch;
mod vm_native_first;
mod vm_native_floor_ceiling;
mod vm_native_package_new;
mod vm_symbolic_name_miss;
mod vm_unread_operands;
pub(crate) use vm_native_floor_ceiling::try_native_floor_ceiling;
mod vm_class_repr;
pub(crate) mod vm_class_traits;
mod vm_native_json;
mod vm_native_map;
mod vm_native_subst;
mod vm_nested_export_subs;
mod vm_nested_method_capture;
mod vm_nested_stub;
mod vm_numeric_uninit_warn;
mod vm_our_package_vars;
mod vm_outer_capture;
mod vm_own_container_seed;
pub(crate) mod vm_package_body_lexicals;
mod vm_package_containers;
mod vm_package_namespaces;
pub(crate) mod vm_package_scope;
mod vm_package_traits;
mod vm_pair_ops;
mod vm_param_values;
pub(crate) mod vm_poll;
pub(crate) mod vm_positional_index_key;
mod vm_proxy_slice_store;
mod vm_proxy_subscript;
mod vm_pseudo_stash_ops;
mod vm_quanthash_autoviv;
mod vm_rakudo_internals;
mod vm_range_ends;
mod vm_range_real_endpoint;
mod vm_range_walk;
mod vm_rebound_container_capture;
mod vm_role_binding_observers;
mod vm_role_capture_propagate;
mod vm_settle_item_list;
mod vm_shaped_array_assign;
pub(crate) mod vm_shaped_bounds;
mod vm_shaped_receiver;
mod vm_shared_array_lane;
mod vm_shared_element_store;
mod vm_slip_hash_sources;
mod vm_slot_type_constraint;
pub(crate) mod vm_undefined_operands;
mod vm_user_infix_candidates;
pub(crate) mod vm_user_iterator_lazy;
pub(crate) use vm_slot_type_constraint::StoreDecl;
mod vm_aggregate_assign_form;
mod vm_attr_owner;
pub(crate) mod vm_capture_element_store;
mod vm_index_bind_result;
pub(crate) mod vm_slip_element_store;
mod vm_store_place;
mod vm_tail_items;
mod vm_typed_scalar_vivify;
mod vm_user_object_subscript_lane;
mod vm_user_subscript_lvalue;
pub(crate) use vm_store_place::StorePlace;
pub(crate) use vm_user_subscript_lvalue::SubscriptCaptureKey;
mod vm_proxy_root_vivify;
pub(crate) mod vm_slice_index_tree;
mod vm_unit_cell_shadow;
mod vm_unit_hidden;
pub(crate) mod vm_unit_lexical_meta_lanes;
mod vm_unit_lexical_world;
mod vm_zen_slice;
pub(crate) use vm_rakudo_internals::process_start_epoch_nanos;
mod vm_activation_light_call;
mod vm_assign_call_on_value;
mod vm_assign_expr_lane;
mod vm_attribute_meta_lane;
mod vm_attribute_meta_row;
mod vm_bind_decl_aggregate_lane;
mod vm_bind_decl_lane;
mod vm_bind_decl_term_lane;
mod vm_bound_decont;
mod vm_capture_cells;
#[cfg(feature = "jit")]
mod vm_cell_leaf;
mod vm_chained_slice_bind;
mod vm_code_var_infix_lane;
mod vm_code_var_light_lane;
mod vm_decl_array_lane;
mod vm_decl_hash_lane;
mod vm_decl_lane;
mod vm_decl_mirrored_lane;
mod vm_decl_staging_lane;
mod vm_deferred_import_alias;
mod vm_deferred_registration;
mod vm_exec_front;
mod vm_foreign_candidates;
mod vm_hash_element_cell;
mod vm_hash_entry_front;
mod vm_hash_key_user_str;
mod vm_incdec_index_cells;
mod vm_incdec_mixin_subscript;
mod vm_index_capture;
mod vm_index_from_end;
mod vm_index_range_slice;
mod vm_index_var_ref;
#[cfg(feature = "jit")]
mod vm_int_leaf;
mod vm_iterbuf_raw_args;
mod vm_keyless_subscript;
#[cfg(feature = "jit")]
mod vm_lean_store_slot;
mod vm_list_assign_contents;
mod vm_list_slice_entry;
pub(crate) mod vm_match_operands;
mod vm_method_value;
mod vm_mixin_type_new;
mod vm_mu_operands;
pub(crate) mod vm_multidim_level_read;
mod vm_multidim_plain_lane;
mod vm_multidim_store_guard;
mod vm_multidim_user_at_pos;
mod vm_named_root_guard;
mod vm_named_sub_lvalue_target;
mod vm_nested_step_lean;
mod vm_nested_store_ops;
mod vm_object_hash_keys;
mod vm_object_hash_path;
pub(crate) mod vm_object_key_subscript;
mod vm_one_item_chain;
pub(crate) mod vm_one_item_subscript;
pub(crate) mod vm_op_diag;
mod vm_proto_winner_light;
mod vm_proxy_subclass_method;
mod vm_quanthash_weight_source;
pub(crate) mod vm_range_accepts;
mod vm_range_int_bounds;
pub(crate) mod vm_raw_invocant_arrival;
mod vm_raw_invocant_lvalue;
mod vm_react_blocks;
mod vm_react_callback;
mod vm_react_loop;
mod vm_react_receiver;
mod vm_react_scope;
mod vm_react_subscriptions;
mod vm_react_supply_helpers;
mod vm_reduction_concat_single;
mod vm_regex_bool;
mod vm_regex_literal_facts;
mod vm_register_ops;
pub(crate) use vm_register_ops::wrap_in_binding_cell;
mod vm_register_proto_ops;
mod vm_register_sub_ops;
mod vm_resume_op_raise;
mod vm_return_check_frame;
mod vm_routine_capture;
mod vm_routine_reference;
mod vm_run_loop;
mod vm_rw_arg_builtin_callee;
mod vm_rw_arg_callee;
mod vm_rw_arg_cell;
mod vm_rw_arg_outer_cell;
pub(crate) mod vm_rw_attr_container;
mod vm_rw_param_rebind;
mod vm_scalar_incdec;
pub(crate) mod vm_scalar_param_bind;
mod vm_scope_ops;
mod vm_seq_str_reify;
mod vm_set_arith_ops;
mod vm_set_ops;
mod vm_sigilless_aggregate_store;
mod vm_sink_call;
mod vm_sink_lazy_pipe;
mod vm_sink_pop_op;
mod vm_slice_step_store;
pub(crate) mod vm_smart_match;
mod vm_smartmatch_literal_lane;
mod vm_smartmatch_mu_topic;
mod vm_smartmatch_ops;
mod vm_smartmatch_pure_regex;
mod vm_smartmatch_shared;
pub(crate) mod vm_smartmatch_sync;
mod vm_smartmatch_type_lane;
mod vm_smartmatch_value_ops;
mod vm_spec_aggregate_row;
mod vm_spec_attr_cell;
mod vm_spec_attr_step;
mod vm_spec_attr_typed_store;
mod vm_spec_body;
mod vm_spec_body_finish;
mod vm_spec_body_given;
mod vm_spec_body_hash;
mod vm_spec_body_kinds;
mod vm_spec_body_ladder;
mod vm_spec_body_loop;
mod vm_spec_body_make;
mod vm_spec_body_nested;
mod vm_spec_body_shape;
mod vm_spec_body_typed;
mod vm_spec_call_direct;
pub(crate) mod vm_spec_call_memo;
mod vm_spec_call_resolve;
mod vm_spec_captures;
mod vm_spec_carray;
mod vm_spec_cell;
mod vm_spec_closure;
mod vm_spec_do;
mod vm_spec_elem_step;
mod vm_spec_exec;
mod vm_spec_exec_action;
mod vm_spec_exec_agg;
mod vm_spec_exec_arith;
mod vm_spec_exec_array_decl;
mod vm_spec_exec_attr_array;
mod vm_spec_exec_attr_hash;
mod vm_spec_exec_call;
mod vm_spec_exec_guard;
mod vm_spec_exec_hash;
mod vm_spec_exec_index;
mod vm_spec_exec_make;
mod vm_spec_exec_named;
mod vm_spec_exec_nested;
mod vm_spec_exec_new;
mod vm_spec_exec_typed;
mod vm_spec_free;
mod vm_spec_hyper;
mod vm_spec_leaf_call;
#[cfg(feature = "jit")]
mod vm_spec_leaf_closure;
mod vm_spec_lexical_call;
mod vm_spec_list_elem;
mod vm_spec_loop_run;
mod vm_spec_loop_source;
mod vm_spec_map_capture;
mod vm_spec_map_decl;
mod vm_spec_map_key;
mod vm_spec_map_list;
mod vm_spec_map_shape;
mod vm_spec_match_truth;
#[cfg(feature = "jit")]
mod vm_spec_native;
#[cfg(feature = "jit")]
mod vm_spec_native_build;
#[cfg(feature = "jit")]
mod vm_spec_native_callee;
#[cfg(feature = "jit")]
mod vm_spec_native_inline;
#[cfg(feature = "jit")]
mod vm_spec_native_ops;
#[cfg(feature = "jit")]
mod vm_spec_native_reads;
#[cfg(feature = "jit")]
mod vm_spec_native_str;
#[cfg(feature = "jit")]
mod vm_spec_native_words;
mod vm_spec_nested_store;
mod vm_spec_ops;
mod vm_spec_order;
#[cfg(feature = "jit")]
mod vm_spec_osr;
mod vm_spec_own_array;
mod vm_spec_param_code;
mod vm_spec_pending_read;
mod vm_spec_quiet_run;
mod vm_spec_reduce;
mod vm_spec_ref_operand;
mod vm_spec_run;
mod vm_spec_scan_ops;
mod vm_spec_slice;
mod vm_spec_slip_call;
mod vm_spec_stack;
mod vm_spec_str_cmp;
mod vm_spec_sub;
mod vm_spec_sub_call;
mod vm_spec_sub_default;
mod vm_spec_sub_enter;
mod vm_spec_sub_import;
mod vm_spec_sub_named;
mod vm_spec_substr;
mod vm_spec_try;
mod vm_split_front;
mod vm_uni_subscript;
pub(crate) use vm_spec_sub::SubSpec;
mod vm_but_refusals;
mod vm_captured_variables;
mod vm_element_cell;
mod vm_element_type;
mod vm_missing_path_arg;
mod vm_outer_types;
mod vm_spec_target;
pub(crate) mod vm_spec_tier;
mod vm_spec_type_match;
pub(crate) mod vm_stack_guard;
mod vm_stash_bound_store;
pub(crate) mod vm_stats;
pub(crate) mod vm_stats_method_lanes;
pub(crate) mod vm_stats_regex_vm;
pub(crate) mod vm_stats_slow_path_sites;
pub(crate) mod vm_storage_backed_instance;
pub(crate) mod vm_string_regex_ops;
mod vm_subscript_invocant_ref;
mod vm_subscript_protocol;
pub(crate) mod vm_subst_apply;
pub(crate) mod vm_subst_exec;
pub(crate) mod vm_subst_repl;
mod vm_take_deferring_op;
mod vm_term_mark_scope;
mod vm_token_capture;
mod vm_trait_mod_does_ops;
mod vm_trait_mod_export_ops;
mod vm_trait_mod_of_ops;
mod vm_try_catch_gather;
mod vm_try_catch_ops;
mod vm_try_region;
pub(crate) mod vm_type_default_param;
pub(crate) mod vm_type_object_attributes;
mod vm_type_object_concreteness;
mod vm_type_subscript;
mod vm_type_term;
mod vm_typed_missing_levels;
mod vm_typedecl_ops;
mod vm_undefined_index;
pub(crate) mod vm_value_binding;
mod vm_value_helpers;
mod vm_var_assign_array_cell;
mod vm_var_assign_bind_path;
mod vm_var_assign_coerce;
mod vm_var_assign_computed_attr;
mod vm_var_assign_elem_constraint;
mod vm_var_assign_element;
mod vm_var_assign_element_fast;
pub(crate) mod vm_var_assign_element_fast_shared;
mod vm_var_assign_element_lean;
mod vm_var_assign_element_slot_fast;
mod vm_var_assign_hash_cell;
mod vm_var_assign_hash_fast;
mod vm_var_assign_index_named;
mod vm_var_assign_local;
mod vm_var_assign_local_get;
mod vm_var_assign_nested_fast;
mod vm_var_assign_nil_decay;
mod vm_var_assign_ops;
pub(crate) use vm_var_assign_ops::{autoviv_alloc_error, store_declared_by_regex};
mod vm_var_assign_package_stash;
mod vm_var_assign_post_incdec;
mod vm_var_assign_set_local;
pub(crate) mod vm_var_assign_typed;
mod vm_var_bind_container;
mod vm_var_deferred_token;
mod vm_var_delete_home;
pub(crate) mod vm_var_delete_ops;
mod vm_var_elem_mutate;
mod vm_var_exists_ops;
mod vm_var_get_ops;
pub(crate) mod vm_var_index_ops;
mod vm_var_index_tracking;
pub(crate) mod vm_var_multidim_helpers;
pub(crate) mod vm_var_multidim_ops;
mod vm_var_multidim_typecheck;
pub(crate) use vm_closure_light_def_bind::LightDefParam;
pub(crate) use vm_scalar_incdec::IncDec;
pub(crate) use vm_scalar_param_bind::ScalarParamBind;
mod vm_decl_hash_key_type;
pub(crate) mod vm_item_arg_container;
mod vm_typed_quanthash;
mod vm_var_ops;
mod vm_var_trait_ops;
mod vm_var_type_ops;
mod vm_var_type_user_site;
mod vm_whatever_code_call;
mod vm_whatever_slice;

fn cmp_values(left: &Value, right: &Value) -> std::cmp::Ordering {
    crate::runtime::compare_values(left, right).cmp(&0)
}

/// Saved state for a compiled function/closure/method call frame.
/// A CONTROL handler active on the dynamic (Rust) call stack. Pushed when a
/// block with a `CONTROL { }` phaser begins executing its protected body and
/// popped when that body finishes. `control_handlers.len()` is kept equal to
/// `control_handler_depth` so the innermost handler is always `.last()`.
pub(crate) struct ControlHandlerEntry {
    /// Whether this handler unconditionally `.resume`s (see `OpCode::TryCatch`
    /// `resume_safe`), so a run that falls through counts as resuming.
    pub resume_safe: bool,
    /// The bytecode + range + function table needed to run the handler INLINE
    /// at a deep `warn` raise site. Every CONTROL handler carries it (#9510):
    /// rakudo runs a CONTROL handler on top of the stack at the raise site.
    pub handler: ControlHandlerCode,
    /// Identifies this activation of the region (drawn from the same counter
    /// as `CatchHandlerEntry::token`). A handler that ran inline and
    /// did not resume stamps it into the warn signal, so the region applies the
    /// recorded verdict instead of running the handler again (#9469). Nested
    /// active regions always carry increasing tokens, innermost largest.
    pub token: u64,
    /// What this handler does with a `CX::Take` and a `CX::Emit` (see
    /// `OpCode::TryCatch::control_offers`): one that has an arm for it runs at
    /// the raise site (`Interpreter::offer_control_signal`).
    pub offers: crate::opcode::ControlOffers,
    /// The lexical scope that installed this handler, including its live slot
    /// coordinates and the bindings visible there.
    pub installing_scope: HandlerInstallScope,
    /// The installing frame's fixture record (`self`, `?CLASS`, `?ROLE`): an
    /// inline run at a deeper raise site pushes it, so the handler body reads
    /// its own frame's invocant, not the raise site's (ADR-14843).
    pub installing_fixtures: Option<crate::value::frame_fixtures::FrameFixtures>,
    /// The compunit the installing activation ran in (`current_unit` at
    /// install): an inline run at a raise site in another unit resolves the
    /// handler's routine names in its own module, not the raiser's (#19176).
    pub installing_unit: crate::symbol::Symbol,
    /// The package the installing activation ran in (its `$?PACKAGE`), for
    /// the same reason: an `our sub` of the module resolves by package.
    pub installing_package: crate::symbol::Symbol,
}

#[derive(Clone)]
pub(crate) struct HandlerInstallScope {
    pub base: usize,
    pub depth: usize,
    pub env: crate::env::Env,
    /// `Some(slot)` is visible at install; `None` masks a later nested name.
    pub visible_locals: Arc<[(Symbol, Option<u32>)]>,
    pub reflective_names: bool,
}

/// Self-contained bytecode for running a CONTROL handler inline. The `code` is
/// the shared owned copy of the installing frame's `CompiledCode`
/// ([`CompiledCode::shared_snapshot`]; intra-range jump targets stay valid
/// because indices are preserved); `compiled_fns` lets the handler body call
/// user subs visible at install.
pub(crate) struct ControlHandlerCode {
    pub code: std::sync::Arc<CompiledCode>,
    pub control_begin: usize,
    pub end: usize,
    pub compiled_fns: std::sync::Arc<CompiledFns>,
}

/// ADR-0072: a region that would stop an exception from reaching an outer
/// `CATCH` — one with its own `CATCH` block, or a genuine `try` — while its
/// protected body runs. Pushed by `exec_try_catch_op_inner` and popped when the
/// body finishes, so `catch_handlers.last()` is always the innermost such region
/// on the dynamic (Rust) call stack.
///
/// A region that is *not* resume-capable still pushes an entry (with `handler:
/// None`), because the throw site must not skip it in favour of a resuming
/// handler further out — it only takes the inline path when the INNERMOST entry
/// can resume.
pub(crate) struct CatchHandlerEntry {
    /// Identifies this activation of the region. The throw site stamps it into
    /// the error it returns after running the handler inline, and the region
    /// recognises its own stamp and applies the recorded verdict instead of
    /// running the handler a second time. A fresh id per *activation* (not per
    /// op) so a recursive routine's nested regions never collide.
    pub token: u64,
    /// `Interpreter::current_code` of the frame that installed this region — the
    /// address of its live `CompiledCode`. A throw raised while that same code
    /// object is executing is NOT routed inline: the handler's bytecode addresses
    /// exactly the slots `self.locals` already holds, and the pre-existing
    /// frame-local `resume_ip` mechanism resumes it correctly. Taking the inline
    /// path there would swap `self.locals` for an env reconstruction of the very
    /// same frame and drop the handler's writes to the live slots on restore.
    pub installing_code: usize,
    /// `self.locals.base()` of the installing activation. Together with
    /// `installing_code` it tells a throw in that very activation (whose
    /// handler runs on the live slots) from one in a recursive call of the
    /// same routine (which shares the code object but not the slots).
    pub installing_base: usize,
    /// `call_frames.len()` when the region was entered: the next call frame
    /// pushed by the installing activation holds its saved upvalue array,
    /// which the handler's upvalue reads address.
    pub installing_call_depth: usize,
    /// The installing lexical view for a CATCH with reflective name access.
    /// Direct-slot handlers keep their ordinary inline path.
    pub installing_scope: Option<HandlerInstallScope>,
    /// `routine_stack` and `method_class_stack` depths when the region was
    /// entered. A cross-frame handler runs with the installing activation's
    /// routine frame on top and no method frame above its own, so its
    /// private-method trust check and `&?ROUTINE` are the installing ones.
    pub installing_routine_depth: usize,
    pub installing_method_depth: usize,
    /// The routine a `return` in the handler targets: the one running when the
    /// region was entered. An inline run raises that `return` at the throw
    /// site, below routines that must not take it as their own.
    pub return_target: Option<crate::routine_frame::ExitTarget>,
    /// The package the installing frame ran in. The handler resolves its
    /// unqualified routine names there (a module-private helper the handler
    /// calls), not in the package of the code that threw.
    pub installing_package: crate::symbol::Symbol,
    /// Length of the readonly journal (`readonly_undo`) when the region was
    /// entered. A handler run inline at a deeper throw site sees the readonly
    /// marks of the installing frame, not those of the frames above it: the
    /// thrower's `Str $reason` parameter must not make the handler's own
    /// `my $reason` read-only.
    pub installing_readonly_journal: usize,
    /// Present only when this region's CATCH can resume: the bytecode + range +
    /// function table needed to run the handler INLINE at a deep throw site.
    pub handler: Option<CatchHandlerCode>,
    /// ADR-19969: how many nested VM runs (`with_nested_registers`) were open
    /// when the region was entered, i.e. `control.nested_run_frames.len()`.
    /// A throw inside a deeper nested run reaches this handler by swapping
    /// that level's call frames back in for the handler's run.
    pub nesting_level: usize,
}

/// Self-contained bytecode for running a resume-capable `CATCH` handler inline,
/// the CATCH twin of [`ControlHandlerCode`].
pub(crate) struct CatchHandlerCode {
    pub code: std::sync::Arc<CompiledCode>,
    /// The handler's own op range. The owning region's disposition (`explicit_catch`
    /// / `traps` / `end`) is NOT carried here: the inline runner only reports a
    /// verdict, and the region — which still sees the tagged error while unwinding
    /// — applies it with the values it already has.
    pub catch_begin: usize,
    pub control_begin: usize,
    pub compiled_fns: std::sync::Arc<CompiledFns>,
}

// CP-3 collapse: the bytecode Interpreter has been fully dissolved into the `Interpreter`
// struct — the `Interpreter` *is* the bytecode Interpreter. The former `Interpreter` type alias is
// gone; the `impl` blocks in `src/vm/` are `impl Interpreter`. (The `vm`/`src/vm`
// module names are retained as the home of the bytecode-execution methods.)
