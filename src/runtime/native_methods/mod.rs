// Native method dispatch submodules, split from the original native_methods.rs
mod act_loop;
pub(in crate::runtime) mod attr_publish;
mod channel_supply;
mod elements_supply;
pub(in crate::runtime) use elements_supply::is_elements_producer;
mod promise_supply;
mod compiler_config;
pub(crate) mod emit_scope;
mod concurrency;
mod critical_section;
pub(crate) use critical_section::{LockWait, plain_lock};
mod encoding;
pub(crate) mod interval_timer;
mod native_shim;
mod proc;
mod scheduled_tap_pump;
mod scheduler;
pub(in crate::runtime) use scheduler::cue_nan_error;
mod socket_async;
pub(in crate::runtime) mod socket_async_args;
mod socket_async_conn;
mod socket_helpers;
mod socket_inet;
#[cfg(unix)]
pub(crate) mod socket_reactor;
mod socket_reader;
pub(crate) mod state;
pub(crate) mod state_lock;
pub(crate) mod state_scheduled_pump;
pub(crate) mod state_scheduler;
mod state_shared_supply;
pub(crate) mod state_supply_child_taps;
pub(crate) mod state_supplier;
pub(crate) mod state_supplier_merge;
mod state_supply_collector;
mod state_supply_pull;
mod stream_decoder;
pub(crate) mod supply_channel;
mod supply_collector;
pub(in crate::runtime) mod supply_derive;
mod supply_derive_dedup;
pub(in crate::runtime) use supply_derive_dedup::make_per_tap_repeated_supply;
mod supply_derive_eager;
pub(crate) mod supply_derive_buffer;
mod supply_derive_classify;
pub(in crate::runtime) mod supply_derive_step;
mod supply_derive_migrate;
mod supply_derive_multi;
mod supply_quit_forwarder;
mod system;
pub(crate) mod socket_datagram;
pub(crate) mod udp_socket;
pub(crate) mod thread_lock_count;

// Re-export public items from state submodules so that
// `crate::runtime::native_methods::X` paths continue to work.

// Re-export pub(crate) items accessed from outside `runtime` module
pub(crate) use state::{
    SupplyEvent, bind_whenever_close_flag, has_supply_channel, is_whenever_closed, next_whenever_id,
    unbind_whenever_close_flag,
    split_supply_chunks_into_lines, supply_channel_is_exclusive, take_supply_channel, whenever_closed_seq,
};
pub(crate) use state_lock::{acquire_lock, lock_runtime_by_id, release_lock};
pub(crate) use proc::{PROC_OPTIONS, ProcStream, finalize_live_proc, is_proc_object, note_derived_proc, proc_unsuccessful_sink_error, reap_live_proc};

mod descriptor_forward;
pub(in crate::runtime) use act_loop::{ActLoop, ActLoopCompletion};
pub(in crate::runtime) use descriptor_forward::{
    forward_stream_bytes, is_stream_forwarded, request_native_descriptor,
};
pub(in crate::runtime) use attr_publish::AttrPublisher;
pub(in crate::runtime) use native_shim::{is_native_method_shim, native_method_shim};
pub(in crate::runtime) use supply_derive_buffer::batch_stage_params;

// Re-export items accessed from sibling `runtime` modules. A handful are also
// re-exported `pub(crate)` below for the VM-side react/supply drive loop
// (`crate::vm::vm_react_loop`): the supplier registry accessors it polls.
pub(in crate::runtime) use state::{
    supplier_block_is_closed, supplier_has_one_whenever, supplier_mark_block_closed, supplier_mark_closes_first,
    supplier_mark_block_terminated,
    discard_supply_channel, get_supply_collected_output, get_supply_enc,
    get_tcp_stream, register_tcp_stream, remove_tcp_stream,
    SupplyTap, reserve_whenever_channels, supply_has_taps, supply_taps, is_supply_live_tapped,
    mark_proc_async_merged_supply_started, mark_supply_replayed,
    next_async_socket_id, next_supply_id, proc_async_merged_supply_started, proc_stdin_map,
    ProcStdinSink,
    register_promise_combinator_sources, register_supply_tap, note_whenever_source_registered,
    set_supply_collected_bytes, set_supply_collected_output, 
    set_supply_enc, supplier_done_deferred, supplier_emit, supplier_id_from_attrs,
    supplier_mark_terminal_delivered, supplier_reset,
    supplier_reset_keep_quit, supplier_take_preserved_backlog, supplier_take_preserved_terminal,
    supply_channel_map, supply_channel_map_pub, take_supply_collected_bytes,
};
// Supplier registry accessors driven by the VM-side react/supply loop.
pub(crate) use state::{
    PromiseCombinator, TapSetupHold, collect_supplier_values, next_supplier_id,
    supplier_add_setup_hold, supplier_awaits_delivery, supplier_keep_until_subscribed,
    unless_supplier_done,
    supplier_done, supplier_quit, supplier_register_promise, supplier_remove_setup_hold,
    supplier_sink_register, supplier_sink_unregister, supplier_sinks_register_batch,
    supplier_closes_first, supplier_note_whenever_end,
    supplier_last_emitted, supplier_snapshot, supplier_status, take_promise_combinator_sources,
};
pub(in crate::runtime) use state_lock::next_lock_id;
pub(in crate::runtime) use state_lock::register_act_loop_close;
pub(in crate::runtime) use state_scheduled_pump::register_scheduled_pump;
pub(in crate::runtime) use state_scheduler::{fake_scheduler_init, next_fake_scheduler_id};
pub(in crate::runtime) use state_shared_supply::shared_supply_claim_start;
pub(in crate::runtime) use state_supply_child_taps::register_supply_child_tap;
pub(crate) use state_supplier::supplier_forget;
pub(in crate::runtime) use state_supplier::{
    SupplierEmitAction, TransformMode, ZipAction, acquire_supply_serialize,
    bump_supplier_done_count, close_all_supplier_taps, close_supplier_channel_taps,
    block_done_group, create_whenever_done_group, flush_supplier_batch_taps, flush_supplier_line_taps,
    flush_supplier_words_taps, get_classify_state, get_classify_sub_supplier_ids,
    get_direct_transform_output_supplier_ids,
    get_supplier_zip_latest_state_ids, get_supplier_zip_state_ids,
    get_transform_output_supplier_ids, last_supplier_tap_id,
    register_supplier_batch_tap, register_supplier_channel_tap, register_supplier_classify_tap,
    register_supplier_close_callback, register_supplier_close_phaser, register_supplier_done_callback,
    register_supplier_elems_transform_tap, register_supplier_flat_tap,
    register_supplier_forward_tap, register_supplier_head_tap, register_supplier_tail_tap,
    register_supplier_lines_transform_tap,
    register_supplier_produce_tap, register_supplier_quit_callback, register_supplier_reduce_tap,
    register_supplier_tap,
    register_supplier_transform_tap, register_supplier_unique_transform_tap,
    register_supplier_whenever_quit_callback, register_supplier_words_transform_tap,
    register_supplier_zip_latest_tap, register_supplier_zip_tap, register_zip_latest_state,
    register_zip_state, set_supplier_serialize_group, set_supplier_serialize_group_if_absent,
    supplier_done_call_count, emit_gate, supplier_emit_callbacks, supplier_emit_collect,
    register_supplier_tap_if_drained, supplier_produce_update_acc,
    supplier_serialize_group, supplier_tap_count, supplier_unique_get_seen,
    supplier_unique_mark_seen, take_supplier_close_callbacks, take_supplier_done_callbacks,
    take_supplier_quit_callbacks_via_group, take_supplier_reduce_results,
    take_supplier_tail_results,
    take_supplier_whenever_quit_callbacks, thread_supplier_done_count, update_classify_state,
    cancel_supplier_terminal_callbacks, register_whenever_closer, register_whenever_tap, take_whenever_closers,
    whenever_done_group_decrement, whenever_done_group_discard, whenever_done_group_is_at_last, whenever_done_group_increment, zip_buffer_value,
    zip_latest_buffer_value, zip_latest_source_done, zip_latest_state_info, zip_source_done,
    zip_state_info,
};
pub(in crate::runtime) use state_supplier_merge::{
    get_supplier_merge_state_ids, merge_source_done, register_merge_source, register_merge_state,
};
pub(crate) use state_supply_pull::supply_pull_next;
pub(in crate::runtime) use state_supply_pull::register_supply_pull;
pub(in crate::runtime) use state_supply_collector::{
    register_supply_channel_collector, register_supply_collector, unregister_supply_collector,
};

use super::*;
use crate::value::AttrMap;
use crate::value::ValueView;
use std::time::Duration;

impl Interpreter {
    pub(super) fn resolve_supply_delay_seconds(
        &self,
        arg: Option<&Value>,
    ) -> Result<f64, RuntimeError> {
        let Some(value) = arg else {
            return Err(RuntimeError::new(
                "Supply.delayed requires a delay argument",
            ));
        };
        let delay = value.to_f64();
        if delay.is_nan() {
            return Err(RuntimeError::new("Supply.delayed requires a numeric delay"));
        }
        if delay.is_infinite() {
            return Err(RuntimeError::new("Supply.delayed requires a finite delay"));
        }
        Ok(delay.max(0.0))
    }



    pub(super) fn resolve_supply_tail_count(
        &mut self,
        arg: Option<&Value>,
        total_len: usize,
    ) -> Result<usize, RuntimeError> {
        let Some(value) = arg else {
            return Ok(1);
        };
        let parsed = match value.view() {
            ValueView::Int(i) => i,
            ValueView::BigInt(i) => {
                let text = i.to_string();
                if text.starts_with('-') || text == "0" {
                    return Ok(0);
                }
                return Ok(total_len);
            }
            ValueView::Whatever => return Ok(total_len),
            ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => return Ok(total_len),
            ValueView::Num(f) if f.is_infinite() && f.is_sign_negative() => return Ok(0),
            ValueView::Num(f) if f.is_nan() => {
                return Err(RuntimeError::cannot_convert_number(f64::NAN, "Int"));
            }
            ValueView::Num(f) => f as i64,
            ValueView::Str(s) => {
                let trimmed = s.trim();
                if trimmed.eq_ignore_ascii_case("inf") {
                    return Ok(total_len);
                }
                if trimmed.eq_ignore_ascii_case("-inf") {
                    return Ok(0);
                }
                match trimmed.parse::<f64>() {
                    Ok(f) if f.is_infinite() && f.is_sign_positive() => return Ok(total_len),
                    Ok(f) if f.is_infinite() && f.is_sign_negative() => return Ok(0),
                    Ok(f) if f.is_nan() => {
                        return Err(RuntimeError::cannot_convert_number(f64::NAN, "Int"));
                    }
                    Ok(f) => f as i64,
                    Err(_) => {
                        return Err(RuntimeError::new(format!(
                            "Cannot use '{}' as a tail count",
                            *s
                        )));
                    }
                }
            }
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => {
                let computed =
                    self.eval_call_on_value(value.clone(), vec![Value::int(total_len as i64)])?;
                return self.resolve_supply_tail_count(Some(&computed), total_len);
            }
            // Anything else counts as its `.Int` says (a list as its length).
            _ => {
                let count = self.call_method_with_values(value.clone(), "Int", Vec::new())?;
                match count.view() {
                    ValueView::Int(_) | ValueView::BigInt(_) => {
                        return self.resolve_supply_tail_count(Some(&count), total_len);
                    }
                    _ => {
                        return Err(RuntimeError::new(format!(
                            "Cannot use '{}' as a tail count",
                            value.to_string_value()
                        )));
                    }
                }
            }
        };
        Ok(parsed.clamp(0, total_len as i64) as usize)
    }

    /// Alias for `decode_with_encoding` used by supply methods.
    pub(super) fn decode_bytes_for_supply(
        &self,
        bytes: &[u8],
        encoding_name: &str,
    ) -> Result<String, RuntimeError> {
        self.decode_with_encoding(bytes, encoding_name)
    }




    /// Run `method` on an instance through the native dispatcher of its class:
    /// the handler of the rows whose implementation is one (ADR-11276 §9.133).
    /// A `mutating` row runs on a working copy committed through the
    /// instance's shared cell; a reading row runs on a snapshot of the
    /// attributes, so a method that blocks or runs user code holds no lock on
    /// them. `None` for a receiver that is no instance.
    // Cost: the method's own, plus O(a) to copy a attributes.
    pub(crate) fn native_owner_call(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
        mutating: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let class = class_name.resolve();
        Some(if mutating {
            self.call_native_instance_method_mut_in_place(&attributes, &class, method, args)
        } else {
            let snapshot = attributes.to_map();
            self.call_native_instance_method(&class, &snapshot, method, args)
        })
    }

    pub(super) fn call_native_instance_method_mut_in_place(
        &mut self,
        attributes: &crate::value::InstanceAttrs,
        class_name: &str,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // The decoder keeps its queues in its own cell and edits them there.
        let working = attributes.to_map();
        let mut publisher = AttrPublisher::new(Some(attributes), working.bits_image());
        let (result, updated) = self.dispatch_native_instance_method_mut(
            class_name,
            working,
            method,
            args,
            &mut publisher,
        )?;
        publisher.commit(&updated);
        Ok(result)
    }

    /// Run the per-class mutable native handler and hand back
    /// `(result, updated_attributes)`.
    ///
    /// Deliberately private: the only way in is
    /// [`Interpreter::call_native_instance_method_mut_in_place`], so the
    /// whole-map write-back that lost concurrent updates
    /// (tokuhirom/mutsu#7923) cannot be written at a call site again.
    ///
    /// `publish` is the receiver's cross-thread publish point, for handlers that
    /// must make a mutation **visible before they return** because they also keep
    /// a promise or wake another thread mid-flight: committing at return is too
    /// late, whatever the commit does. `Proc::Async.start` is the case that forced
    /// it — it keeps the `.ready` promise as soon as the child is spawned, and the
    /// thread that wakes on it immediately reads `started`. Every mutable handler
    /// takes one, so the rule is uniform and no class has to invent its own
    /// cross-thread latch; see [`AttrPublisher`].
    fn dispatch_native_instance_method_mut(
        &mut self,
        class_name: &str,
        attributes: AttrMap,
        method: &str,
        args: Vec<Value>,
        publish: &mut AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        // A `Proc::Async::Pipe` is a supply (#16667).
        let dispatch_class = if class_name == crate::value::supply_class::PROC_ASYNC_PIPE {
            Some("Supply".to_string())
        } else if matches!(
            class_name,
            "Promise"
                | "Channel"
                | "Supply"
                | "Supplier"
                | "ThreadPoolScheduler"
                | "CurrentThreadScheduler"
                // `IO::Socket::Async::Listener` has no native MUTABLE method (its
                // real `tap`/`act` handler is immutable, dispatched by the sibling
                // `call_native_instance_method`) -- listed here only to
                // short-circuit the MRO-walk fallback below. Its MRO includes
                // `Supply` (for `~~ Supply` smartmatch parity with raku), which
                // would otherwise make that walk match `Supply` and route here to
                // the wrong (generic, non-functional) `native_supply_mut` instead
                // of falling through to the real handler.
                | "IO::Socket::Async::Listener"
        ) {
            Some(class_name.to_string())
        } else {
            self.types.class_mro(class_name)
                .iter()
                .map(|s| s.resolve())
                .find(|candidate| {
                    matches!(
                        candidate.as_str(),
                        "Promise"
                            | "Channel"
                            | "Supply"
                            | "Supplier"
                            | "ThreadPoolScheduler"
                            | "CurrentThreadScheduler"
                            // A cat handle with a role mixed in place (`$h does
                            // R` names the instance `IO::CatHandle+{R}`) keeps
                            // the cat's read state (#17755).
                            | "IO::CatHandle"
                    )
                })
        };
        match dispatch_class.as_deref().unwrap_or(class_name) {
            "IO::Handle" => self.native_io_handle_mut(attributes, method, args, publish),
            "IO::CatHandle" => self.native_io_cathandle_mut(
                Symbol::intern(class_name),
                attributes,
                method,
                args,
                publish,
            ),
            class @ ("Promise" | "Channel") => {
                self.native_promise_channel_payload_mut(attributes, class, method, args)
            }
            "Supply" => {
                let result = self.native_supply_mut(attributes, method, args, publish);
                self.sync_after_synchronous_delivery();
                result
            }
            "Supplier" | "Supplier::Preserving" => {
                let result = self.native_supplier_mut(attributes, method, args, publish);
                self.sync_after_synchronous_delivery();
                result
            }
            class @ ("ThreadPoolScheduler" | "CurrentThreadScheduler") => {
                crate::runtime::native_methods::scheduler::native_scheduler_mut(
                    class == "CurrentThreadScheduler",
                    attributes,
                    method,
                    args,
                    publish,
                )
            }
            _ => Err(RuntimeError::new(format!(
                "No native mutable method '{}' on '{}'",
                method, class_name
            ))),
        }
    }

    /// Dispatch an immutable native instance method.
    pub(super) fn call_native_instance_method(
        &mut self,
        class_name: &str,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // ADR-0070 at the native-INSTANCE dispatch entry. The per-class handlers
        // below read `args` positionally just as the arity cascade does, so an
        // adverb the method does not declare was consumed as data:
        // `"/tmp".IO.sibling(:zzz)` built `IO::Path.new("/zzz\tTrue")` where raku
        // swallows the adverb into `%_`. Reached only when the receiver's class
        // has a NATIVE method of this name and no user method shadowing it (the
        // `is_native_method && !has_user_method` gate in
        // `dispatch_instance_and_fallback`), so a user class's own named
        // parameter is never at risk here.
        let stripped = crate::builtins::strip_undeclared_nameds(method, &args);
        let args = stripped.unwrap_or(args);
        // The invocant is rebuilt from its attributes only for a wrapped
        // method, and without a DESTROY of its own: dropping a second
        // `IO::Handle` instance closed the shared handle.
        if let Some(chain) = self.builtin_method_wrap_chain(class_name, method) {
            let invocant = Value::make_instance_without_destroy(
                Symbol::intern(class_name),
                attributes.clone(),
            );
            return self.run_builtin_method_wrap(class_name, &invocant, method, &args, &chain);
        }
        // A `%?RESOURCES` entry shares the `IO::Path` rows (#15818): a call the
        // table's own entry declined (an `IO::Path` argument is not a plain one)
        // finds them here by that owner, as it does for an `IO::Path` receiver.
        let dispatch_class = if class_name == "Distribution::Resource"
            && crate::builtins::method_table::distribution_resource::resource_answers(method)
            && super::class_introspection::io_path_method_takes_arguments(method)
        {
            Some("IO::Path".to_string())
        } else if class_name == crate::value::supply_class::PROC_ASYNC_PIPE {
            // A `Proc::Async::Pipe` is a supply (#16667).
            Some("Supply".to_string())
        } else if matches!(
            class_name,
            "IO::Path"
                | "IO::Handle"
                | "IO::Special"
                | "IO::Socket::INET"
                | "IO::Socket::Async"
                | "IO::Socket::Async::Listener"
                | "IO::Pipe"
                | "Lock"
                | "Lock::Async"
                | "Lock::ConditionVariable"
                | "Lock::Soft"
                | "IO::Socket::Async::ListenSocket"
                | "Semaphore"
                | "Distro"
                | "Kernel"
                | "Perl"
                | "Raku"
                | "Compiler"
                | "Raku::SysConfig"
                | "Promise"
                | "Promise::Vow"
                | "Channel"
                | "Thread"
                | "Proc"
                | "Supply"
                | "Supplier"
                | "Tap"
                | "__ScheduledTapPump"
                | "__SupplyCollector"
                | "__SupplyQuitForwarder"
                | "__SupplyDerive"
                | "__SupplyDeriveMulti"
                | "__ChannelSupply"
                | "__PromiseSupply"
                | "__ElementsSupply"
                | "ThreadPoolScheduler"
                | "CurrentThreadScheduler"
                | "FakeScheduler"
                | "Cancellation"
                | "Encoding::Builtin"
                | "Encoding::Encoder::Builtin"
                | "Encoding::Decoder::Builtin"
                | "VM"
                | "IO::Notification::Change"
        ) {
            Some(class_name.to_string())
        } else {
            self.types.class_mro(class_name)
                .iter()
                .map(|s| s.resolve())
                .find(|candidate| {
                    matches!(
                        candidate.as_str(),
                        // `IO::ArgFiles` is a cat handle.
                        "IO::CatHandle"
                            | "IO::Path"
                            | "IO::Handle"
                            | "IO::Special"
                            | "IO::Socket::INET"
                            | "IO::Socket::Async"
                            | "IO::Socket::Async::Listener"
                            | "IO::Pipe"
                            | "Lock"
                            | "Lock::Async"
                            | "Lock::ConditionVariable"
                            | "Lock::Soft"
                            | "IO::Socket::Async::ListenSocket"
                            | "Distro"
                            | "Kernel"
                            | "Perl"
                            | "Raku"
                            | "Compiler"
                            | "Raku::SysConfig"
                            | "Promise"
                            | "Promise::Vow"
                            | "Channel"
                            | "Thread"
                            | "Proc"
                            | "Supply"
                            | "Supplier"
                            | "Tap"
                            | "__ScheduledTapPump"
                            | "__SupplyCollector"
                            | "__SupplyQuitForwarder"
                            | "__SupplyDerive"
                            | "__SupplyDeriveMulti"
                            | "__ChannelSupply"
                            | "__PromiseSupply"
                            | "__ElementsSupply"
                            | "ThreadPoolScheduler"
                            | "CurrentThreadScheduler"
                            | "FakeScheduler"
                            | "Cancellation"
                            | "Encoding::Builtin"
                            | "Encoding::Encoder::Builtin"
                            | "Encoding::Decoder::Builtin"
                            | "VM"
                            | "IO::Notification::Change"
                    )
                })
        };
        match dispatch_class.as_deref().unwrap_or(class_name) {
            "IO::Path" => self.native_io_path(attributes, class_name, method, args),
            "IO::Handle" if method == "open" && class_name != "IO::Handle" => {
                // `.open` on a user subclass answers the receiver (Rakudo returns
                // `self`), so keep the subclass and its own attributes and only
                // overlay the opened handle's state.
                let opened = self.native_io_handle(attributes, method, args)?;
                if let ValueView::Instance {
                    class_name: opened_class,
                    attributes: opened_attrs,
                    ..
                } = opened.view()
                    && opened_class == crate::sym!("IO::Handle")
                {
                    let mut merged = attributes.clone();
                    for (key, value) in opened_attrs.as_map().iter() {
                        merged.insert(key.as_str(), value.clone());
                    }
                    return Ok(Value::make_instance(Symbol::intern(class_name), merged));
                }
                Ok(opened)
            }
            // `Any.ACCEPTS`: a handle matches itself alone.
            "IO::Handle" | "IO::Special" | "IO::Pipe"
                if method == "ACCEPTS" && args.len() == 1 =>
            {
                let handle = Value::make_instance(Symbol::intern(class_name), attributes.clone());
                Ok(Value::truth(crate::value::identity::values_identical(
                    &handle, &args[0],
                )))
            }
            "IO::Handle" => self.native_io_handle(attributes, method, args),
            "IO::CatHandle" => {
                // All IO::CatHandle methods mutate read state; the immutable entry
                // is only reached for introspection paths, so run the mutable impl
                // and drop the writeback (callers needing persistence route through
                // the mutable path in methods_instance_ops).
                let (result, _updated) = self.native_io_cathandle_mut(
                    Symbol::intern(class_name),
                    attributes.clone(),
                    method,
                    args,
                    &mut AttrPublisher::detached(),
                )?;
                Ok(result)
            }
            "IO::Special" => self.native_io_special(attributes, method, args),
            "IO::Socket::Async::Listener" => {
                self.native_socket_async_listener(attributes, method, args)
            }
            "IO::Pipe" => self.native_io_pipe(attributes, method, &args),
            "Semaphore" => self.native_semaphore(attributes, method, args),
            // The handle classes' methods are rows (ADR-11276 §9.157).
            class @ ("Lock"
            | "Lock::Async"
            | "Lock::Soft"
            | "Lock::ConditionVariable"
            | "Cancellation"
            | "Tap"
            | "IO::Socket::Async::ListenSocket"
            | "IO::Socket::INET"
            | "IO::Socket::Async"
            | "Proc") => {
                let owners = crate::builtins::method_table::opaque_class_owners(class).unwrap_or(&[]);
                crate::builtins::method_table::invoke_owner(self, owners, method, &args, || {
                    Value::make_instance(Symbol::intern(class_name), attributes.clone())
                })
                .unwrap_or_else(|| {
                    Err(crate::runtime::did_you_mean::method_not_found(method, class_name))
                })
            }
            // The `Systemic` classes' methods are rows (ADR-11276 §9.155).
            class @ ("Distro" | "Kernel" | "Perl" | "Raku" | "Compiler" | "VM") => {
                let owners = crate::builtins::method_table::opaque_class_owners(class)
                    .unwrap_or(&[]);
                crate::builtins::method_table::invoke_owner(self, owners, method, &args, || {
                    Value::make_instance(Symbol::intern(class_name), attributes.clone())
                })
                .or_else(|| {
                    // A method the class does not declare (`raku`) is `Mu`'s.
                    let target = Value::make_instance(Symbol::intern(class_name), attributes.clone());
                    self.default_instance_repr(&target, method, &args)
                })
                .unwrap_or_else(|| {
                    Err(crate::runtime::did_you_mean::method_not_found(method, class_name))
                })
            }
            "Raku::SysConfig" => crate::runtime::native_methods::compiler_config::native_sys_config(method),
            class @ ("Promise" | "Channel") => {
                self.native_promise_channel_payload(attributes, class, method, args)
            }
            "Promise::Vow" => self.native_promise_vow(attributes, method, args),
            "Thread" => self.native_thread(attributes, method),
            "Supply" => {
                let result = self.native_supply(attributes, method, args);
                self.sync_after_synchronous_delivery();
                result
            }
            "Supplier" | "Supplier::Preserving" => {
                let result = self.native_supplier(attributes, method, args);
                self.sync_after_synchronous_delivery();
                result
            }
            "__ScheduledTapPump" => self.native_scheduled_tap_pump(attributes, method, args),
            "__SupplyCollector" => self.native_supply_collector(attributes, method, args),
            "__SupplyQuitForwarder" => self.native_supply_quit_forwarder(attributes, method, args),
            "__SupplyDerive" => self.native_supply_derive(attributes, method, args),
            "__SupplyDeriveMulti" => self.native_supply_derive_multi(attributes, method, args),
            "__ChannelSupply" => self.native_channel_supply(attributes, method, args),
            "__PromiseSupply" => self.native_promise_supply(attributes, method, args),
            "__ElementsSupply" => self.native_elements_supply(attributes, method, args),
            "ThreadPoolScheduler" => self.native_scheduler(attributes, method, args, false),
            "CurrentThreadScheduler" => self.native_scheduler(attributes, method, args, true),
            "FakeScheduler" => self.native_fake_scheduler(attributes, method, args),
            // The encodings' methods are rows (ADR-11276 §9.156).
            class @ ("Encoding::Builtin"
            | "Encoding::Encoder::Builtin"
            | "Encoding::Decoder::Builtin") => {
                let owners = crate::builtins::method_table::opaque_class_owners(class)
                    .unwrap_or(&[]);
                crate::builtins::method_table::invoke_owner(self, owners, method, &args, || {
                    Value::make_instance(Symbol::intern(class_name), attributes.clone())
                })
                .unwrap_or_else(|| {
                    Err(crate::runtime::did_you_mean::method_not_found(method, class_name))
                })
            }
            "IO::Notification::Change" => self
                .try_io_notification_change_method("IO::Notification::Change", attributes, method)
                .unwrap_or_else(|| {
                    Err(RuntimeError::new(format!(
                        "No native method '{}' on 'IO::Notification::Change'",
                        method
                    )))
                }),
            // A class whose instances carry their state (`Proc::Async` and
            // its user subclasses) answers through its rows' owner: a method
            // object of it (`^find_method('start')`, the `nextcallee` after a
            // subclass override) is called here (#21492).
            _ => {
                let target = Value::make_instance(Symbol::intern(class_name), attributes.clone());
                crate::builtins::method_table::carried_state::owners_of(&target)
                    .and_then(|owners| {
                        crate::builtins::method_table::invoke_owner(
                            self,
                            owners,
                            method,
                            &args,
                            || target.clone(),
                        )
                    })
                    .unwrap_or_else(|| {
                        Err(RuntimeError::new(format!(
                            "No native method '{}' on '{}'",
                            method, class_name
                        )))
                    })
            }
        }
    }
}

pub(super) fn supply_delay_seconds(attributes: &AttrMap) -> f64 {
    attributes
        .get("delay_seconds")
        .map(Value::to_f64)
        .filter(|value| value.is_finite() && *value > 0.0)
        .unwrap_or(0.0)
}

pub(super) fn sleep_for_supply_delay(delay_seconds: f64) {
    if delay_seconds > 0.0 {
        crate::thread_compat::sleep(Duration::from_secs_f64(delay_seconds));
    }
}

/// Dispatch a mutable native instance method against the receiver's **live**
/// attribute cell, committing only what the handler actually changed.
///
/// Every mutable native method is a read-modify-write over the attribute map:
/// the handler takes the map by value and hands back the version it wants
/// stored. Committing that with `InstanceAttrs::commit_attrs` *replaces* the
/// map, so a write another thread landed between the read and the commit was
/// silently discarded — two threads on one `Proc::Async` lost `.start`'s
/// `started`/`pid` to a concurrent `.ready`, and the next `.kill` threw
/// `X::Proc::Async::MustBeStarted` (tokuhirom/mutsu#7923). Routing the commit
/// through [`crate::value::InstanceAttrs::commit_attrs_delta`] keeps the keys the handler
/// never touched, so the concurrent write survives.
///
/// The commit is also the handler's *only* publish point unless it asks for
/// another: nothing it writes is visible to another thread until it returns.
/// A handler that wakes a thread mid-flight must therefore publish first,
/// through the [`AttrPublisher`] opened here — see
/// `docs/adr/0095-native-mut-publish-before-wake.md`.
///
/// This is the **only** entry to the mutable native handlers: having one place
/// own the snapshot-dispatch-commit triple is what keeps the lost update from
/// being reintroduced at a fifth call site.
/// Whether the native `class_name.method` can block until another Raku
/// thread runs (`Thread.finish` joins it). Such a call must not hold the
/// receiver's attribute read lock: the other thread may write that very
/// object (`$*THREAD does R` inside a thread whose `.finish` the caller is
/// waiting on), and its write lock would wait on our read lock forever.
/// Callers pass a snapshot of the attributes instead.
///
/// Keyed on the method alone: the joined thread may have reblessed the very
/// receiver (`$*THREAD does R` names it `Thread+{R}` before it seeds the
/// role's attributes), so a class-name test raced with that write and
/// deadlocked the join. A snapshot is only a copy for any other `finish`.
// Cost: O(1).
pub(crate) fn native_method_blocks_on_other_thread(_class_name: &str, method: &str) -> bool {
    method == "finish"
}

impl crate::runtime::io_state::IoState {
    pub(super) fn translate_newlines_for_decode_native(&self, input: &str) -> String {
        match self.newline_mode {
            NewlineMode::Lf => input.to_string(),
            NewlineMode::Cr => input.replace('\r', "\n"),
            NewlineMode::Crlf => input.replace("\r\n", "\n"),
        }
    }
}

impl crate::runtime::io_state::IoState {
    pub(crate) fn supply_chunk_to_bytes(&self, chunk: &Value, encoding_name: &str) -> Vec<u8> {
        let normalized = self
            .find_encoding(encoding_name)
            .map(|e| &*e.name)
            .unwrap_or(encoding_name)
            .to_lowercase();
        match chunk.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if {
                let cn = class_name.resolve();
                crate::runtime::utils::is_buf_or_blob_class(&cn) && cn != "utf16"
            } =>
            {
                crate::value::value_buf::buf_raw_bytes_or_empty(&attributes)
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("utf16") => {
                if let Some(items) = crate::value::value_buf::buf_elems(&attributes) {
                    let use_be = matches!(normalized.as_str(), "utf16be" | "utf-16be");
                    let mut bytes = Vec::with_capacity(items.len() * 2);
                    for item in items.iter() {
                        let unit = match item.view() {
                            ValueView::Int(i) => i as u16,
                            _ => 0u16,
                        };
                        let pair = if use_be {
                            unit.to_be_bytes()
                        } else {
                            unit.to_le_bytes()
                        };
                        bytes.extend_from_slice(&pair);
                    }
                    return bytes;
                }
                Vec::new()
            }
            ValueView::Array(items, ..) => items
                .iter()
                .map(|v| match v.view() {
                    ValueView::Int(i) => i as u8,
                    _ => 0,
                })
                .collect(),
            ValueView::Int(i) => vec![i as u8],
            ValueView::Str(s) => s.as_bytes().to_vec(),
            _ => chunk.to_string_value().into_bytes(),
        }
    }
}
