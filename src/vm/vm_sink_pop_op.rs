//! The sink-context pop (`OpCode::SinkPop`, `SinkPopCall`, `SinkPopKeepProxy`)
//! for a value that may have something to sink.
//!
//! The dispatcher's front (`exec_one_front`'s `exec_sink_pop_at`) answers the
//! common case itself -- a payload-free word (`$i++;`, a sunk comparison) or a
//! built-in scalar (a sunk call that returned a `Str`) sinks to nothing -- and
//! calls this only for the rest. It lives out of line so the dispatcher's
//! frame, which every Raku call holds while its callee runs, does not carry its
//! locals (#9924), and so the common case does not pay the out-of-line group's
//! prologue that the whole arm used to sit behind.

use super::*;

impl Interpreter {
    /// Whether dropping `val` in sink context certainly does nothing: the
    /// question the generic op and a compiled body (`SOp::Sink`) share, so
    /// that the two cannot disagree on what a dropped value may still do.
    /// `false` only means that the full op has to look. `user_sink` as in
    /// [`OpCode::SinkPop`].
    // Cost: O(1); O(d) once per class for the `sink` lookup, d = MRO depth.
    pub(super) fn sinks_to_nothing(&mut self, val: &Value, user_sink: bool) -> bool {
        // A plain Array or Hash (no composed role, so no `sink` of its
        // own): it is no Proxy, Failure, Proc, Seq or LazyList, and has no
        // class `sink` method. The common case is a sunk `@a.push(...)`,
        // which hands back the array itself.
        if match val.view() {
            ValueView::Array(node, _) => !node.composition.is_composed(),
            ValueView::Hash(node) => !node.composition.is_composed(),
            _ => false,
        } {
            return true;
        }
        // A plain object, unless its class has a `sink` of its own (or
        // answers one through `^find_method`), or it is a `Proc` or a
        // `Failure`, which the op may throw for. The common case is a sunk
        // fluent call (`$o.setKey($k);` hands back `self`).
        val.plain_instance_class().is_some_and(|class| {
            !crate::runtime::native_methods::is_proc_object(val, class)
                && !crate::value::failure_class::is_failure_class(class)
                && (!user_sink
                    || (!self.has_user_method_of(class, crate::sym!("sink"))
                        && !self.user_find_method_declares(val)))
        })
    }

    // Cost: O(1) for a plain value; O(k) when a lazy list or untouched Seq
    // is drained, k = elements; O(d) for a `user_sink` instance, d = MRO
    // depth; with a user `sink` method, plus its call and the drain of any
    // by-name caller write it recorded (O(1) when none).
    //
    // `SinkPopCall`: as `SinkPop(false, true)`, plus O(1) to resolve the
    // callee when the value has a user `sink` method.
    // `SinkPopKeepProxy`: as `SinkPop`, without the Proxy FETCH.
    #[inline(never)]
    pub(super) fn exec_sink_pop_op(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        self.sync_source_line(code, *ip);
        // `sink_call`: the callee of a `SinkPopCall`, whose value may
        // still be spared by `sink_call_may_explode` -- asked only once
        // a value that would explode is in hand, as the question costs
        // a by-name callee lookup and almost every sunk call returns a
        // value that sinks to nothing.
        // `$c();`: what the code object answers is sunk out of its container.
        let calls_code_object = matches!(&code.ops[*ip], OpCode::SinkPopCall(name_idx)
            if crate::vm::vm_value_helpers::const_str(code, *name_idx).starts_with(['$', '&']));
        let (user_sink, may_explode_failure, sink_call) = match &code.ops[*ip] {
            OpCode::SinkPop(user_sink, may_explode_failure)
            | OpCode::SinkPopKeepProxy(user_sink, may_explode_failure) => {
                (*user_sink, *may_explode_failure, None)
            }
            OpCode::SinkPopCall(name_idx) if calls_code_object => {
                let callee = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                if !self.unwrap_sunk_code_call_result(code, callee) {
                    self.stack.pop();
                    *ip += 1;
                    return Ok(());
                }
                (true, true, Some(*name_idx))
            }
            OpCode::SinkPopCall(name_idx) => (
                self.sunk_call_result_runs_sink(code, *ip, *name_idx),
                true,
                Some(*name_idx),
            ),
            _ => unreachable!(),
        };
        if let Some(val) = self.stack.pop() {
            // A word with no payload (`$i++;`, a sunk comparison)
            // has nothing to sink: none of the cases below applies.
            if val.is_payload_free_word() {
                *ip += 1;
                return Ok(());
            }
            if self.sinks_to_nothing(&val, user_sink) {
                *ip += 1;
                return Ok(());
            }
            // A Proxy in sink context is FETCHed, as Rakudo decontainerizes
            // it (`$obj.rw-accessor;` runs the FETCH, which may die).
            // Not for `SinkPopCall`: `f() = 1` on an `is rw` routine
            // sinks the assignment, which runs STORE alone. Not for the
            // Proxy object `.VAR` hands back (#15893).
            let val = if val.is_proxy_value()
                && !val.is_proxy_var_object()
                && (calls_code_object || matches!(code.ops[*ip], OpCode::SinkPop(..)))
            {
                self.auto_fetch_proxy(&val)?
            } else {
                val
            };
            // A bare statement value whose class defines its own `sink`
            // method invokes it in sink context (Raku semantics:
            // `class C { method sink {...} }; C.new;` runs the sink).
            // Gated on:
            //  - `user_sink` (compile-time): the value is a fresh rvalue
            //    (method call / term), not a bare variable or function
            //    return that Raku keeps container-wrapped (mutsu decont's
            //    those before SinkPop, losing the distinction);
            //  - a user-defined `sink` method, so built-in / container
            //    sink behavior is untouched;
            //  - the class has no `STORE` method (a STORE class is itself
            //    a container — Raku sinks the container, not the inner;
            //    sink.t "we don't sink the result of thing().=method").
            // TODO: a normal (non-`is rw`) sub returning a fresh instance
            // should also sink it; that needs first-class container
            // identity to tell an `is rw` (container) return from a plain
            // one. Until then function-call returns are conservatively
            // not auto-sunk.
            // A `but`/`does` role mixin is a `ValueView::Mixin`, not an
            // `Instance`, so the class lookup below never saw one and a
            // composed `method sink` was silently skipped
            // (`(1) does R;` ran nothing). The composition is dispatched
            // through the role-aware path instead; the `STORE` exemption
            // applies to the wrapped class exactly as it does to a bare
            // instance.
            // A composed aggregate sinks through its roles (#21224).
            let val = if user_sink {
                Self::aggregate_current_view(&val).unwrap_or(val)
            } else {
                val
            };
            let mixin_sink = user_sink
                && val.is_mixin_value()
                && !matches!(val.view(), ValueView::Mixin(inner, _)
                    if matches!(inner.view(), ValueView::Instance { class_name, .. }
                        if self.has_user_method(class_name.as_str(), "STORE")))
                && self.types.mixin_composes_method(&val, "sink");
            // The object under a mixin whose roles have no `sink`.
            let mixed_over = match val.view() {
                ValueView::Mixin(inner, _) if user_sink && !mixin_sink => Some(Value::clone(inner)),
                _ => None,
            };
            let object = mixed_over.as_ref().unwrap_or(&val);
            // A lazy Match answers its class without the view, which
            // would force its materialization.
            let instance_class = if !user_sink || mixin_sink {
                None
            } else if val.is_lazy_match_value() {
                Some(val.match_dispatch_class())
            } else {
                object
                    .plain_instance_class()
                    .map(|class_name| class_name.as_str())
            };
            let sink_class = instance_class.filter(|cn| {
                self.has_user_method(cn, "sink") && !self.has_user_method(cn, "STORE")
            });
            if mixin_sink {
                // Same captured-outer writeback as the class arm below:
                // the doc idiom `($b + 1) does role { method sink { $b++
                // } }` mutates a caller lexical from inside sink.
                let sunk = self.dispatch_mixin_method_call(&val, "sink", Vec::new());
                self.apply_pending_caller_var_writeback(code);
                sunk.transpose()?;
                *ip += 1;
                return Ok(());
            }
            // A type whose `^find_method` answers `sink` (no declared
            // `sink` method): the sunk value asks the metaobject, as
            // any method call does (#16331).
            if user_sink
                && sink_class.is_none()
                && !mixin_sink
                && self.user_find_method_declares(&val)
                && let ValueView::Instance { class_name, .. } = val.view()
                && !self.has_user_method(class_name.as_str(), "STORE")
            {
                let sunk = self.try_user_find_method_dispatch(&val, "sink", &[]);
                self.apply_pending_caller_var_writeback(code);
                sunk.transpose()?;
                *ip += 1;
                return Ok(());
            }
            if let Some(cn) = sink_class {
                let attrs = match object.view() {
                    ValueView::Instance { attributes, .. } => attributes.to_map(),
                    _ => AttrMap::new(),
                };
                // `sink` can mutate a captured-outer caller lexical
                // (`my @reg; method sink { @reg.push(...) }`): a
                // captured-and-mutated lexical is a shared cell the slot
                // already observes, and a by-name write the return merge
                // recorded for this frame is drained here as an ordinary
                // method call drains it (same as CallDefined).
                let sunk =
                    self.vm_run_instance_method(cn, attrs, "sink", Vec::new(), Some(val.clone()));
                self.apply_pending_caller_var_writeback(code);
                sunk?;
                *ip += 1;
                return Ok(());
            }
            // A lazy Match is none of the kinds below, and viewing it
            // would force its materialization: sinking it does nothing.
            if val.is_lazy_match_value() {
                *ip += 1;
                return Ok(());
            }
            // Only a LazyList or a Seq takes the arms below that need
            // the payload, so anything else skips the `view()` decode
            // (two tag probes) and goes straight to the Failure/Proc tail.
            let lazy_payload = val.is_lazy_list_value() || val.holds_seq_body();
            match lazy_payload.then(|| val.view()) {
                // A `.cache`-returned view is a cached, re-iterable list;
                // sinking it is a no-op and must NOT drain the underlying
                // source (e.g. `(my $l = $cat.lines).cache;` keeps the cat
                // unread). A `$s = SEQ` scalar assignment itemized this
                // value (`LazyList::itemized`) — raku's `sink` never
                // forces an itemized Scalar, only a genuinely bare Seq
                // (measured: `my $s = (gather die)[]; $s;` lives). A bare
                // lazy Seq still drains below. A lazy `@`-array is an
                // Array, whose `sink` is a no-op too: sinking
                // `my @a = 1..*; @a.unshift(0);` must not force the
                // infinite list (#10846).
                Some(ValueView::LazyList(list))
                    if list.is_cached_no_sink() || (list.is_itemized() && !calls_code_object) => {}
                Some(ValueView::LazyList(list)) => {
                    if !self.sink_lazy_pipe_in_gather(
                        &list,
                        &val,
                        (code.ops.as_ptr() as usize, *ip),
                    )? {
                        self.force_lazy_list_vm(&list)?;
                    }
                }
                Some(ValueView::Seq(body)) if body.needs_touch() => {
                    // Sinking a not-yet-read Seq source must drain it
                    // so that side effects (read position, .eof for
                    // an IO::Handle.lines source) are observable.
                    let body = std::sync::Arc::clone(&body);
                    self.sink_seq_body(&body)?;
                }
                Some(ValueView::HyperSeq(body) | ValueView::RaceSeq(body)) => {
                    if body.is_hyper_stage() {
                        let body = std::sync::Arc::clone(&body);
                        self.sink_seq_body(&body)?;
                    }
                }
                _ => {
                    // Sinking an unhandled Failure throws (Raku behavior) —
                    // except inside a regex `{ ... }` code block, whose
                    // statements rakudo compiles as wanted, not sunk: a
                    // stored Failure there stays soft (only a DESTROY-time
                    // warning), e.g. Cro's generated route matcher relies
                    // on the Failure reaching the signature-bind check.
                    // Also except a bare container read (`may_explode_failure
                    // == false`): Raku's optimizer never actually sinks a
                    // pure variable mention (the "Useless use of ... in sink
                    // context" case), so reaching it here must not
                    // retroactively explode a Failure that was created
                    // without `use fatal` in effect (`t/failure-fatal-mode-
                    // creation-time.t`) — Raku decides a Failure's fate at
                    // *construction* time, not at every later mention.
                    //
                    // Under `use fatal` (and so inside a `try`) the value of a
                    // statement call is sunk through its container too: a
                    // closure that hands back a variable holding an unhandled
                    // Failure (`dies-ok { $failure }`) throws.
                    let sunk_failure = if self.module.lexical_fatal_mode {
                        val.deref_container()
                    } else {
                        val.clone()
                    };
                    if !self.regex_state.in_regex_code_block
                        && may_explode_failure
                        && let Some(err) = self.failure_to_runtime_error_if_unhandled(&sunk_failure)
                        && self.sink_call_may_explode(code, sink_call)
                    {
                        match self.throw_failed_control(&sunk_failure, false) {
                            Some(thrown) => thrown?,
                            None => return Err(err),
                        }
                    }
                    // Deliberately no `unhandled_failure_in_list_for_fatal`
                    // descent here — see the identical note on
                    // `OpCode::ThrowIfFailure` above: the ambient
                    // `self.module.fatal_mode` at this sink can be the
                    // *caller's* restored state, not the state the
                    // sunk list's elements were actually produced
                    // under, and `.map`/`.grep`'s own native loop
                    // already enforces `use fatal` at the correct,
                    // per-element time.
                    // Sinking an unsuccessful Proc (non-zero exitcode, or killed
                    // by a signal) throws X::Proc::Unsuccessful
                    if may_explode_failure
                        && let Some(err) =
                            crate::runtime::native_methods::proc_unsuccessful_sink_error(&val)
                        && self.sink_call_may_explode(code, sink_call)
                    {
                        return Err(err);
                    }
                }
            }
        }
        *ip += 1;
        Ok(())
    }
}
