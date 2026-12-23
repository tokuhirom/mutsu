use super::*;

impl Interpreter {
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_try_catch_op(
        &mut self,
        code: &CompiledCode,
        catch_start: u32,
        control_start: u32,
        body_end: u32,
        explicit_catch: bool,
        catch_value: bool,
        resume_safe: bool,
        control_handles_take: bool,
        is_bare_block: bool,
        drops_marks: bool,
        traps: bool,
        decay_failure: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Reset any leftover resume_ip from previous exception handling so a
        // later .resume cannot accidentally jump into a sibling scope.
        let saved_resume_ip = self.resume_ip.take();
        // A genuine bare block `{ ...; CATCH { } }` is a Raku callframe: push an
        // anonymous frame so a backtrace captured while running the protected
        // body (and visible inside the CATCH handler) includes this block. The
        // restore truncates on every exit path — Ok or Err — so it is
        // exception-safe and also reclaims frames a nested bare block leaked.
        let routine_base = self.routine_stack_len();
        if is_bare_block {
            let call_line = self.current_source_line();
            let call_file = self.executing_source_file_sym();
            self.push_block_routine_with_location(
                self.current_package_sym(),
                crate::sym!(""),
                call_line,
                call_file,
                // An inlined bare block belongs to its enclosing routine.
                None,
            );
        }
        // A genuine `try` block implicitly turns on `use fatal` for its whole
        // lexical scope (body and CATCH/CONTROL handlers alike) — an unhandled
        // Failure sunk anywhere inside it throws immediately instead of staying
        // a soft value, per raku-doc/doc/Language/exceptions.rakudoc's `try
        // blocks` section. `traps` distinguishes a real `try` from the implicit
        // TryCatch wrapper the compiler adds around any block that merely
        // *contains* a CATCH/CONTROL phaser (that wrapper is not `try` itself
        // and must not turn on fatal).
        //
        // Both channels are set (#11391). `lexical_fatal_mode` is what the
        // store/sink explosion checks read; it is reset at every routine entry
        // to the callee's own compile-time state, so a Failure a routine
        // *called* from the try stores or sinks stays soft, as in rakudo,
        // where `try` fatalizes only the calls written in its own body.
        // `fatal_mode` stays dynamic: a `.map`/`.grep` Seq built by a called
        // routine still captures it (`SeqSource::MapGrep::fatal`).
        let saved_fatal_mode = self.module.fatal_mode;
        let saved_lexical_fatal_mode = self.module.lexical_fatal_mode;
        if traps {
            self.module.fatal_mode = true;
            self.module.lexical_fatal_mode = true;
        }
        // ADR-0041 §9: a BEGIN-time region opened inside the protected body
        // (`constant X = die ...`, `BEGIN { die }`) never reaches its closing
        // opcode when the body throws. Unlike `check_phaser_depth`, a leaked
        // region keeps sub declarations rolled out of the registry, so close
        // any it left open before the handler resumes ordinary execution.
        let begin_time_base = self.control.begin_time_hidden.len() as u32;
        // A `quietly` region opened inside the protected body is closed by a
        // plain `WarnSuppressPop` on its straight-through path only, so an
        // error escaping it (`try { quietly { die } }`) would leave warnings
        // suppressed for the rest of the process. `quietly` nests lexically
        // inside this region, so the suppression state on every exit equals
        // the state on entry.
        let warn_suppression_base = self.io.warn_suppression_mark();
        // A mark of a name the enclosing scope has readonly already stays.
        let own_marks: Vec<Symbol> = if drops_marks {
            code.block_range_facts(*ip, body_end as usize)
                .marked_decls
                .iter()
                .copied()
                .filter(|sym| !self.lexicals.is_readonly_sym(*sym))
                .collect()
        } else {
            Vec::new()
        };
        let result = self.exec_try_catch_op_inner(
            code,
            catch_start,
            control_start,
            body_end,
            explicit_catch,
            catch_value,
            resume_safe,
            control_handles_take,
            traps,
            decay_failure,
            ip,
            compiled_fns,
        );
        self.begin_time_unwind_to(begin_time_base);
        for sym in own_marks {
            self.lexicals.unmark_readonly_sym(sym);
        }
        self.io.restore_warn_suppression(warn_suppression_base);
        if traps {
            self.module.fatal_mode = saved_fatal_mode;
            self.module.lexical_fatal_mode = saved_lexical_fatal_mode;
        }
        if is_bare_block {
            self.truncate_routine_stack(routine_base);
        }
        // Restore the outer resume_ip so an outer .resume sees the right
        // point. When the inner block escaped with an error (e.g. rethrow
        // of CX::Warn), keep the inner resume_ip so an outer handler can
        // resume at the original call site.
        if result.is_ok() {
            self.resume_ip = saved_resume_ip;
        }
        result
    }

    // Cost: O(1) plus the body. A CONTROL or resume-capable CATCH region shares
    // one owned copy of the enclosing `CompiledCode` (c = ops + constants) and
    // `CompiledFns` (f entries), taken the first time: O(c + f) once per code
    // object / table version, O(1) after.
    #[allow(clippy::too_many_arguments)]
    fn exec_try_catch_op_inner(
        &mut self,
        code: &CompiledCode,
        catch_start: u32,
        control_start: u32,
        body_end: u32,
        explicit_catch: bool,
        catch_value: bool,
        resume_safe: bool,
        control_handles_take: bool,
        traps: bool,
        decay_failure: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let saved_depth = self.stack.len();
        let let_mark = self.control.let_saves_len();
        let try_ip = *ip;
        let body_start = try_ip + 1;
        // A lazy-gather pull that suspended inside this body re-enters here:
        // continue where it stopped instead of replaying the body.
        let run_start = match self.async_state.take_try_catch_gather_resume(code, try_ip) {
            Some(at) => {
                // A parked `await` resuming here gets this body's operand
                // stack back (ADR-19820 §2); a `gather` resume has none.
                self.resume_body_stack();
                at
            }
            None => body_start,
        };
        let catch_begin = catch_start as usize;
        let control_begin = control_start as usize;
        let end = body_end as usize;
        let has_control = control_begin < end;
        let control_token = if has_control {
            // Register this CONTROL handler so a `warn` raised deep inside the
            // protected body (on the Rust call stack, several frames down) can
            // find it. A `resume_safe` handler carries its own bytecode +
            // function table so `builtin_warn` can run it INLINE at the raise
            // site and resume the deep computation, instead of unwinding the
            // Rust stack (which would lose every frame between the warn and
            // here). The depth invariant `control_handlers.len() ==
            // control_handler_depth` is preserved so the innermost handler is
            // always `control_handlers.last()`.
            self.control.catch_handler_seq += 1;
            let token = self.control.catch_handler_seq;
            self.push_control_handler(
                code,
                (try_ip, control_begin, end),
                resume_safe,
                control_handles_take,
                token,
                compiled_fns,
            );
            Some(token)
        } else {
            None
        };
        // ADR-0072: register this region as an exception-absorbing boundary for
        // the duration of the protected body. Any region that would *stop* an
        // exception from reaching an outer CATCH — one with its own CATCH block,
        // or a genuine `try` — pushes an entry, even when it cannot resume, so a
        // deep throw never skips a nearer handler in favour of a resuming one
        // further out. Only a resume-capable CATCH carries the bytecode needed to
        // run inline; everything else is a cheap blocking marker.
        let has_catch = catch_begin < control_begin;
        let registers_catch = has_catch || traps;
        let catch_token = if registers_catch {
            self.control.catch_handler_seq += 1;
            let token = self.control.catch_handler_seq;
            self.push_catch_handler(
                code,
                try_ip,
                token,
                (has_catch && explicit_catch).then_some((catch_begin, control_begin)),
                compiled_fns,
            );
            Some(token)
        } else {
            None
        };
        // Saved so a `succeed` this try absorbs (below) can reset the flag:
        // an enclosing `given`'s body breaks early on `when_matched()` after
        // every statement, and without the reset it would wrongly treat a
        // `when` this `try` already caught as its OWN match and end early too
        // (`given 5 { try { when 5 { ... } }; say "after" }` must still run
        // `say "after"`).
        let saved_when_matched = self.topic_state.when_matched();
        // Guard the protected body with a panic->X:: boundary so an internal
        // Rust panic (overflow/OOB/unwrap) raised anywhere inside it becomes a
        // catchable exception routed to the CATCH handler, instead of crashing.
        // The protected body resumes exactly from `ForLoopResumeState::TryCatch`,
        // so a parked `await` in it may unwind through this region.
        let body_result = self.as_resumable_construct(|vm| {
            vm.run_range_guarded(code, run_start, catch_begin, compiled_fns)
        });
        // A genuine `try` *evaluates* its value, so a `Proxy` the body produced
        // is FETCHed inside the protected region: a throwing FETCH is caught
        // here and the `try` yields Nil, exactly as rakudo does. The container
        // itself still survives an untroubled FETCH -- in raku
        // `my $p := try proxy-returning(); $p.VAR.^name` is `Proxy` -- so the
        // probe discards its value and leaves the `Proxy` on the stack.
        //
        // Before #7748 an `is rw` routine FETCHed its `Proxy` return at the
        // call, which hid the need for this: with the container now reaching
        // the caller, `(try dying-fetch-proxy()).defined` would otherwise
        // FETCH *outside* the `try` and escape it.
        let body_result = body_result.and_then(|()| {
            if traps
                && self.stack.len() > saved_depth
                && let Some(top) = self.stack.last()
                && top.is_proxy_value()
            {
                let probe = top.clone();
                self.auto_fetch_proxy(&probe)?;
            }
            Ok(())
        });
        if has_control {
            self.control.control_handler_depth -= 1;
            self.control.control_handlers.pop();
        }
        if catch_token.is_some() {
            self.control.catch_handlers.pop();
        }
        match body_result {
            // A lazy-gather take-limit suspension is not an exception: CATCH
            // never sees it and the region does not end (#9585).
            // A parked `await` is not an exception either (ADR-19820 §2).
            Err(e)
                if crate::vm::vm_try_catch_gather::is_gather_take_limit_signal(&e)
                    || Self::is_await_park(&e) =>
            {
                let body_stack = self.suspended_body_stack(&e, code, saved_depth);
                Err(self.park_try_catch_gather_suspend(code, try_ip, catch_begin, e, body_stack))
            }
            // `fail` lexically inside a routine returns a Failure from that
            // routine: it is a return, not an exception, so a block's CATCH
            // does not see it (`sub f { CATCH {...}; fail "x" }` is a Failure,
            // as is a `fail` in a closure called through a routine holding a
            // CATCH). Only `try`, which is fatal, and `use fatal` turn it into
            // the exception CATCH handles, and so does a `fail` with no routine
            // to return from (`{ fail "x"; CATCH {...} }` in a mainline).
            // (A CONTROL block, which would see
            // it as the `CX::Return` it is, keeps the older routing.)
            Err(e)
                if e.is_fail()
                    && !traps
                    && control_begin >= end
                    && !self.module.fatal_mode
                    && !self.module.lexical_fatal_mode
                    && self.fail_returns_past_catch(&e) =>
            {
                self.control.discard_let_saves(let_mark);
                Err(e)
            }
            Ok(()) => {
                // A `try`/implicit-CATCH region is a block, so it owns the
                // `let`/`temp` saves its body recorded: `temp` restores here and
                // `let` restores when the body produced an undefined value
                // (#7646). A routine body carrying a `CATCH` phaser is compiled
                // as exactly this region, so without it such a body never
                // resolved its saves at all. When the body left no value on the
                // stack there is nothing to judge failure by, so it counts as a
                // successful exit (`temp` still restores).
                if self.stack.len() > saved_depth {
                    let body_value = self.stack.last().cloned().unwrap_or(Value::NIL);
                    self.resolve_frame_let_saves(let_mark, &body_value);
                } else {
                    self.resolve_let_saves_on_success(let_mark, true);
                }
                // A `try` that completes normally but yields a soft Failure value
                // (e.g. the result of an expression that returned a Failure rather
                // than throwing) handles that Failure: its value is now "caught",
                // so subsequent uses must not re-throw the stored exception. Per
                // Raku semantics `$!` is then set to that Failure's exception.
                // A successful try with a non-Failure result resets `$!` to `Nil`
                // (rakudo's RakuAST frontend, the oracle; the legacy frontend
                // left the `Any` type object, which is what mutsu used to do).
                // Only a *live* Failure is caught here. One that something
                // already handled (`$f.defined`, `$f.Bool`, ...) is an ordinary
                // value by then, so `try` has nothing to catch and `$!` must
                // stay undefined — raku agrees, and `Test.rakumod`'s `lives-ok`
                // is `try { $code(); }`, so treating a handled Failure as caught
                // reported every such block as *died*.
                // All of it is `try`'s doing: a block that merely holds a
                // `CATCH`/`CONTROL` leaves `$!` and its value alone (#23153).
                let mut failure_exception = None;
                if traps
                    && let Some(top) = self.stack.last()
                    && crate::value::failure_class::is_failure_value(top)
                    && !top.is_failure_handled()
                {
                    top.mark_failure_handled();
                    if let ValueView::Instance { attributes, .. } = top.view()
                        && let Some(exc) = attributes.as_map().get(crate::sym!("exception"))
                    {
                        failure_exception = Some(exc.clone());
                    }
                }
                // `my $x = try %*UNDECLARED`: the Failure this `try` caught is
                // not the declaration's value (rakudo leaves `Any`). A Failure
                // that was already handled is an ordinary value the `try`
                // answers (`my $s = try { $handled }` is that Failure, #18604).
                if decay_failure
                    && failure_exception.is_some()
                    && self
                        .stack
                        .last()
                        .is_some_and(crate::value::failure_class::is_failure_value)
                {
                    self.stack.pop();
                    self.stack.push(Value::NIL);
                }
                // A `try` with a CATCH of its own leaves the error to it, and
                // `$!` as it was.
                if traps && (!explicit_catch || failure_exception.is_some()) {
                    self.env_mut()
                        .insert("!".to_string(), failure_exception.unwrap_or(Value::NIL));
                }
                *ip = end;
                Ok(())
            }
            Err(e) if e.is_return() => {
                // A `return` raised by this region's own CATCH handler is not
                // offered to its CONTROL block.
                let raised_by_own_catch =
                    catch_token.is_some() && e.raised_by_catch() == catch_token;
                if control_begin < end && !raised_by_own_catch {
                    self.stack.truncate(saved_depth);
                    let saved_topic = self.env().get("_").cloned();
                    let signal_topic = Self::control_signal_topic_value(&e);
                    if let Some(topic) = signal_topic.clone() {
                        self.env_mut().insert("_".to_string(), topic);
                    }
                    let saved_when = self.topic_state.when_matched();
                    loan_env!(self, topic_state.set_when_matched(false));
                    let control_result = self.run_handler_range(
                        code,
                        control_begin,
                        end,
                        compiled_fns,
                        signal_topic,
                    );
                    // A CONTROL block always *runs*, but — exactly like the
                    // last/next/warn/etc. arm below — it only **handles** the
                    // return when a `when`/`default` inside it matched.
                    // Unconditionally absorbing every `return` that merely
                    // passed through a CONTROL block's scope (regardless of
                    // whether anything in it matched) silently turned every
                    // such `return`'s value into Nil.
                    let handled = match &control_result {
                        Ok(()) => self.topic_state.when_matched(),
                        Err(control_err) => control_err.is_succeed(),
                    };
                    loan_env!(self, topic_state.set_when_matched(saved_when));
                    if let Some(v) = saved_topic {
                        self.env_mut().insert("_".to_string(), v);
                    } else {
                        self.env_mut().remove("_");
                    }
                    if let Err(control_err) = control_result
                        && !control_err.is_succeed()
                    {
                        return Err(control_err);
                    }
                    if handled {
                        self.control.discard_let_saves(let_mark);
                        self.stack.truncate(saved_depth);
                        self.stack.push(Value::NIL);
                        *ip = end;
                        return Ok(());
                    }
                    // Not handled: fall through to the same treatment as "no
                    // CONTROL block at all" below.
                }
                // A live `return` — one whose captured target routine
                // frame (or, for an untargeted one, ANY enclosing
                // routine) is still on the dynamic call stack — must
                // keep propagating past this `try`/CATCH untouched:
                // `try` is not a return boundary. But when the target
                // has already exited (its call frame is gone and never
                // coming back), it can NEVER be caught by unwinding
                // further — it is dead right now, not merely still in
                // flight — so convert it into a real, catchable
                // `X::ControlFlow::Return` here and route it through
                // this try's own CATCH exactly like any other
                // exception (matching raku: the nearest enclosing
                // `CATCH` sees `X::ControlFlow::Return`). Without this,
                // a dead return silently blew straight past every
                // `try`/CATCH boundary on its way out — see
                // `Interpreter::return_target_is_live`'s doc comment.
                let is_dead = match e.return_target_callable_id() {
                    Some(target_id) => !self.return_target_is_live(target_id),
                    None => self.routine_stack().is_empty(),
                };
                if is_dead {
                    loan_env!(self, restore_let_saves(let_mark));
                    self.apply_pending_rw_writeback(code);
                    self.dispatch_to_catch_handler(
                        code,
                        self.dead_return_error(),
                        catch_begin,
                        control_begin,
                        end,
                        explicit_catch,
                        catch_value,
                        traps,
                        catch_token,
                        saved_depth,
                        ip,
                        compiled_fns,
                    )
                } else {
                    self.control.discard_let_saves(let_mark);
                    Err(e)
                }
            }
            // A `when`/`default` succeed with nothing closer inside this
            // `try`'s own body to catch it, AND no `CONTROL` block that might
            // want to observe it (`roast/S04-exception-handlers/control.t`:
            // `{ succeed; CONTROL { when CX::Succeed { ... } } }` must still
            // reach the CONTROL block below, not be absorbed here), is
            // absorbed HERE, exactly like a bare block: `given 5 { try {
            // when 5 { "x" } }; say "after" }` still runs `say "after"` in
            // real Raku — the succeed never reaches the outer `given`
            // because `try` is the nearer boundary, taking precedence over
            // it the same way a bare block does. Deliberately its own arm,
            // ahead of (and no longer part of) the "control signals
            // propagate through try" arm below: `succeed` is not an
            // exception (`is_exceptional_block_exit` already treats it as an
            // ordinary completion), so absent a CONTROL block it is not
            // routed through this try's CATCH either — it simply ends the
            // try, like a normal fall-off.
            Err(e) if e.is_succeed() && control_begin >= end => {
                self.control.discard_let_saves(let_mark);
                self.stack.truncate(saved_depth);
                loan_env!(self, topic_state.set_when_matched(saved_when_matched));
                *ip = end;
                Ok(())
            }
            Err(e)
                if e.return_value.is_some()
                    && !e.is_succeed()
                    && !e.is_warn()
                    && !e.is_take()
                    && !e.is_emit() =>
            {
                self.control.discard_let_saves(let_mark);
                Err(e)
            }
            // Control signals (warn, last, next, redo, etc.) without a CONTROL
            // block must propagate up — `try` alone does not catch them. A
            // `succeed` with no CONTROL block never reaches here (the
            // dedicated arm above already returned).
            Err(e)
                if (e.is_last()
                    || e.is_next()
                    || e.is_redo()
                    || e.is_proceed()
                    || e.is_warn()
                    || e.is_take()
                    || e.is_emit()
                    || e.is_done()
                    || e.is_react_done()
                    || e.is_resume()
                    || e.is_supply_body_done())
                    // ...except a loop-control signal raised with no construct
                    // to act on. There is nothing further up that would consume
                    // it, so passing it through makes `X::ControlFlow`
                    // uncatchable (`runtime/loop_handler_depth.rs`).
                    && !e.is_illegal_control()
                    && control_begin >= end =>
            {
                self.control.discard_let_saves(let_mark);
                Err(e)
            }
            // A `succeed` (or another control signal) WITH a CONTROL block
            // present always runs that CONTROL block, exactly like
            // last/next/warn/etc. -- `{ succeed; CONTROL { when CX::Succeed
            // { ... } } }` must observe `CX::Succeed`, not have it silently
            // absorbed as a plain `try` fall-off.
            Err(e)
                if (e.is_last()
                    || e.is_next()
                    || e.is_redo()
                    || e.is_proceed()
                    || e.is_succeed()
                    || e.is_warn()
                    || e.is_take()
                    || e.is_emit()
                    || e.is_done()
                    || e.is_react_done()
                    || e.is_supply_body_done())
                    && control_begin < end =>
            {
                self.control.discard_let_saves(let_mark);
                self.stack.truncate(saved_depth);
                let saved_topic = self.env().get("_").cloned();
                let saved_when = self.topic_state.when_matched();
                let mut pending_err = e;
                // A CONTROL block always *runs*, but it only **handles** the
                // signal when a `when`/`default` inside it matched — the same
                // rule the CATCH arm applies via `when_matched()`. A block that
                // matched nothing leaves the signal live, so
                // `next; CONTROL { }` still reports "next without loop
                // construct" the way rakudo does.
                let mut handled = true;
                loop {
                    // #9469: a resume-capable CONTROL handler already ran INLINE
                    // at the raise site and did not resume. Apply the verdict it
                    // stamped instead of running any handler a second time: the
                    // stamping region takes the verdict, every region nested
                    // inside it declined on the way out.
                    if let Some(token) = control_token
                        && let Some((tag, verdict)) = pending_err.catch_inline_verdict()
                        && tag <= token
                    {
                        if tag == token && verdict == crate::value::CatchInlineVerdict::Handled {
                            pending_err.set_catch_inline_verdict(None);
                            // The handler ran on an env reconstruction of this
                            // frame and flushed its writes to env. A raise in
                            // this same frame (`"a" ~ Any`) returned straight
                            // here with no call boundary to copy them into the
                            // live slots, so do it now.
                            self.reconcile_caller_after_internal_dispatch(
                                code as *const CompiledCode as usize,
                            );
                        } else {
                            handled = false;
                        }
                        break;
                    }
                    let signal_topic = Self::control_signal_topic_value(&pending_err);
                    if let Some(topic) = signal_topic.clone() {
                        self.env_mut().insert("_".to_string(), topic);
                    }
                    loan_env!(self, topic_state.set_when_matched(false));
                    let control_result = self.run_handler_range(
                        code,
                        control_begin,
                        end,
                        compiled_fns,
                        signal_topic,
                    );
                    let next_resume = match control_result {
                        Ok(()) => {
                            handled = self.topic_state.when_matched();
                            None
                        }
                        Err(ref ce) if ce.is_succeed() => None,
                        // Re-throwing a CX::Warn from CONTROL acts like the
                        // default warn handler: print to stderr and resume.
                        Err(ce) if ce.is_warn() => {
                            if !self.io.warning_suppressed() {
                                self.write_warn_to_stderr(&ce.message);
                            }
                            self.take_resume_ip_for(code)
                        }
                        Err(ce) if ce.is_resume() => {
                            let _ = ce;
                            self.take_resume_ip_for(code)
                        }
                        Err(ce) => {
                            loan_env!(self, topic_state.set_when_matched(saved_when));
                            if let Some(v) = saved_topic {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                            return Err(ce);
                        }
                    };
                    match next_resume {
                        None => break,
                        Some(resume_point) => {
                            loan_env!(self, topic_state.set_when_matched(saved_when));
                            if let Some(v) = saved_topic.clone() {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                            // A resumable *warn* raised mid-expression (e.g. a Nil
                            // coercion: `Nil.ords`, `Nil.Int`) carries the value
                            // the suspended call should evaluate to. The stack was
                            // truncated to the block base above, so push that value
                            // back so execution continues from the call site with
                            // the call's result in place. Gate strictly on `is_warn`:
                            // other control signals (take/emit/done) also carry a
                            // `return_value` for their own machinery, which must NOT
                            // land on the Interpreter operand stack here.
                            if pending_err.is_warn()
                                && let Some(rv) = pending_err.return_value.take()
                            {
                                self.stack.push(rv);
                            }
                            if let Some(token) = control_token {
                                self.push_control_handler(
                                    code,
                                    (try_ip, control_begin, end),
                                    resume_safe,
                                    control_handles_take,
                                    token,
                                    compiled_fns,
                                );
                            }
                            // ADR-0072: the resumed body is still this region's
                            // protected body, so re-register the catch boundary
                            // for it exactly as the control handler is above.
                            if let Some(token) = catch_token {
                                self.push_catch_handler(
                                    code,
                                    try_ip,
                                    token,
                                    (catch_begin < control_begin && explicit_catch)
                                        .then_some((catch_begin, control_begin)),
                                    compiled_fns,
                                );
                            }
                            let body_result =
                                self.run_range(code, resume_point, catch_begin, compiled_fns);
                            if catch_token.is_some() {
                                self.control.catch_handlers.pop();
                            }
                            if has_control {
                                self.control.control_handler_depth -= 1;
                                self.control.control_handlers.pop();
                            }
                            match body_result {
                                Ok(()) => {
                                    *ip = end;
                                    return Ok(());
                                }
                                Err(new_err)
                                    if new_err.is_last()
                                        || new_err.is_next()
                                        || new_err.is_redo()
                                        || new_err.is_proceed()
                                        || new_err.is_succeed()
                                        || new_err.is_warn()
                                        || new_err.is_take()
                                        || new_err.is_emit()
                                        || new_err.is_done()
                                        || new_err.is_react_done()
                                        || new_err.is_supply_body_done() =>
                                {
                                    pending_err = new_err;
                                    continue;
                                }
                                Err(new_err) if crate::vm::vm_try_catch_gather::is_gather_take_limit_signal(&new_err) => {
                                    return Err(self.park_try_catch_gather_suspend(
                                        code,
                                        try_ip,
                                        catch_begin,
                                        new_err,
                                        Vec::new(),
                                    ));
                                }
                                Err(new_err) => return Err(new_err),
                            }
                        }
                    }
                }
                loan_env!(self, topic_state.set_when_matched(saved_when));
                if let Some(v) = saved_topic {
                    self.env_mut().insert("_".to_string(), v);
                } else {
                    self.env_mut().remove("_");
                }
                if !handled {
                    // The CONTROL block declined: the signal continues exactly
                    // as if this block had no CONTROL at all. An *illegal*
                    // loop-control signal has nothing further up to consume it,
                    // so it goes to this region's CATCH handler, which is where
                    // Raku's catchable `X::ControlFlow` comes from.
                    if pending_err.is_illegal_control() {
                        return self.dispatch_to_catch_handler(
                            code,
                            pending_err,
                            catch_begin,
                            control_begin,
                            end,
                            explicit_catch,
                            catch_value,
                            traps,
                            catch_token,
                            saved_depth,
                            ip,
                            compiled_fns,
                        );
                    }
                    return Err(pending_err);
                }
                // ADR-0052 Slice 1: the CONTROL block ran as its own statement
                // range from `saved_depth`, and a `when`/`default` that matched
                // inside it abandoned that range mid-way, leaving the clause's
                // value behind. Drop it and yield the single value this op's
                // consumer expects — the same normalization the `is_return`
                // branch above and the CATCH handler already perform. Without
                // it `my $x = do { last; CONTROL { when CX::Last { 7 } } }` was
                // `7`; raku says `Any`.
                self.stack.truncate(saved_depth);
                self.stack.push(Value::NIL);
                // A control signal a `when`/`default` in CONTROL matched is
                // HANDLED, so the region completed normally -- exactly like the
                // `Ok(())` arm above, which resets `$!` to `Nil`.
                // Leaving `$!` at its pre-region value made
                // `try { CONTROL { default { } }; next }` report whatever error
                // the *previous* statement had left there; raku says `Nil`
                // (pin: t/implicit-catch-wrapper-does-not-trap.t).
                self.env_mut().assign_error_var(Value::NIL);
                *ip = end;
                Ok(())
            }
            Err(e) => {
                // Exception — restore let saves
                loan_env!(self, restore_let_saves(let_mark));
                // The restore wrote the saved values back into `env` only and
                // recorded each restored name precisely (`restore_let_value`); drain
                // it so this frame's slots refresh.
                self.apply_pending_rw_writeback(code);
                self.dispatch_to_catch_handler(
                    code,
                    e,
                    catch_begin,
                    control_begin,
                    end,
                    explicit_catch,
                    catch_value,
                    traps,
                    catch_token,
                    saved_depth,
                    ip,
                    compiled_fns,
                )
            }
        }
    }

    /// ADR-0072: register a region as an exception-absorbing boundary for its
    /// protected body. `catch_range` is the region's `CATCH` op range, `None`
    /// for a `try` with no `CATCH` (a blocking marker the throw site cannot
    /// run inline).
    // Cost: O(1), plus O(c + f) the first time a code object (c = ops +
    // constants) or function-table version (f entries) installs a handler.
    fn push_catch_handler(
        &mut self,
        code: &CompiledCode,
        try_ip: usize,
        token: u64,
        catch_range: Option<(usize, usize)>,
        compiled_fns: &CompiledFns,
    ) {
        let handler = catch_range.map(|(catch_begin, control_begin)| crate::vm::CatchHandlerCode {
            code: code.shared_snapshot(),
            catch_begin,
            control_begin,
            compiled_fns: self.shared_fns_snapshot(compiled_fns),
        });
        let installing_scope = catch_range.and_then(|_| match &code.ops[try_ip] {
            OpCode::TryCatch {
                visible_locals,
                reflective_catch: true,
                ..
            } => Some(crate::vm::HandlerInstallScope {
                base: self.locals.base(),
                depth: self.call_frames.len(),
                env: self.env().clone(),
                visible_locals: visible_locals.clone(),
                reflective_names: true,
            }),
            _ => None,
        });
        self.push_catch_handler_entry(token, handler, installing_scope);
    }

    fn push_catch_handler_entry(
        &mut self,
        token: u64,
        handler: Option<crate::vm::CatchHandlerCode>,
        installing_scope: Option<crate::vm::HandlerInstallScope>,
    ) {
        let return_target = handler
            .as_ref()
            .and_then(|_| self.catch_handler_return_target());
        self.control
            .catch_handlers
            .push(crate::vm::CatchHandlerEntry {
                token,
                installing_code: self.current_code,
                installing_base: self.locals.base(),
                installing_call_depth: self.call_frames.len(),
                installing_scope,
                installing_routine_depth: self.routine_stack_len(),
                installing_method_depth: self.types.method_class_depth(),
                return_target,
                installing_package: self.current_package_sym(),
                installing_readonly_journal: self.lexicals.readonly_undo.borrow().len(),
                handler,
                nesting_level: self.control.nested_run_frames.len(),
            });
    }

    /// ADR-0072: register a boundary that catches every exception raised
    /// below it by other means than a `CATCH` block (a LEAVE queue guard), so
    /// the inline handler chain stops there. The caller pops it.
    // Cost: O(1).
    pub(crate) fn push_catch_marker(&mut self) {
        self.control.catch_handler_seq += 1;
        let token = self.control.catch_handler_seq;
        self.push_catch_handler_entry(token, None, None);
    }

    /// Run `f` behind a catch marker ([`Self::push_catch_marker`]): for Rust
    /// code that calls user code and handles its failure itself, so no
    /// `CATCH` outside runs for an exception that never reaches it.
    // Cost: O(1) plus `f`.
    pub(crate) fn with_catch_marker<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        self.push_catch_marker();
        let r = f(self);
        self.control.catch_handlers.pop();
        r
    }

    /// Whether the `fail` signal `e` reaching a CATCH region of `code` is a
    /// return from a routine that is still running, which the CATCH must let
    /// through. A closure stamps the routine its `fail` leaves on the way out
    /// (`vm_closure_dispatch`); an unstamped one returns from a routine when
    /// the `fail` keyword raised it lexically inside one. A `fail` from a
    /// `where` block or another construct run outside any routine stays
    /// catchable.
    // TODO: the routine form `fail(...)` in an expression and `.fail` raise
    // through the builtins, which do not know whether their caller lies in a
    // routine, so a CATCH beside them still catches them (rakudo returns).
    // Cost: O(r) for a stamped signal, r = routine-stack depth; O(1) otherwise.
    fn fail_returns_past_catch(&self, e: &RuntimeError) -> bool {
        match e.fail_target_callable_id() {
            Some(target) => self.return_target_is_live(target),
            None => e.fail_in_routine_body(),
        }
    }
}
