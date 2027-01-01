use super::*;
use crate::opcode::FailureValue;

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
        control_offers: crate::opcode::ControlOffers,
        is_bare_block: bool,
        traps: bool,
        failure_value: FailureValue,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.settle_resumed_error();
        let keeps_failure = Self::try_keeps_failure(code, *ip);
        let region = self.open_try_region(traps && !keeps_failure, is_bare_block);
        let result = self.exec_try_catch_op_inner(
            code,
            catch_start,
            control_start,
            body_end,
            explicit_catch,
            catch_value,
            resume_safe,
            control_offers,
            traps,
            failure_value,
            ip,
            compiled_fns,
        );
        self.close_try_region(region, result.is_ok());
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
        control_offers: crate::opcode::ControlOffers,
        traps: bool,
        failure_value: FailureValue,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let saved_depth = self.stack.len();
        let let_mark = self.control.let_saves_len();
        let store_marks = self.mark_ctx.flags.get();
        let try_ip = *ip;
        let keeps_failure = Self::try_keeps_failure(code, try_ip);
        let body_start = try_ip + 1;
        // A lazy-gather pull that suspended inside this body re-enters here:
        // continue where it stopped instead of replaying the body.
        let run_start = match self.async_state.take_try_catch_gather_resume(code, try_ip) {
            Some(at) => {
                // A parked `await` resuming here gets this body's operand
                // stack back (ADR-19820 §2); a `gather` resume has none.
                self.resume_body_stack();
                self.resume_region_saves();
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
            let token = self.control.reserve_region_tokens();
            self.push_control_handler(
                code,
                (try_ip, control_begin, end),
                resume_safe,
                control_offers,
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
        // A block that holds only a `CONTROL` stops no exception.
        let registers_catch = (has_catch && explicit_catch) || traps;
        let catch_token = if registers_catch {
            let token = match control_token {
                Some(control) => crate::runtime::control_state::catch_token_beside(control),
                None => {
                    self.control.catch_handler_seq += 1;
                    self.control.catch_handler_seq
                }
            };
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
        // `$x := die` marks the store of a bind that never happens; the next
        // store is another one's.
        if body_result.is_err() {
            self.mark_ctx.flags.set(store_marks);
        }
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
        // What a handler of this region raises leaves the region: neither its
        // `CATCH` nor its `CONTROL` sees it. Only a `try` without a `CATCH` of
        // its own stops an exception from its `CONTROL`.
        let raised_by_own_handler = |e: &RuntimeError| {
            (catch_token.is_some() && e.raised_by_catch() == catch_token)
                || (control_token.is_some() && e.raised_by_control() == control_token)
        };
        let stops_own_errors = traps && !explicit_catch;
        // A handler left by a control signal, or one that resumed, may have
        // the exception of this scope's `$!`.
        if catch_token.is_some()
            && let Some(caught) = self.control.take_caught_by(catch_token)
            && match &body_result {
                Ok(()) => true,
                Err(e) => e.raised_by_catch() == catch_token,
            }
        {
            self.env_mut().assign_error_var(caught);
        }
        // `fail` is a `return` of a Failure, and a `CONTROL` sees it as one.
        if let Err(e) = &body_result
            && e.is_fail()
            && has_control
            && (!traps || keeps_failure)
            && !self.module.fatal_mode
            && !self.module.lexical_fatal_mode
            && !raised_by_own_handler(e)
        {
            match self.offer_return_to_control(code, e, (control_begin, end), compiled_fns) {
                ReturnOffer::Declined => {}
                ReturnOffer::Handled => {
                    self.control.discard_let_saves(let_mark);
                    self.stack.truncate(saved_depth);
                    self.stack.push(Value::NIL);
                    *ip = end;
                    return Ok(());
                }
                ReturnOffer::Raised(raised) => return Err(raised),
            }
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
                Err(self.park_saving_region(code, try_ip..catch_begin, e, body_stack, let_mark))
            }
            // `fail` lexically inside a routine returns a Failure from that
            // routine: it is a return, not an exception, so a block's CATCH
            // does not see it (`sub f { CATCH {...}; fail "x" }` is a Failure,
            // as is a `fail` in a closure called through a routine holding a
            // CATCH). `use fatal` and the block of a `try`, which is fatal, turn
            // the `fail` written in them into the exception CATCH handles; the
            // compiler has done that. `try fail "x"` has no block, and the
            // method `.fail` returns in any case. A `fail` with no routine to
            // return from (`{ fail "x"; CATCH {...} }` in a mainline) is an
            // exception as well.
            // A CONTROL block has seen it by now, and declined it.
            Err(e) if e.is_fail() && self.fail_returns_past_catch(&e, code) => {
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
                let failure_exception = (failure_value != FailureValue::Kept)
                    .then(|| self.stack.last().and_then(Self::catch_live_failure))
                    .flatten();
                // `my $x = try %*UNDECLARED`: the Failure this `try` caught is
                // not the declaration's value (rakudo leaves `Any`). A Failure
                // that was already handled is an ordinary value the `try`
                // answers (`my $s = try { $handled }` is that Failure, #18604).
                if failure_value == FailureValue::Decays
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
                if control_begin < end && !raised_by_own_handler(&e) {
                    self.stack.truncate(saved_depth);
                    match self.offer_return_to_control(code, &e, (control_begin, end), compiled_fns)
                    {
                        ReturnOffer::Raised(raised)
                            if stops_own_errors
                                && !super::vm_try_region::signal_passes_try(&raised) =>
                        {
                            return self.dispatch_to_catch_handler(
                                code,
                                raised,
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
                        ReturnOffer::Raised(raised) => return Err(raised),
                        ReturnOffer::Handled => {
                            self.control.discard_let_saves(let_mark);
                            self.stack.truncate(saved_depth);
                            self.stack.push(Value::NIL);
                            *ip = end;
                            return Ok(());
                        }
                        ReturnOffer::Declined => {}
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
                let is_dead = match e.return_target() {
                    Some(target) => !self.return_target_is_live(target),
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
            Err(e)
                if raised_by_own_handler(&e)
                    && (super::vm_try_region::signal_passes_try(&e)
                        || e.is_return()
                        || !stops_own_errors) =>
            {
                loan_env!(self, restore_let_saves(let_mark));
                self.apply_pending_rw_writeback(code);
                Err(e)
            }
            // A `when`/`default` clause with nothing closer inside this region
            // to end ends the region, exactly like a bare block: `given 5 { try
            // { when 5 { "x" } }; say "after" }` still runs the `say`. It is an
            // ordinary completion, so neither CATCH nor CONTROL sees it; only
            // the statement `succeed` (`Control::SucceedCall`) is offered to a
            // CONTROL block (roast S04-exception-handlers/control.t).
            Err(mut e) if e.is_succeed() => {
                // The region's value is the clause's, as `do { when ... }`'s is.
                let value = self.take_succeed_value(&mut e, code);
                // The region puts no environment back, so the container of its own
                // `$x` must not be written under an outer `$x`'s name.
                self.topic_state.container_ref_var = self
                    .topic_state
                    .container_ref_var
                    .take()
                    .filter(|(name, slot, _)| {
                        let outermost = name.with_str(|n| code.locals.iter().position(|l| l == n));
                        slot.is_none_or(|slot| outermost == Some(slot as usize))
                    });
                let value = value.unwrap_or(Value::NIL);
                self.resolve_frame_let_saves(let_mark, &value);
                self.stack.truncate(saved_depth);
                self.stack.push(value);
                loan_env!(self, topic_state.set_when_matched(saved_when_matched));
                *ip = end;
                Ok(())
            }
            Err(e)
                if e.return_value.is_some()
                    && !e.is_any_succeed()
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
                if super::vm_try_region::signal_passes_try(&e)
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
                    || e.is_any_succeed()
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
                    let signal_topic = self.control_signal_topic(&pending_err);
                    if let Some(topic) = signal_topic.clone() {
                        self.env_mut().insert("_".to_string(), topic);
                    }
                    loan_env!(self, topic_state.set_when_matched(false));
                    let resumes_at_site = pending_err.is_proceed()
                        || pending_err.is_any_succeed()
                        || pending_err.is_done()
                        || pending_err.is_react_done();
                    let raise_site = self
                        .take_control_raise_site(code)
                        .filter(|_| resumes_at_site);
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
                        Err(ref ce) if ce.is_resume() => {
                            raise_site.or_else(|| self.take_resume_ip_for(code))
                        }
                        Err(ce) => {
                            loan_env!(self, topic_state.set_when_matched(saved_when));
                            if let Some(v) = saved_topic {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                            if stops_own_errors && !super::vm_try_region::signal_passes_try(&ce) {
                                return self.dispatch_to_catch_handler(
                                    code,
                                    ce,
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
                                    control_offers,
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
                            let body_result = self.run_resumed_range(
                                code,
                                resume_point,
                                catch_begin,
                                compiled_fns,
                            );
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
                                        || new_err.is_any_succeed()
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

    /// Run a region's `CONTROL` range for `signal`, a `return` or a `fail`.
    ///
    /// The block always runs, but it only handles the signal when a `when` or
    /// `default` in it matched, as for every other control signal.
    // Cost: O(1) plus the handler.
    fn offer_return_to_control(
        &mut self,
        code: &CompiledCode,
        signal: &RuntimeError,
        (control_begin, end): (usize, usize),
        compiled_fns: &CompiledFns,
    ) -> ReturnOffer {
        let saved_topic = self.env().get("_").cloned();
        let signal_topic = self.control_signal_topic(signal);
        if let Some(topic) = signal_topic.clone() {
            self.env_mut().insert("_".to_string(), topic);
        }
        let saved_when = self.topic_state.when_matched();
        loan_env!(self, topic_state.set_when_matched(false));
        let result = self.run_handler_range(code, control_begin, end, compiled_fns, signal_topic);
        let matched = self.topic_state.when_matched();
        loan_env!(self, topic_state.set_when_matched(saved_when));
        if let Some(v) = saved_topic {
            self.env_mut().insert("_".to_string(), v);
        } else {
            self.env_mut().remove("_");
        }
        match result {
            Ok(()) if matched => ReturnOffer::Handled,
            Ok(()) => ReturnOffer::Declined,
            Err(e) if e.is_succeed() => ReturnOffer::Handled,
            Err(e) => ReturnOffer::Raised(e),
        }
    }

    /// Whether the region at `at` is a `try` whose block says `no fatal`.
    // Cost: O(1).
    fn try_keeps_failure(code: &CompiledCode, at: usize) -> bool {
        matches!(
            code.ops.get(at),
            Some(OpCode::TryCatch {
                traps: true,
                failure_value: crate::opcode::FailureValue::Kept,
                ..
            })
        )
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
                reflective_catch,
                ..
            } if *reflective_catch || self.names_hide_each_other(code, visible_locals) => {
                Some(crate::vm::HandlerInstallScope {
                    base: self.locals.base(),
                    depth: self.call_frames.len(),
                    env: self.env().clone(),
                    visible_locals: visible_locals.clone(),
                    reflective_names: true,
                })
            }
            _ => None,
        });
        self.push_catch_handler_entry(token, handler, installing_scope);
    }

    /// Whether a block below a region may declare a name that means another
    /// variable at the region itself (`visible`, its compile-time view): a
    /// handler that runs at the throw then needs the region's own names.
    // Cost: O(1) when two locals of the chunk share a name, else O(v), v =
    // names of the view.
    pub(crate) fn names_hide_each_other(
        &self,
        code: &CompiledCode,
        visible: &[(Symbol, Option<u32>)],
    ) -> bool {
        code.has_dup_named_locals
            || visible
                .iter()
                .any(|&(name, slot)| slot.is_none() && self.env().contains_key_sym(name))
    }

    pub(super) fn push_catch_handler_entry(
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
    /// In a block of its own (`code`) the target is the one the block recorded
    /// when it was called: that routine may have ended.
    // Cost: O(r) for a stamped signal or a called block, r = routine-stack
    // depth; O(1) otherwise.
    fn fail_returns_past_catch(&self, e: &RuntimeError, code: &CompiledCode) -> bool {
        if let Some(target) = e.fail_target() {
            return self.return_target_is_live(target);
        }
        if !e.fail_in_routine_body() {
            return false;
        }
        if code.is_routine {
            return true;
        }
        match crate::runtime::return_target::return_target_in_env(self.env()) {
            Some(target) => self.return_target_is_live(target),
            None => self.routine_stack().iter().any(|frame| !frame.is_block),
        }
    }

    /// Whether `e` is a `return` or a `fail` on its way out of a block to a
    /// routine that is still running. A `supply` whose code raises it does not
    /// quit: the routine is left. Once the routine has ended, the supply quits.
    // Cost: O(r), r = routine-stack depth.
    pub(crate) fn leaves_running_routine(&self, e: &RuntimeError) -> bool {
        if e.is_return() {
            return e
                .return_target()
                .is_none_or(|target| self.return_target_is_live(target));
        }
        self.is_fail_to_live_routine(e)
    }

    /// Whether `e` is a `fail` on its way out of a block to a routine that is
    /// still running.
    // Cost: O(r), r = routine-stack depth.
    pub(crate) fn is_fail_to_live_routine(&self, e: &RuntimeError) -> bool {
        e.is_fail()
            && e.fail_target()
                .is_some_and(|target| self.return_target_is_live(target))
    }
}

/// What a `CONTROL` block did with a `return` or a `fail`.
enum ReturnOffer {
    Handled,
    Declined,
    /// The block raised something of its own.
    Raised(RuntimeError),
}
