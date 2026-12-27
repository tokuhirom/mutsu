//! Routing an exception to a region's `CATCH` handler, and finishing one whose
//! handler already ran inline at the throw site (ADR-0072).
//!
//! Split out of `vm_try_catch_ops.rs`, which owns the `TryCatch` opcode itself.

use super::*;

impl Interpreter {
    /// Run `code[begin..end]` as a CATCH or CONTROL handler for `exception`
    /// (`None` for a control signal that has no topic object), recording it
    /// as the exception being handled for the duration of the run. That
    /// record is what `nqp::exception()` reads; every path that runs a handler
    /// body (unwinding, inline at the throw or warn site) goes through here.
    ///
    /// The caller binds the topic in the env. A frame whose routine takes `$_`
    /// as a parameter reads the topic from a slot, so the exception is put
    /// there too while the handler runs.
    // Cost: O(l) plus the handler body, l = `code`'s locals.
    pub(crate) fn run_handler_range(
        &mut self,
        code: &CompiledCode,
        begin: usize,
        end: usize,
        compiled_fns: &CompiledFns,
        exception: Option<Value>,
    ) -> Result<(), RuntimeError> {
        let topic_slots: Vec<(usize, Value)> = match &exception {
            Some(topic) => code
                .locals_sym
                .iter()
                .enumerate()
                .filter(|(_, sym)| **sym == crate::symbol::wk::topic())
                .filter_map(|(slot, _)| {
                    let saved = std::mem::replace(self.locals.get_mut(slot)?, topic.clone());
                    Some((slot, saved))
                })
                .collect(),
            None => Vec::new(),
        };
        self.control
            .handled_exceptions
            .push(exception.unwrap_or(Value::NIL));
        let result = self.run_range(code, begin, end, compiled_fns);
        self.control.handled_exceptions.pop();
        for (slot, saved) in topic_slots {
            self.locals[slot] = saved;
        }
        result
    }

    /// ADR-0072: finish an exception whose CATCH handler already ran inline at
    /// the throw site. The handler body is NOT re-run; only this region's own
    /// disposition (end the region, swallow into `$!`, or keep propagating) is
    /// applied, exactly as the tail of `dispatch_to_catch_handler` would.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn apply_inline_catch_verdict(
        &mut self,
        e: RuntimeError,
        verdict: crate::value::CatchInlineVerdict,
        explicit_catch: bool,
        catch_value: bool,
        traps: bool,
        end: usize,
        saved_depth: usize,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        use crate::value::CatchInlineVerdict as V;
        match verdict {
            // The handler threw (or re-threw): that error replaces the original
            // and propagates past this region, exactly as the non-inline path's
            // `Err(catch_err) => return Err(catch_err)` does.
            V::Rethrown => {
                self.stack.truncate(saved_depth);
                Err(e)
            }
            V::Handled => {
                // Mirror the non-inline path's `set_when_matched(saved_when ||
                // when_handled)`, so an enclosing CATCH region can still see that
                // a nested one handled the exception.
                self.topic_state.set_when_matched(true);
                // A handled exception ends the region with `Nil`, the same value
                // the non-inline path leaves (the compiled CATCH range ends in
                // `LoadNil`). `$!` was already restored to its pre-throw value by
                // the inline runner.
                self.stack.truncate(saved_depth);
                let mut e = e;
                let value = match e.take_catch_inline_payload() {
                    Some(crate::value::CatchInlinePayload::Value(v)) if catch_value => v,
                    _ => Value::NIL,
                };
                self.stack.push(value);
                *ip = end;
                Ok(())
            }
            V::Unhandled => {
                // Nothing matched, so the exception is still live. Publish it in
                // `$!` and dispose of it the way this region would: an explicit
                // CATCH re-throws what it did not handle, and an implicit wrapper
                // around a block that merely *contains* a phaser is not a trap
                // either — only a genuine `try` swallows.
                let err_val = e.exception_value_with_backtrace(|| {
                    e.backtrace()
                        .map(|bt| Self::backtrace_value_from_string_with_runtime(bt, true))
                });
                self.env_mut().assign_error_var(err_val);
                self.stack.truncate(saved_depth);
                if explicit_catch || !traps {
                    return Err(e);
                }
                self.stack.push(Value::NIL);
                *ip = end;
                Ok(())
            }
        }
    }

    /// Route an exception to this region's `CATCH` handler (the bytecode range
    /// `catch_begin..control_begin`) and decide what happens to it afterwards:
    /// handled by a matching `when`/`default`, re-thrown, or swallowed into `$!`.
    ///
    /// Reached both from the ordinary exception path and from a `CONTROL` block
    /// that *declined* an illegal control signal (`next` with no enclosing loop),
    /// which Raku turns into a catchable `X::ControlFlow` here.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn dispatch_to_catch_handler(
        &mut self,
        code: &CompiledCode,
        e: RuntimeError,
        catch_begin: usize,
        control_begin: usize,
        end: usize,
        explicit_catch: bool,
        catch_value: bool,
        traps: bool,
        catch_token: Option<u64>,
        saved_depth: usize,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // ADR-0072: this region's own CATCH handler already ran, INLINE at the
        // throw site, and did not `.resume` — so the exception is unwinding to
        // here only to have the region abandoned. Apply the recorded verdict
        // instead of running the handler a second time.
        if let Some((tag, verdict)) = e.catch_inline_verdict()
            && let Some(token) = catch_token
            && tag <= token
        {
            // A larger token than the stamp's is a region nested inside the
            // stamping one: its handler already ran inline in the same chain
            // and passed the exception on, so it only lets it through.
            if tag < token {
                self.stack.truncate(saved_depth);
                return Err(e);
            }
            let mut e = e;
            e.set_catch_inline_verdict(None);
            return self.apply_inline_catch_verdict(
                e,
                verdict,
                explicit_catch,
                catch_value,
                traps,
                end,
                saved_depth,
                ip,
            );
        }
        // A region that stops no exception was not offered this one.
        if catch_token.is_none() && e.catch_inline_verdict().is_some() {
            self.stack.truncate(saved_depth);
            return Err(e);
        }
        if catch_begin >= control_begin {
            return Err(e);
        }
        self.stack.truncate(saved_depth);
        let err_val = self.caught_exception_value(&e);
        let saved_topic = self.env().get("_").cloned();
        // The CATCH block gets its own `$!`, which starts out `Nil`: inside
        // the handler the exception is the *topic* (`$_`), and the enclosing
        // scope's `$!` has not been written yet. It is only updated below,
        // once the handler is done and the exception turns out to be
        // unhandled (an implicit `try` trap swallows it into `$!`).
        self.env_mut().assign_error_var(Value::NIL);
        self.env_mut().insert("_".to_string(), err_val.clone());
        let saved_when = self.topic_state.when_matched();
        loan_env!(self, topic_state.set_when_matched(false));
        let catch_stack_base = self.stack.len();
        let when_handled = match self.run_handler_range(
            code,
            catch_begin,
            control_begin,
            compiled_fns,
            Some(err_val.clone()),
        ) {
            Ok(()) => self.topic_state.when_matched(),
            // succeed from `when` inside CATCH means exception was handled
            Err(catch_err) if catch_err.is_succeed() => {
                // Truncate values left by default body, then push its result.
                // Ordinary try/CATCH regions deliberately yield Nil; the
                // special-form nqp::handle preserves the handler value.
                self.stack.truncate(catch_stack_base);
                self.stack.push(if catch_value {
                    catch_err.return_value.unwrap_or(Value::NIL)
                } else {
                    Value::NIL
                });
                true
            }
            // .resume called inside CATCH: resume execution after the die
            Err(catch_err) if catch_err.is_resume() => {
                self.stack.truncate(catch_stack_base);
                loan_env!(self, topic_state.set_when_matched(saved_when));
                if let Some(v) = saved_topic {
                    self.env_mut().insert("_".to_string(), v);
                } else {
                    self.env_mut().remove("_");
                }
                // A resumed exception is handled: like any handled one it is
                // left in `$!`.
                self.env_mut().assign_error_var(err_val);
                // Resume from the instruction after die
                if let Some(resume_point) = self.take_resume_ip_for(code) {
                    // Run from the resume point to the end of the try body
                    match self.run_range(code, resume_point, catch_begin, compiled_fns) {
                        Ok(()) => {}
                        // The resumed remainder of the body is still inside
                        // this CATCH's region: a further exception is handled
                        // (and may be resumed) by the same handler.
                        Err(resume_err) if !resume_err.is_resume() => {
                            return self.dispatch_to_catch_handler(
                                code,
                                resume_err,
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
                        Err(resume_err) => return Err(resume_err),
                    }
                }
                *ip = end;
                return Ok(());
            }
            Err(catch_err) => {
                // Left by `next`, `last`, `return`: the exception is dealt with.
                if !Self::is_inline_catchable(&catch_err) {
                    self.env_mut().assign_error_var(err_val);
                }
                return Err(catch_err);
            }
        };
        // Propagate when_handled upward so an enclosing CATCH region
        // can detect that this nested CATCH (e.g., a CATCH inside a
        // CATCH) handled the exception.
        self.topic_state
            .set_when_matched(saved_when || when_handled);
        if let Some(v) = saved_topic {
            self.env_mut().insert("_".to_string(), v);
        } else {
            self.env_mut().remove("_");
        }
        // Handled or not, the exception is published in the enclosing `$!` now
        // that the handler (which saw `Nil`) is done: rakudo's `try` sets `$!`
        // to a handled exception too (#12904). When nothing matched, an
        // explicit CATCH re-throws just below and an implicit `try` trap
        // swallows it with the exception left in `$!`.
        self.env_mut().assign_error_var(err_val);
        // Nothing matched, so the exception is still live. Only a
        // genuine `try` without a CATCH swallows it into `$!`: an
        // explicit CATCH re-throws what it did not handle, and an
        // implicit wrapper around a block that merely *contains* a
        // CATCH/CONTROL phaser is not a trap at all, so
        // `{ die "x"; CONTROL { } }` must propagate.
        if !when_handled && (explicit_catch || !traps) {
            return Err(e);
        }
        *ip = end;
        Ok(())
    }
}
