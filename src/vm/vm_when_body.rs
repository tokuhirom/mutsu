//! The body of a matched `when` clause (`OpCode::When`), run on a fresh
//! match or re-entered where a suspended lazy-gather pull stopped (#20566).

use super::*;

impl Interpreter {
    /// Run the matched `when` body `[run_start, end)` of the op at `*ip` and
    /// settle the clause: raise the succeed signal with its value, or, for a
    /// `proceed` or the postfix `STMT when COND` form, push the value and
    /// continue after the clause.
    // Cost: O(1) plus the body.
    pub(super) fn exec_when_body(
        &mut self,
        code: &CompiledCode,
        run_start: usize,
        end: usize,
        statement_modifier: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let when_ip = *ip;
        let mut did_proceed = false;
        // ADR-0052 §2.1: the clause's value lives in exactly one place. The
        // body's own stack range starts here, so the value is taken (not
        // peeked) from above this base and the range is drained — a body
        // whose tail statement produced nothing must NOT hand the enclosing
        // frame's stack top out as the clause's value, which the old
        // `stack.last()` peek did (`say "A: ", (given 2 { when 2 { my $x =
        // 5 } })` answered `"A: "`).
        let stack_base = self.stack.len();
        if run_start != when_ip + 1 {
            // Re-entered: the operand stack the body had when it suspended.
            self.resume_body_stack();
        }
        // `STMT when COND` is a plain conditional: a `succeed` in it needs an
        // enclosing clause.
        let clause =
            (!statement_modifier).then(crate::runtime::when_clause_depth::WhenClauseGuard::new);
        let run =
            self.as_resumable_construct(|vm| vm.run_range(code, run_start, end, compiled_fns));
        drop(clause);
        match run {
            Ok(()) => {}
            // A coroutine suspension, not an exit: park where the body goes
            // on (#20566).
            Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                match self.park_clause_gather_suspend(code, when_ip, end, e, stack_base) {
                    Ok(e) => return Err(e),
                    Err(e) => {
                        loan_env!(self, topic_state.set_when_matched(true));
                        return Err(e);
                    }
                }
            }
            // A postfix `STMT when COND` is not a `when` clause (Rakudo
            // lowers it to a plain conditional), so it must NOT consume a
            // `proceed`: the signal keeps unwinding to the nearest real
            // `when` clause. Record the match first, exactly as the
            // catch-all arm below does for any other control signal.
            Err(e) if e.is_proceed() && statement_modifier => {
                loan_env!(self, topic_state.set_when_matched(true));
                return Err(e);
            }
            Err(e) if e.is_proceed() => {
                did_proceed = true;
            }
            // `STMT when COND` is no clause: a `succeed` goes on to one.
            Err(e) if e.is_any_succeed() => {
                loan_env!(self, topic_state.set_when_matched(true));
                return Err(if statement_modifier {
                    e
                } else {
                    e.into_clause_succeed()
                });
            }
            // The `when` matched, so record the match before propagating any
            // other control signal (e.g. an is_return produced by `done`
            // inside the block). Otherwise a `when` body that exits via a
            // control flow signal would lose the fact that it matched.
            Err(e) => {
                loan_env!(self, topic_state.set_when_matched(true));
                return Err(e);
            }
        }
        if !did_proceed {
            if statement_modifier {
                // `STMT when COND` is a plain conditional, not a
                // `when` clause. A matching body completes normally; it
                // must not raise the succeed signal that unwinds a real
                // `when` clause. Preserve the body's value on the normal
                // expression stack, just as an ordinary conditional does.
                let last = if self.stack.len() > stack_base {
                    self.stack.pop().unwrap_or(Value::NIL)
                } else {
                    Value::NIL
                };
                self.stack.truncate(stack_base);
                self.stack.push(last);
            } else {
                loan_env!(self, topic_state.set_when_matched(true));
                let last = if self.stack.len() > stack_base {
                    self.stack.pop().unwrap_or(Value::NIL)
                } else {
                    Value::NIL
                };
                self.stack.truncate(stack_base);
                let mut sig = RuntimeError::succeed_signal();
                sig.return_value = Some(last);
                sig.set_container_ref(self.take_container_ref_for(code));
                return Err(sig);
            }
        } else {
            // `proceed`: the clause did not produce a value, so fall through
            // to the next statement without one. The barrier that catches
            // the ensuing control flow already truncates, but drain here too
            // so the ordinary (non-`proceed`) path stays the only one that
            // pushes.
            self.stack.truncate(stack_base);
            self.stack.push(Value::NIL);
        }
        *ip = end;
        Ok(())
    }
}
