use super::*;
use crate::opcode::WhenMatcherKind;

// The topic match of a `when` clause, split out of `vm_given_when_ops.rs`
// (which runs the clause around it), which is over the 500-line guideline.

impl Interpreter {
    /// The topic a `when` clause matches: the compiled topic slot when the
    /// chunk has one (a `for` loop keeps its element there while the env's
    /// `_` may still hold the caller's topic), else the env's `$_`, read
    /// through a `given $x` cell (#19585).
    // Cost: O(1) amortized (the `_` slot lookup is one hash probe).
    pub(super) fn when_topic(&self, code: &CompiledCode) -> Value {
        let topic = self
            .find_topic_local_slot(code)
            .map(|slot| self.locals[slot].clone())
            .or_else(|| self.env().get_sym(crate::symbol::wk::topic()).cloned())
            .unwrap_or(Value::NIL);
        if topic.is_container_ref() {
            topic.deref_container()
        } else {
            topic
        }
    }

    /// Whether the topic matches a `when` clause's (non-Bool) condition
    /// `cond_val`: a Whatever, a callable called with the topic, or a
    /// smartmatch. A Bool condition never gets here (`exec_when_op`).
    // Cost: O(1) for the topic (`when_topic`), plus the smartmatch or the
    // callable's call.
    pub(super) fn when_condition_matches(
        &mut self,
        code: &CompiledCode,
        cond_val: &Value,
        matcher_kind: WhenMatcherKind,
    ) -> Result<bool, RuntimeError> {
        let topic_snapshot = self.when_topic(code);
        let matches = self.when_topic_matches(topic_snapshot, cond_val, matcher_kind)?;
        // What code and `:my` of a regex wrote is in the slots for the body.
        self.drain_pending_local_updates_after_call(code);
        Ok(matches)
    }

    /// The test of a flattened ladder's clause (`OpCode::WhenTest`, ADR-22515
    /// D2): the matcher on the stack against the topic in `slot`, as
    /// `exec_when_op` decides a clause, leaving a `Bool`.
    // Cost: O(1) plus the smartmatch.
    pub(super) fn exec_when_test_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        matcher_kind: WhenMatcherKind,
        keep_falsy: bool,
    ) -> Result<(), RuntimeError> {
        let cond_val = self.stack.pop().unwrap_or(Value::NIL);
        let topic = self.locals[slot as usize].clone();
        let topic = if topic.is_container_ref() {
            topic.deref_container()
        } else {
            topic
        };
        let matches = match cond_val.view() {
            ValueView::Bool(b) => {
                if topic.is_proxy_value() {
                    self.fetch_proxy_operand(topic)?;
                }
                b
            }
            _ => self.when_topic_matches(topic, &cond_val, matcher_kind)?,
        };
        self.drain_pending_local_updates_after_call(code);
        if keep_falsy && !matches {
            self.stack.push(super::vm_given_when_ops::when_falsy_value(
                matcher_kind,
                &cond_val,
            ));
        }
        self.stack
            .push(if matches { Value::TRUE } else { Value::FALSE });
        Ok(())
    }

    /// [`Self::when_condition_matches`] for a topic already read.
    // Cost: O(1) plus the smartmatch or the callable's call.
    fn when_topic_matches(
        &mut self,
        topic_snapshot: Value,
        cond_val: &Value,
        matcher_kind: WhenMatcherKind,
    ) -> Result<bool, RuntimeError> {
        // `when 2` on an `Int` topic: `Int.ACCEPTS` of a plain `Int` is `==`,
        // and the topic check below has nothing to say about an `Int`. Answer it without the general smartmatch.
        if matcher_kind == WhenMatcherKind::Literal
            && let (ValueView::Int(want), ValueView::Int(have)) =
                (cond_val.view(), topic_snapshot.view())
        {
            return Ok(want == have);
        }

        self.refuse_mu_topic(&topic_snapshot, cond_val)?;
        // `when *` always matches. `*` is the Whatever value; a `Num` Inf
        // (`when Inf`) is an ordinary number and smartmatches numerically:
        // `given 25.0 { when Inf { ... } }` took the branch (Avro).
        let matches = if matches!(cond_val.view(), ValueView::Whatever) {
            true
        } else {
            // A `for` loop keeps its topic in a local slot on the optimized
            // path, while the shared env's `_` may still contain the caller's
            // topic. Postfix `when` must match the current loop element (for
            // example `$_ = lookup($_) when Str`), so prefer the compiled
            // topic slot when one is present.
            // A `Proxy` topic (a block parameter bound to an `is rw` result) is
            // read by value, as the plain `~~` operator reads it.
            let topic = self.fetch_proxy_operand(topic_snapshot)?;
            match cond_val.view() {
                // A named regex is matched, not called: its signature is that of a
                // method, which takes no argument.
                ValueView::Sub(_)
                | ValueView::Routine {
                    is_regex: false, ..
                } => {
                    let (_params, param_defs) = self.callable_signature(cond_val);
                    if !param_defs.is_empty() {
                        let mut positional_required = 0usize;
                        let mut positional_total = 0usize;
                        for pd in &param_defs {
                            if pd.named || pd.is_invocant {
                                continue;
                            }
                            if pd.slurpy || pd.double_slurpy || pd.onearg {
                                positional_total = positional_total.max(1);
                                continue;
                            }
                            positional_total += 1;
                            if pd.required || (!pd.optional_marker && pd.default.is_none()) {
                                positional_required += 1;
                            }
                        }
                        if positional_required > 1 {
                            return Err(RuntimeError::new(
                                "when condition Callable with arity > 1 is not allowed",
                            ));
                        }
                        let call_args = if positional_total == 0 {
                            vec![]
                        } else {
                            vec![topic.clone()]
                        };
                        self.vm_call_sub_value(cond_val.clone(), call_args)
                            .map(|v| v.truthy())?
                    } else {
                        // Builtin/proto callables without explicit signature metadata:
                        // keep smartmatch behavior.
                        self.vm_try_smart_match(&topic, cond_val)?
                    }
                }
                _ => self.vm_try_smart_match(&topic, cond_val)?,
            }
        };
        Ok(matches)
    }
}
