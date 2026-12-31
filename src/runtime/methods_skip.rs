use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// Read counts before dispatch except when the original argument type
    /// decides between candidates. Slip.skip reads its count in the row.
    // Cost: O(1) for a deferred read, otherwise as read_method_counts.
    pub(crate) fn method_counts(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if method == crate::sym!("skip") && matches!(target.deref_container().view(), ValueView::Slip(_)) {
            return Ok(None);
        }
        self.read_method_counts(target, method, args)
    }

    /// Slip's one-argument candidate narrows the invocant. An inherited
    /// candidate that matches the argument without coercion narrows the
    /// argument instead, so neither wins. A coercion alone loses to Slip.
    // Cost: O(m), m = size of the argument type's MRO.
    fn check_slip_skip(&mut self, arg: &Value) -> Result<(), RuntimeError> {
        let arg = arg.deref_container();
        let signature = if self.type_matches_value("Int", &arg) {
            "Int(Any) $n"
        } else if self.type_matches_value("Whatever", &arg) {
            "Whatever $"
        } else if self.type_matches_value("Callable:D", &arg) {
            "Callable:D $w"
        } else {
            return Ok(());
        };
        let name = super::types::diagnostic_type_name(&arg);
        Err(super::method_ambiguity::ambiguous_call_error(
            &format!("skip(Slip: {name})"),
            &format!("\n  ($:: {signature}, *%_)\n  (Slip:D $:: $, *%_)"),
        ))
    }

    /// Dispatch the "skip" method.
    ///
    /// Cost: O(r + s), r = elements produced, s = skip/produce specs, on an
    /// Array, a List or a reified Seq (the invocant is borrowed and only the
    /// produced spans are cloned); O(e), e = elements, on any other list-like.
    pub(crate) fn dispatch_skip_method(
        &mut self,
        target: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let args = if matches!(target.view(), ValueView::Slip(_)) {
            if let [arg] = args.as_slice() {
                self.check_slip_skip(arg)?;
            }
            self.read_method_counts(&target, crate::sym!("skip"), &args)?.unwrap_or(args)
        } else {
            args
        };
        // Consumption is handled centrally, before dispatch reaches here
        // (ADR-0034 §2.3: `.skip` is a consuming method AND one of the two
        // that burns a single read even on a body built already-`Reified` —
        // the `call_method_with_values` guard's `reify_or_consume_seq_target`
        // already claimed that and would have thrown `X::Seq::Consumed` if
        // it was already spent).
        // `@a.skip(n)` reads `@a` as the Seq is read, so it has the elements a
        // later `push` added.
        if args.len() <= 1
            && matches!(target.view(), ValueView::Array(_, kind) if kind.is_real_array())
            && let Some(from) = match args.first().map(Value::view) {
                None => Some(1),
                Some(ValueView::Int(n)) => Some(n.max(0) as usize),
                _ => None,
            }
            && !crate::value::shaped_array::shaped_array_has_rows(&target)
        {
            return Ok(Value::seq_list_gen(
                crate::value::ListGen::window(target.deitemize_element(), from, None),
                true,
            ));
        }
        // `$date.skip("l")`: a count that is no number is refused whatever is
        // skipped.
        args.iter()
            .filter(|count| count.is_str_value())
            .try_for_each(crate::runtime::utils::check_str_numeric)?;
        // The skip/produce specs are resolved against the length alone and
        // turned into index spans; only the produced items are cloned out of
        // the borrowed invocant at the end.
        let target = crate::value::container_read::read_operand(target);
        let len = crate::runtime::utils::list_items_len(&target);
        let collect_spans = |spans: &[(usize, usize)]| {
            Value::seq(crate::runtime::utils::with_list_items(&target, |items| {
                // A spec callback may have shrunk the invocant since `len`
                // was read, so clamp to what is there now.
                let n = items.len();
                spans
                    .iter()
                    .flat_map(|&(a, b)| items[a.min(n)..b.min(n)].iter().cloned())
                    .collect()
            }))
        };
        if args.len() == 1 && matches!(args[0].view(), ValueView::Sub(..)) {
            // A callable is called with 0, and its negated answer is the
            // length of the tail to keep: `.skip(* - 2)` gives the last two.
            let answer = self.call_sub_value(args[0].clone(), vec![Value::int(0)])?;
            let keep = (-answer.to_f64()).max(0.0) as usize;
            return Ok(collect_spans(&[(len.saturating_sub(keep), len)]));
        }

        // In 6.e, multiple arguments alternate between a number of values to
        // produce and a number of values to skip. A Seq/Slip argument is already a
        // flattened argument stream; expand it here as well so an unbounded
        // repeat such as `|(2, 3) xx *` can provide its cached prefix without
        // being mistaken for one numeric argument.
        let mut specs = Vec::new();
        for arg in args.iter().cloned() {
            match arg.view() {
                // A lazy (possibly infinite) spec stream (`|(2, 3) xx *`) is
                // pulled only as far as the invocant can use: every
                // produce/skip pair covers at least one element unless both
                // counts are zero, so twice the element count is enough.
                ValueView::LazyList(ll) if ll.is_genuinely_lazy() => {
                    for i in 0..len.saturating_mul(2).saturating_add(2) {
                        match self.pull_source_element(&arg, i)? {
                            Some(v) => specs.push(v),
                            None => break,
                        }
                    }
                }
                ValueView::Seq(_) | ValueView::LazyList(_) | ValueView::Slip(_) => {
                    specs.extend(crate::runtime::utils::value_to_list(&arg));
                }
                _ => specs.push(arg),
            }
        }
        if specs.is_empty() {
            specs.push(Value::int(1));
        }

        if specs.len() > 1 && !crate::parser::current_language_version().starts_with("6.e") {
            let call = crate::runtime::dispatch_proto_call::multi_call_profile("skip", &args);
            let profile = call
                .strip_prefix("skip(")
                .and_then(|rest| rest.strip_suffix(')'))
                .unwrap_or("");
            return Err(
                super::methods_signature_errors::make_builtin_method_no_match_error(
                    &target, "skip", profile,
                ),
            );
        }

        let mut cursor = 0usize;
        let mut spans: Vec<(usize, usize)> = Vec::new();
        // The one-argument forms retain their original skip-first meaning.
        let mut skipping = specs.len() == 1;
        for spec in specs {
            let count = match spec.view() {
                // `Whatever` in a skip position discards the rest; in a
                // produce position it keeps the rest. Either way, no later
                // argument can affect the result.
                ValueView::Whatever | ValueView::HyperWhatever => {
                    if !skipping {
                        spans.push((cursor, len));
                    }
                    cursor = len;
                    break;
                }
                _ => spec.to_f64().max(0.0) as usize,
            };
            let end = cursor.saturating_add(count).min(len);
            if !skipping {
                spans.push((cursor, end));
            }
            cursor = end;
            skipping = !skipping;
            if cursor == len {
                break;
            }
        }

        // The tail continues in the phase following the final count.
        if cursor < len && !skipping {
            spans.push((cursor, len));
        }
        Ok(collect_spans(&spans))
    }
}
