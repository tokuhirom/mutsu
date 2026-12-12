use super::*;

impl Interpreter {
    /// `Junction.THREAD(&code)`: a junction of the receiver's kind holding the
    /// code's result for each eigenstate, in order, as rakudo's `THREAD`
    /// answers. `None` for a receiver that is no junction.
    // Cost: O(v) calls, v = the junction's values.
    pub(crate) fn junction_thread(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Junction { kind, values } = target.view() else {
            return None;
        };
        let code = args.first().cloned().unwrap_or(Value::NIL);
        let mut results = Vec::with_capacity(values.len());
        for value in values.iter() {
            match self.call_sub_value(code.clone(), vec![value.clone()]) {
                Ok(result) => results.push(result),
                // A matching `when` inside the block leaves that block with
                // `succeed`. That ends the *eigenstate's* call, not the THREAD
                // loop -- every loop construct absorbs it the same way (see
                // the `for` body in vm_for_loop_body.rs). Propagating it
                // aborted the remaining eigenstates and unwound the enclosing
                // routine: Test::Util's `is-deeply-junction` guts only the
                // first eigenstate of `any(all(1,2), 3)` without this. The
                // eigenstate's result is the value `succeed` carries.
                Err(e) if e.is_succeed() => results.push(e.return_value.unwrap_or(Value::NIL)),
                Err(e) => return Some(Err(e)),
            }
        }
        Some(Ok(Value::junction(kind, results)))
    }
}
