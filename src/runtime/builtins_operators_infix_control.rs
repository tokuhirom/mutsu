//! Sequence and short-circuit infix routines with non-folding behavior.
use super::*;
use crate::value::ValueView;
use crate::core_ext::LazyListLazyPipeCtorsExt;

impl Interpreter {
    // Cost: O(n), n = operand count plus produced sequence length.
    pub(super) fn call_infix_sequence_or_short(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        match op {
            "..." | "...^" | "^..." | "^...^" => {
                let exclude_end = op == "...^" || op == "^...^";
                let exclude_start = op.starts_with('^');

                let mut result = if args.len() > 2 {
                    // Chained sequence: multiple waypoints
                    // args = [seed, waypoint1, waypoint2, ..., endpoint]
                    // Each waypoint can be a list: first element is endpoint for
                    // previous segment, whole list is seed for next segment.
                    // `^...^` leaves out the last value of a lone segment
                    // only: a chain keeps every endpoint, as in Rakudo.
                    self.eval_chained_sequence(args, false)?
                } else {
                    let left = args[0].clone();
                    let right = args.last().cloned().unwrap_or(Value::NIL);
                    self.eval_sequence(left, right, exclude_end)?
                };

                if exclude_start {
                    result = self.gather_stream(result);
                    // Remove the first element
                    let new_result = match result.view() {
                        ValueView::Array(items, kind) if !items.is_empty() => {
                            let new_items = items[1..].to_vec();
                            Some(if kind.is_real_array() {
                                Value::real_array(new_items)
                            } else {
                                Value::array(new_items)
                            })
                        }
                        ValueView::LazyList(ll) => Some(Value::lazy_list(crate::gc::Gc::new(
                            crate::value::LazyList::new_skip_first_pipe(Value::lazy_list(
                                ll.clone(),
                            )),
                        ))),
                        _ => None,
                    };
                    if let Some(new_result) = new_result {
                        result = new_result;
                    }
                }
                // A sequence is a `Seq`, as `a ... b` written out is.
                if let ValueView::Array(items, kind) = result.view()
                    && !kind.is_itemized()
                {
                    result = Value::seq(items.iter().cloned().collect());
                }
                return Ok(Some(result));
            }
            "andthen" => {
                let mut acc = args[0].clone();
                for rhs in &args[1..] {
                    if !crate::runtime::types::value_is_defined(&acc) {
                        return Ok(Some(Value::slip_arc(std::sync::Arc::new(vec![]))));
                    }
                    acc = rhs.clone();
                }
                return Ok(Some(acc));
            }
            "notandthen" => {
                let mut acc = args[0].clone();
                for rhs in &args[1..] {
                    if crate::runtime::types::value_is_defined(&acc) {
                        return Ok(Some(Value::slip(Vec::new())));
                    }
                    acc = rhs.clone();
                }
                return Ok(Some(acc));
            }
            "orelse" => {
                let mut acc = args[0].clone();
                for rhs in &args[1..] {
                    if crate::runtime::types::value_is_defined(&acc) {
                        return Ok(Some(acc));
                    }
                    acc = rhs.clone();
                }
                return Ok(Some(acc));
            }
            "//" => {
                // The two-operand candidate takes its left operand as it is;
                // the slurpy one calls each Callable it reaches.
                let list = args.len() > 2;
                let mut acc = Value::NIL;
                for (i, arg) in args.iter().enumerate() {
                    acc = if i > 0 || list {
                        self.called_logical_operand(arg)?
                    } else {
                        arg.clone()
                    };
                    if crate::runtime::types::value_is_defined(&acc) {
                        break;
                    }
                }
                return Ok(Some(acc));
            }
            // Two operands go on to `infix_pair`, where a user candidate is
            // asked first.
            "&&" | "||" if args.len() > 2 && !self.user_infix_override(&format!("infix:<{op}>")) => {
                let mut acc = Value::NIL;
                for arg in args {
                    acc = self.called_logical_operand(arg)?;
                    if self.eval_truthy_result(&acc)? == (op == "||") {
                        break;
                    }
                }
                return Ok(Some(acc));
            }
            "^^" | "xor" => {
                let list = args.len() > 2;
                let mut truthy_val: Option<Value> = None;
                let mut last = Value::NIL;
                for (i, arg) in args.iter().enumerate() {
                    let val = if i > 0 || list {
                        self.called_logical_operand(arg)?
                    } else {
                        arg.clone()
                    };
                    if self.eval_truthy_result(&val)? {
                        if truthy_val.is_some() {
                            return Ok(Some(Value::NIL));
                        }
                        truthy_val = Some(val);
                    } else {
                        last = val;
                    }
                }
                return Ok(Some(truthy_val.unwrap_or(last)));
            }
            _ => {}
        }
        Ok(None)
    }

    /// An operand of a logical operator's routine form: a Callable is a thunk,
    /// called with no arguments, except a WhateverCode, which could only die.
    // Cost: O(1) plus the call.
    pub(super) fn called_logical_operand(&mut self, operand: &Value) -> Result<Value, RuntimeError> {
        if Self::is_whatever_code_value(operand) || !self.type_matches_value("Callable", operand) {
            return Ok(operand.clone());
        }
        self.eval_call_on_value(operand.clone(), Vec::new())
    }
}
