//! `Seq.from-loop`: the Seq of what the body of a loop answers.
//!
//! The loop is an instance of the internal class `FromLoopIterator`, whose
//! attributes hold the callables, the options and how far it has run. A pull
//! runs the body as often as it takes to answer the elements asked for, so
//! nothing runs before the Seq is read.

use super::*;
use crate::value::{InstanceAttrs, SeqBody, SeqSource};

/// What one step of a loop answers.
enum Step {
    Item(Value),
    /// `next`: nothing for this turn.
    Skipped,
    Ended,
}

/// The parts of a `FromLoopIterator`, read from its attributes.
struct FromLoop {
    body: Value,
    condition: Option<Value>,
    /// Run after each turn, before the condition (`loop (;; AFTERWARDS)`).
    afterwards: Option<Value>,
    label: Option<String>,
    /// Whether the first turn runs before the condition is asked.
    repeat: bool,
    /// Whether the loop runs while the condition is false.
    until: bool,
    /// Whether the body gets the value of the condition.
    passes_condition: bool,
}

impl FromLoop {
    // Cost: O(1).
    fn read(attributes: &InstanceAttrs) -> Option<Self> {
        let attrs = attributes.as_map();
        let callable = |name: &str| attrs.get(name).filter(|value| !value.is_nil()).cloned();
        let is_set = |name: &str| attrs.get(name).is_some_and(Value::truthy);
        Some(Self {
            body: callable("body")?,
            condition: callable("condition"),
            afterwards: callable("afterwards"),
            label: callable("label").map(|label| label.to_string_value()),
            repeat: is_set("repeat"),
            until: is_set("until"),
            passes_condition: is_set("pass-condition"),
        })
    }

    /// Whether a `next`, `last` or `redo` raised by the loop's code is its own.
    // Cost: O(n), n = length of the label.
    fn takes(&self, signal: &RuntimeError) -> bool {
        signal.label.is_none() || signal.label == self.label
    }
}

impl Interpreter {
    /// `Seq.from-loop(&body, &condition?, &afterwards?, :$repeat, :$until,
    /// :$pass-condition, :$label)`.
    // Cost: O(a), a = arguments.
    pub(crate) fn dispatch_seq_from_loop(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut callables = Vec::new();
        let mut attrs = std::collections::HashMap::new();
        for arg in args {
            let (key, value) = match arg.view() {
                ValueView::Pair(key, value) => (key.to_string(), value.clone()),
                ValueView::ValuePair(key, value) => (key.to_string_value(), value.clone()),
                _ => {
                    callables.push(arg);
                    continue;
                }
            };
            match key.as_str() {
                "label" if !value.is_nil() => {
                    attrs.insert(key, Value::str(loop_label_name(&value)));
                }
                "repeat" | "until" | "pass-condition" => {
                    attrs.insert(key, Value::truth(value.truthy()));
                }
                _ => {}
            }
        }
        if !(1..=3).contains(&callables.len())
            || !callables
                .iter()
                .all(|callable| self.type_matches_value("Callable", callable))
        {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                &Value::package(crate::sym!("Seq")),
                "from-loop",
                &callables,
            ));
        }
        let endless = callables.len() == 1;
        for (name, callable) in ["body", "condition", "afterwards"].iter().zip(callables) {
            attrs.insert(name.to_string(), callable);
        }
        let iterator = Value::make_instance(crate::sym!("FromLoopIterator"), attrs);
        let body = SeqBody::deferred(SeqSource::Iterator(iterator));
        if endless {
            body.mark_lazy();
        }
        Ok(Value::seq_body(body))
    }

    /// Pull up to `limit` elements of a `FromLoopIterator` into `out`. A Slip
    /// the body answers gives each of its elements. Unbounded, as in rakudo,
    /// if the loop never ends and `limit` is `usize::MAX`.
    // Cost: O(limit) plus the turns run: one more than the elements, and one
    // for each turn that answers none.
    pub(crate) fn pull_from_loop_iterator(
        &mut self,
        iterator: &Value,
        limit: usize,
        out: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let ValueView::Instance { attributes, .. } = iterator.view() else {
            return Ok(());
        };
        let Some(from_loop) = FromLoop::read(&attributes) else {
            return Ok(());
        };
        let mut left = limit - take_pending(&attributes, limit, out);
        // A loop-control signal raised in the body has this loop to go to
        // (`runtime/loop_handler_depth.rs`).
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::labeled(
            &from_loop.label,
        );
        while left > 0 && !attributes.as_map().get("done").is_some_and(Value::truthy) {
            let item = match self.sequence_from_loop_turn(&from_loop, &attributes)? {
                Step::Item(item) => item,
                Step::Skipped => continue,
                Step::Ended => {
                    attributes.insert("done", Value::TRUE);
                    break;
                }
            };
            if matches!(item.deref_container().descalarize().view(), ValueView::Slip(_)) {
                attributes.insert("pending", item.deref_container().into_descalarized());
                attributes.insert("pending-from", Value::int(0));
                left -= take_pending(&attributes, left, out);
            } else {
                out.push(item);
                left -= 1;
            }
        }
        Ok(())
    }

    /// One turn of the loop.
    // Cost: that of the loop's own code.
    fn sequence_from_loop_turn(
        &mut self,
        from_loop: &FromLoop,
        attributes: &InstanceAttrs,
    ) -> Result<Step, RuntimeError> {
        let started = attributes.as_map().get("started").is_some_and(Value::truthy);
        attributes.insert("started", Value::TRUE);
        if started && let Some(afterwards) = &from_loop.afterwards {
            match self.call_sub_value(afterwards.clone(), Vec::new()) {
                Err(signal) if signal.is_last() && from_loop.takes(&signal) => {
                    return Ok(Step::Ended);
                }
                Err(signal)
                    if (signal.is_next() || signal.is_redo()) && from_loop.takes(&signal) => {}
                Err(error) => return Err(error),
                Ok(_) => {}
            }
        }
        let mut condition_value = Value::package(crate::sym!("Mu"));
        if (started || !from_loop.repeat)
            && let Some(condition) = &from_loop.condition
        {
            condition_value = match self.call_sub_value(condition.clone(), Vec::new()) {
                Err(signal) if signal.is_last() && from_loop.takes(&signal) => {
                    return Ok(Step::Ended);
                }
                answer => answer?,
            };
            if self.eval_truthy_result(&condition_value)? == from_loop.until {
                return Ok(Step::Ended);
            }
        }
        let args = if from_loop.passes_condition {
            vec![condition_value]
        } else {
            Vec::new()
        };
        loop {
            return match self.call_sub_value(from_loop.body.clone(), args.clone()) {
                Ok(value) if value.is_iteration_end() => Ok(Step::Ended),
                Ok(value) => Ok(Step::Item(value)),
                Err(signal) if signal.is_redo() && from_loop.takes(&signal) => continue,
                Err(signal) if signal.is_next() && from_loop.takes(&signal) => Ok(Step::Skipped),
                Err(signal) if signal.is_last() && from_loop.takes(&signal) => Ok(Step::Ended),
                Err(error) => Err(error),
            };
        }
    }
}

/// Moves up to `limit` elements of the Slip a turn answered into `out`, and
/// answers how many.
// Cost: O(k), k = elements moved.
fn take_pending(attributes: &InstanceAttrs, limit: usize, out: &mut Vec<Value>) -> usize {
    let (moved, rest_from) = {
        let attrs = attributes.as_map();
        let Some(ValueView::Slip(items)) = attrs.get("pending").map(Value::view) else {
            return 0;
        };
        let from = match attrs.get("pending-from").map(Value::view) {
            Some(ValueView::Int(from)) => usize::try_from(from).unwrap_or(0),
            _ => 0,
        };
        let before = out.len();
        out.extend(items.iter().skip(from).take(limit).cloned());
        let moved = out.len() - before;
        (moved, (from + moved < items.len()).then_some(from + moved))
    };
    match rest_from {
        Some(from) => attributes.insert("pending-from", Value::int(from as i64)),
        None => attributes.insert("pending", Value::NIL),
    };
    moved
}

/// The loop label a `:label(...)` argument names: the label's name for a
/// `Label` value (`:label(L)` once `L` resolved to the label term), else its
/// string form (the bareword the parser keeps).
// Cost: O(1).
fn loop_label_name(value: &Value) -> String {
    crate::value::label::label_name(value).unwrap_or_else(|| value.to_string_value())
}
