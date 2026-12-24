//! `$date ... $later`: a sequence whose seeds and endpoint are objects of one
//! class that is no number.
//!
//! It steps with `.succ` when the last seed is before the endpoint and with
//! `.pred` when it is after it, both by `cmp`. An element the endpoint accepts
//! is the last one, and an element past the endpoint ends the sequence, as in
//! rakudo's `SEQUENCE`.

use std::cmp::Ordering;

use super::methods_collection_ops::sort::dispatched_cmp_ordering;
use super::*;
use crate::value::ValueView;

/// The class of an object that is no number.
// Cost: O(1).
fn object_class(value: &Value) -> Option<Symbol> {
    if value.is_lazy_match_value() || Interpreter::seq_value_to_f64(value).is_some() {
        return None;
    }
    match value.view() {
        ValueView::Instance { class_name, .. } => Some(class_name),
        _ => None,
    }
}

impl Interpreter {
    /// Whether `endpoint` accepts `value`: the same object by `===` (a class
    /// may have its own `WHICH`), or one its `ACCEPTS` takes.
    // Cost: O(1), plus the user `WHICH` and `ACCEPTS` calls.
    pub(crate) fn object_endpoint_accepts(
        &mut self,
        value: &Value,
        endpoint: &Value,
    ) -> Result<bool, RuntimeError> {
        if let ValueView::Instance { class_name, .. } = endpoint.view()
            && !self.has_user_method(&class_name.resolve(), "ACCEPTS")
            && let Some(identical) = self.user_which_identical(value, endpoint)
        {
            return Ok(identical);
        }
        Ok(sequence::seq_endpoint_value_matches(value, endpoint)
            || self.try_smart_match(value, endpoint)?)
    }

    /// The sequence from `seeds` to `endpoint`, or `None` when they are not
    /// objects of one class.
    // Cost: O(n) steps, each a `.succ` or `.pred`, a `cmp` and an `ACCEPTS`, n
    // = elements of the sequence.
    pub(super) fn eval_object_sequence(
        &mut self,
        seeds: &[Value],
        endpoint: &Value,
        exclusive: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(class) = object_class(endpoint) else {
            return Ok(None);
        };
        if seeds.is_empty() || !seeds.iter().all(|seed| object_class(seed) == Some(class)) {
            return Ok(None);
        }
        let mut items = Vec::with_capacity(seeds.len());
        for seed in seeds {
            if self.object_endpoint_accepts(seed, endpoint)? {
                if !exclusive {
                    items.push(seed.clone());
                }
                return Ok(Some(Value::seq(items)));
            }
            items.push(seed.clone());
        }
        let mut last = items[items.len() - 1].clone();
        let side = dispatched_cmp_ordering(self, &last, endpoint)?;
        let step = match side {
            Ordering::Less => "succ",
            Ordering::Greater => "pred",
            // The same object for ever: the general code repeats it lazily.
            Ordering::Equal => return Ok(None),
        };
        loop {
            last = self.call_method_with_values(last, step, Vec::new())?;
            let reached = self.object_endpoint_accepts(&last, endpoint)?;
            if !reached && dispatched_cmp_ordering(self, &last, endpoint)? != side {
                break;
            }
            if !(reached && exclusive) {
                items.push(last.clone());
            }
            if reached {
                break;
            }
        }
        Ok(Some(Value::seq(items)))
    }
}
