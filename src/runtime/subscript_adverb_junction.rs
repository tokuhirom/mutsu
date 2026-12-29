//! Subscript adverbs (`:k`, `:kv`, `:p`, `:v`, their negations and `:delete`)
//! with a Junction in the subscript or as the subscripted value.
//!
//! Between `[ ]` the whole subscript threads: `@a[any(0, 9)]:kv` is
//! `any((0, 1), ())`. Between `{ }` a Junction is one key, whose existence and
//! value are Junctions: `%h{any('a', 'z')}:kv` is
//! `(any('a', 'z'), any(1, Any))`, and `()` when its existence is false.

use super::*;
use crate::value::ValueView;
use crate::vm::vm_var_delete_ops::{eigenstate_keys, takes_junction_keys};
use crate::opcode::SubscriptKind;

impl Interpreter {
    /// The answer of `__mutsu_subscript_adverb(args)` when a Junction takes
    /// part in it, `None` when none does.
    // Cost: O(k) without a Junction, k = keys of a slice between `{ }`; else
    // the cost of the adverb for each eigenstate, two of them for a key.
    pub(super) fn junction_subscript_adverb(
        &mut self,
        args: &[Value],
        positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let index = args[1].deref_container();
        if let ValueView::Junction { kind, values } = args[0].view() {
            return self.threaded_adverb(args, 0, kind, &values).map(Some);
        }
        if positional {
            return match index.view() {
                ValueView::Junction { kind, values } => {
                    self.threaded_adverb(args, 1, kind, &values).map(Some)
                }
                _ => Ok(None),
            };
        }
        if index.is_junction_value() {
            if takes_junction_keys(&args[0]) {
                return Ok(None);
            }
            return self.junction_key_adverb(args, &index).map(Some);
        }
        // Each key of a slice is asked on its own.
        let ValueView::Array(keys, kind) = index.view() else {
            return Ok(None);
        };
        if kind.is_itemized()
            || !keys.iter().any(Value::is_junction_value)
            || takes_junction_keys(&args[0])
        {
            return Ok(None);
        }
        let pairs_up = matches!(args[2].to_string_value().as_str(), "kv" | "not-kv" | "kv0");
        let mut rows = Vec::with_capacity(keys.len());
        for key in keys.iter() {
            let mut one = args.to_vec();
            if key.is_junction_value() {
                let answer = self.junction_key_adverb(&one, key)?;
                match answer.view() {
                    ValueView::Array(row, _) if row.is_empty() || pairs_up => {
                        rows.extend(row.iter().cloned());
                    }
                    _ => rows.push(answer),
                }
            } else {
                one[1] = Value::array(vec![key.clone()]);
                let answer = self.builtin_subscript_adverb(&one)?;
                rows.extend(crate::runtime::utils::value_to_list(&answer));
            }
        }
        Ok(Some(Value::array(rows)))
    }

    /// The adverb asked with each of `values` as the argument `at`.
    // Cost: the cost of the adverb for each eigenstate.
    fn threaded_adverb(
        &mut self,
        args: &[Value],
        at: usize,
        kind: crate::value::JunctionKind,
        values: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut answers = Vec::with_capacity(values.len());
        for value in values {
            let mut one = args.to_vec();
            one[at] = value.clone();
            answers.push(self.builtin_subscript_adverb(&one)?);
        }
        Ok(Value::junction(kind, answers))
    }

    /// The adverb asked of the one key that the Junction `key` is.
    // Cost: two adverbs for each eigenstate.
    fn junction_key_adverb(
        &mut self,
        args: &[Value],
        key: &Value,
    ) -> Result<Value, RuntimeError> {
        let Some((junction, keys)) = eigenstate_keys(key, SubscriptKind::Associative) else {
            return Ok(Value::NIL);
        };
        let mode = args[2].to_string_value();
        let condition = args
            .iter()
            .position(|arg| arg.as_str() == Some("__adverb_cond__"));
        let (adverb, negated) = match mode.strip_prefix("not-") {
            Some(adverb) => (adverb, true),
            None => match mode.strip_suffix('0') {
                Some(adverb) => (adverb, true),
                None => (mode.as_str(), false),
            },
        };
        let keeps_missing = match condition.and_then(|at| args.get(at + 1)) {
            Some(condition) => !condition.truthy(),
            None => negated,
        };
        // The same call without its condition, and for the test of existence
        // without its `:delete`.
        let mut reads = args.to_vec();
        if let Some(at) = condition {
            reads.drain(at..(at + 2).min(reads.len()));
        }
        let mut asks = reads.clone();
        if !keeps_missing {
            asks[2] = Value::str_from("k");
            asks.retain(|arg| !arg.is_string_pair_value());
            let mut found = Vec::with_capacity(keys.len());
            for key in &keys {
                asks[1] = key.clone();
                let answer = self.builtin_subscript_adverb(&asks)?;
                let missing = matches!(answer.view(), ValueView::Array(rows, kind)
                    if !kind.is_itemized() && rows.is_empty());
                found.push(Value::truth(!missing));
            }
            if !Value::junction(junction, found).truthy() {
                return Ok(Value::array(Vec::new()));
            }
        }
        reads[2] = Value::str_from("not-v");
        let mut values = Vec::with_capacity(keys.len());
        for key in &keys {
            reads[1] = key.clone();
            values.push(self.builtin_subscript_adverb(&reads)?);
        }
        let value = Value::junction(junction, values);
        Ok(match adverb {
            "k" => key.clone(),
            "v" => value,
            "p" => Value::value_pair(key.clone(), value),
            _ => Value::array(vec![key.clone(), value]),
        })
    }
}
