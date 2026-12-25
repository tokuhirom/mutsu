//! The iterator of `.squish(:as, :with)`: it keeps an element that differs from
//! the one before it, running the callbacks as an element is pulled, as
//! Rakudo's `Any::Squish-As` and `Any::Squish-With` do.

use super::iterator_protocol::IterOp;
use crate::value::{InstanceAttrs, RuntimeError, SeqSource, Value, ValueView};

/// The Seq of `.squish` over `items` with at least one callback.
// Cost: O(1).
pub(super) fn squish_seq(items: Vec<Value>, as_func: Option<Value>, with_func: Option<Value>) -> Value {
    let attrs = std::collections::HashMap::from([
        ("squish_source".to_string(), Value::array(items)),
        ("squish_as".to_string(), as_func.unwrap_or(Value::NIL)),
        ("squish_with".to_string(), with_func.unwrap_or(Value::NIL)),
        ("squish_scan_index".to_string(), Value::int(0)),
        ("squish_prev_key".to_string(), Value::NIL),
        ("squish_initialized".to_string(), Value::FALSE),
    ]);
    let iterator = Value::make_instance(crate::sym!("Iterator"), attrs);
    Value::seq_deferred(SeqSource::Iterator(iterator))
}

/// The state of a `squish` scan, read off the instance and written back after
/// the call.
pub(super) struct SquishScan {
    source: crate::gc::Gc<crate::value::ArrayData>,
    scan_index: usize,
    prev_key: Value,
    initialized: bool,
    as_func: Option<Value>,
    with_func: Option<Value>,
}

impl SquishScan {
    // Cost: O(1).
    pub(super) fn read(attributes: &InstanceAttrs) -> Option<Self> {
        let map = attributes.as_map();
        let Some(ValueView::Array(source, ..)) = map.get("squish_source").map(Value::view) else {
            return None;
        };
        let callback = |key: &str| map.get(key).cloned().filter(|v| !v.is_nil());
        Some(SquishScan {
            source: crate::gc::Gc::clone(&source),
            scan_index: match map.get("squish_scan_index").map(Value::view) {
                Some(ValueView::Int(i)) if i >= 0 => i as usize,
                _ => 0,
            },
            prev_key: map.get("squish_prev_key").cloned().unwrap_or(Value::NIL),
            initialized: matches!(
                map.get("squish_initialized").map(Value::view),
                Some(ValueView::Bool(true))
            ),
            as_func: callback("squish_as"),
            with_func: callback("squish_with"),
        })
    }

    // Cost: O(1).
    pub(super) fn write(&self, attributes: &InstanceAttrs) {
        attributes.write_keys(vec![
            (
                crate::sym!("squish_scan_index"),
                Some(Value::int(self.scan_index as i64)),
            ),
            (
                crate::sym!("squish_prev_key"),
                Some(self.prev_key.clone()),
            ),
            (
                crate::sym!("squish_initialized"),
                Some(Value::truth(self.initialized)),
            ),
        ]);
    }
}

impl crate::Interpreter {
    /// The next element a `squish` scan keeps, or `IterationEnd`.
    // Cost: O(d), d = duplicates skipped, each one or two callback calls.
    fn squish_pull_one(&mut self, scan: &mut SquishScan) -> Result<Value, RuntimeError> {
        let key_of = |this: &mut Self, item: &Value| match scan.as_func.clone() {
            Some(func) => this.call_sub_value(func, vec![item.clone()]),
            None => Ok(item.clone()),
        };
        if !scan.initialized {
            let Some(first) = scan.source.first().cloned() else {
                return Ok(Value::iteration_end());
            };
            scan.prev_key = key_of(self, &first)?;
            scan.initialized = true;
            scan.scan_index = 1;
            return Ok(first);
        }
        while scan.scan_index < scan.source.len() {
            let item = scan.source[scan.scan_index].clone();
            let key = key_of(self, &item)?;
            let duplicate = match scan.with_func.clone() {
                Some(func) => self
                    .call_sub_value(func, vec![scan.prev_key.clone(), key.clone()])?
                    .truthy(),
                None => crate::runtime::values_identical(&scan.prev_key, &key),
            };
            scan.prev_key = key;
            scan.scan_index += 1;
            if !duplicate {
                return Ok(item);
            }
        }
        Ok(Value::iteration_end())
    }

    /// A protocol call on a `squish` scan, in terms of its `pull-one`. A scan
    /// is not a `PredictiveIterator` (Rakudo's `Any::Squish-With` is not), so
    /// `count-only` and `bool-only` never reach it.
    // Cost: O(k) pulls, k = elements the call consumes.
    pub(super) fn squish_iterator_call(
        &mut self,
        scan: &mut SquishScan,
        op: IterOp,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let count_arg = |v: Option<&Value>, default: i64| {
            v.map(super::to_int).unwrap_or(default).max(0) as usize
        };
        Ok(match op {
            IterOp::PullOne => self.squish_pull_one(scan)?,
            IterOp::SkipOne => {
                Value::int(i64::from(!self.squish_pull_one(scan)?.is_iteration_end()))
            }
            IterOp::SkipAtLeast => {
                let mut ok = true;
                for _ in 0..count_arg(args.first(), 0) {
                    if self.squish_pull_one(scan)?.is_iteration_end() {
                        ok = false;
                        break;
                    }
                }
                Value::int(i64::from(ok))
            }
            IterOp::SkipAtLeastPullOne => {
                for _ in 0..count_arg(args.first(), 0) {
                    if self.squish_pull_one(scan)?.is_iteration_end() {
                        return Ok(Value::iteration_end());
                    }
                }
                self.squish_pull_one(scan)?
            }
            IterOp::PushExactly | IterOp::PushAtLeast => {
                let want = count_arg(args.get(1), 1);
                let mut collected = Vec::new();
                while collected.len() < want {
                    let next = self.squish_pull_one(scan)?;
                    if next.is_iteration_end() {
                        break;
                    }
                    collected.push(next);
                }
                self.iterator_append_to_array_arg(args, &collected);
                if collected.len() < want {
                    Value::iteration_end()
                } else {
                    Value::int(collected.len() as i64)
                }
            }
            IterOp::PushAll | IterOp::PushUntilLazy | IterOp::SinkAll => {
                let mut collected = Vec::new();
                loop {
                    let next = self.squish_pull_one(scan)?;
                    if next.is_iteration_end() {
                        break;
                    }
                    if op != IterOp::SinkAll {
                        collected.push(next);
                    }
                }
                self.iterator_append_to_array_arg(args, &collected);
                Value::iteration_end()
            }
            // A scan has no `PredictiveIterator` rows; reached only by a caller
            // that bypasses `owners_of`.
            IterOp::CountOnly | IterOp::BoolOnly => {
                return Err(crate::runtime::did_you_mean::method_not_found(
                    if op == IterOp::CountOnly {
                        "count-only"
                    } else {
                        "bool-only"
                    },
                    "Iterator",
                ));
            }
        })
    }
}
