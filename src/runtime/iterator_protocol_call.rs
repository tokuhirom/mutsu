//! The one implementation of a built-in `Iterator` instance's protocol methods,
//! the handler behind every row of `method_table/instances/iterator.rs`
//! (ADR-11276 §9.126).
//!
//! A built-in iterator is one of three kinds, told apart by its attributes:
//! a deferred `.map`/`.grep` stream (`iterator_map_grep_stream.rs`), a `squish`
//! scan (`squish_source`, pulled one kept element at a time, calling the
//! `:as`/`:with` callbacks), or an array-backed cursor (`items`/`index`,
//! topped up from a `lazy_source` as far as the call needs). Each commits its
//! advanced state through the instance's shared attribute cell, so every alias
//! of the iterator sees the step, whatever the receiver was.
//!
//! Spec: <https://docs.raku.org/type/Iterator>

use super::iterator_protocol::{IterOp, step};
use super::squish_iterator::SquishScan;
use crate::value::{InstanceAttrs, RuntimeError, Value, ValueView};

impl crate::Interpreter {
    /// Run one protocol method on a built-in `Iterator` instance. `None` when
    /// `target` is not one.
    // Cost: O(1) per element the call consumes, plus a callback call per
    // element for a stream or a `squish` scan with callbacks, plus forcing a
    // lazy source as far as the call needs.
    pub(crate) fn builtin_iterator_call(
        &mut self,
        target: &Value,
        op: IterOp,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            attributes,
            class_name,
            ..
        } = target.view()
        else {
            return None;
        };
        if class_name == crate::sym!("FromLoopIterator") {
            return Some(self.step_loop_iterator(target, op));
        }
        // `Str.comb(Regex)`'s iterator pulls through the same native pull as
        // the head iterator's (`pull_iterator_prefix_into`).
        if class_name == crate::sym!("HeadIterator")
            || class_name == crate::sym!("RegexCombIterator")
        {
            return Some(self.step_head_iterator(target, op, args));
        }
        if let Some(result) = self.map_grep_stream_protocol_call(&attributes, op, args) {
            return Some(result);
        }
        if let Some(mut scan) = SquishScan::read(&attributes) {
            let result = self.squish_iterator_call(&mut scan, op, args);
            scan.write(&attributes);
            return Some(result);
        }
        Some(self.array_iterator_call(&attributes, op, args))
    }

    /// A protocol call on the iterator of `Seq.from-loop(&body)`: each pull runs
    /// the body once (a body answering `IterationEnd`, or a `last`, ends it).
    /// Only the stepping methods are implemented; the `push-*` family needs a
    /// target array and is left to the rows' generic fallbacks.
    // Cost: one body call per element pulled.
    fn step_loop_iterator(
        &mut self,
        target: &Value,
        op: IterOp,
    ) -> Result<Value, RuntimeError> {
        match op {
            IterOp::PullOne => {
                let mut pulled = self.pull_from_loop_iterator_to_vec(target, 1)?;
                Ok(if pulled.is_empty() {
                    Value::iteration_end()
                } else {
                    pulled.remove(0)
                })
            }
            IterOp::SkipOne => {
                let pulled = self.pull_from_loop_iterator_to_vec(target, 1)?;
                Ok(Value::int(i64::from(!pulled.is_empty())))
            }
            IterOp::SinkAll => {
                self.pull_from_loop_iterator_to_vec(target, usize::MAX)?;
                Ok(Value::iteration_end())
            }
            _ => Err(RuntimeError::new(
                "this Seq.from-loop iterator supports pull-one, skip-one and sink-all only",
            )),
        }
    }

    /// A protocol call on the iterator of `Seq.new($iterator).head($n)`: each
    /// pull takes one element of the wrapped iterator while the shared
    /// remaining count allows (`pull_iterator_prefix_into`), so nothing is
    /// pulled before a method asks, and `push-all` stops after `$n` elements.
    // Cost: O(k) pulls of the wrapped iterator, k = elements the call consumes.
    fn step_head_iterator(
        &mut self,
        target: &Value,
        op: IterOp,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let arg_int = |v: Option<&Value>, default: i64| -> usize {
            v.map(crate::runtime::to_int).unwrap_or(default).max(0) as usize
        };
        let pull = |this: &mut Self, limit: usize| -> Result<Vec<Value>, RuntimeError> {
            let mut out = crate::value::PullOut::default();
            this.pull_iterator_prefix_into(target, limit, &mut out)?;
            Ok(out.produced)
        };
        // Append `items` to the target array argument of a `push-*` call.
        let push = |items: Vec<Value>, args: &[Value]| {
            if let Some(buffer) = args.first() {
                let _ = Self::nqp_with_elems_mut("push-all", buffer, |elems| {
                    elems.extend(items);
                });
            }
        };
        match op {
            IterOp::PullOne => Ok(pull(self, 1)?
                .pop()
                .unwrap_or_else(Value::iteration_end)),
            IterOp::SkipOne => Ok(Value::int(i64::from(!pull(self, 1)?.is_empty()))),
            IterOp::SinkAll => {
                pull(self, usize::MAX)?;
                Ok(Value::iteration_end())
            }
            IterOp::PushAll | IterOp::PushUntilLazy => {
                let items = pull(self, usize::MAX)?;
                push(items, args);
                Ok(Value::iteration_end())
            }
            IterOp::PushExactly | IterOp::PushAtLeast => {
                let want = arg_int(args.get(1), 1);
                let items = pull(self, want)?;
                let got = items.len();
                push(items, args);
                Ok(if got < want {
                    Value::iteration_end()
                } else {
                    Value::int(got as i64)
                })
            }
            IterOp::SkipAtLeast => {
                let want = arg_int(args.first(), 0);
                Ok(Value::int(i64::from(pull(self, want)?.len() >= want)))
            }
            IterOp::SkipAtLeastPullOne => {
                let want = arg_int(args.first(), 0);
                if pull(self, want)?.len() < want {
                    return Ok(Value::iteration_end());
                }
                Ok(pull(self, 1)?.pop().unwrap_or_else(Value::iteration_end))
            }
            IterOp::CountOnly | IterOp::BoolOnly => Err(RuntimeError::new(
                "this Seq.head iterator is not a PredictiveIterator",
            )),
        }
    }

    /// Append what the Array under an iterator gained since its last call.
    // Cost: O(1), plus O(k) for k added elements.
    fn take_live_tail(attributes: &InstanceAttrs) -> Result<(), RuntimeError> {
        let (tail, items) = {
            let map = attributes.as_map();
            let Some(items) = map.get(crate::symbol::wk::iter_items()).cloned() else {
                return Ok(());
            };
            let held = match items.view() {
                ValueView::Array(values, ..) => values.as_slice().len(),
                _ => return Ok(()),
            };
            let tail = crate::builtins::iterator_construct::iterator_live_tail(&map, held);
            (tail, items)
        };
        if !tail.is_empty() {
            Self::nqp_with_elems_mut("push-all", &items, |elems| elems.extend(tail))?;
        }
        Ok(())
    }

    /// A protocol call on an array-backed iterator.
    // Cost: O(1), plus O(k) for an appended range of k elements and O(n) to
    // copy the prefix when a lazy source is topped up (#16475: the items are
    // no longer copied on the ordinary call).
    fn array_iterator_call(
        &mut self,
        attributes: &InstanceAttrs,
        op: IterOp,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        Self::take_live_tail(attributes)?;
        if matches!(op, IterOp::CountOnly | IterOp::BoolOnly) {
            let count = self
                .iterator_count_only_from_attrs(&attributes.to_map())?
                .unwrap_or_else(|| Value::int(0));
            return Ok(match op {
                IterOp::CountOnly => count,
                _ => Value::truth(count.to_f64() > 0.0),
            });
        }
        // The items array is read in place through a handle clone: copying it
        // per call made a `pull-one` loop over n elements O(n^2) (#16475).
        let (shared, index, lazy_source) = {
            let map = attributes.as_map();
            // By pre-interned symbol: this runs on every `pull-one`.
            use crate::symbol::wk;
            let shared = match map.get(wk::iter_items()).map(Value::view) {
                Some(ValueView::Array(values, ..)) => Some(crate::gc::Gc::clone(&values)),
                _ => None,
            };
            let index = match map.get(wk::iter_index()).map(Value::view) {
                Some(ValueView::Int(i)) if i >= 0 => i as usize,
                _ => 0,
            };
            (shared, index, map.get(wk::iter_lazy_source()).cloned())
        };
        let mut shared = shared;
        let mut shared_len = shared.as_ref().map_or(0, |a| a.as_slice().len());
        // A stepping call that needs only a few more elements of a lazy source
        // appends just the new tail to the materialised prefix in place.
        if lazy_source.is_some()
            && !matches!(op, IterOp::PushAll | IterOp::SinkAll)
            && let Some(tail) = self.iterator_topup_tail_from_lazy_source(
                lazy_source.as_ref(),
                op,
                index,
                args,
                shared_len,
            )?
        {
            let items_value = attributes.as_map().get(crate::sym!("items")).cloned();
            if let Some(items_value) = items_value
                && Self::nqp_with_elems_mut("push-all", &items_value, |elems| {
                    elems.extend(tail);
                })
                .is_ok()
                && let ValueView::Array(values, ..) = items_value.view()
            {
                shared = Some(crate::gc::Gc::clone(&values));
                shared_len = values.as_slice().len();
            }
        }
        // A lazy source may not have produced the elements this call needs yet;
        // the grown prefix is committed along with the cursor.
        let topped_up = self.iterator_topup_from_lazy_source(
            lazy_source.as_ref(),
            op,
            index,
            args,
            shared_len,
        )?;
        let items: &[Value] = match (&topped_up, &shared) {
            (Some(more), _) => more.as_slice(),
            (None, Some(a)) => a.as_slice(),
            (None, None) => &[],
        };
        let Some(step) = step(op, items, index, args) else {
            return Ok(Value::iteration_end());
        };
        if let Some(range) = step.append.clone() {
            let vals = items[range].to_vec();
            self.iterator_append_to_array_arg(args, &vals);
        }
        let mut ops = vec![(
            crate::sym!("index"),
            Some(Value::int(step.new_index as i64)),
        )];
        if let Some(more) = topped_up {
            ops.push((crate::sym!("items"), Some(Value::array(more))));
        }
        attributes.write_keys(ops);
        Ok(step.ret)
    }

}
