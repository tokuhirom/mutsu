//! Shared stepping logic for the index-advancing `Iterator` protocol methods
//! (`pull-one`, `push-exactly`, `push-at-least`, `push-all`, `push-until-lazy`,
//! `sink-all`, `skip-one`, `skip-at-least`, `skip-at-least-pull-one`) over a
//! built-in `Iterator` instance's materialized `items` prefix.
//!
//! The protocol methods are rows of the `Iterator` and `PredictiveIterator`
//! roles (ADR-11276 §9.126, `method_table/instances/iterator.rs`); their one
//! implementation (`iterator_protocol_call.rs`) commits the advanced cursor
//! through the instance's shared attribute cell, so every alias of the
//! iterator sees it, whatever the receiver was (a variable, an array element,
//! a temporary).
//!
//! Spec: <https://docs.raku.org/type/Iterator>

use crate::value::{Value, ValueView};

/// One method of the `Iterator` / `PredictiveIterator` protocol, as the rows
/// of those roles name it (ADR-11276 §9.126). The stepping logic below and the
/// stream iterator dispatch on this, never on the method's name.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum IterOp {
    PullOne,
    PushExactly,
    PushAtLeast,
    PushAll,
    PushUntilLazy,
    SinkAll,
    SkipOne,
    SkipAtLeast,
    SkipAtLeastPullOne,
    CountOnly,
    BoolOnly,
}

pub(crate) struct IterProtoStep {
    /// The method's return value.
    pub ret: Value,
    /// The advanced cursor position.
    pub new_index: usize,
    /// Range of `items` the `push-*` family appends to the first array argument.
    pub append: Option<std::ops::Range<usize>>,
}

/// Compute the state transition for one index-advancing protocol call.
/// Returns `None` for `count-only` and `bool-only`, which advance nothing.
// Cost: O(1), plus O(k) for the `push-*` family's appended range, k = its length.
pub(crate) fn step(
    op: IterOp,
    items: &[Value],
    index: usize,
    args: &[Value],
) -> Option<IterProtoStep> {
    let len = items.len();
    let end = || Value::iteration_end();
    let arg_int = |v: Option<&Value>, default: i64| -> usize {
        v.map(crate::runtime::to_int).unwrap_or(default).max(0) as usize
    };
    let step = match op {
        IterOp::PullOne => {
            if index < len {
                IterProtoStep {
                    ret: items[index].clone(),
                    new_index: index + 1,
                    append: None,
                }
            } else {
                IterProtoStep {
                    ret: end(),
                    new_index: index,
                    append: None,
                }
            }
        }
        // push-exactly(@target, n) / push-at-least(@target, n): append up to n
        // elements; return the count delivered, or IterationEnd when the
        // source ran dry before reaching n.
        IterOp::PushExactly | IterOp::PushAtLeast => {
            let want = arg_int(args.get(1), 1);
            let take = len.saturating_sub(index).min(want);
            IterProtoStep {
                ret: if take < want {
                    end()
                } else {
                    Value::int(take as i64)
                },
                new_index: index + take,
                append: (take > 0).then(|| index..index + take),
            }
        }
        IterOp::PushAll | IterOp::PushUntilLazy => IterProtoStep {
            ret: end(),
            new_index: len.max(index),
            append: (index < len).then_some(index..len),
        },
        IterOp::SinkAll => IterProtoStep {
            ret: end(),
            new_index: len.max(index),
            append: None,
        },
        IterOp::SkipOne => {
            if index < len {
                IterProtoStep {
                    ret: Value::int(1),
                    new_index: index + 1,
                    append: None,
                }
            } else {
                IterProtoStep {
                    ret: Value::int(0),
                    new_index: index,
                    append: None,
                }
            }
        }
        IterOp::SkipAtLeast => {
            let want = arg_int(args.first(), 0);
            let available = len.saturating_sub(index);
            if available >= want {
                IterProtoStep {
                    ret: Value::int(1),
                    new_index: index + want,
                    append: None,
                }
            } else {
                IterProtoStep {
                    ret: Value::int(0),
                    new_index: len,
                    append: None,
                }
            }
        }
        IterOp::SkipAtLeastPullOne => {
            let want = arg_int(args.first(), 0);
            let available = len.saturating_sub(index);
            if available >= want && index + want < len {
                IterProtoStep {
                    ret: items[index + want].clone(),
                    new_index: index + want + 1,
                    append: None,
                }
            } else {
                IterProtoStep {
                    ret: end(),
                    new_index: len,
                    append: None,
                }
            }
        }
        IterOp::CountOnly | IterOp::BoolOnly => return None,
    };
    Some(step)
}

/// How many elements of `items` a protocol call needs to see before it can
/// answer, or `None` when the method wants the whole source.
// Cost: O(1).
pub(super) fn needed_len(op: IterOp, index: usize, args: &[Value]) -> Option<usize> {
    let arg_int = |v: Option<&Value>, default: i64| -> usize {
        v.map(crate::runtime::to_int).unwrap_or(default).max(0) as usize
    };
    match op {
        IterOp::PullOne | IterOp::SkipOne => Some(index + 1),
        IterOp::PushExactly | IterOp::PushAtLeast => Some(index + arg_int(args.get(1), 1)),
        IterOp::SkipAtLeast => Some(index + arg_int(args.first(), 0)),
        // The value *after* the skipped run, so one more than the skip itself.
        IterOp::SkipAtLeastPullOne => Some(index + arg_int(args.first(), 0) + 1),
        // `push-until-lazy` exists precisely to stop at a lazy boundary, so it
        // must not force; the rest consume the source to exhaustion.
        IterOp::PushAll | IterOp::SinkAll => None,
        IterOp::PushUntilLazy | IterOp::CountOnly | IterOp::BoolOnly => Some(index),
    }
}

impl crate::Interpreter {
    /// Top up an `Iterator` instance's materialised prefix from the lazy source
    /// it was built from, so a protocol call sees the elements it needs.
    ///
    /// `.iterator` snapshots whatever the source has produced so far. For a
    /// `gather` that has never been forced that is nothing, so `pull-one`
    /// stepped straight past the end and handed back the `IterationEnd`
    /// sentinel as an ordinary value — `S.new.allrows.iterator.pull-one`
    /// answered `"IterationEnd"` instead of the first row (`DBIish`
    /// `t/05-mock.rakutest` test 12). The pull is bounded by what the call
    /// actually needs, so an infinite source stays lazy.
    ///
    /// Returns the topped-up items, or `None` when there was nothing to do.
    ///
    /// A source that cannot be forced propagates its error: draining an
    /// infinite source (`push-all` / `sink-all` over an infinite sequence or
    /// pipe) answers X::Cannot::Lazy rather than appending whatever prefix
    /// happened to be pulled and reporting the source as exhausted (#10846).
    pub(crate) fn iterator_topup_from_lazy_source(
        &mut self,
        source: Option<&Value>,
        op: IterOp,
        index: usize,
        args: &[Value],
        have: usize,
    ) -> Result<Option<Vec<Value>>, crate::value::RuntimeError> {
        let Some(ValueView::LazyList(list)) = source.map(Value::view) else {
            return Ok(None);
        };
        // Sinking a source whose elements have no side effects observes
        // nothing, so `sink-all` need not generate them: `(42 xx *).iterator
        // .sink-all` returns at once, as Rakudo's repeat iterator does
        // (S03-operators/repeat.t), instead of forcing an infinite source.
        if op == IterOp::SinkAll && Self::lazy_source_sink_is_inert(&list) {
            return Ok(None);
        }
        let pulled = match needed_len(op, index, args) {
            Some(need) if need <= have => return Ok(None),
            Some(need) => self.force_lazy_list_vm_n(&list, need)?,
            None => self.force_lazy_list_vm(&list)?,
        };
        Ok(Some(pulled).filter(|items| items.len() > have))
    }

    /// The elements a protocol call needs beyond the `have` already
    /// materialised from a lazy source: just the new tail, so the caller
    /// appends it in place. A `pull-one` loop then costs O(1) amortised per
    /// element, where [`Self::iterator_topup_from_lazy_source`] re-copied the
    /// whole prefix on every pull (O(n^2) for `(... xx *).iterator`).
    ///
    /// `None` when nothing was needed, or for a call that wants the whole
    /// source (`push-all`, `sink-all`), which keeps the full top-up.
    // Cost: O(k) for the k new elements, plus producing them.
    pub(crate) fn iterator_topup_tail_from_lazy_source(
        &mut self,
        source: Option<&Value>,
        op: IterOp,
        index: usize,
        args: &[Value],
        have: usize,
    ) -> Result<Option<Vec<Value>>, crate::value::RuntimeError> {
        let Some(ValueView::LazyList(list)) = source.map(Value::view) else {
            return Ok(None);
        };
        match needed_len(op, index, args) {
            Some(need) if need > have => {
                let tail = self.force_lazy_list_vm_window(&list, have, need)?;
                Ok(Some(tail).filter(|t| !t.is_empty()))
            }
            _ => Ok(None),
        }
    }

    /// The elements a built-in `Iterator` instance has left from its cursor on,
    /// for a consumer that drains it whole (`List.from-iterator`, a
    /// `PositionalBindFailover` coercion). An iterator over a lazy source holds
    /// only the prefix pulled so far, so the source is forced to exhaustion
    /// first, as `push-all` does.
    ///
    /// Cost: O(n), n = remaining elements (plus forcing the lazy source).
    pub(crate) fn iterator_remaining_items(
        &mut self,
        attrs: &crate::value::AttrMap,
    ) -> Result<Vec<Value>, crate::value::RuntimeError> {
        let mut all = match attrs.get("items").map(Value::view) {
            Some(ValueView::Array(values, ..)) => values.to_vec(),
            _ => Vec::new(),
        };
        let index = match attrs.get("index").map(Value::view) {
            Some(ValueView::Int(i)) if i >= 0 => i as usize,
            _ => 0,
        };
        if let Some(more) = self.iterator_topup_from_lazy_source(
            attrs.get("lazy_source"),
            IterOp::PushAll,
            index,
            &[],
            all.len(),
        )? {
            all = more;
        }
        all.extend(crate::builtins::iterator_construct::iterator_live_tail(
            attrs,
            all.len(),
        ));
        let index = index.min(all.len());
        Ok(all.split_off(index))
    }

    /// Whether producing `list`'s elements runs no user code and has no
    /// other observable effect: a pure sequence spec (`1..*`, `1, 3 ... *`),
    /// or `xx` repeating a plain (non-callable) value.
    ///
    /// Cost: O(1).
    fn lazy_source_sink_is_inert(list: &crate::value::LazyList) -> bool {
        if matches!(
            list.sequence_spec,
            Some(
                crate::value::SequenceSpec::Arithmetic { .. }
                    | crate::value::SequenceSpec::GeometricRat { .. }
                    | crate::value::SequenceSpec::Geometric { .. }
                    | crate::value::SequenceSpec::Succ
            )
        ) {
            return true;
        }
        let Some(pipe) = list.lazy_pipe.as_ref() else {
            return false;
        };
        let pipe = pipe.lock().unwrap();
        matches!(
            pipe.adaptor.as_deref(),
            Some(crate::value::PipeAdaptor::Repeat { .. })
        ) && !matches!(
            pipe.func.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        )
    }

    /// Append `vals` to the array passed as the `push-*` family's first
    /// argument, updating every binding that shares the array's identity.
    pub(crate) fn iterator_append_to_array_arg(&mut self, args: &[Value], vals: &[Value]) {
        if vals.is_empty() {
            return;
        }
        // An `IterationBuffer` target (`.push-all(my $b := nqp::create(
        // IterationBuffer))`, the ForwardIterables idiom) is appended in its
        // own storage, the way `nqp::push` on it is (#9419).
        if let Some(av) = args.first()
            && crate::runtime::nqp_ops_list::is_iteration_buffer(av)
        {
            let _ = Self::nqp_with_elems_mut("push-all", av, |items| {
                items.extend(vals.iter().cloned())
            });
            return;
        }
        if let Some(av) = args.first()
            && let ValueView::Array(existing, arr_kind) = av.view()
        {
            // `Array.push` stores each value in a fresh element container, so
            // an element container the iterator yields (an Array's own
            // iterator hands those out) is decontainerized here rather than
            // shared between the source and the target.
            let mut next = existing.to_vec();
            next.extend(vals.iter().map(Value::deref_container));
            let updated_array = Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(next)),
                arr_kind,
            );
            self.overwrite_array_bindings_by_identity(&existing, updated_array);
        }
    }
}
