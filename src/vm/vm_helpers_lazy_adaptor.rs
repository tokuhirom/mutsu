//! Stateful lazy list adaptors (#9159).
//!
//! A [`PipeAdaptor`] rides a lazy `map`/`grep` pipe stage ([`crate::value::MapGrepSpec`])
//! and turns one list method or list operator into a pull-driven iterator:
//! every step pulls only what it needs from its source(s) and emits zero or
//! more elements into the pipe's cache. The same code serves a finite reified
//! source and an infinite one, so no prefix cap is ever needed:
//! `(1..*).map(* + 1).rotor(2)`, `(1..*) Z (1..*)`, `((1..*) X (1, 2))[600]`
//! and `roundrobin(1..*, (5, 6))` all stream exactly as they do in Rakudo.

use super::*;
use crate::value::list_gen_rotor::{RotorCount, RotorSpec, RotorTake};
use crate::value::{PipeAdaptor, PullOperand, RotorCycle, RowCombine};

/// What one adaptor step produced.
struct AdaptorStep {
    out: Vec<Value>,
    /// The spec's `source_idx` after the step.
    next_idx: usize,
    /// Nothing more will ever be produced.
    done: bool,
}

impl AdaptorStep {
    fn finished(next_idx: usize) -> Self {
        Self {
            out: Vec::new(),
            next_idx,
            done: true,
        }
    }
}

/// Whether `v` is an operand a zip/cross/roundrobin cannot measure up front:
/// a lazy list, a Range with an infinite end, or a list extended by a
/// trailing `*`.
pub(crate) fn is_unbounded_operand(v: &Value) -> bool {
    match v.view() {
        ValueView::LazyList(_) => true,
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => crate::builtins::is_infinite_range(v),
        _ => extended_list(v).is_some() || lazy_segments(v).is_some(),
    }
}

/// Whether `v` is a `$`-itemized `Seq` (`my $s = gather {...}`): a zip or
/// cross product reads it as one element (`$s Z 1` is `((($s) 1))`), as it
/// does an itemized Array.
// Cost: O(1).
pub(super) fn is_item_seq(v: &Value) -> bool {
    v.is_seq_value()
        && matches!(v.view(), ValueView::Seq(body) if matches!(body.view(), crate::value::SeqView::ItemSeq))
}

/// Whether `v` holds elements and is no `Iterable`: a `Blob`, a `Uni`, a
/// `Capture`. `X` takes it for one item, where `Z` reads its elements.
// Cost: O(1).
pub(crate) fn is_uniterable_list(v: &Value) -> bool {
    let v = v.descalarize();
    matches!(v.view(), ValueView::Capture { .. } | ValueView::Uni(..))
        || crate::value::value_buf::buf_target(v).is_some()
}

/// Whether `v` is an operand a cross product may not finish: an infinite
/// Range, a genuinely lazy list, or one whose source is still open (a gather,
/// a closure sequence that has not met its end).
pub(crate) fn is_infinite_operand(v: &Value) -> bool {
    match v.view() {
        ValueView::LazyList(ll) => ll.is_genuinely_lazy() || ll.draws_on_open_source(),
        ValueView::Array(..) | ValueView::Seq(_) => lazy_segments(v).is_some(),
        _ => is_unbounded_operand(v),
    }
}

/// A list literal carrying a slipped lazy list as a direct element
/// (`(1, |map {...}, 0..*)`), which zips as one flattened sequence.
fn lazy_segments(v: &Value) -> Option<Vec<Value>> {
    match v.view() {
        ValueView::Array(items, kind)
            if !kind.is_itemized()
                && items
                    .iter()
                    .any(|item| matches!(item.view(), ValueView::LazyList(_))) =>
        {
            Some(items.to_vec())
        }
        _ => None,
    }
}

/// The elements before the `*` of a list whose last element is one
/// (`(1, 2, *)`): Rakudo's zip extends it by repeating its last real element,
/// or `Any` when it has none (`(*,)`).
// Cost: O(1) unless `items` is such a list, then O(n), n = its length.
fn elements_before_star(items: &[Value]) -> Option<Vec<Value>> {
    match items {
        [rest @ .., last] if matches!(last.view(), ValueView::Whatever) => Some(rest.to_vec()),
        _ => None,
    }
}

/// `v`'s real elements and the fill when `v` is a list extended by a trailing
/// `*` ([`elements_before_star`]).
// Cost: as `elements_before_star`; an unread `Seq` is read first.
fn extended_list(v: &Value) -> Option<(Vec<Value>, Value)> {
    let items = match v.view() {
        ValueView::Array(items, kind) if !kind.is_itemized() => elements_before_star(&items),
        ValueView::Seq(items) => elements_before_star(&items),
        _ => None,
    }?;
    let fill = items
        .last()
        .cloned()
        .unwrap_or_else(|| Value::package(crate::sym!("Any")));
    Some((items, fill))
}

pub(super) fn pull_operand_of(v: &Value) -> PullOperand {
    if let Some((items, fill)) = extended_list(v) {
        return PullOperand::Extended { items, fill };
    }
    match lazy_segments(v) {
        Some(items) => PullOperand::Segments(items),
        None => PullOperand::Source(crate::runtime::unbounded_range::pipe_source(v.clone())),
    }
}

impl Interpreter {
    /// The elements of a finite cross-product operand (a finite lazy list is
    /// reified).
    // Cost: O(e), e = elements of the operand.
    pub(crate) fn cross_operand_list(&mut self, v: &Value) -> Result<Vec<Value>, RuntimeError> {
        match v.view() {
            ValueView::LazyList(ll) => self.force_lazy_list_vm(&ll),
            _ if is_item_seq(v) || v.is_quanthash() || is_uniterable_list(v) => Ok(vec![v.clone()]),
            _ => Ok(crate::runtime::value_to_list(v)),
        }
    }

    /// The items of the finite operand `v` of `X`. When the tuples are Lists
    /// (`cells`) they hold an Array's elements themselves, as those of `Z` do:
    /// `for @a X 5 -> ($x is rw, $y) { $x++ }`.
    // Cost: O(e), e = elements of the operand.
    pub(super) fn cross_items(
        &mut self,
        v: &Value,
        cells: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        match cells.then(|| Self::zip_column_element_cells(v)).flatten() {
            Some(cells) => Ok(cells),
            None => self.cross_operand_list(v),
        }
    }

    /// Pull element `idx` of one adaptor operand (`None` once exhausted).
    // Cost: O(1) for a Range or reified list; a lazy list pulls up to `idx`.
    pub(super) fn pull_operand(
        &mut self,
        op: &PullOperand,
        idx: usize,
    ) -> Result<Option<Value>, RuntimeError> {
        match op {
            PullOperand::Source(v) => self.pull_source_element(v, idx),
            PullOperand::Extended { items, fill } => Ok(Some(
                items.get(idx).cloned().unwrap_or_else(|| fill.clone()),
            )),
            PullOperand::Segments(items) => {
                // Element `idx` of the flattened sequence: a plain element is
                // one position; a lazy child spans as many as it produces,
                // which is only known once it is exhausted.
                let mut base = 0usize;
                for item in items {
                    if let ValueView::LazyList(ll) = item.view() {
                        if let Some(v) = self.pull_source_element(item, idx - base)? {
                            return Ok(Some(v));
                        }
                        base += ll
                            .cache
                            .lock()
                            .unwrap_or_else(|e| e.into_inner())
                            .as_ref()
                            .map_or(0, Vec::len);
                    } else if base == idx {
                        return Ok(Some(item.clone()));
                    } else {
                        base += 1;
                    }
                }
                Ok(None)
            }
        }
    }

    /// Turn one zip/cross row into its output element.
    // Cost: O(n) operator calls, n = elements in the row.
    pub(super) fn combine_row(
        &mut self,
        combine: &RowCombine,
        mut row: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // An operator reads an element that is not there (`sub f { %h<a c> };
        // f() Z// 1, 2`); the value of a Pair and the rows of a plain `Z` keep
        // its container.
        let operands = match combine {
            RowCombine::Pair => 1,
            RowCombine::Infix(_) | RowCombine::SmartMatch => row.len(),
            RowCombine::List | RowCombine::With { .. } => 0,
        };
        row.iter_mut()
            .take(operands)
            .for_each(Value::read_missing_element);
        match combine {
            RowCombine::List => Ok(Value::array(row)),
            // ADR-0021 I2: data-minted pairs default positional, and the key
            // keeps its own value/type.
            RowCombine::Pair => match <[Value; 2]>::try_from(row) {
                // A Proxy key is FETCHed, as `MakePair` does.
                Ok([k, v]) => Ok(Value::value_pair(self.pair_key_fetching_proxy(k)?, v)),
                Err(row) => Ok(Value::array(row)),
            },
            RowCombine::SmartMatch if row.len() != 1 => {
                if let [left, right] = row.as_slice() {
                    return self.match_element_value(left, right);
                }
                for pair in row.windows(2) {
                    if !self.try_match_element(&pair[0], &pair[1])? {
                        return Ok(Value::FALSE);
                    }
                }
                Ok(Value::TRUE)
            }
            RowCombine::SmartMatch => Ok(row.into_iter().next().unwrap_or(Value::NIL)),
            RowCombine::Infix(op) => {
                // Rakudo hands `infix:<...>` the row as its one argument, so
                // `1 Z... 3` is `(1 3)` and `1 X^... 3` leaves out the 1.
                if Self::is_sequence_infix(op.as_str()) {
                    let name = Self::normalize_unicode_infix(op.as_str());
                    return self.call_infix_routine(name, &[Value::array(row)]);
                }
                let shape = crate::compiled_operator::InfixShape::lower(op.as_str());
                if row.len() > 2 {
                    return self.combine_long_row(op.as_str(), shape.as_ref(), row);
                }
                let mut it = row.into_iter();
                let mut acc = it.next().unwrap_or(Value::NIL);
                for r in it {
                    acc = self.eval_infix_shape(shape.as_ref(), &acc, &r)?;
                }
                Ok(acc)
            }
            RowCombine::With { func } => self.zip_with_combine_row(func, row),
        }
    }

    /// A row of three or more elements under `op`, grouped as `a op b op c`
    /// written out is: a comparison chains, `**` and `=>` group to the right.
    // Cost: O(n) operator calls, n = elements in the row.
    fn combine_long_row(
        &mut self,
        op: &str,
        shape: crate::compiled_operator::InfixRef<'_>,
        row: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        use super::vm_misc_ops::ReductionAssoc;
        match self.reduction_op_associativity(op) {
            ReductionAssoc::Chain => {
                for pair in row.windows(2) {
                    let holds = self.eval_infix_shape(shape, &pair[0], &pair[1])?;
                    if !holds.truthy() {
                        return Ok(holds);
                    }
                }
                Ok(Value::TRUE)
            }
            ReductionAssoc::Right => {
                let mut rest = row.into_iter().rev();
                let mut acc = rest.next().unwrap_or(Value::NIL);
                for left in rest {
                    acc = self.eval_infix_shape(shape, &left, &acc)?;
                }
                Ok(acc)
            }
            ReductionAssoc::Left | ReductionAssoc::List => {
                let mut rest = row.into_iter();
                let mut acc = rest.next().unwrap_or(Value::NIL);
                for right in rest {
                    // Two true operands settle an exclusive or: what follows
                    // cannot make the `Nil` true again.
                    if matches!(op, "^^" | "xor")
                        && self.eval_truthy_result(&acc)?
                        && self.eval_truthy_result(&right)?
                    {
                        return Ok(Value::NIL);
                    }
                    acc = self.eval_infix_shape(shape, &acc, &right)?;
                }
                Ok(acc)
            }
        }
    }

    /// Run one step of the adaptor stage of `list` (a pipe carrying
    /// `MapGrepSpec::adaptor`), appending what it produced to the cache.
    ///
    /// The adaptor is moved out of the spec for the duration of the step (its
    /// state can be large -- a `unique` seen-set -- so it is never cloned per
    /// step); a re-entrant pull of the same list meanwhile finds
    /// `PipeAdaptor::Busy` and is refused rather than corrupting the state.
    // Cost: O(1) amortized pulls per emitted element for every adaptor except
    // `rotor` with overlap (re-reads `count` elements per chunk) and
    // `unique`/`repeated` with `:with` (O(u) comparator calls).
    pub(super) fn step_lazy_adaptor(&mut self, list: &LazyList) -> Result<(), RuntimeError> {
        let (source, func, idx, adaptor) = {
            let Some(pipe) = list.lazy_pipe.as_ref() else {
                return Ok(());
            };
            let mut spec = pipe.lock().unwrap_or_else(|e| e.into_inner());
            (
                spec.source.clone(),
                spec.func.clone(),
                spec.source_idx,
                spec.adaptor
                    .as_mut()
                    .map(|a| std::mem::replace(a.as_mut(), PipeAdaptor::Busy)),
            )
        };
        let Some(mut adaptor) = adaptor.filter(|a| !matches!(a, PipeAdaptor::Busy)) else {
            return Err(RuntimeError::new(
                "Cannot pull from a lazy list while it is producing its next element",
            ));
        };
        let step = self.run_adaptor_step(&source, &func, idx, &mut adaptor);
        let Some(pipe) = list.lazy_pipe.as_ref() else {
            return Ok(());
        };
        let mut spec = pipe.lock().unwrap_or_else(|e| e.into_inner());
        spec.adaptor = Some(Box::new(adaptor));
        let step = match step {
            Ok(step) => step,
            Err(e) => {
                // A callback may end the sequence (`last`) like it does a map.
                if e.is_own_last() {
                    spec.done = true;
                    return Ok(());
                }
                return Err(e);
            }
        };
        spec.source_idx = step.next_idx;
        if step.done {
            spec.done = true;
        }
        drop(spec);
        if !step.out.is_empty() {
            list.cache
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .get_or_insert_with(Vec::new)
                .extend(step.out);
        }
        Ok(())
    }

    /// Spec number `turn` of a `.rotor` cycle, counted over all rounds; `None`
    /// for a cycle without specs.
    // Cost: O(1) plus one pull for a cycle that is read as it is needed.
    fn rotor_spec_at(
        &mut self,
        cycle: &mut RotorCycle,
        turn: usize,
    ) -> Result<Option<RotorSpec>, RuntimeError> {
        match cycle {
            RotorCycle::Fixed(specs) => Ok(specs.get(turn % specs.len().max(1)).cloned()),
            RotorCycle::Pulled { list, len } => {
                if len.is_none() {
                    if let Some(spec) = self.pull_source_element(list, turn)? {
                        return Self::rotor_spec_of(&spec).map(Some);
                    }
                    *len = Some(turn);
                }
                match *len {
                    Some(n) if n > 0 => {
                        let spec = self.pull_source_element(list, turn % n)?;
                        spec.map(|spec| Self::rotor_spec_of(&spec)).transpose()
                    }
                    _ => Ok(None),
                }
            }
        }
    }

    fn run_adaptor_step(
        &mut self,
        source: &Value,
        func: &Value,
        idx: usize,
        adaptor: &mut PipeAdaptor,
    ) -> Result<AdaptorStep, RuntimeError> {
        let one = |out: Vec<Value>, next_idx: usize| AdaptorStep {
            out,
            next_idx,
            done: false,
        };
        match adaptor {
            // Cost: O(1) per step over a source that indexes in O(1); the
            // first step jumps the whole skipped run in one indexed pull
            // (which still reifies the source in order up to it) instead of
            // one step per skipped element.
            PipeAdaptor::Skip { remaining } => {
                let at = idx.saturating_add(std::mem::take(remaining));
                let Some(elem) = self.pull_source_element(source, at)? else {
                    return Ok(AdaptorStep::finished(at));
                };
                Ok(one(vec![elem], at + 1))
            }
            // The element after the last one is not asked for.
            PipeAdaptor::Take { n } => {
                if idx >= *n {
                    return Ok(AdaptorStep::finished(idx));
                }
                let Some(elem) = self.pull_source_element(source, idx)? else {
                    return Ok(AdaptorStep::finished(idx));
                };
                Ok(AdaptorStep {
                    out: vec![elem],
                    next_idx: idx + 1,
                    done: idx + 1 == *n,
                })
            }
            // Cost: O(e) pulls in the one step, e = elements of the source.
            PipeAdaptor::Last { n } => {
                let mut last = std::collections::VecDeque::new();
                let mut at = idx;
                while let Some(elem) = self.pull_source_element(source, at)? {
                    if last.len() == *n {
                        last.pop_front();
                    }
                    if *n > 0 {
                        last.push_back(elem);
                    }
                    at += 1;
                }
                Ok(AdaptorStep {
                    out: last.into(),
                    next_idx: at,
                    done: true,
                })
            }
            PipeAdaptor::ButLast { n } => {
                if self
                    .pull_source_element(source, idx.saturating_add(*n))?
                    .is_none()
                {
                    return Ok(AdaptorStep::finished(idx));
                }
                let elem = self.pull_source_element(source, idx)?;
                Ok(one(elem.into_iter().collect(), idx + 1))
            }
            PipeAdaptor::MultiMap {
                arity,
                grep,
                required,
                pending,
            } => {
                // A lazy list the last callback slipped is read to its end
                // (or as far as the consumer pulls) before the callback runs
                // again (#14295).
                if let Some((list, at)) = pending.take() {
                    if let Some(elem) = self.pull_source_element(&list, at)? {
                        *pending = Some((list, at + 1));
                        return Ok(one(vec![elem], idx));
                    }
                    return Ok(one(Vec::new(), idx));
                }
                let mut args = Vec::with_capacity(*arity);
                for i in 0..*arity {
                    match self.pull_source_element(source, idx + i)? {
                        Some(v) => args.push(v),
                        None if i == 0 => return Ok(AdaptorStep::finished(idx)),
                        // The final chunk is short: the callback still runs
                        // when the elements left cover its required
                        // positionals, as for `(1, 2, 3).map(-> $a, $b? { })`.
                        None if i >= *required => break,
                        None => return Err(RuntimeError::too_few_elements(*required, i)),
                    }
                }
                let next = idx + args.len();
                if *grep {
                    let verdict = self
                        .call_until_no_redo(|vm| {
                            vm.vm_call_on_value(func.clone(), args.clone(), None)
                        })
                        .and_then(|verdict| self.eval_predicate_truthy(&verdict));
                    return match verdict {
                        Ok(true) => Ok(one(vec![Value::array(args)], next)),
                        Ok(false) => Ok(one(Vec::new(), next)),
                        Err(e) if e.is_own_next() => Ok(one(Vec::new(), next)),
                        Err(e) => Err(e),
                    };
                }
                match self
                    .call_until_no_redo(|vm| vm.vm_call_on_value(func.clone(), args.clone(), None))
                    .and_then(|v| self.reify_lazy_slip_tail(v))
                {
                    Ok(v) if v.is_lazy_tail_slip() => {
                        *pending = Some((Self::lazy_slip_receiver(v, ""), 0));
                        Ok(one(Vec::new(), next))
                    }
                    Ok(v) => Ok(one(
                        match v.view() {
                            ValueView::Slip(items) => items.to_vec(),
                            _ => vec![v],
                        },
                        next,
                    )),
                    Err(e) if e.is_own_next() => Ok(one(Vec::new(), next)),
                    Err(e) => Err(e),
                }
            }
            PipeAdaptor::Chunk {
                cycle,
                turn,
                partial,
                window,
            } => {
                let step = |out: Vec<Value>, done: bool| {
                    Ok(AdaptorStep {
                        out,
                        next_idx: idx,
                        done,
                    })
                };
                let Some(spec) = self.rotor_spec_at(cycle, *turn)? else {
                    return step(Vec::new(), true);
                };
                *turn += 1;
                let (count, rest) = match spec.count {
                    RotorCount::Fixed(count) => (count, false),
                    _ => (usize::MAX, true),
                };
                let back = spec.gap.min(0).unsigned_abs();
                if back > count as u64 {
                    return Err(
                        crate::runtime::methods_collection_ops::rotor_gap_out_of_range(
                            count as i64,
                            spec.gap,
                        ),
                    );
                }
                let taken = window.take(count, spec.gap, |i| {
                    self.pull_source_element(source, i).map(|v| v.is_some())
                })?;
                let (indices, ended) = match taken {
                    RotorTake::Full(indices) => (indices, false),
                    // A trailing short sub-list is kept only under `:partial`.
                    RotorTake::Short(left) if (*partial || rest) && !left.is_empty() => {
                        (left, true)
                    }
                    RotorTake::Short(_) => return step(Vec::new(), true),
                };
                let mut chunk = Vec::with_capacity(indices.len());
                for i in indices {
                    chunk.extend(self.pull_source_element(source, i)?);
                }
                step(vec![Value::array(chunk)], ended)
            }
            PipeAdaptor::Distinct(state) => {
                let Some(elem) = self.pull_source_element(source, idx)? else {
                    return Ok(AdaptorStep::finished(idx));
                };
                let keep = self.distinct_admit(state, &elem)?;
                Ok(one(if keep { vec![elem] } else { Vec::new() }, idx + 1))
            }
            PipeAdaptor::Fails { exception } => match self.pull_source_element(source, idx)? {
                Some(elem) => Ok(one(vec![elem], idx + 1)),
                None => Err(RuntimeError::from_exception_value(exception.clone())),
            },
            PipeAdaptor::Pairup => {
                let Some(key) = self.pull_source_element(source, idx)? else {
                    return Ok(AdaptorStep::finished(idx));
                };
                let key = key.into_deref();
                if matches!(key.view(), ValueView::Pair(..) | ValueView::ValuePair(..)) {
                    return Ok(one(vec![key], idx + 1));
                }
                let Some(value) = self.pull_source_element(source, idx + 1)? else {
                    return Err(crate::builtins::method_table::odd_pairup_error());
                };
                Ok(one(
                    vec![Value::value_pair(key.deitemize_element(), value)],
                    idx + 2,
                ))
            }
            PipeAdaptor::Produce { op, acc } => {
                // Rakudo's one-behind emit order (see `eval_produce_over_items`):
                // a running value is emitted only once the NEXT reducer call
                // has succeeded, so `last` drops the pending value too.
                let Some(elem) = self.pull_source_element(source, idx)? else {
                    let out = acc.take().into_iter().collect();
                    return Ok(AdaptorStep {
                        out,
                        next_idx: idx,
                        done: true,
                    });
                };
                let Some(prev) = acc.take() else {
                    *acc = Some(elem);
                    return Ok(one(Vec::new(), idx + 1));
                };
                match self.produce_step(op, prev.clone(), elem) {
                    Ok(new_acc) => {
                        *acc = Some(new_acc);
                        Ok(one(vec![prev], idx + 1))
                    }
                    Err(e) if e.is_own_last() => Ok(AdaptorStep::finished(idx + 1)),
                    Err(e) if e.is_own_next() => {
                        *acc = Some(prev);
                        Ok(one(Vec::new(), idx + 1))
                    }
                    Err(e) => Err(e),
                }
            }
            PipeAdaptor::Toggle {
                tests,
                turn,
                current,
                on,
            } => {
                if current.is_none() {
                    *current = self.pull_source_element(tests, *turn)?;
                }
                // With no condition left the switch stays as it is, and
                // nothing comes any more once it is off.
                if current.is_none() && !*on {
                    return Ok(AdaptorStep::finished(idx));
                }
                let Some(elem) = self.pull_source_element(source, idx)? else {
                    return Ok(AdaptorStep::finished(idx));
                };
                if let Some(test) = current.clone() {
                    // Calling `Nil` gives `Nil`.
                    let verdict = if test.is_nil() {
                        Value::NIL
                    } else {
                        let answer = self.call_until_no_redo(|vm| {
                            vm.call_sub_value(test.clone(), vec![elem.clone()])
                        });
                        match answer {
                            // `next` passes over the element; the switch stays.
                            Err(signal) if signal.is_own_next() => {
                                return Ok(one(Vec::new(), idx + 1));
                            }
                            answer => answer?,
                        }
                    };
                    // A block ending in a regex literal (`{ /foo/ }`) matches
                    // it against its topic.
                    let verdict = self.eval_predicate_truthy(&verdict)?;
                    if verdict != *on {
                        *on = verdict;
                        *turn += 1;
                        *current = None;
                    }
                }
                Ok(one(if *on { vec![elem] } else { Vec::new() }, idx + 1))
            }
            PipeAdaptor::Zip { operands, combine } => {
                // Every column is read in each round, also in the one that
                // ends the zip, as rakudo does.
                let mut row = Vec::with_capacity(operands.len());
                for op in operands.iter() {
                    row.extend(self.pull_operand(op, idx)?);
                }
                if row.len() < operands.len() {
                    return Ok(AdaptorStep::finished(idx));
                }
                let combine = combine.clone();
                Ok(one(vec![self.combine_row(&combine, row)?], idx + 1))
            }
            PipeAdaptor::Cross {
                operands,
                combine,
                pos,
                started,
            } => {
                if *started {
                    // Advance the odometer: the last operand fastest; an
                    // exhausted operand wraps to 0 and carries into the one
                    // before it.
                    let mut j = operands.len();
                    loop {
                        if j == 0 {
                            return Ok(AdaptorStep::finished(idx));
                        }
                        j -= 1;
                        pos[j] += 1;
                        if self.pull_operand(&operands[j], pos[j])?.is_some() {
                            break;
                        }
                        pos[j] = 0;
                    }
                }
                *started = true;
                let mut row = Vec::with_capacity(operands.len());
                for (op, &p) in operands.iter().zip(pos.iter()) {
                    match self.pull_operand(op, p)? {
                        Some(v) => row.push(v),
                        // Only reachable on the first row: an empty operand
                        // makes the whole product empty.
                        None => return Ok(AdaptorStep::finished(idx)),
                    }
                }
                let combine = combine.clone();
                Ok(one(vec![self.combine_row(&combine, row)?], idx + 1))
            }
            PipeAdaptor::Repeat { remaining, fresh } => {
                if *remaining == Some(0) {
                    return Ok(AdaptorStep::finished(idx));
                }
                if let Some(r) = remaining.as_mut() {
                    *r -= 1;
                }
                let mut out = Vec::new();
                self.repeat_lhs_into(func, *fresh, &mut out)?;
                // A repetition that is an empty Slip contributes nothing, and
                // so would every later one: end the list instead of pulling
                // forever (`(Slip.new xx *).head(2)` is `()` in Rakudo).
                if out.is_empty() {
                    return Ok(AdaptorStep::finished(idx + 1));
                }
                Ok(one(out, idx + 1))
            }
            PipeAdaptor::Concat { parts, part, base } => {
                while let Some(src) = parts.get(*part) {
                    if let Some(v) = self.pull_source_element(src, idx - *base)? {
                        return Ok(one(vec![v], idx + 1));
                    }
                    *part += 1;
                    *base = idx;
                }
                Ok(AdaptorStep::finished(idx))
            }
            PipeAdaptor::ArrayCells => {
                self.reify_array_to(source, idx + 1)?;
                let there = source
                    .with_array_inplace(|data, _| idx < data.len())
                    .unwrap_or(false);
                match there.then(|| source.array_slot_ref(idx, true)).flatten() {
                    Some(cell) => Ok(one(vec![cell], idx + 1)),
                    None => Ok(AdaptorStep::finished(idx)),
                }
            }
            // `step_lazy_adaptor` refuses a Busy adaptor before getting here.
            PipeAdaptor::Busy => Ok(AdaptorStep::finished(idx)),
            PipeAdaptor::Roundrobin {
                operands,
                alive,
                slip,
            } => {
                let mut row = Vec::new();
                for (op, live) in operands.iter().zip(alive.iter_mut()) {
                    if !*live {
                        continue;
                    }
                    match self.pull_operand(op, idx)? {
                        Some(v) => row.push(v),
                        None => *live = false,
                    }
                }
                if row.is_empty() {
                    return Ok(AdaptorStep::finished(idx));
                }
                let out = if *slip { row } else { vec![Value::array(row)] };
                Ok(one(out, idx + 1))
            }
        }
    }
}
