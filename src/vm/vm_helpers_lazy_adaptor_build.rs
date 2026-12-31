//! Building lazy adaptor stages (#9159): the `Z`/`X`/`roundrobin` pipes and
//! the list-method intercept that turns `.skip`/`.rotor`/`.unique`/... on a
//! lazy invocant into a stage. The pull side lives in
//! `vm_helpers_lazy_adaptor.rs`.

use super::vm_helpers_lazy_adaptor::{is_infinite_operand, is_unbounded_operand, pull_operand_of};
use super::*;
use crate::core_ext::DistinctStateUniqueSquishExt;
use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::value::list_gen_rotor::{RotorCount, RotorSpec, RotorWindow};
use crate::value::{
    DistinctMode, DistinctState, IndexTransform, PipeAdaptor, PullOperand, RotorCycle, RowCombine,
};

impl Interpreter {
    /// A lazy `Z`/`zip` over `columns` when every column is unbounded (so the
    /// result is only as long as the shortest one, which nothing can measure
    /// up front). `None` when some column is a plain finite list: the caller
    /// zips eagerly, bounded by that column.
    // Cost: O(n), n = columns.
    pub(crate) fn lazy_zip_pipe(columns: &[Value], combine: RowCombine) -> Option<Value> {
        if columns.is_empty() || !columns.iter().all(is_unbounded_operand) {
            return None;
        }
        let operands = columns.iter().map(pull_operand_of).collect();
        Some(adaptor_pipe_value(
            columns[0].clone(),
            Value::NIL,
            PipeAdaptor::Zip { operands, combine },
        ))
    }

    /// A lazy `X`/`cross` over `columns` when any column is infinite.
    // Cost: O(n), n = columns.
    pub(crate) fn lazy_cross_pipe(columns: &[Value], combine: RowCombine) -> Option<Value> {
        if columns.is_empty() || !columns.iter().any(is_infinite_operand) {
            return None;
        }
        // An itemized operand (`@b.item X ...`, `$(1, 2) X ...`) is one element
        // of its column, as on the finite path (`cross_operand_list`), not its
        // items. So is an object, or anything else that is no list (#24801).
        let operands: Vec<PullOperand> = columns
            .iter()
            .map(|c| {
                if super::vm_helpers_lazy_adaptor::is_item_seq(c)
                    || c.is_quanthash()
                    || matches!(c.view(), ValueView::Array(_, kind) if kind.is_itemized())
                    || matches!(
                        c.view(),
                        ValueView::Instance { .. }
                            | ValueView::Mixin(..)
                            | ValueView::Pair(..)
                            | ValueView::ValuePair(..)
                            | ValueView::Rat(..)
                            | ValueView::FatRat(..)
                            | ValueView::Complex(..)
                    )
                {
                    PullOperand::Segments(vec![c.clone()])
                } else if matches!(c.view(), ValueView::Hash(..)) {
                    PullOperand::Segments(crate::runtime::value_to_list(c))
                } else {
                    pull_operand_of(c)
                }
            })
            .collect();
        let pos = vec![0; operands.len()];
        Some(adaptor_pipe_value(
            columns[0].clone(),
            Value::NIL,
            PipeAdaptor::Cross {
                operands,
                combine,
                pos,
                started: false,
            },
        ))
    }

    /// A lazy `roundrobin` over `streams` (already split per Rakudo's
    /// single-argument rule; a finite stream is passed as its element list).
    // Cost: O(n), n = streams.
    pub(crate) fn lazy_roundrobin_pipe(streams: Vec<Value>, slip: bool) -> Value {
        let alive = vec![true; streams.len()];
        let first = streams.first().cloned().unwrap_or(Value::NIL);
        let operands = streams.into_iter().map(PullOperand::Source).collect();
        adaptor_pipe_value(
            first,
            Value::NIL,
            PipeAdaptor::Roundrobin {
                operands,
                alive,
                slip,
            },
        )
    }

    /// A lazy list literal whose `parts` (runs of plain elements as `List`s,
    /// slipped lazy lists as themselves) are read one after another.
    // Cost: O(p), p = parts.
    /// A slipped `lazy`-marked part keeps the whole list `.is-lazy` even when
    /// every part is finite (`(1, |(lazy 2, 3)).is-lazy` is True).
    // Cost: O(p), p = parts.
    pub(crate) fn lazy_concat_pipe(parts: Vec<Value>) -> Value {
        let lazy_marked = parts
            .iter()
            .any(|p| matches!(p.view(), ValueView::LazyList(ll) if ll.is_lazy_marked()));
        let first = parts.first().cloned().unwrap_or(Value::NIL);
        let mut ll = LazyList::new_adaptor_pipe(
            first,
            Value::NIL,
            PipeAdaptor::Concat {
                parts,
                part: 0,
                base: 0,
            },
        );
        if lazy_marked {
            ll.mark_lazy();
        }
        Value::lazy_list(crate::gc::Gc::new(ll))
    }

    /// A list literal with slipped lazy lists (`(1, |[\*] 1..*)`,
    /// `[0, |(1...*)]`) as a lazy concatenation: each run of plain elements is
    /// one finite part, each slipped lazy list its own part, read in order.
    /// Rakudo keeps such a literal lazy (`.is-lazy` is True) and reifies only
    /// what is read. An `Array` literal (`is_real_array`) is an `Array` whose
    /// lazy tail is the concatenation (ADR-19760): reifying it itemizes each
    /// element as any array store does.
    // Cost: O(e), e = elements of the literal.
    pub(crate) fn lazy_literal_with_slipped_tail(
        elems: Vec<Value>,
        lazy_slots: &[usize],
        is_real_array: bool,
    ) -> Value {
        let finite_part = Value::array;
        let mut parts = Vec::with_capacity(lazy_slots.len() * 2 + 1);
        let mut run = Vec::new();
        let mut slots = lazy_slots.iter().peekable();
        for (i, elem) in elems.into_iter().enumerate() {
            if slots.peek() == Some(&&i) {
                slots.next();
                if !run.is_empty() {
                    parts.push(finite_part(std::mem::take(&mut run)));
                }
                parts.push(elem);
            } else {
                run.push(elem);
            }
        }
        if !run.is_empty() {
            parts.push(finite_part(run));
        }
        let list = Self::lazy_concat_pipe(parts);
        if is_real_array {
            Value::lazy_tailed_array(list)
        } else {
            Self::lazy_list_context(list)
        }
    }

    /// `.skip` / `.skip($n)` streamed over an unbounded receiver: the stream
    /// of `Any.skip` (`method_table::lazy_stream`, #9159). `None` for an
    /// argument only the eager implementation understands.
    // Cost: O(1).
    pub(crate) fn stream_skip(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let remaining = match args {
            [] => 1,
            [n] => match n.view() {
                ValueView::Int(n) => n.max(0) as usize,
                _ => return None,
            },
            _ => return None,
        };
        Some(adaptor_pipe_value(
            target.clone(),
            Value::NIL,
            PipeAdaptor::Skip { remaining },
        ))
    }

    /// `.tail($n)` streamed: the source runs when the result is read.
    /// `None` for a source without an end, which the call refuses, and for a
    /// count only the eager implementation reads.
    // Cost: O(1).
    pub(crate) fn stream_tail(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let n = counted_from_an_end(target, args)?;
        Some(adaptor_pipe_value(
            target.clone(),
            Value::NIL,
            PipeAdaptor::Last { n },
        ))
    }

    /// `.head(*-$n)` streamed, its count already read as `-$n`. `None` for
    /// every other count: `.head($n)` is a prefix read (`seq_prefix`).
    // Cost: O(1).
    pub(crate) fn stream_head(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let [count] = args else {
            return None;
        };
        let ValueView::Int(n) = count.view() else {
            return None;
        };
        if n >= 0 {
            return None;
        }
        Some(adaptor_pipe_value(
            target.clone(),
            Value::NIL,
            PipeAdaptor::ButLast {
                n: usize::try_from(n.unsigned_abs()).ok()?,
            },
        ))
    }

    /// `.rotate($n)` streamed: the first `$n` elements, which the call itself
    /// reads (`pulled_at_the_call`), come after the rest. `None` for a source
    /// without an end or with fewer elements, and for a rotation to the right.
    // Cost: O(n), n = the count.
    pub(crate) fn stream_rotate(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let n = match args {
            [] => 1,
            _ => counted_from_an_end(target, args)?,
        };
        if has_no_end(target) {
            return None;
        }
        let ValueView::LazyList(list) = target.view() else {
            return None;
        };
        let first = list.cache_window(0, n);
        if first.len() < n {
            return None;
        }
        let rest = adaptor_pipe_value(
            target.clone(),
            Value::NIL,
            PipeAdaptor::Skip { remaining: n },
        );
        Some(Self::lazy_concat_pipe(vec![rest, Value::array(first)]))
    }

    /// `.pairup` streamed: the stream of `Any.pairup` over an endless range,
    /// and its pull on an endless lazy list.
    // Cost: O(1).
    pub(crate) fn pairup_stage(target: &Value) -> Value {
        adaptor_pipe_value(target.clone(), Value::NIL, PipeAdaptor::Pairup)
    }

    /// `.rotor(...)` streamed: the stream of `Any.rotor`.
    // Cost: O(a), a = arguments.
    pub(crate) fn stream_rotor(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let (cycle, partial) = match Self::rotor_cycle_of(args) {
            Ok(cycle) => cycle?,
            // The eager implementation reports it.
            Err(_) => return None,
        };
        let cycle = match cycle {
            // The counts of a range, one after another.
            RotorCycle::Fixed(specs) if matches!(specs.as_slice(), [spec] if matches!(spec.count, RotorCount::Range { .. })) =>
            {
                let list = args.iter().find(|arg| arg.is_range())?.clone();
                RotorCycle::Pulled { list, len: None }
            }
            // A cycle that never advances would go on forever; the eager
            // implementation stops it, so leave it to that.
            RotorCycle::Fixed(specs) if !advances(&specs) => return None,
            other => other,
        };
        Some(rotor_stage(target.clone(), cycle, partial))
    }

    /// `.batch($n)` / `.batch(:elems($n))` streamed: the stream of `Any.batch`.
    // Cost: O(1).
    pub(crate) fn stream_batch(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let n = match args {
            [n] => match n.view() {
                ValueView::Int(n) => n,
                ValueView::Pair(k, v) if k == "elems" => crate::runtime::to_int(v),
                _ => return None,
            },
            _ => return None,
        };
        if n < 1 {
            return None;
        }
        Some(adaptor_pipe_value(
            target.clone(),
            Value::NIL,
            PipeAdaptor::Chunk {
                cycle: RotorCycle::Fixed(vec![RotorSpec {
                    count: RotorCount::Fixed(n as usize),
                    gap: 0,
                }]),
                turn: 0,
                partial: true,
                window: RotorWindow::default(),
            },
        ))
    }

    /// The Seq of `.unique`, `.repeated` or `.squish` over the finite `target`
    /// that compares each element as it is read.
    // Cost: O(a), a = arguments.
    pub(crate) fn distinct_seq(target: &Value, mode: DistinctMode, args: &[Value]) -> Value {
        Value::seq_deferred(crate::value::SeqSource::Gather(distinct_pipe(
            target, mode, args,
        )))
    }

    /// `.unique` streamed, with its `:as`/`:with` adverbs.
    // Cost: O(a), a = arguments.
    pub(crate) fn stream_unique(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        Some(distinct_pipe(target, DistinctMode::Unique, args))
    }

    /// `.repeated` streamed, with its `:as`/`:with` adverbs.
    // Cost: O(a), a = arguments.
    pub(crate) fn stream_repeated(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        Some(distinct_pipe(target, DistinctMode::Repeated, args))
    }

    /// `.squish` streamed, with its `:as`/`:with` adverbs.
    // Cost: O(a), a = arguments.
    pub(crate) fn stream_squish(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        Some(distinct_pipe(target, DistinctMode::Squish, args))
    }

    /// `.produce(&op)` streamed, for a left-associative infix of two
    /// arguments; any other callable takes the eager implementation.
    // Cost: O(1).
    pub(crate) fn stream_produce(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let [op] = args else {
            return None;
        };
        if !self.produce_streams(op) {
            return None;
        }
        Some(adaptor_pipe_value(
            target.clone(),
            Value::NIL,
            PipeAdaptor::Produce {
                op: op.clone(),
                acc: None,
            },
        ))
    }

    /// `.toggle(*@conditions, :$off)` streamed: the stream of `Any.toggle`, and
    /// what the eager method runs to its end.
    // Cost: O(a), a = arguments.
    pub(crate) fn stream_toggle(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let mut on = true;
        // `*@conditions` flattens an iterable argument (`xx *`); its elements
        // are pulled as the switch needs them.
        let mut parts = Vec::new();
        let mut run = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "off" => on = !value.truthy(),
                // Any other named argument is ignored (`*%_`).
                ValueView::Pair(..) => {}
                ValueView::Array(items, _) => run.extend(items.iter().cloned()),
                ValueView::Seq(_) | ValueView::LazyList(_) => {
                    if !run.is_empty() {
                        parts.push(Value::array(std::mem::take(&mut run)));
                    }
                    parts.push(arg.clone());
                }
                _ => run.push(arg.clone()),
            }
        }
        let tests = if parts.is_empty() {
            Value::array(run)
        } else {
            if !run.is_empty() {
                parts.push(Value::array(run));
            }
            Self::lazy_concat_pipe(parts)
        };
        let mut stage = LazyList::new_adaptor_pipe(
            target.clone(),
            Value::NIL,
            PipeAdaptor::Toggle {
                tests,
                turn: 0,
                current: None,
                on,
            },
        );
        // Not lazy, even over a list that is.
        stage.unmark_lazy();
        Some(Value::seq_deferred(crate::value::SeqSource::Gather(
            Value::lazy_list(crate::gc::Gc::new(stage)),
        )))
    }

    /// `.flatmap(&mapper)` streamed: Rakudo's own `.map(&mapper).flat`.
    // Cost: O(1).
    pub(crate) fn stream_flatmap(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        let mapped = self
            .dispatch_map_method(target.clone(), args.to_vec())
            // The eager implementation reports it.
            .ok()?;
        let ValueView::LazyList(list) = mapped.view() else {
            return None;
        };
        let mut flat = LazyList::new_index_pipe(mapped.clone(), IndexTransform::Flat);
        // As lazy as the `.map` is.
        if !list.is_genuinely_lazy() {
            flat.unmark_lazy();
        }
        Some(Value::lazy_list(crate::gc::Gc::new(flat)))
    }

    /// `.flat` with no argument streamed, as an index pipe over the receiver.
    // Cost: O(1).
    pub(crate) fn stream_flat(&mut self, target: &Value, args: &[Value]) -> Option<Value> {
        if !args.is_empty() {
            return None;
        }
        Some(Value::lazy_list(crate::gc::Gc::new(
            LazyList::new_index_pipe(target.clone(), IndexTransform::Flat),
        )))
    }
}

/// Splice a Slip's items into a list literal under construction, noting
/// where a genuinely lazy list (one `|` kept whole rather than reifying)
/// lands so the literal can stay lazy.
// Cost: O(k), k = items in the Slip.
pub(super) fn extend_with_slip_items(
    elems: &mut Vec<Value>,
    lazy_slots: &mut Vec<usize>,
    items: &[Value],
) {
    for item in items {
        if let ValueView::LazyList(ll) = item.view()
            && ll.renders_lazy_placeholder()
        {
            lazy_slots.push(elems.len());
        }
        elems.push(item.clone());
    }
}

fn adaptor_pipe_value(source: Value, func: Value, adaptor: PipeAdaptor) -> Value {
    Value::lazy_list(crate::gc::Gc::new(LazyList::new_adaptor_pipe(
        source, func, adaptor,
    )))
}

fn distinct_pipe(target: &Value, mode: DistinctMode, args: &[Value]) -> Value {
    let (as_fn, with_fn) = crate::runtime::methods_collection_ops::distinct_adverbs(mode, args);
    adaptor_pipe_value(
        target.clone(),
        Value::NIL,
        PipeAdaptor::Distinct(Box::new(DistinctState::new(mode, as_fn, with_fn))),
    )
}

/// Whether a round of `specs` uses up some element.
// Cost: O(s), s = specs.
fn advances(specs: &[RotorSpec]) -> bool {
    specs.iter().any(|spec| match spec.count {
        RotorCount::Fixed(n) => (n as i64).saturating_add(spec.gap) > 0,
        _ => true,
    })
}

/// A lazy `.rotor` of `source`.
// Cost: O(1).
pub(crate) fn rotor_stage(source: Value, cycle: RotorCycle, partial: bool) -> Value {
    adaptor_pipe_value(
        source,
        Value::NIL,
        PipeAdaptor::Chunk {
            cycle,
            turn: 0,
            partial,
            window: RotorWindow::default(),
        },
    )
}

/// A `Seq` of `elements` whose reader dies with `error` after the last one.
// Cost: O(1).
pub(crate) fn failing_stage(elements: Vec<Value>, error: RuntimeError) -> Value {
    let exception = match error.exception {
        Some(exception) => *exception,
        None => Value::str(error.message.to_string()),
    };
    adaptor_pipe_value(
        Value::array(elements),
        Value::NIL,
        PipeAdaptor::Fails { exception },
    )
}

/// Whether `target` is a lazy list the program can see to be without an end.
// Cost: O(1).
fn has_no_end(target: &Value) -> bool {
    match target.view() {
        ValueView::LazyList(list) => list.is_genuinely_lazy(),
        _ => target.is_range(),
    }
}

/// The count of a `.tail($n)` or `.rotate($n)` a stage over `target` answers:
/// a plain number that is not negative, on a source that may end.
// Cost: O(1).
fn counted_from_an_end(target: &Value, args: &[Value]) -> Option<usize> {
    let [count] = args else {
        return None;
    };
    if has_no_end(target) {
        return None;
    }
    match count.view() {
        ValueView::Int(n) => usize::try_from(n).ok(),
        _ => None,
    }
}
