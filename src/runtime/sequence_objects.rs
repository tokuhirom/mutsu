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
use crate::value::seq_gen::{EndpointKind, SeqGen, SeqGenOutcome, SeqMode};
use crate::value::{ClosureSeqState, LazyList, SeqClosureCount, SeqGeneratorShape, ValueView};

/// The terms computed at once. A class's own `cmp` need not get any closer to
/// the endpoint, so a longer sequence is lazy.
const OBJECT_PREFIX: usize = 100;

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

// Cost: O(1).
pub(super) fn is_pair(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Pair(..) | ValueView::ValuePair(..)
    )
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
        if is_pair(value) {
            return Ok(sequence::seq_endpoint_value_matches(value, endpoint));
        }
        Ok(sequence::seq_endpoint_value_matches(value, endpoint)
            || self.try_smart_match(value, endpoint)?)
    }

    /// Whether `endpoint` is a set, bag or mix that accepts `value`, its only
    /// element.
    // Cost: O(1) unless `endpoint` is one of these, then one smartmatch.
    pub(crate) fn set_endpoint_accepts(
        &mut self,
        value: &Value,
        endpoint: &Value,
    ) -> Result<bool, RuntimeError> {
        Ok(matches!(
            endpoint.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        ) && self.try_smart_match(value, endpoint)?)
    }

    /// Whether the type object `endpoint` accepts `value`.
    // Cost: O(1), plus the user `ACCEPTS` and `where` calls.
    pub(crate) fn type_endpoint_accepts(
        &mut self,
        value: &Value,
        endpoint: &Value,
    ) -> Result<bool, RuntimeError> {
        if let ValueView::Package(name) = endpoint.view() {
            let name = name.as_str();
            if matches!(name, "Any" | "Mu") || Self::seq_type_matches(value, name) {
                return Ok(true);
            }
        }
        self.object_endpoint_accepts(value, endpoint)
    }

    /// The sequence after a pair, a type object or one Bool: two of the same one in a row
    /// repeat for ever, and any other pair steps with its `.succ` (`.pred`
    /// when it is after the endpoint), which `Pair` does not have (`True.succ`
    /// is `True`, so `False ... *` goes on with `True`). `None` for
    /// other seeds.
    // Cost: O(s), s = seeds, plus the user methods called.
    pub(super) fn eval_pair_sequence(
        &mut self,
        seeds: &[Value],
        endpoint: Option<&Value>,
        exclusive: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(last) = seeds.last() else {
            return Ok(None);
        };
        let is_pair = matches!(
            last.view(),
            ValueView::Pair(..) | ValueView::ValuePair(..)
        );
        let is_bool = seeds.len() == 1 && matches!(last.view(), ValueView::Bool(_));
        if !is_pair && !is_bool && !matches!(last.view(), ValueView::Package(_)) {
            return Ok(None);
        }
        for (i, seed) in seeds.iter().enumerate() {
            if let Some(endpoint) = endpoint
                && self.object_endpoint_accepts(seed, endpoint)?
            {
                let kept = if exclusive { i } else { i + 1 };
                return Ok(Some(Value::seq(seeds[..kept].to_vec())));
            }
        }
        // No Bool lies between 0 and 1: the first step passes such an endpoint.
        if is_bool
            && let Some(end) = endpoint.filter(|end| end.is_numeric())
            && end.to_f64() > 0.0
            && end.to_f64() < 1.0
        {
            return Ok(Some(Value::seq(seeds.to_vec())));
        }
        let repeats = seeds.len() > 1
            && crate::value::identity::values_identical(&seeds[seeds.len() - 2], last);
        let step = if repeats {
            "*.self"
        } else if is_pair || is_bool {
            let after = match endpoint {
                Some(end) => dispatched_cmp_ordering(self, last, end)? == Ordering::Greater,
                None => false,
            };
            let method = if after { "pred" } else { "succ" };
            // Asked once here, so that a missing method is refused where the
            // sequence is made.
            self.call_method_with_values(last.clone(), method, Vec::new())?;
            if after { "*.pred" } else { "*.succ" }
        } else {
            return Ok(None);
        };
        let step = crate::runtime::prelude_source::parse_prelude_source(step)?.0;
        let step = self.eval_block_value(&step)?;
        let mut from = seeds.to_vec();
        from.push(step);
        let endpoint = endpoint.cloned().unwrap_or(Value::WHATEVER);
        self.eval_sequence(Value::array(from), endpoint, exclusive)
            .map(Some)
    }

    /// Whether the term of a sequence of Junctions matches `endpoint`: the
    /// match threads over its eigenstates.
    // Cost: one smartmatch per eigenstate.
    fn junction_term_ends(&mut self, term: &Value, endpoint: &Value) -> bool {
        let ValueView::Junction { kind, values } = term.view() else {
            return self.smart_match(term, endpoint);
        };
        let answers = values
            .iter()
            .map(|value| Value::truth(self.junction_term_ends(value, endpoint)))
            .collect();
        Value::junction(kind, answers).truthy()
    }

    /// The sequence from a lone Junction: each term is the `.succ` of the one
    /// before. `end` is the endpoint and whether it is a value, which then
    /// takes the place of the term that matches it (`any(1, 2) ... 5` ends in
    /// `any(3, 4), 5`); a code object or a regex keeps the term.
    // Cost: O(n) steps, each a `.succ` and a smartmatch, n = terms up to the
    // end, at most `OBJECT_PREFIX`; the terms after those are computed on
    // demand.
    pub(super) fn eval_junction_sequence(
        &mut self,
        seed: &Value,
        end: Option<(&Value, bool)>,
        exclusive: bool,
        after_end: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some((endpoint, true)) = end {
            if self.junction_term_ends(seed, endpoint) {
                let mut terms = if exclusive { vec![] } else { vec![endpoint.clone()] };
                terms.extend(after_end);
                return Ok(Value::seq(terms));
            }
            let generator_shape = SeqGeneratorShape::Closure(SeqClosureCount::Fixed(1));
            let seq_gen = SeqGen {
                mode: SeqMode::Junction,
                endpoint_kind: Some(EndpointKind::Value(endpoint.clone())),
                exclusive,
                first_seed: Some(seed.clone()),
                is_string_seq: false,
                use_codepoint: false,
                string_steps: false,
                digit_string_radix: None,
                string_product: false,
                rat_step: None,
                generator: None,
                generator_shape,
                endpoint_count: SeqClosureCount::Fixed(1),
            };
            let mut terms = vec![seed.clone()];
            if self.run_seq_gen(&seq_gen, &mut terms, OBJECT_PREFIX)?.ended {
                terms.extend(after_end);
                return Ok(Value::seq(terms));
            }
            let state = ClosureSeqState {
                generator: Value::NIL,
                generator_shape,
                endpoint: Some(endpoint.clone()),
                exclude_endpoint: exclusive,
                post_endpoint: after_end,
                finished: false,
                native: Some(Box::new(seq_gen)),
            };
            return Ok(super::sequence::ending_sequence_seq(terms, state));
        }
        self.succ_sequence(seed, end, after_end, exclusive)
    }

    /// The endless sequence of `first`, `first.succ`, ..., computed on demand.
    // Cost: O(1); each element is one `.succ`.
    pub(crate) fn endless_succ_seq(&mut self, first: Value) -> Result<Value, RuntimeError> {
        self.succ_sequence(&first, None, Vec::new(), false)
    }

    /// `items` followed by the elements from `current` on, computed on demand: a
    /// long walk (`Date.new(1, 1, 1) .. Duration.new(5)` never ends) must not
    /// keep `.head(3)` waiting.
    // Cost: O(i), i = `items`; each further element is one `.succ` and `after`.
    pub(crate) fn rest_of_walk(
        &mut self,
        items: Vec<Value>,
        current: Value,
        end: Value,
        excl_end: bool,
    ) -> Result<Value, RuntimeError> {
        const WALK: &str = "-> @items, $from, $end, $excl { gather { \
             take $_ for @items; \
             my $it = $from; \
             while $excl ?? $it before $end !! !($it after $end) { take $it; $it = $it.succ } } }";
        let walk = crate::runtime::prelude_source::parse_prelude_source(WALK)?.0;
        let walk = self.eval_block_value(&walk)?;
        self.call_sub_value(
            walk,
            vec![Value::array(items), current, end, Value::truth(excl_end)],
        )
    }

    /// `seed ... end`, stepped by `*.succ`.
    // Cost: as `eval_sequence`.
    fn succ_sequence(
        &mut self,
        seed: &Value,
        end: Option<(&Value, bool)>,
        after_end: Vec<Value>,
        exclusive: bool,
    ) -> Result<Value, RuntimeError> {
        // The generator code tests a code object or a regex itself.
        let step = crate::runtime::prelude_source::parse_prelude_source("*.succ")?.0;
        let step = self.eval_block_value(&step)?;
        let mut to = vec![end.map_or(Value::WHATEVER, |(endpoint, _)| endpoint.clone())];
        to.extend(after_end);
        self.eval_sequence(
            Value::array(vec![seed.clone(), step]),
            Value::array(to),
            exclusive,
        )
    }

    /// Append up to `max_gen` terms of a [`SeqMode::Junction`] sequence; the
    /// endpoint stands for the term that matches it.
    // Cost: O(max_gen) steps, each a `.succ` and a smartmatch per eigenstate.
    pub(super) fn run_junction_steps(
        &mut self,
        g: &SeqGen,
        result: &mut Vec<Value>,
        max_gen: usize,
    ) -> Result<SeqGenOutcome, RuntimeError> {
        let mut outcome = SeqGenOutcome::default();
        let Some(EndpointKind::Value(endpoint)) = &g.endpoint_kind else {
            return Ok(outcome);
        };
        for _ in 0..max_gen {
            let Some(last) = result.last().cloned() else {
                break;
            };
            let next = self.call_method_with_values(last, "succ", Vec::new())?;
            if self.junction_term_ends(&next, endpoint) {
                outcome.endpoint_reached = true;
                outcome.ended = true;
                if !g.exclusive {
                    result.push(endpoint.clone());
                }
                break;
            }
            result.push(next);
        }
        Ok(outcome)
    }

    /// The sequence from `seeds` to `endpoint`, or `None` when they are not
    /// objects of one class. A Pair (or the last entry of a Hash or a Set) is
    /// an object whatever the endpoint is: it has no `.succ`, so a reader that
    /// goes past the seeds gets an error.
    // Cost: O(s + n) steps of `run_object_steps`, s = seeds, n = elements of
    // the sequence, at most `OBJECT_PREFIX`; a longer one computes the rest on
    // demand.
    pub(super) fn eval_object_sequence(
        &mut self,
        seeds: &[Value],
        endpoint: &Value,
        exclusive: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        if seeds.is_empty() {
            return Ok(None);
        }
        let class = object_class(endpoint);
        // A lone object goes towards any other value as `cmp` orders the two;
        // an `Instant` or a `Duration`, being a `Real`, counts up towards a
        // `Date` or a type object, whatever their order.
        let is_moment = |v: &Value| {
            use crate::builtins::arith::{instance_instant_value, is_duration};
            is_duration(v) || instance_instant_value(v).is_some()
        };
        let lone = matches!(seeds, [seed] if object_class(seed).is_some_and(|of| class != Some(of)))
            && match endpoint.view() {
                ValueView::Str(_) | ValueView::Int(_) | ValueView::Num(_) | ValueView::Rat(..) => {
                    true
                }
                ValueView::Package(_) => !is_moment(&seeds[0]),
                _ => class.is_some() && !is_moment(&seeds[0]),
            };
        if !lone
            && !seeds.iter().all(is_pair)
            && (class.is_none() || !seeds.iter().all(|seed| object_class(seed) == class))
        {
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
        let last = items[items.len() - 1].clone();
        let side = dispatched_cmp_ordering(self, &last, endpoint)?;
        if side == Ordering::Equal {
            // The same object for ever: the general code repeats it lazily.
            return Ok(None);
        }
        let generator_shape = SeqGeneratorShape::Closure(SeqClosureCount::Fixed(1));
        let seq_gen = SeqGen {
            mode: SeqMode::Objects(side),
            endpoint_kind: Some(EndpointKind::Value(endpoint.clone())),
            exclusive,
            first_seed: seeds.first().cloned(),
            is_string_seq: false,
            use_codepoint: false,
            string_steps: false,
            digit_string_radix: None,
            string_product: false,
            rat_step: None,
            generator: None,
            generator_shape,
            endpoint_count: SeqClosureCount::Fixed(1),
        };
        // An error belongs to a reader that gets that far: the lazy
        // continuation below meets it again.
        let ended = self
            .run_seq_gen(&seq_gen, &mut items, OBJECT_PREFIX)
            .is_ok_and(|outcome| outcome.ended);
        if ended {
            return Ok(Some(Value::seq(items)));
        }
        let state = ClosureSeqState {
            generator: Value::NIL,
            generator_shape,
            endpoint: Some(endpoint.clone()),
            exclude_endpoint: exclusive,
            post_endpoint: Vec::new(),
            finished: false,
            native: Some(Box::new(seq_gen)),
        };
        Ok(Some(super::sequence::ending_sequence_seq(items, state)))
    }

    /// The endless sequence `seeds ... *` of objects, or `None` when the last
    /// seed is a number or a string. The last two seeds give the direction by
    /// `cmp`: two that are the same go on as that object, a lone one goes up.
    /// A list or a Pair has no `.succ` to go on by, so only two equal ones are
    /// taken here.
    // Cost: O(s) + one `cmp`, s = seeds; the terms are computed on demand.
    pub(super) fn eval_endless_object_sequence(
        &mut self,
        seeds: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(last) = seeds.last() else {
            return Ok(None);
        };
        let steps = object_class(last).is_some();
        if !steps && !matches!(last.view(), ValueView::Array(..) | ValueView::Pair(..) | ValueView::ValuePair(..)) {
            return Ok(None);
        }
        let side = match seeds {
            [.., before, _] => dispatched_cmp_ordering(self, before, last)?,
            _ => Ordering::Less,
        };
        if !steps && side != Ordering::Equal {
            return Ok(None);
        }
        let generator_shape = SeqGeneratorShape::Closure(SeqClosureCount::Fixed(1));
        let seq_gen = SeqGen {
            mode: SeqMode::Objects(side),
            endpoint_kind: None,
            exclusive: false,
            first_seed: seeds.first().cloned(),
            is_string_seq: false,
            use_codepoint: false,
            string_steps: false,
            digit_string_radix: None,
            string_product: false,
            rat_step: None,
            generator: None,
            generator_shape,
            endpoint_count: SeqClosureCount::Fixed(1),
        };
        let state = ClosureSeqState {
            generator: Value::NIL,
            generator_shape,
            endpoint: None,
            exclude_endpoint: false,
            post_endpoint: Vec::new(),
            finished: false,
            native: Some(Box::new(seq_gen)),
        };
        Ok(Some(Value::lazy_list(crate::gc::Gc::new(
            LazyList::new_closure_sequence(seeds.to_vec(), state),
        ))))
    }

    /// Append up to `max_gen` terms of a [`SeqMode::Objects`] sequence.
    // Cost: O(max_gen) steps, each a `.succ` or `.pred`, an `ACCEPTS` and a
    // `cmp`.
    pub(super) fn run_object_steps(
        &mut self,
        g: &SeqGen,
        side: Ordering,
        result: &mut Vec<Value>,
        max_gen: usize,
    ) -> Result<SeqGenOutcome, RuntimeError> {
        let mut outcome = SeqGenOutcome::default();
        let step = if side == Ordering::Less { "succ" } else { "pred" };
        let Some(EndpointKind::Value(endpoint)) = &g.endpoint_kind else {
            for _ in 0..max_gen {
                let Some(last) = result.last().cloned() else {
                    break;
                };
                result.push(match side {
                    Ordering::Equal => last,
                    _ => self.call_method_with_values(last, step, Vec::new())?,
                });
            }
            return Ok(outcome);
        };
        for _ in 0..max_gen {
            let Some(last) = result.last().cloned() else {
                break;
            };
            let next = self.call_method_with_values(last, step, Vec::new())?;
            outcome.endpoint_reached = self.object_endpoint_accepts(&next, endpoint)?;
            outcome.ended = outcome.endpoint_reached
                || dispatched_cmp_ordering(self, &next, endpoint)? != side;
            if !outcome.ended || (outcome.endpoint_reached && !g.exclusive) {
                result.push(next);
            }
            if outcome.ended {
                break;
            }
        }
        Ok(outcome)
    }
}
