use super::*;
use super::methods_collection_ops::sort::dispatched_cmp_ordering;
use super::sequence_exact::{ExactStart, exact_sequence_start};
use crate::value::seq_gen::{EndpointKind, SeqGen, SeqMode};

/// Size (bits of an integer, bytes of a string, items of a list) of a closure-sequence element
/// past which `eval_sequence` stops pre-computing its eager prefix.
pub(super) const SEQ_EAGER_PREFIX_MAX_SIZE: u64 = 4096;

/// A sequence with an end that `state` has not met after the terms in
/// `seeds`: a `Seq` that generates the rest as it is read, the way a gather
/// runs its body (ADR-11678), so every reader of a `Seq` sees all of its
/// terms and a reader of a few of them runs the generator for those only.
// Cost: O(1).
pub(super) fn ending_sequence_seq(seeds: Vec<Value>, state: crate::value::ClosureSeqState) -> Value {
    let list = crate::value::LazyList::new_closure_sequence(seeds, state);
    Value::seq_deferred(crate::value::SeqSource::Gather(Value::lazy_list(
        crate::gc::Gc::new(list),
    )))
}

impl Interpreter {



    /// `LAZY-LIST ... endpoint` where the left is a genuinely-INFINITE lazy
    /// sequence (a closure generator or an arithmetic/geometric `sequence_spec`):
    /// iterate the left's elements on demand and stop at `endpoint`. Returns
    /// `Ok(None)` for an endpoint shape this fast path does not handle (caller
    /// falls back to the generic deduction path). A `Whatever`/`Inf` endpoint
    /// (`@lazy ... *`) yields the lazy left unchanged.
    fn eval_sequence_from_lazy_left(
        &mut self,
        ll: &crate::gc::Gc<crate::value::LazyList>,
        right: &Value,
        exclusive: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        // `@lazy ... *` — the result is the same infinite lazy list.
        if matches!(right.view(), ValueView::Whatever)
            || matches!(right.view(), ValueView::Num(f) if f == f64::INFINITY)
        {
            return Ok(Some(Value::lazy_list(ll.clone())));
        }
        // A single-element endpoint list (`... (pred,)`) unwraps to its element.
        let endpoint = match right.view() {
            ValueView::Array(items, ..) if items.len() == 1 => items[0].clone(),
            ValueView::Array(..) => return Ok(None),
            _ => right.clone(),
        };
        enum End {
            Value(Value),
            Closure(Value),
            Regex(String),
        }
        let end = match endpoint.view() {
            ValueView::Sub(_) => End::Closure(endpoint.clone()),
            ValueView::Regex(pat) => End::Regex(pat.to_string()),
            ValueView::Whatever => return Ok(Some(Value::lazy_list(ll.clone()))),
            _ => End::Value(endpoint.clone()),
        };
        // Cap the pull to avoid an unbounded loop if the endpoint is never met.
        const LAZY_LEFT_CAP: usize = 1_000_000;
        let mut result: Vec<Value> = Vec::new();
        for i in 0..LAZY_LEFT_CAP {
            let pulled = self.force_lazy_list_vm_n(ll, i + 1)?;
            if pulled.len() <= i {
                // Left sequence exhausted before the endpoint matched.
                return Ok(Some(Value::array(result)));
            }
            let elem = pulled[i].clone();
            let hit = match &end {
                End::Closure(closure_val) => self
                    .call_sub_value(closure_val.clone(), vec![elem.clone()])?
                    .truthy(),
                End::Regex(pat) => crate::runtime::runtime_init::surface_regex_error(Ok(self
                    .regex_find_first(pat, &elem.to_string_value())
                    .is_some()))?,
                End::Value(ep) if matches!(ep.view(), ValueView::Instance { .. }) => {
                    self.object_endpoint_accepts(&elem, ep)?
                }
                End::Value(ep) => seq_endpoint_value_matches(&elem, ep),
            };
            if hit {
                if !exclusive {
                    result.push(elem);
                }
                return Ok(Some(Value::array(result)));
            }
            result.push(elem);
        }
        Ok(Some(Value::array(result)))
    }


    pub(super) fn eval_sequence(
        &mut self,
        left: Value,
        right: Value,
        exclusive: bool,
    ) -> Result<Value, RuntimeError> {
        // The `...` seeds and endpoint are pure VALUES (pattern deduction and the
        // termination test compare them). A List `(...)` now aliases its
        // scalar-var elements into shared `ContainerRef` cells, so `($start, {…}
        // ... 1)` would hand the deduction a cell for `$start`; the endpoint test
        // `element == 1` then never matches the initial cell and the sequence
        // overruns (`(1, {…} ... 1)` yielded `1 4 2 1` instead of `1`). Deref any
        // cell in the left seeds and the right endpoint up front.
        //
        // ADR-0040 slices 1-2: the `...` operator DECOMPOSES its seed operand
        // into deduction seeds, so an operand that is itemized only because it
        // came out of an `Array`/`Hash` element must be seen through — raku's
        // `$(1,2) ... 10` is `(1, 2, 3, 4, 5, …)`, not a sequence whose first
        // element is the whole itemized list. (`roast/S03-sequence/exhaustive.t`
        // stages its seeds as `my @tests = …, [(1/4,1/2,1),(8,9)], …` and calls
        // `infix:<...>(|seed)`.) This is the same receiver-vs-element
        // distinction `value_to_list_for_receiver` draws.
        let left = left.deitemize_element();
        let right = right.deitemize_element();
        Self::unhandled_failure_error(&right)?;
        // A Seq at the end is a list like any other, once it has been read.
        let right = if right.is_seq_value() {
            self.read_unread_seq(&right)?;
            Value::array(Self::value_to_list(&right))
        } else {
            right
        };
        match left.view() {
            ValueView::Array(seeds, _) => {
                for seed in seeds.iter() {
                    Self::unhandled_failure_error(&seed.deref_container())?;
                }
            }
            _ => Self::unhandled_failure_error(&left)?,
        }
        // A lazy-tailed Array seeds the sequence as its lazy view
        // (ADR-19760). One whose source ends is read whole first, as rakudo
        // reifies it (`my @abc = lazy <a b c>; @abc ... *` leaves `@abc`
        // eager), and its elements become the deduction seeds.
        let left_array = left.deref_container();
        if left_array
            .with_array_inplace(|data, _| {
                data.is_lazy()
                    && data.lazy_tail.as_deref().is_some_and(|tail| {
                        !matches!(tail.source.view(), ValueView::LazyList(ll) if ll.is_lazy_infinite())
                    })
            })
            .unwrap_or(false)
        {
            self.reify_array_all(&left_array)?;
        }
        let left = Self::lazy_array_view(&left_array).unwrap_or(left);
        let values_of = |operand: Value| match operand.view() {
            ValueView::Array(items, kind) if items.iter().any(Value::is_container_ref) => {
                Value::array_with_kind(
                    crate::value::Value::array_arc(
                        items.iter().map(Value::deref_container).collect(),
                    ),
                    kind,
                )
            }
            ValueView::Slip(items) => {
                Value::array(items.iter().map(Value::deref_container).collect())
            }
            _ => operand.into_deref(),
        };
        let left = values_of(left);
        // The endpoint is the first of a list (`1, 2 ... $end, 7`).
        let right = nil_end_as_any(crate::runtime::seq_helpers::allomorph_number(&values_of(
            right,
        )));
        if matches!(right.view(), ValueView::Array(items, ..) if items.is_empty()) {
            return Err(sequence_empty_endpoint_error());
        }
        // A genuinely-INFINITE lazy left operand IS itself the generator: iterate
        // it against the endpoint instead of deducing a new pattern from its
        // realized prefix (`@primes ...^ * > sqrt $n`, where `@primes` is the lazy
        // `2,3,5,-> $p {…} … *`). A merely `lazy`-marked FINITE list
        // (`lazy <a b c>`) falls through so its elements become deduction seeds.
        if let ValueView::LazyList(ll) = left.view()
            && (ll.closure_seq.is_some()
                || ll.sequence_spec.is_some()
                || ll.scan_spec.is_some()
                // An infinite pipe too (`(1..*).map(* * 2) ... 10`, and the
                // lazy view of a lazy-tailed `@` array, ADR-19760).
                || ll.is_lazy_infinite())
            && let Some(res) = self.eval_sequence_from_lazy_left(&ll, &right, exclusive)?
        {
            return Ok(res);
        }
        if let ValueView::Array(items, ..) = right.view()
            && items.len() > 1
        {
            // Parenthesized chained syntax `(a ... b, c, d ... e, f, g ... h)`
            // lowers to RHS waypoint items where nested `...` terms are already
            // evaluated (finite Arrays or infinite LazyLists). Reconstruct
            // segment seeds as:
            //   prev-endpoint + accumulated scalars + next-seq-start.
            let seq_bounds = |value: &Value| -> Option<(Value, Value)> {
                match value.view() {
                    ValueView::Array(inner, ..) if !inner.is_empty() => {
                        Some((inner[0].clone(), inner[inner.len() - 1].clone()))
                    }
                    ValueView::LazyList(ll) => ll
                        .cache
                        .lock()
                        .ok()
                        .and_then(|c| c.as_ref().and_then(|v| v.first().cloned()))
                        .map(|start| (start, Value::WHATEVER)),
                    _ => None,
                }
            };

            if let Some((mut prev_endpoint, _)) =
                seq_bounds(&items[0]).or_else(|| Some((items[0].clone(), items[0].clone())))
            {
                let mut saw_seq_waypoint = false;
                let mut pending_scalars: Vec<Value> = Vec::new();
                let mut chain_args: Vec<Value> = vec![left.clone()];

                for item in items.iter().skip(1) {
                    if let Some((seq_start, seq_end)) = seq_bounds(item) {
                        saw_seq_waypoint = true;
                        let mut seeds = vec![prev_endpoint.clone()];
                        seeds.append(&mut pending_scalars);
                        seeds.push(seq_start);
                        chain_args.push(Value::array(seeds));
                        prev_endpoint = seq_end;
                    } else {
                        pending_scalars.push(item.clone());
                    }
                }

                if saw_seq_waypoint {
                    let final_endpoint = if pending_scalars.is_empty() {
                        prev_endpoint
                    } else {
                        if pending_scalars.len() > 1 {
                            let mut seeds = vec![prev_endpoint];
                            seeds.extend(
                                pending_scalars[..pending_scalars.len() - 1].iter().cloned(),
                            );
                            chain_args.push(Value::array(seeds));
                        }
                        pending_scalars[pending_scalars.len() - 1].clone()
                    };
                    chain_args.push(final_endpoint);
                    return self.eval_chained_sequence(&chain_args, exclusive);
                }
            }
        }

        let seeds_raw = Self::value_to_list(&left);
        if seeds_raw.is_empty() {
            return Err(sequence_empty_error(
                "get sequence start value",
                "list",
            ));
        }

        // Every value matches `**`, so the first one ends the sequence.
        if matches!(right.view(), ValueView::HyperWhatever)
            && let Some(first) = seeds_raw
                .first()
                .filter(|v| !matches!(v.view(), ValueView::Sub(_) | ValueView::Routine { .. }))
        {
            let kept = if exclusive { vec![] } else { vec![first.clone()] };
            return Ok(Value::seq(kept));
        }

        // Separate seed values from generator closure
        let mut seeds: Vec<Value> = Vec::new();
        let mut generator: Option<Value> = None;
        for v in &seeds_raw {
            if matches!(v.view(), ValueView::Sub(_) | ValueView::Routine { .. }) {
                // The first closure generates every later term, so what is
                // written after it is never looked at.
                generator = Some(v.clone());
                break;
            } else {
                seeds.push(nil_as_any(v.clone()));
            }
        }
        if seeds.is_empty() {
            // All items were closures; use the closure as a zero-arg generator
            // e.g. { 3+2 } ... *
            // treat as if seeds = [] and generator produces values from scratch
        }

        // `<1>, <3> ... <9>` steps by its numbers; only the first element
        // keeps its text.
        let written_first = seeds.first().cloned();
        for seed in seeds.iter_mut().filter(|v| matches!(v.view(), ValueView::Mixin(..))) {
            *seed = crate::runtime::seq_helpers::allomorph_number(seed);
        }

        // `A, B ... C` steps by the numbers of the members in the same way.
        if generator.is_none() && seeds.len() > 1 {
            for seed in &mut seeds[1..] {
                if matches!(seed.view(), ValueView::Enum { .. }) && seed.range_endpoint().is_numeric() {
                    *seed = seed.range_endpoint();
                }
            }
        }

        // Parse endpoint: could be scalar, Inf/Whatever (None), closure (predicate),
        // regex, or array (first is limit, rest are extra)
        let (endpoint, endpoint_kind, extra_rhs) = match right.view() {
            // `False` accepts no term, so it never ends the sequence.
            ValueView::Bool(false) => (None, None, vec![]),
            ValueView::Num(f) if f == f64::INFINITY => (None, None, vec![]),
            ValueView::Whatever => (None, None, vec![]),
            ValueView::Junction { kind: _, values } => {
                // Junction endpoint: match against any of the junction values
                // Use the smallest/largest value as the effective endpoint for overshoot detection
                let _vals: Vec<Value> = values.iter().cloned().collect();
                (
                    Some(right.clone()),
                    Some(EndpointKind::Value(right.clone())),
                    vec![],
                )
            }
            ValueView::Array(items, ..) => {
                if items.is_empty() {
                    return Err(sequence_empty_endpoint_error());
                }
                let first = &items[0];
                let rest: Vec<Value> = items[1..].to_vec();
                match first.view() {
                    ValueView::Num(f) if f == f64::INFINITY => (None, None, rest),
                    ValueView::Whatever => (None, None, rest),
                    ValueView::Sub(_) => (
                        Some(first.clone()),
                        Some(EndpointKind::Closure(first.clone())),
                        rest,
                    ),
                    ValueView::Regex(pat) => (
                        Some(first.clone()),
                        Some(EndpointKind::Regex(pat.to_string())),
                        rest,
                    ),
                    _ => (
                        Some(first.clone()),
                        Some(EndpointKind::Value(first.clone())),
                        rest,
                    ),
                }
            }
            // Range as endpoint: expand to list, first element is endpoint, rest are extras
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => {
                let items = super::utils::value_to_list(&right);
                if items.is_empty() {
                    return Err(sequence_empty_endpoint_error());
                }
                let first = items[0].clone();
                let rest: Vec<Value> = items[1..].to_vec();
                (Some(first.clone()), Some(EndpointKind::Value(first)), rest)
            }
            ValueView::Sub(_) => (
                Some(right.clone()),
                Some(EndpointKind::Closure(right.clone())),
                vec![],
            ),
            ValueView::Regex(pat) => (
                Some(right.clone()),
                Some(EndpointKind::Regex(pat.to_string())),
                vec![],
            ),
            _ => (
                Some(right.clone()),
                Some(EndpointKind::Value(right.clone())),
                vec![],
            ),
        };

        // Two longer strings of one length step position by position, as their
        // range does, and like it reach the end whatever the `^` says
        // (`"aa" ...^ "ac"` is `aa ab ac`).
        let exclusive = exclusive
            && !matches!(
                (seeds.as_slice(), endpoint.as_ref().map(Value::view)),
                ([seed], Some(ValueView::Str(end)))
                    if generator.is_none()
                        && matches!(seed.view(), ValueView::Str(from)
                            if **from != **end
                                && from.chars().count() > 1
                                && from.chars().count() == end.chars().count())
            );

        // A lone enum member steps through the members of its enum.
        if generator.is_none()
            && extra_rhs.is_empty()
            && let [seed] = seeds.as_slice()
            && let Some(result) = self.eval_enum_sequence(seed, endpoint_kind.as_ref(), exclusive)?
        {
            return Ok(result);
        }

        // Objects step towards an endpoint of their class (`$date ... $later`).
        if generator.is_none()
            && extra_rhs.is_empty()
            && let Some(EndpointKind::Value(end)) = endpoint_kind.as_ref()
            && let Some(result) = self.eval_object_sequence(&seeds, end, exclusive)?
        {
            return Ok(result);
        }

        // Pairs and type objects are no numbers to count with.
        if generator.is_none()
            && extra_rhs.is_empty()
            && let Some(end) = match endpoint_kind.as_ref() {
                None => Some(None),
                Some(EndpointKind::Value(end)) => Some(Some(end)),
                Some(_) => None,
            }
            && let Some(result) = self.eval_pair_sequence(&seeds, end, exclusive)?
        {
            return Ok(result);
        }

        // Without an end the last two objects give the direction.
        if generator.is_none()
            && extra_rhs.is_empty()
            && endpoint_kind.is_none()
            && let Some(result) = self.eval_endless_object_sequence(&seeds)?
        {
            return Ok(result);
        }

        // Pairs without an end fail in the same way.
        if generator.is_none()
            && extra_rhs.is_empty()
            && endpoint_kind.is_none()
            && !seeds.is_empty()
            && seeds.iter().all(super::sequence_objects::is_pair)
        {
            let end = Value::num(f64::INFINITY);
            if let Some(result) = self.eval_object_sequence(&seeds, &end, exclusive)? {
                return Ok(result);
            }
        }

        // The first seed that is the endpoint ends the sequence, whatever the
        // seeds after it would have made of it (`1, 1 ... 1` is `(1)`).
        if let Some(EndpointKind::Value(ep)) = endpoint_kind.as_ref()
            && let Some(i) = seeds.iter().position(|s| Self::seq_values_equal(s, ep))
        {
            let mut result = seeds;
            result.truncate(if exclusive { i } else { i + 1 });
            result.extend(extra_rhs);
            return Ok(Value::array(result));
        }

        // A string stepping towards a number (`"5" ... 7`, `"c" ... 1`) uses
        // `.succ` or `.pred` until a term equals the number.
        let string_to_number = matches!(
            seeds.as_slice(),
            [seed] if matches!(seed.view(), ValueView::Str(_))
        ) && endpoint.as_ref().is_some_and(|ep| {
            !matches!(ep.view(), ValueView::Bool(_)) && complex_parts(ep).is_some()
        });

        let exact = match generator {
            None => exact_sequence_start(&seeds, endpoint_kind.as_ref()),
            Some(_) => None,
        };
        if let Some(ExactStart::Ended(mut terms)) = exact {
            terms.extend(extra_rhs);
            return Ok(Value::array(terms));
        }

        // Determine generation mode
        let mode = if generator.is_some() {
            SeqMode::Closure
        } else if let Some(ExactStart::Runs(terms, mode)) = exact {
            seeds = terms;
            mode
        } else if let Some(last) = seeds.last().filter(|v| steps_by_method(v)) {
            let after = match &endpoint_kind {
                Some(EndpointKind::Value(end)) => {
                    dispatched_cmp_ordering(self, last, end)? == std::cmp::Ordering::Greater
                }
                _ => false,
            };
            SeqMode::Arithmetic(if after { -1.0 } else { 1.0 })
        } else if has_complex_seed(&seeds) {
            SeqMode::Arithmetic(complex_step(&seeds, endpoint.as_ref()))
        } else if seeds.len() >= 2 {
            // Check if all seeds are numeric
            let floats: Vec<f64> = seeds.iter().filter_map(Self::seq_value_to_f64).collect();
            if floats.len() == seeds.len() {
                // Use the last few elements to determine pattern
                // First check: are ALL diffs equal? (pure arithmetic)
                let diffs: Vec<f64> = seeds
                    .windows(2)
                    .filter_map(|w| Self::seq_seed_gap(&w[0], &w[1]))
                    .collect();
                let all_diffs_equal = diffs.windows(2).all(|w| (w[0] - w[1]).abs() < 1e-12);

                if all_diffs_equal {
                    SeqMode::Arithmetic(diffs[diffs.len() - 1])
                } else if floats.len() >= 3 {
                    // Check if last 3 values form a geometric progression
                    let last3 = &floats[floats.len() - 3..];
                    let r1 = if last3[0].abs() > 1e-15 {
                        last3[1] / last3[0]
                    } else {
                        f64::NAN
                    };
                    let r2 = if last3[1].abs() > 1e-15 {
                        last3[2] / last3[1]
                    } else {
                        f64::NAN
                    };
                    if !r1.is_nan() && !r2.is_nan() && (r1 - r2).abs() < 1e-12 {
                        if let Some((num, den)) = Self::seq_geometric_ratio_rat(
                            &seeds[seeds.len() - 3],
                            &seeds[seeds.len() - 2],
                            &seeds[seeds.len() - 1],
                        ) {
                            SeqMode::GeometricRat(num, den)
                        } else {
                            SeqMode::Geometric(r2)
                        }
                    } else {
                        // The last three seeds decide, whatever came before.
                        let gaps = &diffs[diffs.len() - 2..];
                        let last = &seeds[seeds.len() - 3..];
                        if (gaps[0] - gaps[1]).abs() < 1e-12 {
                            SeqMode::Arithmetic(gaps[1])
                        } else {
                            // An endless sequence still hands out its seeds,
                            // and a seed may be the end of another.
                            SeqMode::Undeducible(last.to_vec())
                        }
                    }
                } else {
                    SeqMode::Arithmetic(diffs[diffs.len() - 1])
                }
            } else {
                // String constant sequences: check if all seeds are equal strings
                let all_str = seeds.iter().all(|v| matches!(v.view(), ValueView::Str(_)));
                if all_str && seeds.len() >= 2 {
                    let all_same = seeds.windows(2).all(|w| {
                        if let (ValueView::Str(a), ValueView::Str(b)) = (w[0].view(), w[1].view()) {
                            *a == *b
                        } else {
                            false
                        }
                    });
                    let str_endpoint = match endpoint.as_ref().map(Value::view) {
                        Some(ValueView::Str(ep)) => Some(ep.clone()),
                        _ => None,
                    };
                    if all_same && str_endpoint.is_none() {
                        SeqMode::Arithmetic(0.0) // constant string sequence
                    } else {
                        // Check direction from last two strings
                        let last_two = &seeds[seeds.len() - 2..];
                        if let (ValueView::Str(a), ValueView::Str(b)) =
                            (last_two[0].view(), last_two[1].view())
                        {
                            let mut step = if *b < *a { -1.0 } else { 1.0 };
                            // A string endpoint gives the direction: from the
                            // last seed towards it.
                            if let Some(ep) = str_endpoint {
                                step = if *b < ep { 1.0 } else { -1.0 };
                            }
                            SeqMode::Arithmetic(step)
                        } else {
                            SeqMode::Arithmetic(1.0)
                        }
                    }
                } else {
                    SeqMode::Arithmetic(1.0)
                }
            }
        } else if seeds.len() == 1 {
            // Single seed: determine direction from endpoint
            if let Some(ref ep) = endpoint {
                if let (Some(sv), Some(ev)) = (
                    Self::seq_value_to_f64(&seeds[0]),
                    Self::seq_value_to_f64(ep),
                ) {
                    if ev >= sv {
                        SeqMode::Arithmetic(1.0)
                    } else {
                        SeqMode::Arithmetic(-1.0)
                    }
                } else if let (ValueView::Str(s), ValueView::Str(e)) = (seeds[0].view(), ep.view())
                {
                    // String direction: compare codepoints
                    if *e >= *s {
                        SeqMode::Arithmetic(1.0)
                    } else {
                        SeqMode::Arithmetic(-1.0)
                    }
                } else if string_to_number {
                    SeqMode::Arithmetic(Self::seq_string_step_to_number(&seeds[0], ep))
                } else {
                    SeqMode::Arithmetic(1.0)
                }
            } else {
                SeqMode::Arithmetic(1.0) // infinite, default increasing
            }
        } else {
            // No seeds (only had a closure)
            SeqMode::Closure
        };

        // Carry the arithmetic step as an EXACT rational when the sequence is
        // arithmetic, every seed is Int/Rat, and the step is a genuine fraction
        // (`den != 1`). The generation step then adds the fraction exactly
        // (`0, 1/10 … 1` yields `0.1 0.2 0.3 …`, not float `0.30000000000000004`).
        // A whole-number step keeps the existing `seq_add` path so an integer
        // sequence (`1, 2 … 10`) stays `Int` rather than becoming `Rat`.
        let rat_step: Option<(i64, i64)> = if matches!(mode, SeqMode::Arithmetic(_))
            && seeds.len() >= 2
            && seeds.iter().all(|v| Self::seq_value_to_rat(v).is_some())
        {
            match Self::seq_rat_diff(&seeds[seeds.len() - 2], &seeds[seeds.len() - 1]) {
                Some((n, d)) if d != 1 => Some((n, d)),
                _ => None,
            }
        } else {
            None
        };

        // Check for "wrong side" sequences: arithmetic with endpoint on wrong side
        if let SeqMode::Arithmetic(step) = &mode
            && let Some(ref ep) = endpoint
            && let Some(ep_f) = Self::seq_value_to_f64(ep)
            && seeds.len() >= 2
        {
            let last_f = Self::seq_value_to_f64(seeds.last().unwrap()).unwrap_or(0.0);
            // A step of zero counts as downwards: `1, 1 ... 5` is empty.
            let down = *step <= 0.0 && seeds.iter().all(|s| Self::seq_value_to_f64(s).is_some());
            if (*step > 0.0 && ep_f < last_f) || (down && ep_f > last_f) {
                let mut result = Vec::new();
                for s in &seeds {
                    if let Some(sv) = Self::seq_value_to_f64(s) {
                        if *step > 0.0 && sv > ep_f {
                            break;
                        }
                        if down && sv < ep_f {
                            break;
                        }
                    }
                    if exclusive && Self::seq_values_equal(s, ep) {
                        break;
                    }
                    result.push(s.clone());
                }
                result.extend(extra_rhs);
                return Ok(Value::array(result));
            }
        }

        // Check for "wrong side" on geometric sequences too
        let geo_ratio_f64 = match &mode {
            SeqMode::Geometric(r) => Some(*r),
            SeqMode::GeometricRat(n, d) => Some(crate::value::rat_to_f64(*n, *d)),
            _ => None,
        };
        if let Some(ratio) = geo_ratio_f64
            && let Some(ref ep) = endpoint
            && let Some(ep_f) = Self::seq_value_to_f64(ep)
            && seeds.len() >= 2
        {
            let last_f = Self::seq_value_to_f64(seeds.last().unwrap()).unwrap_or(0.0);
            if ratio > 0.0 {
                // Non-alternating: check direction
                if (ratio > 1.0 && ep_f < last_f) || (ratio < 1.0 && ratio > 0.0 && ep_f > last_f) {
                    let mut result = Vec::new();
                    for s in &seeds {
                        if let Some(sv) = Self::seq_value_to_f64(s) {
                            if ratio > 1.0 && sv > ep_f {
                                break;
                            }
                            if ratio < 1.0 && sv < ep_f {
                                break;
                            }
                        }
                        if exclusive && Self::seq_values_equal(s, ep) {
                            break;
                        }
                        result.push(s.clone());
                    }
                    result.extend(extra_rhs);
                    return Ok(Value::array(result));
                }
            } else {
                // Alternating (negative ratio): check |value| against |endpoint|
                let abs_last = last_f.abs();
                let abs_ep = ep_f.abs();
                if ratio.abs() > 1.0 && abs_ep < abs_last {
                    // Check if endpoint is theoretically reachable
                    let first_f = Self::seq_value_to_f64(&seeds[0]).unwrap_or(1.0).abs();
                    let reachable = if first_f > 1e-15 {
                        let log_val = (abs_ep / first_f).ln() / ratio.abs().ln();
                        (log_val - log_val.round()).abs() < 1e-9 && log_val >= 0.0
                    } else {
                        false
                    };
                    if !reachable {
                        let mut result = Vec::new();
                        for s in &seeds {
                            if let Some(sv) = Self::seq_value_to_f64(s)
                                && sv.abs() > abs_ep
                            {
                                break;
                            }
                            if exclusive && Self::seq_values_equal(s, ep) {
                                break;
                            }
                            result.push(s.clone());
                        }
                        result.extend(extra_rhs);
                        return Ok(Value::array(result));
                    }
                }
            }
        }

        // Raku's `.count` of a closure endpoint, read once for the whole sequence.
        let endpoint_count = match &endpoint_kind {
            Some(EndpointKind::Closure(closure_val)) => self.sequence_closure_count(closure_val),
            _ => crate::value::SeqClosureCount::Fixed(1),
        };
        // For closure/regex endpoints, check if any seed already satisfies the predicate
        if !seeds.is_empty() {
            if let Some(EndpointKind::Closure(ref closure_val)) = endpoint_kind {
                for i in 0..seeds.len() {
                    if self.sequence_endpoint_matches(
                        closure_val,
                        endpoint_count,
                        &seeds[..i],
                        &seeds[i],
                    )? {
                        let end = if exclusive { i } else { i + 1 };
                        let mut result: Vec<Value> = seeds[..end].to_vec();
                        result.extend(extra_rhs);
                        return Ok(Value::array(result));
                    }
                }
            }
            if let Some(EndpointKind::Regex(ref pat)) = endpoint_kind {
                for (i, seed) in seeds.iter().enumerate() {
                    let s = seed.to_string_value();
                    let found = self.regex_find_first(pat, &s).is_some();
                    if crate::runtime::runtime_init::surface_regex_error(Ok(found))? {
                        let end = if exclusive { i } else { i + 1 };
                        let mut result: Vec<Value> = seeds[..end].to_vec();
                        result.extend(extra_rhs);
                        return Ok(Value::array(result));
                    }
                }
            }
        }

        // An arithmetic sequence emits only its *first* seed verbatim; every later
        // element — including the remaining seeds — is `previous + step`, so it
        // takes the numeric type of that addition rather than the type the seed
        // was written with. `0.1, 2 … 3` is `(0.1, 2.0)`, not `(0.1, 2)`, and
        // `1e0, 2 … 4` is all `Num`. Re-derive the later seeds with a *typed* step
        // (`seeds[1] - seeds[0]`, following Raku's Int/Rat/Num promotion) so both
        // they and the values generated from the last seed get the right type.
        // Only when ALL seeds already form one consistent arithmetic progression
        // (each gap equal, within tolerance) — a "misleading" prefix like
        // `1, 1, 1, 2, 3 ...` keeps its literal seeds and only the tail is
        // arithmetic, so it must be left untouched (mirrors the `all_geometric`
        // guard below).
        if matches!(mode, SeqMode::Arithmetic(_)) && seeds.len() > 1 {
            let floats: Vec<f64> = seeds.iter().filter_map(Self::seq_value_to_f64).collect();
            let all_arithmetic = floats.len() == seeds.len() && {
                let step0 = floats[1] - floats[0];
                floats
                    .windows(2)
                    .all(|w| ((w[1] - w[0]) - step0).abs() < 1e-12)
            };
            if all_arithmetic {
                let step = crate::builtins::arith::arith_sub(seeds[1].clone(), seeds[0].clone());
                for i in 1..seeds.len() {
                    match crate::builtins::arith::arith_add(seeds[i - 1].clone(), step.clone()) {
                        Ok(v) => seeds[i] = v,
                        Err(_) => break,
                    }
                }
            }
        }

        // For geometric sequences with non-integer ratio, re-derive seeds (except first)
        // from the geometric formula to match Raku behavior:
        // (81, 27, 9 ... 1) gives (81, 27.0, 9.0, 3.0, 1.0)
        // Only apply when ALL seeds form a consistent geometric progression
        if let SeqMode::GeometricRat(num, den) = &mode {
            let ratio_f = *num as f64 / *den as f64;
            let all_geometric = seeds.len() >= 3 && {
                let floats: Vec<f64> = seeds.iter().filter_map(Self::seq_value_to_f64).collect();
                floats.len() == seeds.len()
                    && floats
                        .windows(2)
                        .all(|w| w[0].abs() > 1e-15 && ((w[1] / w[0]) - ratio_f).abs() < 1e-12)
            };
            if all_geometric && seeds.len() > 1 {
                let has_rational_seed = seeds
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::Rat(_, _)));
                if has_rational_seed {
                    for s in seeds.iter_mut().skip(1) {
                        if let Some(i) = s.as_int() {
                            *s = make_rat(i, 1);
                        }
                    }
                }
                let first = seeds[0].clone();
                for i in 1..seeds.len() {
                    seeds[i] = Self::seq_mul_rat(&seeds[i - 1], *num, *den);
                }
                seeds[0] = first; // keep first seed as-is
            }
        } else if let SeqMode::Geometric(ratio) = &mode
            && *ratio != ratio.floor()
            && seeds.len() > 1
        {
            for s in seeds.iter_mut().skip(1) {
                if let Some(i) = s.as_int() {
                    *s = Value::num(i as f64);
                }
            }
        }

        // After seed re-derivation, check if any seed matches a type endpoint
        if !seeds.is_empty()
            && let Some(EndpointKind::Value(ref ep_val)) = endpoint_kind
            && let ValueView::Package(_) = ep_val.view()
        {
            for (i, s) in seeds.iter().enumerate() {
                if self.type_endpoint_accepts(s, ep_val)? {
                    let end = if exclusive { i } else { i + 1 };
                    let mut result: Vec<Value> = seeds[..end].to_vec();
                    result.extend(extra_rhs);
                    return Ok(Value::array(result));
                }
            }
        }

        // The last three seeds, which show no pattern, are not handed out: the
        // reader that asks for them gets the error.
        if matches!(mode, SeqMode::Undeducible(_)) {
            seeds.truncate(seeds.len().saturating_sub(3));
        }

        // Generate values
        let mut result: Vec<Value> = seeds.clone();
        if let (Some(first), Some(written)) = (result.first_mut(), written_first) {
            *first = written;
        }
        let longer_string_seed = crate::runtime::sequence_gen_run::sequence_longer_string_seed(&seeds, endpoint.as_ref());
        if longer_string_seed && matches!(mode, SeqMode::Arithmetic(step) if step > 0.0) {
            result.extend(extra_rhs);
            return Ok(Value::array(result));
        }
        let is_string_seq =
            !seeds.is_empty() && matches!(seeds.last().map(Value::view), Some(ValueView::Str(_)));
        // `1, 3 ... *`: the one arithmetic form `SequenceSpec::Arithmetic` holds.
        let counts_by_int = matches!(mode, SeqMode::Arithmetic(step) if step == step.floor())
            && rat_step.is_none()
            && seeds.iter().all(|v| matches!(v.view(), ValueView::Int(_)));
        let max_gen = match (&mode, &endpoint_kind) {
            // Retain finite closure sequences from the start. We cannot
            // soundly infer a recurrence from generated values: the closure
            // may have hidden state or side effects. Strict consumers reify
            // them through their explicit forcing paths.
            (SeqMode::Closure, Some(EndpointKind::Value(_))) => 0,
            (
                SeqMode::Closure | SeqMode::ExactStep(_) | SeqMode::ExactRatio(_),
                None,
            )
            | (SeqMode::Undeducible(_), _) => 0,
            // A missing `.succ` is the error of the reader that needs it.
            (SeqMode::Arithmetic(_), _) if seeds.last().is_some_and(steps_by_method) => 0,
            (SeqMode::Arithmetic(step), Some(_)) if longer_string_seed && *step < 0.0 => 32,
            (_, Some(_)) => 10000,
            // Generated on demand only: a step may be an error (`"a".pred`)
            // that the elements before it must not see.
            // An object's `.succ` is asked once, so a type without one is
            // refused where the sequence is made.
            (SeqMode::Arithmetic(_), None)
                if seeds.last().is_some_and(|v| {
                    matches!(v.view(), ValueView::Package(_) | ValueView::Instance { .. })
                }) =>
            {
                1
            }
            (SeqMode::Arithmetic(_), None) if !counts_by_int => 0,
            (_, None) => 32,
        };

        // One single-character seed and a single-character endpoint walk the
        // codepoints between them instead of stepping by .succ/.pred.
        let use_codepoint = is_string_seq
            && seeds.len() == 1
            && matches!(seeds[0].view(), ValueView::Str(s) if s.chars().count() == 1)
            && matches!(
                endpoint.as_ref().map(Value::view),
                Some(ValueView::Str(s)) if s.chars().count() == 1
            );
        let string_steps =
            is_string_seq && (seeds.len() > 1 || endpoint.is_none() || string_to_number);
        let digit_string_radix = if is_string_seq
            && let Some(ValueView::Str(ep)) = endpoint.as_ref().map(Value::view)
            && let Some(seed_len) = seeds.iter().find_map(|v| match v.view() {
                ValueView::Str(s) => Some(s.len()),
                _ => None,
            })
            && seed_len > 1
            && seeds.iter().all(|v| matches!(v.view(), ValueView::Str(s) if s.len() == seed_len && s.chars().all(|c| c.is_ascii_digit())))
            && ep.len() == seed_len
            && ep.chars().all(|c| c.is_ascii_digit())
            && (seeds.iter().any(|v| matches!(v.view(), ValueView::Str(s) if s.starts_with('0')))
                || ep.starts_with('0'))
        {
            let seed_strs: Vec<std::sync::Arc<crate::value::StrBody>> = seeds
                .iter()
                .filter_map(|v| match v.view() {
                    ValueView::Str(s) => Some(s.clone()),
                    _ => None,
                })
                .collect();
            let max_digit = seed_strs
                .iter()
                .map(|s| s.as_str())
                .chain(std::iter::once(ep.as_str()))
                .flat_map(|s| s.bytes())
                .map(|b| b - b'0')
                .max()
                .unwrap_or(9);
            if max_digit <= 7 { Some(8u32) } else { None }
        } else {
            None
        };
        let string_product = if is_string_seq
            && let Some(ValueView::Str(ep)) = endpoint.as_ref().map(Value::view)
            && seeds.len() == 1
            && matches!(mode, SeqMode::Arithmetic(step) if step != 0.0)
            && let ValueView::Str(seed) = seeds[0].view()
        {
            let width = seed.chars().count();
            if width > 1 && width == ep.chars().count() {
                if width > 1_048_576 {
                    return Err(RuntimeError::new("Sequence string is too long"));
                }
                true
            } else {
                false
            }
        } else {
            false
        };

        // How the closure generator is called, decided once for the whole sequence.
        let generator_shape = match generator.as_ref() {
            Some(g) if matches!(mode, SeqMode::Closure) => self.sequence_generator_shape(g),
            _ => crate::value::SeqGeneratorShape::Closure(crate::value::SeqClosureCount::Fixed(1)),
        };

        let seq_gen = SeqGen {
            mode: mode.clone(),
            endpoint_kind: endpoint_kind.clone(),
            exclusive,
            first_seed: seeds.first().cloned(),
            is_string_seq,
            use_codepoint,
            string_steps,
            digit_string_radix,
            string_product,
            rat_step,
            generator: generator.clone(),
            generator_shape,
            endpoint_count,
        };
        let outcome = match self.run_seq_gen(&seq_gen, &mut result, max_gen) {
            Ok(outcome) => outcome,
            // `"a".pred` fails only for a reader that gets that far: the
            // lazy continuation below meets it again.
            Err(_) if is_string_seq => Default::default(),
            Err(e) => return Err(e),
        };
        // Tracks whether a closure generator signalled termination (`last`)
        // during initial generation. When it did, the sequence is finite and
        // must NOT be left as a resumable infinite closure sequence.
        let closure_generation_finished = outcome.generation_finished;
        // Records whether a finite value endpoint was actually reached during
        // eager-prefix generation.  Hitting the prefix limit is not evidence
        // of a cycle: closure state can be external to the visible values.
        let closure_endpoint_reached = outcome.endpoint_reached;
        // Set when the generator ERRORED during eager-prefix generation of an
        // infinite `… *` sequence — typically a re-entrant read of the
        // not-yet-bound sequence itself (`my @primes = 2,3,5,-> $p { … @primes … } … *`).
        // We stop eager generation, hand back a lazy closure sequence, and mark it
        // to survive `@`-assignment un-forced so the generator re-runs on demand
        // (after @primes is bound). A genuine error re-surfaces on that lazy pull.
        let deferred_after_generator_error = outcome.deferred_after_generator_error;

        // A built-in generator whose eager prefix ran out before the sequence
        // ended (`1 ... 20000`, `"a" ... "zzz"`): the rest is generated on
        // demand by the same generator, so the sequence keeps every term
        // instead of being cut off at the prefix.
        // An endless sequence of anything but whole `Int` steps is generated
        // the same way: its next term needs the generator's own arithmetic.
        if !matches!(mode, SeqMode::Closure)
            && !outcome.ended
            && (endpoint_kind.is_some()
                || matches!(
                    mode,
                    SeqMode::Undeducible(_) | SeqMode::ExactStep(_) | SeqMode::ExactRatio(_)
                )
                || (matches!(mode, SeqMode::Arithmetic(_)) && !counts_by_int))
        {
            let state = crate::value::ClosureSeqState {
                generator: Value::NIL,
                generator_shape,
                // Any endpoint marks the sequence finite for strict consumers;
                // the native generator does its own endpoint test.
                endpoint: endpoint_kind
                    .is_some()
                    .then(|| endpoint.clone().unwrap_or(Value::NIL)),
                exclude_endpoint: exclusive,
                post_endpoint: extra_rhs,
                finished: false,
                native: Some(Box::new(seq_gen)),
            };
            if state.endpoint.is_none() {
                return Ok(Value::lazy_list(crate::gc::Gc::new(
                    crate::value::LazyList::new_closure_sequence(result, state),
                )));
            }
            return Ok(ending_sequence_seq(result, state));
        }

        // Defer an unfinished finite closure sequence after its eager prefix.
        // This deliberately makes no claim about a cycle: only evaluating the
        // closure can establish whether it eventually reaches the endpoint.
        if matches!(mode, SeqMode::Closure)
            && matches!(endpoint_kind, Some(EndpointKind::Value(_)))
            && !closure_endpoint_reached
            && !closure_generation_finished
            && let Some(gen_fn) = generator
        {
            let state = crate::value::ClosureSeqState {
                generator: gen_fn,
                generator_shape,
                endpoint,
                exclude_endpoint: exclusive,
                post_endpoint: extra_rhs,
                finished: false,
                native: None,
            };
            return Ok(ending_sequence_seq(result, state));
        }

        result.extend(extra_rhs);
        // When the endpoint is infinite (None), return a LazyList to preserve laziness
        if endpoint.is_none() && endpoint_kind.is_none() {
            // Build a SequenceSpec so the lazy list can generate more elements on demand
            let seq_spec = match &mode {
                SeqMode::Arithmetic(step) => Some(crate::value::SequenceSpec::Arithmetic {
                    step: *step as i64,
                }),
                SeqMode::GeometricRat(num, den) => Some(crate::value::SequenceSpec::GeometricRat {
                    num: *num,
                    den: *den,
                }),
                SeqMode::Geometric(ratio) => {
                    Some(crate::value::SequenceSpec::Geometric { ratio: *ratio })
                }
                SeqMode::Closure
                | SeqMode::Objects(_)
                | SeqMode::Undeducible(_)
                | SeqMode::ExactStep(_)
                | SeqMode::ExactRatio(_) => None,
            };
            if let Some(spec) = seq_spec {
                Ok(Value::lazy_list(crate::gc::Gc::new(
                    crate::value::LazyList::new_sequence(result, spec),
                )))
            } else if matches!(mode, SeqMode::Closure)
                && let Some(gen_fn) = generator
            {
                // Endpoint-less closure sequence (`1, 1, * + * ... *`): keep the
                // generator so elements past the eager prefix are produced on
                // demand instead of truncating to the initial cache.
                //
                // A generator that already ended the sequence inside the eager
                // prefix (`1, { last if $_ >= 5; $_ + 1 } ... *`) still yields
                // the same closure-sequence shape, born `finished`: laziness is
                // a property of the `... *` iterator in Rakudo, not of whether
                // it happens to end, so `.is-lazy` stays True, `my @a = ...`
                // keeps `@a` lazy (`.elems` throws `X::Cannot::Lazy`), and only
                // a strict force (`.eager`) answers the complete list (#11098).
                let state = crate::value::ClosureSeqState {
                    generator: gen_fn,
                    generator_shape,
                    endpoint: None,
                    exclude_endpoint: false,
                    post_endpoint: Vec::new(),
                    finished: closure_generation_finished,
                    native: None,
                };
                let mut ll = crate::value::LazyList::new_closure_sequence(result, state);
                // A sequence deferred after a re-entrant generator error must
                // survive `my @x = …` un-forced (forcing it now would re-run the
                // generator before @x is bound, re-triggering the error). Tag it
                // with the `@`-assign-preserve marker the assignment path honours.
                if deferred_after_generator_error {
                    ll.env.insert(
                        "__mutsu_preserve_lazy_on_array_assign".to_string(),
                        Value::TRUE,
                    );
                }
                Ok(Value::lazy_list(crate::gc::Gc::new(ll)))
            } else {
                Ok(Value::lazy_list(crate::gc::Gc::new(
                    crate::value::LazyList::new_cached_infinite(result),
                )))
            }
        } else {
            Ok(Value::array(result))
        }
    }
}

pub(super) fn normalize_sequence_arg(value: &Value) -> Value {
    match value.view() {
        ValueView::Capture { positional, .. } => Value::array(positional.clone()),
        _ => value.clone(),
    }
}

pub(super) fn sequence_deduction_error(from: &[Value]) -> RuntimeError {
    let from_str = from
        .iter()
        .map(Value::to_string_value)
        .collect::<Vec<_>>()
        .join(",");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("from".to_string(), Value::str(from_str));
    let ex = Value::make_instance(crate::sym!("X::Sequence::Deduction"), attrs);
    let mut err = RuntimeError::new("X::Sequence::Deduction");
    err.exception = Some(Box::new(ex));
    err
}

/// `Nil` in a sequence is the `Any` a parameter makes of it.
// Cost: O(1).
fn nil_as_any(v: Value) -> Value {
    match v.view() {
        ValueView::Nil => Value::package(crate::sym!("Any")),
        _ => v,
    }
}

/// The end operand with a `Nil` end, alone or before more terms, as `Any`.
// Cost: O(1), or O(n) for a list of n that starts with `Nil`.
fn nil_end_as_any(end: Value) -> Value {
    if let ValueView::Array(items, ..) = end.view()
        && let Some(first) = items.first()
        && matches!(first.view(), ValueView::Nil)
    {
        let mut items = items.to_vec();
        items[0] = nil_as_any(items[0].clone());
        return Value::array(items);
    }
    nil_as_any(end)
}

/// Whether some number among `seeds` is a `Complex`, and all are numbers.
/// Those are no `Real`s to take a difference of, so the sequence steps from
/// the last one with `.succ` or `.pred`.
// Cost: O(n), n = number of seeds.
fn has_complex_seed(seeds: &[Value]) -> bool {
    let is_complex = |v: &Value| matches!(v.view(), ValueView::Complex(..));
    seeds.iter().any(is_complex)
        && seeds
            .iter()
            .all(|v| is_complex(v) || Interpreter::seq_value_to_f64(v).is_some())
}

/// Whether `v` is a built-in value that is no number and no string (a
/// `Version`, a `List`, a `Range`): only its own `.succ` or `.pred`, if it has
/// one, says what follows it.
// Cost: O(1).
pub(super) fn steps_by_method(v: &Value) -> bool {
    !matches!(
        v.view(),
        ValueView::Str(_) | ValueView::Instance { .. } | ValueView::Package(_)
    ) && complex_parts(v).is_none()
}

/// The step of a sequence with a `Complex` seed: towards `end` as `cmp` orders
/// the two, or without a number to end at the way the last two seeds go.
// Cost: O(1).
fn complex_step(seeds: &[Value], end: Option<&Value>) -> f64 {
    let last = seeds.last().and_then(complex_parts);
    let (from, to) = match (seeds, end.and_then(complex_parts)) {
        (_, Some(end)) => (last, Some(end)),
        ([.., before, _], None) => (complex_parts(before), last),
        _ => return 1.0,
    };
    match from.partial_cmp(&to) {
        Some(std::cmp::Ordering::Greater) => -1.0,
        Some(std::cmp::Ordering::Equal) => 0.0,
        _ => 1.0,
    }
}

/// The real and imaginary part of a number, which `cmp` compares in turn.
// Cost: O(1).
pub(super) fn complex_parts(v: &Value) -> Option<(f64, f64)> {
    match v.view() {
        ValueView::Complex(re, im) => Some((re, im)),
        ValueView::Str(_) => None,
        _ => Interpreter::seq_value_to_f64(v).map(|re| (re, 0.0)),
    }
}

fn sequence_empty_endpoint_error() -> RuntimeError {
    sequence_empty_error(
        "get sequence endpoint",
        "list (use * or :!elems instead?)",
    )
}

/// The `X::Cannot::Empty` of an operand of `...` without an element.
// Cost: O(1).
fn sequence_empty_error(action: &str, what: &str) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("action".to_string(), Value::str_from(action));
    attrs.insert("what".to_string(), Value::str_from(what));
    let ex = Value::make_instance(crate::sym!("X::Cannot::Empty"), attrs);
    let mut err = RuntimeError::new(format!("Cannot {action} from an empty {what}"));
    err.exception = Some(Box::new(ex));
    err
}

/// Endpoint equality for a value-terminated `...`: numeric operands compare
/// by value, a Str endpoint by the element's string form, everything else
/// by structural equality.
pub(super) fn seq_endpoint_value_matches(elem: &Value, endpoint: &Value) -> bool {
    match (
        crate::runtime::Interpreter::seq_value_to_f64(elem),
        crate::runtime::Interpreter::seq_value_to_f64(endpoint),
    ) {
        (Some(a), Some(b)) => a == b,
        _ => match (elem.view(), endpoint.view()) {
            (ValueView::Str(a), ValueView::Str(b)) => *a == *b,
            // `Str.ACCEPTS`: a Str endpoint compares the element's string form.
            (_, ValueView::Str(b)) => **b == elem.to_string_value(),
            _ => elem == endpoint,
        },
    }
}
