//! Running a `...` sequence's term generator ([`SeqGen`]): the eager
//! prefix `eval_sequence` computes, and the resumption a finite sequence's
//! lazy list performs past that prefix.

use super::*;
use crate::value::seq_gen::{EndpointKind, SeqGen, SeqGenOutcome, SeqMode};

impl Interpreter {


    /// Append up to `max_gen` generation steps' terms to `result`, which
    /// holds every term so far (the generator and a closure endpoint read its
    /// tail). The outcome says whether the sequence ended within the budget.
    // Cost: O(max_gen) steps, each one term computation (a generator or
    // endpoint closure call for a closure sequence).
    pub(crate) fn run_seq_gen(
        &mut self,
        g: &SeqGen,
        result: &mut Vec<Value>,
        max_gen: usize,
    ) -> Result<SeqGenOutcome, RuntimeError> {
        if let SeqMode::Objects(side) = g.mode {
            return self.run_object_steps(g, side, result, max_gen);
        }
        if let SeqMode::Junction = g.mode {
            return self.run_junction_steps(g, result, max_gen);
        }
        let mut outcome = SeqGenOutcome::default();
        // Set at the start of each step and cleared at its end: a step that
        // leaves the loop early ended the sequence.
        let mut exited_early = false;
        'seq_gen: for _ in 0..max_gen {
            exited_early = true;
            let next = match &g.mode {
                SeqMode::Closure => {
                    let suppress_generator_error =
                        matches!(g.endpoint_kind, Some(EndpointKind::Value(_)));
                    let genfn = g.generator.as_ref().unwrap();
                    match self.sequence_closure_step(
                        genfn,
                        result,
                        g.generator_shape,
                        suppress_generator_error,
                    ) {
                        Ok(Some(v)) => {
                            // A closure generator step's result becomes BOTH
                            // the publicly exposed `$seq[N]` element AND
                            // (aliasing the same `Arc<SeqBody>`) the
                            // `history` input fed to compute a LATER step —
                            // e.g. `*.reverse ... *` calls `.reverse` on the
                            // previous element to derive the next one.
                            // `.reverse` (and most other methods) are
                            // single-use consumers under ADR-0034
                            // (`seq_consumes`): letting the
                            // generator's OWN internal use silently steal
                            // the same Seq the user already holds would
                            // corrupt it (`$seq[1]` would read back as the
                            // `Seq.new()` placeholder once `$seq[2]` is
                            // generated from it). Reifying here, before
                            // `next` is stored, marks the body `retained` so
                            // a later internal consuming touch serves it
                            // instead of stealing it.
                            if let ValueView::Seq(body) = v.view() {
                                let body = std::sync::Arc::clone(&body);
                                self.pull_seq_body(&body)?;
                            }
                            // A generator that returns a container it keeps mutating
                            // (`state @row`) hands back the SAME array every step. The
                            // eager prefix runs ahead of its consumer, so snapshot it:
                            // a lazily consuming `flat` would have read each row
                            // before the next step changed it.
                            let v = match v.view() {
                                ValueView::Array(items, kind) => Value::array_with_kind(
                                    crate::gc::Gc::new(crate::value::ArrayData::new(
                                        items.to_vec(),
                                    )),
                                    kind,
                                ),
                                _ => v,
                            };
                            // The eager prefix is only a warm-up: cut it off once
                            // the elements get expensive (`2, { $_**2 - $_ + 1 }
                            // ... *` doubles its digit count each step, a
                            // look-and-say string grows ~30% per step) and let the
                            // lazy continuation compute the rest on demand.
                            // TODO: drop the prefix altogether once `Array.clone`
                            // shares the generator (roast S32-array/create.t
                            // "clone and original array share reifier" leans on
                            // the first elements being cached).
                            let expensive = match v.view() {
                                ValueView::BigInt(b) => b.bits() > super::sequence::SEQ_EAGER_PREFIX_MAX_SIZE,
                                // A sequence of ever-growing lists (the generator keeps a
                                // `state @row` it doubles each step).
                                ValueView::Array(items, ..) => {
                                    items.len() as u64 > super::sequence::SEQ_EAGER_PREFIX_MAX_SIZE
                                }
                                ValueView::BigRat(n, d) => {
                                    n.bits().max(d.bits()) > super::sequence::SEQ_EAGER_PREFIX_MAX_SIZE
                                }
                                ValueView::Str(s) => s.len() as u64 > super::sequence::SEQ_EAGER_PREFIX_MAX_SIZE,
                                _ => false,
                            };
                            // Only a sequence that hands back a lazy continuation may
                            // stop early; one with a closure or regex endpoint ends as
                            // a plain array of this prefix (Math::Root's `newton`).
                            if expensive
                                && matches!(
                                    g.endpoint_kind,
                                    None | Some(EndpointKind::Value(_))
                                )
                            {
                                result.push(v);
                                break 'seq_gen;
                            }
                            v
                        }
                        Ok(None) => {
                            outcome.generation_finished = true;
                            break 'seq_gen;
                        }
                        // Re-entrant (or otherwise erroring) generator on an
                        // infinite `… *` sequence: defer to lazy instead of
                        // failing eagerly (see `deferred_after_generator_error`).
                        Err(_e) if g.endpoint_kind.is_none() => {
                            outcome.deferred_after_generator_error = true;
                            break 'seq_gen;
                        }
                        Err(e) => return Err(e),
                    }
                }
                SeqMode::Arithmetic(step) => {
                    if g.is_string_seq {
                        if g.string_product {
                            let (Some(ValueView::Str(seed)), Some(EndpointKind::Value(ep))) =
                                (g.first_seed.as_ref().map(Value::view), g.endpoint_kind.as_ref())
                            else {
                                break;
                            };
                            let held = super::seq_helpers::allomorph_number(result.last().unwrap());
                            let (ValueView::Str(last), ValueView::Str(end)) =
                                (held.view(), ep.view())
                            else {
                                break;
                            };
                            let Some(next) = string_product_next(&last, &seed, &end) else {
                                break;
                            };
                            Value::str(next)
                        } else if *step == 0.0 {
                            // String constant sequence
                            result.last().unwrap().clone()
                        } else if g.use_codepoint {
                            // Single-char: use codepoint increment/decrement
                            // The first term may have a role mixed in.
                            let last = super::seq_helpers::allomorph_number(result.last().unwrap());
                            if let ValueView::Str(s) = last.view() {
                                let ch = s.chars().next().unwrap_or('\0');
                                let delta = if *step > 0.0 { 1i32 } else { -1i32 };
                                if let Some(next_ch) =
                                    char::from_u32((ch as i64 + delta as i64) as u32)
                                {
                                    Value::str(next_ch.to_string())
                                } else {
                                    break;
                                }
                            } else {
                                break;
                            }
                        } else if *step < 0.0 {
                            // String predecessor sequence: use .pred
                            // The first term may have a role mixed in.
                            let last = super::seq_helpers::allomorph_number(result.last().unwrap());
                            if let ValueView::Str(s) = last.view() {
                                if let Some(radix) = g.digit_string_radix {
                                    Value::str(Self::digit_string_pred_radix(&s, radix)?)
                                } else {
                                    // Past the endpoint there is no next term to
                                    // ask for, so `"a".pred` is only reached by a
                                    // sequence that goes on below it.
                                    if g.string_steps
                                        && let Some(EndpointKind::Value(ep)) = &g.endpoint_kind
                                        && let ValueView::Str(ep) = ep.view()
                                        && *s < *ep
                                    {
                                        break;
                                    }
                                    match crate::value::str_increment::string_pred_checked(&s) {
                                        Some(prev) => Value::str(prev),
                                        None => {
                                            return Err(RuntimeError::new("Decrement out of range"));
                                        }
                                    }
                                }
                            } else {
                                break;
                            }
                        } else {
                            // String succession sequence: use .succ
                            // The first term may have a role mixed in.
                            let last = super::seq_helpers::allomorph_number(result.last().unwrap());
                            if let ValueView::Str(s) = last.view() {
                                if let Some(radix) = g.digit_string_radix {
                                    Value::str(Self::digit_string_succ_radix(&s, radix))
                                } else {
                                    Value::str(Self::string_succ(&s))
                                }
                            } else {
                                break;
                            }
                        }
                    } else {
                        let last = result.last().unwrap();
                        if let ValueView::Package(name) = last.view() {
                            let method = if *step >= 0.0 { "succ" } else { "pred" };
                            // A type object cannot be numified into the next element.
                            // Dispatch a user method through compiled bytecode when
                            // present, and report the missing method otherwise.
                            match self.try_dispatch_compiled_method_direct(last, method, &[]) {
                                Some(result) => result?,
                                None => {
                                    return Err(crate::runtime::did_you_mean::method_not_found(
                                        method,
                                        name.as_str(),
                                    ));
                                }
                            }
                        } else {
                            // For non-numeric values (e.g. custom objects), try .succ/.pred
                            if matches!(last.view(), ValueView::Instance { .. }) {
                                let method = if *step >= 0.0 { "succ" } else { "pred" };
                                let saved = self.env.clone();
                                let v = match self.call_method_with_values(
                                    last.clone(),
                                    method,
                                    vec![],
                                ) {
                                    Ok(v) => v,
                                    Err(_) => Self::seq_add(last, *step),
                                };
                                self.env = saved;
                                v
                            } else if super::sequence::steps_by_method(last) {
                                // A `Version`, a `List`, a `Range`: no number
                                // to add to, so its own method or none.
                                let method = if *step >= 0.0 { "succ" } else { "pred" };
                                self.call_method_with_values(last.clone(), method, vec![])?
                            } else if let Some((sn, sd)) = g.rat_step {
                                Self::seq_add_rat(last, sn, sd)
                            } else {
                                Self::seq_add(last, *step)
                            }
                        }
                    }
                }
                SeqMode::ExactStep(_) | SeqMode::ExactRatio(_) => {
                    let Some(next) = result
                        .last()
                        .and_then(|last| super::sequence_exact::exact_next(&g.mode, last))
                    else {
                        break;
                    };
                    next
                }
                SeqMode::Undeducible(seeds) => {
                    return Err(super::sequence::sequence_deduction_error(seeds));
                }
                // `run_object_steps` runs these.
                SeqMode::Objects(_) | SeqMode::Junction => break,
                SeqMode::Geometric(ratio) => {
                    let last = result.last().unwrap();
                    Self::seq_mul(last, *ratio)
                }
                SeqMode::GeometricRat(num, den) => {
                    let last = result.last().unwrap();
                    Self::seq_mul_rat(last, *num, *den)
                }
            };

            // Flatten Slip into individual items for processing
            let items_to_add: Vec<Value> = match next.view() {
                ValueView::Slip(items) => items.iter().cloned().collect(),
                _ => vec![next.clone()],
            };

            if g.endpoint_kind.is_none() {
                result.extend(items_to_add);
                exited_early = false;
                continue;
            }

            // Check endpoint for each item (important for Slip returns)
            let mut should_break = false;
            for item in items_to_add {
                if should_break {
                    break;
                }
                if let Some(ref epk) = g.endpoint_kind {
                    match epk {
                        EndpointKind::Closure(closure_val) => {
                            if self.sequence_endpoint_matches(
                                closure_val,
                                g.endpoint_count,
                                result,
                                &item,
                            )? {
                                if !g.exclusive {
                                    result.push(item);
                                }
                                should_break = true;
                                continue;
                            }
                        }
                        EndpointKind::Regex(pat) => {
                            let s = item.to_string_value();
                            let found = self.regex_find_first(pat, &s).is_some();
                            if crate::runtime::runtime_init::surface_regex_error(Ok(found))? {
                                if !g.exclusive {
                                    result.push(item);
                                }
                                should_break = true;
                                continue;
                            }
                        }
                        EndpointKind::Value(ep) => {
                            if self.set_endpoint_accepts(&item, ep)? {
                                if !g.exclusive {
                                    result.push(item);
                                }
                                outcome.endpoint_reached = true;
                                should_break = true;
                                continue;
                            }
                            if let ValueView::Package(_) = ep.view()
                                && self.type_endpoint_accepts(&item, ep)?
                            {
                                if !g.exclusive {
                                    result.push(item);
                                }
                                outcome.endpoint_reached = true;
                                should_break = true;
                                continue;
                            }
                            // `.succ` of a `Rat+{R}` is one too.
                            let number = crate::runtime::seq_helpers::allomorph_number(&item);
                            // The end test is `~~`, so an endpoint whose
                            // class overrides `WHICH` matches by value (#22966).
                            let reached = if matches!(ep.view(), ValueView::Instance { .. }) {
                                self.object_endpoint_accepts(&item, ep)?
                            } else {
                                Self::seq_values_equal(&number, ep)
                            };
                            if reached {
                                if !g.exclusive {
                                    result.push(item);
                                }
                                outcome.endpoint_reached = true;
                                should_break = true;
                                continue;
                            }
                            if let Some(last) = result.last()
                                && super::sequence_exact::exact_term_is_past(
                                    &g.mode, last, &item, ep,
                                )
                            {
                                should_break = true;
                                continue;
                            }
                            // Going up, a complex term beyond the endpoint is
                            // left out; going down, it is the last one.
                            if let SeqMode::Arithmetic(step) = &g.mode
                                && let (ValueView::Complex(re, im), ValueView::Complex(er, ei)) =
                                    (item.view(), ep.view())
                                && ((*step > 0.0 && (re, im) > (er, ei))
                                    || (*step < 0.0 && (re, im) < (er, ei)))
                            {
                                if *step < 0.0 {
                                    result.push(item);
                                }
                                should_break = true;
                                continue;
                            }
                            // A product's character ranges may cross the endpoint
                            // in lexicographic order before reaching its final term.
                            if !g.string_product
                                && let (ValueView::Str(ns), ValueView::Str(es)) =
                                (item.view(), ep.view())
                                && let SeqMode::Arithmetic(step) = &g.mode
                            {
                                // An ascending sequence ends where its strings
                                // pass or outgrow the endpoint; a descending one
                                // of two or more seeds after its first term below
                                // it.
                                if *step > 0.0
                                    && (*ns > *es || ns.chars().count() > es.chars().count())
                                {
                                    should_break = true;
                                    continue;
                                }
                                if !g.string_steps && *step < 0.0 && *ns < *es {
                                    should_break = true;
                                    continue;
                                }
                            }
                            // An exact geometric sequence can grow past i64
                            // while its endpoint is also a BigInt. Compare the
                            // values directly before the f64-only cases below;
                            // converting either side to Num loses the bound.
                            if let SeqMode::GeometricRat(num, den) = &g.mode
                                && *num > 0
                                && *den > 0
                                && let ValueView::Int(_)
                                | ValueView::BigInt(_)
                                | ValueView::Rat(..)
                                | ValueView::BigRat(..) = item.view()
                                && let ValueView::Int(_)
                                | ValueView::BigInt(_)
                                | ValueView::Rat(..)
                                | ValueView::BigRat(..) = ep.view()
                            {
                                let cmp = crate::runtime::compare_values(&item, ep);
                                if (*num > *den && cmp > 0) || (*num < *den && cmp < 0) {
                                    should_break = true;
                                    continue;
                                }
                            }
                            // Check if we went past the endpoint (numeric)
                            if let (Some(nf), Some(ef)) =
                                (Self::seq_value_to_f64(&number), Self::seq_value_to_f64(ep))
                            {
                                match &g.mode {
                                    SeqMode::Arithmetic(step) => {
                                        // Neighbouring big integers share a Num.
                                        let (nf, ef) = if matches!(item.view(), ValueView::BigInt(_)) {
                                            (f64::from(crate::runtime::compare_values(&item, ep)), 0.0)
                                        } else {
                                            (nf, ef)
                                        };
                                        if *step > 0.0 && nf > ef {
                                            should_break = true;
                                            continue;
                                        }
                                        if *step < 0.0 && nf < ef {
                                            should_break = true;
                                            continue;
                                        }
                                    }
                                    SeqMode::Geometric(_) | SeqMode::GeometricRat(..) => {
                                        let ratio = match &g.mode {
                                            SeqMode::Geometric(r) => *r,
                                            SeqMode::GeometricRat(n, d) => {
                                                crate::value::rat_to_f64(*n, *d)
                                            }
                                            _ => unreachable!(),
                                        };
                                        if ratio > 0.0 {
                                            if ratio > 1.0 && nf > ef {
                                                should_break = true;
                                                continue;
                                            }
                                            if ratio > 0.0 && ratio < 1.0 && nf < ef {
                                                should_break = true;
                                                continue;
                                            }
                                        } else {
                                            let first_f = g
                                                .first_seed
                                                .as_ref()
                                                .and_then(Self::seq_value_to_f64)
                                                .map_or(1.0, f64::abs);
                                            let reachable = if first_f > 1e-15 && ef.abs() > 1e-15 {
                                                let log_val =
                                                    (ef.abs() / first_f).ln() / ratio.abs().ln();
                                                (log_val - log_val.round()).abs() < 1e-9
                                                    && log_val >= -1e-9
                                            } else {
                                                ef.abs() < 1e-15
                                            };
                                            if !reachable {
                                                if ratio.abs() > 1.0 && nf.abs() > ef.abs() {
                                                    should_break = true;
                                                    continue;
                                                }
                                                if ratio.abs() < 1.0
                                                    && ratio.abs() > 0.0
                                                    && nf.abs() < ef.abs()
                                                {
                                                    should_break = true;
                                                    continue;
                                                }
                                            }
                                        }
                                    }
                                    SeqMode::Closure
                                    | SeqMode::Objects(_)
                                    | SeqMode::Junction
                                    | SeqMode::ExactStep(_)
                                    | SeqMode::ExactRatio(_)
                                    | SeqMode::Undeducible(_) => {}
                                }
                            }
                        }
                    }
                }

                result.push(item);
            }
            if should_break {
                break;
            }
            exited_early = false;
        }
        outcome.ended = exited_early;
        Ok(outcome)
    }
}

/// Whether a single string seed has more characters than its endpoint.
// Cost: O(w), w = characters in the seed and endpoint.
pub(super) fn sequence_longer_string_seed(seeds: &[Value], endpoint: Option<&Value>) -> bool {
    seeds.len() == 1
        && matches!(
            (seeds[0].view(), endpoint.map(Value::view)),
            (ValueView::Str(seed), Some(ValueView::Str(end)))
                if seed.chars().count() > end.chars().count()
        )
}

/// Advance the rightmost unfinished character range, resetting ranges to its right.
// Cost: O(w), w = characters in the string.
fn string_product_next(last: &str, seed: &str, endpoint: &str) -> Option<String> {
    let mut chars: Vec<char> = last.chars().collect();
    let ranges: Vec<(char, char)> = seed.chars().zip(endpoint.chars()).collect();
    for i in (0..ranges.len()).rev() {
        let (start, end) = ranges[i];
        if chars[i] == end {
            chars[i] = start;
            continue;
        }
        let delta = if start < end { 1 } else { -1 };
        let mut code = chars[i] as i64 + delta;
        while char::from_u32(code as u32).is_none() {
            code += delta;
        }
        chars[i] = char::from_u32(code as u32)?;
        return Some(chars.into_iter().collect());
    }
    None
}
