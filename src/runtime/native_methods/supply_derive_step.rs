//! The per-value Supply combinators `skip`, `min`, `max`, `minmax`, `rotor`,
//! `encode`, `decode`, `comb` and `split`: one state machine per tap (ADR-18443, #18579).
//!
//! Rakudo defines each as `supply { whenever self -> \val { ... } }` with its
//! state (the count still to skip, the running extreme, the pending batch, the
//! partial grapheme) local to the supply block, so every tap of the derived
//! supply has its own. A live derived supply keeps the state in a buffer
//! stage of [`super::supply_derive_buffer`]; a materialized one folds its
//! values through the same state ([`Interpreter::step_fold`]), so the two
//! cannot drift.

use crate::runtime::*;
use crate::value::ValueView;

/// Whether `mode` is one of this module's combinators.
// Cost: O(1).
pub(in crate::runtime) fn is_step_mode(mode: &str) -> bool {
    matches!(
        mode,
        "skip" | "min" | "max" | "minmax" | "rotor" | "encode" | "decode" | "comb" | "split"
    )
}

/// The batch sizes of a `rotor`: its cycle of `elems => gap` specs, or the
/// counts `n, n + 1, ...` of a lone endless range (`rotor(1..*)`).
pub(super) enum RotorCycle {
    Specs { specs: Vec<(i64, i64)>, next: usize },
    Counting(i64),
}

impl RotorCycle {
    // Cost: O(1).
    fn next_batch(&mut self) -> (i64, i64) {
        match self {
            RotorCycle::Specs { specs, next } => {
                let spec = specs[*next % specs.len()];
                *next += 1;
                spec
            }
            RotorCycle::Counting(n) => {
                let elems = *n;
                *n += 1;
                (elems, 0)
            }
        }
    }
}

/// A value and the key a one-argument `&by` made of it, called once per value;
/// the key is the value itself under any other `&by`.
pub(super) type Keyed = (Value, Value);

/// One tap's state.
pub(super) enum StepState {
    /// `skip(N)`: how many values are still to be dropped.
    Skip { remaining: i64 },
    /// `min(&by)` / `max(&by)`: the extreme so far, with its key.
    Extreme {
        max: bool,
        by: Value,
        cur: Option<Keyed>,
    },
    /// `minmax(&by)`: the extremes so far, each with its key.
    MinMax {
        by: Value,
        min: Option<Keyed>,
        max: Option<Keyed>,
    },
    /// `rotor(*@cycle, :partial)`: rakudo's `@batched`, the current batch
    /// size and gap, and the values the gap still drops.
    Rotor {
        cycle: RotorCycle,
        elems: i64,
        gap: i64,
        to_skip: i64,
        skip: i64,
        batched: Vec<Value>,
        partial: bool,
    },
    /// `encode(...)`: the arguments of each value's `.encode`.
    Encode { args: Vec<Value> },
    /// `decode($encoding)`: the trailing grapheme, held back until the next
    /// chunk shows it is complete.
    Decode { encoding: String, carry: String },
    /// `comb(...)`: the text after the last piece.
    Comb { by: CombBy, held: String },
    /// `split($needle, *%named)`: the arguments of each `.split`, and the last
    /// piece, which the next string may continue.
    Split { args: Vec<Value>, held: String },
}

/// What a `comb` stage takes out of the text.
pub(super) enum CombBy {
    /// Every character.
    Chars,
    /// Pieces of this many characters; what is left at the end is one too.
    Count(usize),
    /// Every occurrence of a string.
    Text(String),
    /// Every match of a regex.
    Regex(Value),
}

impl CombBy {
    /// The way to comb the positional argument `matcher` asks for.
    // Cost: O(1), plus a copy of a string.
    fn new(matcher: Option<&Value>) -> CombBy {
        let Some(matcher) = matcher else {
            return CombBy::Chars;
        };
        if crate::runtime::Interpreter::is_regex_like_value(matcher) {
            return CombBy::Regex(matcher.clone());
        }
        match matcher.view() {
            ValueView::Str(text) if text.is_empty() => CombBy::Chars,
            ValueView::Str(text) => CombBy::Text(text.to_string()),
            _ => match spec_number(matcher) {
                Some(count) if count > 1 => CombBy::Count(count as usize),
                _ => CombBy::Chars,
            },
        }
    }
}

/// `text` without its first `count` characters.
// Cost: O(t), t = bytes of `text`.
fn drop_chars(text: &str, count: usize) -> String {
    use crate::grapheme_break::UnicodeSegmentation;
    match text.grapheme_indices(true).nth(count) {
        Some((at, _)) => text[at..].to_string(),
        None => String::new(),
    }
}

/// The arguments `params` (as [`Interpreter::make_on_demand_buffer_supply`]
/// packed them) as a list.
// Cost: O(a), a = arguments.
fn param_list(params: &Value) -> Vec<Value> {
    match params.view() {
        ValueView::Array(items, ..) => items.to_vec(),
        _ => Vec::new(),
    }
}

/// A count or gap given as a number (or a numeric string).
// Cost: O(1).
fn spec_number(value: &Value) -> Option<i64> {
    match value.view() {
        ValueView::Int(n) => Some(n),
        ValueView::Num(n) if n.is_finite() => Some(n as i64),
        ValueView::Rat(n, d) if d != 0 => Some(n / d),
        ValueView::Str(s) => s.trim().parse::<i64>().ok(),
        _ => None,
    }
}

/// `rotor`'s positional arguments as its cycle and its `:partial`; `Err` with
/// rakudo's message for a spec that has no count (`rotor(*)`).
// Cost: O(s), s = specs, plus the elements of a finite range among them.
fn rotor_cycle(args: &[Value]) -> Result<(Vec<Value>, bool), String> {
    let mut partial = false;
    let mut specs = Vec::new();
    let mut pending: std::collections::VecDeque<Value> = args.iter().cloned().collect();
    while let Some(arg) = pending.pop_front() {
        match arg.view() {
            ValueView::Pair(key, value) if key == "partial" => partial = value.truthy(),
            ValueView::Array(items, ..) => {
                for item in items.iter().rev() {
                    pending.push_front(item.clone());
                }
            }
            ValueView::Seq(items) => {
                for item in items.iter().rev() {
                    pending.push_front(item.clone());
                }
            }
            ValueView::Range(start, end) | ValueView::RangeExcl(start, end) => {
                let end = if matches!(arg.view(), ValueView::RangeExcl(..)) && end != i64::MAX {
                    end - 1
                } else {
                    end
                };
                if end == i64::MAX {
                    // An endless range: its counts, one after another.
                    specs.push(Value::array(vec![Value::int(start), Value::str("*".to_string())]));
                    break;
                }
                for n in start..=end {
                    specs.push(Value::int(n));
                }
            }
            ValueView::Pair(..) | ValueView::ValuePair(..) => specs.push(arg.clone()),
            _ if spec_number(&arg).is_some() => specs.push(arg.clone()),
            _ => {
                return Err(format!(
                    "Cannot resolve caller Numeric({}); none of these signatures matches",
                    crate::value::type_name::value_type_name(&arg)
                ));
            }
        }
    }
    Ok((specs, partial))
}

/// The arguments of the `mode` combinator as its stage parameters: `rotor`'s
/// are its `:partial` followed by its cycle (see [`rotor_cycle`]); the others
/// are passed as given.
// Cost: O(a), a = arguments (plus a finite range's elements for `rotor`).
pub(in crate::runtime) fn step_params(mode: &str, args: Vec<Value>) -> Result<Value, RuntimeError> {
    if mode != "rotor" {
        return Ok(Value::array(args));
    }
    let (specs, partial) = rotor_cycle(&args).map_err(RuntimeError::new)?;
    let mut params = Vec::with_capacity(specs.len() + 1);
    params.push(Value::truth(partial));
    params.extend(specs);
    Ok(Value::array(params))
}

/// The state of a new tap of the `mode` combinator; `None` for a mode this
/// module does not own.
// Cost: O(a), a = the stage's arguments.
pub(super) fn step_state(mode: &str, params: &Value) -> Option<StepState> {
    let args = param_list(params);
    Some(match mode {
        "skip" => StepState::Skip {
            remaining: args.first().and_then(spec_number).unwrap_or(1),
        },
        "min" | "max" => StepState::Extreme {
            max: mode == "max",
            by: args.first().cloned().unwrap_or(Value::NIL),
            cur: None,
        },
        "minmax" => StepState::MinMax {
            by: args.first().cloned().unwrap_or(Value::NIL),
            min: None,
            max: None,
        },
        "rotor" => {
            let partial = args.first().is_some_and(Value::truthy);
            let specs: Vec<Value> = args.into_iter().skip(1).collect();
            let mut cycle = match specs.as_slice() {
                [only] if matches!(only.view(), ValueView::Array(..)) => {
                    RotorCycle::Counting(param_list(only).first().and_then(spec_number)?)
                }
                _ => RotorCycle::Specs {
                    specs: specs.iter().map(rotor_spec).collect(),
                    next: 0,
                },
            };
            if matches!(&cycle, RotorCycle::Specs { specs, .. } if specs.is_empty()) {
                return None;
            }
            let (elems, gap) = cycle.next_batch();
            StepState::Rotor {
                cycle,
                elems,
                gap,
                to_skip: gap.max(0),
                skip: 0,
                batched: Vec::new(),
                partial,
            }
        }
        "encode" => StepState::Encode { args },
        "decode" => StepState::Decode {
            encoding: args
                .first()
                .map(Value::to_string_value)
                .unwrap_or_else(|| "utf-8".to_string()),
            carry: String::new(),
        },
        "comb" => StepState::Comb {
            by: CombBy::new(args.iter().find(|a| !matches!(a.view(), ValueView::Pair(..)))),
            held: String::new(),
        },
        "split" => StepState::Split {
            args,
            held: String::new(),
        },
        _ => return None,
    })
}

/// One `rotor` spec as `(elems, gap)`.
// Cost: O(1).
fn rotor_spec(spec: &Value) -> (i64, i64) {
    match spec.view() {
        ValueView::Pair(key, value) => (
            key.trim().parse::<i64>().unwrap_or(0),
            spec_number(value).unwrap_or(0),
        ),
        ValueView::ValuePair(key, value) => (
            spec_number(key).unwrap_or(0),
            spec_number(value).unwrap_or(0),
        ),
        _ => (spec_number(spec).unwrap_or(0), 0),
    }
}

/// The source is done: what the state still holds back (a `rotor(:partial)`
/// batch, the trailing grapheme of a `decode`, the last piece of a `split`).
// Cost: O(b), b = values held back.
pub(super) fn step_finish(state: StepState) -> Vec<Value> {
    match state {
        StepState::Rotor {
            batched, partial, ..
        } if partial && !batched.is_empty() => vec![Value::real_array(batched)],
        StepState::Decode { carry, .. } if !carry.is_empty() => vec![Value::str(carry)],
        StepState::Comb { by: CombBy::Count(_), held } if !held.is_empty() => vec![Value::str(held)],
        StepState::Split { held, .. } => vec![Value::str(held)],
        _ => Vec::new(),
    }
}

// Cost: O(k), k = keyed values.
fn visit_keyed<'a>(held: impl Iterator<Item = &'a Keyed>, visitor: &mut dyn crate::gc::RootVisitor) {
    for (value, key) in held {
        visitor.visit_value(value);
        visitor.visit_value(key);
    }
}

/// Keep every value the GC must see in a tap's state.
// Cost: O(v), v = values held.
pub(super) fn visit_step_roots(state: &StepState, visitor: &mut dyn crate::gc::RootVisitor) {
    match state {
        StepState::Extreme { by, cur, .. } => {
            visitor.visit_value(by);
            visit_keyed(cur.iter(), visitor);
        }
        StepState::MinMax { by, min, max } => {
            visitor.visit_value(by);
            visit_keyed(min.iter().chain(max.iter()), visitor);
        }
        StepState::Rotor { batched, .. } => batched.iter().for_each(|v| visitor.visit_value(v)),
        StepState::Encode { args } | StepState::Split { args, .. } => args.iter().for_each(|v| visitor.visit_value(v)),
        StepState::Comb { by: CombBy::Regex(regex), .. } => visitor.visit_value(regex),
        StepState::Skip { .. } | StepState::Decode { .. } | StepState::Comb { .. } => {}
    }
}

impl Interpreter {
    /// The per-tap recipe of the per-value combinator `name` (or of
    /// `repeated`, `stable`) over the live `source`; `None` for any
    /// other combinator.
    // Cost: O(a), a = the arguments.
    pub(in crate::runtime) fn per_value_recipe(
        &mut self,
        source: &Value,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name == "repeated" {
            return Some(Ok(crate::runtime::native_methods::supply_derive_dedup::make_on_demand_repeated_supply(
                source.clone(),
                crate::runtime::call_helpers::named_value(args, "as"),
                crate::runtime::call_helpers::named_value(args, "with"),
            )));
        }
        // `stable` / `delayed` (a positive window) over a recipe: the
        // existing live stage, built once per tap (`supply_derive_eager`).
        let positive_window = args.first().is_some_and(|s| s.to_f64() > 0.0);
        let live_throttle =
            name == "throttle" && crate::runtime::supply_throttle_live::throttle_is_live_stage(args);
        if (matches!(name, "stable" | "delayed") && positive_window)
            || live_throttle
        {
            return Some(Ok(Self::make_eager_stage_supply(source.clone(), name, args.to_vec())));
        }
        if !is_step_mode(name) {
            return None;
        }
        // `min` / `max` / `minmax` take only a code block, as on a finite
        // supply.
        if matches!(name, "min" | "max" | "minmax")
            && args.first().is_some_and(|by| {
                !matches!(
                    by.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                )
            })
        {
            return Some(Err(RuntimeError::new(format!(
                "Supply.{name}: mapper must be code if specified"
            ))));
        }
        Some(
            step_params(name, args.to_vec())
                .map(|params| Self::make_on_demand_buffer_supply(source.clone(), name, params)),
        )
    }

    /// `value` with the key a `min` / `max` / `minmax` stage compares it by.
    // Cost: at most one call of `&by`.
    fn step_keyed(&mut self, by: &Value, value: Value) -> Result<Keyed, RuntimeError> {
        let key = if by.is_nil() || self.extrema_callable_arity(by) >= 2 {
            value.clone()
        } else {
            self.call_supply_callback(by.clone(), vec![value.clone()])?
        };
        Ok((value, key))
    }

    /// The order of two keys of a `min` / `max` / `minmax` stage: `&by` itself
    /// when it takes two arguments, else plain `cmp`.
    // Cost: at most one call of `&by`.
    fn step_cmp(&mut self, by: &Value, a: &Value, b: &Value) -> Result<std::cmp::Ordering, RuntimeError> {
        if by.is_nil() {
            return Ok(self.order_by_cmp(a, b)?.cmp(&0));
        }
        if self.extrema_callable_arity(by) >= 2 {
            let order = self.call_supply_callback(by.clone(), vec![a.clone(), b.clone()])?;
            return Ok(crate::runtime::methods_collection_ops::sort::sort_result_to_ordering(&order));
        }
        Ok(self.order_by_cmp(a, b)?.cmp(&0))
    }

    /// One value through a tap's state: what the stage emits for it.
    // Cost: O(1) amortized (a `rotor` flush is O(b), b = the batch), plus
    // the stage's callables (`&by`, `.encode`) and an O(c) `decode` of a
    // c-byte chunk.
    pub(super) fn step_emit(&mut self, state: &mut StepState, value: Value) -> Result<Vec<Value>, RuntimeError> {
        match state {
            StepState::Skip { remaining } => {
                if *remaining > 0 {
                    *remaining -= 1;
                    return Ok(Vec::new());
                }
                // A copy of the value is handed on, not its container.
                Ok(vec![value.deitemize_element()])
            }
            StepState::Extreme { max, by, cur } => {
                if !crate::runtime::types::value_is_defined(&value) {
                    return Ok(Vec::new());
                }
                let by = by.clone();
                let keyed = self.step_keyed(&by, value)?;
                let better = match cur {
                    None => true,
                    Some((_, key)) => {
                        let order = self.step_cmp(&by, &keyed.1, &key.clone())?;
                        if *max {
                            order == std::cmp::Ordering::Greater
                        } else {
                            order == std::cmp::Ordering::Less
                        }
                    }
                };
                if !better {
                    return Ok(Vec::new());
                }
                let value = keyed.0.clone();
                // `max` keeps the value in a variable and emits that one.
                let value = if *max {
                    value.itemize_for_element_store()
                } else {
                    value
                };
                *cur = Some(keyed);
                Ok(vec![value])
            }
            StepState::MinMax { by, min, max } => {
                // The endpoints of the range are values, not the elements'
                // containers.
                let value = value.deref_container().into_descalarized();
                // rakudo: `val.throw` for a Failure.
                if let Some(err) = crate::runtime::builtins_collection_extrema::failure_exception_from_value(&value) {
                    return Err(RuntimeError::from_exception_value(err));
                }
                if !crate::runtime::types::value_is_defined(&value) {
                    return Ok(Vec::new());
                }
                let by = by.clone();
                let keyed = self.step_keyed(&by, value)?;
                match (min.clone(), max.clone()) {
                    (Some((_, lo)), Some((_, hi))) => {
                        if self.step_cmp(&by, &keyed.1, &lo)? == std::cmp::Ordering::Less {
                            *min = Some(keyed);
                        } else if self.step_cmp(&by, &keyed.1, &hi)? == std::cmp::Ordering::Greater {
                            *max = Some(keyed);
                        } else {
                            return Ok(Vec::new());
                        }
                    }
                    _ => {
                        *min = Some(keyed.clone());
                        *max = Some(keyed);
                    }
                }
                let shown = |held: &Option<Keyed>| held.as_ref().map_or(Value::NIL, |(value, _)| value.clone());
                let (lo, hi) = (shown(min), shown(max));
                Ok(vec![self.range_between(lo, hi, false, false)?])
            }
            StepState::Rotor {
                cycle,
                elems,
                gap,
                to_skip,
                skip,
                batched,
                ..
            } => {
                if *skip > 0 {
                    *skip -= 1;
                } else {
                    batched.push(value);
                }
                if batched.len() as i64 != *elems {
                    return Ok(Vec::new());
                }
                // rakudo: `emit @batched.splice(0, +@batched,
                // @batched[* + $gap .. *])` -- a negative gap keeps the
                // overlap for the next batch.
                let keep_from = batched.len() as i64 + *gap;
                if keep_from < 0 {
                    return Err(RuntimeError::new(format!(
                        "Effective index out of range. Is: {keep_from}, should be in 0..^Inf"
                    )));
                }
                let kept = batched.get(keep_from as usize..).map(<[Value]>::to_vec).unwrap_or_default();
                let out = std::mem::replace(batched, kept);
                *skip = *to_skip;
                let (next_elems, next_gap) = cycle.next_batch();
                *elems = next_elems;
                *gap = next_gap;
                *to_skip = next_gap.max(0);
                Ok(vec![Value::real_array(out)])
            }
            StepState::Encode { args } => {
                let args = args.clone();
                Ok(vec![self.call_method_with_values(value, "encode", args)?])
            }
            StepState::Decode { encoding, carry } => {
                if !Self::is_buf_value(&value) {
                    return Err(crate::runtime::methods_signature_errors::make_method_not_found_error_for(
                        "decode",
                        crate::value::type_name::value_type_name(&value),
                        false,
                        value.as_str(),
                    ));
                }
                let bytes = self.io.supply_chunk_to_bytes(&value, encoding);
                let decoded = self.decode_bytes_for_supply(&bytes, encoding)?;
                let normalized = self.io.translate_newlines_for_decode_native(&decoded);
                let mut merged = std::mem::take(carry);
                merged.push_str(&normalized);
                // The last grapheme may still combine with the next chunk.
                use crate::grapheme_break::UnicodeSegmentation;
                let Some((last_start, _)) = merged.grapheme_indices(true).last() else {
                    return Ok(Vec::new());
                };
                *carry = merged[last_start..].to_string();
                merged.truncate(last_start);
                Ok(if merged.is_empty() {
                    Vec::new()
                } else {
                    vec![Value::str(merged)]
                })
            }
            StepState::Comb { by, held } => {
                held.push_str(&value.to_str_context());
                self.comb_held(by, held)
            }
            StepState::Split { args, held } => {
                held.push_str(&value.to_str_context());
                let text = Value::str(std::mem::take(held));
                let pieces = self.call_method_with_values(text, "split", args.clone())?;
                let mut pieces: Vec<Value> = Self::value_to_list(&pieces)
                    .iter()
                    .map(|piece| Value::str(piece.to_string_value()))
                    .collect();
                *held = pieces.pop().map(|last| last.to_string_value()).unwrap_or_default();
                Ok(pieces)
            }
        }
    }

    /// The pieces a `comb` stage takes out of the text `held`, which keeps
    /// what comes after the last one.
    // Cost: O(t), t = chars of the text held.
    fn comb_held(&mut self, by: &CombBy, held: &mut String) -> Result<Vec<Value>, RuntimeError> {
        use crate::grapheme_break::UnicodeSegmentation;
        Ok(match by {
            CombBy::Chars => std::mem::take(held)
                .graphemes(true)
                .map(|c| Value::str(c.to_string()))
                .collect(),
            CombBy::Count(count) => {
                let chars: Vec<&str> = held.graphemes(true).collect();
                let whole = chars.len() / count * count;
                let pieces = chars[..whole]
                    .chunks(*count)
                    .map(|piece| Value::str(piece.concat()))
                    .collect();
                *held = chars[whole..].concat();
                pieces
            }
            CombBy::Text(text) => {
                let found = held.matches(text.as_str()).count();
                if let Some(last) = held.rfind(text.as_str()).filter(|_| found > 0) {
                    *held = held[last + text.len()..].to_string();
                }
                vec![Value::str(text.clone()); found]
            }
            CombBy::Regex(regex) => {
                let args = vec![regex.clone(), Value::pair("match".to_string(), Value::TRUE)];
                let matches = self.call_method_with_values(Value::str(held.clone()), "comb", args)?;
                let matches = Self::value_to_list(&matches);
                if let Some(last) = matches.last() {
                    let end = self.call_method_with_values(last.clone(), "to", Vec::new())?;
                    *held = drop_chars(held, end.as_int().unwrap_or(0).max(0) as usize);
                }
                matches.iter().map(|m| Value::str(m.to_string_value())).collect()
            }
        })
    }

    /// The `mode` combinator over a materialized supply's `values`: the
    /// values fold through one tap's state, so a finite supply and a live
    /// one answer alike.
    // Cost: O(v) steps, v = values (each as in [`Self::step_emit`]).
    pub(in crate::runtime) fn step_fold(
        &mut self,
        mode: &str,
        args: Vec<Value>,
        values: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let Some(mut state) = step_state(mode, &step_params(mode, args)?) else {
            return Ok(Vec::new());
        };
        let mut out = Vec::new();
        for value in values {
            out.extend(self.step_emit(&mut state, value)?);
        }
        out.extend(step_finish(state));
        Ok(out)
    }

    /// A stage's callable (or its own check) died: quit the stage, as
    /// `map`'s does (#18473), and report it stopped.
    // Cost: O(1) plus the downstream quit.
    pub(super) fn buffer_stage_quit(&mut self, id: u64, err: RuntimeError, emitter: &Value) -> Result<bool, RuntimeError> {
        super::supply_derive_buffer::buffer_retire(id);
        let reason = self.supply_stage_quit_reason(err)?;
        self.call_method_with_values(emitter.clone(), "quit", vec![reason])?;
        Ok(true)
    }
}
