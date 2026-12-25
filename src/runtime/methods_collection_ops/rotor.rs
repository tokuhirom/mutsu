//! `.rotor`: its cycle of specs, and the sub-lists of a list that is there.
//! The stepping is `list_gen_rotor.rs`; a list that may not end, or a cycle
//! that may not, is a stage of `vm_helpers_lazy_adaptor.rs`.

use super::*;
use crate::value::RotorCycle;
use crate::value::list_gen_rotor::{RotorCount, RotorSpec, RotorState};

impl Interpreter {
    /// One spec of a `.rotor` cycle: `n`, `*`, `n => gap`, or anything that is
    /// a number (a list counts its elements).
    // Cost: O(1), or O(n) for a string of n characters.
    pub(crate) fn rotor_spec_of(spec: &Value) -> Result<RotorSpec, RuntimeError> {
        let (count, gap) = match spec.view() {
            ValueView::Pair(k, v) => (Value::str(k.clone()), v.clone()),
            ValueView::ValuePair(k, v) => (k.clone(), v.clone()),
            _ => (spec.clone(), Value::int(0)),
        };
        let Some(n) = Self::parse_repeat_count(&count)? else {
            return Ok(RotorSpec {
                count: RotorCount::Rest,
                gap: 0,
            });
        };
        if n < 0 {
            return Err(rotor_out_of_range(
                n,
                "0..^Inf",
                format!(
                    "Rotorizing sublist length is out of range. Is: {n}, should be in 0..^Inf; \n\
                     Did you mean to specify a Pair with => {n}?"
                ),
            ));
        }
        Ok(RotorSpec {
            count: RotorCount::Fixed(n as usize),
            gap: Self::parse_repeat_count(&gap)?.unwrap_or(i64::MAX),
        })
    }

    /// The cycle and the `:partial` of a `.rotor` call. A lone list is the
    /// cycle; of several arguments each is one spec. `None` without a cycle.
    // Cost: O(s), s = specs known beforehand.
    pub(crate) fn rotor_cycle_of(
        args: &[Value],
    ) -> Result<Option<(RotorCycle, bool)>, RuntimeError> {
        let mut partial = false;
        let mut positional: Vec<Value> = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, val) if key == "partial" => partial = val.truthy(),
                _ => positional.push(arg.clone()),
            }
        }
        let specs = match positional.as_slice() {
            [] => return Ok(None),
            [one] => match one.view() {
                ValueView::Int(n) if n < 1 => return Err(rotor_count_out_of_range(n)),
                ValueView::Array(items, ..) => items.to_vec(),
                // A cycle not run yet may not end.
                ValueView::Seq(body) if body.is_gather_source() || body.is_map_grep_source() => {
                    let list = one.clone();
                    return Ok(Some((RotorCycle::Pulled { list, len: None }, partial)));
                }
                ValueView::Seq(items) => items.to_vec(),
                ValueView::Slip(items) => items.to_vec(),
                ValueView::LazyList(_) => {
                    let list = one.clone();
                    return Ok(Some((RotorCycle::Pulled { list, len: None }, partial)));
                }
                ValueView::Range(start, end) | ValueView::RangeExcl(start, end) => {
                    let last = match one.view() {
                        ValueView::RangeExcl(..) if end != i64::MAX => end - 1,
                        _ => end,
                    };
                    let len = (last != i64::MAX).then(|| (last - start + 1).max(0) as usize);
                    let specs = match len {
                        Some(0) => Vec::new(),
                        _ => vec![RotorSpec {
                            count: RotorCount::Range { start, len },
                            gap: 0,
                        }],
                    };
                    return Ok(Some((RotorCycle::Fixed(specs), partial)));
                }
                // `1..Inf` and the like: its counts, one after another.
                _ if one.is_range() => {
                    let list = one.clone();
                    return Ok(Some((RotorCycle::Pulled { list, len: None }, partial)));
                }
                _ => positional,
            },
            _ => positional,
        };
        let specs = specs.iter().map(Self::rotor_spec_of);
        let specs = specs.collect::<Result<Vec<_>, _>>()?;
        Ok(Some((RotorCycle::Fixed(specs), partial)))
    }

    /// Cost: O(1) per call on a non-shaped Array whose specs cannot step before
    /// the start (a lazy Seq, `ListGen::Rotor`), then O(n) per sublist of n
    /// pulled; otherwise O(e + s), e = elements of the invocant (decomposed
    /// eagerly), s = total elements of the produced sublists. A lazy invocant
    /// throws X::Cannot::Lazy before reaching here.
    pub(in crate::runtime) fn dispatch_rotor(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // `rotor` has no candidate without a cycle spec.
        let Some((cycle, partial)) = Self::rotor_cycle_of(args)? else {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                &target, "rotor", args,
            ));
        };
        let rotor_specs = match cycle {
            RotorCycle::Fixed(specs) if specs.is_empty() => return Ok(Value::seq(Vec::new())),
            RotorCycle::Fixed(specs) => specs,
            pulled => return Ok(crate::vm::rotor_stage(target, pulled, partial)),
        };

        // Get the items to rotor over (force LazyList if needed)
        let lazy_forced = if let ValueView::LazyList(ll) = target.view() {
            Some(self.force_lazy_list_bridge(&ll)?)
        } else {
            None
        };
        let target = match lazy_forced {
            Some(items) => Value::array(items),
            None => target,
        };
        // A (non-shaped) Array rotors lazily over its live elements, as
        // Rakudo's does -- unless a negative gap could step before the start
        // of the list, which throws mid-iteration and a pure iterator cannot.
        let viewed = match target.view() {
            ValueView::Seq(body) if !RotorState::can_underflow(&rotor_specs) => {
                body.take_viewed_array()
            }
            _ => None,
        };
        let (target, cells) = viewed.unwrap_or((target, false));
        if !RotorState::can_underflow(&rotor_specs) {
            let items = crate::value::MapGrepItems::of(&target, Vec::new);
            if matches!(items, crate::value::MapGrepItems::Live(_)) {
                return Ok(Value::seq_list_gen(
                    crate::value::ListGen::rotor(items, RotorState::new(rotor_specs, partial), cells),
                    false,
                ));
            }
        }
        let items = if crate::runtime::utils::is_shaped_array(&target) {
            crate::runtime::utils::shaped_array_leaves(&target)
        } else {
            Self::value_to_list(&target)
        };
        let mut state = RotorState::new(rotor_specs, partial);
        let mut result: Vec<Value> = Vec::new();
        loop {
            match state.step(&items) {
                Ok(Some(chunk)) => result.push(chunk),
                Ok(None) => break,
                Err(underflow) => {
                    return Err(rotor_gap_out_of_range(underflow.count, underflow.gap));
                }
            }
        }
        Ok(Value::seq(result))
    }
}

/// The `X::OutOfRange` raku throws for a `rotor`/`batch` sublist length
/// outside `1..^Inf`. A length of 0 (or negative) is rejected eagerly because
/// a zero-length batch never advances the cursor and would loop forever.
fn rotor_count_out_of_range(count: i64) -> RuntimeError {
    let msg =
        format!("Batching sublist length is out of range. Is: {count}, should be in 1..^Inf");
    rotor_out_of_range(count, "1..^Inf", msg)
}

/// The `X::OutOfRange` of a negative gap larger than its sublist.
pub(crate) fn rotor_gap_out_of_range(count: i64, gap: i64) -> RuntimeError {
    let range = format!("-{count}..^Inf");
    let msg = format!(
        "Rotorizing gap is out of range. Is: {gap}, should be in {range}; \nEnsure a negative gap \
         is not larger than the length of the sublist"
    );
    rotor_out_of_range(gap, &range, msg)
}

fn rotor_out_of_range(got: i64, range: &str, msg: String) -> RuntimeError {
    let mut attrs = HashMap::new();
    attrs.insert("got".to_string(), Value::int(got));
    attrs.insert("range".to_string(), Value::str(range.to_string()));
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let ex = Value::make_instance(crate::sym!("X::OutOfRange"), attrs);
    let mut err = RuntimeError::new(format!("X::OutOfRange: {msg}"));
    err.exception = Some(Box::new(ex));
    err
}
