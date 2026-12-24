use super::flat::join_flat;
use super::math::is_extrema_named_pair;
use crate::runtime;
use crate::value::{RuntimeError, Value, ValueView};

fn failure_exception(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::failure_class::is_failure_class(class_name) => {
            attributes.as_map().get(crate::sym!("exception")).cloned()
        }
        ValueView::Mixin(inner, mixins) => {
            if let Some(mixed) = mixins.get("Failure")
                && let Some(ex) = failure_exception(mixed)
            {
                return Some(ex);
            }
            failure_exception(inner)
        }
        _ => None,
    }
}

fn minmax_two(arg1: &Value, arg2: &Value, want_max: bool) -> Result<Value, RuntimeError> {
    let ex1 = failure_exception(arg1);
    let ex2 = failure_exception(arg2);
    if ex1.is_some() && ex2.is_some() {
        let ex = ex1.unwrap_or(Value::NIL);
        let mut err = RuntimeError::new(ex.to_string_value());
        err.exception = Some(Box::new(ex));
        return Err(err);
    }
    if ex1.is_some() {
        return Ok(arg1.clone());
    }
    if ex2.is_some() {
        return Ok(arg2.clone());
    }
    if !runtime::types::value_is_defined(arg1) {
        return Ok(arg2.clone());
    }
    if !runtime::types::value_is_defined(arg2) {
        return Ok(arg1.clone());
    }

    let cmp = crate::runtime::compare_values(arg1, arg2);
    Ok(if (want_max && cmp >= 0) || (!want_max && cmp <= 0) {
        arg1.clone()
    } else {
        arg2.clone()
    })
}

pub(crate) fn native_function_2arg(
    name: &str,
    arg1: &Value,
    arg2: &Value,
) -> Option<Result<Value, RuntimeError>> {
    match name {
        "combinations" => {
            // combinations($n_or_iterable, $k_or_range)
            // If first arg is an iterable, use its elements; otherwise treat as
            // numeric n. An itemized Iterable (`combinations($n, $k)` with `$n`
            // bound from a `$` param) still iterates its ELEMENTS — the spec
            // pins `&combinations(Iterable, k)` to the method form
            // (S32-list/combinations.t subtest 33).
            // ADR-0040 slices 1-2: `value_to_list_for_receiver` is exactly the
            // "decompose this value into ITS OWN elements" primitive this arm
            // needs -- it strips an itemized `Array` kind (the shape this arm
            // used to unwrap by hand) AND an itemized `Hash` flag, which an
            // element read out of a container now also carries.
            let arg1 = arg1.descalarize();
            let items = match arg1.view() {
                ValueView::Array(..)
                | ValueView::Seq(..)
                | ValueView::Slip(..)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Hash(..) => runtime::value_to_list_for_receiver(arg1),
                _ => {
                    let n = runtime::to_int(arg1);
                    if n <= 0 {
                        Vec::new()
                    } else {
                        (0..n).map(Value::int).collect()
                    }
                }
            };
            // `$k` is an Int or a Range, read by the `combinations($of)` rows'
            // handler itself (an allomorph `$k` is one the guard step does not
            // admit, so the method entry would decline it).
            crate::builtins::method_table::list_aggregate::combinations_of(
                &Value::array(items),
                std::slice::from_ref(arg2),
            )
        }
        // Cost: O(n + k), n = elements of the list (copied), k = count rolled.
        // `roll($count, @list)` is the method `.roll($count)` on the list, one
        // implementation for both forms (the sub form had its own copy, which
        // did not know the `Whatever` type object as a count).
        "roll" => {
            let list = Value::array(runtime::value_to_list(arg2));
            crate::builtins::sampling::roll(&list, std::slice::from_ref(arg1))
        }
        // Cost: O(n + k), n = elements of the list (copied), k = count picked.
        // `pick($count, @list)` is the method `.pick($count)` on the list.
        "pick" => {
            let list = Value::array(runtime::value_to_list(arg2));
            crate::builtins::sampling::pick(&list, std::slice::from_ref(arg1))
        }
        "atan2" => {
            // atan2(y, x)
            if matches!(arg1.view(), ValueView::Instance { .. })
                || matches!(arg2.view(), ValueView::Instance { .. })
            {
                return None;
            }
            let y = runtime::to_float_value(arg1).unwrap_or(0.0);
            let x = runtime::to_float_value(arg2).unwrap_or(0.0);
            Some(Ok(Value::num(y.atan2(x))))
        }
        "roots" => {
            // roots($number, $n) — compute nth roots of $number
            Some(crate::builtins::methods_narg::compute_roots(arg1, arg2))
        }
        // Cost: O(n), n = chars of the string.
        "chop" => {
            // Type objects (Package) should throw
            if let ValueView::Package(type_name) = arg1.view() {
                return Some(Err(RuntimeError::new(format!(
                    "Cannot resolve caller chop({}:U)",
                    type_name,
                ))));
            }
            let s = arg1.to_string_value();
            let n = match arg2.view() {
                ValueView::Int(i) => i.max(0) as usize,
                ValueView::BigInt(bi) => {
                    use num_traits::ToPrimitive;
                    bi.to_usize().unwrap_or(usize::MAX)
                }
                ValueView::Num(f) => (f as i64).max(0) as usize,
                _ => arg2.to_string_value().parse::<usize>().unwrap_or(1),
            };
            let char_count = s.chars().count();
            let keep = char_count.saturating_sub(n);
            let result: String = s.chars().take(keep).collect();
            Some(Ok(Value::str(result)))
        }
        // `join(sep, list)`: flatten `list` (slurpy/`flat` semantics) and join.
        // The previous inline version ignored the separator for a `Range` arg
        // (`join("-", 1..4)` -> "1 2 3 4"); the shared `join_flat` fixes it.
        // Returns `None` for an un-realized lazy list -> the interpreter forces it.
        // Returns `None` too when an element may carry a user-defined `.Str`,
        // so the interpreter's `builtin_join` dispatches it (see
        // `join_needs_interpreter`).
        "join"
            if !super::flat::join_needs_interpreter(arg1)
                && !super::flat::join_needs_interpreter(arg2) =>
        {
            join_flat(&arg1.to_string_value(), std::slice::from_ref(arg2))
                .map(|joined| joined.map(Value::str))
        }
        "rotate" => {
            if let Some(shape) = crate::runtime::utils::shaped_array_shape(arg1) {
                if shape.len() > 1 {
                    return Some(Err(RuntimeError::illegal_on_fixed_dimension_array(
                        "rotate",
                    )));
                }
                // 1D shaped array: rotate the leaves
                let leaves = crate::runtime::utils::shaped_array_leaves(arg1);
                let len = leaves.len() as i64;
                if len == 0 {
                    return Some(Ok(Value::array(Vec::new())));
                }
                let count = runtime::to_int(arg2);
                let n = ((count % len) + len) % len;
                let n = n as usize;
                let mut rotated = Vec::with_capacity(leaves.len());
                rotated.extend_from_slice(&leaves[n..]);
                rotated.extend_from_slice(&leaves[..n]);
                return Some(Ok(Value::array(rotated)));
            }
            match arg1.view() {
                ValueView::Array(items, ..) => {
                    let count = runtime::to_int(arg2);
                    let len = items.len() as i64;
                    if len == 0 {
                        return Some(Ok(Value::array(Vec::new())));
                    }
                    let n = ((count % len) + len) % len;
                    let n = n as usize;
                    let mut rotated = Vec::with_capacity(items.len());
                    rotated.extend_from_slice(&items[n..]);
                    rotated.extend_from_slice(&items[..n]);
                    Some(Ok(Value::array(rotated)))
                }
                _ => Some(Ok(Value::NIL)),
            }
        }
        // Cost: O(p + m) amortized, p = match position, m = chars of the needle;
        // the byte offset is converted through the cached grapheme index.
        "index" => {
            // Skip native path for junctions — fall through to interpreter for auto-threading
            if matches!(arg1.view(), ValueView::Junction { .. })
                || matches!(arg2.view(), ValueView::Junction { .. })
            {
                return None;
            }
            // Fall through to runtime for arrays (list of needles): the runtime
            // handler returns the smallest index at which any needle matches.
            if matches!(arg2.view(), ValueView::Array(..)) {
                return None;
            }
            let needle = arg2.to_string_value();
            Some(Ok(crate::builtins::grapheme_index::with_str_index(
                arg1,
                |s, idx| match crate::builtins::grapheme_index::find_graphemes(s, idx, 0, &needle) {
                    Some(pos) => Value::int(idx.grapheme_at(s, pos) as i64),
                    None => Value::NIL,
                },
            )))
        }
        "indices" => {
            // Fall through to runtime -- handles named params, overlap, etc.
            None
        }
        // Cost: O(n - p + m) amortized, p = match position, m = chars of the
        // needle; the byte offset is converted through the cached grapheme index.
        "rindex" => {
            // Fall through to runtime for arrays (list of needles)
            if matches!(arg2.view(), ValueView::Array(..)) {
                return None;
            }
            let needle = arg2.to_string_value();
            Some(Ok(crate::builtins::grapheme_index::with_str_index(
                arg1,
                |s, idx| match crate::builtins::grapheme_index::rfind_graphemes(
                    s,
                    idx,
                    s.len(),
                    &needle,
                ) {
                    Some(pos) => Value::int(idx.grapheme_at(s, pos) as i64),
                    None => Value::NIL,
                },
            )))
        }
        // Cost: O(k) amortized, k = chars returned (see `native_substr_slice`).
        "substr" => {
            if matches!(arg1.view(), ValueView::Junction { .. })
                || matches!(arg2.view(), ValueView::Junction { .. })
            {
                return None;
            }
            crate::builtins::substr::native_substr_slice(arg1, arg2, None)
        }
        "samemark" => {
            let target = arg1.to_string_value();
            let source = arg2.to_string_value();
            Some(Ok(Value::str(crate::builtins::samemark_string(
                &target, &source,
            ))))
        }
        "samecase" => {
            let source = arg1.to_string_value();
            let pattern = arg2.to_string_value();
            Some(Ok(Value::str(crate::builtins::samecase_string(
                &source, &pattern,
            ))))
        }
        "log" => {
            if matches!(arg1.view(), ValueView::Instance { .. })
                || matches!(arg2.view(), ValueView::Instance { .. })
            {
                return None;
            }
            if matches!(arg1.view(), ValueView::Complex(..))
                || matches!(arg2.view(), ValueView::Complex(..))
            {
                return crate::builtins::method_table::scalars::math::log_1(
                    arg1,
                    std::slice::from_ref(arg2),
                );
            }
            let x = runtime::to_float_value(arg1).unwrap_or(f64::NAN);
            let base_val = runtime::to_float_value(arg2).unwrap_or(f64::NAN);
            Some(Ok(crate::builtins::math_prim::log_base(x, base_val)))
        }
        "exp" => {
            // exp($x, $base) = $base ** $x — delegate to the `**` operator so
            // integer bases/exponents stay exact (raku: `exp(72, 10)` is the Int
            // 10**72, not the Num 1e72), while non-integer args still yield a Num.
            if !matches!(arg1.view(), ValueView::Complex(..))
                && !matches!(arg2.view(), ValueView::Complex(..))
            {
                return Some(Ok(crate::builtins::arith::arith_pow(
                    arg2.clone(),
                    arg1.clone(),
                )));
            }
            let (base_r, base_i) = match arg2.view() {
                ValueView::Int(i) => (i as f64, 0.0),
                ValueView::Num(f) => (f, 0.0),
                ValueView::Rat(n, d) if d != 0 => (crate::value::rat_to_f64(n, d), 0.0),
                ValueView::Complex(r, i) => (r, i),
                _ => return None,
            };
            let (exp_r, exp_i) = match arg1.view() {
                ValueView::Int(i) => (i as f64, 0.0),
                ValueView::Num(f) => (f, 0.0),
                ValueView::Rat(n, d) if d != 0 => (crate::value::rat_to_f64(n, d), 0.0),
                ValueView::Complex(r, i) => (r, i),
                _ => return None,
            };
            let ln_r = (base_r * base_r + base_i * base_i).sqrt().ln();
            let ln_i = base_i.atan2(base_r);
            let prod_r = exp_r * ln_r - exp_i * ln_i;
            let prod_i = exp_r * ln_i + exp_i * ln_r;
            let ea = prod_r.exp();
            let result_r = ea * prod_i.cos();
            let result_i = ea * prod_i.sin();
            Some(Ok(Value::complex(result_r, result_i)))
        }
        "round" => {
            // Keep integer/rational rounding exact (e.g. `round(1000, 23.01)`
            // == 989.43, not 989.4300000000001).
            if let Some(exact) = crate::builtins::arith::exact_round_scaled(arg1, arg2) {
                return Some(Ok(exact));
            }
            let x = runtime::to_float_value(arg1)?;
            let scale = runtime::to_float_value(arg2)?;
            // Raku-style rounding: (x + 0.5).floor()
            fn raku_round_f64(x: f64) -> f64 {
                (x + 0.5).floor()
            }
            if scale == 0.0 {
                Some(Ok(Value::int(raku_round_f64(x) as i64)))
            } else {
                let factor = (1.0 / scale).abs();
                Some(Ok(Value::num(raku_round_f64(x * factor) / factor)))
            }
        }
        "min" | "max" => {
            if is_extrema_named_pair(arg1) || is_extrema_named_pair(arg2) {
                return None;
            }
            // Nothing but undefined values is an empty list to the fold.
            use crate::vm::vm_undefined_operands::is_undefined_operand;
            if is_undefined_operand(arg1) && is_undefined_operand(arg2) {
                return Some(Ok(Value::num(if name == "max" {
                    f64::NEG_INFINITY
                } else {
                    f64::INFINITY
                })));
            }
            // The listop folds with `cmp`, the later value first (#20147).
            if let Some(err) = crate::runtime::cmp_candidate_tie::cmp_candidate_tie(arg2, arg1) {
                return Some(Err(err));
            }
            Some(minmax_two(arg1, arg2, name == "max"))
        }
        // Cost: O(1), the same lazy Seq as `Str.words($limit)`.
        "words" => {
            let limit = crate::value::str_iter_limit(arg2)?;
            Some(Ok(crate::value::str_iter_seq(
                arg1,
                crate::value::StrIterMode::Words,
                limit,
            )))
        }
        // `uniprop($x, $prop)` is `$x.uniprop($prop)` -- one implementation.
        // Cost: O(1) (a table lookup) plus the property name's parse.
        "uniprop" => crate::builtins::method_table::scalars::unicode::uniprop_of(
            arg1,
            std::slice::from_ref(arg2),
        ),
        // `uniprops($x, $prop)` is `$x.uniprops($prop)` -- one implementation.
        // Cost: O(n), n = chars of the string, plus the property name's parse.
        "uniprops" => crate::builtins::method_table::scalars::unicode::uniprops_of(
            arg1,
            std::slice::from_ref(arg2),
        ),
        // `unpolar($mag, $angle)` is `$mag.unpolar($angle)` -- one
        // implementation.
        // Cost: O(1) (O(n) for a Str argument, n = chars of the parse).
        "unpolar" => {
            // A user `Real` takes the builtin through its `.Bridge`, which the
            // caller's coercion supplies.
            if matches!(arg1.view(), ValueView::Instance { .. })
                || matches!(arg2.view(), ValueView::Instance { .. })
            {
                return None;
            }
            crate::builtins::method_table::scalars::math::unpolar(arg1, std::slice::from_ref(arg2))
        }
        // `unimatch($x, $value)` is `$x.unimatch($value)` -- one implementation.
        // Cost: O(1) (a table lookup) plus the value name's parse.
        "unimatch" => crate::builtins::method_table::scalars::unicode::unimatch(
            arg1,
            std::slice::from_ref(arg2),
        ),
        _ => None,
    }
}
