use super::dispatch_2arg::native_function_2arg;
use super::math::{gcd_u64, generic_range_as_bigint, is_extrema_named_pair};
use crate::runtime;
use crate::value::flat::{deitemize_flat_operand, flat_val, is_infinite_range};
use crate::value::{RuntimeError, Value, ValueView};
use num_bigint::BigInt as NumBigInt;

/// Gauss sum of the inclusive integer range `lo..hi` (empty when `lo > hi`),
/// computed in i128 so the product never overflows for i64 endpoints — the
/// sum of `1 .. 10_000_000_000_000` is ~5e25, far past i64.
fn int_series_sum_i128(lo: i64, hi: i64) -> i128 {
    if lo > hi {
        return 0;
    }
    let n = (hi as i128) - (lo as i128) + 1;
    n * ((lo as i128) + (hi as i128)) / 2
}

/// Fold an i128 arithmetic-series sum into the running `sum` accumulator.
/// Returns `Some(value)` when the total no longer fits in `i64` and the whole
/// `sum` must be returned early as a BigInt (mirrors the `GenericRange` arm),
/// otherwise `None` after updating `total`/`total_f` in place.
fn fold_series_sum(total: &mut i64, total_f: &mut f64, has_num: bool, s: i128) -> Option<Value> {
    if has_num {
        *total_f += s as f64;
        return None;
    }
    if let Ok(v) = i64::try_from(s)
        && let Some(nt) = total.checked_add(v)
    {
        *total = nt;
        return None;
    }
    Some(Value::bigint_arc(std::sync::Arc::new(
        NumBigInt::from(*total) + NumBigInt::from(s),
    )))
}

pub(crate) fn native_function_variadic(
    name: &str,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    match name {
        "pack" => {
            // pack(Str $template, *@items) — flatten the trailing items so
            // `pack 'S' x $n, $list` (one List arg) sees individual elements.
            let template = args.first().map(Value::to_string_value).unwrap_or_default();
            let mut items = Vec::new();
            for a in args.iter().skip(1) {
                flat_val(a, &mut items, true);
            }
            Some(crate::builtins::pack::pack(&template, &items))
        }
        "unpack" => {
            // unpack(Blob $blob, Str $template)
            let bytes = args
                .first()
                .map(crate::runtime::Interpreter::extract_buf_bytes)
                .unwrap_or_default();
            let template = args.get(1).map(Value::to_string_value).unwrap_or_default();
            Some(crate::builtins::pack::unpack(&bytes, &template))
        }
        "min" => {
            if args.is_empty() {
                return Some(Ok(Value::NIL));
            }
            if args.iter().any(is_extrema_named_pair) {
                return None;
            }
            let mut acc = args[0].clone();
            for rhs in &args[1..] {
                let next = native_function_2arg("min", &acc, rhs)?;
                match next {
                    Ok(v) => acc = v,
                    Err(e) => return Some(Err(e)),
                }
            }
            Some(Ok(acc))
        }
        "max" => {
            if args.is_empty() {
                return Some(Ok(Value::NIL));
            }
            if args.iter().any(is_extrema_named_pair) {
                return None;
            }
            let mut acc = args[0].clone();
            for rhs in &args[1..] {
                let next = native_function_2arg("max", &acc, rhs)?;
                match next {
                    Ok(v) => acc = v,
                    Err(e) => return Some(Err(e)),
                }
            }
            Some(Ok(acc))
        }
        // Cost: O(e), e = codepoints passed.
        "chrs" => {
            let mut result = String::new();
            let push_chr = |result: &mut String, v: &Value| -> Result<(), RuntimeError> {
                let code = match v.view() {
                    ValueView::Int(i) => i,
                    ValueView::Num(f) => f as i64,
                    _ => v.to_string_value().parse::<i64>().unwrap_or(-1),
                };
                // A literal U+10FFFD is escaped (ADR-17800).
                crate::grapheme_break::push_codepoint(
                    result,
                    crate::builtins::str_prim::codepoint::chr_char(code)?,
                );
                Ok(())
            };
            for arg in args {
                // Flatten Array/Range/Seq/Slip just like the slurpy `*@codes`
                // signature so chrs(72..74) / chrs((72,73,74)) work.
                for item in crate::runtime::utils::value_to_list(arg) {
                    if let Err(e) = push_chr(&mut result, &item) {
                        return Some(Err(e));
                    }
                }
            }
            Some(Ok(Value::str(crate::builtins::nfc(result))))
        }
        // Cost: O(sum e_i + n * min(e_i)), e_i = elements of the i-th of n lists
        // (each copied whole). A lazy/infinite column never reaches here: the
        // interpreter streams it (`Interpreter::builtin_zip_unbounded`).
        "zip" => {
            // zip([@a], [@b], ...) — interleave elements from each list
            // zip takes a single list-of-lists argument; each sub-list is a
            // "column" and zip transposes them into rows.
            let raw_inputs = if args.len() == 1 {
                runtime::value_to_list(&args[0])
            } else {
                args.to_vec()
            };
            // A mutable Array column hands out its element containers, so a
            // row element aliases `@a[i]` as in Rakudo (#21208).
            let lists: Vec<Vec<Value>> = raw_inputs
                .iter()
                .map(|c| {
                    crate::runtime::Interpreter::zip_column_element_cells(c)
                        .unwrap_or_else(|| runtime::value_to_list(c))
                })
                .collect();
            let min_len = lists.iter().map(|l| l.len()).min().unwrap_or(0);
            let mut result = Vec::with_capacity(min_len);
            for i in 0..min_len {
                let row: Vec<Value> = lists.iter().map(|l| l[i].clone()).collect();
                result.push(Value::array(row));
            }
            // `zip` returns a Seq (so `.^name` is Seq, `.raku` shows `.Seq`),
            // matching Rakudo and the `Z` metaop n-ary path.
            Some(Ok(Value::seq(result)))
        }
        "flat" => {
            if args.len() == 1 && is_infinite_range(&args[0]) {
                return Some(Ok(args[0].clone()));
            }
            // Onearg rule: `flat($(1,2,3))` un-itemizes its sole argument (the
            // slurpy `**@list` treats a single container arg as the list), but
            // `flat(0, $(1,2,3))` keeps each itemized arg as a single element.
            if args.iter().any(crate::value::flat::has_deferred_seq) {
                return None;
            }
            let single = args.len() == 1;
            let mut result = Vec::new();
            for arg in args {
                if single {
                    flat_val(&deitemize_flat_operand(arg), &mut result, true);
                } else {
                    flat_val(arg, &mut result, true);
                }
            }
            Some(Ok(Value::seq(result)))
        }
        "sum" => {
            // `sum(+values)`: a lone list is summed; among several arguments
            // each is one addend, a list counting as its number of elements.
            if args.len() > 1
                && args
                    .iter()
                    .any(|a| !matches!(a.view(), ValueView::Int(_) | ValueView::Num(_)))
            {
                return Some(
                    crate::runtime::builtins_collection_listops::slurped_elements(args)
                        .into_iter()
                        .try_fold(
                            Value::int(0),
                            crate::builtins::methods_0arg::collection::add_with_junction_threading,
                        ),
                );
            }
            // If any argument (or element inside an array arg) is a Junction,
            // fold with junction-aware addition
            let has_junction = args.iter().any(|a| match a.view() {
                ValueView::Junction { .. } => true,
                ValueView::Array(items, ..) => items
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::Junction { .. })),
                ValueView::Seq(items) => items
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::Junction { .. })),
                _ => false,
            });
            if has_junction {
                let items: Vec<Value> = args
                    .iter()
                    .flat_map(|a| match a.view() {
                        ValueView::Array(items, ..) => items.iter().cloned().collect::<Vec<_>>(),
                        ValueView::Seq(items) => items.iter().cloned().collect::<Vec<_>>(),
                        _ => vec![a.clone()],
                    })
                    .collect();
                let result = items.into_iter().try_fold(
                    Value::int(0),
                    |acc, item| -> Result<Value, RuntimeError> {
                        crate::builtins::methods_0arg::collection::add_with_junction_threading(
                            acc, item,
                        )
                    },
                );
                return Some(result);
            }
            // Anything beyond Int/Num (Rat, FatRat, BigInt, Complex, Str, ...) must
            // promote through `+` like the method form; the i64/f64 fast path below
            // would truncate it (`sum(1, 0.5)` is 1.5, not 1).
            if let Some(items) = sum_generic_items(args) {
                return Some(
                    items
                        .into_iter()
                        .try_fold(Value::int(0), crate::builtins::arith_add),
                );
            }
            let mut total: i64 = 0;
            let mut has_num = false;
            let mut total_f: f64 = 0.0;
            for arg in args {
                match arg.view() {
                    ValueView::Int(i) => {
                        if has_num {
                            total_f += i as f64;
                        } else {
                            total += i;
                        }
                    }
                    ValueView::Num(f) => {
                        if !has_num {
                            total_f = total as f64;
                            has_num = true;
                        }
                        total_f += f;
                    }
                    ValueView::Range(a, b) => {
                        let s = int_series_sum_i128(a, b);
                        if let Some(v) = fold_series_sum(&mut total, &mut total_f, has_num, s) {
                            return Some(Ok(v));
                        }
                    }
                    ValueView::RangeExcl(a, b) => {
                        let s = int_series_sum_i128(a, b - 1);
                        if let Some(v) = fold_series_sum(&mut total, &mut total_f, has_num, s) {
                            return Some(Ok(v));
                        }
                    }
                    ValueView::RangeExclStart(a, b) => {
                        let s = int_series_sum_i128(a + 1, b);
                        if let Some(v) = fold_series_sum(&mut total, &mut total_f, has_num, s) {
                            return Some(Ok(v));
                        }
                    }
                    ValueView::RangeExclBoth(a, b) => {
                        let s = int_series_sum_i128(a + 1, b - 1);
                        if let Some(v) = fold_series_sum(&mut total, &mut total_f, has_num, s) {
                            return Some(Ok(v));
                        }
                    }
                    ValueView::GenericRange {
                        start,
                        end,
                        excl_start,
                        excl_end,
                    } => {
                        // Try to detect integer-valued ranges for Gauss formula
                        let start_bi = generic_range_as_bigint(start);
                        let end_bi = generic_range_as_bigint(end);
                        if let (Some(a), Some(b)) = (start_bi, end_bi) {
                            let one = NumBigInt::from(1);
                            let two = NumBigInt::from(2);
                            let zero = NumBigInt::from(0);
                            let eff_start = if excl_start { &a + &one } else { a };
                            let eff_end = if excl_end { &b - &one } else { b };
                            if eff_start <= eff_end {
                                let n = &eff_end - &eff_start + &one;
                                let s_plus = &eff_start + &eff_end;
                                let s = if &s_plus % &two == zero {
                                    (&s_plus / &two) * &n
                                } else {
                                    &s_plus * (&n / &two)
                                };
                                if let Ok(val) = i64::try_from(&s) {
                                    if has_num {
                                        total_f += val as f64;
                                    } else {
                                        total += val;
                                    }
                                } else {
                                    // Result is too large for i64, return BigInt directly
                                    return Some(Ok(Value::bigint_arc(std::sync::Arc::new(s))));
                                }
                            }
                        } else {
                            // Non-integer range: sum via list with Rat support
                            let items = crate::runtime::utils::value_to_list(arg);
                            let items_have_rat = items
                                .iter()
                                .any(|v| matches!(v.view(), ValueView::Rat(_, _)));
                            if items_have_rat {
                                // Use rational arithmetic for the entire result
                                let mut rat_num: i64 = total;
                                let mut rat_den: i64 = 1;
                                for item in &items {
                                    let (in_num, in_den) = match item.view() {
                                        ValueView::Rat(n, d) => (n, d),
                                        ValueView::Int(n) => (n, 1),
                                        _ => (crate::runtime::to_int(item), 1),
                                    };
                                    rat_num = rat_num * in_den + in_num * rat_den;
                                    rat_den *= in_den;
                                    let g = gcd_u64(rat_num.unsigned_abs(), rat_den.unsigned_abs())
                                        as i64;
                                    if g > 1 {
                                        rat_num /= g;
                                        rat_den /= g;
                                    }
                                }
                                // Return Rat result directly
                                return if rat_den == 1 {
                                    Some(Ok(Value::int(rat_num)))
                                } else {
                                    Some(Ok(Value::rat_raw(rat_num, rat_den)))
                                };
                            }
                            for item in &items {
                                match item.view() {
                                    ValueView::Int(i) => {
                                        if has_num {
                                            total_f += i as f64;
                                        } else {
                                            total += i;
                                        }
                                    }
                                    ValueView::Num(f) => {
                                        if !has_num {
                                            total_f = total as f64;
                                            has_num = true;
                                        }
                                        total_f += f;
                                    }
                                    _ => {
                                        if has_num {
                                            total_f += item.to_f64();
                                        } else {
                                            total += item.to_f64() as i64;
                                        }
                                    }
                                }
                            }
                        }
                    }
                    ValueView::Array(items, ..) => {
                        for item in items.iter() {
                            if has_num {
                                total_f += item.to_f64();
                            } else if let ValueView::Num(_) = item.view() {
                                total_f = total as f64 + item.to_f64();
                                has_num = true;
                            } else {
                                total += item.to_f64() as i64;
                            }
                        }
                    }
                    ValueView::Seq(items) => {
                        for item in items.iter() {
                            if has_num {
                                total_f += item.to_f64();
                            } else if let ValueView::Num(_) = item.view() {
                                total_f = total as f64 + item.to_f64();
                                has_num = true;
                            } else {
                                total += item.to_f64() as i64;
                            }
                        }
                    }
                    // A finite `LazyList` (e.g. a closure `...` sequence
                    // whose finite endpoint `try_native_function` already
                    // reified via `reify_closure_seq_endpoint`) sums its
                    // cached elements like Array/Seq above. `!is_genuinely_lazy()`
                    // excludes an infinite one (`1..Inf`, `... *`), whose
                    // cache — if populated at all — is only ever a prefix:
                    // summing that would silently answer a truncated total
                    // instead of the `X::Cannot::Lazy` a strict consumer owes
                    // it. An un-reified finite one (no cache yet) falls
                    // through to the generic scalar arm below unchanged —
                    // summing its whole value, not its elements, is wrong
                    // too, but this function has no `&mut Interpreter` to
                    // force it; the caller's pre-pass is what must guarantee
                    // the cache is populated first.
                    ValueView::LazyList(ll)
                        if !ll.is_genuinely_lazy() && ll.cache.lock().unwrap().is_some() =>
                    {
                        let cached = ll.cache.lock().unwrap().clone().unwrap_or_default();
                        for item in &cached {
                            if has_num {
                                total_f += item.to_f64();
                            } else if let ValueView::Num(_) = item.view() {
                                total_f = total as f64 + item.to_f64();
                                has_num = true;
                            } else {
                                total += item.to_f64() as i64;
                            }
                        }
                    }
                    _ => {
                        if has_num {
                            total_f += arg.to_f64();
                        } else {
                            total += arg.to_f64() as i64;
                        }
                    }
                }
            }
            if has_num {
                Some(Ok(Value::num(total_f)))
            } else {
                Some(Ok(Value::int(total)))
            }
        }
        _ => None,
    }
}

/// Flattened operands of `sum(...)` when any of them needs `+` promotion
/// (anything but Int/Num); `None` keeps the Int/Num fast path.
// Cost: O(e), e = total elements across the arguments.
fn sum_generic_items(args: &[Value]) -> Option<Vec<Value>> {
    let plain = |v: &Value| matches!(v.view(), ValueView::Int(_) | ValueView::Num(_));
    let mut exotic = false;
    for arg in args {
        match arg.view() {
            ValueView::Array(items, ..) => exotic |= items.iter().any(|v| !plain(v)),
            ValueView::Seq(items) => exotic |= items.iter().any(|v| !plain(v)),
            ValueView::LazyList(ll)
                if !ll.is_genuinely_lazy() && ll.cache.lock().is_ok_and(|c| c.is_some()) =>
            {
                exotic |= ll
                    .cache
                    .lock()
                    .ok()
                    .into_iter()
                    .flat_map(|c| c.clone().unwrap_or_default())
                    .any(|v| !plain(&v));
            }
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => {}
            _ => exotic |= !plain(arg),
        }
    }
    if !exotic {
        return None;
    }
    let mut out = Vec::new();
    for arg in args {
        match arg.view() {
            ValueView::Array(items, ..) => out.extend(items.iter().cloned()),
            ValueView::Seq(items) => out.extend(items.iter().cloned()),
            ValueView::LazyList(ll)
                if !ll.is_genuinely_lazy() && ll.cache.lock().is_ok_and(|c| c.is_some()) =>
            {
                out.extend(
                    ll.cache
                        .lock()
                        .ok()
                        .into_iter()
                        .flat_map(|c| c.clone().unwrap_or_default()),
                );
            }
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => {
                out.extend(crate::runtime::utils::value_to_list(arg));
            }
            _ => out.push(arg.clone()),
        }
    }
    Some(out)
}
