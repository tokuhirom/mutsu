use super::*;

impl Interpreter {
    /// The operand elements of `val`: its list-context elements
    /// (`utils::value_to_list`), except that a shaped array gives its rows, not
    /// its leaves (`@a[2;2] »+=» 1` keeps the shape), and a `Capture` is one
    /// item.
    // Cost: O(n), n = elements.
    pub(crate) fn value_to_list(val: &Value) -> Vec<Value> {
        match val.view() {
            ValueView::Capture { .. } => vec![val.clone()],
            ValueView::Array(items, kind) if kind.is_shaped() && !kind.is_itemized() => {
                let _read =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, val);
                items.items_with_default(kind).into_owned()
            }
            _ => crate::runtime::utils::value_to_list(val),
        }
    }

    pub(crate) fn compare(
        left: Value,
        right: Value,
        f: fn(i32) -> bool,
    ) -> Result<Value, RuntimeError> {
        if matches!(left.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
            || matches!(right.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
        {
            return Err(crate::runtime::mu_coercion_no_match_error("Real", "Pair"));
        }
        // Version-vs-Version comparison: order by parts, then the `+`/`-` flag.
        if let (
            ValueView::Version {
                parts: ap,
                plus: apl,
                minus: ami,
                ..
            },
            ValueView::Version {
                parts: bp,
                plus: bpl,
                minus: bmi,
                ..
            },
        ) = (left.view(), right.view())
        {
            let ord = super::version_cmp(ap, apl, ami, bp, bpl, bmi) as i32;
            return Ok(Value::truth(f(ord)));
        }
        let (l, r) = super::coerce_numeric(left, right);
        // Complex numbers cannot be ordered: a non-zero imaginary part is a
        // Failure, so `so 2i < 2` is False.
        for operand in [&l, &r] {
            if let ValueView::Complex(re, im) = operand.view()
                && im != 0.0
            {
                return Ok(crate::runtime::complex_real::not_real_failure(
                    re, im, operand,
                ));
            }
        }
        if let (Some(a), Some(b)) = (super::to_big_rat_parts(&l), super::to_big_rat_parts(&r))
            && (matches!(
                l.view(),
                ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
            ) || matches!(
                r.view(),
                ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
            ))
        {
            if let Some(ord) = super::compare_big_rat_parts(a, b) {
                return Ok(Value::truth(f(ord as i32)));
            }
            return Ok(Value::FALSE);
        }
        match (l.view(), r.view()) {
            (ValueView::Int(a), ValueView::Int(b)) => {
                let ord = a.cmp(&b) as i32;
                Ok(Value::truth(f(ord)))
            }
            (ValueView::Num(a), ValueView::Num(b)) => {
                // NaN is unordered: all comparisons except != return False
                if let Some(ord) = a.partial_cmp(&b) {
                    Ok(Value::truth(f(ord as i32)))
                } else {
                    Ok(Value::FALSE)
                }
            }
            (ValueView::Int(a), ValueView::Num(b)) => {
                let a = a as f64;
                if let Some(ord) = a.partial_cmp(&b) {
                    Ok(Value::truth(f(ord as i32)))
                } else {
                    Ok(Value::FALSE)
                }
            }
            (ValueView::Num(a), ValueView::Int(b)) => {
                let b = b as f64;
                if let Some(ord) = a.partial_cmp(&b) {
                    Ok(Value::truth(f(ord as i32)))
                } else {
                    Ok(Value::FALSE)
                }
            }
            // BigInt vs BigInt
            (ValueView::BigInt(a), ValueView::BigInt(b)) => {
                let ord = a.as_ref().cmp(b.as_ref()) as i32;
                Ok(Value::truth(f(ord)))
            }
            // BigInt vs Int (and vice versa) — exact comparison
            (ValueView::BigInt(a), ValueView::Int(b)) => {
                let ord = a.as_ref().cmp(&num_bigint::BigInt::from(b)) as i32;
                Ok(Value::truth(f(ord)))
            }
            (ValueView::Int(a), ValueView::BigInt(b)) => {
                let ord = num_bigint::BigInt::from(a).cmp(b.as_ref()) as i32;
                Ok(Value::truth(f(ord)))
            }
            (_, _) => {
                // Fallback: convert both to f64 for cross-type comparisons (e.g. Num vs Rat)
                let a = super::to_float_value(&l).unwrap_or(0.0);
                let b = super::to_float_value(&r).unwrap_or(0.0);
                if let Some(ord) = a.partial_cmp(&b) {
                    Ok(Value::truth(f(ord as i32)))
                } else {
                    Ok(Value::FALSE)
                }
            }
        }
    }
}
