use super::super::*;

/// The number an allomorph (`<1>`) or a number with a role holds, or the string
/// under a role; any other value unchanged. A
/// sequence steps from it, and only its seeds keep their text.
// Cost: O(1).
pub(in crate::runtime) fn allomorph_number(val: &Value) -> Value {
    match val.view() {
        ValueView::Mixin(inner, _)
            if crate::value::types::is_built_in_number(inner)
                || matches!(inner.view(), ValueView::Str(_)) =>
        {
            inner.as_ref().clone()
        }
        _ => val.clone(),
    }
}

impl Interpreter {
    pub(in crate::runtime) fn seq_value_to_f64(v: &Value) -> Option<f64> {
        match v.view() {
            ValueView::Int(i) => Some(i as f64),
            ValueView::Num(f) => Some(f),
            ValueView::Rat(n, d) => {
                if d != 0 {
                    Some(crate::value::rat_to_f64(n, d))
                } else {
                    None
                }
            }
            ValueView::Bool(b) => Some(if b { 1.0 } else { 0.0 }),
            ValueView::BigInt(_) | ValueView::FatRat(..) | ValueView::BigRat(..) => {
                Some(v.to_f64())
            }
            // A member of a numeric enum counts as its number.
            ValueView::Enum { .. } => Some(v.range_endpoint())
                .filter(Value::is_numeric)
                .and_then(|number| Self::seq_value_to_f64(&number)),
            _ => None,
        }
    }

    /// The gap between two neighbouring seeds. Exact numbers are subtracted
    /// exactly, so seeds beyond a `Num`'s 53 bits keep their step.
    // Cost: O(1) (O(b) for big numbers, b = their size in bits).
    pub(in crate::runtime) fn seq_seed_gap(a: &Value, b: &Value) -> Option<f64> {
        let (fa, fb) = (Self::seq_value_to_f64(a)?, Self::seq_value_to_f64(b)?);
        let exact = |v: &Value| !matches!(v.view(), ValueView::Num(_) | ValueView::Bool(_));
        if exact(a) && exact(b) {
            return Some(crate::builtins::arith::arith_sub(b.clone(), a.clone()).to_f64());
        }
        Some(fb - fa)
    }

    pub(in crate::runtime) fn seq_value_to_rat(v: &Value) -> Option<(i64, i64)> {
        match v.view() {
            ValueView::Int(i) => Some((i, 1)),
            ValueView::Rat(n, d) if d != 0 => Some((n, d)),
            _ => None,
        }
    }

    pub(in crate::runtime) fn seq_geometric_ratio_rat(
        a: &Value,
        b: &Value,
        c: &Value,
    ) -> Option<(i64, i64)> {
        fn normalize(mut n: i128, mut d: i128) -> Option<(i64, i64)> {
            if d == 0 {
                return None;
            }
            if d < 0 {
                n = -n;
                d = -d;
            }
            fn gcd_i128(mut x: i128, mut y: i128) -> i128 {
                x = x.abs();
                y = y.abs();
                while y != 0 {
                    let t = y;
                    y = x % y;
                    x = t;
                }
                x
            }
            let g = gcd_i128(n, d);
            let nn = n / g;
            let dd = d / g;
            if nn < i64::MIN as i128
                || nn > i64::MAX as i128
                || dd < i64::MIN as i128
                || dd > i64::MAX as i128
            {
                return None;
            }
            Some((nn as i64, dd as i64))
        }

        let (an, ad) = Self::seq_value_to_rat(a)?;
        let (bn, bd) = Self::seq_value_to_rat(b)?;
        let (cn, cd) = Self::seq_value_to_rat(c)?;
        if an == 0 || bn == 0 {
            return None;
        }

        // b^2 == a*c in rational space means a,b,c are geometric.
        let left = (bn as i128) * (bn as i128) * (ad as i128) * (cd as i128);
        let right = (an as i128) * (cn as i128) * (bd as i128) * (bd as i128);
        if left != right {
            return None;
        }

        // ratio = b / a.
        let num = (bn as i128) * (ad as i128);
        let den = (bd as i128) * (an as i128);
        normalize(num, den)
    }

    /// Check if a value matches a type name for sequence type endpoints.
    /// Handles the Num->Rat mapping since mutsu uses Num for decimal values.
    pub(crate) fn seq_type_matches(val: &Value, type_name: &str) -> bool {
        let actual = super::super::value_type_name(val);
        if actual == type_name {
            return true;
        }
        // Special case: Num values with non-integer values match "Rat"
        if type_name == "Rat"
            && let ValueView::Num(f) = val.view()
        {
            return f != f.floor(); // non-integer Num matches Rat
        }
        false
    }

    /// The direction a string seed steps in towards a number: downwards where
    /// it sorts after the number, as `cmp` orders the two.
    // Cost: O(n), n = the characters of the two strings.
    pub(in crate::runtime) fn seq_string_step_to_number(seed: &Value, end: &Value) -> f64 {
        let after = match end.view() {
            ValueView::Num(f) if f.is_infinite() => f < 0.0,
            // A type object reads as an empty string; `Whatever` names no end.
            ValueView::Package(name) => name != crate::sym!("Whatever"),
            _ => seed.to_string_value() > end.to_string_value(),
        };
        if after { -1.0 } else { 1.0 }
    }

    pub(crate) fn seq_values_equal(a: &Value, b: &Value) -> bool {
        // Junction endpoint: check if a matches any junction value
        if let ValueView::Junction { values, .. } = b.view() {
            return values.iter().any(|v| Self::seq_values_equal(a, v));
        }
        if let ValueView::Junction { values, .. } = a.view() {
            return values.iter().any(|v| Self::seq_values_equal(v, b));
        }
        match (a.view(), b.view()) {
            (ValueView::Int(x), ValueView::Int(y)) => x == y,
            (
                ValueView::Int(_) | ValueView::BigInt(_),
                ValueView::Int(_) | ValueView::BigInt(_),
            ) => crate::runtime::compare_values(a, b) == 0,
            (
                ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..),
                ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..),
            ) => crate::runtime::compare_values(a, b) == 0,
            (ValueView::Str(x), ValueView::Str(y)) => *x == *y,
            // `True` accepts every term.
            (_, ValueView::Bool(y)) => y,
            (ValueView::Complex(..), ValueView::Complex(..)) => a == b,
            // A real number equals a complex one without an imaginary part.
            (ValueView::Complex(re, im), _) if !matches!(b.view(), ValueView::Str(_)) => {
                im == 0.0 && Self::seq_value_to_f64(b) == Some(re)
            }
            (_, ValueView::Complex(re, im)) if !matches!(a.view(), ValueView::Str(_)) => {
                im == 0.0 && Self::seq_value_to_f64(a) == Some(re)
            }
            (ValueView::Package(x), ValueView::Package(y)) => x == y,
            // A Str endpoint smartmatches like `Str.ACCEPTS`: the generated
            // value's string form compared with `eq` (`0 ... "2"` stops at 2).
            (_, ValueView::Str(y)) => **y == a.to_string_value(),
            // A member of an enum of strings: itself, or its string.
            (
                _,
                ValueView::Enum {
                    value: crate::value::EnumValue::Str(end),
                    ..
                },
            ) => match a.view() {
                ValueView::Str(x) => x.as_str() == end.as_str(),
                _ => a == b,
            },
            // A numeric endpoint compares the number a string term holds.
            (ValueView::Str(x), _) => {
                match (x.trim().parse::<f64>().ok(), Self::seq_value_to_f64(b)) {
                    (Some(x), Some(y)) => x == y,
                    _ => false,
                }
            }
            _ => {
                if let (Some(fa), Some(fb)) = (Self::seq_value_to_f64(a), Self::seq_value_to_f64(b))
                {
                    (fa - fb).abs() < 1e-12
                } else {
                    matches!((a.view(), b.view()), (ValueView::Version { .. }, ValueView::Version { .. }))
                        && a == b
                }
            }
        }
    }

    pub(in crate::runtime) fn digit_string_succ_radix(s: &str, radix: u32) -> String {
        if s.is_empty() || !(2..=10).contains(&radix) {
            return s.to_string();
        }
        let mut chars: Vec<char> = s.chars().collect();
        let mut carry = true;
        for ch in chars.iter_mut().rev() {
            if !carry {
                break;
            }
            if !ch.is_ascii_digit() {
                return Self::string_succ(s);
            }
            let mut digit = (*ch as u8 - b'0') as u32;
            if digit + 1 >= radix {
                digit = 0;
                *ch = (b'0' + digit as u8) as char;
            } else {
                digit += 1;
                *ch = (b'0' + digit as u8) as char;
                carry = false;
            }
        }
        if carry {
            chars.insert(0, '1');
        }
        chars.into_iter().collect()
    }

    pub(in crate::runtime) fn digit_string_pred_radix(
        s: &str,
        radix: u32,
    ) -> Result<String, RuntimeError> {
        if s.is_empty() || !(2..=10).contains(&radix) {
            return crate::value::str_increment::string_pred_checked(s)
                .ok_or_else(|| RuntimeError::new("Decrement out of range"));
        }
        let mut chars: Vec<char> = s.chars().collect();
        let mut borrow = true;
        for ch in chars.iter_mut().rev() {
            if !borrow {
                break;
            }
            if !ch.is_ascii_digit() {
                return crate::value::str_increment::string_pred_checked(s)
                .ok_or_else(|| RuntimeError::new("Decrement out of range"));
            }
            let mut digit = (*ch as u8 - b'0') as u32;
            if digit == 0 {
                digit = radix - 1;
                *ch = (b'0' + digit as u8) as char;
            } else {
                digit -= 1;
                *ch = (b'0' + digit as u8) as char;
                borrow = false;
            }
        }
        if borrow {
            return Err(RuntimeError::new("Decrement out of range"));
        }
        Ok(chars.into_iter().collect())
    }

    // Add step to a sequence value, preserving type where possible
    pub(in crate::runtime) fn seq_add(val: &Value, step: f64) -> Value {
        let val = &allomorph_number(val);
        let whole = step == step.floor() && step.abs() < i64::MAX as f64;
        // What a machine integer cannot hold, or is no plain Int/Rat/Num,
        // is the ordinary addition.
        let general = || {
            crate::builtins::arith::arith_add(val.clone(), Value::int(step as i64))
                .unwrap_or_else(|_| Value::num(step))
        };
        match val.view() {
            ValueView::Int(i) => {
                if whole {
                    i.checked_add(step as i64).map_or_else(general, Value::int)
                } else {
                    Value::num(i as f64 + step)
                }
            }
            ValueView::Num(f) => Value::num(f + step),
            ValueView::Rat(n, d) => {
                if d != 0 && whole {
                    (step as i64)
                        .checked_mul(d)
                        .and_then(|s| n.checked_add(s))
                        .map_or_else(general, |n| make_rat(n, d))
                } else {
                    Value::num(crate::value::rat_to_f64(n, d) + step)
                }
            }
            ValueView::BigInt(_)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
                if whole =>
            {
                general()
            }
            _ => Value::num(Self::seq_value_to_f64(val).unwrap_or(0.0) + step),
        }
    }

    /// The exact rational difference `b - a` of two Int/Rat sequence seeds,
    /// reduced to lowest terms. `None` if either seed is not exactly rational or
    /// the arithmetic overflows `i64`. Used to carry an arithmetic sequence's step
    /// as an exact `Rat` (`0, 1/10 … 1` stays `0.1 0.2 0.3 …`, not the float
    /// `0.30000000000000004`).
    pub(in crate::runtime) fn seq_rat_diff(a: &Value, b: &Value) -> Option<(i64, i64)> {
        let (an, ad) = Self::seq_value_to_rat(a)?;
        let (bn, bd) = Self::seq_value_to_rat(b)?;
        // b - a = (bn*ad - an*bd) / (bd*ad)
        let num = (bn as i128) * (ad as i128) - (an as i128) * (bd as i128);
        let den = (bd as i128) * (ad as i128);
        if den == 0 {
            return None;
        }
        let (mut num, mut den) = (num, den);
        if den < 0 {
            num = -num;
            den = -den;
        }
        let g = {
            let (mut x, mut y) = (num.unsigned_abs(), den.unsigned_abs());
            while y != 0 {
                let t = y;
                y = x % y;
                x = t;
            }
            x.max(1) as i128
        };
        let (n, d) = (num / g, den / g);
        if (i64::MIN as i128..=i64::MAX as i128).contains(&n)
            && (i64::MIN as i128..=i64::MAX as i128).contains(&d)
        {
            Some((n as i64, d as i64))
        } else {
            None
        }
    }

    /// Add a rational step `num/den` to a sequence value, preserving the exact
    /// `Rat`/`Int` type (falling back to `Num` only on overflow). The rational
    /// counterpart of [`Self::seq_add`], used for arithmetic sequences whose step is a
    /// genuine fraction so exactness is not lost to float accumulation.
    pub(in crate::runtime) fn seq_add_rat(val: &Value, num: i64, den: i64) -> Value {
        let val = &allomorph_number(val);
        match val.view() {
            ValueView::Int(i) => {
                // i + num/den = (i*den + num) / den
                if let Some(nn) = i.checked_mul(den).and_then(|x| x.checked_add(num)) {
                    make_rat(nn, den)
                } else {
                    Value::num(i as f64 + num as f64 / den as f64)
                }
            }
            ValueView::Rat(n, d) => {
                // n/d + num/den = (n*den + num*d) / (d*den)
                if let (Some(a), Some(b), Some(dd)) =
                    (n.checked_mul(den), num.checked_mul(d), d.checked_mul(den))
                    && let Some(nn) = a.checked_add(b)
                {
                    make_rat(nn, dd)
                } else {
                    Value::num(crate::value::rat_to_f64(n, d) + num as f64 / den as f64)
                }
            }
            ValueView::Num(f) => Value::num(f + num as f64 / den as f64),
            _ => Value::num(Self::seq_value_to_f64(val).unwrap_or(0.0) + num as f64 / den as f64),
        }
    }

    // Multiply a sequence value by a rational ratio (num/den), preserving Rat type
    pub(crate) fn seq_mul_rat(val: &Value, num: i64, den: i64) -> Value {
        let val = &allomorph_number(val);
        use num_bigint::BigInt;

        match val.view() {
            ValueView::Int(i) => {
                if let Some(product) = i.checked_mul(num) {
                    if den == 1 {
                        Value::int(product)
                    } else {
                        make_rat(product, den)
                    }
                } else {
                    let product = BigInt::from(i) * BigInt::from(num);
                    if den == 1 {
                        Value::from_bigint(product)
                    } else {
                        crate::value::make_big_rat_arith(product, BigInt::from(den))
                    }
                }
            }
            ValueView::BigInt(i) => {
                let product = i.as_ref() * BigInt::from(num);
                if den == 1 {
                    Value::from_bigint(product)
                } else {
                    crate::value::make_big_rat_arith(product, BigInt::from(den))
                }
            }
            ValueView::Num(f) => {
                let result = f * num as f64 / den as f64;
                Value::num(result)
            }
            ValueView::Rat(n, d) => {
                if let (Some(new_num), Some(new_den)) = (n.checked_mul(num), d.checked_mul(den)) {
                    make_rat(new_num, new_den)
                } else {
                    crate::value::make_big_rat_arith(
                        BigInt::from(n) * BigInt::from(num),
                        BigInt::from(d) * BigInt::from(den),
                    )
                }
            }
            ValueView::BigRat(n, d) => {
                crate::value::make_big_rat_arith(n * BigInt::from(num), d * BigInt::from(den))
            }
            _ => Self::seq_mul(val, num as f64 / den as f64),
        }
    }

    // Multiply a sequence value by ratio, preserving type where possible
    pub(in crate::runtime) fn seq_mul(val: &Value, ratio: f64) -> Value {
        let val = &allomorph_number(val);
        match val.view() {
            ValueView::Int(i) => {
                let result = i as f64 * ratio;
                if ratio == ratio.floor() && result.abs() < i64::MAX as f64 {
                    Value::int(result as i64)
                } else {
                    Value::num(result)
                }
            }
            ValueView::Num(f) => Value::num(f * ratio),
            ValueView::Rat(n, d) => {
                if d != 0 && ratio == ratio.floor() && ratio.abs() < i64::MAX as f64 {
                    make_rat(n * ratio as i64, d)
                } else {
                    Value::num(crate::value::rat_to_f64(n, d) * ratio)
                }
            }
            _ => Value::num(Self::seq_value_to_f64(val).unwrap_or(0.0) * ratio),
        }
    }
}
