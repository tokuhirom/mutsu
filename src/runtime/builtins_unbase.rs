use super::*;
use super::dispatch_item_traits::is_item;
use crate::value::ValueView;

impl Interpreter {
    // Cost: O(a * d), a = arguments, d = characters of each argument's string.
    pub(super) fn builtin_unbase(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Err(RuntimeError::new(
                "UNBASE expects a radix and at least one argument",
            ));
        }
        if args.len() < 2 {
            // :N() with no value -> X::Numeric::Confused
            let radix = match args[0].view() {
                ValueView::Int(n) => n,
                _ => 0,
            };
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("base".to_string(), Value::int(radix));
            attrs.insert(
                "message".to_string(),
                Value::str(format!("No value supplied for base-{} conversion", radix)),
            );
            let exception = Value::make_instance(crate::sym!("X::Numeric::Confused"), attrs);
            let mut err =
                RuntimeError::new(format!("No value supplied for base-{} conversion", radix));
            err.exception = Some(Box::new(exception));
            return Err(err);
        }
        let radix = args[0].to_bigint();

        let mut out = Vec::with_capacity(args.len() - 1);
        for arg in args.iter().skip(1) {
            // An allomorph is a Str: `:16(<78>)` reads the IntStr's string
            // ("78"), not its number (Compress::Zlib::Raw's test fixture).
            let text = match arg.view() {
                ValueView::Mixin(inner, mixins)
                    if crate::value::types::allomorph_type_name(inner, mixins).is_some() =>
                {
                    mixins.get("Str").map(Value::to_string_value)
                }
                ValueView::Str(_) => Some(arg.to_string_value()),
                _ => None,
            };
            // :N() requires string arguments; non-string throws X::Numeric::Confused
            let Some(text) = text else {
                if !crate::runtime::types::value_is_defined(arg) {
                    return Err(no_unbase_candidate(arg));
                }
                return Err(no_unbase_string(&radix, arg));
            };
            // A malformed body is a soft `X::Str::Numeric` Failure, not a throw:
            // `:8($s) // 0` and `:8($s).so` must be usable on bad input.
            let parsed = unbase(&text, &radix);
            out.push(parsed);
        }

        if out.len() == 1 {
            Ok(out.remove(0))
        } else {
            Ok(Value::array(out))
        }
    }

    /// The number one item of `:N[list]` stands for.
    // Cost: O(1); O(t) for a text of t bytes; plus an object's own `Numeric`.
    fn radix_list_digit(&mut self, item: Value) -> Result<Value, RuntimeError> {
        if matches!(item.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
            return Ok(item);
        }
        if let ValueView::Package(name) = item.view() {
            return Err(RuntimeError::typed_msg(
                "X::Numeric::Uninitialized",
                format!(
                    "Use of uninitialized value of type {} in numeric context",
                    crate::value::user_facing_type_name(&name.resolve())
                ),
            ));
        }
        if let Some(count) = crate::builtins::sampling::list_count(&item) {
            return Ok(count);
        }
        crate::runtime::utils::check_str_numeric(&item)?;
        let number = self.coerce_infix_operand_numeric(item)?;
        Ok(crate::runtime::coerce_to_numeric(number))
    }

    /// Implement `:N[list]` radix list notation.
    /// First arg is the base (Int), remaining args are digit values or "." for fractional separator.
    // Cost: O(n * m), n = digits, m = limbs of the accumulated big Int.
    pub(super) fn builtin_radix_list(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some((base, items)) = args.split_first() else {
            return Err(RuntimeError::new("RADIX_LIST expects a base"));
        };
        // A list that is the only item is the digits (`:256[@digits]`); beside
        // other items it is one digit, its number of elements.
        let only_list = match items {
            [item] if !is_item(item) => match item.deref_container() {
                list if list.is_range() => Some(crate::runtime::value_to_list(&list)),
                list => list.as_list_items().map(|items| items.to_vec()),
            },
            _ => None,
        };
        let items = only_list.as_deref().unwrap_or(items);
        let mut int_digits: Vec<Value> = Vec::new();
        let mut frac_digits: Vec<Value> = Vec::new();
        let mut saw_dot = false;
        for item in items {
            let item = item.deref_container();
            if item.as_str().is_some_and(|s| s == ".") {
                if saw_dot {
                    return Err(RuntimeError::new("Only one decimal dot allowed"));
                }
                saw_dot = true;
                continue;
            }
            let digit = self.radix_list_digit(item)?;
            if saw_dot {
                frac_digits.push(digit);
            } else {
                int_digits.push(digit);
            }
        }
        if int_digits
            .iter()
            .chain(&frac_digits)
            .any(|digit| !matches!(digit.view(), ValueView::Int(_) | ValueView::BigInt(_)))
        {
            return radix_list_of_any_numbers(base, &int_digits, &frac_digits);
        }
        let base = base.to_bigint();

        if frac_digits.is_empty() {
            // Pure integer: compute sum of digits[i] * base^(n-1-i)
            let mut result = num_bigint::BigInt::from(0_i64);
            for d in &int_digits {
                result = result * &base + d.to_bigint();
            }
            // Try to fit in i64
            if let Ok(n) = i64::try_from(&result) {
                Ok(Value::int(n))
            } else {
                Ok(Value::bigint(result))
            }
        } else {
            // Has fractional part: compute as Rat
            let mut int_value = num_bigint::BigInt::from(0_i64);
            for d in &int_digits {
                int_value = int_value * &base + d.to_bigint();
            }
            let mut frac_value = num_bigint::BigInt::from(0_i64);
            for d in &frac_digits {
                frac_value = frac_value * &base + d.to_bigint();
            }
            let frac_scale = base.pow(frac_digits.len() as u32);
            let numerator = int_value * &frac_scale + frac_value;
            let denominator = frac_scale;
            // A Rat whose reduced denominator does not fit 64 bits is a Num
            // (or a FatRat under `$*RAT-OVERFLOW = FatRat`), as rakudo's
            // division of the digits makes it.
            let prefers_fatrat = self.get_dynamic_var("*RAT-OVERFLOW").is_ok_and(|v| {
                matches!(v.view(), crate::value::ValueView::Package(sym) if sym == crate::symbol::wk::fat_rat())
            });
            let _scope = crate::value::RatOverflowScope::set(prefers_fatrat);
            Ok(crate::value::make_big_rat_arith(numerator, denominator))
        }
    }
}

/// `:2[1, 1.5]`: the number that digits which are not all `Int`s make, with the
/// type the arithmetic gives it.
// Cost: O(n) arithmetic steps, n = digits.
fn radix_list_of_any_numbers(
    base: &Value,
    whole: &[Value],
    fraction: &[Value],
) -> Result<Value, RuntimeError> {
    use crate::builtins::arith::{arith_add, arith_div, arith_mul, arith_pow};
    let read = |digits: &[Value]| {
        let mut digits = digits.iter().cloned();
        let first = digits.next().unwrap_or(Value::int(0));
        digits.try_fold(first, |number, digit| {
            arith_add(arith_mul(number, base.clone()), digit)
        })
    };
    let whole = read(whole)?;
    if fraction.is_empty() {
        return Ok(whole);
    }
    let scale = arith_pow(base.clone(), Value::int(fraction.len() as i64));
    arith_add(whole, arith_div(read(fraction)?, scale)?)
}

/// `:16($text)`: the number `text` spells in `radix`.
///
/// A text that names its own radix (`:8<17>`, or a `0x1f` whose prefix letter is
/// no digit of `radix`) keeps it. Anything else is read as the body of
/// `:16<...>`, and that whole spelling is what an error quotes.
// Cost: as `parse_numeral`, on `text`.
fn unbase(text: &str, radix: &num_bigint::BigInt) -> Value {
    let names_radix = text.starts_with(':')
        || [("0b", 11), ("0d", 11), ("0o", 24), ("0x", 33)]
            .iter()
            .any(|(prefix, highest)| *radix <= num_bigint::BigInt::from(*highest) && text.starts_with(prefix));
    let source = if names_radix {
        std::borrow::Cow::Borrowed(text)
    } else {
        std::borrow::Cow::Owned(format!(":{radix}<{text}>"))
    };
    crate::value::str_numeric::parse_raku_str_to_numeric(&source)
        .unwrap_or_else(|| crate::builtins::methods_0arg::str_numeric_failure(&source))
}

/// The dispatch failure of `:16(Str)`: neither candidate takes a type object.
// Cost: O(1).
fn no_unbase_candidate(value: &Value) -> RuntimeError {
    let message = format!(
        "Cannot resolve caller UNBASE(Int:D, {}:U); none of these signatures matches:\n    \
         (Int:D $base, Any:D $num)\n    (Int:D $base, Str:D $str --> Numeric:D)",
        crate::value::types::what_type_name(value)
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Multi::NoMatch"),
        attrs,
    )));
    err
}

/// The `X::Numeric::Confused` of `:16(12)`: the call reads a string, and a
/// number probably wanted `12.base(16)`.
fn no_unbase_string(radix: &num_bigint::BigInt, value: &Value) -> RuntimeError {
    let shown = crate::value::raku_repr::raku_value(value);
    let type_name = crate::value::type_name::value_type_name(value);
    let mut message = format!(
        "This call only converts base-{radix} strings to numbers; \
         value {shown} is of type {type_name}, so cannot be converted!"
    );
    if matches!(
        value.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Bool(_)
    ) {
        message.push_str(&format!(
            "\n(If you really wanted to convert {shown} to a base-{radix} string, \
             use {shown}.base({radix}) instead.)"
        ));
    }
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("num".to_string(), value.clone());
    attrs.insert("base".to_string(), Value::from_bigint(radix.clone()));
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Numeric::Confused"),
        attrs,
    )));
    err
}
