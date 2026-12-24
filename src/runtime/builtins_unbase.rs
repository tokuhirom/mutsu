use super::*;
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

    /// Implement `:N[list]` radix list notation.
    /// First arg is the base (Int), remaining args are digit values or "." for fractional separator.
    // Cost: O(n * m), n = digits, m = limbs of the accumulated big Int.
    pub(super) fn builtin_radix_list(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new(
                "RADIX_LIST expects a base and at least one element",
            ));
        }
        let base = args[0].to_bigint();
        if base < num_bigint::BigInt::from(2_i64) {
            return Err(RuntimeError::new("RADIX_LIST base must be an integer >= 2"));
        }

        // Split items into integer part and fractional part at the "." separator
        let items = &args[1..];
        let mut int_digits: Vec<i64> = Vec::new();
        let mut frac_digits: Vec<i64> = Vec::new();
        let mut saw_dot = false;

        // The bracket body is an ordinary list constructor, so an embedded
        // iterable flattens: `:256[@digits]` / `:256[$buf.values]` use the
        // ELEMENTS as digits (raku: `:256[1,2,3]` == `:256[@a]` for @a=1,2,3).
        let mut flat: Vec<Value> = Vec::new();
        for item in items {
            if let Some(sub) = item.as_list_items() {
                flat.extend(sub.iter().cloned());
            } else {
                flat.push(item.clone());
            }
        }
        for item in &flat {
            let s = item.to_string_value();
            if s == "." {
                saw_dot = true;
                continue;
            }
            let digit = item.to_f64() as i64;
            if saw_dot {
                frac_digits.push(digit);
            } else {
                int_digits.push(digit);
            }
        }

        if !saw_dot {
            // Pure integer: compute sum of digits[i] * base^(n-1-i)
            let mut result = num_bigint::BigInt::from(0_i64);
            for d in &int_digits {
                result = result * &base + num_bigint::BigInt::from(*d);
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
                int_value = int_value * &base + num_bigint::BigInt::from(*d);
            }
            let mut frac_value = num_bigint::BigInt::from(0_i64);
            for d in &frac_digits {
                frac_value = frac_value * &base + num_bigint::BigInt::from(*d);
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

/// `:16($text)`: the number `text` spells in `radix`.
///
/// A text that names its own radix (`:8<17>`, or a `0x1f` whose prefix letter is
/// no digit of `radix`) keeps it. Anything else is read as the body of
/// `:16<...>`, and that whole spelling is what an error quotes.
// Cost: as `parse_numeral`, on `text`.
fn unbase(text: &str, radix: &num_bigint::BigInt) -> Value {
    let names_radix = text.starts_with(':')
        || [("0b", 10), ("0d", 10), ("0o", 24), ("0x", 33)]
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
