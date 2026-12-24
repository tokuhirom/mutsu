//! `Str` numification on runtime values, and the text of its errors. The reader
//! itself is `mutsu_syntax::numeral`, which the parser uses too.

use crate::value::{Value, ValueView};
use mutsu_syntax::numeral::parse_numeral;
pub use mutsu_syntax::numeral::{build_source_indicator, escape_for_source_indicator};

/// The number `input` stands for (`Str.Numeric`), `None` when it is no number.
// Cost: O(n) for a number of up to 18 digits, else O(n^2) in its digits.
pub fn parse_raku_str_to_numeric(input: &str) -> Option<Value> {
    parse_numeral(input).ok().map(Value::from)
}

/// Where and why `s` is not a number, as an `X::Str::Numeric` reports it: the
/// characters before the place, and the reason. `None` when it is a number.
// Cost: as `parse_raku_str_to_numeric`.
pub fn str_numeric_failure(s: &str) -> Option<(usize, String)> {
    let error = parse_numeral(s).err()?;
    Some((error.pos, error.reason.into_owned()))
}

// Cost: O(1) for a string that does not end in `i`, else O(n) as
// `parse_raku_str_to_numeric`, n = length of `input`.
/// The real and imaginary parts of `input` when it numifies to a `Complex`
/// (`"1+2i"`), `None` for any other string.
///
/// Rakudo's `Str.Int`, `.Num`, `.Rat`, ... are `self.Numeric.METHOD`, so a
/// string that numifies to a `Complex` is coerced as the `Complex` it is: its
/// imaginary part is tested against `$*TOLERANCE` (a dynamic variable, so
/// `Interpreter::dispatch_complex_to_real` does it). The builtin `Str` arms ask
/// this and decline such a string rather than truncating its real part.
pub fn str_numifies_to_complex(input: &str) -> Option<(f64, f64)> {
    // Every Complex spelling ends in `i` (or `\i`).
    if !input.trim_end().ends_with('i') {
        return None;
    }
    match parse_raku_str_to_numeric(input)?.view() {
        ValueView::Complex(re, im) => Some((re, im)),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check(input: &str, expected_type: &str, expected_f64: f64) {
        let result = parse_raku_str_to_numeric(input);
        assert!(result.is_some(), "Failed to parse '{}'", input);
        let val = result.unwrap();
        let type_name = match val.view() {
            ValueView::Int(_) | ValueView::BigInt(_) => "(Int)",
            ValueView::Num(_) => "(Num)",
            ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _) => "(Rat)",
            ValueView::Complex(_, _) => "(Complex)",
            _ => panic!("Unexpected type for '{}': {:?}", input, val),
        };
        assert_eq!(type_name, expected_type, "Type mismatch for '{}'", input);
        let actual_f64 = match val.view() {
            ValueView::Int(i) => i as f64,
            ValueView::BigInt(n) => {
                use num_traits::ToPrimitive;
                n.to_f64().unwrap()
            }
            ValueView::Num(f) => f,
            ValueView::Rat(n, d) => crate::value::rat_to_f64(n, d),
            _ => 0.0,
        };
        assert!(
            (actual_f64 - expected_f64).abs() < 1e-10 || actual_f64 == expected_f64,
            "Value mismatch for '{}': got {} expected {}",
            input,
            actual_f64,
            expected_f64
        );
    }

    fn f(input: &str) {
        let result = parse_raku_str_to_numeric(input);
        assert!(
            result.is_none(),
            "Expected '{}' to fail, got {:?}",
            input,
            result
        );
    }

    #[test]
    fn test_basic_int() {
        check("123", "(Int)", 123.0);
        check(" 123", "(Int)", 123.0);
        check("+123", "(Int)", 123.0);
        check("-123", "(Int)", -123.0);
        check("0000123", "(Int)", 123.0);
        check("1_2_3", "(Int)", 123.0);
    }

    #[test]
    fn test_invalid_int() {
        f("a+123");
        f("123foo");
        f("123+");
        f("1__2");
        f("123_");
        f("123 and stuff");
    }

    #[test]
    fn test_radix() {
        check("0b111", "(Int)", 7.0);
        check("0b1_1_1", "(Int)", 7.0);
        check("+0b111", "(Int)", 7.0);
        check("-0b111", "(Int)", -7.0);
        check("0b_1", "(Int)", 1.0);
        f("0b112");
        f("0b");
        check("0o77", "(Int)", 63.0);
        check("+0o77", "(Int)", 63.0);
        check("-0o77", "(Int)", -63.0);
        f("0o8");
        check("0d123", "(Int)", 123.0);
        check("-0d123", "(Int)", -123.0);
        f("0da");
        check("0x123", "(Int)", 291.0);
        check("-0x123", "(Int)", -291.0);
        check("0xa0", "(Int)", 160.0);
        check("-0xA0", "(Int)", -160.0);
        f("0xag");
        f("0xaf-");
    }

    #[test]
    fn test_generic_radix() {
        check(":10<42>", "(Int)", 42.0);
        check("-:10<42>", "(Int)", -42.0);
        check("-:1_0<4_2>", "(Int)", -42.0);
        check(":36<aZ>", "(Int)", 395.0);
        check(":2<11>", "(Int)", 3.0);
        f(":2<2>");
        f(":37<8>");
        f(":10<8_>");
        f(":10<_8>");
        f(":18<>");
        f(":10<8");
    }

    #[test]
    fn test_rat() {
        f("123.");
        check("123.0", "(Rat)", 123.0);
        check("-123.0", "(Rat)", -123.0);
        check("+123.0", "(Rat)", 123.0);
        check("+1_2_3.0_0", "(Rat)", 123.0);
        check("3/2", "(Rat)", 1.5);
        check("+3/2", "(Rat)", 1.5);
        check("-3/2", "(Rat)", -1.5);
    }

    #[test]
    fn test_scientific() {
        check("123e0", "(Num)", 123.0);
        check("-123e0", "(Num)", -123.0);
        check("+123e0", "(Num)", 123.0);
        check("+123.0e0", "(Num)", 123.0);
        check("+123.0_1e2", "(Num)", 12301.0);
        check("+123.0_1e0_2", "(Num)", 12301.0);
        check("123e-0", "(Num)", 123.0);
        check("-123e+0", "(Num)", -123.0);
        check("123E0", "(Num)", 123.0);
        check("1_2_3E0_0", "(Num)", 123.0);
        check("-123E0", "(Num)", -123.0);
        check("+123E0", "(Num)", 123.0);
        check("123E-0", "(Num)", 123.0);
        check("-123E+0_1", "(Num)", -1230.0);
        check("1230E-1", "(Num)", 123.0);
        check("-12E+1", "(Num)", -120.0);
        f("120e");
        f("120e2_");
    }

    #[test]
    fn test_unicode_minus() {
        check("\u{2212}42", "(Int)", -42.0);
        check("\u{2212}42.72", "(Rat)", -42.72);
        check("\u{2212}42e0", "(Num)", -42.0);
        check("42e\u{2212}10", "(Num)", 42e-10);
        check("\u{2212}42e\u{2212}10", "(Num)", -42e-10);
    }

    #[test]
    fn test_complex() {
        check("1+2i", "(Complex)", 0.0); // type check only
        f("3+3i+4i");
        f("3+3+4i");
        f("3+Infi"); // missing backslash
        f("Infi");
        f("NaNi");
        // A lone i has no coefficient (#9731).
        f("i");
        f("-i");
        f("3+i");
        f("\\i");
        f("0--1i"); // doubled imaginary sign
        f("0+-Inf\\i");
        check("NaN+0i", "(Complex)", 0.0);
        check("3+Inf\\i", "(Complex)", 0.0);
    }

    #[test]
    fn test_empty() {
        check("", "(Int)", 0.0);
        check(" ", "(Int)", 0.0);
        check("   ", "(Int)", 0.0);
    }
}
