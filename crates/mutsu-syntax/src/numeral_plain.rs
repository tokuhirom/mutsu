//! The short way for the plain decimal numbers [`crate::numeral`] reads.

use crate::ast::Literal;
use num_bigint::BigInt;

/// A plain `-12`, `3.25` or `1.5e-3` in ASCII digits: nearly every text that is
/// a number at all. `None` leaves the text, and what is wrong with it, to
/// [`crate::numeral`]'s reader; a number without an exponent may have 38 digits.
// Cost: O(n), n = bytes of `text`.
pub(crate) fn plain_decimal(text: &str) -> Option<Literal> {
    let (negative, body) = match text.as_bytes().first()? {
        b'-' => (true, &text[1..]),
        b'+' => (false, &text[1..]),
        _ => (false, text),
    };
    let bytes = body.as_bytes();
    let digits_from = |at: usize| {
        bytes[at..]
            .iter()
            .take_while(|b| b.is_ascii_digit())
            .count()
    };
    let whole = digits_from(0);
    let (mut end, mut fraction) = (whole, 0);
    if bytes.get(end) == Some(&b'.') {
        fraction = digits_from(end + 1);
        if fraction == 0 {
            return None;
        }
        end += 1 + fraction;
    }
    if whole + fraction == 0 {
        return None;
    }
    if let Some(b'e' | b'E') = bytes.get(end) {
        let sign = usize::from(matches!(bytes.get(end + 1), Some(b'+' | b'-')));
        let exponent = digits_from(end + 1 + sign);
        if exponent == 0 || end + 1 + sign + exponent != bytes.len() {
            return None;
        }
        let value: f64 = body.parse().ok()?;
        return Some(Literal::num(if negative { -value } else { value }));
    }
    if end != bytes.len() || whole + fraction > 38 {
        return None;
    }
    let digits = bytes.iter().filter(|byte| **byte != b'.');
    if whole + fraction <= 18 {
        let value = digits.fold(0i64, |value, digit| value * 10 + i64::from(digit - b'0'));
        let value = if negative { -value } else { value };
        return Some(match fraction {
            0 => Literal::int(value),
            _ => Literal::rat(value, 10i64.pow(fraction as u32)),
        });
    }
    let value = digits.fold(0i128, |value, digit| value * 10 + i128::from(digit - b'0'));
    let value = BigInt::from(if negative { -value } else { value });
    Some(match fraction {
        0 => Literal::integer(value),
        _ => Literal::big_rat(value, BigInt::from(10i128.pow(fraction as u32))),
    })
}

#[cfg(test)]
mod tests {
    use super::plain_decimal;
    use crate::numeral::read_any;

    /// What the reader makes of `text`, sign of zero included.
    fn read(text: &str) -> Option<String> {
        read_any(text, 0).ok().map(|number| format!("{number:?}"))
    }

    fn plain(text: &str) -> Option<String> {
        plain_decimal(text).map(|number| format!("{number:?}"))
    }

    #[test]
    fn a_plain_number_is_what_the_reader_makes_of_it() {
        let nines = "9".repeat(38);
        let long_fraction = format!("0.{}", "123456789".repeat(4));
        for text in [
            "0",
            "-0",
            "+7",
            "007",
            "3.25",
            "-3.25",
            ".5",
            "-.5",
            "0.0",
            "-0.0",
            "1e5",
            "1E+5",
            "-1.5e-3",
            ".5e3",
            "-0e0",
            "3.976371176641209e1",
            "1e400",
            "1e-400",
            "1.0e99999999999",
            "999999999999999999",
            "9999999999999999999",
            "9223372036854775808",
            "-9223372036854775808",
            "6.2193807978264681234",
            "123456789.1234567890123456789",
            &nines,
            &long_fraction,
        ] {
            assert!(plain(text).is_some(), "{text} is plain");
            assert_eq!(plain(text), read(text), "{text}");
        }
    }

    #[test]
    fn anything_else_is_left_to_the_reader() {
        let many = "9".repeat(39);
        for text in [
            "", "-", ".", "1.", "1.e3", "e3", "1e", "1e+", "1e3x", "1_000", "0x1f", "1/2", "1+2i",
            "1 2", "--1", "1.2.3", "½", "٣", "Inf", "1e3e3", "1*2**3", &many,
        ] {
            assert_eq!(plain(text), None, "{text}");
        }
    }
}
