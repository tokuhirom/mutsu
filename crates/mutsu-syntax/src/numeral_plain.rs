//! The short way for the plain decimal numbers [`crate::numeral`] reads.

use crate::ast::Literal;
use num_bigint::{BigInt, BigUint};
use num_traits::{One, Zero};

/// A plain `-12`, `3.25` or `1.5e-3` in ASCII digits: nearly every text that is
/// a number at all. `None` leaves the text, and what is wrong with it, to
/// [`crate::numeral`]'s reader.
// Cost: O(n) for up to 38 digits or a number with an exponent, else O(n^2),
// n = bytes of `text`.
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
    if end != bytes.len() {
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
    let value = if whole + fraction <= 38 {
        BigUint::from(digits.fold(0u128, |value, digit| value * 10 + u128::from(digit - b'0')))
    } else {
        let digits: Vec<u8> = digits.copied().collect();
        BigUint::parse_bytes(&digits, 10)?
    };
    let (value, denominator) = lowest_decimal_terms(value, fraction);
    let value = BigInt::from(value);
    let value = if negative { -value } else { value };
    Some(match fraction {
        0 => Literal::integer(value),
        _ => Literal::reduced_rat(value, denominator.into()),
    })
}

/// `value / 10**fraction` in lowest terms. The denominator has no prime factor
/// but 2 and 5, so no greatest common divisor is needed.
// Cost: O(n^2), n = `fraction` + digits of `value`; one pass over `value` when
// it does not end in 5 or 0.
fn lowest_decimal_terms(mut value: BigUint, fraction: usize) -> (BigUint, BigUint) {
    /// The highest power of 5 below 2**64.
    const MOST_FIVES: u32 = 27;
    if fraction == 0 || value.is_zero() {
        return (value, BigUint::one());
    }
    let mut fives = 0;
    while fives < fraction {
        let step = MOST_FIVES.min(u32::try_from(fraction - fives).unwrap_or(MOST_FIVES));
        let rest = (&value % 5u64.pow(step))
            .iter_u64_digits()
            .next()
            .unwrap_or(0);
        let mut found = 0;
        while found < step && rest.is_multiple_of(5u64.pow(found + 1)) {
            found += 1;
        }
        if found > 0 {
            value /= 5u64.pow(found);
            fives += found as usize;
        }
        if found < step {
            break;
        }
    }
    let zeros = value.trailing_zeros().unwrap_or(0);
    let twos = usize::try_from(zeros).unwrap_or(fraction).min(fraction);
    value >>= twos;
    let denominator = num_traits::pow(BigUint::from(5u32), fraction - fives) << (fraction - twos);
    (value, denominator)
}

#[cfg(test)]
mod tests {
    use super::plain_decimal;
    use crate::numeral::read_any;
    use num_bigint::BigUint;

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
        let longer = "9".repeat(39);
        let long_table_value = "0.17267316464601142810085377187657082221539595880229";
        let halves = format!("0.5{}", "0".repeat(60));
        let long_zero = format!("-0.{}", "0".repeat(70));
        let fives = format!("{}.{}", 5u128.pow(40), "0".repeat(45));
        let many_fives = format!("0.{:0>90}", BigUint::from(5u32).pow(80));
        let twos = format!("-1.{:0>90}", BigUint::from(2u32).pow(100));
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
            &longer,
            long_table_value,
            &halves,
            &long_zero,
            &fives,
            &many_fives,
            &twos,
        ] {
            assert!(plain(text).is_some(), "{text} is plain");
            assert_eq!(plain(text), read(text), "{text}");
        }
    }

    #[test]
    fn anything_else_is_left_to_the_reader() {
        for text in [
            "", "-", ".", "1.", "1.e3", "e3", "1e", "1e+", "1e3x", "1_000", "0x1f", "1/2", "1+2i",
            "1 2", "--1", "1.2.3", "½", "٣", "Inf", "1e3e3", "1*2**3",
        ] {
            assert_eq!(plain(text), None, "{text}");
        }
    }
}
