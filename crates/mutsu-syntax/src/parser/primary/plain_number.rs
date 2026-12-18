//! Number literals the term parser reads in one pass, before the general
//! literal parsers (#22586).

use crate::ast::Expr;

/// A literal of plain ASCII digits that ends where it stands (`3`, `45`), or
/// one with a plain exponent (`45e0`, `7E-2`): no radix prefix, separator,
/// fraction, suffix or leading zero, so no `String` is built and no other
/// literal form can claim it (#22586). `None` leaves the input to the full
/// literal parsers.
// Cost: O(n), n = length of the literal.
pub(super) fn plain_literal(input: &str) -> Option<(&str, Expr)> {
    fn ends_literal(b: Option<&u8>) -> bool {
        b.is_none_or(|&b| {
            b.is_ascii() && !b.is_ascii_alphanumeric() && !matches!(b, b'_' | b'.' | b'\\')
        })
    }
    let bytes = input.as_bytes();
    let digits = bytes.iter().take_while(|b| b.is_ascii_digit()).count();
    if !(1..=18).contains(&digits) || (digits > 1 && bytes[0] == b'0') {
        return None;
    }
    if ends_literal(bytes.get(digits)) {
        let n = input[..digits].parse::<i64>().ok()?;
        return Some((&input[digits..], Expr::Literal(crate::ast::Literal::int(n))));
    }
    if !matches!(bytes[digits], b'e' | b'E') {
        return None;
    }
    let sign = usize::from(matches!(bytes.get(digits + 1), Some(b'+' | b'-')));
    let exp_start = digits + 1 + sign;
    let exp_digits = bytes[exp_start..]
        .iter()
        .take_while(|b| b.is_ascii_digit())
        .count();
    let end = exp_start + exp_digits;
    if exp_digits == 0 || !ends_literal(bytes.get(end)) {
        return None;
    }
    // The full parser reads the same spelling with `e` in place of `E`.
    let n: f64 = input[..end].parse().ok()?;
    Some((&input[end..], Expr::Literal(crate::ast::Literal::num(n))))
}
