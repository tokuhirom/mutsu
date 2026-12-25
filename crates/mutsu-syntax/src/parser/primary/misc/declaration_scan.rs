//! The lexical scan that finds a declaration in a `{ … }` body, the third thing
//! beside the topic and a placeholder (`topic_scan.rs`) that makes the braces a
//! block and not a hash composer.

use super::topic_scan::{Subscripts, angle_words_end, nested_signature_end, quote_end};

/// Whether a `{ … }` body declares a variable or a constant of its own: with a
/// `my`, `our`, `state`, `constant` or `enum`, or as an anonymous `$` that is
/// incremented or assigned to. Rakudo then reads a block: `{ a => $++ }` is one,
/// and so is `{ a => (my $x = 1) }`. A nested block's declarations are its own.
// Cost: O(n), n = length of the body.
pub(super) fn body_declares(input: &str) -> bool {
    let bytes = input.as_bytes();
    let mut depth = 1u32;
    let mut subscripts = Subscripts::default();
    let mut i = 0;
    while let Some(&byte) = bytes.get(i) {
        match byte {
            b'#' if bytes.get(i + 1) != Some(&b'`') => {
                while bytes.get(i).is_some_and(|c| *c != b'\n') {
                    i += 1;
                }
                continue;
            }
            b'\\' => i += 1,
            b'"' | b'\'' => i = quote_end(bytes, i),
            b'{' if subscripts.open(bytes, i, depth) => {}
            b'}' if subscripts.close(depth) => {}
            b'{' => depth += 1,
            b'}' => {
                depth -= 1;
                if depth == 0 {
                    break;
                }
            }
            b'<' => {
                if let Some(close) = angle_words_end(bytes, i) {
                    i = close;
                }
            }
            b's' | b'-' if depth == 1 => {
                if let Some(end) = nested_signature_end(bytes, i) {
                    i = end;
                    continue;
                }
            }
            b'$' if depth == 1 && is_written_anon_scalar(bytes, i) => return true,
            b'm' | b'o' | b'c' | b'e' if depth == 1 && starts_declaration(bytes, i) => {
                return true;
            }
            _ => {}
        }
        // `state` shares its first letter with a `sub` signature.
        if byte == b's' && depth == 1 && starts_declaration(bytes, i) {
            return true;
        }
        i += 1;
    }
    false
}

/// Whether the `$` at `at` is an anonymous variable that is incremented,
/// decremented or assigned to. Any other lone `$` may be the end-of-string
/// anchor of a regex.
// Cost: O(n), n = length of the whitespace after it.
fn is_written_anon_scalar(bytes: &[u8], at: usize) -> bool {
    let rest = &bytes[at + 1..];
    if rest.starts_with(b"++") || rest.starts_with(b"--") {
        return true;
    }
    if rest
        .first()
        .is_some_and(|c| !matches!(c, b' ' | b'\t' | b'\n' | b')' | b',' | b';' | b'}'))
    {
        return false;
    }
    let before = &bytes[..at];
    if before.ends_with(b"++") || before.ends_with(b"--") {
        return true;
    }
    let rest = rest.trim_ascii_start();
    let assigned = [
        &b"="[..],
        b"+=",
        b"-=",
        b"*=",
        b"~=",
        b"//=",
        b"||=",
        b"&&=",
    ]
    .into_iter()
    .find_map(|op| rest.strip_prefix(op));
    assigned.is_some_and(|after| !after.starts_with(b"=") && !after.starts_with(b">"))
}

/// Whether a declarator starts at `at`: the keyword, whitespace, and what it
/// declares, as opposed to a key (`my => 1`), a method (`.state`) or a part of
/// a longer name.
// Cost: O(n), n = length of the whitespace after it.
fn starts_declaration(bytes: &[u8], at: usize) -> bool {
    let is_name = |c: u8| c.is_ascii_alphanumeric() || !c.is_ascii() || matches!(c, b'_' | b'-');
    if at > 0 && (is_name(bytes[at - 1]) || b"$@%&:.!*?^<".contains(&bytes[at - 1])) {
        return false;
    }
    let keywords = [&b"my"[..], b"our", b"state", b"constant", b"enum"];
    let Some(rest) = keywords
        .into_iter()
        .find_map(|word| bytes[at..].strip_prefix(word))
    else {
        return false;
    };
    rest.first().is_some_and(u8::is_ascii_whitespace)
        && rest
            .trim_ascii_start()
            .first()
            .is_some_and(|&c| is_name(c) || b"$@%&(\\<".contains(&c))
}
