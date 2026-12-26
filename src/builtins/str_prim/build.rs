//! The string-building primitives: `~` / `nqp::concat`, `x` / `nqp::x` and
//! `.flip` / `nqp::flip`. Each result is renormalized to NFC, because a
//! combining mark at one operand's edge may compose with its neighbour --
//! MoarVM strings are NFG, so `nqp::concat("e", "\x[301]")` is one grapheme.

use unicode_normalization::UnicodeNormalization;

use std::sync::Arc;

use crate::value::{RuntimeError, StrBody, Value};

/// A string built by joining pieces, in NFC.
pub(super) fn nfc_value(s: String) -> Value {
    Value::str(nfc_string(s))
}

/// `s` in NFC (`s` itself when it is ASCII).
// Cost: O(n), n = bytes of `s`.
pub(super) fn nfc_string(s: String) -> String {
    if s.is_ascii() {
        s
    } else {
        crate::ucd::normalize::nfc(s)
    }
}

/// `parts` joined with `sep` (`.join`, the `join` routine, `nqp::join`), in
/// NFC: a combining mark at the start of one piece (or of `sep`) composes with
/// the end of the one before it, as `~` composes across its seam, so
/// `("a", "\x[301]").join eq "\x[e1]"` (#17889).
// Cost: O(t), t = bytes of the result (no second pass for ASCII or for text
// already in NFC, which `is_nfc_quick` answers in the same pass).
pub(crate) fn join<S: AsRef<str>>(parts: &[S], sep: &str) -> String {
    let bytes = parts.iter().map(|p| p.as_ref().len()).sum::<usize>();
    join_by(parts.len(), bytes, sep, |i, out| {
        out.push_str(parts[i].as_ref())
    })
}

/// [`join`] over `Str` and `Int` values, bare or in an element's cell, read
/// in place: no piece is copied into a `String` of its own first. `None` when
/// a part is anything else (the caller stringifies them and calls [`join`]).
// Cost: O(t), t = bytes of the result, as `join`; a part of another kind
// stops it there.
pub(crate) fn join_plain_values(parts: &[Value], sep: &str) -> Option<String> {
    // The bytes of the strings; an `Int` or a cell counts as a short text.
    let mut bytes = 0usize;
    for v in parts {
        bytes += match v.as_str_body() {
            Some(body) => body.byte_len(),
            None if v.as_int().is_some() || v.is_container_ref() => 4,
            None => return None,
        };
    }
    let mut plain = true;
    let joined = join_by(parts.len(), bytes, sep, |i, out| {
        plain = plain && parts[i].with_deref(|part| push_plain(part, out));
    });
    plain.then_some(joined)
}

/// Appends the text of a `Str` or an `Int`; `false` for any other value.
// Cost: O(n), n = bytes of the text.
fn push_plain(value: &Value, out: &mut String) -> bool {
    if let Some(body) = value.as_str_body() {
        out.push_str(body.as_str());
    } else if let Some(n) = value.as_int() {
        out.push_str(super::decimal::IntDecimal::of(n).as_str());
    } else {
        return false;
    }
    true
}

/// The one body of [`join`] and [`join_plain_values`]: `count` pieces of
/// `bytes` bytes in all, each written by `push`, `sep` between them, in NFC.
// Cost: O(t), t = bytes of the result.
fn join_by(
    count: usize,
    bytes: usize,
    sep: &str,
    mut push: impl FnMut(usize, &mut String),
) -> String {
    let mut out = String::with_capacity(bytes + sep.len() * count.saturating_sub(1));
    for i in 0..count {
        if i > 0 {
            out.push_str(sep);
        }
        push(i, &mut out);
    }
    crate::ucd::normalize::nfc(out)
}

/// `left ~ right` (`infix:<~>`, `nqp::concat`), both stringified.
///
/// A plain `Str` on the left appends through the same primitive as the fused
/// `ConcatAssignLocal`: the left buffer is grown in place when this value is
/// its only holder (copied otherwise), and NFC is restored by looking at the
/// suffix and a bounded window around the join rather than by renormalizing
/// the whole result (#9141).
///
/// A result of at least `STRAND_MIN_BYTES` whose left operand is shared (or
/// is itself a strand list) is built as a strand list instead (ADR-0120):
/// neither operand's characters are copied until the result is read.
///
/// Cost: O(n2) amortized when `left` is an unshared flat `Str`; O(1) when the
/// result is built as strands; else O(n1 + n2), n1, n2 = chars of the
/// operands (a small result, or a join that has to be renormalized).
pub(crate) fn concat(left: Value, right: &Value) -> Value {
    // A unique flat `Str` on the left grows in place: the strand join below
    // declines exactly that left, after measuring both operands.
    // Typed peeks rather than `view()`: the operands are almost always a
    // `Str` or an `Int`, which answer from the tag.
    let left = if let Some(suffix) = right.as_str_body() {
        match left
            .str_append_if_unique_flat(&crate::value::StrAppendPlan::for_suffix(suffix.as_str()))
        {
            Ok(joined) => return joined,
            Err(left) => left,
        }
    } else if let Some(n) = right.as_int() {
        let digits = super::decimal::IntDecimal::of(n);
        match left
            .str_append_if_unique_flat(&crate::value::StrAppendPlan::for_suffix(digits.as_str()))
        {
            Ok(joined) => return joined,
            Err(left) => left,
        }
    } else {
        left
    };
    let left = match super::strands::concat(left, right) {
        Ok(joined) => return joined,
        Err(left) => left,
    };
    // A short ASCII result of a shared left: one allocation (the body)
    // instead of a body and a buffer.
    if let Some(joined) = super::strands::concat_inline(&left, right) {
        return joined;
    }
    if left.is_str_value() {
        if let Some(suffix) = right.as_str_body() {
            let plan = crate::value::StrAppendPlan::for_suffix(suffix.as_str());
            return left.str_appended_nfc(&plan);
        }
        // An `Int` suffix (`$name ~ $count`) is written on the stack, not
        // into a heap `String` that is copied once and freed.
        if let Some(n) = right.as_int() {
            let digits = super::decimal::IntDecimal::of(n);
            let plan = crate::value::StrAppendPlan::for_suffix(digits.as_str());
            return left.str_appended_nfc(&plan);
        }
        let suffix = crate::runtime::utils::coerce_to_str(right);
        let plan = crate::value::StrAppendPlan::for_suffix(&suffix);
        return left.str_appended_nfc(&plan);
    }
    let mut s = crate::runtime::utils::coerce_to_str(&left);
    s.push_str(&crate::runtime::utils::coerce_to_str(right));
    nfc_value(s)
}

/// Rakudo's cap on the size of a string, in graphemes.
/// Compared as `u64`: on a 32-bit target it is `usize::MAX`.
const MAX_GRAPHEMES: u64 = 4_294_967_295;

/// `src x n` (`infix:<x>`, its reduction and `nqp::x`). The caller has
/// already clamped or rejected a negative count.
///
/// A result of at least `STRAND_MIN_BYTES` is one repeat strand over `src`'s
/// payload (ADR-0120): nothing is written out until the result is read.
/// Rakudo's grapheme cap is checked up front, so an oversized request dies
/// with a catchable error instead of an allocation failure at first read.
///
/// Cost: O(n), n = chars of `src` (the NFC and size checks); O(n * c), c =
/// repeat count, only for a result that has to be built flat (smaller than
/// `STRAND_MIN_BYTES`, or a copy that composes with the one before it).
pub(crate) fn repeat(src: &Value, n: usize) -> Result<Value, RuntimeError> {
    if n as u64 > MAX_GRAPHEMES {
        return Err(RuntimeError::new(format!(
            "Repeat count ({n}) cannot be greater than max allowed number of graphemes {MAX_GRAPHEMES}"
        )));
    }
    let body: Arc<StrBody> = match src.view() {
        crate::value::ValueView::Str(arc) => Arc::clone(&arc),
        _ => Arc::new(StrBody::from(crate::runtime::utils::coerce_to_str(src))),
    };
    // A grapheme is at least one byte, so only a result over the cap in
    // bytes can be over it in graphemes; count them only then.
    if (body.byte_len() as u64).saturating_mul(n as u64) > MAX_GRAPHEMES {
        let graphemes = super::chars(&Value::str_arc(Arc::clone(&body)));
        if (graphemes as u64).saturating_mul(n as u64) > MAX_GRAPHEMES {
            return Err(RuntimeError::new(format!(
                "Can't repeat string, required number of graphemes ({graphemes} * {n}) greater than max allowed of {MAX_GRAPHEMES}"
            )));
        }
    }
    if let Some(lazy) = super::strands::repeat(&body, n) {
        return Ok(lazy);
    }
    repeat_flat(&body, n)
}

/// `src x n`, written out.
///
/// Cost: O(n * c), n = chars of `src`, c = repeat count (plus an NFC pass
/// over a non-ASCII result whose copies compose).
fn repeat_flat(src: &str, n: usize) -> Result<Value, RuntimeError> {
    let total = src
        .len()
        .checked_mul(n)
        .ok_or_else(|| RuntimeError::new("Cannot repeat string: length overflow"))?;
    // Build by doubling (`extend_from_within` = one memcpy per doubling)
    // instead of `n` per-copy `push_str` calls.
    let mut buf: Vec<u8> = Vec::new();
    buf.try_reserve_exact(total).map_err(|_| {
        RuntimeError::new(format!(
            "Cannot repeat string to {total} bytes: memory allocation failed"
        ))
    })?;
    if total > 0 {
        buf.extend_from_slice(src.as_bytes());
        while buf.len() < total {
            let take = (total - buf.len()).min(buf.len());
            buf.extend_from_within(..take);
        }
    }
    // SAFETY: `buf` is `src.as_bytes()` (valid UTF-8) repeated whole times;
    // a concatenation of valid UTF-8 strings is valid UTF-8.
    let repeated = unsafe { String::from_utf8_unchecked(buf) };
    // NFC is local: when `src` is itself NFC and starts at a normalization
    // boundary, no copy can compose or reorder with the one before it, so
    // the repetition is already NFC (#9141).
    Ok(if super::strands::repeats_as_nfc(src) {
        Value::str(repeated)
    } else {
        nfc_value(repeated)
    })
}

/// `s` with its graphemes in reverse order (`.flip`, `nqp::flip`).
///
/// Cost: O(n), n = chars of `s`.
pub(crate) fn flip(s: &str) -> Value {
    if crate::builtins::grapheme_index::is_flat_ascii(s) {
        return Value::str(s.chars().rev().collect::<String>());
    }
    let units: Vec<&str> = crate::builtins::grapheme_index::Units::from(s, 0)
        .map(|(_, u)| u)
        .collect();
    nfc_value(units.into_iter().rev().collect())
}

/// `s` with EVERY grapheme titlecased (`nqp::tc`; `nqp::tc("ßa")` is `SsA`),
/// through the per-grapheme mapping `.tc` and `.uc` use. `.tc` itself
/// titlecases only the first grapheme.
///
/// Cost: O(n), n = chars of `s` (per-grapheme NFD + case map, then NFC).
pub(crate) fn titlecase_each(s: &str) -> Value {
    use crate::grapheme_break::UnicodeSegmentation;
    let mut out = String::with_capacity(s.len());
    for g in s.graphemes(true) {
        out.push_str(&crate::builtins::unicode::case_convert_grapheme(
            g,
            crate::builtins::unicode::CaseOp::Title,
        ));
    }
    nfc_value(out)
}

/// A Unicode normalization form (`.NFC`/`.NFD`/`.NFKC`/`.NFKD`, and
/// `nqp::strtocodes`'s `NORMALIZE_*` modes 1..4).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Normal {
    Nfc,
    Nfd,
    Nfkc,
    Nfkd,
}

impl Normal {
    /// The form an nqp mode (3) names.
    pub(crate) fn from_nqp_mode(mode: i64) -> Option<Normal> {
        Some(match mode {
            1 => Normal::Nfc,
            2 => Normal::Nfd,
            3 => Normal::Nfkc,
            4 => Normal::Nfkd,
            _ => return None,
        })
    }
}

/// `s` in normalization form `form`. ASCII text is returned borrowed: no
/// ASCII codepoint has a decomposition, a compatibility mapping or a nonzero
/// combining class, and no canonical composition has an all-ASCII source
/// pair, so all four forms map an ASCII string to itself. (ADR-0116 D2.3:
/// the normalizer was 5.2% of a JSON::Fast record, every string of which is
/// ASCII.)
///
/// Cost: O(n), n = bytes of `s` (one ASCII scan; the normalizer only for
/// non-ASCII input).
pub(crate) fn normalize(s: &str, form: Normal) -> std::borrow::Cow<'_, str> {
    if s.is_ascii() {
        return std::borrow::Cow::Borrowed(s);
    }
    std::borrow::Cow::Owned(match form {
        Normal::Nfc => crate::ucd::normalize::nfc_joined(s, ""),
        Normal::Nfd => s.nfd().collect(),
        Normal::Nfkc => s.nfkc().collect(),
        Normal::Nfkd => s.nfkd().collect(),
    })
}
