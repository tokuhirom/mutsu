//! Building a `Str` result as a strand list instead of copying (ADR-0120).
//!
//! `~`, `x` and interpolation used to write out every character of their
//! result. When the result is mostly a string something else still holds --
//! the left operand of `$a ~ $b` with `$a` still live, the source of `x`, an
//! interpolated variable -- MoarVM references it as a strand instead, and so
//! does mutsu now: the result is a [`StrBody::Lazy`] that flattens once, on
//! its first read.
//!
//! A strand join is only ever taken where it cannot change the result: the
//! part on the right of every join starts at an NFC normalization boundary
//! and every part is NFC, so the concatenation is NFC as it stands. Anything
//! else returns `None` and the caller takes its eager path, which
//! renormalizes the join.

use std::sync::Arc;

use unicode_normalization::{IsNormalized, is_nfc_quick};

use crate::value::{STRAND_MIN_BYTES, StrBody, Value, has_nfc_boundary_before};

/// A `Str` part shorter than this is copied into its neighbour rather than
/// referenced as a strand of its own, so interpolating a short variable does
/// not use up the strand budget.
const SHARE_MIN_BYTES: usize = 256;

/// Whether `body` can follow anything under a strand join: it starts at a
/// normalization boundary (or is empty). Every `Str` is already NFC.
fn joins_cleanly(body: &StrBody) -> bool {
    body.first_char().is_none_or(has_nfc_boundary_before)
}

/// `left ~ right` as a strand list, when that is both valid and cheaper than
/// the in-place / copying paths. Gives `left` back when it is not.
///
/// Not taken for a small result (a copy is cheaper than the later flatten),
/// nor when `left` is a flat `Str` held by nothing else: growing that buffer
/// in place is amortized O(n2), and a strand list would have to be flattened
/// again before the next in-place append.
///
/// Cost: O(1) (at most `MAX_STRANDS` strand references copied); O(n) to
/// stringify a non-`Str` operand, n = its chars.
pub(super) fn concat(left: Value, right: &Value) -> Result<Value, Value> {
    let left_str_len = left_str_len(&left);
    let right_str_len = right.is_str_value().then(|| str_len(right));
    // One side has to be a big `Str` for there to be anything to share.
    if left_str_len.unwrap_or(0).max(right_str_len.unwrap_or(0)) < STRAND_MIN_BYTES {
        return Err(left);
    }
    let right_arc = match right.view() {
        crate::value::ValueView::Str(arc) => Arc::clone(&arc),
        _ => match stringified_nfc(right) {
            Some(s) => Arc::new(StrBody::from(s)),
            None => return Err(left),
        },
    };
    if !joins_cleanly(&right_arc) {
        return Err(left);
    }
    let mut left_arc = match left.into_str_arc() {
        Ok(arc) => arc,
        Err(left) => match stringified_nfc(&left) {
            Some(s) => Arc::new(StrBody::from(s)),
            None => return Err(left),
        },
    };
    if right_arc.byte_len() == 0 {
        return Ok(Value::str_arc(left_arc));
    }
    if left_arc.byte_len() == 0 {
        return Ok(Value::str_arc(right_arc));
    }
    let unique_flat = Arc::get_mut(&mut left_arc).is_some_and(|b| !b.is_lazy());
    if unique_flat || left_arc.byte_len() + right_arc.byte_len() < STRAND_MIN_BYTES {
        return Err(Value::str_arc(left_arc));
    }
    match StrBody::concat_strands(&[&left_arc, &right_arc]) {
        Some(body) => Ok(Value::str_arc(Arc::new(body))),
        None => Err(Value::str_arc(left_arc)),
    }
}

/// `src x n` as one repeat strand, when the result is big enough to be worth
/// it and no copy can compose with the one before it. `None` means "build it
/// flat".
///
/// Cost: O(n), n = bytes of `src`, for the NFC checks (O(1) for an ASCII
/// `src` whose payload is already a flat `Str`).
pub(super) fn repeat(src: &Arc<StrBody>, reps: usize) -> Option<Value> {
    let total = src.byte_len().checked_mul(reps)?;
    if total < STRAND_MIN_BYTES || !repeats_as_nfc(src) {
        return None;
    }
    Some(Value::str_arc(Arc::new(StrBody::repeated(src, reps))))
}

/// Whether copies of `src` placed side by side are NFC as they stand: `src`
/// is NFC (every `Str` is) and starts at a normalization boundary, so no copy
/// composes or reorders with the one before it.
pub(super) fn repeats_as_nfc(src: &str) -> bool {
    src.is_ascii()
        || (src.chars().next().is_none_or(has_nfc_boundary_before)
            && is_nfc_quick(src.chars()) == IsNormalized::Yes)
}

/// The concatenation of interpolated parts (`"$a-$b"`), built as strands
/// when it is big, referencing each big `Str` part instead of copying it.
///
/// Small parts and non-`Str` parts accumulate into flat pieces between the
/// shared ones. `finish` falls back to one flat, renormalized buffer whenever
/// a strand result is not valid or not worth it.
#[derive(Default)]
pub(crate) struct Joiner {
    /// Each part, with whether it is known to be NFC already (a `Str`
    /// payload is; a pending piece of stringified text has to be checked).
    parts: Vec<(Arc<StrBody>, bool)>,
    pending: String,
    len: usize,
}

impl Joiner {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    /// The joined string of `pieces` when every one is a plain `Str` or a
    /// plain `Int` (`"key-$i"`, a method kernel's `a ~ b ~ c`), else `None`
    /// with `pieces` untouched. The pending buffer is sized for the whole
    /// result up front, so a short join allocates its text once instead of
    /// growing it piece by piece; when the first piece is a flat `Str` held by
    /// nothing else, the rest are appended to its buffer where it is, as `~`
    /// appends to a unique left operand (and that piece is moved out).
    ///
    /// Cost: O(n), n = bytes of the result.
    pub(crate) fn join_plain_pieces<P: PlainPiece>(pieces: &mut [P]) -> Option<Value> {
        // An i64 is at most 20 characters ("-9223372036854775808").
        const MAX_INT_CHARS: usize = 20;
        let mut cap = 0usize;
        for p in pieces.iter() {
            cap += match p.piece()? {
                Piece::Int(_) => MAX_INT_CHARS,
                Piece::Val(v) => match v.view() {
                    crate::value::ValueView::Str(arc) => arc.byte_len(),
                    _ => return None,
                },
            };
        }
        // A result under `STRAND_MIN_BYTES` (`cap` bounds it) is built flat
        // whatever its pieces are (`finish` copies shared parts back into one
        // buffer then), so write it straight into one buffer: the same text,
        // NFC-checked the same way, without the joiner's bookkeeping.
        if cap < STRAND_MIN_BYTES {
            let (out, reuse) = match pieces.split_first_mut() {
                Some((first, rest)) => match first.take_unique_flat() {
                    Some(mut arc) => {
                        let mut buf = Arc::get_mut(&mut arc).map(StrBody::take_flat)?;
                        buf.reserve(cap.saturating_sub(buf.len()));
                        push_plain(&mut buf, rest);
                        (buf, Some(arc))
                    }
                    None => {
                        // A short ASCII result lives in the body itself: one
                        // allocation (the body) instead of two (body and
                        // buffer), and none to free for the buffer later.
                        if let Some(inline) = inline_plain(pieces) {
                            return Some(Value::str_from_body(StrBody::Inline(inline)));
                        }
                        let mut buf = String::with_capacity(cap);
                        push_plain(&mut buf, pieces);
                        (buf, None)
                    }
                },
                None => (String::new(), None),
            };
            let out = super::build::nfc_string(out);
            return Some(match reuse {
                Some(mut arc) => match Arc::get_mut(&mut arc) {
                    Some(body) => {
                        *body = StrBody::Flat(out);
                        Value::str_arc(arc)
                    }
                    None => Value::str(out),
                },
                None => Value::str(out),
            });
        }
        let mut joiner = Joiner {
            parts: Vec::new(),
            pending: String::with_capacity(cap),
            len: 0,
        };
        for p in pieces.iter() {
            match p.piece() {
                Some(Piece::Int(i)) => joiner.push_int(i),
                Some(Piece::Val(v)) => joiner.push_value(v),
                None => {}
            }
        }
        Some(joiner.finish())
    }

    /// Append text that has no shareable payload.
    ///
    /// Cost: O(n), n = bytes of `s`.
    pub(crate) fn push_str(&mut self, s: &str) {
        self.len += s.len();
        self.pending.push_str(s);
    }

    /// Append an `Int`'s string form — its decimal `Display`, exactly what
    /// `Value::to_string_value` renders for one — straight into the pending
    /// piece, without the intermediate `String` that `push_value` makes.
    ///
    /// Cost: O(d), d = decimal digits of `i`.
    pub(crate) fn push_int(&mut self, i: i64) {
        let text = super::IntDecimal::of(i);
        self.pending.push_str(text.as_str());
        self.len += text.as_str().len();
    }

    /// Append a value's string form: a big `Str` is referenced, anything
    /// else is stringified into the pending piece.
    ///
    /// Cost: O(1) for a `Str` of at least `SHARE_MIN_BYTES` bytes; otherwise
    /// O(n), n = chars of its string form.
    pub(crate) fn push_value(&mut self, v: &Value) {
        if let crate::value::ValueView::Str(arc) = v.view()
            && arc.byte_len() >= SHARE_MIN_BYTES
        {
            self.flush_pending();
            self.len += arc.byte_len();
            self.parts.push((Arc::clone(&arc), true));
            return;
        }
        match v.view() {
            crate::value::ValueView::Str(arc) => self.push_str(arc.as_str()),
            _ => self.push_str(&crate::runtime::utils::coerce_to_str(v)),
        }
    }

    fn flush_pending(&mut self) {
        if !self.pending.is_empty() {
            let piece = std::mem::take(&mut self.pending);
            self.parts.push((Arc::new(StrBody::from(piece)), false));
        }
    }

    /// The joined string, in NFC.
    ///
    /// Cost: O(k) for a strand result, k = parts; otherwise O(n), n = total
    /// bytes (copied, plus an NFC pass when it is not ASCII).
    pub(crate) fn finish(mut self) -> Value {
        if self.parts.is_empty() {
            return super::build::nfc_value(self.pending);
        }
        self.flush_pending();
        if self.len >= STRAND_MIN_BYTES && self.parts_join_cleanly() {
            let refs: Vec<&Arc<StrBody>> = self.parts.iter().map(|(p, _)| p).collect();
            if let Some(body) = StrBody::concat_strands(&refs) {
                return Value::str_arc(Arc::new(body));
            }
        }
        let mut flat = String::with_capacity(self.len);
        for (part, _) in &self.parts {
            flat.push_str(part);
        }
        super::build::nfc_value(flat)
    }

    /// Every part is NFC and every join is at a normalization boundary. The
    /// shared parts are `Str` payloads (NFC already); the pending pieces are
    /// checked here.
    fn parts_join_cleanly(&self) -> bool {
        self.parts.iter().enumerate().all(|(i, (part, known_nfc))| {
            (i == 0 || joins_cleanly(part))
                && (*known_nfc
                    || part.is_ascii()
                    || is_nfc_quick(part.chars()) == IsNormalized::Yes)
        })
    }
}

/// One piece of a plain join, as [`PlainPiece::piece`] sees it.
pub(crate) enum Piece<'a> {
    /// A plain `Int` that fits a machine word.
    Int(i64),
    /// A value: the join takes it only if it is a plain `Str`.
    Val(&'a Value),
}

/// What [`Joiner::join_plain_pieces`] joins: a VM stack `Value`, or a method
/// kernel's own value.
pub(crate) trait PlainPiece {
    /// The piece, or `None` when it is neither an `Int` nor a value.
    fn piece(&self) -> Option<Piece<'_>>;
    /// The payload of a flat `Str` this piece holds the only reference to,
    /// moved out (the piece is left holding something else), or `None` with
    /// the piece unchanged.
    fn take_unique_flat(&mut self) -> Option<Arc<StrBody>>;
}

impl PlainPiece for Value {
    // Cost: O(1).
    fn piece(&self) -> Option<Piece<'_>> {
        Some(match self.as_int() {
            Some(i) => Piece::Int(i),
            None => Piece::Val(self),
        })
    }

    // Cost: O(1).
    fn take_unique_flat(&mut self) -> Option<Arc<StrBody>> {
        if !self.is_str_value() {
            return None;
        }
        match std::mem::replace(self, Value::NIL).into_str_arc() {
            Ok(mut arc) => {
                if matches!(Arc::get_mut(&mut arc), Some(StrBody::Flat(_))) {
                    return Some(arc);
                }
                *self = Value::str_arc(arc);
                None
            }
            Err(v) => {
                *self = v;
                None
            }
        }
    }
}

/// Each piece's text appended to `out`; every piece is known to be a plain
/// `Str` or `Int` (`join_plain_pieces` checked).
// Cost: O(n), n = bytes appended.
fn push_plain<P: PlainPiece>(out: &mut String, pieces: &[P]) {
    for p in pieces {
        match p.piece() {
            Some(Piece::Int(i)) => out.push_str(super::IntDecimal::of(i).as_str()),
            Some(Piece::Val(v)) => {
                if let crate::value::ValueView::Str(arc) = v.view() {
                    out.push_str(arc.as_str());
                }
            }
            None => {}
        }
    }
}

/// The pieces' text as an inline string when it fits one (at most
/// `str_body::INLINE_MAX` bytes) and is all ASCII, else `None`.
/// ASCII text is NFC and composes with nothing across a seam, so the result
/// is the text `nfc_string` would leave as it is.
// Cost: O(n), n = bytes appended (at most 30).
fn inline_plain<P: PlainPiece>(pieces: &[P]) -> Option<crate::value::InlineStr> {
    inline_pieces(pieces.iter().map(PlainPiece::piece))
}

/// `left ~ right` as an inline string, when both are a plain `Str` or `Int`
/// and the result is short ASCII (see [`inline_plain`]); `None` otherwise.
// Cost: O(n), n = bytes of the result (at most 30).
pub(super) fn concat_inline(left: &Value, right: &Value) -> Option<Value> {
    inline_pieces([left.piece(), right.piece()])
        .map(|inline| Value::str_from_body(StrBody::Inline(inline)))
}

/// [`inline_plain`] over the pieces' views; a `None` piece declines.
// Cost: O(n), n = bytes appended (at most 30).
fn inline_pieces<'a>(
    pieces: impl IntoIterator<Item = Option<Piece<'a>>>,
) -> Option<crate::value::InlineStr> {
    crate::value::InlineStr::build_ascii(|buf| {
        let mut len = 0usize;
        for piece in pieces {
            match piece? {
                Piece::Int(i) => {
                    let text = super::IntDecimal::of(i);
                    let end = len.checked_add(text.as_str().len())?;
                    buf.get_mut(len..end)?
                        .copy_from_slice(text.as_str().as_bytes());
                    len = end;
                }
                Piece::Val(v) => {
                    // A tag probe first: `view()` would decode a lazy
                    // `Match` just to refuse it.
                    if !v.is_str_value() {
                        return None;
                    }
                    let crate::value::ValueView::Str(arc) = v.view() else {
                        return None;
                    };
                    let text = arc.as_str();
                    let end = len.checked_add(text.len())?;
                    buf.get_mut(len..end)?.copy_from_slice(text.as_bytes());
                    len = end;
                }
            }
        }
        Some(len)
    })
}

/// Bytes of a `Str` value's payload (without flattening a strand list).
fn str_len(v: &Value) -> usize {
    match v.view() {
        crate::value::ValueView::Str(arc) => arc.byte_len(),
        _ => 0,
    }
}

fn left_str_len(v: &Value) -> Option<usize> {
    v.is_str_value().then(|| str_len(v))
}

/// A non-`Str` operand's string form, when it is NFC (a stringified number
/// or type name always is); `None` sends the caller down the eager path,
/// which normalizes.
fn stringified_nfc(v: &Value) -> Option<String> {
    let s = crate::runtime::utils::coerce_to_str(v);
    (s.is_ascii() || is_nfc_quick(s.chars()) == IsNormalized::Yes).then_some(s)
}
