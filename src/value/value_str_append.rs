//! In-place `Str` append: the primitive behind `OpCode::ConcatAssignLocal`.
//!
//! `$s ~= 'x'` used to cost O(len($s)) per append — two full copies
//! (`coerce_to_str` then `format!`), plus an `is_ascii()` scan of the whole
//! accumulated result — which made building an n-character string O(n²)
//! (#8695). Reusing the buffer makes the same accumulation linear, but only
//! when the buffer really is this value's alone, which is what this file's
//! uniqueness check decides.

use super::value_str_append_nfc::{StrAppendPlan, append_nfc};
use super::{Value, ValueRepr};
use std::sync::Arc;

/// Smallest buffer a shared-left join copies into: glibc's smallest chunk
/// holds 24 bytes, so a smaller request buys nothing.
const MIN_COPY_CAPACITY: usize = 32;

impl Value {
    /// The `Str` payload, moved out (no refcount traffic), or `self` back when
    /// this is not a `Str`.
    ///
    /// Cost: O(1).
    pub(crate) fn into_str_arc(self) -> Result<Arc<super::StrBody>, Value> {
        if self.is_str_value() {
            match self.into_repr() {
                ValueRepr::Str(arc) => Ok(arc),
                other => Err(Value::from_repr(other)),
            }
        } else {
            Err(self)
        }
    }

    /// Append `plan`'s suffix in place when this value is a `Str` whose flat
    /// buffer it holds alone; `self` back unchanged otherwise. The fast arm
    /// of `str_prim::concat`, tried before the strand join, which declines a
    /// unique flat left anyway (ADR-0120).
    ///
    /// Cost: O(n2) amortized, n2 = bytes appended; O(1) to decline.
    pub(crate) fn str_append_if_unique_flat(
        self,
        plan: &StrAppendPlan<'_>,
    ) -> Result<Value, Value> {
        let mut arc = self.into_str_arc()?;
        match Arc::get_mut(&mut arc) {
            Some(super::StrBody::Flat(buf)) => {
                append_nfc(buf, plan);
                Ok(Value::Str(arc))
            }
            _ => Err(Value::Str(arc)),
        }
    }

    /// This value's string, moved out of the payload when this value holds
    /// its only reference, copied otherwise; a non-`Str` is stringified.
    /// What lets a state machine keep a growing text queue in an attribute
    /// without copying it on every step (the streaming decoder's queues).
    ///
    /// Cost: O(1) for a unique flat `Str`, O(n) otherwise, n = bytes.
    pub(crate) fn into_owned_string(self) -> String {
        match self.into_str_arc() {
            Ok(mut arc) => match Arc::get_mut(&mut arc) {
                Some(owned) => owned.take_flat(),
                None => {
                    let mut copied = String::with_capacity(arc.len());
                    copied.push_str(&arc);
                    copied
                }
            },
            Err(other) => other.to_string_value(),
        }
    }

    /// Append `plan`'s suffix to this `Str` where it stands, when this value
    /// holds the only reference to its buffer: `true` when appended, `false`
    /// with `self` untouched (not a `Str`, or a shared buffer — the caller
    /// then takes the copying path of [`Self::str_appended_nfc`]).
    ///
    /// The same append as `str_appended_nfc`'s unique arm, without moving the
    /// value out of its slot and re-encoding it afterwards: the buffer's
    /// allocation, and so the word pointing at it, does not change.
    // Cost: amortized O(m), m = bytes of the suffix (a strand list is
    // flattened first, once: O(n), n = bytes already held).
    pub(crate) fn try_append_str_nfc_in_place(&mut self, plan: &StrAppendPlan<'_>) -> bool {
        let Some(body) = self.0.str_body_mut() else {
            return false;
        };
        match body {
            super::StrBody::Flat(buf) => append_nfc(buf, plan),
            // As in `str_appended_nfc`: a unique strand list is flattened
            // first (ADR-0120 §2.6), and the appends after it are in place.
            // A slice is copied out the same way: its base is shared.
            super::StrBody::Lazy(_) | super::StrBody::Slice(_) => {
                let mut buf = body.take_flat();
                append_nfc(&mut buf, plan);
                *body = super::StrBody::Flat(buf);
            }
        }
        true
    }

    /// Push `text` onto this `Str` where it stands, when this value holds the
    /// only reference to a flat buffer exactly `len` bytes long: `true` when
    /// appended, `false` with `self` untouched otherwise (the caller then
    /// takes [`Self::try_append_str_nfc_in_place`] or the copying path).
    ///
    /// The caller guarantees `text` is a [`StrAppendPlan::Direct`] suffix
    /// whose join cannot compose (a loop kernel's admitted literal,
    /// ADR-19681), so this is `append_nfc`'s `Direct` arm reached with one
    /// payload probe instead of a `view` plus a body probe.
    // Cost: amortized O(m), m = bytes of `text`; O(1) to decline.
    #[cfg(feature = "jit")]
    #[inline(always)]
    pub(crate) fn try_push_direct_in_place_at(&mut self, len: usize, text: &str) -> bool {
        match self.0.str_body_mut() {
            Some(super::StrBody::Flat(buf)) if buf.len() == len => {
                super::value_str_append_nfc::append_direct(buf, text);
                true
            }
            _ => false,
        }
    }

    /// [`Self::try_push_direct_in_place_at`] that also reports the body's
    /// address when it appended, which is what a caller keys a uniqueness
    /// proof by (ADR-19681 D6): `Some(addr)` appended, `None` untouched.
    // Cost: as try_push_direct_in_place_at.
    #[cfg(feature = "jit")]
    #[inline(always)]
    pub(crate) fn try_push_direct_proving(&mut self, len: usize, text: &str) -> Option<usize> {
        let addr = self.0.str_body_addr()?;
        self.try_push_direct_in_place_at(len, text).then_some(addr)
    }

    /// Push `text` onto a `Str` whose body at `addr` is already proven to be
    /// held by this value alone, without asking the reference counts again:
    /// `true` when appended, `false` with `self` untouched when this value no
    /// longer has its body at `addr`, or the body is not a flat buffer `len`
    /// bytes long.
    ///
    /// # Safety
    /// When this value's body is at `addr`, its `Arc` has no other strong and
    /// no weak reference (see `NanBox::str_body_mut_proven`).
    // Cost: amortized O(m), m = bytes of `text`.
    #[cfg(feature = "jit")]
    #[inline(always)]
    pub(crate) unsafe fn push_direct_proven(
        &mut self,
        addr: usize,
        len: usize,
        text: &str,
    ) -> bool {
        if self.0.str_body_addr() != Some(addr) {
            return false;
        }
        // SAFETY: the body is at `addr`, which the caller's contract covers.
        match unsafe { self.0.str_body_mut_proven(addr) } {
            super::StrBody::Flat(buf) if buf.len() == len => {
                super::value_str_append_nfc::append_direct(buf, text);
                true
            }
            _ => false,
        }
    }

    /// Cut this `Str` back to its first `len` bytes, undoing appends made
    /// since it was `len` bytes long: in place when this value holds the
    /// buffer alone, by copying the prefix otherwise. `false` with `self`
    /// untouched when it is not a `Str`, or `len` is past its end or not on a
    /// char boundary.
    ///
    /// Only an undo of [`StrAppendPlan::Direct`] appends restores the string
    /// exactly: those leave every byte before the join as it was, so the
    /// prefix is the earlier string itself (NFC included). A loop kernel that
    /// bails mid-iteration rolls its appends back with this (ADR-19681).
    // Cost: O(1) when unique and flat; O(len) otherwise.
    #[cfg(feature = "jit")]
    pub(crate) fn truncate_str_to(&mut self, len: usize) -> bool {
        let current = match self.view() {
            super::ValueView::Str(s) => {
                let text: &str = &s;
                if len > text.len() || !text.is_char_boundary(len) {
                    return false;
                }
                text.len()
            }
            _ => return false,
        };
        if len == current {
            return true;
        }
        if let Some(super::StrBody::Flat(buf)) = self.0.str_body_mut() {
            buf.truncate(len);
            return true;
        }
        let prefix = match self.view() {
            super::ValueView::Str(s) => s[..len].to_string(),
            _ => return false,
        };
        *self = Value::str(prefix);
        true
    }

    /// `self ~ suffix` for a `Str`, growing `self`'s existing buffer when this
    /// `Value` is its only holder.
    ///
    /// Takes `self` **by value** on purpose: the caller must have *moved* the
    /// value out of wherever it was stored (its local slot), because a value
    /// still sitting in a slot is held twice and would copy every time. A
    /// genuinely shared buffer — `my $b = $a` aliasing it, or an env mirror of
    /// the slot — is detected by [`Arc::get_mut`] and copied instead, which is
    /// what keeps Raku's value semantics: appending to `$a` must never be
    /// visible through `$b`.
    ///
    /// **Normalizes in bounded time, not by rescanning the buffer.** The
    /// result has to stay NFC, but `Interpreter::concat_values` restores that
    /// by running NFC over the whole concatenation, which is O(len) per append
    /// and puts the quadratic cost straight back (#8725). `plan` — built by
    /// [`StrAppendPlan::for_suffix`] from the suffix alone — says whether the
    /// join can compose at all; when it cannot (every ASCII suffix, and any
    /// suffix starting at a normalization boundary) nothing but the suffix is
    /// looked at, and when it can, only a bounded window around the join is
    /// redone. `self` is assumed already NFC, which every path that produces a
    /// `Str` guarantees.
    pub(crate) fn str_appended_nfc(self, plan: &StrAppendPlan<'_>) -> Value {
        let ValueRepr::Str(mut arc) = self.into_repr() else {
            // The caller checks the tag before moving the value out; reaching
            // here would mean it stopped doing so.
            debug_assert!(false, "str_appended_nfc on a non-Str value");
            let mut seeded = String::new();
            append_nfc(&mut seeded, plan);
            return Value::str(seeded);
        };
        match Arc::get_mut(&mut arc) {
            // Unique and flat: append to the buffer where it is.
            Some(super::StrBody::Flat(buf)) => {
                append_nfc(buf, plan);
                Value::Str(arc)
            }
            // Unique: grow the existing allocation in place. `String::push_str`
            // reallocates geometrically, so a whole accumulation is linear —
            // that amortization IS the fix, not the saved copy alone.
            // A unique strand list is flattened first (ADR-0120 §2.6): the
            // one O(n) copy is paid once, and the appends after it are
            // in place again.
            Some(owned) => {
                let mut buf = owned.take_flat();
                append_nfc(&mut buf, plan);
                *owned = super::StrBody::Flat(buf);
                Value::Str(arc)
            }
            // Shared: Raku value semantics require a fresh buffer. Sized with
            // the suffix in mind, which still beats `format!`'s growth-from-
            // empty, and rounded up to a power of two (at least
            // `MIN_COPY_CAPACITY`): the copy is unique, so the joins after it
            // (`$.name ~ " has " ~ $.legs ~ " legs"`) append in place, and the
            // headroom spares them a reallocation each.
            None => {
                let need = arc.len() + plan.suffix_len_hint();
                let mut copied =
                    String::with_capacity(need.next_power_of_two().max(MIN_COPY_CAPACITY));
                copied.push_str(&arc);
                append_nfc(&mut copied, plan);
                Value::str(copied)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn appended(v: Value, suffix: &str) -> Value {
        v.str_appended_nfc(&StrAppendPlan::for_suffix(suffix))
    }

    #[test]
    fn appends_in_place_when_unique() {
        let v = Value::str("ab".to_string());
        assert_eq!(appended(v, "cd").to_string_value(), "abcd");
    }

    #[test]
    fn copies_when_shared_so_the_alias_is_untouched() {
        let original = Value::str("ab".to_string());
        let alias = original.clone();
        assert_eq!(appended(original, "cd").to_string_value(), "abcd");
        // The alias still holds the pre-append text: the shared buffer was
        // copied rather than grown.
        assert_eq!(alias.to_string_value(), "ab");
    }

    #[test]
    fn appends_where_it_stands_when_unique() {
        let mut v = Value::str("ab".to_string());
        assert!(v.try_append_str_nfc_in_place(&StrAppendPlan::for_suffix("cd")));
        assert_eq!(v.to_string_value(), "abcd");
        // A composing suffix still normalizes across the join.
        let mut e = Value::str("e".to_string());
        assert!(e.try_append_str_nfc_in_place(&StrAppendPlan::for_suffix("\u{301}")));
        assert_eq!(e.to_string_value(), "\u{e9}");
    }

    #[test]
    fn declines_in_place_append_when_shared_or_not_a_str() {
        let mut original = Value::str("ab".to_string());
        let alias = original.clone();
        assert!(!original.try_append_str_nfc_in_place(&StrAppendPlan::for_suffix("cd")));
        assert_eq!(original.to_string_value(), "ab");
        assert_eq!(alias.to_string_value(), "ab");
        let mut n = Value::int(1);
        assert!(!n.try_append_str_nfc_in_place(&StrAppendPlan::for_suffix("cd")));
    }

    #[test]
    #[cfg(feature = "jit")]
    fn truncate_undoes_direct_appends() {
        let mut v = Value::str("ab".to_string());
        assert!(v.try_append_str_nfc_in_place(&StrAppendPlan::for_suffix("cd☃")));
        assert!(v.truncate_str_to(2));
        assert_eq!(v.to_string_value(), "ab");
        // A shared buffer is copied, leaving the alias alone.
        let mut s = Value::str("abcd".to_string());
        let alias = s.clone();
        assert!(s.truncate_str_to(1));
        assert_eq!(
            (s.to_string_value(), alias.to_string_value()),
            ("a".into(), "abcd".into())
        );
        // Past the end, or inside a char: refused.
        let mut w = Value::str("a☃".to_string());
        assert!(!w.truncate_str_to(9) && !w.truncate_str_to(2));
        assert!(!Value::int(3).truncate_str_to(0));
    }

    #[test]
    #[cfg(feature = "jit")]
    fn push_direct_at_appends_only_to_a_unique_flat_buffer_of_that_length() {
        let mut v = Value::str("ab".to_string());
        assert!(v.try_push_direct_in_place_at(2, "c"));
        assert!(v.try_push_direct_in_place_at(3, "d☃"));
        assert_eq!(v.to_string_value(), "abcd☃");
        // A length the caller did not expect: untouched.
        assert!(!v.try_push_direct_in_place_at(2, "x"));
        assert_eq!(v.to_string_value(), "abcd☃");
        // A shared buffer: untouched, so the caller copies.
        let alias = v.clone();
        assert!(!v.try_push_direct_in_place_at(7, "x"));
        assert_eq!(alias.to_string_value(), "abcd☃");
        assert!(!Value::int(3).try_push_direct_in_place_at(0, "x"));
    }

    /// The proven push (ADR-19681 D6) appends only to the body at the proven
    /// address, flat and of the expected length; anything else is untouched.
    #[test]
    #[cfg(feature = "jit")]
    fn push_direct_proven_appends_only_at_the_proven_address() {
        let mut v = Value::str("ab".to_string());
        let addr = v
            .try_push_direct_proving(2, "c")
            .expect("unique flat buffer");
        // SAFETY: `v` is the only holder of the body proven at `addr`.
        assert!(unsafe { v.push_direct_proven(addr, 3, "d") });
        assert_eq!(v.to_string_value(), "abcd");
        // A length the caller did not expect: untouched.
        // SAFETY: as above.
        assert!(!unsafe { v.push_direct_proven(addr, 3, "x") });
        // Another value's body: refused by address, untouched.
        let mut w = Value::str("zz".to_string());
        // SAFETY: the address does not match `w`'s body, so the contract's
        // premise is not met and the call must decline without reading it.
        assert!(!unsafe { w.push_direct_proven(addr, 2, "x") });
        assert_eq!(w.to_string_value(), "zz");
        // A non-Str word: no address, so neither probe appends.
        let mut n = Value::int(1);
        assert_eq!(n.try_push_direct_proving(0, "x"), None);
        // SAFETY: as for `w`.
        assert!(!unsafe { n.push_direct_proven(addr, 0, "x") });
        // A shared buffer is never proven.
        let alias = v.clone();
        assert_eq!(v.try_push_direct_proving(4, "x"), None);
        assert_eq!(alias.to_string_value(), "abcd");
    }

    /// The probe tests a word's tag with one masked compare; no other kind's
    /// word, including the other `Arc<String>`-backed kind and every int or
    /// num page, may pass it.
    #[test]
    #[cfg(feature = "jit")]
    fn push_direct_at_refuses_every_non_str_word() {
        let others = [
            Value::int(0),
            Value::int(-1),
            Value::int(i64::MIN),
            Value::num(0.0),
            Value::num(-0.0),
            Value::num(f64::NAN),
            Value::num(f64::INFINITY),
            Value::num(f64::NEG_INFINITY),
            Value::regex("ab".to_string()),
            Value::NIL,
        ];
        for mut v in others {
            let before = format!("{v:?}");
            assert!(!v.try_push_direct_in_place_at(0, "x"), "{before}");
            assert!(!v.try_push_direct_in_place_at(2, "x"), "{before}");
        }
        let mut empty = Value::str(String::new());
        assert!(empty.try_push_direct_in_place_at(0, "x"));
        assert_eq!(empty.to_string_value(), "x");
    }

    #[test]
    fn repeated_appends_accumulate() {
        let mut v = Value::str(String::new());
        for _ in 0..1000 {
            v = appended(v, "x");
        }
        assert_eq!(v.to_string_value().len(), 1000);
    }

    #[test]
    fn a_non_ascii_suffix_appends_and_stays_normalized() {
        let v = Value::str("ascii".to_string());
        assert_eq!(appended(v, "\u{2603}").to_string_value(), "ascii\u{2603}");
    }

    #[test]
    fn a_composing_suffix_is_normalized_across_the_join() {
        let v = Value::str("e".to_string());
        assert_eq!(appended(v, "\u{301}").to_string_value(), "\u{e9}");
    }

    #[test]
    fn a_shared_buffer_normalizes_the_join_in_the_copy() {
        let original = Value::str("e".to_string());
        let alias = original.clone();
        assert_eq!(appended(original, "\u{301}").to_string_value(), "\u{e9}");
        assert_eq!(alias.to_string_value(), "e");
    }
}
