//! Editing a word's decoded representation without vacating the word
//! (#18667).
//!
//! `Value::with_repr_mut` used to move the word out (`mem::replace` with
//! `NIL`), edit the decoded `ValueRepr`, and store the re-encoded word back.
//! For the length of the edit the place read `Nil`. Most places are owned by
//! one thread, and nobody can see that. An escaped `ContainerCell` slot
//! (`cell_publish`, `Interpreter::descend_container_ref`) is different:
//! another thread reads it under the cell's mutex while the writer edits it
//! holding only ADR-0068's stripe. A chained-subscript store
//! (`%h<k>[$i] = v`) edits the root container's word through
//! `with_hash_mut` / `with_array_mut`, and its payload never changes, because
//! the element is written through the shared node. Yet the reader could still
//! see `Nil`, or race the write-back (ThreadSanitizer on
//! `concurrent-nested-subscript-store.t`). When a concurrent plain store
//! installed a new container in that window, the write-back overwrote it.
//!
//! [`NanBox::with_repr_mut`] leaves the word in place instead: the decoded
//! repr *borrows* the word's ownership while the closure runs, and the word is
//! written only when the edit changed it.

use super::*;

/// Whether decoding a word of this shape only moves its payload's ownership
/// out, so encoding the unchanged repr yields the same bits and the payload
/// lives on, untouched, while it is decoded.
///
/// False for the kinds whose decode unpacks a boxed multi-field payload
/// (`Arc::unwrap_or_clone`, or a dereferenced boxed `Int`). Decoding those
/// releases or frees the box, so their word would dangle for the length of the
/// edit. They keep the vacate-and-restore path.
// Cost: O(1).
fn decode_moves_payload(bits: u64) -> bool {
    let kind = match classify(bits) {
        Classified::Int(_) | Classified::Num(_) => return true,
        Classified::Kind(kind) => kind,
    };
    // Exhaustive on purpose: a new kind must decide which path it takes.
    match kind {
        Kind::Str
        | Kind::Regex
        | Kind::BigInt
        | Kind::Seq
        | Kind::HyperSeq
        | Kind::RaceSeq
        | Kind::Slip
        | Kind::SlipItemized
        | Kind::JunctionAny
        | Kind::JunctionAll
        | Kind::JunctionOne
        | Kind::JunctionNone
        | Kind::LazyThunk
        | Kind::Uni
        | Kind::RegexCaptured
        | Kind::Pair
        | Kind::ValuePair
        | Kind::Sub
        | Kind::WeakSub
        | Kind::LazyList
        | Kind::ContainerRef
        | Kind::ContainerRefItemized
        | Kind::ContainerRefBoundItemized
        | Kind::ContainerView
        | Kind::Promise
        | Kind::Channel
        | Kind::Instance
        | Kind::ArrayList
        | Kind::ArrayArray
        | Kind::ArrayItemList
        | Kind::ArrayItemArray
        | Kind::ArrayShaped
        | Kind::ArrayLazy
        | Kind::VmArray
        | Kind::VmIterBuf
        | Kind::VmHash
        | Kind::BufStorage
        | Kind::HashPlain
        | Kind::HashItemized
        | Kind::SetImm
        | Kind::SetMut
        | Kind::BagImm
        | Kind::BagMut
        | Kind::MixImm
        | Kind::MixMut
        | Kind::Match
        | Kind::Nil
        | Kind::Whatever
        | Kind::HyperWhatever
        | Kind::Bool
        | Kind::Package => true,
        Kind::IntBoxed
        | Kind::Mixin
        | Kind::Scalar
        | Kind::RakuAst
        | Kind::RegexWithAdverbs
        | Kind::CustomType
        | Kind::CustomTypeInstance
        | Kind::Range
        | Kind::RangeExcl
        | Kind::RangeExclStart
        | Kind::RangeExclBoth
        | Kind::Rat
        | Kind::FatRat
        | Kind::BigRat
        | Kind::Complex
        | Kind::Enum
        | Kind::GenericRange
        | Kind::Version
        | Kind::Capture
        | Kind::Proxy
        | Kind::ParametricRole
        | Kind::Routine
        | Kind::HashEntryRef
        | Kind::VarRef => false,
    }
}

/// The decoded repr of a word that still sits in its place, and the duty to
/// put the edited repr back: run on the normal path and on an unwind out of
/// the edit alike.
struct WriteBack<'a> {
    place: &'a mut NanBox,
    before: u64,
    repr: Option<ValueRepr>,
}

impl Drop for WriteBack<'_> {
    // Cost: O(1) plus the encode.
    fn drop(&mut self) {
        let Some(repr) = self.repr.take() else {
            return;
        };
        let word = NanBox::from_repr(repr);
        if word.bits() == self.before {
            // The same payload, so the same ownership the place still holds:
            // drop nothing, write nothing.
            std::mem::forget(word);
        } else {
            // The repr consumed the old word's ownership when it was decoded
            // (and the edit released or kept what it holds), so the bits being
            // displaced own nothing any more: forget them, do not drop them.
            std::mem::forget(std::mem::replace(self.place, word));
        }
    }
}

impl NanBox {
    /// Edit this word's decoded representation (the mutation seam behind
    /// `Value::with_repr_mut`).
    ///
    /// For a word whose decode only moves its payload's ownership
    /// ([`decode_moves_payload`]), the word stays in place while `f` runs, and
    /// is overwritten afterwards only if `f` changed it. A reader of the place
    /// that does not exclude this writer (an escaped cell slot read under the
    /// cell's mutex, see the module docs) then reads the unchanged word,
    /// whose payload is alive: its ownership is lent to the repr and never
    /// released. If `f` replaces the payload, that reader can see the old
    /// word after `f` dropped what it held, so such a reader is only sound
    /// against a writer that leaves the payload alone. Every escaped-slot
    /// writer does, since it writes through the node. A program that
    /// re-seats the container concurrently is unsynchronized (ADR-12814 §2.2).
    ///
    /// Any other word is moved out and restored, as before. If `f` unwinds,
    /// the place gets the repr as `f` left it, which is a valid value.
    // Cost: O(1) plus `f` and one decode and encode.
    #[inline]
    pub(in crate::value) fn with_repr_mut<R>(&mut self, f: impl FnOnce(&mut ValueRepr) -> R) -> R {
        let lent = if decode_moves_payload(self.bits()) {
            // Ownership: a second `NanBox` over the same bits, consumed at
            // once by the decode. Until the `WriteBack` drops, `self` and the
            // repr name one reference, and only the repr may release it.
            NanBox(self.0).into_repr()
        } else {
            std::mem::replace(self, NanBox::NIL).into_repr()
        };
        // What the place holds while `f` runs: the lent word, or `NIL`.
        let before = self.bits();
        let mut guard = WriteBack {
            place: self,
            before,
            repr: Some(lent),
        };
        f(guard.repr.as_mut().expect("set above"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn array_word(data: &Gc<ArrayData>) -> NanBox {
        NanBox::from_repr(ValueRepr::Array(data.clone(), ArrayKind::Array))
    }

    #[test]
    fn an_edit_through_the_node_leaves_the_word_and_its_reference() {
        let data = Gc::new(ArrayData::default());
        let mut word = array_word(&data);
        let before = word.bits();
        word.with_repr_mut(|repr| {
            // Lent, not cloned and not vacated: the place's one reference.
            assert_eq!(data.strong_count(), 2);
            let ValueRepr::Array(items, _) = repr else {
                panic!("decoded as {repr:?}");
            };
            assert!(Gc::ptr_eq(items, &data));
        });
        assert_eq!(word.bits(), before);
        assert_eq!(data.strong_count(), 2);
        drop(word);
        assert_eq!(data.strong_count(), 1);
    }

    #[test]
    fn a_changed_payload_is_written_back_and_the_old_one_released() {
        let old = Gc::new(ArrayData::default());
        let new = Gc::new(ArrayData::default());
        let mut word = array_word(&old);
        word.with_repr_mut(|repr| {
            *repr = ValueRepr::Array(new.clone(), ArrayKind::List);
        });
        assert_eq!(
            old.strong_count(),
            1,
            "the edit dropped the old payload once"
        );
        assert_eq!(new.strong_count(), 2);
        match word.into_repr() {
            ValueRepr::Array(back, kind) => {
                assert!(Gc::ptr_eq(&back, &new));
                assert_eq!(kind, ArrayKind::List);
            }
            other => panic!("decoded as {other:?}"),
        }
    }

    #[test]
    fn an_unwinding_edit_leaves_the_value_in_place() {
        let data = Gc::new(ArrayData::default());
        let mut word = array_word(&data);
        let before = word.bits();
        let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            word.with_repr_mut(|_| panic!("edit failed"));
        }));
        assert!(unwound.is_err());
        assert_eq!(word.bits(), before);
        assert_eq!(data.strong_count(), 2, "neither released nor duplicated");
    }

    #[test]
    fn a_boxed_kind_still_round_trips_through_the_vacating_path() {
        let mut word = NanBox::from_repr(ValueRepr::Range(1, 5));
        assert!(!decode_moves_payload(word.bits()));
        word.with_repr_mut(|repr| {
            if let ValueRepr::Range(_, end) = repr {
                *end = 9;
            }
        });
        assert!(matches!(word.into_repr(), ValueRepr::Range(1, 9)));
    }
}
