//! `SlotBuf` — the declared-attribute slots of one object (ADR-19510 D2).
//!
//! An object's slot count is its class layout's, fixed when the object is
//! built (`AttrMap::with_layout`); nothing ever grows or shrinks it. A layout
//! of at most [`INLINE_SLOTS`] attributes keeps its slots inside the
//! `AttrMap`, which itself lives inline in the object's GC node, so the whole
//! object is one allocation. A wider class keeps them in one boxed slice.
//!
//! Absent slots are `None` (ADR-0121 D2). `Option<Value>` uses the NaN-box
//! word's niche, so a slot is one word either way.

use std::mem::ManuallyDrop;

use super::Value;

/// Declared slots held inline before the buffer moves to the heap.
pub const INLINE_SLOTS: usize = 8;

/// A fixed-length run of declared slots; derefs to `[Option<Value>]`.
#[derive(Debug)]
pub enum SlotBuf {
    /// `len` slots in the first `len` entries of `slots`; the rest stay `None`.
    /// The array is dropped by hand ([`Drop`] below), so freeing an object
    /// visits its `len` slots instead of all [`INLINE_SLOTS`] (#22816).
    Inline {
        len: u8,
        slots: ManuallyDrop<[Option<Value>; INLINE_SLOTS]>,
    },
    /// More than [`INLINE_SLOTS`] slots.
    Heap(Box<[Option<Value>]>),
}

impl Clone for SlotBuf {
    /// Clones only the used inline entries: a construction template is
    /// cloned once per object.
    // Cost: O(len).
    #[inline]
    fn clone(&self) -> Self {
        match self {
            SlotBuf::Inline { len, slots } => {
                let mut out: [Option<Value>; INLINE_SLOTS] = Default::default();
                for (dst, src) in out.iter_mut().zip(&slots[..*len as usize]) {
                    dst.clone_from(src);
                }
                SlotBuf::Inline {
                    len: *len,
                    slots: ManuallyDrop::new(out),
                }
            }
            SlotBuf::Heap(slots) => SlotBuf::Heap(slots.clone()),
        }
    }
}

impl Default for SlotBuf {
    fn default() -> Self {
        SlotBuf::Inline {
            len: 0,
            slots: ManuallyDrop::new(Default::default()),
        }
    }
}

impl Drop for SlotBuf {
    /// Drops the used inline entries only: the rest are `None` by the
    /// invariant on [`SlotBuf::Inline`].
    // Cost: O(len).
    #[inline]
    fn drop(&mut self) {
        if let SlotBuf::Inline { len, slots } = self {
            // SAFETY: entries past `len` are always `None`, so dropping the
            // first `len` in place releases everything the array owns; the
            // array itself is never touched again (this is its drop).
            unsafe { std::ptr::drop_in_place(&mut slots[..*len as usize]) };
        }
    }
}

impl SlotBuf {
    /// Release every inline slot's value, keeping the slot count: a dying
    /// object's node kept for reuse (ADR-22816 D2). `false`, with nothing
    /// released, for heap slots.
    // Cost: O(len).
    pub(super) fn release_inline_values(&mut self) -> bool {
        match self {
            SlotBuf::Inline { len, slots } => {
                for slot in &mut slots[..*len as usize] {
                    drop(slot.take());
                }
                true
            }
            SlotBuf::Heap(_) => false,
        }
    }

    /// Copy `src`'s values into this buffer's slots, which are all `None` and
    /// as many as `src`'s (a reused node of the same layout, ADR-22816 D4).
    // Cost: O(len).
    pub(super) fn refill_inline_from(&mut self, src: &SlotBuf) {
        if let (SlotBuf::Inline { len, slots }, SlotBuf::Inline { slots: from, .. }) = (self, src) {
            let n = *len as usize;
            for (dst, value) in slots[..n].iter_mut().zip(&from[..n]) {
                dst.clone_from(value);
            }
        }
    }
    /// `len` absent slots.
    // Cost: O(len); allocates only when len > INLINE_SLOTS.
    pub fn absent(len: usize) -> Self {
        if len <= INLINE_SLOTS {
            SlotBuf::Inline {
                len: len as u8,
                slots: ManuallyDrop::new(Default::default()),
            }
        } else {
            SlotBuf::Heap(vec![None; len].into_boxed_slice())
        }
    }

    /// The slots, by value, in order.
    // Cost: O(len).
    pub fn into_vec(self) -> Vec<Option<Value>> {
        let mut this = self;
        match &mut this {
            SlotBuf::Inline { len, slots } => slots[..*len as usize]
                .iter_mut()
                .map(Option::take)
                .collect(),
            SlotBuf::Heap(slots) => std::mem::take(slots).into_vec(),
        }
    }
}

impl std::ops::Deref for SlotBuf {
    type Target = [Option<Value>];
    #[inline]
    fn deref(&self) -> &[Option<Value>] {
        match self {
            SlotBuf::Inline { len, slots } => &slots[..*len as usize],
            SlotBuf::Heap(slots) => slots,
        }
    }
}

impl std::ops::DerefMut for SlotBuf {
    #[inline]
    fn deref_mut(&mut self) -> &mut [Option<Value>] {
        match self {
            SlotBuf::Inline { len, slots } => &mut slots[..*len as usize],
            SlotBuf::Heap(slots) => slots,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inline_and_heap_have_their_length() {
        for n in [0, 1, INLINE_SLOTS, INLINE_SLOTS + 1, 40] {
            let mut buf = SlotBuf::absent(n);
            assert_eq!(buf.len(), n);
            assert!(buf.iter().all(Option::is_none));
            assert_eq!(matches!(buf, SlotBuf::Heap(_)), n > INLINE_SLOTS);
            if n > 0 {
                buf[n - 1] = Some(Value::int(7));
                assert_eq!(buf.into_vec()[n - 1], Some(Value::int(7)));
            }
        }
    }
}
