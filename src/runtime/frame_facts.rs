//! Per-frame facts kept beside the executing frame's slot window in
//! [`super::locals::Locals`], saved in a frame's caller handle and restored
//! when it closes: the sigilless parameters' readonly verdicts
//! ([`SlotVerdicts`]) and the owed read-only Scalars of call arguments
//! ([`OwedArgs`], ADR-20111).

/// The run-time readonly verdicts of the executing frame's sigilless
/// parameter slots (ADR-19693 D2/D3).
///
/// A sigilless parameter (`\v`) bound to a value is a readonly term; bound to
/// a container it writes through. Which one is known only when the binder
/// runs, so the verdict is a fact of the frame, not of the code. It lives
/// here, beside the frame's slot window: [`Locals::push_frame`](super::locals::Locals::push_frame) saves the
/// caller's record in the [`CallerFrame`](super::locals::CallerFrame) handle and starts the callee with
/// none, and [`Locals::pop_frame`](super::locals::Locals::pop_frame) puts the caller's back. Every frame kind
/// that opens a slot window therefore saves and restores it with its record,
/// and a reader can never see a verdict of a frame that is not executing.
///
/// `code` names the body (`CompiledCode`) whose slot numbers the bits use; a
/// reader running another body at the same base gets no answer. Slots past
/// [`SlotVerdicts::CAPACITY`] keep their env marker instead.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct SlotVerdicts {
    /// The address of the `CompiledCode` the bits describe (0: no record).
    pub(crate) code: usize,
    /// Bit `i` set: slot `i`'s verdict is recorded here.
    pub(crate) known: u64,
    /// Bit `i` set: slot `i` is bound readonly (a subset of `known`).
    pub(crate) readonly: u64,
}

impl SlotVerdicts {
    /// How many slots one record covers.
    pub(crate) const CAPACITY: usize = 64;

    /// The verdict of slot `slot` of the body at `code` (`Some(true)`
    /// readonly, `Some(false)` writable), if this record keeps it.
    // Cost: O(1).
    #[inline]
    pub(crate) fn slot(&self, code: usize, slot: usize) -> Option<bool> {
        if self.known == 0 || self.code != code || slot >= Self::CAPACITY {
            return None;
        }
        let bit = 1u64 << slot;
        (self.known & bit != 0).then_some(self.readonly & bit != 0)
    }

    /// Record slot `slot`'s verdict for the body at `code`, or `false` when
    /// the slot is past [`Self::CAPACITY`] or the record describes another
    /// body.
    // Cost: O(1).
    #[inline]
    pub(crate) fn record(&mut self, code: usize, slot: usize, readonly: bool) -> bool {
        if slot >= Self::CAPACITY || (self.known != 0 && self.code != code) {
            return false;
        }
        self.code = code;
        let bit = 1u64 << slot;
        self.known |= bit;
        if readonly {
            self.readonly |= bit;
        } else {
            self.readonly &= !bit;
        }
        true
    }
}


/// ADR-20111 Option S: the executing frame's operand-stack positions that
/// hold a parameter returned bare, owing the read-only Scalar the routine
/// would have made.
///
/// A position is recorded when a call from an owed-argument site
/// (`StaticArgTypes::with_owed_arg_result`) returns such a value, and taken
/// by the enclosing consumer site, which pays the Scalar unless it binds the
/// argument by value. Every completion of the producing site rewrites its
/// position, set or clear, before the consumer runs; the consumer reads only
/// the positions its site table lists. The record lives beside the slot
/// window, so a callee's frame starts with none and the caller's comes back
/// when the callee's frame closes.
///
/// `site_code` and `returned` describe the executing frame's own result: the
/// body (`CompiledCode` address) whose bare parameter return is owed, and
/// whether one was made.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct OwedArgs {
    /// Absolute operand-stack index of bit 0 of `bits`.
    base: u32,
    /// Bit `i` set: stack position `base + i` holds an owed value.
    bits: u64,
    /// The body whose bare parameter return is owed (0: none).
    pub(crate) site_code: usize,
    /// Whether the executing frame returned a parameter bare under
    /// `site_code`.
    pub(crate) returned: bool,
}

impl OwedArgs {
    /// Record stack position `index` as owing its Scalar; `false` when it
    /// falls outside the 64-position window the record covers, in which case
    /// the caller pays the Scalar at once.
    // Cost: O(1).
    pub(crate) fn set(&mut self, index: usize) -> bool {
        let Ok(index) = u32::try_from(index) else {
            return false;
        };
        if self.bits == 0 {
            self.base = index;
        }
        match index.checked_sub(self.base) {
            Some(off) if off < 64 => {
                self.bits |= 1 << off;
                true
            }
            _ => false,
        }
    }

    /// The positions among `mask` (bit `i`: stack position `base + i`) that
    /// owe their Scalar, clearing them.
    // Cost: O(1).
    pub(crate) fn take_mask(&mut self, base: usize, mask: u32) -> u32 {
        if self.bits == 0 {
            return 0;
        }
        let Some(off) = base.checked_sub(self.base as usize) else {
            // The window starts above `base`: shift the mask down instead.
            let below = self.base as usize - base;
            if below >= 32 {
                return 0;
            }
            let window = u64::from(mask >> below);
            let owed = self.bits & window;
            self.bits &= !owed;
            return (owed << below) as u32;
        };
        if off >= 64 {
            return 0;
        }
        let window = u64::from(mask) << off;
        let owed = self.bits & window;
        self.bits &= !owed;
        (owed >> off) as u32
    }

    /// Whether stack position `index` owes its Scalar, clearing it.
    // Cost: O(1).
    pub(crate) fn take(&mut self, index: usize) -> bool {
        if self.bits == 0 {
            return false;
        }
        let Some(off) = index.checked_sub(self.base as usize) else {
            return false;
        };
        if off >= 64 {
            return false;
        }
        let bit = 1u64 << off;
        let owed = self.bits & bit != 0;
        self.bits &= !bit;
        owed
    }
}

#[cfg(test)]
mod tests {
    use super::OwedArgs;

    #[test]
    fn take_mask_reads_and_clears_only_the_masked_positions() {
        let mut owed = OwedArgs::default();
        assert!(owed.set(10));
        assert!(owed.set(12));
        assert!(owed.set(13));
        // Base below the window start: positions 10, 12 are bits 2, 4.
        assert_eq!(owed.take_mask(8, 0b10100), 0b10100);
        assert_eq!(owed.take_mask(8, 0b10100), 0);
        // Base inside the window; an unmasked owed position stays owed.
        assert_eq!(owed.take_mask(12, 0b1100), 0);
        assert_eq!(owed.take_mask(13, 0b1), 0b1);
        assert_eq!(owed.take_mask(13, 0b1), 0);
        assert_eq!(owed.take_mask(0, u32::MAX), 0);
    }

    #[test]
    fn take_mask_outside_the_window_owes_nothing() {
        let mut owed = OwedArgs::default();
        assert!(owed.set(100));
        assert_eq!(owed.take_mask(40, u32::MAX), 0);
        assert_eq!(owed.take_mask(200, u32::MAX), 0);
        assert!(owed.take(100));
    }
}
