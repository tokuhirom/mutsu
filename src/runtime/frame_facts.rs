//! Per-frame facts kept beside the executing frame's slot window in
//! [`super::locals::Locals`], saved in a frame's caller handle and restored
//! when it closes: the sigilless parameters' readonly verdicts
//! ([`SlotVerdicts`]) and the owed read-only Scalars of call arguments
//! ([`OwedArgs`], ADR-20111).

pub(crate) use mutsu_core::value::SlotVerdicts;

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
/// The site word describes the executing frame's own result: the body
/// (`CompiledCode` address) whose bare parameter return is owed, and whether
/// one was made.
///
/// The record is 16 bytes: every frame push saves it and every pop restores
/// it, so its size is a per-call cost.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct OwedArgs {
    /// Bit `i` set: stack position `base + i` holds an owed value.
    bits: u32,
    /// Absolute operand-stack index of bit 0 of `bits`.
    base: u32,
    /// The owed body's address (0: none), with bit 0 set once the frame
    /// returned a parameter bare under it. A `CompiledCode` is at least
    /// 8-aligned, so bit 0 of its address is free.
    site: usize,
}

impl OwedArgs {
    /// Make the executing frame's bare parameter return of the body at
    /// `code` owed to its caller.
    // Cost: O(1).
    #[inline]
    pub(crate) fn owe_result_of(&mut self, code: usize) {
        debug_assert_eq!(code & 1, 0, "a CompiledCode address is aligned");
        self.site = code;
    }

    /// Whether the body at `code` returns into an owed site; if so, the
    /// return is recorded as made.
    // Cost: O(1).
    #[inline]
    pub(crate) fn claim_owed_result(&mut self, code: usize) -> bool {
        if self.site & !1 == code && code != 0 {
            self.site |= 1;
            true
        } else {
            false
        }
    }

    /// Whether the executing frame returned a parameter bare into its owed
    /// site.
    // Cost: O(1).
    #[inline]
    pub(crate) fn result_owed(&self) -> bool {
        self.site & 1 != 0
    }

    /// Record stack position `index` as owing its Scalar; `false` when it
    /// falls outside the 32-position window the record covers, in which case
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
            Some(off) if off < 32 => {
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
        let window = u64::from(self.bits) << 32;
        // Shift both to a common origin 32 below the window start.
        let Some(shift) = (base + 32).checked_sub(self.base as usize) else {
            return 0;
        };
        if shift >= 64 {
            return 0;
        }
        let owed = window & (u64::from(mask) << shift);
        self.bits &= !((owed >> 32) as u32);
        (owed >> shift) as u32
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
        if off >= 32 {
            return false;
        }
        let bit = 1u32 << off;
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
    fn the_record_is_two_words() {
        assert_eq!(std::mem::size_of::<OwedArgs>(), 16);
    }

    #[test]
    fn a_claimed_site_records_the_owed_return() {
        let mut owed = OwedArgs::default();
        assert!(!owed.claim_owed_result(0));
        owed.owe_result_of(0x1000);
        assert!(!owed.claim_owed_result(0x2000));
        assert!(!owed.result_owed());
        assert!(owed.claim_owed_result(0x1000));
        assert!(owed.result_owed());
        assert!(owed.claim_owed_result(0x1000));
    }

    #[test]
    fn take_mask_outside_the_window_owes_nothing() {
        let mut owed = OwedArgs::default();
        assert!(owed.set(100));
        assert_eq!(owed.take_mask(40, u32::MAX), 0);
        assert_eq!(owed.take_mask(200, u32::MAX), 0);
        assert!(!owed.set(132));
        assert!(owed.take(100));
    }
}
