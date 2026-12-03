//! The owed-argument call sites of a chunk (ADR-20111).
//!
//! A `CallFunc` whose result is directly a positional argument of the
//! enclosing `CallFunc` is marked `StaticArgTypes::with_owed_arg_result`: a
//! routine it calls may return one of its plain parameters bare, owing the
//! parameter's read-only Scalar. The enclosing site is marked
//! `StaticArgTypes::with_owed_arg_consumer`, and this table lists, per such
//! site, which of its positional arguments those results are. The consumer
//! pays the Scalars at its entry unless it binds them by value.

use super::*;

impl CompiledCode {
    /// Record that the consumer site at `ip` takes owed-argument results at
    /// the positional arguments in `mask`. Sites are recorded in op order.
    // Cost: O(1) amortized.
    pub(crate) fn note_owed_arg_consumer(&mut self, ip: usize, mask: u32) {
        let ip = ip as u32;
        debug_assert!(
            self.owed_arg_masks
                .last()
                .is_none_or(|(last, _)| *last < ip)
        );
        self.owed_arg_masks.push((ip, mask));
    }

    /// The positional arguments of the consumer site at `ip` that are
    /// owed-argument results (0 for a site that has none).
    // Cost: O(log s), s = consumer sites in the chunk.
    pub(crate) fn owed_arg_mask(&self, ip: usize) -> u32 {
        let ip = ip as u32;
        self.owed_arg_masks
            .binary_search_by_key(&ip, |(site, _)| *site)
            .map_or(0, |i| self.owed_arg_masks[i].1)
    }
}
