//! The positional subscripts whose target may be a value no container holds
//! (#23190).
//!
//! `$x[0]` of a `$x` that holds a type object reads an element of an array
//! that is not there yet (`Any`), while `f()[0]` of a call that answers the
//! same type object is the first item of a one-item list: the type itself.
//! The value on the stack is the same, so the compiler records what the
//! target expression is.

use super::*;

/// What the target of a recorded subscript is.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum SubscriptTarget {
    /// A value of its own: a literal type, a call's result.
    Value,
    /// What the op at this index reads: a variable that may be a read-only
    /// binding, or an element that may be a bare item of a List.
    ReadBy(usize),
}

impl CompiledCode {
    const VALUE_TARGET: u32 = u32::MAX;

    /// Record that the subscript op at `ip` reads `target`.
    // Cost: O(1); sites are recorded in op order.
    pub fn note_subscript_target(&mut self, ip: usize, target: SubscriptTarget) {
        let ip = ip as u32;
        let target = match target {
            SubscriptTarget::Value => Self::VALUE_TARGET,
            SubscriptTarget::ReadBy(at) => at as u32,
        };
        debug_assert!(
            self.subscript_target_sites
                .last()
                .is_none_or(|(last, _)| *last < ip)
        );
        self.subscript_target_sites.push((ip, target));
    }

    /// What the subscript op at `ip` reads, when it was recorded.
    // Cost: O(log s), s = recorded sites in the chunk.
    pub fn subscript_target_at(&self, ip: usize) -> Option<SubscriptTarget> {
        let at = self
            .subscript_target_sites
            .binary_search_by_key(&(ip as u32), |(site, _)| *site)
            .ok()?;
        Some(match self.subscript_target_sites[at].1 {
            Self::VALUE_TARGET => SubscriptTarget::Value,
            at => SubscriptTarget::ReadBy(at as usize),
        })
    }
}
