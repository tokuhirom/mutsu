//! The attribute cells this thread holds a read guard on (a multiset of cell
//! addresses), consulted by the writeback to tell a same-thread
//! read-then-write -- which would self-deadlock on the non-reentrant
//! `RwLock` -- from cross-thread contention, which must block and write.
//! See `write_cell_respecting_reads`.
//!
//! Every attribute read takes and drops one guard, so both ends are on the
//! hot path of `$!x`, accessors and `nqp::getattr`. A `RefCell<Vec<usize>>`
//! thread-local has a destructor, so each access paid the lazy-registration
//! check of a destructor-carrying thread-local plus the `RefCell` borrow.
//! The common nesting depth is one or two guards, so the first
//! [`INLINE_HELD`] addresses live in a const-initialized array of `Cell`s with
//! no destructor (a plain thread-local load), and only deeper nesting reaches
//! the overflow vector.

use std::cell::{Cell, RefCell};

/// Held guards tracked without touching the overflow vector.
const INLINE_HELD: usize = 8;

struct InlineHeld {
    len: Cell<usize>,
    addrs: [Cell<usize>; INLINE_HELD],
    /// Entries in [`OVERFLOW`], so the common case never borrows it.
    overflow: Cell<usize>,
}

thread_local! {
    static INLINE: InlineHeld = const {
        InlineHeld {
            len: Cell::new(0),
            addrs: [const { Cell::new(0) }; INLINE_HELD],
            overflow: Cell::new(0),
        }
    };
    static OVERFLOW: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
}

/// Record one more read guard on the cell at `addr`.
// Cost: O(1).
#[inline]
pub(super) fn push(addr: usize) {
    INLINE.with(|h| {
        let len = h.len.get();
        if len < INLINE_HELD {
            h.addrs[len].set(addr);
            h.len.set(len + 1);
        } else {
            OVERFLOW.with(|o| o.borrow_mut().push(addr));
            h.overflow.set(h.overflow.get() + 1);
        }
    });
}

/// Forget one read guard on `addr`; returns whether this thread still holds
/// another guard on it.
// Cost: O(h), h = guards held by this thread (almost always 1 or 2).
#[inline]
pub(super) fn pop(addr: usize) -> bool {
    INLINE.with(|h| {
        if h.overflow.get() > 0 {
            let removed = OVERFLOW.with(|o| {
                let mut o = o.borrow_mut();
                match o.iter().rposition(|&a| a == addr) {
                    Some(pos) => {
                        o.swap_remove(pos);
                        true
                    }
                    None => false,
                }
            });
            if removed {
                h.overflow.set(h.overflow.get() - 1);
                return contains_in(h, addr);
            }
        }
        let len = h.len.get();
        if let Some(pos) = (0..len).rev().find(|&i| h.addrs[i].get() == addr) {
            h.addrs[pos].set(h.addrs[len - 1].get());
            h.len.set(len - 1);
        }
        contains_in(h, addr)
    })
}

/// Whether this thread holds a read guard on `addr`.
// Cost: O(h), h = guards held by this thread.
#[inline]
pub(super) fn contains(addr: usize) -> bool {
    INLINE.with(|h| contains_in(h, addr))
}

#[inline]
fn contains_in(h: &InlineHeld, addr: usize) -> bool {
    (0..h.len.get()).any(|i| h.addrs[i].get() == addr)
        || (h.overflow.get() > 0 && OVERFLOW.with(|o| o.borrow().contains(&addr)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nested_guards_past_the_inline_capacity() {
        let n = INLINE_HELD * 2 + 3;
        for i in 0..n {
            push(1000 + i % 3);
        }
        // Each of the three addresses is held n/3 times, in any order.
        for i in (0..n).rev() {
            let addr = 1000 + i % 3;
            let left = (0..i).filter(|j| 1000 + j % 3 == addr).count();
            assert_eq!(pop(addr), left > 0);
        }
        assert!(!contains(1000) && !contains(1001) && !contains(1002));
    }
}
