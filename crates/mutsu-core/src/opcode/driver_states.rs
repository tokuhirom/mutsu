//! The JIT states of a chunk's native loop drivers.
//!
//! A loop looks its state up each time it starts, and threads that run the same
//! code look up the same one. The list only grows, so a lookup reads it without
//! a lock and borrows the state: an inner loop that four threads start ten
//! thousand times each writes no memory they share (#12120).

use super::JitRangeState;
use std::sync::OnceLock;

#[derive(Debug)]
struct Node {
    key: (u32, u32),
    state: JitRangeState,
    next: OnceLock<Box<Node>>,
}

/// The states by `(start, end)` of the loop's ops.
#[derive(Debug, Default)]
pub struct DriverStates {
    first: OnceLock<Box<Node>>,
}

impl DriverStates {
    /// The state of the loop `key`, a cold one when there is none yet.
    // Cost: O(l), l = the chunk's loops with a state.
    pub fn of(&self, key: (u32, u32)) -> &JitRangeState {
        let mut at = &self.first;
        loop {
            let node = at.get_or_init(|| {
                Box::new(Node {
                    key,
                    state: JitRangeState::default(),
                    next: OnceLock::new(),
                })
            });
            if node.key == key {
                return &node.state;
            }
            at = &node.next;
        }
    }
}

impl Drop for DriverStates {
    /// One node at a time: a list of any length takes no stack.
    // Cost: O(l).
    fn drop(&mut self) {
        let mut next = self.first.take();
        while let Some(mut node) = next {
            next = node.next.take();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_loop_keeps_its_own_state() {
        let states = DriverStates::default();
        let (a, b) = (states.of((1, 5)), states.of((7, 9)));
        assert!(!std::ptr::eq(a, b));
        assert!(std::ptr::eq(a, states.of((1, 5))));
        assert!(std::ptr::eq(b, states.of((7, 9))));
    }

    #[test]
    fn threads_that_start_together_share_the_state() {
        let states = DriverStates::default();
        std::thread::scope(|scope| {
            for _ in 0..4 {
                scope.spawn(|| {
                    for key in 0..50 {
                        let calls = &states.of((key, key + 1)).calls;
                        calls.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    }
                });
            }
        });
        for key in 0..50 {
            let calls = &states.of((key, key + 1)).calls;
            assert_eq!(calls.load(std::sync::atomic::Ordering::Relaxed), 4);
        }
    }
}
