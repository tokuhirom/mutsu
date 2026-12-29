//! Loop kernels: undoing the stores a rerun would repeat (#23932).
//!
//! A bail runs the iteration again from its start on the generic path. An
//! element store may stand (ADR-19288 A1): the rerun writes the same value at
//! the same place. `@a.push($v)`, `@a[$i]++` and `%h{$k}++` may not: the rerun would
//! push a second element and count a second time. The helpers of those ops log what
//! they did, and a bail takes the iteration's log back, last step first.
//!
//! An element store that ran between two logged steps needs no entry: the
//! rerun reaches it again and writes its value over whatever is there.

use super::vm_kernel_elem_store::StoreTable;
use super::*;

/// The steps one iteration may log. The helper declines past that, so an
/// iteration with a long inner loop reruns generically instead of keeping an
/// entry for each inner step.
const MAX_STEPS: usize = 4096;

/// One logged step.
enum Step {
    /// `count` elements pushed onto the array in `slot`, the first at `at`.
    Push { slot: u32, at: usize, count: usize },
    /// The element at `at` of the array in `slot`, an `Int` that held `old`.
    Elem { slot: u32, at: usize, old: i64 },
    /// An element of the hash in `slot` stepped by one, up or down.
    Count {
        slot: u32,
        key: CountKey,
        up: bool,
        inserted: bool,
    },
}

/// The key of a counted element.
#[derive(Clone, Copy)]
pub(super) enum CountKey {
    /// An `Int`, filed under its decimal text.
    Int(i64),
    /// The item of the `Str` list the loop runs over, by its position.
    Item(i64),
}

/// What the current iteration of a run did that a rerun would repeat.
#[repr(C)]
pub(super) struct UndoLog {
    /// The iterations completed so far, written by the kernel at the start of
    /// each one when its region logs.
    pub(super) iteration: u64,
    /// The iteration `steps` belongs to.
    logged: u64,
    steps: Vec<Step>,
}

impl UndoLog {
    /// Allocates nothing until a step is logged.
    pub(super) const EMPTY: UndoLog = UndoLog {
        iteration: 0,
        logged: u64::MAX,
        steps: Vec::new(),
    };

    /// The current iteration's steps.
    // Cost: O(1) amortized.
    #[inline(always)]
    fn current(&mut self) -> &mut Vec<Step> {
        if self.logged != self.iteration {
            self.logged = self.iteration;
            self.steps.clear();
        }
        &mut self.steps
    }

    /// Whether another step can be logged.
    // Cost: O(1) amortized.
    #[inline(always)]
    pub(super) fn has_room(&mut self) -> bool {
        self.current().len() < MAX_STEPS
    }

    /// Log an element pushed at index `at` of the array in `slot`.
    // Cost: O(1) amortized.
    #[inline(always)]
    pub(super) fn pushed(&mut self, slot: u32, at: usize) {
        let steps = self.current();
        if let Some(Step::Push {
            slot: s,
            at: first,
            count,
        }) = steps.last_mut()
            && *s == slot
            && *first + *count == at
        {
            *count += 1;
            return;
        }
        steps.push(Step::Push { slot, at, count: 1 });
    }

    /// Log a step of the element at `at` of the array in `slot`, which held
    /// `old`.
    // Cost: O(1) amortized.
    #[inline(always)]
    pub(super) fn stepped(&mut self, slot: u32, at: usize, old: i64) {
        self.current().push(Step::Elem { slot, at, old });
    }

    /// Log a step of the element under `key` of the hash in `slot`, `inserted`
    /// when the step made the element.
    // Cost: O(1) amortized.
    #[inline(always)]
    pub(super) fn counted(&mut self, slot: u32, key: CountKey, up: bool, inserted: bool) {
        self.current().push(Step::Count {
            slot,
            key,
            up,
            inserted,
        });
    }

    /// Take back what the bailed iteration logged.
    // Cost: O(s + r), s = steps, r = elements moved when another thread pushed
    // onto the same array after them.
    pub(super) fn undo(&mut self, vm: &Interpreter, arrays: &mut StoreTable, items: &[Value]) {
        if self.logged != self.iteration {
            return;
        }
        while let Some(step) = self.steps.pop() {
            match step {
                Step::Push { slot, at, count } => arrays.unpush(slot, at, count),
                Step::Elem { slot, at, old } => arrays.restore(slot, at, old),
                Step::Count {
                    slot,
                    key,
                    up,
                    inserted,
                } => super::vm_kernel_hash_item::uncount(vm, slot, key, items, (up, inserted)),
            }
        }
    }
}

/// Whether `op` is one whose rerun would repeat it.
// Cost: O(1).
pub(super) fn op_logs(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::ArrayPush { .. }
            | OpCode::PreIncrementIndex(..)
            | OpCode::PreDecrementIndex(..)
            | OpCode::PostIncrementIndex(..)
            | OpCode::PostDecrementIndex(..)
    )
}
