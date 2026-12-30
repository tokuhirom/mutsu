//! A suspended call frame, as a value: what a `start` task parked on an
//! `await` (ADR-19820) and a lazy `gather` suspended in a routine it called
//! (#23779) save for each frame of the chain, and rebuild it from.

use super::{ForLoopResumeState, InlineGivenScope, Value};
use crate::env::Env;

/// The run-time readonly verdicts of the executing frame's sigilless
/// parameter slots (ADR-19693 D2/D3).
///
/// A sigilless parameter (`\v`) bound to a value is a readonly term; bound to
/// a container it writes through. Which one is known only when the binder
/// runs, so the verdict is a fact of the frame, not of the code. It lives
/// here, beside the frame's slot window: `Locals::push_frame` saves the
/// caller's record in the `CallerFrame` handle and starts the callee with
/// none, and `Locals::pop_frame` puts the caller's back. Every frame kind
/// that opens a slot window therefore saves and restores it with its record,
/// and a reader can never see a verdict of a frame that is not executing.
///
/// `code` names the body (`CompiledCode`) whose slot numbers the bits use; a
/// reader running another body at the same base gets no answer. Slots past
/// [`SlotVerdicts::CAPACITY`] keep their env marker instead.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct SlotVerdicts {
    /// The address of the `CompiledCode` the bits describe (0: no record).
    pub code: usize,
    /// Bit `i` set: slot `i`'s verdict is recorded here.
    pub known: u64,
    /// Bit `i` set: slot `i` is bound readonly (a subset of `known`).
    pub readonly: u64,
}

impl SlotVerdicts {
    /// How many slots one record covers.
    pub const CAPACITY: usize = 64;

    /// The verdict of slot `slot` of the body at `code` (`Some(true)`
    /// readonly, `Some(false)` writable), if this record keeps it.
    // Cost: O(1).
    #[inline]
    pub fn slot(&self, code: usize, slot: usize) -> Option<bool> {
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
    pub fn record(&mut self, code: usize, slot: usize, readonly: bool) -> bool {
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

/// Who a parkable frame belongs to: a closure (by its block's id; the root
/// is one) or a compiled routine (by its code, which a re-dispatch of the
/// same call with the same arguments picks again).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum FrameKey {
    Closure(u64),
    Routine(usize),
}

/// A parked frame.
#[derive(Clone, Debug)]
pub struct ParkedFrame {
    /// Whose frame this is; the frame entered on resume must be the same.
    pub key: FrameKey,
    /// The address of the `CompiledCode` it ran.
    pub code: usize,
    /// The op to continue at: the `await` or call op, re-run on resume, or
    /// the outermost loop/`try` op the park unwound through, re-entered with
    /// [`Self::loop_resume`].
    pub ip: usize,
    pub locals: Vec<Value>,
    /// The id of the frame's routine invocation, which a resume runs on under:
    /// a bare `$` and the variables a nested sub captured are kept by it.
    pub invocation_id: u64,
    pub verdicts: SlotVerdicts,
    pub stack: Vec<Value>,
    /// Given scopes owned by this frame at the suspension point.
    pub inline_given_scopes: Vec<InlineGivenScope>,
    pub env: Env,
    /// The resume records of the loops and `try` regions the park unwound
    /// through (the records a lazy `gather` suspends with, ADR-19820 §2).
    pub loop_resume: Option<ForLoopResumeState>,
    /// The routine tables of the regions the frame was in.
    pub registries: Vec<SuspendedRegistry>,
    /// What the dynamic variables of the loop bodies the frame was in hide.
    pub loop_scopes: Vec<SuspendedLoopScope>,
}

/// One `let`/`temp` save (`Interpreter::let_saves`).
#[derive(Clone, Debug)]
pub struct LetSaveEntry {
    /// The saved variable (unused for an element save).
    pub name: String,
    /// The value to restore.
    pub value: Value,
    /// `temp` (always restore) rather than `let` (restore on failure only).
    pub is_temp: bool,
    /// Compiler-baked local slot of `name` (§1.4/§1.5): the scope-exit
    /// restore writes `locals[slot]` directly instead of resolving the name to
    /// the OUTER slot via `find_local_slot`. `None` for a non-local target
    /// (by-name fallback).
    pub slot: Option<u32>,
    /// An element save (`temp @a[i]`, `temp $t[1]<k>[1]`): the container the
    /// element lives in and its key. The restore writes `value` back into that
    /// element in place, so the rest of the container -- and every other name
    /// bound to it -- is untouched (#9434).
    pub elem: Option<(Value, Value)>,
    /// A method-attribute save (`temp $obj.attr = v`): the invocant object
    /// (the shared instance, not a copy), the method name and its arguments.
    /// The restore assigns `value` back through the same rw accessor, so the
    /// object keeps its identity and every holder of it sees the old value
    /// again (#16144).
    pub method_attr: Option<Box<(Value, String, Vec<Value>)>>,
    /// The Array or Hash an `@` / `%` variable was bound to when it was saved.
    /// The restore puts the saved elements back into it, so that every other
    /// name of the container sees them.
    pub aggregate: Option<Value>,
}

impl LetSaveEntry {
    /// The values held, for a garbage-collector walk.
    // Cost: O(1) to create, O(a) to run through, a = the accessor's arguments.
    pub fn values(&self) -> impl Iterator<Item = &Value> {
        let elem = self
            .elem
            .iter()
            .flat_map(|(container, key)| [container, key]);
        let method = self.method_attr.iter().flat_map(|target| {
            let (invocant, _, args) = &**target;
            std::iter::once(invocant).chain(args)
        });
        std::iter::once(&self.value)
            .chain(elem)
            .chain(method)
            .chain(&self.aggregate)
    }
}

/// The routine tables a region that declares a `sub` had when it suspended.
#[derive(Clone, Debug)]
pub struct SuspendedRegistry {
    /// The code object (its ops' address) and the op of the region.
    pub code: usize,
    pub ip: usize,
    /// The interpreter's registry snapshot, which this crate cannot name.
    pub tables: std::sync::Arc<dyn std::any::Any + Send + Sync>,
}

/// A dynamic variable that a loop body declares, and what its name meant
/// before the loop.
#[derive(Clone, Debug)]
pub struct HiddenDynamic {
    pub name: crate::symbol::Symbol,
    /// The enclosing variable's value; `None` when there was no such name.
    pub value: Option<Value>,
    /// The slot of the enclosing variable, when the code has one.
    pub slot: Option<u32>,
}

/// The dynamic variables that the body of a suspended loop declared. The loop
/// takes them back when it ends, after it was resumed.
#[derive(Clone, Debug)]
pub struct SuspendedLoopScope {
    /// The code object (its ops' address) and the loop op.
    pub code: usize,
    pub ip: usize,
    pub hidden: Vec<HiddenDynamic>,
}
