//! The caller-frame stack: full `CallFrameEntry`s plus the stubs a light call
//! pushes in their place when nothing can read them by name (ADR-7565).

use super::CallFrameEntry;
use super::code_frame::CodeFrame;
use crate::symbol::Symbol;

/// What a light call on the deferred path records about the frame it is made
/// from, instead of a full [`CallFrameEntry`] (ADR-7565 D1). Only the
/// `callframe` walk ever turns one into an entry
/// (`Interpreter::effective_callframes`), recovering its env from the live
/// chain (D2) and its slot-only locals from `frame` (as a `flush_deferred`
/// entry does).
#[derive(Clone)]
pub(crate) struct LightFrameStub {
    /// `entries.len()` when the stub was pushed: it sits just above that many
    /// full entries.
    pub at: usize,
    /// `routine_stack.len()` at the push: the routine frame the callee takes.
    pub routine_depth: usize,
    pub line: i64,
    pub file: Symbol,
    pub package: Symbol,
    /// The calling frame's `CompiledCode` address and slot base.
    pub frame: (usize, usize),
    pub code: Option<CodeFrame>,
    /// The calling env's chain depth (`Env::chain_depth`).
    pub env_depth: u16,
}

/// `callframe_stack`: derefs to the full entries, so every reader that
/// indexes them is unchanged; the light stubs ride beside them.
#[derive(Clone, Default)]
pub(crate) struct CallFrameStack {
    entries: Vec<CallFrameEntry>,
    pub(crate) light: Vec<LightFrameStub>,
}

/// A recovery point for both stacks (see
/// `Interpreter::truncate_caller_env_stack`).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct CallFrameDepth {
    pub entries: usize,
    pub light: usize,
}

impl CallFrameStack {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    // Cost: O(1).
    pub(crate) fn depth(&self) -> CallFrameDepth {
        CallFrameDepth {
            entries: self.entries.len(),
            light: self.light.len(),
        }
    }

    /// Discard everything pushed since `depth` was taken.
    // Cost: O(k), k = entries discarded.
    pub(crate) fn truncate_to(&mut self, depth: CallFrameDepth) {
        self.entries.truncate(depth.entries.min(self.entries.len()));
        self.light.truncate(depth.light.min(self.light.len()));
    }
}

impl std::ops::Deref for CallFrameStack {
    type Target = Vec<CallFrameEntry>;
    fn deref(&self) -> &Self::Target {
        &self.entries
    }
}

impl std::ops::DerefMut for CallFrameStack {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.entries
    }
}

/// What `Interpreter::push_light_call_caller_frame` pushed, to hand back to
/// `pop_light_call_caller_frame` on every exit of the light call.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum LightCallerFrame {
    /// Nothing reads caller frames: no record.
    None,
    /// A full `CallFrameEntry` (a deep by-name reader is latched).
    Entry,
    /// A [`LightFrameStub`].
    Stub,
}
