//! An entry of the routine stack (moved below the runtime for the core crate
//! split, ADR-22524 D2: the profiler's sampler records it).

use crate::symbol::Symbol;

/// What a backtrace calls a frame when the frame's other fields do not say it.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum FrameDisplay {
    /// `sub`, `method` or `block`, as the frame's flags have it.
    #[default]
    ByFlags,
    /// A `method` value called by its code object (`5.$m`).
    Method,
    /// As [`FrameDisplay::Method`], for a `submethod`.
    Submethod,
    /// A `token`, `rule` or `regex`.
    Regex,
    /// The mainline of an `EVAL`. Its lexical outer is the code that called
    /// `EVAL`, and rakudo's text lists that instead.
    EvalUnit,
    /// A block that is called or a `do` block, run in place: a frame of its
    /// own in rakudo.
    Block,
    /// The expression of a `WhateverCode`, which has no block: a warning in it
    /// comes from the code that called it.
    Thunk,
}

/// The routine a `return` or a `fail` leaves when a block raised it: which
/// routine, and which of its activations, since a routine that calls itself
/// has several on the stack.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct ExitTarget {
    /// The routine's callable id.
    pub routine: u64,
    /// The activation ([`RoutineFrame::invocation_id`]), or `0` when none was
    /// recorded: the innermost activation of the routine is meant. A method
    /// has a callable id per call and records none.
    pub invocation: u64,
}

impl ExitTarget {
    /// The innermost activation of `routine`.
    // Cost: O(1).
    pub fn innermost(routine: u64) -> Self {
        ExitTarget {
            routine,
            invocation: 0,
        }
    }

    /// Whether this is the activation `invocation` of the routine `callable_id`.
    // Cost: O(1).
    pub fn names(self, callable_id: Option<u64>, invocation: u64) -> bool {
        Some(self.routine) == callable_id && (self.invocation == 0 || self.invocation == invocation)
    }
}

/// Entry in the routine stack, tracking the call chain for backtraces.
///
/// `package`/`lexical_package`/`name`/`file`/`def_file` are interned
/// `Symbol`s (not `String`s): they used to be several heap allocations per
/// push, which made the fast repeat-call path (`call_compiled_function_fast`,
/// see `vm/vm_call_fast.rs`) skip pushing a frame entirely to avoid the cost —
/// the bug this fixes (`todo/tickets/repeat-call-loses-backtrace-frame.md`).
/// `Symbol` is `Copy` and the strings are almost always already interned
/// (constant-pool names, `SubData::package`/`name`), so a push is now a plain
/// `Vec::push` with no allocation, and every call path can afford to push one
/// unconditionally. Readers resolve back to `&str`/`String` via
/// `Symbol::as_str()` / `Symbol::resolve()` at render time.
#[derive(Clone, Copy, Debug)]
pub struct RoutineFrame {
    pub package: Symbol,
    /// Package whose compunit lexical routines are visible to this frame.
    pub lexical_package: Option<Symbol>,
    pub name: Symbol,
    pub line: Option<u32>,
    pub file: Option<Symbol>,
    pub is_method: bool,
    /// Whether this method frame belongs to a `submethod` declaration.
    pub is_submethod: bool,
    /// Whether this frame is a block/closure (not a named routine).
    pub is_block: bool,
    /// Whether this block frame is an *inlined* bare block (a statement-level
    /// `{ ... }` run in place), not a code object that was called. Rakudo
    /// inlines such a block, so it is no frame of its own for a `{*}`'s
    /// `X::NoDispatcher` name (#10786); a backtrace still shows it.
    pub is_inlined_block: bool,
    /// Whether this routine carries `is hidden-from-backtrace`.
    pub is_hidden_from_backtrace: bool,
    /// The file this routine's BODY lives in (None = same as the caller /
    /// main script). `line`/`file` above record the call-site; a backtrace
    /// displays each frame at its defining file (module subs report the
    /// module path, integration/error-reporting.t test 15).
    pub def_file: Option<Symbol>,
    /// Monotonic id of THIS invocation. Distinguishes one call of a routine
    /// from the next, which is what a per-call anonymous state (`$++` inside a
    /// block inside a routine) keys on — see `Interpreter::anon_state_key`.
    pub invocation_id: u64,
    /// The `__mutsu_callable_id` a non-local `return` stamps when it targets
    /// this frame, for a frame whose id is not its routine's registration id:
    /// a method invocation binds a fresh id per call. `0` = none recorded (the
    /// registration id identifies the frame). Read by
    /// `Interpreter::return_target_is_live`. For a called block it is the
    /// block's own id, and `0` for a block that is no code object.
    pub callable_id: u64,
    /// For a called block: the id of the callable (block or routine) that was
    /// running where the block was written, `0` when that was a unit's
    /// mainline. A backtrace names the block by it (#23911).
    pub outer_id: u64,
    /// The call that pushed this frame reads its result only for its value
    /// (`StaticArgTypes::value_only_result`, set by the positional light call
    /// path): a parameter returned bare by THIS frame's own code needs no
    /// read-only Scalar (#20099). False for every other push.
    pub value_only_result: bool,
    /// The address of the running routine's `CompiledCode`, for a routine
    /// frame pushed by a compiled call path; `0` when the frame does not
    /// record it. Identifies which of several same-named routines is running
    /// (`Interpreter::active_unit_lexical_bucket`, #13613), where
    /// `Interpreter::current_code` names whatever nested code runs right now.
    pub code: usize,
    /// The index plus one of this frame's `runtime::routine_stack::FrameFixtures`
    /// record (the invocant, `?CLASS` and `?ROLE` of a method call), or `0`
    /// for a frame without one. Valid only while the frame is on the stack:
    /// a view that outlives it must clone the record (ADR-14633 §2.1).
    pub fixtures: u32,
    /// Whether this named-sub frame's routine is declared outside every
    /// routine and closure body (`CompiledCode::outer_is_unit`): it cannot
    /// lexically see a method's `self` / `$?CLASS` / `$?ROLE`, so it must not
    /// continue its CALLER's fixture record (#16099).
    pub unit_scoped: bool,
    /// How many fixture records were live when this frame was pushed. A record
    /// above that count was pushed AFTER the frame (a scoped one: an attribute
    /// default, a role body) and belongs to code the frame runs, so a
    /// `unit_scoped` frame does not hide it.
    pub fixtures_floor: u32,
    /// How a backtrace names the frame; read by nothing else.
    pub display: FrameDisplay,
}

impl RoutineFrame {
    /// Whether this is the frame of a block that runs in place, as part of the
    /// routine around it: a bare block, or the body of a `try`.
    // Cost: O(1).
    pub fn runs_in_place(&self) -> bool {
        self.is_block
            && (self.is_inlined_block
                || (self.callable_id == 0
                    && self.def_file.is_none()
                    && !matches!(self.display, FrameDisplay::Thunk)))
    }
}
