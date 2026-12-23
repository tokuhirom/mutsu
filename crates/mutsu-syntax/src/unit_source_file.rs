//! The compilation unit a bytecode chunk belongs to (ADR-0106 Slice 0).
//!
//! `crate::opcode::CompiledCode` carries a static ip -> line table
//! (`op_lines`), so it can say "instruction 412 is line 89" but not "…of which
//! file". The file was only recoverable at runtime, from three unrelated
//! places: a `?FILE` env probe (`Interpreter::current_source_file`), the
//! per-frame `RoutineFrame { file, def_file }`, and `CompiledFunction::
//! source_file`. None of them is addressable from `(chunk, ip)` alone, which is
//! what a sampler — or a backtrace, or a `--dump-bytecode` annotation — needs.
//!
//! The file is compile-time data, so it is stamped onto every chunk as it is
//! built. Rather than thread a path through the ~40 `Compiler` construction
//! sites (chunk compilers for sub bodies, method bodies, declaration-expression
//! chunks, …), the unit's identity is published for the duration of a compile
//! through this thread-local and read once by `CompiledCode::new()`. That is
//! the same shape the parser already uses for `$?FILE`
//! (`crate::parser::set_parser_source_file`), and it covers *every* chunk a
//! compile produces, including the nested ones no walker enumerates.
//!
//! Compiles that learn their file only afterwards (a nested named sub, stamped
//! from its enclosing routine's definition) are served by
//! `CompiledCode::stamp_source_file` instead.

use crate::symbol::Symbol;
use std::cell::Cell;

thread_local! {
    /// The compilation unit currently being compiled on this thread, or `None`
    /// outside any compile (a hand-built chunk, a `#[test]` helper).
    static UNIT_SOURCE_FILE: Cell<Option<Symbol>> = const { Cell::new(None) };
}

/// The synthesized name of the next `EVAL`-style compilation unit: `EVAL_0`,
/// `EVAL_1`, ... One counter per process, shared by `EVAL` and `Str.AST`
/// (rakudo numbers both alike: `Q[1].AST` after two `EVAL`s is `EVAL_2`).
// Cost: O(1).
pub fn next_eval_unit_name() -> String {
    format!("EVAL_{}", next_eval_unit_number())
}

/// Use up the next `EVAL_<N>` for a unit whose name nothing can ask for.
// Cost: O(1).
pub fn skip_eval_unit_name() {
    next_eval_unit_number();
}

fn next_eval_unit_number() -> usize {
    use std::sync::atomic::{AtomicUsize, Ordering};
    static EVAL_UNIT_COUNTER: AtomicUsize = AtomicUsize::new(0);
    EVAL_UNIT_COUNTER.fetch_add(1, Ordering::Relaxed)
}

/// The file every chunk built on this thread right now belongs to.
#[inline]
pub fn current() -> Option<Symbol> {
    UNIT_SOURCE_FILE.with(|cell| cell.get())
}

/// Publishes a compilation unit's file for the lifetime of the guard, restoring
/// the previous one on drop (compiles nest: a module load runs inside the
/// script's own `run()`, and an `EVAL` inside whatever is executing).
pub struct UnitSourceFileGuard(Option<Symbol>);

impl UnitSourceFileGuard {
    /// Enter a unit whose file is `file`. A `None` leaves the enclosing unit's
    /// file in place rather than clearing it: a caller that cannot name its
    /// file (no `?FILE` in scope) is compiling on behalf of whatever is already
    /// running, and inheriting is a better answer than `None`.
    pub fn enter(file: Option<Symbol>) -> Self {
        let previous = UNIT_SOURCE_FILE.with(|cell| {
            let previous = cell.get();
            if file.is_some() {
                cell.set(file);
            }
            previous
        });
        Self(previous)
    }
}

impl Drop for UnitSourceFileGuard {
    fn drop(&mut self) {
        let previous = self.0;
        UNIT_SOURCE_FILE.with(|cell| cell.set(previous));
    }
}

thread_local! {
    /// The unit whose slang productions are being replayed, while their actions run.
    static REPLAY_UNIT: Cell<Option<Symbol>> = const { Cell::new(None) };
    /// How many RakuAST trees are being evaluated (`EVAL` of a node).
    static TREE_EVAL_DEPTH: Cell<u32> = const { Cell::new(0) };
    /// Whether a declaration of the unit being compiled is being compiled
    /// again out of its scope ([`UnitDeclarationRecompileGuard`]).
    static RECOMPILING_UNIT_DECLARATION: Cell<bool> = const { Cell::new(false) };
}

/// Marks the span in which a routine declaration of the unit being compiled
/// is compiled once more, on its own, for a CHECK-time `compile-time-value`
/// asked by whatever module's code walks `$*CU` (Red's `red-compile`). The
/// declaration already passed the unit's own name checks; compiled out of the
/// unit's scope, a routine the unit imported (`ast-value`) would read as
/// undeclared there, so the `EVAL` unit that compiles it skips that judgement
/// and the call stays late-bound, as the unit compiled it.
pub struct UnitDeclarationRecompileGuard(bool);

impl UnitDeclarationRecompileGuard {
    pub fn enter() -> Self {
        Self(RECOMPILING_UNIT_DECLARATION.with(|cell| cell.replace(true)))
    }
}

impl Drop for UnitDeclarationRecompileGuard {
    fn drop(&mut self) {
        let previous = self.0;
        RECOMPILING_UNIT_DECLARATION.with(|cell| cell.set(previous));
    }
}

/// Whether a [`UnitDeclarationRecompileGuard`] span is open.
// Cost: O(1).
pub fn recompiling_unit_declaration() -> bool {
    RECOMPILING_UNIT_DECLARATION.with(Cell::get)
}

/// Marks the span in which a replayed slang action runs for the unit `file`.
pub struct ReplayUnitGuard(Option<Symbol>);

impl ReplayUnitGuard {
    pub fn enter(file: Option<Symbol>) -> Self {
        Self(REPLAY_UNIT.with(|cell| cell.replace(file)))
    }
}

impl Drop for ReplayUnitGuard {
    fn drop(&mut self) {
        let previous = self.0;
        REPLAY_UNIT.with(|cell| cell.set(previous));
    }
}

/// Marks the span in which a RakuAST tree is lowered and run as an `EVAL` unit.
pub struct TreeEvalGuard;

impl TreeEvalGuard {
    pub fn enter() -> Self {
        TREE_EVAL_DEPTH.with(|d| d.set(d.get() + 1));
        Self
    }
}

impl Drop for TreeEvalGuard {
    fn drop(&mut self) {
        TREE_EVAL_DEPTH.with(|d| d.set(d.get().saturating_sub(1)));
    }
}

/// Whether execution is inside EVAL of a RakuAST tree.
// Cost: O(1).
pub fn tree_eval_active() -> bool {
    TREE_EVAL_DEPTH.with(|depth| depth.get() != 0)
}

/// The unit a closure built by a RakuAST tree belongs to: the unit a slang
/// production is being replayed for. rakudo compiles such a tree into the
/// compilation unit that holds the production's text (`$*CU`), so the
/// operators that unit imported apply inside the closure, whichever module's
/// code (`Mold::Compiler.compile-block-expr`) asked for the tree to be built.
// Cost: O(1).
pub fn tree_closure_unit() -> Option<Symbol> {
    if !tree_eval_active() {
        return None;
    }
    REPLAY_UNIT.with(Cell::get)
}
