//! A unit-level routine never sees a mainline block's routine (ADR-20766,
//! #21848).
//!
//! A routine a mainline block declares is registered in the flat routine
//! registry under the same key as a unit-level routine of that name, for the
//! block's lifetime, so a unit-level routine called from inside the block
//! resolved its free `h()` to the block's `h`:
//!
//! ```raku
//! sub h {"top"}; sub f { h() }; { my $x = "inner"; my sub h { $x }; say f() }   # rakudo: top
//! ```
//!
//! A closed routine of the block is a frame lexical and registers nothing
//! (`compiler/block_lexical_routines.rs`). Every other one (it reads a block
//! variable, holds `state`, is read as `&h`, the block runs `EVAL`, ...)
//! keeps the registry form, with its captures and wraps. For those, the
//! registration over a unit-level routine is recorded here with the unit's
//! definition it replaced. While such a record is live, a call into a
//! unit-level routine (declared at the unit's top level, so its lexical outer
//! is the unit) installs the unit's definitions for its body, and its return
//! puts the block's back: the unit-level routine resolves `h` in the unit's
//! scope by every path (a call, `&h`, `EVAL`), as its static outer says.
//! Code declared in the block keeps the block's routine.
//!
//! The records are empty unless a mainline block shadows a unit-level
//! routine, so a call pays one emptiness test.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use std::sync::Arc;

/// One mainline block registration over a unit-level routine's key.
#[derive(Clone)]
pub(crate) struct BlockRoutineShadow {
    key: Symbol,
    /// The routine's base name, for the resolution caches.
    base: Symbol,
    /// The block's definition.
    block_def: Arc<FunctionDef>,
    /// The unit's definition it replaced.
    unit_def: Arc<FunctionDef>,
}

/// What [`Interpreter::enter_routine_view`] changed, for
/// [`Interpreter::leave_routine_view`].
#[derive(Default)]
pub(crate) struct RoutineViewSave {
    /// The unit view's state before the call, when the call changed it.
    previous: Option<bool>,
}

impl Interpreter {
    /// Whether `code` is a unit-level routine body: declared at its
    /// compilation unit's top level, outside every block and routine.
    // Cost: O(1).
    #[inline]
    fn is_unit_level_routine(code: &crate::opcode::CompiledCode) -> bool {
        code.outer_is_unit && !code.declared_in_block && !code.declared_in_routine
    }

    /// Note, before `key` is registered by a mainline block, the unit-level
    /// definition the registration replaces; [`Self::note_block_routine_installed`]
    /// completes the record.
    // Cost: O(1).
    pub(crate) fn block_routine_shadowed_def(&self, key: Symbol) -> Option<Arc<FunctionDef>> {
        if self.lexicals.unit_routine_view {
            return None;
        }
        // A key a live record already shadows keeps the unit's definition
        // that record holds (a nested block declaring the routine again).
        if let Some(rec) = self
            .lexicals
            .block_routine_shadows
            .iter()
            .find(|r| r.key == key)
        {
            return Some(rec.unit_def.clone());
        }
        let def = self.types.routines().function_def(key)?;
        def.compiled_fn()
            .is_some_and(|cf| Self::is_unit_level_routine(&cf.code))
            .then_some(def)
    }

    /// Record that a mainline block installed its definition under `key`
    /// over the unit's `unit_def`.
    // Cost: O(1).
    pub(crate) fn note_block_routine_installed(
        &mut self,
        key: Symbol,
        base: Symbol,
        unit_def: Arc<FunctionDef>,
    ) {
        let Some(block_def) = self.types.routines().function_def(key) else {
            return;
        };
        // A routine whose own body is unit-level is no block's routine: a
        // `module N { sub g ... }` body registers its subs again at run time
        // over the earlier registration of the same declaration, and taking
        // that for a shadow made every unit-level call see the earlier,
        // pre-trait definition (a trait's `.wrap`, NativeCall's `is native`).
        if Arc::ptr_eq(&block_def, &unit_def)
            || block_def
                .compiled_fn()
                .is_some_and(|cf| Self::is_unit_level_routine(&cf.code))
        {
            return;
        }
        let shadows = &mut self.lexicals.block_routine_shadows;
        if let Some(rec) = shadows.iter().rev().find(|r| r.key == key)
            && Arc::ptr_eq(&rec.block_def, &block_def)
        {
            return;
        }
        shadows.push(BlockRoutineShadow {
            key,
            base,
            block_def,
            unit_def,
        });
    }

    /// Drop the records whose block definition is no longer installed: the
    /// block exited and its registry restore gave the key back.
    // Cost: O(s), s = live records (usually 0).
    pub(crate) fn prune_block_routine_shadows(&mut self) {
        if self.lexicals.block_routine_shadows.is_empty() || self.lexicals.unit_routine_view {
            return;
        }
        let live: Vec<bool> = {
            let routines = self.types.routines();
            self.lexicals
                .block_routine_shadows
                .iter()
                .map(|r| {
                    routines
                        .functions
                        .get(&r.key)
                        .is_some_and(|d| Arc::ptr_eq(d, &r.block_def))
                })
                .collect()
        };
        let mut it = live.into_iter();
        self.lexicals
            .block_routine_shadows
            .retain(|_| it.next().unwrap_or(false));
    }

    /// Enter the registry view the routine running `code` sees: the unit's
    /// definitions for a unit-level routine while a mainline block shadows
    /// one, else the registry as it stands.
    // Cost: O(1) when no mainline block shadows a unit-level routine;
    // otherwise O(s) on a change of view, s = live records.
    #[inline]
    pub(crate) fn enter_routine_view(
        &mut self,
        code: &crate::opcode::CompiledCode,
    ) -> RoutineViewSave {
        if self.lexicals.block_routine_shadows.is_empty() {
            return RoutineViewSave::default();
        }
        self.enter_routine_view_outlined(Self::is_unit_level_routine(code))
    }

    #[inline(never)]
    fn enter_routine_view_outlined(&mut self, unit: bool) -> RoutineViewSave {
        let previous = self.lexicals.unit_routine_view;
        if previous == unit {
            return RoutineViewSave::default();
        }
        self.set_unit_routine_view(unit);
        RoutineViewSave {
            previous: Some(previous),
        }
    }

    /// Restore the view [`Self::enter_routine_view`] changed.
    // Cost: O(1), or O(s) when the call changed the view.
    #[inline]
    pub(crate) fn leave_routine_view(&mut self, saved: RoutineViewSave) {
        if let Some(previous) = saved.previous
            && previous != self.lexicals.unit_routine_view
        {
            self.set_unit_routine_view(previous);
        }
    }

    /// Install the unit's definitions (`unit`) or the blocks' (`!unit`) for
    /// every live record.
    // Cost: O(s), s = live records.
    fn set_unit_routine_view(&mut self, unit: bool) {
        let records = self.lexicals.block_routine_shadows.clone();
        let mut bases = Vec::with_capacity(records.len());
        {
            let mut routines = self.types.routines_mut();
            // The outermost record of a key holds the unit's definition, the
            // innermost the live block's.
            let mut done: Vec<Symbol> = Vec::new();
            let iter: Box<dyn Iterator<Item = &BlockRoutineShadow>> = if unit {
                Box::new(records.iter())
            } else {
                Box::new(records.iter().rev())
            };
            for rec in iter {
                if done.contains(&rec.key) {
                    continue;
                }
                done.push(rec.key);
                let def = if unit {
                    rec.unit_def.clone()
                } else {
                    rec.block_def.clone()
                };
                routines.install_function(rec.key, def);
                bases.push(rec.base);
            }
        }
        self.lexicals.unit_routine_view = unit;
        self.invalidate_fn_resolution_for_keys(bases);
    }
}
