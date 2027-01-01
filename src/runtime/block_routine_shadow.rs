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
//! A block's `multi` candidate takes a key of its own beside the unit's
//! candidates of the family; its record has no unit definition, and the unit
//! view removes the key, so a unit-level routine dispatches over the unit's
//! candidates only (#22076).
//!
//! A block's plain `sub` over a family the unit declares candidates of takes
//! the candidates out of the registry; each has a record with no block
//! definition, and the unit view puts it back.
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
    /// The block's definition; `None` for a candidate of the unit's that the
    /// block's plain routine of the name hides.
    block_def: Option<Arc<FunctionDef>>,
    /// The unit's definition it replaced; `None` for a key the unit never
    /// had (a block's `multi` candidate, keyed apart from the unit's
    /// candidates of the same family), which the unit view removes.
    unit_def: Option<Arc<FunctionDef>>,
}

impl BlockRoutineShadow {
    /// Whether `def` is the block's definition.
    // Cost: O(1).
    fn installed(&self, def: &Arc<FunctionDef>) -> bool {
        self.block_def
            .as_ref()
            .is_some_and(|own| Arc::ptr_eq(own, def))
    }
}

/// What [`Interpreter::enter_routine_view`] changed, for
/// [`Interpreter::leave_routine_view`].
#[derive(Default)]
pub(crate) struct RoutineViewSave {
    /// The unit view's state before the call, when the call changed it.
    previous: Option<bool>,
}

impl crate::runtime::lexical_state::LexicalState {
    /// Whether a live mainline block shadows a unit-level routine or extends
    /// its `multi` family.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_block_routine_shadows(&self) -> bool {
        !self.block_routine_shadows.is_empty()
    }
}

impl Interpreter {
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
            return rec.unit_def.clone();
        }
        let def = self.types.routines().function_def(key)?;
        def.compiled_fn()
            .is_some_and(|cf| is_unit_level_routine(&cf.code))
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
                .is_some_and(|cf| is_unit_level_routine(&cf.code))
        {
            return;
        }
        let shadows = &mut self.lexicals.block_routine_shadows;
        if let Some(rec) = shadows.iter().rev().find(|r| r.key == key)
            && rec.installed(&block_def)
        {
            return;
        }
        shadows.push(BlockRoutineShadow {
            key,
            base,
            block_def: Some(block_def),
            unit_def: Some(unit_def),
        });
    }

    /// Record the candidate keys a mainline block's `multi` declaration
    /// installed, so a unit-level routine's view leaves them out: a
    /// unit-level routine dispatches over the unit's candidates only, as its
    /// static outer says (#22076). `before` is the family's keys and
    /// definitions as the registration found them: a key it held keeps that
    /// definition in the unit view.
    // Cost: O(k), k = installed keys (usually 1).
    pub(crate) fn note_block_multi_installed(
        &mut self,
        keys: &[Symbol],
        base: Symbol,
        before: &[(Symbol, Arc<FunctionDef>)],
    ) {
        // Only a family the unit declares candidates of: a package body's
        // own family (`module N { multi f ... }`) shadows nothing.
        if self.lexicals.unit_routine_view
            || !before.iter().any(|(_, d)| {
                d.compiled_fn()
                    .is_some_and(|cf| is_unit_level_routine(&cf.code))
            })
        {
            return;
        }
        for key in keys {
            let prior = before
                .iter()
                .find(|(k, _)| k == key)
                .map(|(_, d)| d.clone());
            if prior.as_ref().is_some_and(|d| {
                !d.compiled_fn()
                    .is_some_and(|cf| is_unit_level_routine(&cf.code))
            }) {
                continue;
            }
            let Some(block_def) = self.types.routines().function_def(*key) else {
                continue;
            };
            if prior.as_ref().is_some_and(|d| Arc::ptr_eq(d, &block_def))
                || block_def
                    .compiled_fn()
                    .is_some_and(|cf| is_unit_level_routine(&cf.code))
            {
                continue;
            }
            let shadows = &mut self.lexicals.block_routine_shadows;
            if shadows
                .iter()
                .any(|r| r.key == *key && r.installed(&block_def))
            {
                continue;
            }
            shadows.push(BlockRoutineShadow {
                key: *key,
                base,
                block_def: Some(block_def),
                unit_def: prior,
            });
        }
    }

    /// Record that a mainline block's plain routine `key` took the place of
    /// the unit's candidates of the name: `before` is the family's keys and
    /// definitions as the registration found them.
    // Cost: O(k * s), k = candidates of the family, s = live records.
    pub(crate) fn note_block_routine_over_family(
        &mut self,
        key: Symbol,
        base: Symbol,
        before: &[(Symbol, Arc<FunctionDef>)],
    ) {
        let of_unit = |def: &Arc<FunctionDef>| {
            def.compiled_fn()
                .is_some_and(|cf| is_unit_level_routine(&cf.code))
        };
        let routines = self.types.routines();
        let hidden: Vec<_> = before
            .iter()
            .filter(|(k, def)| of_unit(def) && routines.function_def(*k).is_none())
            .map(|(k, def)| (*k, None, Some(def.clone())))
            .collect();
        let own = routines.function_def(key).filter(|def| !of_unit(def));
        drop(routines);
        // A family that is still installed is not hidden. The registration in
        // sequence replaces the definition that the one ahead of the block
        // recorded.
        let shadows = &mut self.lexicals.block_routine_shadows;
        let hides = !hidden.is_empty()
            || shadows
                .iter()
                .any(|r| r.base == base && r.block_def.is_none());
        let Some(own) = own.filter(|_| hides) else {
            return;
        };
        for (key, block_def, unit_def) in std::iter::once((key, Some(own), None)).chain(hidden) {
            let known = shadows.iter().any(|r| {
                r.key == key
                    && match &block_def {
                        Some(def) => r.installed(def),
                        None => r.block_def.is_none(),
                    }
            });
            if !known {
                shadows.push(BlockRoutineShadow {
                    key,
                    base,
                    block_def,
                    unit_def,
                });
            }
        }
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
                    // What is deferred is no block's definition.
                    match routines.functions.get_materialized(r.key) {
                        Some(def) => r.installed(def),
                        None => r.block_def.is_none(),
                    }
                })
                .collect()
        };
        let mut it = live.into_iter();
        self.lexicals
            .block_routine_shadows
            .retain(|_| it.next().unwrap_or(false));
    }

    /// Whether a live block's `multi` joined a family of the running module,
    /// which the block imported (`share_block_family_with`, #23099): the
    /// module's own calls see the block's candidate, so its routines keep the
    /// block view.
    // Cost: O(1) for the main script's code; else O(s * j), s = live records,
    // j = joined families.
    fn block_joined_running_unit(&self) -> bool {
        let unit = self.current_unit;
        let joined = &self.lexicals.block_joined_families;
        !joined.is_empty()
            && unit != crate::runtime::main_unit()
            && self
                .lexicals
                .block_routine_shadows
                .iter()
                .any(|rec| rec.unit_def.is_none() && joined.contains(&(rec.base, unit)))
    }

    /// Enter the registry view the routine running `code` sees: the unit's
    /// definitions for a unit-level routine while a mainline block shadows
    /// one, else the registry as it stands. The caller has entered the
    /// routine's compilation unit (`enter_compilation_unit`).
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
        let unit = is_unit_level_routine(code) && !self.block_joined_running_unit();
        self.enter_routine_view_outlined(unit)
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

    /// Run `f`, which adds registry rows, with the blocks' definitions
    /// installed. A unit-level routine that extends a block's family
    /// (`sub push-multi($t, $r) { $t.add_dispatchee($r) }`) runs in the unit
    /// view, where the block's candidates are out of the registry: a row added
    /// there takes the key of a hidden candidate and is overwritten when the
    /// routine returns (#23079).
    // Cost: O(1) + `f` in the block view; O(s) more in the unit view.
    pub(crate) fn with_block_routine_view<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let unit = self.lexicals.unit_routine_view;
        if unit {
            self.set_unit_routine_view(false);
        }
        let result = f(self);
        if unit {
            self.set_unit_routine_view(true);
        }
        result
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
                match if unit { &rec.unit_def } else { &rec.block_def } {
                    Some(def) => routines.install_function(rec.key, def.clone()),
                    None => {
                        routines.functions_mut().remove(&rec.key);
                    }
                }
                bases.push(rec.base);
            }
        }
        self.lexicals.unit_routine_view = unit;
        self.invalidate_fn_resolution_for_keys(bases);
    }
}

/// Whether `code` is a unit-level routine body: declared at its
/// compilation unit's top level, outside every block and routine.
// Cost: O(1).
#[inline]
pub(crate) fn is_unit_level_routine(code: &crate::opcode::CompiledCode) -> bool {
    code.outer_is_unit && !code.declared_in_block && !code.declared_in_routine
}
