//! `$*CU` while the program's parse runs (ADR-20166, #20242).
//!
//! rakudo's `$*CU` is the compunit being built: a `BEGIN` the parse runs
//! reads it with an empty statement list, and the same object holds the
//! unit's statements once the parse ends, which its CHECK-time code (an
//! `add-check-code` closure) reads. The whole tree exists only after the parse.
//! A `BEGIN` the parse runs therefore gets a pending compunit; the first read
//! after the parse fills it in place, so every holder sees the finished unit.

use super::{UNITS, Unit, Value, active_index, tree_fingerprint};
use crate::value::ItemValueExt;
use std::rc::Rc;

/// Marks the innermost unit as being parsed while it lives: code that runs
/// meanwhile reads the unit's pending `$*CU` (see the module docs).
pub(crate) struct UnitParseGuard(Option<usize>);

impl UnitParseGuard {
    // Cost: O(1).
    pub(crate) fn enter(capture_allowed: bool) -> Self {
        Self(UNITS.with(|units| {
            let mut units = units.borrow_mut();
            let index = units.len().checked_sub(1)?;
            units[index].parsing = true;
            units[index].capture_allowed = capture_allowed;
            Some(index)
        }))
    }

    /// A module file's own parse of `source`: marks the innermost unit only
    /// when it is that module's unit (`mark_module_unit`), and allows it to
    /// retain its source-syntax tree. A parse with no unit of its own (a
    /// `require`, a repository load) marks nothing.
    // Cost: O(n), n = source length (one comparison).
    pub(crate) fn enter_module(source: &str) -> Self {
        Self(UNITS.with(|units| {
            let mut units = units.borrow_mut();
            let index = units.len().checked_sub(1)?;
            let unit = &mut units[index];
            if !unit.module_file || unit.compiled || unit.source.as_ref() != source {
                return None;
            }
            unit.parsing = true;
            unit.capture_allowed = true;
            Some(index)
        }))
    }
}

impl Drop for UnitParseGuard {
    fn drop(&mut self) {
        let Some(index) = self.0 else { return };
        UNITS.with(|units| {
            if let Some(unit) = units.borrow_mut().get_mut(index) {
                unit.parsing = false;
            }
        });
    }
}

/// The `$*CU` of the active unit while its own parse runs: the one it
/// already has, or a new pending one (see the module docs). `None` when no
/// unit is active or its parse is over.
// Cost: O(1).
pub(crate) fn parse_time_cu() -> Option<Value> {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let index = active_index(&units)?;
        let unit: &mut Unit = units
            .get_mut(index)
            .filter(|unit| unit.parsing && !unit.compiled)?;
        if let Some(cu) = &unit.cu {
            return Some(cu.clone());
        }
        let cu = crate::rakuast::pending_compunit(&unit.source);
        unit.cu = Some(cu.clone().to_value());
        unit.cu_pending = true;
        Some(cu.to_value())
    })
}

/// The unit's `$*CU` once its tree `full` is built: `pending`, filled with
/// `full` in place, when a parse-time `BEGIN` took one; `full` otherwise.
// Cost: O(f), f = the fields of `full`.
pub(super) fn fill(pending: Option<Value>, full: Value) -> Value {
    match pending {
        Some(pending) if pending.rakuast_fill_compunit(&full) => pending,
        _ => full,
    }
}

/// Before the unit's check code runs: fill the pending `$*CU` a parse-time
/// `BEGIN` kept, when nothing has read `$*CU` since the parse (a unit with no
/// BEGIN prologue, whose end refreshes it, and no CHECK phaser). A `$*CU`
/// already built is left as it is: a CHECK phaser may have rewritten it.
// Cost: O(1) unless pending; then as `refresh_cu_resolution`.
pub(crate) fn fill_pending_cu(
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) {
    let pending = UNITS.with(|units| {
        let units = units.borrow();
        active_index(&units)
            .and_then(|i| units.get(i))
            .is_some_and(|unit| unit.cu_pending)
    });
    if pending {
        refresh_cu_resolution(imported, imported_type);
    }
}

/// Before the unit's check code runs: build `$*CU` again when a module read it
/// before the unit's own `use` lines and slang productions had run, so the
/// types they brought (a class Qwiratry's `aggsub` minted) resolve in the tree
/// the check code reads. The check code has not run yet, so nothing it could
/// have changed is lost; the queues live in the unit, not in the tree.
// Cost: O(n * d), n = nodes of the tree, d = scope depth; O(1) when `$*CU` was never read.
pub(crate) fn refresh_cu_resolution(
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) {
    enum Source {
        Parsed(
            Rc<str>,
            Vec<crate::ast::Stmt>,
            Vec<crate::decl_doc::DocComment>,
            Rc<crate::slang_replay::Records>,
        ),
        Replay(Rc<str>, Rc<crate::slang_replay::Records>),
        Tree(Value),
    }
    let mut old = None;
    let source = UNITS.with(|units| {
        let units = units.borrow();
        let unit = active_index(&units).and_then(|i| units.get(i))?;
        if unit.cu.is_none() || unit.rewritten {
            return None;
        }
        // Only a pending `$*CU` is refilled in place; a built one is
        // replaced, as the CHECK rewrite detection expects.
        if unit.cu_pending {
            old = unit.cu.clone();
        }
        match &unit.tree {
            Some(tree) => Some(Source::Tree(tree.clone())),
            None => match super::parsed::unit_parsed(unit) {
                Some((stmts, docs)) => Some(Source::Parsed(
                    unit.source.clone(),
                    stmts,
                    docs,
                    unit.slang_records.clone(),
                )),
                None => Some(Source::Replay(
                    unit.source.clone(),
                    unit.slang_records.clone(),
                )),
            },
        }
    });
    let cu = match source {
        None => return,
        Some(Source::Tree(tree)) => Some(crate::rakuast::compunit_of_tree(
            &crate::rakuast::Item::from_value(tree),
            imported,
            imported_type,
        )),
        Some(Source::Replay(source, records)) => {
            (crate::slang_replay::replayed_compunit(&source, records, imported, imported_type))
                .map(crate::rakuast::Item::from)
        }
        Some(Source::Parsed(source, stmts, docs, records)) => {
            (super::cu_build::parsed_compunit_or_replay(
                &source,
                stmts,
                docs,
                records,
                imported,
                imported_type,
            ))
            .map(crate::rakuast::Item::from)
        }
    };
    if let Some(cu) = cu {
        // The pending `$*CU` a parse-time `BEGIN` kept is the one rebuilt.
        let cu = fill(old, super::strip_cli_uses(cu.to_value()));
        let fingerprint = tree_fingerprint(&cu);
        UNITS.with(|units| {
            let mut units = units.borrow_mut();
            if let Some(unit) = active_index(&units).and_then(|i| units.get_mut(i)) {
                unit.cu = Some(cu);
                unit.cu_pending = false;
                unit.check_baseline = Some(fingerprint);
            }
        });
    }
}
