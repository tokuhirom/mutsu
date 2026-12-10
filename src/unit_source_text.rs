//! The source text of the compilation unit being compiled, for `$*CU`.
//!
//! Rakudo's `$*CU` is the `RakuAST::CompUnit` of the unit under compilation,
//! visible to BEGIN blocks and to what `use` runs at compile time (an `EXPORT`
//! sub reaches the *importing* unit through it); at run time it is a Failure.
//! The parser publishes its original tree before frontend lowering, so `$*CU`
//! can convert that tree without parsing the source again when its syntax is
//! still representable. Other units use the source conversion. Shaped like
//! [`crate::unit_source_file`]: a thread-local stack, a guard per unit.

use crate::value::{Value, ValueView};
use std::cell::RefCell;
use std::rc::Rc;

mod cu_build;
mod parse_time_cu;
mod parsed;
pub(crate) use cu_build::compile_time_cu;
pub(crate) use parse_time_cu::{
    UnitParseGuard, fill_pending_cu, parse_time_cu, refresh_cu_resolution,
};
pub(crate) use parsed::{capturing_program_syntax, publish_parsed_unit};

pub(crate) struct Unit {
    pub(crate) source: Rc<str>,
    /// The original, unfinalized parser tree, retained for `$*CU` conversion.
    parsed: Option<(Vec<crate::ast::Stmt>, Vec<crate::decl_doc::DocComment>)>,
    /// The tree of a unit that is an EVAL'd RakuAST (it has no source text):
    /// `$*CU` is this tree wrapped as a `CompUnit`.
    tree: Option<Value>,
    /// The unit's compile phase is over (its BEGIN prologue has run).
    pub(crate) compiled: bool,
    cu: Option<Value>,
    /// `cu` is the pending CompUnit a parse-time `BEGIN` read (#20242),
    /// which the first read after the parse fills (`parse_time_cu`).
    cu_pending: bool,
    /// The unit's own parse is running (`UnitParseGuard`).
    parsing: bool,
    /// This program parse has no `-M` preloads that could alter source syntax.
    capture_allowed: bool,
    /// Closures `$*CU.add-check-code` queued, each with the `CompUnit` it was
    /// called on, for the unit's CHECK phase.
    check_code: Vec<(Value, Value)>,
    /// The raw list `nqp::getattr($cu, RakuAST::CompUnit, '$!check-phasers')`
    /// answers: closures pushed onto it run in the unit's CHECK phase, like
    /// `add-check-code` ones. Created on first read.
    check_phasers: Option<Value>,
    /// Exceptions `$*CU.add-sorry` / `add-worry` queued, reported when the
    /// unit's compile phase ends (`unit_diagnostics`).
    pub(crate) sorries: Vec<Value>,
    pub(crate) worries: Vec<Value>,
    /// A module's `sub EXPORT` is running for this unit: `$*CU` is the
    /// importing unit below it, not this one.
    in_export: bool,
    /// Routines the unit imported after `$*CU` was built, which the tree's
    /// calls of them resolve to now (`publish_late_imports`).
    late_imports: std::collections::HashSet<String>,
    /// The unit is the lowered, CHECK-rewritten tree of a unit whose check
    /// closures already ran: its own (second) `use` lines queue the same
    /// closures again, which must not rewrite the tree twice.
    rewritten: bool,
    /// The fingerprint of `$*CU` as the unit's CHECK phase found it: taken
    /// when its BEGIN prologue ends, or when the tree is built after that. A
    /// tree that differs from it at the end of the CHECK phase was rewritten
    /// by a CHECK phaser or check closure (#17501).
    check_baseline: Option<u64>,
    /// The unit is a module file being loaded (`mark_module_unit`): a `$*CU`
    /// its CHECK phase rewrote restarts the module's load from that tree
    /// (`request_module_restart`), not an EVAL inside the module.
    module_file: bool,
    /// The rewritten tree the module's load restarts from (#17886).
    restart_tree: Option<Value>,
    /// Slang answers for a source conversion when no original parse is held.
    slang_records: Rc<crate::slang_replay::Records>,
    /// The unit is a `Str.AST` source: a `use` hook its parse runs keeps
    /// nothing, as `EVAL` of the tree runs it again (`parse_is_for_ast`), so
    /// check code a module's `sub EXPORT` queues on it is dropped (#20953).
    hooks_keep_nothing: bool,
}

thread_local! {
    /// The next [`UnitSourceTextGuard::enter_tree`] is the restart of a unit
    /// whose CHECK phase rewrote `$*CU` ([`mark_next_tree_rewritten`]).
    static NEXT_TREE_REWRITTEN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    pub(crate) static UNITS: RefCell<Vec<Unit>> = const { RefCell::new(Vec::new()) };
}

/// Publishes a unit's source for the lifetime of the guard.
pub(crate) struct UnitSourceTextGuard;

impl UnitSourceTextGuard {
    // Cost: O(n) to copy the source, n = source length.
    pub(crate) fn enter(source: &str) -> Self {
        UNITS.with(|units| {
            units.borrow_mut().push(Unit {
                source: Rc::from(source),
                parsed: None,
                tree: None,
                compiled: false,
                cu: None,
                cu_pending: false,
                parsing: false,
                capture_allowed: false,
                check_code: Vec::new(),
                check_phasers: None,
                sorries: Vec::new(),
                worries: Vec::new(),
                in_export: false,
                late_imports: std::collections::HashSet::new(),
                rewritten: false,
                check_baseline: None,
                module_file: false,
                restart_tree: None,
                slang_records: Rc::default(),
                hooks_keep_nothing: false,
            });
        });
        Self
    }
}

impl UnitSourceTextGuard {
    /// Publishes an EVAL'd RakuAST tree as the unit being compiled.
    // Cost: O(1).
    pub(crate) fn enter_tree(tree: Value) -> Self {
        let guard = Self::enter("");
        let rewritten = NEXT_TREE_REWRITTEN.with(|flag| flag.replace(false));
        UNITS.with(|units| {
            if let Some(unit) = units.borrow_mut().last_mut() {
                unit.tree = Some(tree);
                unit.rewritten = rewritten;
            }
        });
        guard
    }
}

/// The innermost unit, compiled from source text, now has the tree its parse
/// produced: `$*CU` is built from (or a pending one filled with) `tree`. A
/// `Str.AST` unit's CHECK phase reads it so (ADR-18342 D6, #20953).
// Cost: O(1).
pub(crate) fn set_unit_tree(tree: Value) {
    UNITS.with(|units| {
        if let Some(unit) = units.borrow_mut().last_mut() {
            unit.tree = Some(tree);
        }
    });
}

impl Drop for UnitSourceTextGuard {
    fn drop(&mut self) {
        UNITS.with(|units| {
            units.borrow_mut().pop();
        });
    }
}

/// The source text of the innermost unit being compiled.
// Cost: O(1).
pub(crate) fn innermost_source() -> Option<Rc<str>> {
    UNITS.with(|units| units.borrow().last().map(|unit| unit.source.clone()))
}

/// The slang records of the innermost unit while it compiles from source text.
// Cost: O(1).
pub(crate) fn innermost_slang_records() -> Option<Rc<crate::slang_replay::Records>> {
    UNITS.with(|units| {
        let units = units.borrow();
        let unit = units.last().filter(|u| !u.compiled && u.tree.is_none())?;
        Some(unit.slang_records.clone())
    })
}

/// The unit `$*CU` names: the innermost one not running a `sub EXPORT` of its
/// own (that one runs on behalf of the unit importing it).
pub(crate) fn active_index(units: &[Unit]) -> Option<usize> {
    units.iter().rposition(|unit| !unit.in_export)
}

/// While alive, the innermost unit is running its `sub EXPORT`, so `$*CU` and
/// `add-check-code` address the unit that imports it.
pub(crate) struct ExportPhaseGuard(Option<usize>);

impl ExportPhaseGuard {
    // Cost: O(1).
    pub(crate) fn enter() -> Self {
        UNITS.with(|units| {
            let mut units = units.borrow_mut();
            let index = units.len().checked_sub(1);
            if let Some(unit) = index.and_then(|i| units.get_mut(i)) {
                unit.in_export = true;
            }
            Self(index)
        })
    }
}

impl Drop for ExportPhaseGuard {
    fn drop(&mut self) {
        UNITS.with(|units| {
            let mut units = units.borrow_mut();
            if let Some(unit) = self.0.and_then(|i| units.get_mut(i)) {
                unit.in_export = false;
            }
        });
    }
}

/// While alive, the active unit counts as in its compile phase again. A
/// block-scoped `use` re-runs its module's `sub EXPORT` when the block runs
/// (`rerun_module_export`), after the unit's compile phase ended; in rakudo
/// that `use` runs at compile time, so the hook still sees `$*CU` (#15371).
pub(crate) struct ReopenCompilePhaseGuard(Option<(usize, bool)>);

impl ReopenCompilePhaseGuard {
    // Cost: O(u), u = units on the stack.
    pub(crate) fn enter() -> Self {
        UNITS.with(|units| {
            let mut units = units.borrow_mut();
            let index = active_index(&units);
            Self(index.and_then(|i| {
                let unit = units.get_mut(i)?;
                let was = unit.compiled;
                unit.compiled = false;
                Some((i, was))
            }))
        })
    }
}

impl Drop for ReopenCompilePhaseGuard {
    fn drop(&mut self) {
        UNITS.with(|units| {
            let mut units = units.borrow_mut();
            if let Some((i, was)) = self.0
                && let Some(unit) = units.get_mut(i)
            {
                unit.compiled = was;
            }
        });
    }
}

/// Whether code queued now on the unit at `index` comes from a module's
/// `sub EXPORT` (a unit above it runs one) whose run that unit keeps nothing
/// of (`Unit::hooks_keep_nothing`).
// Cost: O(1).
fn queued_by_kept_nothing_hook(units: &[Unit], index: usize) -> bool {
    index + 1 < units.len() && units[index].hooks_keep_nothing
}

/// Marks the innermost unit as a `Str.AST` source (`Unit::hooks_keep_nothing`).
// Cost: O(1).
pub(crate) fn mark_ast_source_unit() {
    UNITS.with(|units| {
        if let Some(unit) = units.borrow_mut().last_mut() {
            unit.hooks_keep_nothing = true;
        }
    });
}

/// `$cu.add-check-code($code)`: queue `code` on the innermost unit still in
/// its compile phase, to run (with no arguments) at its CHECK phase.
// Cost: O(1) amortized.
pub(crate) fn add_check_code(cu: Value, code: Value) {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let index = active_index(&units).filter(|&i| !queued_by_kept_nothing_hook(&units, i));
        // A unit that finished compiling never runs it, and rakudo does not
        // refuse the call either.
        if let Some(unit) = index
            .and_then(|i| units.get_mut(i))
            .filter(|unit| !unit.compiled)
        {
            unit.check_code.push((code, cu));
        }
    });
}

/// `$!check-phasers` of `$*CU`: the raw list of the innermost unit still in
/// its compile phase, whose closures run with the unit's check code.
/// `None` outside a compile phase.
// Cost: O(1) amortized.
pub(crate) fn check_phasers_list() -> Option<Value> {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let index = active_index(&units);
        if index.is_some_and(|i| queued_by_kept_nothing_hook(&units, i)) {
            // A list nothing runs: what is pushed onto it is dropped.
            return Some(Value::vm_array(Vec::new()));
        }
        let unit = index
            .and_then(|i| units.get_mut(i))
            .filter(|unit| !unit.compiled)?;
        Some(
            unit.check_phasers
                .get_or_insert_with(|| Value::vm_array(Vec::new()))
                .clone(),
        )
    })
}

/// Whether the innermost unit has check code queued: a `BEGIN` its parse ran
/// called `$*CU.add-check-code` (or pushed onto `$!check-phasers`), so its
/// compile phase ends with running it even when no prologue or CHECK phaser
/// is left to mark that end.
// Cost: O(1).
pub(crate) fn has_queued_check_code() -> bool {
    UNITS.with(|units| {
        units
            .borrow()
            .last()
            .is_some_and(|unit| !unit.check_code.is_empty() || unit.check_phasers.is_some())
    })
}

/// The check code queued on the innermost unit, in the order it runs (last
/// queued first, as CHECK phasers do), then the closures pushed onto its
/// `$!check-phasers` list; both queues are emptied.
// Cost: O(c), c = queued closures.
pub(crate) fn take_check_code() -> Vec<(Value, Value)> {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let Some(unit) = units.last_mut() else {
            return Vec::new();
        };
        let mut queued = std::mem::take(&mut unit.check_code);
        if unit.rewritten {
            unit.check_phasers = None;
            return Vec::new();
        }
        queued.reverse();
        if let Some(list) = unit.check_phasers.take()
            && let ValueView::Array(data, _) = list.view()
        {
            let cu = unit.cu.clone().unwrap_or(Value::NIL);
            queued.extend(
                data.as_slice()
                    .iter()
                    .rev()
                    .map(|closure| (closure.clone(), cu.clone())),
            );
        }
        queued
    })
}

/// Whether the unit compiling now is the restart of one whose CHECK phase
/// rewrote `$*CU`: its BEGIN and CHECK phasers ran in the first compile, so a
/// statement-form phaser body is skipped and its top-level `my` declarations
/// adopt the first compile's bindings (#17676/#17681).
// Cost: O(1).
pub(crate) fn active_unit_is_rewritten() -> bool {
    UNITS.with(|units| {
        let units = units.borrow();
        active_index(&units)
            .and_then(|i| units.get(i))
            .is_some_and(|unit| unit.rewritten && !unit.compiled)
    })
}

/// The innermost unit's compile phase is over: `$*CU` is a Failure from here on.
// Cost: O(1).
pub(crate) fn end_compile_phase() {
    UNITS.with(|units| {
        if let Some(unit) = units.borrow_mut().last_mut() {
            unit.compiled = true;
        }
    });
}

/// `f` applied to the active unit's `$*CU`, when it was built; never builds it.
// Cost: O(1) plus `f`.
pub(crate) fn with_active_cu<T>(f: impl FnOnce(&Value) -> Option<T>) -> Option<T> {
    UNITS.with(|units| {
        let units = units.borrow();
        let unit = active_index(&units).and_then(|i| units.get(i))?;
        f(unit.cu.as_ref()?)
    })
}

/// Before the unit's check code runs: record which calls of the trees the
/// queued closures were handed (`cus`) resolve to an imported routine by now.
/// Rakudo resolves in place before the CHECK phase; those trees are immutable,
/// so a call that found no import when its tree was built reads this set.
// Cost: O(n + u), n = nodes of the trees, u = their unresolved calls.
pub(crate) fn publish_late_imports<'a>(
    cus: impl Iterator<Item = &'a Value>,
    imported: &dyn Fn(&str) -> bool,
) {
    let mut names: Vec<String> = cus
        .flat_map(crate::rakuast::unresolved_call_names)
        .collect();
    names.sort();
    names.dedup();
    let late: std::collections::HashSet<String> =
        names.into_iter().filter(|name| imported(name)).collect();
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        if let Some(unit) = active_index(&units).and_then(|i| units.get_mut(i)) {
            unit.late_imports = late;
        }
    });
}

/// Whether the unit being compiled imported `name` after `$*CU` was built.
// Cost: O(1).
pub(crate) fn is_late_import(name: &str) -> bool {
    UNITS.with(|units| {
        let units = units.borrow();
        active_index(&units)
            .and_then(|i| units.get(i))
            .is_some_and(|unit| unit.late_imports.contains(name))
    })
}

/// The innermost unit is a module file being loaded.
// Cost: O(1).
pub(crate) fn mark_module_unit() {
    UNITS.with(|units| {
        if let Some(unit) = units.borrow_mut().last_mut() {
            unit.module_file = true;
        }
    });
}

/// When the innermost unit is a module file, hand it the tree its CHECK phase
/// rewrote: the loader restarts the module from it once the first run's
/// mainline has stopped (`take_module_restart`). False for any other unit,
/// which restarts in place.
// Cost: O(1).
pub(crate) fn request_module_restart(cu: &Value) -> bool {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        match units.last_mut() {
            Some(unit) if unit.module_file => {
                unit.restart_tree = Some(cu.clone());
                true
            }
            _ => false,
        }
    })
}

/// The tree a module's load restarts from, if its CHECK phase rewrote `$*CU`.
/// The unit compiles again, as the restart of a rewritten unit: its BEGIN and
/// CHECK phasers do not run a second time (`active_unit_is_rewritten`).
// Cost: O(1).
pub(crate) fn take_module_restart() -> Option<Value> {
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        let unit = units.last_mut()?;
        let tree = unit.restart_tree.take()?;
        unit.rewritten = true;
        unit.compiled = false;
        unit.tree = Some(tree.clone());
        Some(tree)
    })
}

/// The next EVAL'd tree is the restart of a unit whose CHECK phase rewrote its
/// `$*CU`: its check closures are not run again.
// Cost: O(1).
pub(crate) fn mark_next_tree_rewritten() {
    NEXT_TREE_REWRITTEN.with(|flag| flag.set(true));
}

/// The `$*CU` tree of the innermost unit when its CHECK phase changed it
/// (`check_baseline`): the tree the rest of the unit is to run from.
// Cost: O(n), n = nodes of the tree; O(1) when `$*CU` was never built.
pub(crate) fn rewritten_cu() -> Option<Value> {
    let (cu, baseline) = UNITS.with(|units| {
        let units = units.borrow();
        let unit = units.last()?;
        if unit.rewritten {
            return None;
        }
        Some((unit.cu.clone()?, unit.check_baseline?))
    })?;
    (tree_fingerprint(&cu) != baseline).then_some(cu)
}

/// A fingerprint of a `$*CU` tree, to tell whether the unit's check closures
/// changed it: its node classes, field names and leaf literals. A node's
/// metadata (its origin and resolution) takes no part, so a resolution whose
/// `compile-time-value` holds a closure is never rendered (#17501: rendering
/// one with `Debug` walked the closure's whole environment).
// Cost: O(n), n = nodes and leaves of the tree.
pub(crate) fn tree_fingerprint(cu: &Value) -> u64 {
    use std::hash::Hasher;
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    fingerprint_value(cu, &mut hasher);
    hasher.finish()
}

// Cost: O(n), n = nodes and leaves under `value`.
fn fingerprint_value(value: &Value, hasher: &mut impl std::hash::Hasher) {
    use crate::rakuast::RakuAstFieldValue;
    use std::hash::Hash;
    match value.view() {
        ValueView::RakuAst(node) => {
            std::mem::discriminant(&node.class).hash(hasher);
            node.fields.len().hash(hasher);
            for field in &node.fields {
                field.name.hash(hasher);
                match &field.value {
                    RakuAstFieldValue::Node(child) => fingerprint_value(child, hasher),
                    RakuAstFieldValue::List(items) => {
                        items.len().hash(hasher);
                        for item in items {
                            fingerprint_value(item, hasher);
                        }
                    }
                    RakuAstFieldValue::Adverb(name) => name.hash(hasher),
                }
            }
        }
        ValueView::Mixin(inner, _) => fingerprint_value(inner, hasher),
        ValueView::Int(i) => i.hash(hasher),
        ValueView::Num(n) => n.to_bits().hash(hasher),
        ValueView::Bool(b) => b.hash(hasher),
        ValueView::Str(s) => s.as_str().hash(hasher),
        // Any other leaf (a compile-time value a rewrite embedded) counts by
        // its kind: the nodes around it say where it changed.
        other => std::mem::discriminant(&other).hash(hasher),
    }
}

#[cfg(test)]
mod tests {
    use super::{UnitSourceTextGuard, compile_time_cu, publish_parsed_unit};

    #[test]
    fn original_parser_tree_supplies_cu_without_parsing_source_again() {
        let (stmts, _) = crate::parse_dispatch::parse_source_unfinalized("say 42;").unwrap();
        // This source cannot be parsed again. Its retained tree can still be
        // converted, which pins the path used after an executing unit parses.
        let source = "say 42;\nsay (";
        let _unit = UnitSourceTextGuard::enter(source);
        publish_parsed_unit(source, &stmts);
        assert!(compile_time_cu(&|_| false, &|_| false).is_some());
    }
}
