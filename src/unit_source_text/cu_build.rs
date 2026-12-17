//! Build the compile-time unit from its original parse when available.

use super::{UNITS, Value, active_index, parse_time_cu, tree_fingerprint};
use crate::value::ItemValueExt;
use std::rc::Rc;

/// Convert the original tree when it retains enough syntax for a RakuAST
/// view. Parse-time effects can replace syntax with executable values, so
/// those units still use the existing source conversion.
// TODO: Preserve both syntax and executable values at parse-time effect sites
// so all source units can use their original tree without replay (#17558).
// Cost: O(n * d), n = tree nodes, d = scope depth; replay adds parse cost.
pub(super) fn parsed_compunit_or_replay(
    source: &str,
    stmts: Vec<crate::ast::Stmt>,
    docs: Vec<crate::decl_doc::DocComment>,
    records: Rc<crate::slang_replay::Records>,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) -> Option<Value> {
    (crate::rakuast::compile_time_compunit_of_stmts(source, stmts, docs, imported, imported_type)
        .ok()
        .or_else(|| {
            (crate::slang_replay::replayed_compunit(source, records, imported, imported_type))
                .map(crate::rakuast::Item::from)
        }))
    .map(|i| i.to_value())
}

/// `$*CU`: the innermost unit still in its compile phase as a
/// `RakuAST::CompUnit`, built on first use. `None` outside a compile phase or
/// when the source does not convert.
// Cost: O(n * d) on the first read, O(1) after; n = unit tree size,
// d = scope depth (or source parse cost when no original tree is held).
pub(crate) fn compile_time_cu(
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) -> Option<Value> {
    enum Step {
        Built(Value),
        Parsed(
            Rc<str>,
            Vec<crate::ast::Stmt>,
            Vec<crate::decl_doc::DocComment>,
            Rc<crate::slang_replay::Records>,
        ),
        Build(Rc<str>, Rc<crate::slang_replay::Records>),
        BuildTree(Value),
    }
    let mut pending = None;
    let step = UNITS.with(|units| {
        let units = units.borrow();
        let unit = active_index(&units)
            .and_then(|i| units.get(i))
            .filter(|unit| !unit.compiled)?;
        if unit.cu_pending {
            pending = unit.cu.clone();
        }
        // A pending `$*CU` is built like none, then filled.
        let built = unit.cu.as_ref().filter(|_| !unit.cu_pending);
        Some(match (built, &unit.tree) {
            (Some(cu), _) => Step::Built(cu.clone()),
            (None, Some(tree)) => Step::BuildTree(tree.clone()),
            (None, None) => match super::parsed::unit_parsed(unit) {
                Some((stmts, docs)) => {
                    Step::Parsed(unit.source.clone(), stmts, docs, unit.slang_records.clone())
                }
                None => Step::Build(unit.source.clone(), unit.slang_records.clone()),
            },
        })
    })?;
    let full = match step {
        Step::Built(cu) => return Some(cu),
        Step::BuildTree(tree) => crate::rakuast::compunit_of_tree(
            &crate::rakuast::Item::from_value(tree),
            imported,
            imported_type,
        ),
        Step::Build(source, records) => crate::rakuast::Item::from(
            crate::slang_replay::replayed_compunit(&source, records, imported, imported_type)?,
        ),
        Step::Parsed(source, stmts, docs, records) => crate::rakuast::Item::from(
            parsed_compunit_or_replay(&source, stmts, docs, records, imported, imported_type)?,
        ),
    };
    let cu = parse_time_cu::fill(pending, super::strip_cli_uses(full.to_value()));
    let fingerprint = tree_fingerprint(&cu);
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        if let Some(unit) = active_index(&units).and_then(|i| units.get_mut(i)) {
            unit.cu = Some(cu.clone());
            unit.cu_pending = false;
            unit.check_baseline = Some(fingerprint);
        }
    });
    Some(cu)
}
