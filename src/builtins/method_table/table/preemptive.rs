//! Receiver-state interpreter rows that precede pure rows of the same name.

use super::super::table_const::PREEMPTIVE_MU_ARITIES;
use super::super::{Handler, MethodRow, RowFlags, collections};
use super::{NAMES, RowId, name_index, owner_rows_at, row};
use crate::symbol::Symbol;
use std::sync::OnceLock;

/// A declined interpreter row leaves the normal table lookup intact. The
/// compile-time arity mask skips the owner lookup for unrelated methods.
// Cost: O(m), m = owner rows named `method` at this arity.
pub(crate) fn preemptive_mu_row(method: Symbol, arity: usize) -> Option<RowId> {
    if arity >= 8
        || !name_index(method).is_some_and(|name| PREEMPTIVE_MU_ARITIES[name] & (1 << arity) != 0)
    {
        return None;
    }
    owner_rows_at(Symbol::intern("Mu"), method, arity)
        .find(|&id| row(id).flags.contains(RowFlags::PREEMPTS_PURE))
}

/// The `Any` receiver-state interpreter row, when one is declared. The name
/// index is built once from the standalone preemptive catalog.
// Cost: O(1) after one O(r log n) initialization, r = preemptive rows,
// n = registered method names.
pub(crate) fn preemptive_any_row(method: Symbol, arity: usize) -> Option<&'static MethodRow> {
    if arity != 0 {
        return None;
    }
    static IDS: OnceLock<Vec<u8>> = OnceLock::new();
    let ids = IDS.get_or_init(|| {
        let mut ids = vec![u8::MAX; NAMES.len()];
        for (id, row) in collections::ANY_PREEMPTIVE_ROWS.iter().enumerate() {
            if let Ok(name) = NAMES.binary_search(row.name) {
                ids[name] = id as u8;
            }
        }
        ids
    });
    let id = *ids.get(name_index(method)?)?;
    collections::ANY_PREEMPTIVE_ROWS.get(id as usize)
}

/// Call a standalone receiver-state row before the ordinary row table.
// Cost: O(1) plus the row handler.
pub(crate) fn invoke_preemptive_any_row(
    row: &MethodRow,
    interp: &mut crate::runtime::Interpreter,
    target: &crate::value::Value,
    args: &[crate::value::Value],
) -> Option<Result<crate::value::Value, crate::value::RuntimeError>> {
    let Handler::Interp(handler) = row.handler else {
        return None;
    };
    handler(interp, target, args, super::super::Named::NONE)
}
