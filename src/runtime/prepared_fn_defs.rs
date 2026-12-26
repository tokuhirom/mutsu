//! The definitions derived from `sub` declarations, kept so that a declaration
//! that runs again does not derive its own again.

use crate::ast::FunctionDef;
use crate::symbol::Symbol;
use crate::value::FunctionDefHostExt;
use std::sync::Arc;

/// The derived definitions of single `sub`s.
#[derive(Default)]
pub(crate) struct PreparedFnDefs {
    /// The last one derived under each `package::name`, with the fingerprint
    /// of its declaration.
    latest: rustc_hash::FxHashMap<Symbol, (u64, Arc<FunctionDef>)>,
    /// Those another declaration of the same name took the place of although
    /// a `BEGIN` had mixed a role into them or wrapped them. Every clone of
    /// the routine starts from that state (#24456), which a definition derived
    /// again would not have.
    altered: rustc_hash::FxHashMap<(Symbol, u64), Arc<FunctionDef>>,
}

impl PreparedFnDefs {
    /// The definition the declaration with fingerprint `fp` left under `name`,
    /// when it was the last one of that name.
    // Cost: O(1).
    pub(crate) fn latest(&self, name: Symbol, fp: u64) -> Option<&Arc<FunctionDef>> {
        let (latest_fp, def) = self.latest.get(&name)?;
        (*latest_fp == fp).then_some(def)
    }

    /// Keep `def` as what the declaration with fingerprint `fp` derived.
    // Cost: O(1).
    pub(crate) fn keep(&mut self, name: Symbol, fp: u64, def: Arc<FunctionDef>) {
        if let Some((old_fp, old)) = self.latest.insert(name, (fp, def))
            && old_fp != fp
            && is_altered(&old)
        {
            self.altered.insert((name, old_fp), old);
        }
    }

    /// The definition an earlier run of the declaration with fingerprint `fp`
    /// derived, when the routine was altered since.
    // Cost: O(1).
    pub(crate) fn altered(&self, name: Symbol, fp: u64) -> Option<&Arc<FunctionDef>> {
        self.altered
            .get(&(name, fp))
            .or_else(|| self.latest(name, fp))
            .filter(|def| is_altered(def))
    }
}

/// Whether the routine of `def` holds a role or a wrap.
// Cost: O(1).
fn is_altered(def: &FunctionDef) -> bool {
    let cell = def.routine_cell();
    cell.has_wrappers() || cell.get().is_some()
}
