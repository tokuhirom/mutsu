//! A scope-isolating `do` block's declaration set, memoized per chunk (#19680).
//!
//! `DoBlockExpr` with isolation reverts the block's own declarations on exit.
//! The names come from a constant-pool array and the local slots from the
//! chunk's slot index, so both are pure functions of the chunk. A `given`
//! inside a hot loop or a recursive gather built them from strings on every
//! execution.

use super::CompiledCode;
use rustc_hash::FxHashMap;
use std::collections::HashSet;
use std::sync::{Arc, Mutex};

/// What a scope-isolating `do` block reverts: its declared names (exact
/// spelling for a lexical block, sigil-stripped otherwise) and the local slots
/// to save and restore.
#[derive(Debug, Default)]
pub(crate) struct DoBlockDecls {
    pub(crate) names: HashSet<String>,
    pub(crate) revert_slots: Box<[usize]>,
}

/// The memo itself. A clone of the chunk starts empty: the clone may be
/// patched before it runs, and a rebuild costs one execution.
#[derive(Debug, Default)]
pub(crate) struct DoBlockDeclsMemo(Mutex<FxHashMap<(u32, bool), Arc<DoBlockDecls>>>);

impl Clone for DoBlockDeclsMemo {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl CompiledCode {
    /// The [`DoBlockDecls`] of the block whose declarations are the constant
    /// at `decls_idx`, built by `build` the first time and shared after.
    // Cost: O(1) amortized (one locked map probe); the first call is `build`.
    pub(crate) fn do_block_decls(
        &self,
        decls_idx: u32,
        lexical: bool,
        build: impl FnOnce() -> DoBlockDecls,
    ) -> Arc<DoBlockDecls> {
        let key = (decls_idx, lexical);
        if let Some(found) = self.do_block_decls_memo.0.lock().unwrap().get(&key) {
            return Arc::clone(found);
        }
        let built = Arc::new(build());
        self.do_block_decls_memo
            .0
            .lock()
            .unwrap()
            .entry(key)
            .or_insert(built)
            .clone()
    }
}
