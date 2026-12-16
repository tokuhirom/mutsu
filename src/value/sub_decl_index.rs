//! Per-chunk index from a routine name to the chunk's sub-declaration plans
//! of that name (`CompiledCode::sub_decl_plans`).
//!
//! Several call paths ask whether the running chunk declares a routine of a
//! given name (a static-view call, a `&name` read, a lexical-sub capture). They
//! walked every plan of the chunk, which made a call from a unit with
//! thousands of `sub` declarations cost thousands of comparisons (#9170).
//!
//! The index is built on first use and is an optimization only: a cloned
//! chunk starts cold, and it is never encoded. It records the plan count it
//! was built for, so a reader can tell when plans were added afterwards and
//! fall back to the walk.

use std::sync::OnceLock;

use rustc_hash::FxHashMap;

use crate::symbol::Symbol;

/// The plan indices of each declared name, in declaration order.
#[derive(Debug)]
struct Built {
    plans: usize,
    /// Keyed by the name's interned id: an Fx hash of one word, where the
    /// std SipHash cost ~200 instructions on every by-name call of a chunk
    /// that declares routines (#7565).
    by_name: FxHashMap<Symbol, Box<[u32]>>,
}

/// One chunk's lazily built name index.
#[derive(Debug, Default)]
pub(crate) struct SubDeclNameIndex(OnceLock<Built>);

impl Clone for SubDeclNameIndex {
    /// A cloned chunk starts cold: the index is an optimization, not state.
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl SubDeclNameIndex {
    /// The plan indices named `name`, from `names` (the chunk's plan names
    /// in order), or `None` when the index was built for another plan count
    /// and the caller must walk the plans itself.
    // Cost: O(1) expected after the first call, which is O(p), p = plans.
    pub(crate) fn plans_named(
        &self,
        plan_count: usize,
        names: impl FnOnce() -> Vec<Symbol>,
        name: Symbol,
    ) -> Option<&[u32]> {
        let built = self.0.get_or_init(|| {
            let mut by_name: FxHashMap<Symbol, Vec<u32>> = FxHashMap::default();
            for (idx, sym) in names().into_iter().enumerate() {
                by_name.entry(sym).or_default().push(idx as u32);
            }
            Built {
                plans: plan_count,
                by_name: by_name
                    .into_iter()
                    .map(|(k, v)| (k, v.into_boxed_slice()))
                    .collect(),
            }
        });
        if built.plans != plan_count {
            return None;
        }
        Some(built.by_name.get(&name).map_or(&[], |v| &v[..]))
    }
}
