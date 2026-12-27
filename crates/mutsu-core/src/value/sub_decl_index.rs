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

/// A routine name a chunk reads as `&name`, with the package of the
/// frame-lexical routine it denotes, if it does.
pub type CodeObjectName = (Symbol, Option<Symbol>);

/// One chunk's lazily built name index, whether any of its plans has a
/// static view (`CompiledSubDeclPlan::static_view_slots`), and the bare
/// routine names its ops call (`CompiledCode::bare_callee_names`) and take
/// as code objects (`CompiledCode::code_object_names`).
#[derive(Debug, Default)]
pub struct SubDeclNameIndex {
    by_name: OnceLock<Built>,
    static_view: OnceLock<(usize, bool)>,
    bare_callees: OnceLock<Box<[Symbol]>>,
    code_objects: OnceLock<Box<[CodeObjectName]>>,
}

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
    pub fn plans_named(
        &self,
        plan_count: usize,
        names: impl FnOnce() -> Vec<Symbol>,
        name: Symbol,
    ) -> Option<&[u32]> {
        let built = self.by_name.get_or_init(|| {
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

    /// Whether any of the chunk's `plan_count` plans has a static view, as
    /// `any` answers it. Static views are set at compile time only, so the
    /// answer is kept for as long as the plan count is the one it was
    /// computed for; under the static-outer latch every by-name call asks,
    /// and a chunk with no static view then skips the name lookup (#7565).
    // Cost: O(1) after the first call; O(p), p = plans, on the first call or
    // when plans were added since.
    pub fn any_static_view(&self, plan_count: usize, any: impl FnOnce() -> bool) -> bool {
        let &(plans, answer) = self.static_view.get_or_init(|| (plan_count, any()));
        if plans == plan_count { answer } else { true }
    }

    /// The chunk's bare callee names, computed by `collect` on first use.
    /// A chunk's ops and nested closure chunks do not change once it runs,
    /// and every closure created from a chunk asks while routine
    /// registrations are pending (a loaded `Test` leaves some), so the walk
    /// over the ops is done once rather than per closure (#7565).
    // Cost: O(1) after the first call.
    pub fn bare_callees(&self, collect: impl FnOnce() -> Box<[Symbol]>) -> &[Symbol] {
        self.bare_callees.get_or_init(collect)
    }

    /// The routine names the chunk takes as code objects (`&name`), computed
    /// by `collect` on first use, for the reason [`Self::bare_callees`] gives.
    // Cost: O(1) after the first call.
    pub fn code_objects(
        &self,
        collect: impl FnOnce() -> Box<[CodeObjectName]>,
    ) -> &[CodeObjectName] {
        self.code_objects.get_or_init(collect)
    }
}
