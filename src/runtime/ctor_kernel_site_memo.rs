//! The native constructor plan cache, and the per-call-site memo of the
//! construction kernel that the Pair-free `Class.new(k => v, ...)` lane
//! replays (#19537, construction path).
//!
//! A Pair-free construction (`try_method_site_named_ctor`) asks, on every
//! call, the same class-level questions: does the ctor lane hold the class
//! for the current registry generation and class shape
//! (`ctor_lane_kv_class`: a generation refresh, two hash probes, the
//! `^find_method` and `.wrap` latches, the kernel eligibility memo), and
//! which kernel serves the site's key set (`ctor_kernel_for`: a mutex, a
//! key-set match, an `Arc` clone). For one call site every answer is a
//! function of the receiver class and the site's keys alone, so the site
//! keeps them in a [`CtorKvSiteMemo`].
//!
//! # Why a replay cannot differ from the full lane
//!
//! A memo entry is used only while everything its answers depend on is
//! provably unchanged:
//!
//! - **the class shape**: the memo table lives inside
//!   [`NativeCtorPlanCache`], and every insert into or clear of the plan
//!   cache -- the only ways a class's plan is replaced or dropped, at every
//!   class-shape mutation site -- empties it. An entry therefore always
//!   names the class's current plan;
//! - **the registry** (methods, wraps, MRO, the lane's own generation
//!   clear, the attribute mixin tables): the entry keeps the registry write
//!   generation it was built under, and any registry write moves it;
//! - **the process-wide latches** `ctor_lane_kv_class` asks (a user
//!   `^find_method`, a `.wrap`): folded into the spec gate epoch
//!   (`crate::spec_gate`), read before the latches were checked;
//! - **the call**: the receiver class and the site's keys, in order, are
//!   compared per call (a freed chunk's address can be reused by another);
//!   the `ACCESSOR_REF` mark bit and every per-value check are asked per call, as
//!   the full lane asks them.

use super::ctor_kernel::CtorKernel;
use super::ctor_kernel_args::ArgOrder;
use super::*;

/// A call site: the compiled chunk's address and the op's index.
pub(crate) type SiteKey = (usize, u32);

/// The most sites the memo keeps; past it the table starts over (a program
/// that keeps generating code must not grow it without bound).
const MAX_SITES: usize = 1024;

/// What one `Class.new(k => v, ...)` site was answered with (module doc).
pub(crate) struct CtorKvSiteMemo {
    pub(crate) class: Symbol,
    pub(crate) keys: Box<[Symbol]>,
    pub(crate) write_generation: u64,
    pub(crate) spec_epoch: u64,
    pub(crate) plan: Arc<NativeCtorPlan>,
    pub(crate) kernel: Arc<CtorKernel>,
    pub(crate) order: ArgOrder,
    /// Each argument's slot when the kernel stores every argument as it is
    /// for a built-in scalar (`CtorKernel::direct_slots`).
    pub(crate) direct: Option<Box<[u32]>>,
    /// Whether a site whose named values include lazily travelling
    /// variables may take this entry: the class's construction runs no user
    /// code at all (no BUILD, TWEAK, custom `bless`, BUILD override or
    /// `is built(:bind)` attribute, no replaced BUILDPLAN in the MRO), the
    /// lazy route's own gate (`lazy_named_ctor_candidate`). Each is a fact
    /// of the plan or of the registry this entry is current for.
    pub(crate) lazy_ok: bool,
}

impl CtorKvSiteMemo {
    /// Whether this entry answers a call of `class` with `keys`, under the
    /// current registry write generation and spec gate epoch.
    // Cost: O(a), a = keys (symbol compares).
    #[inline]
    fn holds(&self, class: Symbol, keys: &[Symbol], write_generation: u64, spec_epoch: u64) -> bool {
        self.class == class
            && self.write_generation == write_generation
            && self.spec_epoch == spec_epoch
            && *self.keys == *keys
    }
}

/// `class -> NativeCtorPlan` for the native default constructor, plus the
/// per-site kernel memo that is only valid while those plans are.
#[derive(Default)]
pub(crate) struct NativeCtorPlanCache {
    plans: rustc_hash::FxHashMap<Symbol, Arc<NativeCtorPlan>>,
    kv_sites: rustc_hash::FxHashMap<SiteKey, Arc<CtorKvSiteMemo>>,
}

impl NativeCtorPlanCache {
    // Cost: O(1), one hash probe.
    #[inline]
    pub(crate) fn get(&self, class: &Symbol) -> Option<&Arc<NativeCtorPlan>> {
        self.plans.get(class)
    }

    /// Cache `plan` for `class`. A plan may replace another, so every site
    /// memo is dropped.
    // Cost: O(1) amortized, plus the memo table's clear.
    pub(crate) fn insert(&mut self, class: Symbol, plan: Arc<NativeCtorPlan>) {
        self.kv_sites.clear();
        self.plans.insert(class, plan);
    }

    /// Drop every plan and every site memo.
    // Cost: O(p + s), p = plans, s = site memos.
    pub(crate) fn clear(&mut self) {
        self.kv_sites.clear();
        self.plans.clear();
    }

    /// The memo of `site` when it answers this call (module doc).
    // Cost: O(1), one hash probe, plus O(a) key compares, a = keys.
    #[inline]
    pub(crate) fn kv_site_hit(
        &self,
        site: SiteKey,
        class: Symbol,
        keys: &[Symbol],
        write_generation: u64,
        spec_epoch: u64,
    ) -> Option<Arc<CtorKvSiteMemo>> {
        if self.kv_sites.is_empty() {
            return None;
        }
        let memo = self.kv_sites.get(&site)?;
        memo.holds(class, keys, write_generation, spec_epoch)
            .then(|| Arc::clone(memo))
    }

    /// [`Self::kv_site_hit`] by reference, for a caller that can answer
    /// while it borrows the cache (no `Arc` count traffic).
    // Cost: as `kv_site_hit`.
    #[inline]
    pub(crate) fn kv_site_ref(
        &self,
        site: SiteKey,
        class: Symbol,
        keys: &[Symbol],
        write_generation: u64,
        spec_epoch: u64,
    ) -> Option<&CtorKvSiteMemo> {
        if self.kv_sites.is_empty() {
            return None;
        }
        let memo = self.kv_sites.get(&site)?;
        memo.holds(class, keys, write_generation, spec_epoch).then_some(&**memo)
    }

    /// Record `memo` for `site`. The caller built it from the class's
    /// current plan (the one this cache holds).
    // Cost: O(1) amortized; O(s) when the table starts over.
    pub(crate) fn record_kv_site(&mut self, site: SiteKey, memo: Arc<CtorKvSiteMemo>) {
        debug_assert!(
            self.plans
                .get(&memo.class)
                .is_some_and(|p| Arc::ptr_eq(p, &memo.plan)),
            "a construction site memo must name the class's current plan"
        );
        if self.kv_sites.len() >= MAX_SITES {
            self.kv_sites.clear();
        }
        self.kv_sites.insert(site, memo);
    }
}
