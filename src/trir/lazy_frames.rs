//! ADR-8673 D1: a TRIR-to-TRIR call pushes no routine-stack entry until
//! something can observe it.
//!
//! The entry an inner call would push is recorded here instead, together with
//! everything the eager push reads at call time (the call-site line and file).
//! Before an op that can observe the routine stack runs, the TRIR loop calls
//! [`Interpreter::trir_observe`], which pushes every recorded entry not yet on
//! the stack, bottom up, and switches `current_unit` the way the eager push
//! would have. A call returns by popping its entry only if it was pushed.
//!
//! Which ops observe is decided by where they are dispatched
//! (`exec.rs`): the main loop lists the ops proved not to look at the stack,
//! and every other op reaches `exec_trir_observing_op` through one arm that
//! calls `trir_observe` first. An op added later is therefore an observer
//! until it is deliberately listed as pure.
//!
//! `MUTSU_TRIR_LAZY_FRAMES=0` restores the eager push, for bisection. The
//! profiler, whose sampler walks the routine stack at any poll, also gets the
//! eager push.

use super::TrChunk;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;

/// The routine-stack entry of a TRIR call that has not been pushed yet.
#[derive(Debug)]
pub(crate) struct LazyRoutine {
    package: Symbol,
    name: Symbol,
    line: Option<u32>,
    file: Option<Symbol>,
    def_file: Option<Symbol>,
    hidden: bool,
    /// The `current_unit` the push replaced, once pushed: put back on pop.
    saved_unit: Option<Symbol>,
}

/// The entries of the live TRIR calls (oldest first), and how many of them,
/// counted from the bottom, are on the routine stack.
#[derive(Debug, Default)]
pub(crate) struct LazyFrames {
    entries: Vec<LazyRoutine>,
    live: usize,
    /// The inlined callee whose region was entered and has run nothing yet
    /// that needs its bookkeeping (see [`PendingRegion`]).
    pub(crate) region: Option<PendingRegion>,
}

impl LazyFrames {
    /// Whether some entry is not on the routine stack yet.
    // Cost: O(1).
    #[inline(always)]
    pub(crate) fn pending(&self) -> bool {
        self.live != self.entries.len()
    }

    /// Whether an observing op has anything to push: a recorded entry, or a
    /// region whose entry is not even recorded yet.
    // Cost: O(1).
    #[inline(always)]
    pub(crate) fn needs_observe(&self) -> bool {
        self.region.is_some() || self.pending()
    }
}

/// An inlined callee's region (ADR-8673 D2) that has been entered but not
/// materialized.
///
/// `InlineEnter` used to push the region onto `InlineRegions` and record the
/// callee's deferred routine-stack entry on every entry. A region that runs
/// only ops that neither observe the routine stack nor run code (JSON::Fast's
/// `nom-ws` skipping blanks: a table scan and a compare) needs neither: no op
/// in it can see the entry, and only code can raise the `fail` the region's
/// record exists to convert. So the entry and the record are kept here, and
/// made real ([`Interpreter::trir_materialize_region`]) by the first op that
/// could tell the difference: an observer, a call, or a deferral.
///
/// Everything the eager entry would have read at `InlineEnter` is either
/// stored here (the line and the package) or unchanged until the
/// materialization (the call-site file, which depends only on the recorded
/// entries, and no op that could change those runs before it).
#[derive(Debug, Clone, Copy)]
pub(crate) struct PendingRegion {
    pub(crate) active: super::inline_exec::ActiveInline,
    package: Symbol,
    name: Symbol,
    line: Option<u32>,
    def_file: Option<Symbol>,
    hidden: bool,
}

impl PendingRegion {
    /// The pending form of entering `callee`'s region `active` now.
    // Cost: O(1).
    pub(crate) fn new(
        active: super::inline_exec::ActiveInline,
        callee: &TrChunk,
        package: Symbol,
        line: Option<u32>,
    ) -> Self {
        PendingRegion {
            active,
            package,
            name: callee.name,
            line,
            def_file: callee.def_file.get().copied(),
            hidden: callee.is_hidden_from_backtrace,
        }
    }
}

/// The generic `nqp::` ops that run no Raku code and read nothing of the
/// routine stack when every operand is plain data (see
/// [`nqp_op_never_observes`]): they store, fetch and scan values in core
/// containers and strings, and a user object among the operands is the only
/// way one could reach a method.
const DATA_NQP_OPS: &[&str] = &[
    "push",
    "pop",
    "shift",
    "unshift",
    "atpos",
    "bindpos",
    "atkey",
    "bindkey",
    "existskey",
    "deletekey",
    "elems",
    "hash",
    "list",
    "chr",
    "iscclass",
    "findcclass",
    "findnotcclass",
    "strtocodes",
    "strfromcodes",
    "index",
    "rindex",
];

/// The core types `nqp::create` allocates directly (`nqp_create`'s collection
/// and storage kinds), without running a `new` or `CREATE` a program could
/// have written.
const CORE_CREATE_TYPES: &[&str] = &[
    "IterationBuffer",
    "IterationMap",
    "List",
    "Map",
    "Array",
    "Hash",
    "NFD",
    "NFC",
    "NFKD",
    "NFKC",
    "Uni",
];

/// Whether the generic `nqp::` op `id` on `args` can neither read the
/// routine stack nor run code that does, so it needs no deferred entry
/// pushed. `p6scalarwithvalue` only wraps its value; every op of
/// [`DATA_NQP_OPS`] qualifies when its operands are plain data. Anything else
/// (`die`, `istype`, `create`, an op on a user object) is an observer.
// Cost: O(a), a = operands (one indexed load for the op id, a tag test per
// operand).
pub(crate) fn nqp_op_never_observes(id: u16, args: &[crate::value::Value]) -> bool {
    use crate::value::ValueView;
    /// What each op id is, built once: indexed by id, so the per-op check is
    /// one load rather than a scan of [`DATA_NQP_OPS`] and a name compare.
    #[derive(Clone, Copy, PartialEq)]
    enum Class {
        Observer,
        Data,
        Wrap,
        Create,
    }
    static CLASSES: std::sync::OnceLock<Vec<Class>> = std::sync::OnceLock::new();
    let classes = CLASSES.get_or_init(|| {
        let mut classes = vec![Class::Observer; crate::nqp_op_ids::nqp_op_count()];
        let mut set = |name: &str, class: Class| {
            if let Some(slot) =
                crate::nqp_op_ids::nqp_op_id(name).and_then(|id| classes.get_mut(usize::from(id)))
            {
                *slot = class;
            }
        };
        for name in DATA_NQP_OPS {
            set(name, Class::Data);
        }
        set("p6scalarwithvalue", Class::Wrap);
        set("create", Class::Create);
        classes
    });
    match classes
        .get(usize::from(id))
        .copied()
        .unwrap_or(Class::Observer)
    {
        Class::Observer => false,
        Class::Wrap => true,
        Class::Create => matches!(args, [v] if create_never_observes(v)),
        Class::Data => args.iter().all(|v| {
            // The common operands by their tag alone: `view()` decodes every
            // kind through an out-of-line match.
            v.as_int().is_some()
                || v.as_str_body().is_some()
                || v.as_uni().is_some()
                || matches!(
                    v.view(),
                    ValueView::Int(_)
                        | ValueView::BigInt(_)
                        | ValueView::Num(_)
                        | ValueView::Str(_)
                        | ValueView::Bool(_)
                        | ValueView::Nil
                        | ValueView::Array(..)
                        | ValueView::Hash(_)
                        | ValueView::Uni(_)
                )
        }),
    }
}

/// Whether `nqp::create` of `ty` can neither read the routine stack nor run
/// code that does: `ty` is one of [`CORE_CREATE_TYPES`], which are allocated
/// directly. Asked per create, so the name test is memoized per symbol.
// Cost: O(1) (one atomic load once the symbol has been classified).
pub(crate) fn create_never_observes(ty: &crate::value::Value) -> bool {
    static CORE: crate::symbol::SymbolMemo = crate::symbol::SymbolMemo::new();
    match ty.view() {
        crate::value::ValueView::Package(name) => {
            CORE.get(name, |text| u16::from(CORE_CREATE_TYPES.contains(&text))) != 0
        }
        _ => false,
    }
}

/// Whether inner TRIR calls push their entries lazily.
// Cost: O(1) after the first call.
pub(crate) fn lazy_frames_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        std::env::var("MUTSU_TRIR_LAZY_FRAMES").map_or(true, |v| v != "0")
            && !crate::vm::vm_poll::profiler_armed()
    })
}

impl Interpreter {
    /// Record the entry a call to `chunk` would push now, without pushing it.
    // Cost: O(d), d = the frames `innermost_executing_file` walks when no
    // recorded entry names the call site's file (O(1) inside a TRIR caller).
    pub(super) fn trir_defer_routine(&mut self, chunk: &TrChunk) {
        // An inner call's entry goes above the region it is made from.
        self.trir_settle_region();
        let file = self.trir_call_site_file();
        let entry = LazyRoutine {
            package: self.current_package_sym(),
            name: chunk.name,
            line: self.current_source_line(),
            file,
            def_file: chunk.def_file.get().copied(),
            hidden: chunk.is_hidden_from_backtrace,
            saved_unit: None,
        };
        self.trir.lazy.entries.push(entry);
        super::stats::record_lazy_deferred();
    }

    /// The file the eager push would record as the call site: the file of
    /// the innermost running routine. While a recorded entry is not pushed,
    /// that routine is the innermost recorded one, whose declaration file the
    /// stack walk would have found on its frame.
    // Cost: O(1) when a recorded entry answers; otherwise the stack walk of
    // `executing_source_file_sym`.
    fn trir_call_site_file(&self) -> Option<Symbol> {
        let lazy = &self.trir.lazy;
        if lazy.pending()
            && let Some(top) = lazy.entries.last()
            && let Some(file) = top.def_file
        {
            return Some(file);
        }
        if lazy.pending() {
            // The innermost routine declares no file: the walk stops at its
            // frame and answers the dynamically scoped `?FILE`.
            return self.current_source_file_sym();
        }
        self.executing_source_file_sym()
    }

    /// The lexical package the innermost deferred entry's push would record
    /// (`push_routine_with_visibility`), computed without pushing anything:
    /// from its declaring file, or, with none, from the unit the pushes below
    /// it would have switched to. `None` when nothing is deferred.
    // Cost: O(p + u), p = deferred entries walked for a unit, u = EVAL unit
    // parents walked to a module unit.
    pub(super) fn trir_deferred_lexical_package(&self) -> Option<Option<Symbol>> {
        let lazy = &self.trir.lazy;
        if !lazy.pending() {
            return None;
        }
        let top = lazy.entries.last()?;
        if let Some(file) = top.def_file {
            return Some(self.lexical_package_for_frame(Some(file)));
        }
        let unit = lazy.entries[lazy.live..]
            .iter()
            .rev()
            .find_map(|e| e.def_file)
            .map(|file| self.unit_of_source_sym(Some(file)))
            .unwrap_or(self.current_unit);
        Some(self.lexical_package_in_unit(unit))
    }

    /// Drop the innermost recorded entry, popping it off the routine stack
    /// if it was pushed.
    // Cost: O(1).
    pub(super) fn trir_finish_deferred_routine(&mut self) {
        let Some(entry) = self.trir.lazy.entries.pop() else {
            return;
        };
        if self.trir.lazy.live > self.trir.lazy.entries.len() {
            self.trir.lazy.live -= 1;
            if let Some(unit) = entry.saved_unit {
                self.current_unit = unit;
            }
            self.pop_routine();
        }
    }

    /// An op that can observe the routine stack is about to run: push every
    /// recorded entry that is not on it yet.
    // Cost: O(1) when nothing is pending; otherwise O(p) pushes, p = pending
    // entries (each pushed once per call at most).
    #[inline(always)]
    pub(crate) fn trir_observe(&mut self) {
        if self.trir.lazy.needs_observe() {
            self.trir_materialize_region();
            self.trir_materialize_frames();
        }
    }

    /// Materialize the pending region, if there is one: before a call, whose
    /// own entry and link context sit above the region's.
    // Cost: O(1).
    #[inline(always)]
    pub(crate) fn trir_settle_region(&mut self) {
        if self.trir.lazy.region.is_some() {
            self.trir_materialize_region();
        }
    }

    /// Make the pending region real: push its record onto `InlineRegions`
    /// and record its callee's deferred entry, as `InlineEnter` used to.
    // Cost: O(1).
    #[inline(never)]
    pub(super) fn trir_materialize_region(&mut self) {
        let Some(p) = self.trir.lazy.region.take() else {
            return;
        };
        let file = self.trir_call_site_file();
        self.trir.inline.push(p.active);
        self.trir.lazy.entries.push(LazyRoutine {
            package: p.package,
            name: p.name,
            line: p.line,
            file,
            def_file: p.def_file,
            hidden: p.hidden,
            saved_unit: None,
        });
        super::stats::record_lazy_deferred();
    }

    // Cost: O(p), p = pending entries.
    #[cold]
    #[inline(never)]
    fn trir_materialize_frames(&mut self) {
        while self.trir.lazy.live < self.trir.lazy.entries.len() {
            let i = self.trir.lazy.live;
            let e = &self.trir.lazy.entries[i];
            let (package, name, line, file, def_file, hidden) =
                (e.package, e.name, e.line, e.file, e.def_file, e.hidden);
            self.push_routine_with_visibility(
                package, name, line, file, def_file, hidden, 0, false,
            );
            let saved = def_file.map(|file| {
                let unit = self.unit_of_source_sym(Some(file));
                std::mem::replace(&mut self.current_unit, unit)
            });
            self.trir.lazy.entries[i].saved_unit = saved;
            self.trir.lazy.live += 1;
            super::stats::record_lazy_pushed();
        }
    }
}
