//! The static prototype of a routine a nested scope declares (ADR-20879 R1).
//!
//! In rakudo a routine declaration has one code object, made at compile time;
//! a `BEGIN` that changes it (`&wp.wrap(...)`) changes that object, and each
//! entry of the scope clones it with the change. mutsu registers a scope's
//! routine afresh on each entry, so the change lives in a prototype keyed by
//! the declaration's site ([`crate::ast::parsed::RoutineSite`]): a parse-time
//! `BEGIN` writes it, and the run's registration of the declaration starts
//! from it.
//!
//! The prototype holds the declaration's wrap chain. While a parse-time
//! `BEGIN` runs, the chain is on the copy of the routine the loader installed
//! for the run, in the name-keyed wrap tables, as any wrap is; after the run
//! the loader takes it off into the prototype, so no other routine of the
//! same name sees it. Each registration of the declaration puts it back on the
//! routine the run registered, which a later run-time wrap of that clone
//! extends, as on rakudo.

use super::*;

/// What a parse-time `BEGIN` changed of one scope routine declaration.
#[derive(Clone, Default)]
pub(crate) struct ScopeRoutinePrototype {
    /// The wrap chain: (handle id, wrapper), outermost last.
    pub(crate) wrappers: Vec<(u64, Value)>,
}

impl Interpreter {
    /// Whether the routine `name` of `package` carries a name-keyed wrap
    /// chain: one the prototype of a scope routine of that name could not be
    /// told apart from.
    // Cost: O(w), w = wrapped routines.
    pub(crate) fn routine_name_has_wrap_chain(&self, name: &str, package: Symbol) -> bool {
        let wraps = self.dispatch.wraps.read();
        wraps
            .sub_names
            .iter()
            .any(|(id, n)| n == name && wraps.id_is_in_package(*id, package))
    }

    /// Start the routine `routine`, which the declaration at `site` has just
    /// registered (or the loader installed for a parse-time `BEGIN`), from the
    /// site's prototype: it carries the prototype's wrap chain under it, with
    /// whatever a run-time wrap of this very routine has put on top since. A
    /// site without a prototype changes nothing.
    // Cost: O(1) when no prototype exists; otherwise O(w + c), w = wrapped
    // routines, c = wrappers on the routine.
    pub(crate) fn adopt_scope_routine_prototype(&mut self, site: u64, routine: &Value) {
        if site == 0 {
            return;
        }
        let Some(wrappers) = self
            .dispatch
            .wraps
            .read()
            .site_prototypes
            .get(&site)
            .map(|prototype| prototype.wrappers.clone())
            .filter(|wrappers| !wrappers.is_empty())
        else {
            return;
        };
        let inner = Self::unwrap_callable_mixin(routine.clone());
        let ValueView::Sub(data) = inner.view() else {
            return;
        };
        let (sub_id, func_name) = self.routine_wrap_key(&data);
        self.dispatch.write_wraps(|wraps| {
            let chain = wraps.chains.entry(sub_id).or_default();
            let added: Vec<(u64, Value)> = chain
                .iter()
                .filter(|(handle, _)| !wrappers.iter().any(|(h, _)| h == handle))
                .cloned()
                .collect();
            let mut started = wrappers;
            started.extend(added);
            *chain = started;
        });
        self.note_routine_wrap_chain(sub_id, func_name, routine);
    }

    /// Take the wrap chain a parse-time `BEGIN` left on the routine `name` of
    /// `package`, the run's copy of the declaration at `site`, off the
    /// name-keyed tables and into the site's prototype.
    // Cost: O(w + c), w = wrapped routines, c = wrappers on the routine.
    pub(crate) fn take_scope_routine_prototype(&mut self, site: u64, name: &str, package: Symbol) {
        let ledger_name = super::code_do_attr::wrap_ledger_name(package, name);
        self.dispatch.write_wraps(|wraps| {
            let ids: Vec<u64> = wraps
                .sub_names
                .iter()
                .filter(|(id, n)| *n == name && wraps.id_is_in_package(**id, package))
                .map(|(id, _)| *id)
                .collect();
            let mut wrappers = Vec::new();
            for id in ids {
                wrappers.extend(wraps.chains.remove(&id).unwrap_or_default());
                wraps.drop_name_entries(id, name);
            }
            wraps.callable_ids.remove(&ledger_name);
            if wrappers.is_empty() {
                wraps.site_prototypes.remove(&site);
            } else {
                wraps.site_prototypes.entry(site).or_default().wrappers = wrappers;
            }
        });
        self.invalidate_fn_resolution();
    }
}
