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
    /// The dispatchees `add_dispatchee` added to a `proto`, in the order
    /// they were added, each with its anchor: the site of the scope's
    /// candidate the adding `BEGIN` follows in source (0 when it follows
    /// none). The dispatchee ranks right after its anchor among the family's
    /// candidates, as in the source (#20934).
    pub(crate) dispatchees: Vec<(u64, Value)>,
}

/// The identity of a dispatchee code value: its `Sub` id.
// Cost: O(1).
fn dispatchee_id(code: &Value) -> Option<u64> {
    match code.view() {
        ValueView::Sub(data) => Some(data.id),
        _ => None,
    }
}

/// The anchor of a dispatchee a `BEGIN` adds to a family whose members, in
/// source order, precede it: the site of the last `multi` candidate among
/// them, or 0 when none is one.
// Cost: O(m), m = `members`.
pub(crate) fn dispatchee_anchor<'a>(members: impl DoubleEndedIterator<Item = &'a Stmt>) -> u64 {
    members
        .rev()
        .find_map(|decl| match decl {
            Stmt::SubDecl {
                multi: true,
                spans: Some(spans),
                ..
            } => Some(spans.site.0),
            _ => None,
        })
        .unwrap_or(0)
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
            let prototype = wraps.site_prototypes.entry(site).or_default();
            prototype.wrappers = wrappers;
            if prototype.wrappers.is_empty() && prototype.dispatchees.is_empty() {
                wraps.site_prototypes.remove(&site);
            }
        });
        self.invalidate_fn_resolution();
    }

    /// Make the dispatchees a parse-time `BEGIN` added to the `proto`
    /// declared at `site` candidates of the proto `name` the run (or the
    /// loader, for a later `BEGIN`) has just registered. A site without a
    /// prototype changes nothing.
    // Cost: O(1) when no prototype exists; otherwise O(d * (a + b)),
    // d = dispatchees, a = parameters, b = body (one fingerprint hash each).
    pub(crate) fn adopt_scope_proto_prototype(
        &mut self,
        site: u64,
        name: &str,
    ) -> Result<(), RuntimeError> {
        if site == 0 {
            return Ok(());
        }
        let dispatchees = {
            let wraps = self.dispatch.wraps.read();
            if wraps.site_prototypes.is_empty() {
                return Ok(());
            }
            match wraps.site_prototypes.get(&site) {
                Some(prototype) if !prototype.dispatchees.is_empty() => {
                    prototype.dispatchees.clone()
                }
                _ => return Ok(()),
            }
        };
        let package = self.current_package();
        for (_, dispatchee) in &dispatchees {
            self.add_routine_dispatchee(&package, name, dispatchee)?;
        }
        // One anchored to a candidate the scope registers after this point
        // moves behind it when it registers (`restamp_anchored_dispatchees`).
        let pending: Vec<(u64, u64)> = dispatchees
            .iter()
            .filter(|(anchor, _)| *anchor != 0 && *anchor != site)
            .filter_map(|(anchor, code)| Some((*anchor, dispatchee_id(code)?)))
            .collect();
        if !pending.is_empty() {
            self.dispatch.write_wraps(|wraps| {
                for (anchor, id) in pending {
                    let ids = wraps.anchored_dispatchees.entry(anchor).or_default();
                    if !ids.contains(&id) {
                        ids.push(id);
                    }
                }
            });
        }
        Ok(())
    }

    /// The scope's candidate at `site` has just registered: the dispatchees
    /// a parse-time `BEGIN` following it added (anchored to it) take the next
    /// declaration stamps, so they rank right after it, ahead of the scope's
    /// later candidates, as in the source (#20934). Each anchor is honoured
    /// once per registration of its family: the candidate's in-sequence
    /// registration does not move them again.
    // Cost: O(1) when nothing is anchored to `site`; otherwise O(r * d),
    // r = registered routines, d = dispatchees anchored to it.
    pub(crate) fn restamp_anchored_dispatchees(&mut self, site: u64) {
        if !self.dispatch.wraps.read().anchored_dispatchees.contains_key(&site) {
            return;
        }
        let Some(ids) = self
            .dispatch
            .write_wraps(|wraps| wraps.anchored_dispatchees.remove(&site))
        else {
            return;
        };
        {
            let mut registry = self.routines_mut();
            let funcs = registry.functions_mut();
            for id in ids {
                let stamp = crate::runtime::resolution::next_decl_order();
                for def in funcs.values_mut() {
                    if def.dispatchee.as_ref().and_then(dispatchee_id) == Some(id) {
                        std::sync::Arc::make_mut(def).decl_order = stamp;
                    }
                }
            }
        }
        self.invalidate_fn_resolution();
    }

    /// Take the dispatchees a parse-time `BEGIN` added to the run's copy of
    /// the `proto` `name` of `package`, declared at `site`, into the site's
    /// prototype: the registry rows of the family that hold a code value and
    /// that `kept` (the rows before the run) does not hold. The loader drops
    /// the rows with the rest of the copy afterwards.
    // Cost: O(r), r = registered routines.
    pub(super) fn take_scope_proto_prototype(
        &mut self,
        site: u64,
        name: &str,
        package: Symbol,
        kept: &super::compile_time_begin_pad::RoutineNamesSnapshot,
        anchor: u64,
    ) {
        let family = crate::qualified::qualified(package, Symbol::intern(name));
        let family = family.as_str();
        let mut added: Vec<(u64, Value)> = self
            .routines()
            .functions
            .iter()
            .filter(|(key, def)| {
                key.with_str(|key| {
                    key.strip_prefix(family)
                        .is_some_and(|rest| rest.is_empty() || rest.starts_with('/'))
                }) && def.dispatchee.is_some()
                    && !kept.holds_function_row(**key, def)
            })
            .filter_map(|(_, def)| Some((def.decl_order, def.dispatchee.clone()?)))
            .collect();
        added.sort_by_key(|(order, _)| *order);
        self.dispatch.write_wraps(|wraps| {
            let prototype = wraps.site_prototypes.entry(site).or_default();
            // An earlier `BEGIN`'s dispatchees (the loader re-added them for
            // this run) keep their anchors; this run's follow its own.
            let earlier = std::mem::take(&mut prototype.dispatchees);
            let mut dispatchees = Vec::with_capacity(added.len());
            for (_, value) in added {
                let id = dispatchee_id(&value);
                let anchor = earlier
                    .iter()
                    .find(|(_, code)| id.is_some() && dispatchee_id(code) == id)
                    .map_or(anchor, |(anchor, _)| *anchor);
                dispatchees.push((anchor, value));
            }
            prototype.dispatchees = dispatchees;
            if prototype.wrappers.is_empty() && prototype.dispatchees.is_empty() {
                wraps.site_prototypes.remove(&site);
            }
        });
    }
}
