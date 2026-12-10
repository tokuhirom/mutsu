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
    /// they were added.
    pub(crate) dispatchees: Vec<PrototypeDispatchee>,
}

/// A dispatchee a parse-time `BEGIN` added to a scope's `proto`, with where it
/// ranks among the family's candidates: at its source position, as on rakudo
/// (#20934).
#[derive(Clone)]
pub(crate) struct PrototypeDispatchee {
    /// The site of the scope's `multi` candidate the adding `BEGIN` follows
    /// in source, 0 when it follows none.
    pub(crate) anchor: u64,
    /// The declaration stamp the dispatchee took when the `BEGIN` added it at
    /// parse time: it ranks it right among the candidates the parse stamps
    /// (the program's top level, ADR-17558 5b), and ahead of every candidate
    /// the run stamps.
    pub(crate) parse_order: u64,
    /// The code value.
    pub(crate) code: Value,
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
    // Cost: O(1) when no prototype exists; otherwise O(r * d + d * (a + b)),
    // r = registered routines, d = dispatchees, a = parameters, b = body
    // (one fingerprint hash each).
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
        // A dispatchee already registered (the candidate's in-sequence
        // registration after its hoisted one) keeps its rank.
        let present: Vec<u64> = {
            let registry = self.routines();
            registry
                .functions
                .values()
                .filter_map(|def| def.dispatchee.as_ref().and_then(dispatchee_id))
                .filter(|id| dispatchees.iter().any(|d| dispatchee_id(&d.code) == Some(*id)))
                .collect()
        };
        let package = self.current_package();
        for dispatchee in &dispatchees {
            self.add_routine_dispatchee(&package, name, &dispatchee.code)?;
        }
        // Each ranks at its parse stamp; one anchored to a candidate the run
        // stamps, and registers after this point, moves behind that
        // candidate when it registers (`restamp_anchored_dispatchees`).
        // One anchored to the candidate registering now (a derived
        // dispatcher's first, #20908) follows it at once.
        let ranked: Vec<(u64, u64, u64)> = dispatchees
            .iter()
            .filter(|d| dispatchee_id(&d.code).is_some_and(|id| !present.contains(&id)))
            .filter_map(|d| {
                let order = if d.anchor == site {
                    crate::runtime::resolution::next_decl_order()
                } else {
                    d.parse_order
                };
                Some((d.anchor, dispatchee_id(&d.code)?, order))
            })
            .collect();
        self.set_dispatchee_orders(ranked.iter().map(|(_, id, order)| (*id, *order)));
        let pending: Vec<(u64, u64)> = ranked
            .iter()
            .filter(|(anchor, _, _)| *anchor != 0 && *anchor != site)
            .map(|(anchor, id, _)| (*anchor, *id))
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

    /// Give every registry row of each dispatchee (by `Sub` id) its
    /// declaration stamp.
    // Cost: O(r * d), r = registered routines, d = `orders`.
    fn set_dispatchee_orders(&mut self, orders: impl Iterator<Item = (u64, u64)>) {
        let orders: Vec<(u64, u64)> = orders.collect();
        if orders.is_empty() {
            return;
        }
        {
            let mut registry = self.routines_mut();
            for def in registry.functions_mut().values_mut() {
                let Some(id) = def.dispatchee.as_ref().and_then(dispatchee_id) else {
                    continue;
                };
                if let Some((_, order)) = orders.iter().find(|(known, _)| *known == id)
                    && def.decl_order != *order
                {
                    std::sync::Arc::make_mut(def).decl_order = *order;
                }
            }
        }
        self.invalidate_fn_resolution();
    }

    /// The scope's candidate at `site` has just registered: the dispatchees
    /// a parse-time `BEGIN` following it added (anchored to it) take the next
    /// declaration stamps, so they rank right after it, ahead of the scope's
    /// later candidates, as in the source (#20934). A candidate the parse
    /// stamped (`parse_stamped`) needs nothing: the dispatchees' own parse
    /// stamps already follow it. Each anchor is honoured once per
    /// registration of its family: the candidate's in-sequence registration
    /// does not move them again.
    // Cost: O(1) when nothing is anchored to `site`; otherwise O(r * d),
    // r = registered routines, d = dispatchees anchored to it.
    pub(crate) fn restamp_anchored_dispatchees(&mut self, site: u64, parse_stamped: bool) {
        if !self.dispatch.wraps.read().anchored_dispatchees.contains_key(&site) {
            return;
        }
        let Some(ids) = self
            .dispatch
            .write_wraps(|wraps| wraps.anchored_dispatchees.remove(&site))
        else {
            return;
        };
        if parse_stamped {
            return;
        }
        let orders: Vec<(u64, u64)> = ids
            .into_iter()
            .map(|id| (id, crate::runtime::resolution::next_decl_order()))
            .collect();
        self.set_dispatchee_orders(orders.into_iter());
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
            for (parse_order, code) in added {
                let id = dispatchee_id(&code);
                let dispatchee = earlier
                    .iter()
                    .find(|d| id.is_some() && dispatchee_id(&d.code) == id)
                    .cloned()
                    .unwrap_or(PrototypeDispatchee {
                        anchor,
                        parse_order,
                        code,
                    });
                dispatchees.push(dispatchee);
            }
            prototype.dispatchees = dispatchees;
            if prototype.wrappers.is_empty() && prototype.dispatchees.is_empty() {
                wraps.site_prototypes.remove(&site);
            }
        });
    }
}
