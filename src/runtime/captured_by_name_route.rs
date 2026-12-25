//! Whether a call of a dispatcher value goes through its family's name after
//! all, or to the candidates the value captured.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;

/// How the family of a captured-candidate dispatcher is reached by name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ByNameRoute {
    /// The bare name is the captured family here.
    Live,
    /// As [`Self::Live`], for a family that grew since the capture (#15925).
    Grown,
    /// The family's qualified name, in its declaring package.
    Named(Symbol),
    /// The bare name, from the compilation unit that declared the family.
    InUnit(Symbol),
}

impl ByNameRoute {
    /// The qualified name, for a route through one.
    // Cost: O(1).
    pub(crate) fn qualified(self) -> Option<Symbol> {
        match self {
            Self::Named(name) => Some(name),
            _ => None,
        }
    }
}

impl Interpreter {
    /// The call of the core routine `name` through its code object, when a
    /// `multi` on a synonym of it (`constant &j = &join; multi sub j(Int) {…}`)
    /// takes `args`. `None` leaves the call to the core routine.
    // Cost: O(1) unless a synonym gave the routine candidates; then one multi
    // dispatch plus the call.
    pub(crate) fn call_synonym_grown_candidate(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.dispatch.synonym_grown_families.contains(&name) {
            return None;
        }
        let def = match self.resolve_function_with_types(name.as_str(), args) {
            Ok(found) => found?,
            Err(error) => return Some(Err(error)),
        };
        let compiled_fns = crate::opcode::CompiledFns::default();
        Some(self.compile_and_call_function_def(&def, args.to_vec(), &compiled_fns))
    }

    /// The by-name route of a call of the dispatcher `data` of the family
    /// `name`, which captured `candidates`, and whether a same-named `&name`
    /// of the caller's scope stood in its way.
    ///
    /// A `proto` or multi-candidate name alone is not enough: resolving
    /// either here can find the caller's declaration and discard the
    /// concrete candidates captured by this code value. A live multi is safe
    /// when its candidate identities are exactly the captured set; this keeps
    /// `nextsame` / `callsame` working for a same-scope code value while
    /// avoiding a same-named imported dispatcher.
    // Cost: O(c) on the live-candidate memo's hit, c = candidates.
    pub(crate) fn captured_by_name_route(
        &mut self,
        data: &crate::value::SubData,
        name: &str,
        candidates: &[Value],
    ) -> (Option<ByNameRoute>, bool) {
        // A wrapped candidate (`&name.candidates[0].wrap`) runs its chain
        // from its own cell, which only the captured winner's call reads
        // (#21058): the by-name call would find the dispatcher again.
        if Self::captured_candidate_wrapped(candidates) {
            return (None, false);
        }
        let exactly_live = self.captured_candidates_are_live_memo(name, candidates);
        // The family grew since the capture (#15925); not again
        // while this dispatcher's own by-name call is running.
        let grown_live = !exactly_live
            && (self.has_proto(name)
                || self.dispatch.synonym_grown_families.contains(&Symbol::intern(name)))
            && !self.dispatch.grown_family_dispatch.contains(&data.id)
            && !Self::is_lexical_family_dispatcher(data)
            && self.captured_candidates_are_live_subset(name, candidates);
        let captured_match = exactly_live || grown_live;
        // A live single routine of that name is the same family
        // only when it is one of the captured candidates: a
        // same-named routine imported later into the caller
        // (`my $ok = do { use Test; &ok }; use Monad::Result
        // :subs`) must not take the call from them.
        // Pure, and only asked when the captured set is not the
        // live family already: a by-name resolution of a multi
        // walks the family (~17k Ir per call of the code value).
        let live_single_is_captured = !captured_match
            && self.resolve_function(name).is_some_and(|live| {
                candidates.iter().any(|captured| {
                    matches!(
                        captured.view(),
                        ValueView::Sub(data)
                            if data.package == live.package
                                && data.name == live.name
                                // The same routine, not another
                                // family's candidate spelled the
                                // same (`multi f` of the importing
                                // unit vs. an imported `multi f`).
                                && match (&data.compiled_routine, live.compiled_fn()) {
                                    (Some(c), Some(l)) => c.fingerprint == l.fingerprint,
                                    _ => true,
                                }
                    )
                })
            });
        // A same-named `&name` the caller's scope holds that is no
        // candidate of this family (a later import of a single
        // routine of the name) takes the by-name call from it.
        let amp_shadows = crate::runtime::dispatch_key::with_amp_name(name, |amp| {
            self.env.get(amp).is_some_and(|bound| {
                matches!(bound.view(), ValueView::Sub(d)
                    if !d.env.contains_key_sym(crate::sym!("__mutsu_multi_dispatch_candidates"))
                        && !candidates.iter().any(|c| matches!(c.view(),
                            ValueView::Sub(cd) if cd.id == d.id)))
            })
        });
        if (live_single_is_captured || captured_match) && !amp_shadows {
            let route = if grown_live { ByNameRoute::Grown } else { ByNameRoute::Live };
            return (Some(route), amp_shadows);
        }
        // The family is not reachable by its bare name from here
        // (a module's `our &op = &concat` called from the
        // importer), but its declaring package still names it:
        // dispatch through the qualified family so the ordinary
        // narrowness ranking applies, not declaration order.
        if let Some(pkg) = candidates.first().and_then(|c| match c.view() {
            ValueView::Sub(d) => Some(d.package),
            _ => None,
        }) && !crate::qualified::is_global_package(pkg)
        {
            let qname = crate::qualified::qualified(pkg, Symbol::intern(name));
            let all_declared_there = candidates.iter().all(|c| {
                matches!(c.view(), ValueView::Sub(d) if d.package == pkg)
            });
            if all_declared_there && self.has_proto(qname.as_str()) {
                return (Some(ByNameRoute::Named(qname)), amp_shadows);
            }
        }
        // A compunit-scoped family (#11004) that the calling unit
        // cannot see by name, such as a module invoking a `&sha256`
        // its importer passed in. Dispatch it from the unit that
        // declared the captured candidates. There the name is that
        // family, with its proto, ranking and defaults intact.
        if self.module.operator_has_import_scope(name)
            && let Some(unit) = candidates.first().and_then(|c| match c.view() {
                ValueView::Sub(d) => {
                    Some(self.io.unit_of_source_sym(d.source_file))
                }
                _ => None,
            })
        {
            let saved_unit = std::mem::replace(&mut self.current_unit, unit);
            // Only when the name really is that family there; a
            // dispatcher whose candidates no name reaches keeps
            // the captured-candidate walk below. Another family
            // of the same name does not count: an imported
            // family's dispatcher called after its block exited
            // must not reach the importing unit's own `multi`.
            let live = self.captured_candidates_are_live_memo(name, candidates);
            self.current_unit = saved_unit;
            if live {
                return (Some(ByNameRoute::InUnit(unit)), amp_shadows);
            }
        }
        (None, amp_shadows)
    }
}
