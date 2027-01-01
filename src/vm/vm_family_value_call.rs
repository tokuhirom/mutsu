//! A call of a `multi` family through its dispatcher value (`@a.map(&p)`,
//! `f(&p)` and a call of the parameter) goes to the winner a by-name call of
//! the family recorded.
//!
//! Such a call runs the family by name (`call_user_family_by_name`), but not
//! from a `CallFunc` site, so it took the general resolution every time: the
//! candidates gathered and ranked, the winner resolved and bound. The lane of
//! the direct call (`vm_multi_light_call`) needs nothing of its site for plain
//! positional arguments, so the value's call asks it first and records for it.

use super::*;

/// Whether `args` say all there is to know of the call: no named argument,
/// and no argument that stands for a variable of the caller. A bare container
/// (the element `.map` runs on) is for the callee's parameters to judge.
// Cost: O(a), a = arguments.
fn arguments_are_plain(args: &[Value]) -> bool {
    args.iter().all(|arg| {
        !matches!(
            arg.view(),
            ValueView::Pair(..)
                | ValueView::ValuePair(..)
                | ValueView::Capture { .. }
                | ValueView::Proxy { .. }
        ) && !arg.is_varref()
    })
}

impl Interpreter {
    /// The call of the family `name` by the winner recorded for these argument
    /// types, or through its only-star proto as a direct call takes it. `None`
    /// (nothing done) leaves the call to the general resolution.
    // Cost: O(a + p), a = arguments, p = the winner's parameters, plus the
    // call; one resolution of the family while no winner is recorded.
    pub(crate) fn try_family_value_call(
        &mut self,
        name: &str,
        args: &[Value],
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        let name_sym = Symbol::intern(name);
        if self.dispatch.pending_call_arg_sources_handle().is_some()
            || !arguments_are_plain(args)
            || self.name_caches_skipped(name_sym)
        {
            return None;
        }
        let args = self.without_unneeded_containers(name_sym, args)?;
        let args = args.as_ref();
        let arity = u32::try_from(args.len()).ok()?;
        let fns = CompiledFns::default();
        let base = self.stack.len();
        self.stack.extend(args.iter().cloned());
        let called = self.try_multi_light_call((None, false), name_sym, arity, &fns, site);
        let done = match called {
            Ok(true) => Some(Ok(self.stack.pop().unwrap_or(Value::NIL))),
            Ok(false) => None,
            Err(error) => Some(Err(error)),
        };
        self.stack.truncate(base);
        if done.is_some() || !self.has_proto_cached_sym(name, name_sym) {
            return done;
        }
        let mut failed = None;
        match self.vm_resolve_trivial_proto_candidate(name, args, &mut failed, site) {
            Some(def) => Some(self.run_trivial_proto_winner(
                None,
                (name, name_sym),
                &def,
                (args.to_vec(), None),
                &fns,
                site,
            )),
            None => failed.map(Err),
        }
    }

    /// `args` with the value of each container that no candidate of the family
    /// `name` binds as one; `None` when a candidate may bind one.
    // Cost: O(a); for each container also O(c * p), c = candidates, p = their
    // parameters.
    fn without_unneeded_containers<'a>(
        &mut self,
        name: Symbol,
        args: &'a [Value],
    ) -> Option<std::borrow::Cow<'a, [Value]>> {
        if !args.iter().any(Value::is_container_ref) {
            return Some(std::borrow::Cow::Borrowed(args));
        }
        let mut plain = Vec::with_capacity(args.len());
        for (at, arg) in args.iter().enumerate() {
            if !arg.is_container_ref() {
                plain.push(arg.clone());
                continue;
            }
            let asked =
                crate::runtime::rw_arg_container::accessor_positional(u32::try_from(at).ok()?);
            if self.named_routine_binds_container_at_sym(name.as_str(), name, asked as usize) {
                return None;
            }
            plain.push(arg.deref_container());
        }
        Some(std::borrow::Cow::Owned(plain))
    }

    /// Record `def`, the winner the general resolution found for a call of the
    /// family `name` without a proto, for [`Self::try_family_value_call`].
    // Cost: as `note_multi_light_def_call`.
    pub(crate) fn note_family_value_call(
        &mut self,
        name: Symbol,
        args: &[Value],
        def: &Arc<crate::ast::FunctionDef>,
        site: &crate::runtime::call_site::CallSite,
    ) {
        if arguments_are_plain(args)
            && !self.name_caches_skipped(name)
            && let Some(args) = self.without_unneeded_containers(name, args)
            && def_is_otf_compilable_multi_candidate(def)
            && !self.is_interpreter_handled_function(name.as_str())
        {
            self.note_multi_light_def_call(None, (name.as_str(), name), &args, def, None, site);
        }
    }
}
