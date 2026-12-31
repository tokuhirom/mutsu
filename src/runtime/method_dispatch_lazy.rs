//! Method deferral frames, built only when a deferral builtin asks (#10108).
//!
//! `callsame`/`callwith`/`nextsame`/`nextwith`/`nextcallee`/`lastcall` are
//! dynamically scoped: a helper `sub` called from a multi method's body defers
//! to that method's next candidate exactly as the body itself would. So
//! whether a call's frame will be read is not a property of the winning
//! candidate's body, and a program that mentions a deferral builtin anywhere
//! (the `dispatcher_possible` latch) must give every method call a frame.
//!
//! Building one is the expensive part: the deferral expansion, a signature
//! match per candidate, a second resolution of the winner and a fingerprint per
//! candidate. Almost every frame is popped unread, so a call records only what
//! the build needs ([`PendingMethodDispatch`]) and reserves its push-order
//! token. [`Interpreter::materialize_pending_method_dispatch`] builds the
//! innermost still-pending frame the moment a deferral builtin needs it, so
//! the builtins (which read only the innermost frame) see what an eager push
//! would have left.
use super::*;
use crate::symbol::Symbol;

/// A resolved winner's applicability and writeback metadata, without GC values.
#[derive(Debug)]
pub(super) struct MethodDispatchWinner {
    pub(super) owner: Symbol,
    pub(super) fingerprint: u64,
    /// Shared with the winner's def (`MethodDef::rw_scalar_positionals`):
    /// almost every frame is popped unbuilt, so a call copies nothing.
    pub(super) rw_params: std::sync::Arc<[(usize, String)]>,
}

/// What the deferral frame of a method asks of the call site.
#[derive(Clone, Copy, Debug)]
pub(crate) struct DeferralSiteNeeds {
    context_free: bool,
    containers: bool,
}

/// The arguments of [`Interpreter::build_method_dispatch_frame`], kept until
/// a deferral builtin needs the frame.
#[derive(Debug)]
pub(crate) struct PendingMethodCall {
    receiver_class: Symbol,
    method_name: Symbol,
    invocant: Value,
    /// Shared with the call's samewith context (both are read-only copies of
    /// the call's arguments).
    args: std::sync::Arc<[Value]>,
    winner: Option<MethodDispatchWinner>,
}

/// One method call's slot on the lazy deferral stack.
#[derive(Debug)]
pub(crate) struct PendingMethodDispatch {
    /// Reserved at call time, so a frame built later sorts into
    /// `method_dispatch_stack` exactly where an eager push would have put it.
    dispatch_token: u64,
    call: PendingMethodCall,
}

impl PendingMethodDispatch {
    /// The values this entry keeps alive, for the GC root walk.
    pub(crate) fn roots(&self) -> (&Value, &[Value]) {
        (&self.call.invocant, &self.call.args)
    }
}

impl Interpreter {

    // Cost: O(1) in a program that names no deferral builtin; otherwise
    // O(a + p), a = the call's argument count, p = winner parameters (the args
    // and winner writeback metadata are copied for a later
    // build), when the name's frame can be built late — the candidate work
    // then happens only if a deferral builtin runs (see
    // `materialize_pending_method_dispatch`). A name that cannot is built now,
    // at `build_method_dispatch_frame`'s cost.
    pub(crate) fn push_method_dispatch_frame(
        &mut self,
        receiver_class: &str,
        method_name: &str,
        args: &[Value],
        invocant: Value,
        chosen: Option<(Symbol, &MethodDef)>,
    ) -> Result<bool, RuntimeError> {
        self.push_method_dispatch_frame_named(
            Symbol::intern(receiver_class),
            Symbol::intern(method_name),
            std::borrow::Cow::Owned(method_name.to_string()),
            args,
            &invocant,
            chosen,
        )
    }

    /// [`Self::push_method_dispatch_frame`] for a caller holding the receiver
    /// class's and the method's interned [`Symbol`]s: the samewith context
    /// borrows the method symbol's string instead of copying it (one
    /// allocation per call), and the memo and pending entry below reuse both
    /// symbols instead of interning the names again (five `Symbol::intern` per
    /// call in a program that mentions a deferral builtin, ~160 Ir each).
    // Cost: as `push_method_dispatch_frame`, minus the name's allocation and
    // the re-interning.
    pub(crate) fn push_method_dispatch_frame_sym(
        &mut self,
        receiver_sym: Symbol,
        method_sym: Symbol,
        args: &[Value],
        invocant: Value,
        chosen: Option<(Symbol, &MethodDef)>,
    ) -> Result<bool, RuntimeError> {
        self.push_method_dispatch_frame_sym_ref(receiver_sym, method_sym, args, &invocant, chosen)
    }

    /// [`Self::push_method_dispatch_frame_sym`] for a caller that keeps its
    /// invocant: it is cloned only into the records that are actually built
    /// (a samewith context that can be read, a dispatch frame or a pending
    /// deferral entry), so a program that names no deferral builtin and no
    /// `samewith` clones it not at all.
    // Cost: as `push_method_dispatch_frame_sym`.
    pub(crate) fn push_method_dispatch_frame_sym_ref(
        &mut self,
        receiver_sym: Symbol,
        method_sym: Symbol,
        args: &[Value],
        invocant: &Value,
        chosen: Option<(Symbol, &MethodDef)>,
    ) -> Result<bool, RuntimeError> {
        let method_name = method_sym.as_str();
        self.push_method_dispatch_frame_named(
            receiver_sym,
            method_sym,
            std::borrow::Cow::Borrowed(method_name),
            args,
            invocant,
            chosen,
        )
    }

    fn push_method_dispatch_frame_named(
        &mut self,
        receiver_sym: Symbol,
        method_sym: Symbol,
        name: std::borrow::Cow<'static, str>,
        args: &[Value],
        invocant: &Value,
        chosen: Option<(Symbol, &MethodDef)>,
    ) -> Result<bool, RuntimeError> {
        // Always push samewith context so samewith() can find the method
        // name/invocant; the invocant only when something can read it.
        let ctx_invocant = crate::opcode::samewith_context_possible().then(|| invocant.clone());
        let shared_args =
            self.push_method_samewith_context_named(receiver_sym, name, args, ctx_invocant);
        // Only the deferral builtins (`callsame` & co., `nextcallee`,
        // `lastcall`) read a dispatch frame, so a program that names none of
        // them anywhere never needs one. See `dispatcher_possible`.
        if !crate::opcode::dispatcher_possible() {
            return Ok(false);
        }
        let dispatch_token = self.dispatch.next_dispatch_token();
        // The resolver already tested this exact winner. Keep its identity and
        // writeback metadata so building a frame cannot run its predicates again.
        let winner = chosen.map(|(owner, def)| MethodDispatchWinner {
            owner,
            fingerprint: self.caches.method_def_fingerprint(def),
            rw_params: def.rw_scalar_positionals(),
        });
        // Resolved only past the `dispatcher_possible` exit: a program with no
        // deferral builtin never reads them.
        let receiver_class = receiver_sym.as_str();
        let method_name = method_sym.as_str();
        let needs =
            self.deferral_site_needs(receiver_sym, method_sym, receiver_class, method_name);
        // The next candidate binds the variables of this call site, which only
        // the frame running now can find.
        let mut shared_args = shared_args;
        let handed_on = needs.containers.then(|| {
            let mut args = args.to_vec();
            self.hand_on_containers(&mut args);
            args
        });
        let args = match &handed_on {
            Some(handed_on) => {
                shared_args = None;
                handed_on.as_slice()
            }
            None => args,
        };
        if !needs.context_free {
            let frame = match self.build_method_dispatch_frame(
                receiver_class,
                method_name,
                args.to_vec(),
                invocant.clone(),
                dispatch_token,
                winner,
            ) {
                Ok(frame) => frame,
                Err(e) => {
                    // A `where` clause of a deferral candidate died: no frame
                    // went on, so take back the samewith context pushed above
                    // before the caller propagates the error past its pops.
                    self.dispatch.pop_method_samewith_context();
                    return Err(e);
                }
            };
            self.dispatch.method_dispatch_stack.push(frame);
            return Ok(true);
        }
        self.dispatch
            .pending_method_dispatch
            .push(PendingMethodDispatch {
                dispatch_token,
                call: PendingMethodCall {
                    receiver_class: receiver_sym,
                    method_name: method_sym,
                    invocant: invocant.clone(),
                    // The samewith context's copy, when it made one.
                    args: shared_args.unwrap_or_else(|| std::sync::Arc::from(args)),
                    winner,
                },
            });
        Ok(true)
    }


    /// Whether a deferral from `method` of `class` may reach a candidate that
    /// binds an argument to the caller's container.
    // Cost: O(1) amortized, as [`Self::deferral_site_needs`].
    pub(crate) fn deferral_takes_containers(&mut self, class: Symbol, method: Symbol) -> bool {
        self.deferral_site_needs(class, method, class.as_str(), method.as_str())
            .containers
    }

    /// What `(receiver_class, method_name)`'s frame asks of the call site.
    ///
    /// `context_free`: building it reads nothing of the call site but the
    /// argument values, so it gives the same answer after the callee has
    /// started. Matching a candidate's parameter reads
    /// the caller's context for an `is rw`/`is raw`/sigilless parameter (the
    /// call-site source names), a typed `@`/`%` parameter and a native-typed
    /// one (the source variable's declared type, looked up in the current
    /// env, and the call-site literal mask), and a `where` clause, sub-signature
    /// or shape runs user code against the current env. Any of those in any
    /// deferral candidate keeps the frame eager.
    ///
    /// `containers`: a candidate a deferral may reach binds an argument to the
    /// caller's container.
    // Cost: O(1) amortized (memoized per `(class, method)` for one registry
    // write generation); a miss is O(c * p) over the deferral expansion's
    // candidates and their parameters.
    fn deferral_site_needs(
        &mut self,
        receiver_sym: Symbol,
        method_sym: Symbol,
        receiver_class: &str,
        method_name: &str,
    ) -> DeferralSiteNeeds {
        self.refresh_method_caches_for_generation();
        let key = (receiver_sym, method_sym);
        if let Some(&needs) = self.caches.deferral_site_needs.get(&key) {
            return needs;
        }
        let candidates = self.deferral_expansion_shared(receiver_class, method_name);
        let mut params = candidates.iter().flat_map(|(_, def)| def.param_defs.iter());
        let needs = DeferralSiteNeeds {
            context_free: params.clone().all(param_match_is_context_free),
            containers: candidates.len() > 1
                && (params.any(|pd| {
                    !pd.is_invocant && (pd.binds_caller_container() || pd.collects_containers())
                }) || candidates.iter().any(|(_, def)| {
                    crate::runtime::rw_arg_container::named_binds_container(&def.param_defs)
                })),
        };
        self.caches.deferral_site_needs.insert(key, needs);
        needs
    }

    /// [`Self::is_metamodel_how_class`], memoized per class for one registry
    /// write generation: a method call in a program that names `samewith` or
    /// a deferral builtin asks it on every call, and the answer is a function
    /// of the class's MRO and parents only (#18267).
    // Cost: O(1) amortized; a miss is `is_metamodel_how_class`'s O(m + p),
    // m = MRO length, p = parents.
    pub(crate) fn is_metamodel_how_class_sym(&mut self, class: Symbol) -> bool {
        if !self.types.registry().has_metamodel_how_classes {
            return false;
        }
        self.refresh_method_caches_for_generation();
        if let Some(&how) = self.caches.metamodel_how_class.get(&class) {
            return how;
        }
        let how = self.is_metamodel_how_class(class.as_str());
        self.caches.metamodel_how_class.insert(class, how);
        how
    }


    /// The frame of a pending call: a copy of its class's remembered chain
    /// (`method_deferral_chain`), or built in full.
    // Cost: O(a + c) for a remembered chain, a = arguments, c = candidates
    // behind the winner; otherwise `build_method_dispatch_frame`'s.
    fn build_pending_dispatch_frame(
        &mut self,
        receiver_class: &str,
        call: PendingMethodCall,
        dispatch_token: u64,
    ) -> Result<super::MethodDispatchFrame, RuntimeError> {
        use super::method_deferral_chain::{deferral_chain_key, same_chain};
        let key = deferral_chain_key(
            call.receiver_class,
            call.method_name,
            &call.invocant,
            call.winner.as_ref(),
        );
        let chain = key.as_ref().and_then(|key| self.settled_chain(key));
        if let Some(chain) = &chain
            && !cfg!(debug_assertions)
        {
            let rw_params = match &call.winner {
                Some(winner) if !chain.is_empty() => winner.rw_params.to_vec(),
                _ => Vec::new(),
            };
            return Ok(super::MethodDispatchFrame {
                remaining: chain.to_vec(),
                rw_params,
                ..super::method_dispatch_frame::empty_method_dispatch_frame(
                    receiver_class,
                    call.invocant,
                    call.args.to_vec(),
                    dispatch_token,
                )
            });
        }
        let frame = self.build_method_dispatch_frame(
            receiver_class,
            call.method_name.as_str(),
            call.args.to_vec(),
            call.invocant,
            dispatch_token,
            call.winner,
        )?;
        match (key, chain) {
            (_, Some(chain)) => debug_assert!(
                same_chain(&chain, &frame.remaining),
                "the remembered deferral chain of {receiver_class}.{} is stale",
                call.method_name.as_str(),
            ),
            (Some(key), None) => self.note_settled_chain(key, &frame),
            (None, None) => {}
        }
        Ok(frame)
    }

    /// Build the innermost pending method frame into `method_dispatch_stack`
    /// (in token order). Called by each deferral builtin before it looks for
    /// the innermost dispatch frame.
    // Cost: O(1) when nothing is pending; otherwise the eager build's cost for
    // the one innermost frame, each frame built at most once.
    pub(super) fn materialize_pending_method_dispatch(&mut self) -> Result<(), RuntimeError> {
        // Only the innermost method frame is ever read (every deferral builtin
        // looks at `method_dispatch_stack.last()`), so only a pending entry
        // newer than the newest built frame is built; the outer pending calls
        // stay pending until a deferral inside one of them needs it. Building
        // them all here made every `nextsame` in a nested multi-method chain
        // re-match the candidates of every enclosing call.
        let Some(top) = self.dispatch.pending_method_dispatch.last() else {
            return Ok(());
        };
        if self
            .dispatch
            .method_dispatch_stack
            .last()
            .is_some_and(|f| f.dispatch_token > top.dispatch_token)
        {
            return Ok(());
        }
        let Some(entry) = self.dispatch.pending_method_dispatch.pop() else {
            return Ok(());
        };
        let depth = self.dispatch.pending_method_dispatch.len();
        // Resolving the winner resets this flag; the caller's view of the
        // last dispatch must not change because a frame was built late.
        let saved_ambiguous = self.dispatch.dispatch_ambiguous;
        let built = {
            let call = entry.call;
            let receiver_class = call.receiver_class.resolve();
            let built = self.build_pending_dispatch_frame(&receiver_class, call, entry.dispatch_token);
            // A `where` clause of a deferral candidate died: the call still
            // owns a frame (its caller pops one when the error unwinds), so
            // leave an empty one in the pending entry's place.
            let (frame, result) = match built {
                Ok(frame) => (frame, Ok(())),
                Err(e) => (
                    crate::runtime::method_dispatch_frame::empty_method_dispatch_frame(
                        &receiver_class,
                        Value::NIL,
                        Vec::new(),
                        entry.dispatch_token,
                    ),
                    Err(e),
                ),
            };
            let at = self
                .dispatch
                .method_dispatch_stack
                .partition_point(|f| f.dispatch_token < frame.dispatch_token);
            self.dispatch.method_dispatch_stack.insert(at, frame);
            result
        };
        self.dispatch.dispatch_ambiguous = saved_ambiguous;
        // A `where` clause run by the build may make method calls of its own;
        // they push and pop their own pending entries during the build.
        debug_assert_eq!(self.dispatch.pending_method_dispatch.len(), depth);
        built
    }

}

/// Whether `invocant` is an instance of a class that inherits a builtin
/// container, so its data lives in a backing attribute
/// (`__mutsu_hash_storage` / `__mutsu_array_storage` / `__baggy_data__`) and
/// the native behavior on that storage is a deferral base candidate
/// (`native_storage_base_entry`). Decided by the receiver VALUE, not its
/// class name: a role punned onto a container (`my %h is MK`) has a role as
/// its receiver class and still carries the storage.
// Cost: O(1), three attribute probes.
pub(super) fn invocant_carries_native_storage(invocant: &Value) -> bool {
    // A role mixed into such an instance (`$dict but Info`) keeps the
    // storage on the wrapped instance.
    let invocant = match invocant.view() {
        ValueView::Mixin(inner, _) => inner.as_ref(),
        _ => invocant,
    };
    matches!(
        invocant.view(),
        ValueView::Instance { attributes, .. }
            if attributes.contains_key(crate::symbol::wk::array_storage())
                || attributes.contains_key(crate::symbol::wk::hash_storage())
                || attributes.contains_key(crate::symbol::wk::baggy_data())
    )
}
/// See [`Interpreter::deferral_site_needs`].
fn param_match_is_context_free(pd: &ParamDef) -> bool {
    // Only `is rw` asks the call site: a candidate matches when the argument
    // is a writable variable, which the call's source names and the source's
    // readonly mark decide (`method_args_match`). An `is raw` or sigilless
    // parameter accepts any argument, a value as well as a container, so its
    // verdict is a function of the argument values a pending entry keeps.
    // AttrX::Mooish's `Mu $instance is raw` methods built their frames eagerly
    // on every call before (#18267).
    let reads_call_site = pd.traits.iter().any(|t| t == "rw");
    // A `where` clause is not on this list: rakudo checks a deferral
    // candidate's constraints when the dispatch resumes (`callsame` & co.), in
    // the callee's dynamic scope, not when the call is made — so a late build
    // is the faithful one (#17552's Red optimizer evaluated every candidate's
    // `where` on every call).
    let runs_user_code = pd.sub_signature.is_some()
        || pd.outer_sub_signature.is_some()
        || pd.code_signature.is_some()
        || pd.shape_constraints.is_some();
    let reads_source_type = pd.type_constraint.as_deref().is_some_and(|tc| {
        pd.name.starts_with(['@', '%'])
            || crate::runtime::native_types::native_family(crate::runtime::dispatch::constraint_base_name(tc))
                .is_some()
    });
    !(reads_call_site || runs_user_code || reads_source_type)
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Push the deferral frame of a call qualified by a ROLE (`self.R::m()`,
    /// `self.R::new(|%a)`): one with no next candidate. The role's method is
    /// not part of any class's dispatch chain, so a `nextsame` / `callsame`
    /// in it finds nothing to defer to and answers Nil, as in rakudo. Without
    /// a frame of its own the callee's deferral read the CALLER's frame and
    /// ran the receiver's next MRO candidate (#11592). Returns whether a frame
    /// was pushed (pop it with [`Self::pop_method_dispatch`]).
    // Cost: O(a), a = the call's argument count (copied into the frame); O(1)
    // in a program that names no deferral builtin.
    pub(crate) fn push_qualified_method_dispatch_frame(
        &mut self,
        receiver_class: &str,
        args: &[Value],
        invocant: Value,
    ) -> bool {
        if !crate::opcode::dispatcher_possible() {
            return false;
        }
        let dispatch_token = self.next_dispatch_token();
        self
            .method_dispatch_stack
            .push(super::MethodDispatchFrame {
                receiver_class: receiver_class.to_string(),
                invocant,
                args: args.to_vec(),
                remaining: Vec::new(),
                rw_params: Vec::new(),
                dispatch_token,
                arg_sources: None,
                in_wrapper: false,
                exhausted_falls_through: false,
            });
        true
    }

    /// Pop a method dispatch frame (must only be called if push returned true).
    ///
    /// The innermost live frame is the one being popped, and it is on top of
    /// whichever of the two stacks holds the higher token: a pending entry or
    /// a built frame.
    // Cost: O(1).
    pub(crate) fn pop_method_dispatch(&mut self) {
        let pending = self
            .pending_method_dispatch
            .last()
            .map(|p| p.dispatch_token);
        let built = self
            .method_dispatch_stack
            .last()
            .map(|f| f.dispatch_token);
        if pending.is_some_and(|p| built.is_none_or(|b| p > b)) {
            self.pending_method_dispatch.pop();
        } else {
            self.method_dispatch_stack.pop();
        }
    }
}
