//! `.wrap` on a multi method's DISPATCHER — the proto `.^method_table<m>` /
//! `.^lookup('m')` returns, as opposed to one of its `.candidates[N]`.
//!
//! A candidate wrap (ADR-0019 E10) runs after candidate selection, around the
//! one chosen candidate. A dispatcher wrap runs BEFORE selection, once per
//! call: its chain lives on a cell of the method entry of the class that owns
//! the multi family (ADR-21055 M1), addressed by [`DISPATCHER_WRAP_IDX`], and
//! the method-wrap entry sites (`class_dispatch.rs`,
//! `Interpreter::check_method_wrap_chain`) consult it first. The frame they
//! push (ADR-0019 E9b-2's single `MethodDispatchFrame`) ends in a
//! [`DeferralEntry::Redispatch`] instead of a resolved `Candidate`, so the
//! innermost `callsame`/`callwith` re-dispatches the multi on the frame's
//! current invocant and args — `callwith($instance, |c)` from a wrapper that
//! swaps a type-object invocant (Staticish) selects against the new invocant.
//! The re-dispatch is an ordinary fresh method call except that it skips the
//! dispatcher chain it came from (`Interpreter::dispatcher_wrap_bypass`);
//! nothing re-enters the wrapper chain by name.

use super::*;
use crate::runtime::registry::DISPATCHER_WRAP_IDX;
use crate::symbol::Symbol;
use crate::value::AttrMap;

/// The wrap slot a `.wrap`/`.unwrap` on a `Method` object
/// addresses: its own candidate index, or [`DISPATCHER_WRAP_IDX`] when the
/// object is a multi dispatcher (which carries no candidate index).
pub(crate) fn method_object_wrap_slot(attrs: &AttrMap) -> Option<usize> {
    match attrs.get("__mutsu_lookup_candidate_idx").map(Value::view) {
        Some(ValueView::Int(idx)) => Some(idx as usize),
        _ if attrs.get("is_dispatcher").is_some_and(Value::truthy) => Some(DISPATCHER_WRAP_IDX),
        _ => None,
    }
}

/// The declaration cell a `Method` object carries on its callable
/// (ADR-21055 M1), which its `.wrap`/`.unwrap` edits.
// Cost: O(1).
pub(crate) fn method_object_cell(attrs: &AttrMap) -> Option<crate::value::RoutineCell> {
    match attrs.get(crate::sym!("__mutsu_method_callable")).map(Value::view) {
        Some(ValueView::Sub(data)) => Some(data.routine_cell.clone()),
        _ => None,
    }
}

impl Interpreter {

    /// Whether a call of the user-declared `method` on `receiver_class` with
    /// `args` would enter a `.wrap` chain — a dispatcher wrap or a wrap of the
    /// candidate that wins — i.e. whether [`Self::enter_method_wrap_chain`]
    /// would answer `Some` for it. Answers without pushing any frame.
    // Cost: O(1) when nothing in the program is wrapped; otherwise O(m + c),
    // m = receiver MRO length, c = candidates of `method` on its owner.
    pub(crate) fn user_method_call_is_wrapped(
        &mut self,
        receiver_class: &str,
        method: &str,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        if !self.types.has_any_wrap_chains() {
            return Ok(false);
        }
        if self.dispatcher_wrap_chain(receiver_class, method).is_some() {
            return Ok(true);
        }
        let Some((owner, def)) = self.resolve_method_with_owner(receiver_class, method, args)?
        else {
            return Ok(false);
        };
        Ok(self
            .types.find_method_candidate_index(owner.as_str(), method, &def)
            .and_then(|idx| self.types.get_method_wrap_chain(owner.as_str(), method, idx))
            .is_some())
    }

    /// The outermost wrapper a call of `method` on `receiver_class`, resolved
    /// to `def` on `owner`, would enter first — the routine whose signature
    /// binds the call's arguments (so decides Junction autothreading). Pushes
    /// no frame; `None` when the call enters no wrap chain.
    // Cost: O(1) when nothing in the program is wrapped; otherwise O(m + c),
    // m = receiver MRO length, c = candidates of `method` on `owner`.
    pub(crate) fn method_call_outermost_wrapper(
        &mut self,
        receiver_class: &str,
        method: &str,
        owner: &str,
        def: &MethodDef,
    ) -> Option<Value> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        if let Some(chain) = self.dispatcher_wrap_chain(receiver_class, method) {
            return chain.last().map(|(_, wrapper)| wrapper.clone());
        }
        if !self
            .types.registry()
            .candidate_wrapped_methods
            .contains(method)
        {
            return None;
        }
        let idx = self.types.find_method_candidate_index(owner, method, def)?;
        self.types.get_method_wrap_chain(owner, method, idx)?
            .last()
            .map(|(_, wrapper)| wrapper.clone())
    }

    /// The dispatcher wrap chain a call of `method` on `receiver_class`
    /// enters, if any: that of the first class in the MRO declaring
    /// `method` (the class whose dispatcher the call resolves through).
    /// `None` inside the chain's own terminal re-dispatch.
    // Cost: O(1) when no dispatcher of this name was ever wrapped; otherwise
    // O(m), m = length of the receiver's MRO.
    pub(crate) fn dispatcher_wrap_chain(
        &mut self,
        receiver_class: &str,
        method: &str,
    ) -> Option<Vec<(u64, Value)>> {
        if !self.types.registry().dispatcher_wrapped_methods.contains(method) {
            return None;
        }
        if let Some((name, frames, routines)) = &self.dispatch.dispatcher_wrap_bypass
            && name == method
            && *frames == self.call_frames.len()
            && *routines == self.routine_stack_len()
        {
            return None;
        }
        let mro = self.types.class_mro(receiver_class);
        let registry = self.types.registry();
        let owner = mro
            .iter()
            .find(|cls| registry.method_overloads_present(**cls, method))?;
        registry
            .method_wrap_chain(owner.as_str(), method, DISPATCHER_WRAP_IDX)
    }

    /// Enter the wrap chain of a method call about to run `method_def` (the
    /// winner resolved for `receiver_class`), if any: a wrapped multi
    /// dispatcher takes precedence over the winner's own candidate chain.
    /// Pushes the samewith context and the wrap-prefixed dispatch frame and
    /// returns the outermost wrapper, which the caller invokes with
    /// `[invocant, ...args]` and then pops both. Shared by the two method-wrap
    /// entry sites (`class_dispatch.rs`, `check_method_wrap_chain`).
    // Cost: O(m + c), m = receiver MRO length, c = candidates of `method` on
    // `owner_class` (the candidate-index scan); O(1) when no candidate of
    // `method` was ever wrapped.
    pub(crate) fn enter_method_wrap_chain(
        &mut self,
        receiver_class: &str,
        method: &str,
        owner_class: Symbol,
        method_def: MethodDefRef<'_>,
        args: &[Value],
        invocant: Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !self.types.has_any_wrap_chains() {
            return Ok(None);
        }
        if let Some(chain) = self.dispatcher_wrap_chain(receiver_class, method) {
            self.push_method_samewith_context(receiver_class, method, args, Some(invocant.clone()));
            self.dispatch.push_dispatcher_wrap_frame(receiver_class, method, args, invocant, &chain);
            return Ok(chain.last().map(|(_, wrapper)| wrapper.clone()));
        }
        // No candidate of this name was ever wrapped: skip the index scan.
        if !self
            .types.registry()
            .candidate_wrapped_methods
            .contains(method)
        {
            return Ok(None);
        }
        // The resolved declaration's own cell holds its chain (ADR-21055
        // M1). A role's method composed into a class carries the wraps its
        // traits made on the role's declaration (#19944): the class's cell is
        // forked from the role's at composition.
        let chain = if method_def.routine_cell.method_owner().is_some() {
            method_def.routine_cell.wrappers()
        } else {
            self.types.find_method_candidate_index(owner_class.as_str(), method, &method_def)
                .and_then(|idx| self.types.get_method_wrap_chain(owner_class.as_str(), method, idx))
        };
        let Some(chain) = chain else {
            return Ok(None);
        };
        self.push_method_samewith_context(receiver_class, method, args, Some(invocant.clone()));
        if let Err(e) = self.push_wrapped_method_dispatch_frame(
            receiver_class,
            method,
            args,
            invocant,
            owner_class,
            &method_def.to_arc(),
            &chain,
        ) {
            // A `where` clause of a deferral candidate died: no frame went
            // on, so take back the samewith context before propagating.
            self.dispatch.pop_method_samewith_context();
            return Err(e);
        }
        Ok(chain.last().map(|(_, wrapper)| wrapper.clone()))
    }

    /// Run the body of `def`, the only method `owner` declares as `method`, on
    /// `invocant`: its wrappers stay out.
    // Cost: O(m), m = the invocant's MRO length, plus the body.
    fn run_method_object_body(
        &mut self,
        owner: Symbol,
        method: &str,
        def: crate::runtime::MethodDef,
        invocant: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let attributes = match invocant.view() {
            ValueView::Instance { attributes, .. } => attributes.to_map(),
            _ => Default::default(),
        };
        let class = self.dispatch_owner_name(&invocant).to_string();
        self.push_method_samewith_context(owner.as_str(), method, args, Some(invocant.clone()));
        let run = self.run_resolved_method_compiled_or_treewalk(
            &class,
            owner.as_str(),
            method,
            def,
            attributes,
            args.to_vec(),
            Some(invocant.clone()),
        );
        self.dispatch.pop_method_samewith_context();
        let (result, updated) = run?;
        if let ValueView::Instance { attributes, .. } = invocant.view() {
            attributes.commit_attrs(updated);
        }
        Ok(result)
    }

    /// A direct call (`$m($obj, ...)`) of a `Method` object whose own cell
    /// carries a wrap chain (ADR-21055 M1): run that chain around the
    /// object's candidate. The object's chain is its own -- a `.clone`'s
    /// differs from the declaration's -- so the call cannot re-enter by-name
    /// dispatch, which would run the declaration's. `None` when the object
    /// carries no wrapped cell or names no user candidate.
    // Cost: O(m), m = the invocant's MRO length (the deferral tail), plus
    // the wrappers' own bodies.
    pub(crate) fn call_method_object_own_chain(
        &mut self,
        attrs: &AttrMap,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        let cell = method_object_cell(attrs)?;
        cell.method_owner()?;
        let chain = cell.wrappers().filter(|chain| !chain.is_empty());
        let (Some(ValueView::Str(owner)), Some(ValueView::Str(method))) = (
            attrs.get("__mutsu_lookup_class").map(Value::view),
            attrs.get("__mutsu_lookup_method").map(Value::view),
        ) else {
            return None;
        };
        let Some(ValueView::Int(idx)) = attrs.get("__mutsu_lookup_candidate_idx").map(Value::view)
        else {
            return None;
        };
        let (invocant, rest) = args.split_first()?;
        let invocant = invocant.clone().into_deref();
        let def = self
            .types.registry()
            .user_method_overloads(owner.as_str(), method.as_str())?
            .get(idx as usize)?
            .clone();
        let owner = Symbol::intern(owner.as_str());
        let method = method.to_string();
        let Some(chain) = chain else {
            // A clone without wrappers of a method that has some
            // (`$m.WRAPPERS[*-1]`): the body, where a call by name would run
            // the wrappers of the declaration.
            if def.is_multi
                || def.routine_cell.same(&cell)
                || def.routine_cell.wrappers().is_none_or(|w| w.is_empty())
                || !self.type_matches_value(owner.as_str(), &invocant)
            {
                return None;
            }
            return Some(self.run_method_object_body(owner, &method, def, invocant, rest));
        };
        let outermost = chain.last()?.1.clone();
        self.push_method_samewith_context(owner.as_str(), &method, rest, Some(invocant.clone()));
        if let Err(e) = self.push_wrapped_method_dispatch_frame(
            owner.as_str(),
            &method,
            rest,
            invocant.clone(),
            owner,
            &std::sync::Arc::new(def),
            &chain,
        ) {
            self.dispatch.pop_method_samewith_context();
            return Some(Err(e));
        }
        let mut call_args = vec![invocant];
        call_args.extend(rest.iter().cloned());
        self.dispatch.shift_arg_sources_for_wrap_invocant();
        let result = self.call_method_wrapper(outermost, call_args);
        self.dispatch.pop_method_dispatch();
        self.dispatch.pop_method_samewith_context();
        Some(result)
    }

    /// Run a call of the proto `method` through its dispatcher wrap `chain`:
    /// invoke the outermost wrapper with `[invocant, ...args]`, whose
    /// `callsame` reaches the proto body through
    /// [`Self::redispatch_after_dispatcher_wrap`].
    pub(crate) fn run_dispatcher_wrap_chain(
        &mut self,
        receiver_class: &str,
        method: &str,
        args: &[Value],
        invocant: &Value,
        chain: &[(u64, Value)],
    ) -> Result<Value, RuntimeError> {
        self.run_dispatcher_wrap_chain_to(receiver_class, (method, method), args, invocant, chain)
    }

    /// The wrap chain of the dispatcher that `invocant.Qualifier::method(...)`
    /// reaches, `None` when that one is not wrapped. Its `callsame` makes the
    /// qualified call again: the receiver may have a dispatcher of its own.
    // Cost: O(1) when no dispatcher of this name was ever wrapped; otherwise
    // O(m), m = length of the qualifier's MRO, plus the wrappers' bodies.
    pub(crate) fn run_qualified_dispatcher_wrap_chain(
        &mut self,
        qualifier: &str,
        method: &str,
        args: &[Value],
        invocant: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let chain = self.dispatcher_wrap_chain(qualifier, method)?;
        let qualified = crate::qualified::qualified_text(qualifier, method);
        Some(self.run_dispatcher_wrap_chain_to(
            qualifier,
            (method, qualified.as_str()),
            args,
            invocant,
            &chain,
        ))
    }

    /// Run `chain` around `method`, whose last wrapper re-dispatches
    /// `redispatched`.
    // Cost: O(a + w), a = arguments, w = wrappers, besides their bodies.
    fn run_dispatcher_wrap_chain_to(
        &mut self,
        receiver_class: &str,
        (method, redispatched): (&str, &str),
        args: &[Value],
        invocant: &Value,
        chain: &[(u64, Value)],
    ) -> Result<Value, RuntimeError> {
        self.push_method_samewith_context(receiver_class, method, args, Some(invocant.clone()));
        self.dispatch.push_dispatcher_wrap_frame(receiver_class, redispatched, args, invocant.clone(), chain);
        let mut call_args = vec![invocant.clone()];
        call_args.extend(args.iter().cloned());
        let outermost = chain.last().expect("dispatcher wrap chain is non-empty").1.clone();
        self.dispatch.shift_arg_sources_for_wrap_invocant();
        let result = self.call_method_wrapper(outermost, call_args);
        self.dispatch.pop_method_dispatch();
        self.dispatch.pop_method_samewith_context();
        result
    }

    /// Invoke the outermost wrapper of a method wrap chain with
    /// `[invocant, ...args]`. A wrapper with closure bytecode (`my method
    /// (|c) { ... }`, the usual shape) runs it through the VM's value call;
    /// anything else (a `Method` object, a `Routine`) takes the general
    /// `call_sub_value` entry. The interpreter carrier that entry uses for a
    /// closure recompiles the body from its AST and costs several times the
    /// call itself (#12875).
    // Cost: O(a), a = arguments, besides the wrapper's own body.
    pub(crate) fn call_method_wrapper(
        &mut self,
        wrapper: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Sub(data) = wrapper.view()
            && data.compiled_code.is_some()
            && !data.is_decl_expr_thunk
        {
            if let Some(code) = data.compiled_code.as_deref() {
                crate::vm::refuse_named_for_topic_block(&data, code, &args)?;
            }
            return self.vm_call_on_value(wrapper, args, None);
        }
        self.call_sub_value(wrapper, args)
    }


    /// The terminal leg of a dispatcher wrap chain: dispatch `method` afresh
    /// on `invocant` with `args`, bypassing only the dispatcher chain for
    /// this one call (see `dispatcher_wrap_bypass`).
    pub(crate) fn redispatch_after_dispatcher_wrap(
        &mut self,
        invocant: Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // An `is rw` wrapper invocant is the caller's container: re-dispatch
        // on its current contents, which the wrapper may have assigned.
        let invocant = invocant.deref_container();
        let plain = super::methods_qualified::split_method_qualifier_last(method)
            .map_or(method, |(_, plain)| plain);
        let saved = self.dispatch.dispatcher_wrap_bypass.replace((
            plain.to_string(),
            self.call_frames.len(),
            self.routine_stack_len(),
        ));
        // The lists in a list answer to the wrapper of `gist` again.
        let rendered = (method == "gist" && args.is_empty())
            .then(|| self.collection_gist_with_dispatch(&invocant))
            .flatten();
        let result = match rendered {
            Some(text) => text,
            None => self.call_method_with_values(invocant, method, args),
        };
        self.dispatch.dispatcher_wrap_bypass = saved;
        result
    }

    /// The callable `nextcallee` answers at the end of a dispatcher wrap
    /// chain: `sub (\obj, |c)` running [`Self::redispatch_after_dispatcher_wrap`]
    /// through the `__mutsu_dispatcher_redispatch` builtin.
    // Cost: O(1) amortized; O(n), n = length of `method`, for the parse on
    // the first call per method name.
    pub(crate) fn dispatcher_redispatch_callee(&mut self, method: &str) -> Option<Value> {
        let quoted = quoted_name(method);
        self.redispatch_callee(
            method.to_string(),
            &format!("__mutsu_dispatcher_redispatch('{quoted}', obj, |c)"),
        )
    }

    /// The callable `nextcallee` answers in the method `method` of a role
    /// mixed into a value: the method of the newest role older than `after`,
    /// or the value's own (`__mutsu_mixin_next`).
    // Cost: O(1) amortized, as `dispatcher_redispatch_callee`.
    pub(crate) fn mixin_next_callee(&mut self, method: &str, after: &str) -> Option<Value> {
        let (quoted, role) = (quoted_name(method), quoted_name(after));
        self.redispatch_callee(
            format!("{after}\0{method}"),
            &format!("__mutsu_mixin_next('{quoted}', '{role}', obj, |c)"),
        )
    }

    /// `sub (\obj, |c) { <call> }`, built once per `key` instead of being
    /// parsed and compiled per `nextcallee` (#12875).
    fn redispatch_callee(&mut self, key: String, call: &str) -> Option<Value> {
        if let Some(cached) = self.caches.dispatcher_redispatch_callees.get(&key) {
            return Some(cached.clone());
        }
        let src = format!("sub (\\obj, |c) {{ {call} }}");
        let (stmts, _) = crate::runtime::prelude_source::parse_prelude_source(&src).ok()?;
        let value = self.eval_block_value(&stmts).ok()?;
        value.as_sub()?;
        self.caches
            .dispatcher_redispatch_callees
            .insert(key, value.clone());
        Some(value)
    }
}

/// `name` as the inside of a single-quoted Raku string.
fn quoted_name(name: &str) -> String {
    name.replace('\\', "\\\\").replace('\'', "\\'")
}

/// The wrap slot a `.wrap`/`.unwrap` on a method Sub with
/// `__mutsu_lookup_*` markers addresses: its candidate index, or
/// [`DISPATCHER_WRAP_IDX`] when it carries none -- a `proto method` seen
/// from its own `trait_mod:<is>` (`apply_method_is_traits_inner`).
// Cost: O(1).
pub(crate) fn method_sub_wrap_slot(data: &crate::value::SubData) -> Option<usize> {
    match data.env.get("__mutsu_lookup_candidate_idx").map(Value::view) {
        Some(ValueView::Int(idx)) => Some(idx as usize),
        Some(_) => None,
        None => Some(DISPATCHER_WRAP_IDX),
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Push the `MethodDispatchFrame` for a dispatcher wrap: the
    /// below-outermost wrappers in call order, then the terminal
    /// [`DeferralEntry::Redispatch`]. The caller invokes `chain`'s outermost
    /// wrapper directly with `[invocant, ...args]`, exactly as for
    /// [`crate::runtime::Interpreter::push_wrapped_method_dispatch_frame`].
    pub(crate) fn push_dispatcher_wrap_frame(
        &mut self,
        receiver_class: &str,
        method_name: &str,
        args: &[Value],
        invocant: Value,
        chain: &[(u64, Value)],
    ) {
        let arg_sources = self.pending_call_arg_sources().cloned();
        let mut remaining: Vec<DeferralEntry> = Vec::with_capacity(chain.len());
        for i in (0..chain.len() - 1).rev() {
            remaining.push(DeferralEntry::Wrapper(chain[i].1.clone()));
        }
        remaining.push(DeferralEntry::Redispatch {
            name: method_name.to_string(),
        });
        let dispatch_token = self.next_dispatch_token();
        self
            .method_dispatch_stack
            .push(MethodDispatchFrame {
                receiver_class: receiver_class.to_string(),
                invocant,
                args: args.to_vec(),
                remaining,
                rw_params: Vec::new(),
                dispatch_token,
                arg_sources,
                in_wrapper: true,
                exhausted_falls_through: false,
            });
        self.capture_handoff = Some(dispatch_token);
    }
}
