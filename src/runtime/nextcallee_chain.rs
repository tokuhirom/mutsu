//! The callable a method's `nextcallee` hands out keeps the rest of the
//! deferral chain (#17501).
//!
//! In rakudo the callee `nextcallee` returns is a dispatcher continuation:
//! calling it runs the next candidate, and a `callsame` inside that candidate
//! continues with the one after it, wherever the callee is called from. Red's
//! `ScopedDriver` calls it from a closure passed to another method
//! (`$!guard.protect: { next(self, |c) }`), by which time other calls have
//! deferral frames of their own on top. A bare routine for the candidate, as
//! `nextcallee` used to return, ran with whatever frame was innermost, so its
//! `callsame` reached nothing (`Nil`) or the wrong chain.
//!
//! The callable is one compiled template, `sub (|c) { ... }`, copied with the
//! chain in its env (under a [`crate::meta_ns::MetaNs::NextcalleeChain`] key
//! no code can name): the receiver class, whether the candidate is a parent's
//! `multi` nobody has matched with the arguments yet, the candidate, then the
//! continuations after it. The builtin the template calls takes the chain of
//! the running code object (not through `&?ROUTINE`, which is looked up by the
//! name of the frame: the candidate's), pushes a method deferral frame over the
//! rest of the chain and runs the candidate under it. Each later candidate is a
//! continuation of its own, so a `callsame` in the candidate runs it the same
//! way. Unmatched `multi`s are candidates of the frame instead, for the deferral to choose
//! among by the arguments the candidate defers with (#24428: Red's
//! `prepare(Str)` and `prepare(Red::AST)` behind two mixed-in roles).

use super::*;

/// The template's source: the builtin takes the chain of the running code
/// object. It is `is raw`: a dispatcher continuation hands back whatever its candidate
/// returns, so an `is raw`/`is rw` method's container survives the wrapper
/// that called it through `nextcallee` (Method::Protected's
/// `original(self, |c)`).
const TEMPLATE: &str = "sub (|c) is raw { __mutsu_nextcallee_continue(Nil, |c) }";

/// The env key of the chain a continuation carries.
// Cost: O(1) after the first call (the key is memoized).
fn chain_key() -> crate::symbol::Symbol {
    crate::meta_ns::MetaNs::NextcalleeChain.key(crate::sym!("chain"))
}

/// The chain the continuation `callee` carries (see
/// [`Interpreter::nextcallee_with_chain`]), or `None` for any other value.
// Cost: O(r), r = the entries.
fn continuation_chain(callee: &Value) -> Option<Vec<Value>> {
    let ValueView::Sub(data) = callee.view() else {
        return None;
    };
    match data.env.get_sym(chain_key()).map(Value::view) {
        Some(ValueView::Array(items, _)) => Some(items.as_slice().to_vec()),
        _ => None,
    }
}

impl Interpreter {
    /// The callable for the method candidate `candidate` that continues with
    /// `rest` (each a callable taking the invocant first), dispatched for
    /// `receiver_class`. `unmatched` is the deferral entry's own flag.
    // Cost: O(r), r = candidates left in the chain (copied into the callable).
    pub(crate) fn nextcallee_with_chain(
        &mut self,
        candidate: Value,
        unmatched: bool,
        receiver_class: &str,
        rest: Vec<Value>,
    ) -> Value {
        let Some(template) = self.nextcallee_chain_template() else {
            return candidate;
        };
        let ValueView::Sub(data) = template.view() else {
            return candidate;
        };
        let mut chain = Vec::with_capacity(rest.len() + 3);
        chain.push(Value::str(receiver_class.to_string()));
        chain.push(Value::truth(unmatched));
        chain.push(candidate);
        chain.extend(rest);
        let mut bound = crate::value::SubData::clone(&data);
        // It shows itself as the method it continues with.
        if let ValueView::Sub(method) = chain[2].view() {
            bound.name = method.name;
            bound.package = method.package;
            let kind = crate::symbol::wk::callable_type();
            if let Some(shown) = method.env.get_sym(kind) {
                bound.env.insert_sym(kind, shown.clone());
            }
        }
        bound.env.insert_sym(chain_key(), Value::array(chain));
        Value::sub_value(crate::gc::Gc::new(bound))
    }

    // Cost: O(1) after the first call, which parses and compiles the template.
    fn nextcallee_chain_template(&mut self) -> Option<Value> {
        if let Some(template) = &self.caches.nextcallee_chain_template {
            return Some(template.clone());
        }
        let (stmts, _) = crate::runtime::prelude_source::parse_prelude_source(TEMPLATE).ok()?;
        let template = self.eval_block_value(&stmts).ok()?;
        template.as_sub()?;
        self.caches.nextcallee_chain_template = Some(template.clone());
        Some(template)
    }

    /// Call `target` directly when it is a continuation
    /// [`Self::nextcallee_with_chain`] built: run the builtin its template
    /// would call, on the same arguments. Without this, `original(self, |c)`
    /// is three generic calls -- the template with its `|c` bind, the
    /// `CallFunc` of the builtin through the interpreter, then the candidate.
    /// `None` (nothing touched) for any other value; the template still
    /// answers a continuation reached by a route that does not ask here.
    // Cost: O(1) to decline (one pointer compare); otherwise
    // `builtin_nextcallee_continue`'s cost.
    pub(crate) fn try_call_nextcallee_continuation(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let template = self.caches.nextcallee_chain_template.as_ref()?;
        let (Some(template), ValueView::Sub(data)) = (template.as_sub(), target.view()) else {
            return None;
        };
        // A primed copy (`.assuming`) shares the body, but its call merges the
        // assumed arguments first.
        if !std::sync::Arc::ptr_eq(&template.body, &data.body)
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
        {
            return None;
        }
        let mut call_args = Vec::with_capacity(args.len() + 1);
        call_args.push(target.clone());
        call_args.extend_from_slice(args);
        Some(self.builtin_nextcallee_continue(call_args))
    }

    /// `__mutsu_nextcallee_continue($callee, $invocant, *@args)`: run the
    /// chain the callee carries, or without one the running template -- its candidate on the invocant and
    /// arguments, under a deferral frame over the rest of the chain.
    // Cost: O(r + a) plus the candidate's call, r = candidates left in the
    // chain, a = arguments.
    pub(super) fn builtin_nextcallee_continue(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut args = args.into_iter();
        let chain = args
            .next()
            .as_ref()
            .and_then(continuation_chain)
            .or_else(|| self.block_stack_top().as_ref().and_then(continuation_chain))
            .unwrap_or_default();
        let call_args: Vec<Value> = args.collect();
        let mut chain = chain.into_iter();
        let (Some(receiver_class), Some(_), Some(candidate)) =
            (chain.next(), chain.next(), chain.next())
        else {
            return Err(RuntimeError::new("__mutsu_nextcallee_continue: bad chain"));
        };
        let invocant = call_args.first().cloned().unwrap_or(Value::NIL);
        let frame = MethodDispatchFrame {
            receiver_class: receiver_class.to_string_value(),
            invocant,
            args: call_args.iter().skip(1).cloned().collect(),
            remaining: self.continuation_entries(chain.collect()),
            rw_params: Vec::new(),
            dispatch_token: self.dispatch.next_dispatch_token(),
            arg_sources: None,
            in_wrapper: false,
            exhausted_falls_through: false,
        };
        let depth = self.dispatch.method_dispatch_stack.len();
        self.dispatch.method_dispatch_stack.push(frame);
        let result = match self.try_planned_nextcallee_candidate(&receiver_class, &candidate, call_args)
        {
            Ok(result) => result,
            Err(call_args) => self.vm_call_on_value(candidate, call_args, None),
        };
        self.dispatch.method_dispatch_stack.truncate(depth);
        result
    }

    /// The deferral entries for the continuations `rest`: the unmatched `multi`s
    /// in front as the candidates they are, the first other continuation as a
    /// wrapper, since each takes the invocant first, as a wrapper does.
    // Cost: O(r), r = continuations and the unmatched ones they lead to.
    fn continuation_entries(&self, rest: Vec<Value>) -> Vec<DeferralEntry> {
        let mut entries = Vec::with_capacity(rest.len());
        let mut rest = rest;
        while let [next] = rest.as_slice()
            && let Some(chain) = continuation_chain(next)
            && let [_, unmatched, candidate, after @ ..] = chain.as_slice()
            && unmatched.truthy()
            && let Some((owner, def)) = self.nextcallee_candidate_def(candidate)
        {
            entries.push(DeferralEntry::Candidate {
                owner,
                def,
                wraps_spliced: false,
                unmatched: true,
            });
            rest = after.to_vec();
        }
        entries.extend(rest.into_iter().map(DeferralEntry::Wrapper));
        entries
    }

    /// The method behind a callable [`Self::note_nextcallee_candidate`]
    /// recorded, with its owner.
    // Cost: O(1).
    fn nextcallee_candidate_def(
        &self,
        candidate: &Value,
    ) -> Option<(Symbol, std::sync::Arc<MethodDef>)> {
        let ValueView::Sub(data) = candidate.view() else {
            return None;
        };
        let code = data.compiled_code.as_ref()?;
        if self.caches.nextcallee_candidates_generation != self.types.registry_write_generation() {
            return None;
        }
        self.caches
            .nextcallee_candidates
            .get(&(std::sync::Arc::as_ptr(code) as usize, data.package))
            .map(|def| (data.package, std::sync::Arc::clone(def)))
    }

    /// Record that `nextcallee` handed out a callable for `def` (owned by
    /// `owner`), so calling it can find the candidate again.
    // Cost: O(1) amortized.
    pub(crate) fn note_nextcallee_candidate(
        &mut self,
        owner: Symbol,
        def: &std::sync::Arc<MethodDef>,
    ) {
        let Some(code) = &def.compiled_code else {
            return;
        };
        let generation = self.types.registry_write_generation();
        if self.caches.nextcallee_candidates_generation != generation {
            self.caches.nextcallee_candidates_generation = generation;
            self.caches.nextcallee_candidates.clear();
        }
        self.caches
            .nextcallee_candidates
            .entry((std::sync::Arc::as_ptr(code) as usize, owner))
            .or_insert_with(|| std::sync::Arc::clone(def));
    }

    /// Run a continuation's method candidate on its invocant through the
    /// candidate's planned frame, as a deferred call does (ADR-12875 D4):
    /// the callable `nextcallee` built for it is the candidate's own compiled
    /// body taking the invocant first. `Err` hands the arguments back for the
    /// callable's ordinary call.
    // Cost: O(a) plus the call, a = arguments.
    fn try_planned_nextcallee_candidate(
        &mut self,
        receiver_class: &Value,
        candidate: &Value,
        call_args: Vec<Value>,
    ) -> Result<Result<Value, RuntimeError>, Vec<Value>> {
        let ValueView::Sub(data) = candidate.view() else {
            return Err(call_args);
        };
        let Some((_, def)) = self.nextcallee_candidate_def(candidate) else {
            return Err(call_args);
        };
        let Some(invocant) = call_args.first().cloned() else {
            return Err(call_args);
        };
        let ValueView::Instance {
            class_name,
            attributes,
            id,
        } = invocant.view()
        else {
            return Err(call_args);
        };
        let receiver = receiver_class.to_string_value();
        let mut args = call_args;
        let rest = args.split_off(1);
        match self.try_deferred_call_plan(&receiver, data.package, data.name, &def, &invocant, rest)
        {
            Ok(outcome) => Ok(outcome.map(|(result, reconciled)| {
                if let Some(updated) = reconciled {
                    Value::write_back_sharing(&attributes, class_name, updated, id);
                }
                result
            })),
            Err(rest) => {
                args.extend(rest);
                Err(args)
            }
        }
    }
}
