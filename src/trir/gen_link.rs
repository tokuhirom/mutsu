//! Linking a `CallGen` site to the TRIR routine it turns out to reach
//! (ADR-0112 Step 1).
//!
//! A TRIR body links a call statically (`CallTr`) only to a routine declared
//! BEFORE it, because that is all its compile has seen. Every other call is a
//! `CallGen`: arguments boxed and containerized, the callee resolved by name
//! through `call_function`'s whole chain, and the callee then run on the
//! UNTYPED path even when it has a chunk of its own. JSON::Fast pays that on
//! every value, because `parse-obj`/`parse-array` call `parse-thing`, which is
//! declared after them. Mutual recursion makes one direction a forward
//! reference, whatever the order. Measured at 8.9 µs a call, against 172 ns
//! for a `CallTr` and 80 ns in rakudo (ADR-0112 §1.3).
//!
//! The fix links such a site at run time, from what the generic dispatch
//! actually did. The first call of a site goes the generic way, with an
//! observer armed for the site's callee name. When `call_function_fallback`
//! reaches its plain user-routine branch for that name, and no multi dispatch
//! is involved, it records the def it picked. If that def has a TRIR chunk,
//! the site remembers the chunk, keyed by everything the resolution read:
//! `fn_resolve_gen`, the current package, and the running frame's lexical
//! package (`bare_name_packages_syms`' two inputs). A later call in the same
//! state runs the chunk directly, the way a `CallTr` does.
//!
//! This is sound for two reasons. The routine is the one the generic path
//! would have picked in that state, because it is what the generic path did
//! pick. And running that routine's chunk instead of its untyped body is the
//! equivalence ADR-0110's differential gate holds TRIR to. Every argument
//! goes through the same bind checks as `CallTr`, before anything is
//! consumed. A shape they do not cover (a junction to autothread, an aggregate
//! a `$` parameter would share, a type the chunk cannot bind) takes the
//! generic path instead, exactly as the first call did.

use crate::value::FunctionDefHostExt;
use std::sync::Arc;

use super::exec::TrOutcome;
use super::frame::TrFrame;
use super::{TrArg, TrChunk, TrInnerCall, TrKind};
use crate::core_ext::TrForwardForwardExt;
use crate::opcode::CompiledFns;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::Value;
use crate::value::{RuntimeError, ValueView};

/// The resolution state a link was observed in.
type GenContext = (u64, Symbol, Option<Symbol>);

/// What [`Interpreter::trir_gen_arm`] hands [`Interpreter::trir_gen_settle`]:
/// the state the call started in, and the enclosing call's observer, which
/// this one displaces for its duration.
pub(super) struct GenArmed {
    ctx: GenContext,
    outer_observe: Option<Symbol>,
    outer_observed: Option<Arc<crate::opcode::CompiledFunction>>,
}

struct GenLink {
    ctx: GenContext,
    target: GenTarget,
}

/// The routine a site was observed to reach.
#[derive(Clone)]
enum GenTarget {
    /// One with a chunk, and the package its body runs in.
    Chunk(Arc<TrChunk>, Option<Symbol>),
    /// One without. Its calls keep the generic path's boxed arguments but not
    /// its name resolution, and bind on the positional light path.
    Untyped(Arc<crate::opcode::CompiledFunction>),
}

/// Every `CallGen` site's observed link, plus the observer the generic path
/// fills. One per interpreter (it lives in [`super::frame::TrStacks`]); a
/// worker thread starts with an empty one.
#[derive(Default)]
pub(crate) struct GenLinks {
    links: rustc_hash::FxHashMap<(u64, u32), GenLink>,
    /// Armed with the callee name while a `CallGen` dispatches generically.
    pub(crate) observe: Option<Symbol>,
    /// What the generic path's plain user-routine branch picked for the
    /// armed name.
    pub(crate) observed: Option<Arc<crate::opcode::CompiledFunction>>,
}

impl std::fmt::Debug for GenLinks {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GenLinks")
            .field("links", &self.links.len())
            .finish()
    }
}

/// What [`Interpreter::try_trir_gen_link`] did.
pub(super) enum GenOutcome {
    /// Nothing: no link, or a shape the link does not serve. No operand has
    /// been consumed, so the generic path takes the call.
    NotLinked,
    /// The linked chunk ran and its result is on the bank.
    Done,
    /// The linked chunk bailed. As for a `CallTr`, the caller bails too.
    Bail,
}

impl Interpreter {
    fn trir_gen_context(&self) -> GenContext {
        // The top frame's lexical package. While inner TRIR calls have
        // deferred their routine-stack entries (ADR-8673 D1), the top frame
        // is the innermost deferred one, and its lexical package is the one
        // its push would record, computed without pushing anything.
        let lexical = match self.trir_deferred_lexical_package() {
            Some(lexical) => lexical,
            None => self.routine_stack().last().and_then(|f| f.lexical_package),
        };
        (
            self.caches.fn_resolve_gen,
            self.current_package_sym(),
            lexical,
        )
    }

    /// Arm the observer for a generic call to `name`, answering the state the
    /// call starts in.
    ///
    /// Calls nest: the routine a generic call reaches runs on the untyped
    /// path, and a TRIR routine IT calls may make a generic call of its own,
    /// arming the observer again. That happens after the outer call's
    /// resolution has already been recorded, so the outer observer is set
    /// aside here and put back by [`Self::trir_gen_settle`] rather than being
    /// cleared: clearing it lost every link whose callee makes a generic call
    /// (`parse-thing`, reached from `parse-array`, calls `parse-string-slow`).
    pub(super) fn trir_gen_arm(&mut self, name: Symbol) -> GenArmed {
        GenArmed {
            ctx: self.trir_gen_context(),
            outer_observe: self.trir.gen_links.observe.replace(name),
            outer_observed: self.trir.gen_links.observed.take(),
        }
    }

    /// Disarm after the generic call, restore the enclosing call's observer,
    /// and link the site when the generic path reached a routine with a
    /// chunk.
    pub(super) fn trir_gen_settle(&mut self, chunk: &TrChunk, site: u32, armed: GenArmed) {
        let GenArmed {
            ctx,
            outer_observe,
            outer_observed,
        } = armed;
        let mine = std::mem::replace(&mut self.trir.gen_links.observed, outer_observed);
        self.trir.gen_links.observe = outer_observe;
        let Some(cf) = mine else {
            return;
        };
        // A site whose callee the declaring scope proved links for good
        // (ADR-19656); it still gets the keyed link below, which serves it
        // if the proved routine is ever not what the dispatch reached.
        chunk.calls[site as usize].forward.observe(&cf);
        let target = match cf.trir.clone() {
            Some(callee) => {
                callee.note_def_file(&cf);
                GenTarget::Chunk(callee, super::entry::trir_body_package(&cf))
            }
            // A container parameter is handed the caller's variable, which
            // the generic path works out per call.
            None if binds_plain_values(&cf) => GenTarget::Untyped(cf),
            None => return,
        };
        self.trir
            .gen_links
            .links
            .insert((chunk.id, site), GenLink { ctx, target });
    }

    /// The routine without a chunk that the site's link holds for the current
    /// state.
    // Cost: O(1).
    pub(super) fn trir_untyped_link(
        &self,
        chunk: &TrChunk,
        site: u32,
    ) -> Option<Arc<crate::opcode::CompiledFunction>> {
        let link = self.trir.gen_links.links.get(&(chunk.id, site))?;
        match &link.target {
            GenTarget::Untyped(cf) if link.ctx == self.trir_gen_context() => Some(Arc::clone(cf)),
            _ => None,
        }
    }

    /// Call the routine `cf` that the site named `name` is linked to with the
    /// boxed arguments `args`. `Err(args)` when its light bind does not serve
    /// them: nothing has run, and the generic path takes the call.
    // Cost: O(p + a), p = parameters, a = arguments, plus the callee's run.
    pub(super) fn call_trir_untyped_link(
        &mut self,
        name: Symbol,
        cf: &Arc<crate::opcode::CompiledFunction>,
        args: Vec<Value>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Result<Value, RuntimeError>, Vec<Value>> {
        // A junction is threaded over, a Pair may be a named argument.
        if args
            .iter()
            .any(|arg| arg.is_junction_value() || arg.is_any_pair_value())
            || !self.resolved_routine_call_is_light(name, cf, &args)
        {
            return Err(args);
        }
        let empty = CompiledFns::default();
        let fns = cf.compiled_fns.as_deref().unwrap_or(&empty);
        let result = self.call_compiled_function_positional_light(
            cf,
            &args,
            fns,
            (name.as_str(), name),
            None,
            site,
        );
        Ok(result.and_then(|value| self.maybe_fetch_rw_proxy(value, cf.fetches_returned_proxy())))
    }

    /// Run a `CallGen` site through its link, when it has one that holds in
    /// the current state and its arguments bind.
    pub(super) fn try_trir_gen_link(
        &mut self,
        chunk: &TrChunk,
        site: u32,
        call: &TrInnerCall,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<GenOutcome, RuntimeError> {
        // One probe: the link's fields are copied out before the state the
        // link was observed in is computed (that reads `self`).
        let Some((link_ctx, GenTarget::Chunk(callee, callee_pkg))) = self
            .trir
            .gen_links
            .links
            .get(&(chunk.id, site))
            .map(|link| (link.ctx, link.target.clone()))
        else {
            return Ok(GenOutcome::NotLinked);
        };
        if link_ctx != self.trir_gen_context() {
            return Ok(GenOutcome::NotLinked);
        }
        self.run_trir_gen_linked(call, frame, compiled_fns, (callee, callee_pkg), false)
    }

    /// Run a `CallGen` site through the forward link its first call made
    /// (ADR-19656): the declaring scope proved the name denotes that routine,
    /// so no resolution state is recomputed.
    // Cost: O(a), a = arguments, plus the callee's run.
    #[inline]
    pub(super) fn try_trir_forward_link(
        &mut self,
        call: &TrInnerCall,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<GenOutcome, RuntimeError> {
        let Some(linked) = call.forward.linked() else {
            return Ok(GenOutcome::NotLinked);
        };
        let outcome = self.run_trir_gen_linked(call, frame, compiled_fns, linked, false)?;
        if matches!(outcome, GenOutcome::Done) {
            super::stats::record_forward_link();
        }
        Ok(outcome)
    }

    /// Run a `CallGen` site whose name denotes a frame-lexical routine
    /// (ADR-0113) through that routine's chunk, with its free variables
    /// seeded from its declaring activation (`TrFrame::frame_lexical`).
    // Cost: O(a), a = arguments, plus the callee's run.
    pub(super) fn try_trir_frame_lexical_link(
        &mut self,
        call: &TrInnerCall,
        frame: TrFrame,
        target: &crate::vm::FrameLexicalTarget,
        compiled_fns: &CompiledFns,
    ) -> Result<GenOutcome, RuntimeError> {
        // A wrapped routine runs its wrap chain, which lives on the routine
        // itself (ADR-20889 W1).
        if self.dispatch.any_routine_wrapped()
            && target
                .def
                .as_ref()
                .is_some_and(|def| def.routine_cell().has_wrappers())
        {
            return Ok(GenOutcome::NotLinked);
        }
        let Some(callee) = target.cf.trir.clone() else {
            return Ok(GenOutcome::NotLinked);
        };
        callee.note_def_file(&target.cf);
        let pkg = super::entry::trir_body_package(&target.cf);
        let fns = target.cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        self.run_trir_gen_linked(call, frame, fns, (callee, pkg), true)
    }

    /// Bind a linked `CallGen` site's arguments to `callee` and run it. A
    /// shape the binder does not serve declines before any operand is
    /// consumed, so the generic path takes the call.
    // Cost: O(a), a = arguments, plus the callee's run.
    fn run_trir_gen_linked(
        &mut self,
        call: &TrInnerCall,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
        (callee, callee_pkg): (Arc<TrChunk>, Option<Symbol>),
        frame_lexical: bool,
    ) -> Result<GenOutcome, RuntimeError> {
        if callee.params.len() != call.args.len()
            || !callee.loop_heat.admits()
            || (self.dispatch.any_routine_wrapped()
                && self.routine_is_wrapped_mut(call.name.as_str()))
        {
            return Ok(GenOutcome::NotLinked);
        }
        // The generic path coerces every evaluated argument to a boxed value,
        // so a native value on the native operand stack is not a shape it
        // emits. Decline it rather than guess where it sits.
        if call
            .args
            .iter()
            .any(|a| matches!(a, TrArg::Value(TrKind::Int | TrKind::Num)))
        {
            return Ok(GenOutcome::NotLinked);
        }
        crate::guard_native_stack!(
            self,
            self.run_trir_gen_linked(
                call,
                frame,
                compiled_fns,
                (callee.clone(), callee_pkg),
                frame_lexical
            )
        );
        // A parameter type check can resolve a type name, whose miss path
        // reads the top frame: the deferred entries are pushed before the
        // first check that cannot be decided from the type tables alone
        // (`uni_accepts_by_own_type`, JSON::Fast's `Uni:D \codes`).
        let mut observed = false;
        let n_values = call
            .args
            .iter()
            .filter(|a| matches!(a, TrArg::Value(TrKind::Obj)))
            .count();
        let os_first = self.trir.os.len() - n_values;
        let nbase = frame.nbase as usize;
        let obase = frame.obase as usize;

        // Bind by PEEKING, so a declined argument leaves every operand where
        // the generic path expects it.
        let mut callee_frame = self.trir.push_frame(callee.n_native, callee.n_obj);
        // A frame-lexical callee here is a sibling the caller names by bare
        // name (`try_trir_frame_lexical_link`): it runs in the caller's
        // declaring activation when the caller is itself a frame-lexical
        // frame (`TrChunk::lexical_routines` lists only the routines its
        // declaring routine declares).
        if frame_lexical {
            let inherited = frame.frame_lexical.then_some(frame.activation);
            self.trir.enter_activation(&mut callee_frame, inherited);
        }
        let cnb = callee_frame.nbase as usize;
        let mut next_value = os_first;
        for (i, p) in callee.params.iter().enumerate() {
            let arg = &call.args[i];
            if p.is_rw {
                // Only a native `is rw` parameter is TRIR, and it aliases a
                // variable: hand it the caller slot's absolute index.
                let target = match arg {
                    TrArg::Native(s, kind) if p.kind == *kind => nbase + *s as usize,
                    TrArg::Ref(s, kind) if p.kind == *kind => {
                        self.trir.nl[nbase + *s as usize] as usize
                    }
                    _ => {
                        self.trir.pop_frame(callee_frame);
                        return Ok(GenOutcome::NotLinked);
                    }
                };
                self.trir.nl[cnb + p.slot as usize] = target as i64;
                continue;
            }
            // A variable handed to a sigilless parameter binds its
            // container; only a computed value is a plain slot, unless the
            // body reads the parameter before any effect.
            if p.sigilless && !p.value_at_entry && !matches!(arg, TrArg::Value(_)) {
                self.trir.pop_frame(callee_frame);
                return Ok(GenOutcome::NotLinked);
            }
            let val = match arg {
                TrArg::Native(s, kind) => kind.box_native(self.trir.nl[nbase + *s as usize]),
                TrArg::Ref(s, kind) => {
                    let r = self.trir.nl[nbase + *s as usize] as usize;
                    kind.box_native(self.trir.nl[r])
                }
                TrArg::Obj(s) => self.trir.ol[obase + *s as usize].clone(),
                TrArg::Outer(i) => {
                    let abs = frame.outer_base as usize + *i as usize;
                    self.trir.ensure_outer(abs);
                    self.trir.outer(abs).clone()
                }
                TrArg::Value(_) => {
                    let v = self.trir.os[next_value].clone();
                    next_value += 1;
                    v
                }
            };
            // As at the outermost door (`trir_bind_from_stack`): a read-only
            // parameter binds the argument's VALUE. A computed argument can
            // still be a container (`nqp::atpos` on a `$!reified` view hands
            // out the element's Scalar), and a sigilless parameter that is
            // not read at entry would bind that container itself, which only
            // the generic binder does (#20991).
            if p.sigilless
                && !p.value_at_entry
                && matches!(
                    val.view(),
                    ValueView::VarRef { .. } | ValueView::ContainerRef(_)
                )
            {
                self.trir.pop_frame(callee_frame);
                return Ok(GenOutcome::NotLinked);
            }
            let val = super::entry::deref_cell(val.unwrap_varref());
            // Whether the constraint's base type is already settled by the
            // value's own type; the binder then skips asking it again.
            let mut base_known = false;
            if !observed && let Some(check) = &p.check {
                base_known = self.uni_accepts_by_own_type(&check.base, &val);
                if !base_known {
                    self.trir_observe();
                    observed = true;
                }
            }
            // A junction autothreads and an aggregate shares its container
            // into a `$` parameter; both are the generic binder's business.
            // A scalar leaf or a `Uni` is neither, by its tag alone.
            let mut bind_err = None;
            let declines = (!(val.is_scalar_leaf() || val.as_uni().is_some())
                && matches!(
                    val.view(),
                    ValueView::Junction { .. } | ValueView::Array(..) | ValueView::Hash(..)
                ))
                || self
                    .bind_ro_param_known(callee_frame, p, &val, base_known, &mut bind_err)
                    .is_none();
            if declines {
                self.trir.pop_frame(callee_frame);
                // A subset's `where` that threw: raise it, not re-run it.
                if let Some(e) = bind_err {
                    return Err(e);
                }
                return Ok(GenOutcome::NotLinked);
            }
        }
        let guard = callee_pkg.map(|p| self.enter_package_guarded_sym(p));
        if !self.trir_seed_outers(&callee, callee_frame) {
            drop(guard);
            self.trir.pop_frame(callee_frame);
            return Ok(GenOutcome::NotLinked);
        }
        // Committed: the values are consumed now. They sit below the callee
        // frame's operand marks, so drop them from under it.
        self.trir.os.drain(os_first..os_first + n_values);
        callee_frame.os_mark -= n_values as u32;
        let outcome = self.run_trir_inner_routine(&callee, callee_frame, compiled_fns);
        drop(guard);
        self.trir.pop_frame(callee_frame);
        super::stats::record_gen_link();
        match outcome? {
            TrOutcome::Value(v) => {
                self.push_trir_result(v, call.result);
                Ok(GenOutcome::Done)
            }
            TrOutcome::Bail => Ok(GenOutcome::Bail),
        }
    }
}

/// Whether every parameter of `cf` takes a value, so a call has no caller
/// variable to hand over.
// Cost: O(p * t), p = parameters, t = their traits.
fn binds_plain_values(cf: &crate::opcode::CompiledFunction) -> bool {
    cf.param_defs
        .iter()
        .all(|pd| !pd.binds_caller_container() && !pd.sigilless)
}
