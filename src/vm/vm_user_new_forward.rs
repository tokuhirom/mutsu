//! The forwarding-`new` kernel: a class's own `method new(*%_)` whose whole
//! body is `self.bless(|%_, ...)` runs as that `bless` call, without the
//! method's frame (#19399, ADR-19399).
//!
//! `method new(*%_) { self.bless(|%_, :meta(%_)) }` is the commonest user
//! constructor. The user-`new` lane (`vm_user_new_lane`) already replays its
//! dispatch, but the call still pushes the method's frame, binds `%_`, runs
//! the body's ops (read `self` and `%_`, slip `%_`, build the extra named
//! arguments) and leaves through the method epilogue, around a `bless` the
//! bless lane then answers -- on bench-ctor about a quarter of a
//! construction, for a body that does nothing but forward.
//!
//! # The closed op list
//!
//! At the lane's install the method's compiled code is matched against one
//! shape ([`BlessForward::recognize`]), op by op:
//!
//! ```text
//! GetLocal(self) GetHashVar(%_) MakeSlip
//!   ( LoadConst(<Str key>) (GetHashVar(%_) | LoadConst(<inert value>)) MakeNamedArg )*
//! CallMethodMut { bless, target self, no modifier, not quoted }
//! DerefContainer
//! ```
//!
//! or, with the extra named arguments passed out-of-band
//! (`compiler::method_named_args`), the values alone,
//! `( GetHashVar(%_) | LoadConst(<inert value>) )*`, keyed by the call's
//! `NamedArgsSpec`.
//!
//! and nothing else: no other op, no closure, no phaser, no return type, an
//! implicit invocant and the implicit `*%_` only. Every op in that list is
//! pure apart from the final call. `self` is the type object; `|%_` hands
//! `bless` the pairs of `%_`, which holds exactly the call's named arguments,
//! so the replay passes the call's own pairs followed by the extra named
//! arguments, built by the same `exec_make_named_arg_op` from the same
//! values (`%_` is the hash the fast binder would have bound,
//! `implicit_method_named_slurpy`). The `bless` itself is the bless lane's:
//! `try_native_bless`, under that lane's memo (`bless_lane_hit`) and guards.
//!
//! # Falling back with nothing mutated
//!
//! The replay needs the bless lane to answer the `bless`: it is tried only
//! when the bless lane holds the class, and when the native `bless` declines,
//! the ordinary frame runs on the call's own arguments. No step before the
//! call has an effect outside the values it builds.
//!
//! What the frame alone would provide is not observable from this body: it
//! reads no lexical but `self`/`%_`, declares nothing, calls nothing but
//! `bless`, and has no `callsame`/`samewith`. A backtrace taken inside the
//! `bless` (a TWEAK that dies) has no `new` frame.

use super::*;

/// One extra named argument of a forwarding `new`'s `bless` call.
#[derive(Clone, Copy)]
enum ExtraValue {
    /// `:key(%_)`.
    SlurpyHash,
    /// `:key(<constant>)`, by constant index.
    Const(u32),
}

/// A recognized forwarding body (see the module doc).
pub(crate) struct BlessForward {
    /// The extra named arguments, in order: (key constant index, value).
    extras: Box<[(u32, ExtraValue)]>,
}

impl BlessForward {
    /// Match `def`'s compiled body against the closed op list.
    // Cost: O(o), o = ops of the body, once per class and generation.
    pub(crate) fn recognize(def: &crate::runtime::MethodDef) -> Option<Self> {
        let cc = def.compiled_code.as_deref()?;
        if def.return_type.is_some()
            || def.is_rw
            || def.is_raw
            || !def.param_defs.iter().all(|pd| {
                (pd.is_invocant && pd.implicit_invocant)
                    || (pd.slurpy && pd.name == "%_" && pd.type_constraint.is_none())
            })
        {
            return None;
        }
        let str_const = |idx: u32| cc.constants.get(idx as usize).and_then(Value::as_str);
        let is_slurpy = |idx: u32| str_const(idx) == Some("%_");
        let ops = &cc.ops;
        // A name test on the slot, not an env read (ADR-14843): the
        // receiver must be the method's own `self`, not `?CLASS` (a
        // subclass's `.new` would bless the declaring class instead).
        let self_slot = match ops.first()? {
            OpCode::GetLocal(s)
                if cc.locals_sym.get(*s as usize) == Some(&crate::symbol::wk::self_()) =>
            {
                *s
            }
            _ => return None,
        };
        match (ops.get(1)?, ops.get(2)?) {
            (OpCode::GetHashVar(n), OpCode::MakeSlip) if is_slurpy(*n) => {}
            _ => return None,
        }
        let mut extras = Vec::new();
        // The extra values a site passing them out-of-band leaves on the
        // stack, one op each; their keys are in the call's `NamedArgsSpec`.
        let mut bare: Vec<ExtraValue> = Vec::new();
        let mut pc = 3;
        let inert_value = |op: &OpCode| match op {
            OpCode::GetHashVar(n) if is_slurpy(*n) => Some(ExtraValue::SlurpyHash),
            OpCode::LoadConst(v)
                if cc
                    .constants
                    .get(*v as usize)
                    .is_some_and(Value::is_inert_scalar_store_payload) =>
            {
                Some(ExtraValue::Const(*v))
            }
            _ => None,
        };
        loop {
            // `bless(|%_, :key(v))` with `:key(v)` out-of-band
            // (`compiler::method_named_args`): the bare value, keyed by the
            // call's spec.
            if extras.is_empty()
                && let Some(value) = ops.get(pc).and_then(inert_value)
                && !matches!(ops.get(pc + 2), Some(OpCode::MakeNamedArg { .. }))
            {
                bare.push(value);
                pc += 1;
                continue;
            }
            match ops.get(pc)? {
                OpCode::LoadConst(k) if bare.is_empty() && str_const(*k).is_some() => {
                    let value = match ops.get(pc + 1)? {
                        OpCode::GetHashVar(n) if is_slurpy(*n) => ExtraValue::SlurpyHash,
                        OpCode::LoadConst(v)
                            if cc
                                .constants
                                .get(*v as usize)
                                .is_some_and(Value::is_inert_scalar_store_payload) =>
                        {
                            ExtraValue::Const(*v)
                        }
                        _ => return None,
                    };
                    match ops.get(pc + 2)? {
                        OpCode::MakeNamedArg {
                            readonly: false,
                            lazy: false,
                        } => {}
                        _ => return None,
                    }
                    extras.push((*k, value));
                    pc += 3;
                }
                OpCode::CallMethodMut {
                    name_idx,
                    arity,
                    target_slot: Some(t),
                    modifier_idx: None,
                    quoted: false,
                    named_spec_idx,
                    ..
                } if str_const(*name_idx) == Some("bless")
                    && *t == self_slot
                    && *arity as usize == 1 + extras.len() + bare.len() =>
                {
                    // Out-of-band extras: the spec names exactly the bare
                    // values' positions (after the `|%_` slip), in order,
                    // each a plain value.
                    match named_spec_idx {
                        None if bare.is_empty() => {}
                        Some(si) if !bare.is_empty() => {
                            let spec = cc.named_arg_specs.get(*si as usize)?;
                            if spec.entries.len() != bare.len() {
                                return None;
                            }
                            for (j, (e, value)) in spec.entries.iter().zip(&bare).enumerate() {
                                if e.pos as usize != j + 1 || e.wrap.is_some() || e.readonly {
                                    return None;
                                }
                                extras.push((e.key_idx, *value));
                            }
                        }
                        _ => return None,
                    }
                    let tail_ok = matches!(ops.get(pc + 1), Some(OpCode::DerefContainer))
                        && ops.len() == pc + 2;
                    return tail_ok.then(|| BlessForward {
                        extras: extras.into_boxed_slice(),
                    });
                }
                _ => return None,
            }
        }
    }
}

impl Interpreter {
    /// Run a forwarding `new` (`def`, recognized as `fwd`) for the type object
    /// `target` and the call's named arguments `args`, as its `bless` call.
    /// The arguments are moved into that call (the extra named arguments are
    /// appended to the same list); `Err` hands them back untouched, with
    /// nothing done, when the bless lane does not answer.
    // Cost: O(a + e), a = arguments, e = extra named arguments (plus the `%_`
    // hash when an extra passes it); the construction itself is `bless`'s.
    pub(super) fn try_user_new_forward(
        &mut self,
        def: &crate::runtime::MethodDef,
        fwd: &BlessForward,
        target: &Value,
        mut args: Vec<Value>,
    ) -> Result<Result<Value, RuntimeError>, Vec<Value>> {
        let ValueView::Package(class_sym) = target.view() else {
            return Err(args);
        };
        // The bless lane's proof that `Class.bless` reaches the native
        // `bless` (`vm_bless_lane`), and the guards its early form asks.
        if !self.bless_lane_hit(class_sym)
            || self
                .types
                .method_wrapped_on(class_sym, crate::symbol::wk::bless_method())
            || !self.native_bless_applies(target)
        {
            return Err(args);
        }
        let Some(cc) = def.compiled_code.as_deref() else {
            return Err(args);
        };
        // `|%_` hands `bless` the pairs of `%_`, which holds exactly the
        // call's named arguments (the implicit slurpy keeps the last of a
        // repeated key, as `bless`'s own `*%attrinit` does): pass the call's
        // pairs themselves, then the extra named arguments in order.
        let needs_slurpy = fwd
            .extras
            .iter()
            .any(|(_, v)| matches!(v, ExtraValue::SlurpyHash));
        let slurpy =
            needs_slurpy.then(|| Self::implicit_method_named_slurpy(&def.param_defs, &args));
        let own = args.len();
        args.reserve(fwd.extras.len());
        for &(key, value) in fwd.extras.iter() {
            self.stack.push(cc.constants[key as usize].clone());
            self.stack.push(match value {
                ExtraValue::SlurpyHash => slurpy.clone().unwrap_or(Value::NIL),
                ExtraValue::Const(v) => cc.constants[v as usize].clone(),
            });
            self.exec_make_named_arg_op(cc, false, false);
            args.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        if !crate::vm::vm_bless_lane::bless_lane_args_ok(&args) {
            args.truncate(own);
            return Err(args);
        }
        // The bless lane's stretch effect: a deferred `.map`/`.grep` argument
        // is reified for the built-in `bless` (a user `new` binds the Seq
        // itself, so the `new` call left it unread).
        if args
            .iter()
            .any(crate::vm::vm_ctor_early_lane::ctor_arg_may_hold_lazy)
            && let Err(e) = self.reify_map_grep_seq_method_args(
                target,
                crate::symbol::wk::bless_method(),
                &args,
            )
        {
            return Ok(Err(e));
        }
        // The sources the call site published describe the `new` call's own
        // arguments, not this `bless` call's.
        self.dispatch.set_pending_call_arg_sources_shared(None);
        let result = loan_env!(self, dispatch_bless(target, args));
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "bless-lane");
        Ok(result.map(Value::into_deref))
    }
}
