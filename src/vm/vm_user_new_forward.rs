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
//! and nothing else: no other op, no closure, no phaser, no return type, an
//! implicit invocant and the implicit `*%_` only. Every op in that list is
//! pure apart from the final call, and the replay runs the same op handlers
//! the frame would (`exec_make_slip_op`, `exec_make_named_arg_op`, the bless
//! lane's `try_bless_early_lane`, `DerefContainer`'s `into_deref`) on the
//! same values: `self` is the type object, and `%_` is the hash the fast
//! binder would have bound (`implicit_method_named_slurpy`).
//!
//! # Falling back with nothing mutated
//!
//! The replay needs the bless lane to answer the `bless`: it is tried only
//! when the bless lane holds the class, and when that lane declines, the
//! values the replay pushed are dropped and the ordinary frame runs on the
//! call's own arguments. No op before the call has an effect outside the
//! values it builds.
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
    /// The `bless` call's arity and argument sources (its `|` spread).
    arity: u32,
    arg_sources_idx: Option<u32>,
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
        let self_slot = match ops.first()? {
            OpCode::GetLocal(s) if cc.locals.get(*s as usize).map(String::as_str) == Some("self") => *s,
            _ => return None,
        };
        match (ops.get(1)?, ops.get(2)?) {
            (OpCode::GetHashVar(n), OpCode::MakeSlip) if is_slurpy(*n) => {}
            _ => return None,
        }
        let mut extras = Vec::new();
        let mut pc = 3;
        loop {
            match ops.get(pc)? {
                OpCode::LoadConst(k) if str_const(*k).is_some() => {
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
                    arg_sources_idx,
                    ..
                } if str_const(*name_idx) == Some("bless")
                    && *t == self_slot
                    && *arity as usize == 1 + extras.len() =>
                {
                    let tail_ok = matches!(ops.get(pc + 1), Some(OpCode::DerefContainer))
                        && ops.len() == pc + 2;
                    return tail_ok.then(|| BlessForward {
                        extras: extras.into_boxed_slice(),
                        arity: *arity,
                        arg_sources_idx: *arg_sources_idx,
                    });
                }
                _ => return None,
            }
        }
    }
}

impl Interpreter {
    /// Run a forwarding `new` (`def`, recognized as `fwd`) for the type object
    /// `target` and the named arguments `args`, as its `bless` call. `None`,
    /// with the stack as it was, when the bless lane does not answer.
    // Cost: O(a), a = arguments (the `%_` hash, its slip and the bless lane's
    // spread); the construction itself is `bless`'s.
    pub(super) fn try_user_new_forward(
        &mut self,
        def: &crate::runtime::MethodDef,
        fwd: &BlessForward,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cc = def.compiled_code.as_deref()?;
        let mark = self.stack.len();
        let slurpy = Self::implicit_method_named_slurpy(&def.param_defs, args);
        self.stack.push(target.clone());
        self.stack.push(slurpy.clone());
        if let Err(e) = self.exec_make_slip_op() {
            self.stack.truncate(mark);
            return Some(Err(e));
        }
        for &(key, value) in fwd.extras.iter() {
            self.stack.push(cc.constants[key as usize].clone());
            self.stack.push(match value {
                ExtraValue::SlurpyHash => slurpy.clone(),
                ExtraValue::Const(v) => cc.constants[v as usize].clone(),
            });
            self.exec_make_named_arg_op(cc, false, false);
        }
        match self.try_bless_early_lane(
            cc,
            crate::symbol::wk::bless_method(),
            fwd.arity as usize,
            None,
            false,
            fwd.arg_sources_idx,
        ) {
            Some(Ok(())) => {
                let value = self.stack.pop().unwrap_or(Value::NIL);
                self.stack.truncate(mark);
                Some(Ok(value.into_deref()))
            }
            Some(Err(e)) => {
                self.stack.truncate(mark);
                Some(Err(e))
            }
            None => {
                self.stack.truncate(mark);
                None
            }
        }
    }
}
