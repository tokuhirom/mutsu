//! Small methods inlined into a native specialized body (ADR-22989 N4, D5):
//! which calls are, what one checks at run time, and the helpers its code
//! asks. `vm_spec_native_callee` emits the callee's ops.
//!
//! When a body is lowered, each of its call sites has mostly settled on one
//! plan (`vm_spec_call_memo`). If the callee of that plan only computes a
//! value out of its receiver and its arguments, its ops are emitted in the
//! caller's code over the caller's operands. Nothing of it can be seen from
//! outside before its end: it raises nothing, calls nothing, and makes the one
//! store it may have (a setter's) last ([`spec_native_inline_store`]). So every
//! check that fails in it means "the call did not happen": what it computed
//! is dropped, and the caller's own `Call` op runs on the executor's arm with
//! its operands as they were.
//!
//! What the memo's entry depends on is asked again before each inlined call
//! ([`spec_native_inline_enter`]): the registry's generation (every
//! declaration, mixin and `.wrap`), the receiver's class, the arguments'
//! types, and the gates of a compiled body's entry.
//!
//! `MUTSU_SPEC_INLINE=off` keeps every call a call.

use super::vm_method_call_plan::MethodCallPlan;
use super::vm_spec_body::{SOp, SpecBody, SpecReturn};
use super::vm_spec_native::{NativeCtx, StepEnv};
use super::vm_spec_native_reads::{NO_WORD, from_word, into_word};
use super::vm_spec_target::SpecTarget;
use super::*;
use crate::opcode::spec_profile as sp;
use std::mem::ManuallyDrop;
use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering::Relaxed};

/// The longest callee that is inlined (ADR-22989 D5).
const MAX_INLINE_OPS: usize = 48;
/// The most calls inlined into one body.
const MAX_INLINE_SITES: usize = 16;
/// Failed runs of a site before its share of all runs is looked at.
const MIN_INLINE_MISSES: u32 = 32;

/// One call of a body that is inlined.
#[derive(Debug)]
pub(super) struct InlineSite {
    /// The caller's op.
    pub(super) at: usize,
    pub(super) arity: usize,
    generation: u64,
    class: Symbol,
    arg_keys: Box<[Symbol]>,
    plan: Arc<MethodCallPlan>,
    /// The callee, compiled for the site's argument kinds
    /// (`SpecBody::entry_tuple`). The executor never runs this copy.
    pub(super) spec: SpecBody,
    entries: AtomicU32,
    misses: AtomicU32,
}

impl InlineSite {
    /// The code the callee's `spec` was compiled from.
    // Cost: O(1).
    pub(super) fn body(&self) -> Option<&CompiledCode> {
        self.plan.spec_body_code()
    }

    /// Mostly failing: the call is made as any other.
    // Cost: O(1).
    fn given_up(&self) -> bool {
        let misses = self.misses.load(Relaxed);
        misses >= MIN_INLINE_MISSES && misses > self.entries.load(Relaxed) / 4
    }
}

/// Whether calls are inlined at all.
// Cost: O(1) after the first call.
fn inline_on() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| {
        !std::env::var("MUTSU_SPEC_INLINE").is_ok_and(|v| v.eq_ignore_ascii_case("off"))
    })
}

/// Whether an argument of kind `k` binds as itself to a plain parameter and
/// is no Pair: a number, a Bool, a string or an object.
// Cost: O(1).
fn argument_kind_ok(k: u32) -> bool {
    matches!(
        k,
        sp::KIND_INT | sp::KIND_NUM | sp::KIND_BOOL | sp::KIND_STR
    ) || (k != sp::KIND_MEGAMORPHIC && k & sp::KIND_INSTANCE != 0)
}

/// Whether op `i` of a callee of `arity` arguments is one
/// `vm_spec_native_callee` emits.
// Cost: O(1).
fn callee_op_ok(op: &SOp, i: usize, arity: usize, body: &CompiledCode) -> bool {
    match *op {
        SOp::Const(idx) => super::vm_spec_native_build::free_const_word(body, idx).is_some(),
        SOp::Param(p) | SOp::ParamCell(p) => usize::from(p) < arity,
        SOp::Arith(sym) => matches!(sym, b'+' | b'-' | b'*'),
        SOp::Accessor(name, ..) => accessor_name_ok(name),
        // Every jump goes forward: what an inlined callee costs is bounded.
        SOp::Jump(t) | SOp::JumpIfFalse(t) | SOp::JumpIfTrue(t) => usize::from(t) > i,
        SOp::Nil
        | SOp::Bool(_)
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::LocalGet(_)
        | SOp::LocalSet(_)
        | SOp::AttrStore(_)
        | SOp::Dup
        | SOp::Pop
        | SOp::Nip
        | SOp::Decont
        | SOp::DecontResult
        | SOp::Not
        | SOp::NumCmp(_)
        | SOp::Unscalar
        | SOp::NoArrayShare
        | SOp::ReplaceBelow(_)
        | SOp::NoSlip
        | SOp::Sink
        | SOp::Ret => true,
        _ => false,
    }
}

/// Whether the generated accessor `name` of an object is all the accessor op
/// of that name can mean.
// Cost: O(1).
pub(super) fn accessor_name_ok(name: Symbol) -> bool {
    name != crate::sym!("elems") && name != crate::sym!("Str")
}

/// Whether a callee stores into one attribute, once, and goes straight through.
/// The store is made at the callee's end, so nothing after it may read the
/// attribute through an object.
// Cost: O(n), n = ops.
fn one_last_store(spec: &SpecBody) -> bool {
    let stores = |op: &&SOp| matches!(op, SOp::AttrStore(_));
    let jumps = |op: &SOp| {
        matches!(
            op,
            SOp::Jump(_) | SOp::JumpIfFalse(_) | SOp::JumpIfTrue(_) | SOp::Ret
        )
    };
    let reads_object = |op: &SOp| matches!(op, SOp::Accessor(..));
    let Some(at) = spec.ops.iter().position(|op| stores(&op)) else {
        return false;
    };
    spec.ops.iter().filter(stores).count() == 1
        && !spec.ops.iter().any(jumps)
        && !spec.ops[at..].iter().any(reads_object)
}

/// Whether `spec`, compiled from `body` for `arity` arguments, can be
/// inlined.
// Cost: O(n), n = ops, at most `MAX_INLINE_OPS`.
fn inlinable(spec: &SpecBody, body: &CompiledCode, arity: usize) -> bool {
    spec.is_leaf()
        && (!spec.stores || one_last_store(spec))
        && !spec.asks_names
        && !spec.reads_package
        && spec.seeds.is_empty()
        && spec.typed_decls.is_empty()
        && spec.array_locals == 0
        && spec.hash_locals == 0
        && !spec.ops.is_empty()
        && spec.ops.len() <= MAX_INLINE_OPS
        && spec
            .ops
            .iter()
            .enumerate()
            .all(|(i, op)| callee_op_ok(op, i, arity, body))
}

impl Interpreter {
    /// The calls of `spec` to inline, in the order of their ops.
    // Cost: O(n), n = the body's ops and those of its small callees; once per
    // lowered body.
    pub(super) fn inline_sites(&self, spec: &SpecBody) -> Box<[InlineSite]> {
        if !inline_on() {
            return Box::default();
        }
        spec.ops
            .iter()
            .enumerate()
            .filter_map(|(at, op)| match *op {
                SOp::Call {
                    at: ip,
                    arity,
                    method,
                } => self.inline_site((spec.id, ip), at, (method, usize::from(arity))),
                // `self.get`: an accessor's name may be a method's.
                SOp::Accessor(method, _, ip) => self.inline_site((spec.id, ip), at, (method, 0)),
                _ => None,
            })
            .take(MAX_INLINE_SITES)
            .collect()
    }

    // Cost: O(n), n = the callee's ops.
    fn inline_site(
        &self,
        key: (u64, u16),
        at: usize,
        (method, arity): (Symbol, usize),
    ) -> Option<InlineSite> {
        let entry = self.spec_call_memo_settled(key, method, arity)?;
        let plan = &entry.plan;
        if !plan.lean
            || plan.container_params
            || plan.named_slurpy
            || plan.array_slurpy.is_some()
            || plan.attr_defaults != (false, false)
        {
            return None;
        }
        let kinds = entry.passed_kinds()?;
        if !kinds.iter().all(|k| argument_kind_ok(*k)) {
            return None;
        }
        let (cc, body) = (plan.def.compiled_code.as_deref()?, plan.spec_body_code()?);
        let mut spec = SpecBody::compile(SpecTarget::method(plan), cc, body, &[])?;
        spec.entry_tuple = kinds.into();
        if !inlinable(&spec, body, arity)
            || !spec.kinds_fix_arg_gate()
            || !self.param_types_fix_arg_gate(&plan.def)
        {
            if super::vm_spec_tier::spec_tier_why() {
                eprintln!(
                    "[mutsu spec-tier] not inlined: {}.{method} {:?}",
                    plan.owner, spec.ops
                );
            }
            return None;
        }
        Some(InlineSite {
            at,
            arity,
            generation: entry.generation,
            class: entry.class,
            arg_keys: entry.arg_keys().iter().copied().collect::<Option<_>>()?,
            plan: Arc::clone(plan),
            spec,
            entries: AtomicU32::new(0),
            misses: AtomicU32::new(0),
        })
    }
}

/// Run `f` on the run's environment, answering `None` for a panic: the
/// executor's arm makes the call again and raises it on its own path.
// Cost: that of `f`.
fn with_env<T>(
    ctx: *mut NativeCtx,
    f: impl FnOnce(&mut StepEnv<'_, '_>) -> Option<T>,
) -> Option<T> {
    // SAFETY: `ctx` is the `NativeCtx` `run_native` built on its own stack
    // frame and `env` that call's `StepEnv`, both live for the whole native
    // call; native code calls one helper at a time and holds no reference
    // into either, so this borrow is the only one.
    let env = unsafe { &mut *(*ctx).env.cast::<StepEnv<'_, '_>>() };
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| f(env))).unwrap_or(None)
}

/// The site native code was built with.
// Cost: O(1).
fn site_of<'a>(site: *const InlineSite) -> &'a InlineSite {
    // SAFETY: the address of an element of the running body's
    // `SpecBody::inlined`, a boxed slice that is set once before the code is
    // built and lives as long as the body, which outlives its run.
    unsafe { &*site }
}

/// 1 when the call of `site` on the object of word `target` (which its
/// holder keeps) may run inline, but for its arguments' types.
// Cost: O(1).
pub(super) extern "C" fn spec_native_inline_enter(
    ctx: *mut NativeCtx,
    site: *const InlineSite,
    target: u64,
) -> u64 {
    let site = site_of(site);
    if site.given_up() {
        return 0;
    }
    let entries = site.entries.load(Relaxed);
    site.entries.store(entries.saturating_add(1), Relaxed);
    let target = ManuallyDrop::new(from_word(target));
    let ok = with_env(ctx, |env| {
        let (interp, run, plan) = (&*env.interp, env.run, &*site.plan);
        (target.plain_instance_class() == Some(site.class)
            // `self` would be the `$`-held item, not the object.
            && !target.instance_is_itemized()
            && interp.types.registry_write_generation() == site.generation
            && interp.method_site_ic_gates_clear_for_replay()
            // The body's own stores may be to the callee's receiver.
            && env.stores.len == 0
            && !run.held_back
            && (!plan.private || (run.target.receiver && plan.owner == run.target.owner))
            && !super::vm_jit::user_infix_declared()
            && !interp.dispatch.compiled_bodies_miss_a_wrap()
            && interp.slot_frame_entry_ok(&plan.slot_atomic_names)
            // A light run has to be able to give up later on.
            && (!site.spec.stores
                || (run.light.is_none()
                    && interp.mark_ctx.store_flags_clear()
                    && interp.coherence.pending_alias_bind_names.is_empty())))
        .then_some(())
    });
    u64::from(ok.is_some())
}

/// 1 when the value of `word`, which its holder keeps, is of the type
/// `site` had as argument `i` and binds as itself.
// Cost: O(1).
pub(super) extern "C" fn spec_native_inline_arg(
    _ctx: *mut NativeCtx,
    site: *const InlineSite,
    word: u64,
    i: u32,
) -> u64 {
    let site = site_of(site);
    let arg = ManuallyDrop::new(from_word(word));
    let ok = (arg.is_inert_scalar_store_payload() || arg.plain_instance_class().is_some())
        && super::vm_method_site_ic::site_ic_simple_arg_key(&arg)
            == site.arg_keys.get(i as usize).copied();
    u64::from(ok)
}

/// `Attr(idx)` of `site`'s callee on the object of word `target`, which its
/// holder keeps.
// Cost: O(1).
pub(super) extern "C" fn spec_native_inline_attr(
    ctx: *mut NativeCtx,
    site: *const InlineSite,
    target: u64,
    idx: u32,
) -> u64 {
    let site = site_of(site);
    let target = ManuallyDrop::new(from_word(target));
    into_word(with_env(ctx, |env| {
        let cc = site.plan.def.compiled_code.as_deref()?;
        let body = site.body()?;
        env.interp.spec_attr_read_of(
            (&site.plan.def, cc, site.plan.owner),
            body,
            &target,
            idx as usize,
        )
    }))
}

/// The generated accessor of op `pc` of `spec` on the object `target`.
// Cost: O(1).
fn accessor(env: &mut StepEnv<'_, '_>, spec: &SpecBody, pc: u32, target: &Value) -> Option<Value> {
    use super::vm_method_kernel_run::AccessorRead;
    let SOp::Accessor(name, memo, _) = *spec.ops.get(pc as usize)? else {
        return None;
    };
    target.plain_instance_class()?;
    // What the body holds back may be this object's: the executor's op looks
    // there (`spec_pending_accessor`).
    if env.stores.len > 0 || env.run.held_back {
        return None;
    }
    let memos = &spec.accessor_slots;
    match env.interp.kernel_accessor_read(memos, memo, target, name) {
        AccessorRead::Value(v) => Some(v.into_value()),
        AccessorRead::Bail => env.interp.spec_accessor_any(memos, memo, target),
        AccessorRead::NotHeld => None,
    }
}

/// [`accessor`] in the running body.
// Cost: O(1).
pub(super) extern "C" fn spec_native_accessor(ctx: *mut NativeCtx, target: u64, pc: u32) -> u64 {
    let target = ManuallyDrop::new(from_word(target));
    into_word(with_env(ctx, |env| {
        accessor(env, env.run.spec, pc, &target)
    }))
}

/// [`accessor`] in `site`'s callee.
// Cost: O(1).
pub(super) extern "C" fn spec_native_inline_accessor(
    ctx: *mut NativeCtx,
    site: *const InlineSite,
    target: u64,
    pc: u32,
) -> u64 {
    let site = site_of(site);
    let target = ManuallyDrop::new(from_word(target));
    into_word(with_env(ctx, |env| accessor(env, &site.spec, pc, &target)))
}

/// The value of `word`, given up with this call, as `site`'s callee returns
/// it on the object of word `target` (`spec_return_value`, and the result
/// sharing of a finished method frame), or no value when the return check
/// leaves it to the frame.
// Cost: that of `spec_return_value`.
pub(super) extern "C" fn spec_native_inline_result(
    ctx: *mut NativeCtx,
    site: *const InlineSite,
    target: u64,
    word: u64,
) -> u64 {
    let site = site_of(site);
    let target = ManuallyDrop::new(from_word(target));
    let v = from_word(word);
    into_word(with_env(ctx, |env| {
        let cc = site.plan.def.compiled_code.as_deref()?;
        let v = env
            .interp
            .spec_return_value(&site.spec, SpecTarget::method(&site.plan), cc, v)?;
        let v = super::vm_method_body_run::method_frame_result_sharing(&target, v);
        Some(Interpreter::hllize_value(v))
    }))
}

/// Store the value of `word`, given up with this call, into the attribute
/// `idx` of the object of word `target`: the end of `site`'s callee. 0:
/// nothing was stored, and the call is to be made in full.
// Cost: O(1), plus the attribute's type check.
pub(super) extern "C" fn spec_native_inline_store(
    ctx: *mut NativeCtx,
    site: *const InlineSite,
    target: u64,
    word: u64,
    idx: u32,
) -> u64 {
    let site = site_of(site);
    let target = ManuallyDrop::new(from_word(target));
    let v = from_word(word);
    let done = with_env(ctx, |env| {
        if !super::vm_spec_attr_typed_store::attr_store_payload(&v) {
            return None;
        }
        let mut stores = super::vm_spec_run::SpecStores::new();
        stores.items[0] = (idx, v);
        stores.len = 1;
        let done = env
            .interp
            .commit_spec_stores(site.body()?, &target, &mut stores);
        *env.effected |= done;
        done.then_some(())
    });
    u64::from(done.is_some())
}

/// A check of `site`'s callee failed.
// Cost: O(1).
pub(super) extern "C" fn spec_native_inline_miss(site: *const InlineSite) -> u64 {
    let site = site_of(site);
    let misses = site.misses.load(Relaxed);
    site.misses.store(misses.saturating_add(1), Relaxed);
    NO_WORD
}

/// Whether a result that owns nothing leaves `spec` as it is.
// Cost: O(1).
pub(super) fn plain_result(spec: &SpecBody) -> bool {
    matches!(spec.ret, SpecReturn::Plain)
}
