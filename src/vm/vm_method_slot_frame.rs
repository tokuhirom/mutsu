//! Slot method frame (ADR-18393 stage 1, #18393).
//!
//! A planned lean method call (`vm_method_lean_frame`) whose body provably
//! never reaches the frame's name-keyed state runs here without that state:
//! no `Env` overlay (`Env::scoped_child`, the saved caller handle's restore),
//! no `$CALLER::` alias save/restore, no class-body statics or parameters
//! copied into an overlay by name, no readonly scope or parameter marks, no
//! per-call `method_body_package` / `state` scope, and only a slim call-frame
//! record (ADR-18393 D1): the slot window, the stack depth, the line, the
//! caller code and the env handle, tagged [`VmCallFrame::slot`].
//!
//! Soundness rests on two halves, one decided once per plan and one per call:
//!
//! - [`slot_frame_body_ok`] (per plan): every op of the body is one of a
//!   short list of slot/constant/arithmetic/truth-test ops and forward
//!   jumps whose execution reads no
//!   name and writes no name, every local the body reads is a plain local
//!   (`local_read_plain`), the body declares nothing and creates no closure,
//!   and no frame-plan slot is seeded from the env by name. An unknown op
//!   makes the plan ineligible, so a new op can only make this frame rarer,
//!   never wrong. (An arithmetic op on an object may still call user code,
//!   e.g. an `infix:<+>` candidate or a `.Numeric` coercion: that callee
//!   builds its own frame over the unchanged caller env, and `CALLER::` from
//!   it reads this frame's record and slots, ADR-0035 / ADR-18393 D3.)
//! - [`Interpreter::slot_frame_entry_ok`] (per call): the latches the
//!   `GetLocal` fast path depends on are still clear for this method's own
//!   slot names (an atomic variable elsewhere does not count) and no
//!   `$CALLER::` alias is live, so every `GetLocal` the body runs takes the
//!   slot-only fast path. A refusal runs the ordinary lean frame.
//!
//! Invariant (debug builds, ADR-18393 D3): the env handle at return is the
//! one the caller had at entry.

use super::*;
use crate::opcode::frame_needs::FrameNeeds;
use crate::vm::vm_method_frame_plan::LocalInit;
use mutsu_core::op_frame_class::FrameOpClass;

/// Whether the body of `def` (compiled as `cc`) can run in a slot frame:
/// see the module docs. Decided once per plan.
// Cost: O(n + l), n = ops, l = local slots.
pub(super) fn slot_frame_body_ok(
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    owner: Symbol,
) -> bool {
    if !slot_frame_flags_ok_but_return(def, cc) {
        return false;
    }
    slot_frame_ops_ok(def, cc, owner)
}

/// The per-plan half of [`slot_frame_body_ok`] that is not about the op
/// list or the return spec: no `is rw`, no free-variable write, no by-name
/// or reflective lookup, no topic, no routine state. A slot frame checks the
/// return specs [`Interpreter::slot_return_guard`] admits; a construction or
/// guard kernel (`vm_method_kernel_ctor`, `MethodKernel::compile_guard`),
/// which runs without any frame, asks it too and decides the spec itself.
// Cost: O(1).
pub(super) fn slot_frame_flags_ok_but_return(
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
) -> bool {
    !(def.is_rw
        // `reconcile_captured_readonly_ex` has work only for a code that
        // writes a free variable or an `is rw` method; the op list below
        // admits no write at all.
        || cc.frame_needs().any_of(SLOT_REFUSES)
        || !cc.nested_sub_written_free.is_empty()
        || cc.needs_reflective_capture)
}

/// The body features a slot frame does not provide.
const SLOT_REFUSES: FrameNeeds = FrameNeeds::NONE
    .with(FrameNeeds::FREE_VAR_WRITE)
    .with(FrameNeeds::NAME_LOOKUP)
    .with(FrameNeeds::TOPIC_READ)
    .with(FrameNeeds::TOPIC_WRITE)
    .with(FrameNeeds::ROUTINE_STATE);

/// The op-list half of [`slot_frame_body_ok`].
// Cost: O(n + l), n = ops, l = local slots.
fn slot_frame_ops_ok(def: &crate::runtime::MethodDef, cc: &CompiledCode, owner: Symbol) -> bool {
    slot_frame_ops_ok_reporting(def, cc, owner, None)
}

/// A sink for the ops [`slot_frame_ops_ok_reporting`] refuses.
type RefusalReport<'a> = dyn FnMut(&OpCode, FrameOpClass) + 'a;

/// [`slot_frame_ops_ok`], telling `report` each op it refuses (all of them,
/// not only the first) when one is given.
// Cost: O(n + l), n = ops, l = local slots.
fn slot_frame_ops_ok_reporting(
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    owner: Symbol,
    report: Option<&mut RefusalReport<'_>>,
) -> bool {
    let plan = def.frame_plan(owner, cc);
    // A parameter or the invocant: both are readonly bindings nothing may
    // rebind, so a call on one never needs the by-name rebinding machinery.
    // (The `CallMethod` the slot body turns `self.m()` into replays its plan
    // from the site cache, `vm_method_site_ic`.)
    let is_param_slot = |slot: u32| {
        matches!(
            plan.locals.get(slot as usize),
            Some(LocalInit::Param(_) | LocalInit::Invocant)
        )
    };
    // A local read or a method call, under these conditions.
    let slot_body_op_ok = |op: &OpCode| match op {
        OpCode::GetLocal(idx) => {
            cc.local_read_plain(*idx as usize) || slot_attr_read(cc, *idx as usize)
        }
        // A parameter's value, wrapped readonly for its caller: reads the
        // slot and the routine stack, no name.
        OpCode::ReadonlyParamLocal(idx) => {
            is_param_slot(*idx) && cc.local_read_plain(*idx as usize)
        }
        // A method call on a stack value with no arguments (`($r * 4).Int`):
        // like an arithmetic op on an object, it may run user code, which
        // builds its own frame over the unchanged caller env. With no
        // arguments, no slot of this frame is passed to the callee, so no
        // readonly parameter can be bound `is rw` (ADR-18393 D2
        // `READONLY_OBS`). With arguments, the same holds as long as every
        // argument is a temporary the body computed (`$a + 1`, a constant),
        // never a local's own value: `call_arg_kinds` below.
        // Arguments that are a parameter's own value are admitted by
        // `call_arg_kinds`, which has the frame mark those parameters
        // readonly (ADR-22636 D5).
        OpCode::CallMethod {
            modifier_idx: None, ..
        } => true,
        // The same call on one of this method's parameters (`$s.chars`) or
        // on the invocant (`self.describe()`).
        // `CallMethodMut` treats its receiver as a variable it may rebind,
        // which it does by name; a lean parameter is a readonly binding that
        // nothing may rebind, so the slot frame's copy of the body
        // (`slot_frame_body_code`) holds it as the `CallMethod` on the
        // parameter's value it is, which never reaches the by-name machinery.
        // `.VAR` asks about the variable itself and keeps the lean frame
        // (#19266).
        // A private call on the invocant (`self!m(...)`): the invocant is a
        // readonly binding nothing may rebind, as a parameter is. The slot
        // body keeps it a `CallMethodMut`, whose private dispatch arm sees a
        // wrap of the private method.
        OpCode::CallMethodMut {
            target_slot: Some(slot),
            modifier_idx: Some(modifier),
            quoted: false,
            named_spec_idx: None,
            ..
        } => {
            matches!(plan.locals.get(*slot as usize), Some(LocalInit::Invocant))
                && cc.const_sym(*modifier) == crate::sym!("!")
        }
        OpCode::CallMethodMut {
            name_idx,
            target_slot: Some(slot),
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            arg_sources_idx,
            ..
        } => {
            let name = cc.const_sym(*name_idx);
            // A container-protocol method (`BIND-KEY`, `push`, ...) on an
            // `is Hash`/`is Array` instance is delegated to its storage only
            // by `CallMethodMut`'s own arm, which the `CallMethod` of the
            // slot body would not reach.
            (is_param_slot(*slot)
                && name != crate::sym!("VAR")
                && !container_protocol_method(name.as_str()))
                // A query on a scalar attribute (`$!text.defined`): the slot
                // body reads the attribute through its site and calls the
                // method on the value. These built-in queries never rebind
                // their receiver, so `CallMethodMut`'s by-name write-back has
                // nothing to do; any other name keeps the lean frame.
                || (arg_sources_idx.is_none()
                    && slot_attr_read(cc, *slot as usize)
                    && attr_query_name(name))
        }
        // A call on a type word (`Node.new(:$v)`): the word is replayed
        // (`vm_method_slot_replay`), and the call's by-name receiver
        // bookkeeping reads only that word, which the replay guard holds to
        // its type.
        OpCode::CallMethodMut {
            name_idx,
            target_slot: None,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            ..
        } => {
            cc.const_sym(*name_idx) != crate::sym!("VAR")
                && super::vm_method_slot_replay::replayable_type_word(
                    cc.const_sym(*target_name_idx).as_str(),
                )
        }
        _ => false,
    };
    // The op classes a slot body admits (ADR-22636 D1). `Pure` ops read and
    // write no name and no slot; an arithmetic op, a comparison, `~` or a
    // truth test on an object may still call user code (an `infix:<+>`
    // candidate, a `.Numeric`/`.Str`/`.Bool`), which builds its own frame
    // over the unchanged caller env. Their jumps must land forward inside
    // the body (`forward_target`), which keeps the stack model of
    // `call_arg_kinds` a single pass. `return` is caught by the
    // shared body loop for this frame's callable id; its one by-name read, a
    // lexically rebound `&return`, is refused per call
    // (`slot_frame_entry_ok`). Every other class keeps the lean frame.
    let op_ok = |op: &OpCode| match op.frame_class() {
        FrameOpClass::Pure => true,
        FrameOpClass::LocalRead | FrameOpClass::MethodCall => slot_body_op_ok(op),
        FrameOpClass::Decl => slot_decl_ok(cc, op, &is_param_slot),
        // A type word, replayed from the lean frame's answer under per-call
        // guards (ADR-22636 D3, `vm_method_slot_replay`).
        FrameOpClass::NameRead => matches!(op, OpCode::GetBareWord(idx, _)
            if super::vm_method_slot_replay::replayable_type_word(cc.const_sym(*idx).as_str())),
        FrameOpClass::LocalWrite
        | FrameOpClass::NameWrite
        | FrameOpClass::Closure
        | FrameOpClass::RoutineState
        | FrameOpClass::Dispatch
        | FrameOpClass::Reflective
        | FrameOpClass::Phaser => false,
        // The request for the container of the call right behind it
        // (`self.w + self.h` beside a setter): a flag only that call takes.
        FrameOpClass::Unsupported => matches!(op, OpCode::MarkAccessorRefContext),
    };
    let ops_ok = match report {
        None => cc.ops.iter().all(op_ok),
        Some(report) => cc.ops.iter().fold(true, |all, op| {
            let ok = op_ok(op);
            if !ok {
                report(op, op.frame_class());
            }
            all && ok
        }),
    };
    // Each parameter seeds one slot: the slot frame moves its argument in.
    let mut seeded: u64 = 0;
    let params_unique = plan.locals.iter().all(|init| match init {
        LocalInit::Param(idx) if *idx < 64 => {
            let bit = 1u64 << idx;
            let fresh = seeded & bit == 0;
            seeded |= bit;
            fresh
        }
        LocalInit::Param(_) => false,
        _ => true,
    });
    ops_ok
        && call_arg_kinds(cc, &is_param_slot).is_some()
        && params_unique
        && plan
            .locals
            .iter()
            .enumerate()
            .all(|(slot, init)| !matches!(init, LocalInit::Outer) || declared_first(cc, slot))
}

/// [`call_arg_kinds`] for `def`'s body, with the parameters and the invocant
/// its frame plan seeds: `Some(true)` when a call may take a parameter's own
/// value, so the slot frame marks the parameters readonly.
// Cost: O(n), n = ops, once per plan.
pub(super) fn slot_body_passes_params(
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    owner: Symbol,
) -> Option<bool> {
    let plan = def.frame_plan(owner, cc);
    call_arg_kinds(cc, &|slot: u32| {
        matches!(
            plan.locals.get(slot as usize),
            Some(LocalInit::Param(_) | LocalInit::Invocant)
        )
    })
}

/// Whether the declaration op `op` (`FrameOpClass::Decl`) may run in a slot
/// frame: a plain `my $x` / `my $x = e` of a scalar local that is no
/// parameter, attribute or dynamic, with no type and no bind, whose slot the
/// body reads plainly. Such a body runs with an overlay
/// ([`slot_body_declares`]).
// Cost: O(1).
fn slot_decl_ok(cc: &CompiledCode, op: &OpCode, is_param_slot: &dyn Fn(u32) -> bool) -> bool {
    let plain_local = |slot: u32| {
        !is_param_slot(slot)
            && cc.local_attr_key(slot as usize).is_none()
            && cc.local_read_plain(slot as usize)
            && cc.declared_constraint(slot as usize)
                == crate::binding_desc::DeclaredConstraint::Untyped
    };
    match op {
        OpCode::SetVarDynamic {
            dynamic: false,
            local_slot: Some(slot),
            type_follows: false,
            bind_declaration: false,
            shadows_by_name: false,
            ..
        } => plain_local(*slot),
        OpCode::SetLocalDecl {
            slot,
            typechecked: false,
            ..
        } => plain_local(*slot),
        _ => false,
    }
}

/// Whether the local `slot`, which the frame plan would seed from the outer
/// env by name (`LocalInit::Outer`), is a `my` of this body that every path
/// declares before it touches the slot: a fresh declaration
/// (`SetVarDynamic` with a reset) no jump skips, before any other op that
/// names the slot. The slot frame then seeds it with Nil, which the
/// declaration overwrites before anything reads it.
// Cost: O(n), n = ops, once per plan.
fn declared_first(cc: &CompiledCode, slot: usize) -> bool {
    let Some(at) = cc.ops.iter().position(|op| {
        matches!(op, OpCode::SetVarDynamic { local_slot: Some(s), reset, .. }
            if *s as usize == slot && *reset != crate::opcode::DeclReset::Keep)
    }) else {
        return false;
    };
    cc.ops[..at].iter().enumerate().all(|(i, op)| match op {
        OpCode::GetLocal(s) | OpCode::SetLocalDecl { slot: s, .. } => *s as usize != slot,
        OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) | OpCode::Jump(t) => {
            forward_target(*t, i, cc.ops.len()).is_some_and(|t| t <= at)
        }
        _ => true,
    })
}

/// Whether the admitted slot body `cc` declares a `my`
/// ([`slot_decl_ok`]): its slot frame then keeps a full call-frame record
/// and an overlay for the declaration's bookkeeping.
// Cost: O(n), n = ops, once per plan.
pub(super) fn slot_body_declares(cc: &CompiledCode) -> bool {
    cc.ops
        .iter()
        .any(|op| op.frame_class() == FrameOpClass::Decl)
}

/// A stack value that may be a parameter's (or the invocant's) own value.
const ARG_PARAM: u8 = 1;
/// A stack value that may be another local's own value (a `my`, an
/// attribute).
const ARG_LOCAL: u8 = 2;

/// How the method calls of the admitted body `cc` take their arguments:
/// `None` when an argument may be a local's own value (a `my`, an attribute)
/// or the stack model cannot follow the body; else whether an argument may
/// be a parameter's own value (`passes_params`).
///
/// A slot frame keeps no readonly scope of its own, so a slot value passed
/// on would reach an `is rw` / `is raw` callee parameter unguarded. A
/// temporary (an arithmetic or call result, a constant) is refused by that
/// callee exactly as in the lean frame (ADR-18393 D2 `READONLY_OBS`). A
/// parameter is admitted when the frame marks it readonly as the lean frame
/// does (ADR-22636 D5): a body that passes one runs with a full call-frame
/// record. A local is refused: a callee could write it back by name. The
/// receiver of a call may be any slot.
///
/// Runs over the closed op list `slot_frame_body_ok` admits, in one pass
/// (its jumps all go forward, so a jump target's incoming stacks are all
/// known when it is reached).
// Cost: O(n), n = ops.
fn call_arg_kinds(cc: &CompiledCode, is_param_slot: &dyn Fn(u32) -> bool) -> Option<bool> {
    // One entry per stack value: which slots' own values it may be
    // (`ARG_PARAM` / `ARG_LOCAL` bits, 0 for a temporary).
    let mut stack: Vec<u8> = Vec::new();
    let mut passes_params = false;
    // The stack a forward jump carries to its target, merged per target.
    let mut at_target: Vec<(usize, Vec<u8>)> = Vec::new();
    // Whether the op being visited can be reached by falling through.
    let mut live = true;
    let n = cc.ops.len();
    for (i, op) in cc.ops.iter().enumerate() {
        // Join the stacks that jumps carry here with the fall-through one.
        let mut k = 0;
        while k < at_target.len() {
            if at_target[k].0 != i {
                k += 1;
                continue;
            }
            let (_, carried) = at_target.swap_remove(k);
            if !live {
                stack = carried;
                live = true;
            } else if !merge_stack(&mut stack, &carried) {
                return None;
            }
        }
        if !live {
            // Dead code with no jump into it: not a shape the compiler emits.
            return None;
        }
        match op {
            OpCode::GetLocal(slot) => stack.push(if is_param_slot(*slot) {
                ARG_PARAM
            } else {
                ARG_LOCAL
            }),
            OpCode::ReadonlyParamLocal(_) => stack.push(ARG_PARAM),
            OpCode::GetBareWord(..)
            | OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse => stack.push(0),
            OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Pow
            | OpCode::NativeIntArithmetic { .. }
            | OpCode::Mod
            | OpCode::IntDiv
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::Concat => {
                if stack.len() < 2 {
                    return None;
                }
                stack.truncate(stack.len() - 2);
                stack.push(0);
            }
            OpCode::Negate | OpCode::Not => {
                let top = stack.last_mut()?;
                *top = 0
            }
            // The value passes through, still the slot's own when it was.
            OpCode::Itemize
            | OpCode::ItemizeArg
            | OpCode::DerefContainer
            | OpCode::DerefResult
            | OpCode::ContainerizePair
            | OpCode::ReadonlyParamCell
            | OpCode::ReadonlyParamCellTyped(_) => {
                if stack.is_empty() {
                    return None;
                }
            }
            OpCode::Dup => match stack.last() {
                Some(&top) => stack.push(top),
                None => return None,
            },
            OpCode::Pop => {
                stack.pop()?;
            }
            OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) | OpCode::Jump(t) => {
                let t = forward_target(*t, i, n)?;
                // `JumpIfFalse` consumes its condition; `JumpIfTrue` keeps it
                // as the `||` result; `Jump` carries the stack as it is.
                if matches!(op, OpCode::JumpIfFalse(_)) && stack.pop().is_none() {
                    return None;
                }
                if matches!(op, OpCode::JumpIfTrue(_)) && stack.is_empty() {
                    return None;
                }
                match at_target.iter_mut().find(|(at, _)| *at == t) {
                    Some((_, carried)) => {
                        if !merge_stack(carried, &stack) {
                            return None;
                        }
                    }
                    None => at_target.push((t, stack.clone())),
                }
                if matches!(op, OpCode::Jump(_)) {
                    live = false;
                }
            }
            OpCode::Return | OpCode::SetLocalDecl { .. } => {
                stack.pop()?;
                // `$x or return $y`: the return leaves the frame (a rebound
                // `&return` keeps the lean one), so only the jump carries a
                // stack to the join behind it.
                if matches!(op, OpCode::Return) && at_target.iter().any(|(t, _)| *t == i + 1) {
                    live = false;
                }
            }
            // A declaration's preparation, a flag: no stack effect.
            OpCode::SetVarDynamic { .. } | OpCode::MarkAccessorRefContext => {}
            OpCode::CallMethod { arity, .. } | OpCode::CallMethodMut { arity, .. } => {
                let arity = *arity as usize;
                if stack.len() < arity + 1 {
                    return None;
                }
                let args_at = stack.len() - arity;
                if stack[args_at..].iter().any(|&kind| kind & ARG_LOCAL != 0) {
                    return None;
                }
                passes_params |= stack[args_at..].iter().any(|&kind| kind & ARG_PARAM != 0);
                stack.truncate(args_at - 1);
                stack.push(0);
            }
            _ => return None,
        }
    }
    // A jump to the end lands where the body's value is taken.
    for (_, carried) in at_target {
        if !live {
            live = true;
            stack = carried;
        } else if !merge_stack(&mut stack, &carried) {
            return None;
        }
    }
    Some(passes_params)
}

/// Join two stacks that meet at a jump target: they must be equally deep,
/// and a value may be a slot's own if it may be on either path.
// Cost: O(d), d = stack depth.
fn merge_stack(into: &mut [u8], other: &[u8]) -> bool {
    if into.len() != other.len() {
        return false;
    }
    for (a, b) in into.iter_mut().zip(other) {
        *a |= *b;
    }
    true
}

/// The op index a jump at `at` lands on, when it is forward and inside the
/// body of `n` ops (`n` itself is the end); `None` otherwise. A slot body
/// and a method kernel admit only forward jumps, so one pass in op order
/// sees every path into an op before the op.
// Cost: O(1).
pub(super) fn forward_target(target: i32, at: usize, n: usize) -> Option<usize> {
    let t = usize::try_from(target).ok()?;
    (t > at && t <= n).then_some(t)
}

/// The methods an `is Hash`/`is Array` (or `Map`/`List`) instance delegates
/// to its storage through `CallMethodMut`'s arm (`vm_hash_subclass_delegate`,
/// the array-storage block of `vm_call_method_mut_ops`): a slot body keeps
/// the lean frame for a call of one of them on a parameter or the invocant.
// Cost: O(1).
fn container_protocol_method(name: &str) -> bool {
    matches!(
        name,
        "AT-KEY"
            | "ASSIGN-KEY"
            | "BIND-KEY"
            | "DELETE-KEY"
            | "EXISTS-KEY"
            | "AT-POS"
            | "ASSIGN-POS"
            | "BIND-POS"
            | "DELETE-POS"
            | "EXISTS-POS"
            | "STORE"
            | "push"
            | "pop"
            | "shift"
            | "unshift"
            | "append"
            | "prepend"
            | "splice"
    )
}

/// The built-in queries a slot body may call on a scalar attribute in place
/// (`$!text.defined`): none rebinds its receiver.
// Cost: O(1).
fn attr_query_name(name: Symbol) -> bool {
    crate::sym_in!(
        name,
        "defined" | "Bool" | "so" | "not" | "chars" | "elems" | "Str" | "Int" | "Numeric"
    )
}

/// The name mask of `cc`'s local slots and upvalues, for
/// [`Interpreter::slot_frame_entry_ok`]. An attribute slot (`$!x`) is entered
/// under its bare name as well, the spelling an `atomicint` attribute could be
/// registered under.
// Cost: O(l·m), l = local slots and upvalues, m = name bytes, once per plan.
pub(super) fn slot_frame_atomic_names(cc: &CompiledCode) -> crate::local_read_names::NameMask {
    crate::local_read_names::NameMask::of(
        cc.locals
            .iter()
            .flat_map(|name| {
                let bare = name
                    .strip_prefix('$')
                    .and_then(|rest| rest.strip_prefix(['!', '.']));
                std::iter::once(name.as_str()).chain(bare)
            })
            .chain(cc.upvalue_syms.iter().map(|name| name.as_str())),
    )
}

/// Whether local slot `idx` of `cc` is a scalar attribute (`$!x`, `$.x`),
/// which a slot frame reads from the receiver's attribute cell
/// ([`Interpreter::slot_frame_attr_read`]) rather than by name.
// Cost: O(1) (the memoized `local_attr_key` table).
pub(super) fn slot_attr_read(cc: &CompiledCode, idx: usize) -> bool {
    matches!(cc.local_attr_key(idx), Some((_, _, '$')))
}

/// Whether the slot body `cc` reads any scalar attribute.
// Cost: O(n), n = ops.
pub(super) fn slot_body_reads_attrs(cc: &CompiledCode) -> bool {
    cc.ops.iter().any(|op| {
        matches!(op, OpCode::GetLocal(idx)
            if !cc.local_read_plain(*idx as usize) && slot_attr_read(cc, *idx as usize))
    })
}

/// The body a slot frame runs for `cc`, which [`slot_frame_body_ok`] admitted:
/// a copy whose admitted `CallMethodMut` on a parameter is the `CallMethod` on
/// the value it is (same name and arguments, receiver on the stack, as the
/// `GetLocal` before it left it), marked [`CompiledCode::slot_frame_body`].
/// Built once per call plan. The copy starts with cold per-chunk caches
/// (`MethodSiteCaches` clone cold), and nothing keys on its address except
/// those caches and the JIT, which compiles it as its own chunk.
// Cost: O(n), n = ops, once per plan.
pub(super) fn slot_frame_body_code(cc: &CompiledCode) -> CompiledCode {
    let mut body = cc.clone();
    for op in &mut body.ops {
        // A private call keeps its own dispatch arm
        // (`try_private_compiled_mut_dispatch`), which sees a wrap.
        if let OpCode::CallMethodMut {
            name_idx,
            arity,
            target_slot: Some(_),
            modifier_idx: None,
            quoted: false,
            arg_sources_idx,
            named_spec_idx: None,
            ..
        } = *op
        {
            *op = OpCode::CallMethod {
                name_idx,
                arity,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx,
            };
        }
    }
    body.slot_frame_body = true;
    body
}

impl Interpreter {
    /// For a method with a return spec, the type name whose binding the slot
    /// frame's check of that spec depends on, when the plan may run it in a
    /// slot frame (`Some(Some(name))`); `Some(None)` for a method with no
    /// spec; `None` when the spec keeps the lean frame.
    ///
    /// Admitted: a user class (`--> Node`, `--> Node:D`) and a plain core
    /// type that names itself for `owner` (`--> Int`): the checks the lean
    /// frame runs without reading the frame (`finalize_planned_return`).
    /// When a value fails the fast answer, the general check resolves the
    /// name through the env the slot frame shares with its caller, where the
    /// lean frame's root resolves it through the method's unit: per call,
    /// [`slot_return_guard_ok`] holds both to the global type (ADR-22636 D3's
    /// latches). Anything else (a definite value, a subset, a coercion, a
    /// parameterized type) keeps the lean frame.
    // Cost: O(k) in the spec's length plus a few registry probes, once per
    // plan.
    pub(super) fn slot_return_guard(
        &mut self,
        def: &crate::runtime::MethodDef,
        owner: Symbol,
    ) -> Option<Option<Symbol>> {
        let Some(spec) = def.return_type.as_deref() else {
            return Some(None);
        };
        let base = spec.strip_suffix(":D").unwrap_or(spec);
        let admitted = crate::vm::vm_method_lean_return::lean_user_class_return(self, spec)
            || (base.len() == spec.len()
                && def
                    .return_type_sym()
                    .and_then(|sym| self.method_return_fast(owner, sym))
                    .is_some());
        admitted.then(|| Some(Symbol::intern(base)))
    }
}

/// The per-call half of [`Interpreter::slot_return_guard`]: no frame anywhere
/// holds a lexical `name` and no env binds it to anything but its own type
/// object, so every chain resolves it as the method's unit does.
// Cost: O(1).
#[inline]
pub(super) fn slot_return_guard_ok(name: Symbol) -> bool {
    !crate::symbol::may_have_lexical_storage(name) && !crate::symbol::may_bind_foreign(name)
}

impl Interpreter {
    /// The per-call half of the slot frame's admission (module docs).
    // Cost: O(1).
    #[inline]
    pub(super) fn slot_frame_entry_ok(
        &self,
        atomic_names: &crate::local_read_names::NameMask,
    ) -> bool {
        // The `GetLocal` fast path's question, as its own arm asks it
        // (`local_fast_read_name_ok`, #20949): an atomic variable
        // is a fact of its name, so one elsewhere in the program (Cro's `cas`
        // counters) refuses only a frame whose own slots could be it. The
        // mask covers every local, attribute slots included, so it also
        // stands for the attribute read below.
        !atomic_names.any_possible()
            // A `return` would look a rebound `&return` up by name.
            && !crate::env::return_rebound_possible()
            // The attribute read below answers from the instance cell; the
            // general `GetLocal` arm consults an atomic registration, a
            // cross-thread dirty copy or a container request first, so any
            // of those keeps the lean frame.
            && !self.threads.shared_vars_dirty_any()
    }

    /// `GetLocal` of a scalar attribute in a slot frame (`slot_attr_read`):
    /// the receiver is slot 0, and its attribute cell is the only storage the
    /// read can mean (a slot-frame owner is never a role, never a CStruct,
    /// and [`Self::slot_frame_entry_ok`] ruled out every name-keyed answer).
    /// When the cell holds no such attribute the answer is Nil, which is what
    /// the lean frame's seed from that same cell would have held.
    // Cost: O(1) — one attribute-site read (a cache miss costs the general
    // attribute resolution, O(m), m = mixin layers).
    pub(super) fn slot_frame_attr_read(&mut self, code: &CompiledCode, idx: usize) {
        // The site's cached layout slot, read off the receiver in slot 0
        // without cloning it: a slot-frame owner is never a role (whose
        // attribute reads the site cache refuses), and the receiver of a
        // planned call is an ordinary instance.
        if let Some((layout_id, slot)) = code.attr_sites.cached(code.attr_site_words(), idx)
            && let Some(receiver) = self.locals.first()
            && let ValueView::Instance { attributes, .. } = receiver.view()
        {
            let map = attributes.as_map();
            if map.layout().is_some_and(|layout| layout.id() == layout_id)
                && !map.has_undeclared()
                && let Some(val) = map.slot_vivify(slot)
            {
                let val = val.deref_container();
                drop(map);
                self.stack.push(val);
                return;
            }
        }
        if let Some(val) = self.read_self_attr_cell_slot(code, idx) {
            self.stack.push(val);
            return;
        }
        self.stack.push(Value::NIL);
    }

    /// Run a planned lean call in a slot frame. The caller checked
    /// [`Self::lean_args_ok`] and [`Self::slot_frame_entry_ok`].
    // Cost: O(p + l), p = parameters, l = local slots, plus the body.
    pub(super) fn call_compiled_method_slot(
        &mut self,
        call: &super::vm_method_lean_frame::LeanMethodCall<'_>,
        args: Vec<Value>,
        base: Value,
        resume: Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        let unit = self.io.unit_of_source_sym(call.cc.source_file);
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let result = self.call_compiled_method_slot_in_unit(call, args, base, resume);
        self.current_unit = saved_unit;
        result.map_err(|err| {
            self.binder_error_in_method(
                err,
                call.owner_sym,
                call.method_sym,
                call.method_def,
                call.cc,
            )
        })
    }

    fn call_compiled_method_slot_in_unit(
        &mut self,
        call: &super::vm_method_lean_frame::LeanMethodCall<'_>,
        args: Vec<Value>,
        base: Value,
        resume: Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Result<(Value, Option<AttrMap>), RuntimeError> {
        crate::guard_native_stack!(
            self,
            self.call_compiled_method_slot_in_unit(call, args, base, resume)
        );
        let &super::vm_method_lean_frame::LeanMethodCall {
            owner_sym,
            method_sym,
            method_def,
            cc,
            compiled_fns,
            role_context,
            ..
        } = call;
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);

        // The slim record (ADR-18393 D1). No env overlay: the body reads and
        // writes no name (module docs), so it runs on the caller's handle.
        #[cfg(debug_assertions)]
        let entry_env = self.env().clone();
        // A body that declares a `my` runs its declarations as the lean frame
        // does (ADR-22636 stage 2c): a full call-frame record, whose readonly
        // scope and side registers take the declaration's name-keyed
        // bookkeeping, and an overlay of its own that takes whatever the
        // declaration writes into the env. Nothing reads those names back by
        // name: the body reads its locals from their slots, and a `my` is
        // invisible to callees.
        if call.slot_overlay {
            self.push_call_frame();
            let overlay = crate::env::Env::scoped_child(self.env().clone());
            self.set_env(overlay);
        } else if call.slot_marks_params {
            self.push_call_frame();
        } else {
            self.push_slot_call_frame();
        }
        // A body that passes a parameter on marks the parameters readonly
        // as the lean frame does, so an `is rw` callee refuses them
        // (ADR-22636 D5); the frame's readonly scope drops the marks.
        if call.slot_marks_params {
            self.mark_fast_method_params_readonly(method_def);
        }
        let saved_stack_depth = self.stack.len();
        self.types.push_method_class_sym(owner_sym, Some(false));

        // Bind into slots: the invocant, then each positional argument.
        let class_val = Value::package(owner_sym);
        self.dispatch.discard_pending_call_arg_sources();
        self.locals.refill_slots(cc.locals.len());
        {
            // Lean parameters are the plain invocant, positional `$`
            // scalars in order, and the implicit `*%_` (`lean_param_ok_where`).
            let inv_pd = method_def.param_defs.iter().find(|pd| pd.is_invocant);
            // An arrival from the raw-invocant channel, else the receiver
            // itself, borrowed: each slot it seeds takes its own copy.
            let arrival = inv_pd.and_then(|pd| {
                self.dispatch
                    .take_implicit_self_invocant_arrival_sym(method_sym, Some(pd))
            });
            let invocant: &Value = arrival.as_ref().unwrap_or(&base);
            // A plain named parameter (`lean_plain_named_ok`) is bound by the
            // fast binders' shared named arm, before the positional
            // arguments are moved into their slots.
            let mut named_values: Vec<(usize, Value)> = Vec::new();
            for (idx, pd) in method_def.param_defs.iter().enumerate() {
                if pd.named && !pd.slurpy {
                    let (val, _) =
                        self.bind_named_param_fast(owner_sym, method_def, idx, pd, &args, None);
                    named_values.push((idx, val));
                }
            }
            // The positional parameters take the positional arguments in
            // order; a named argument (a `Pair`) binds by name. Parameter
            // `idx` takes the positional argument numbered by the positional
            // parameters before it (counted per call: no allocation, #22743).
            let positional_of = |idx: usize| {
                let pd = method_def.param_defs.get(idx)?;
                (!pd.is_invocant && !pd.slurpy && !pd.named).then(|| {
                    method_def.param_defs[..idx]
                        .iter()
                        .filter(|pd| !pd.is_invocant && !pd.slurpy && !pd.named)
                        .count()
                })
            };
            // Each parameter seeds exactly one slot (`slot_frame_body_ok`), so
            // its argument is moved into it rather than cloned and dropped.
            let mut args: Vec<Value> = if !args.iter().any(Value::is_string_pair_value) {
                args
            } else {
                args.into_iter()
                    .filter(|a| !a.is_string_pair_value())
                    .collect()
            };
            let mut param_value = |this: &Self, idx: usize| -> Value {
                match method_def.param_defs.get(idx) {
                    Some(pd) if pd.is_invocant => invocant.clone(),
                    Some(pd) if pd.slurpy => Value::NIL,
                    Some(pd) if pd.named => named_values
                        .iter_mut()
                        .find(|(i, _)| *i == idx)
                        .map(|(_, v)| std::mem::replace(v, Value::NIL))
                        .unwrap_or(Value::NIL),
                    _ => positional_of(idx)
                        .and_then(|pos| args.get_mut(pos))
                        .map(|v| {
                            this.itemize_method_param(
                                method_def,
                                idx,
                                std::mem::replace(v, Value::NIL),
                            )
                        })
                        .unwrap_or(Value::NIL),
                }
            };
            let plan = method_def.frame_plan(owner_sym, cc);
            for (i, init) in plan.locals.iter().enumerate() {
                let value = match *init {
                    LocalInit::Param(idx) => param_value(self, idx as usize),
                    LocalInit::Invocant => base.clone().with_instance_itemized(false),
                    LocalInit::Class => class_val.clone(),
                    LocalInit::Role => role_context.map_or(Value::NIL, Value::package),
                    LocalInit::Nil | LocalInit::Declared => Value::NIL,
                    LocalInit::Topic => Value::package(crate::symbol::wk::any()),
                    // An attribute slot is never read from the slot in a slot
                    // frame: a scalar one is read from the receiver's cell
                    // (`slot_frame_attr_read`, which answers Nil itself when the
                    // cell has no such attribute, as this seed would), and the
                    // body admits no other access to one (`slot_frame_body_ok`).
                    LocalInit::AttrPrivate { .. }
                    | LocalInit::AttrPublic { .. }
                    | LocalInit::AttrAggregate { .. } => Value::NIL,
                    // Refused by `slot_frame_body_ok`.
                    LocalInit::Outer => Value::NIL,
                };
                self.locals[i] = value;
            }
        }
        // A compiled body that stopped part-way (ADR-22739 D4) hands over
        // its `my` values and value stack; the body continues at its op.
        let start_ip =
            super::vm_spec_run::apply_spec_resume(self, call.slot_body.unwrap_or(cc), resume);

        let method_callable_id = crate::value::next_instance_id();
        self.push_method_routine_with_location(
            owner_sym,
            method_def.lexical_package,
            method_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            method_def.source_file_sym(),
            method_def.is_submethod,
            method_def.is_hidden_from_backtrace,
            method_callable_id,
            crate::runtime::routine_stack::FrameFixtures {
                invocant: Some(base.clone()),
                class: Some(class_val),
                role: role_context,
            },
            true,
        );
        let saved_lexical_fatal_mode =
            std::mem::replace(&mut self.module.lexical_fatal_mode, cc.method_fatal_pragma);
        let let_mark = self.control.let_saves_len();
        let super::vm_method_body_run::MethodBodyOutcome {
            result,
            explicit_return,
            explicit_origin,
            fail_bypass,
        } = self.run_compiled_method_body(
            // The slot frame's own copy of the body (`slot_frame_body_code`).
            call.slot_body.unwrap_or(cc),
            compiled_fns,
            super::vm_method_body_run::MethodBodyFrame {
                method_params: &method_def.param_defs,
                method_code: cc,
                owner_sym,
                method_sym,
                method_callable_id,
                saved_stack_depth,
                let_mark,
                start_ip,
            },
        );
        self.module.lexical_fatal_mode = saved_lexical_fatal_mode;
        let ret_val = if result.is_ok() && self.stack.len() > saved_stack_depth {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::NIL
        };
        self.stack.truncate(saved_stack_depth);
        self.pop_routine();
        self.types.pop_method_class();
        self.dispatch.method_dispatch_pure = true;
        // The env handle was never replaced, so there is nothing to restore.
        let frame = self.pop_call_frame();
        if call.slot_overlay {
            self.set_env(frame.saved_env);
        }
        // Only a body without calls can promise this: a callee's writes, and
        // those of a caller's CATCH run inline at a throw in the body
        // (ADR-0072, `write_throw_env`), land in the env the frame shares with
        // its caller. That is where the lean frame's exit merge hands them,
        // so the handle may move. The body's own ops still write no name:
        // `slot_frame_body_ok` admits none that does.
        #[cfg(debug_assertions)]
        debug_assert!(
            cc.has_calls || self.env().ptr_eq(&entry_env),
            "slot frame: the env handle changed under a slot frame (missing ADR-18393 D2 refusal)"
        );

        let final_result = if method_def.return_type.is_some() {
            // A return spec the plan admitted (`slot_return_guard`), checked
            // as the lean frame checks it.
            let final_result = self.method_body_result(
                result,
                explicit_return,
                explicit_origin,
                ret_val,
                method_def,
                true,
            );
            if fail_bypass {
                final_result
            } else {
                self.finalize_planned_return(cc, method_def, owner_sym, final_result)
            }
        } else {
            let final_result = match result {
                Ok(()) => Ok(explicit_return.unwrap_or(ret_val)),
                Err(e) => Err(e),
            };
            if fail_bypass {
                final_result
            } else {
                self.finalize_method_result_fast(cc, final_result, None, None, None)
            }
        };
        final_result.map(|v| {
            (
                crate::vm::vm_method_body_run::method_frame_result_sharing(&base, v),
                None,
            )
        })
    }

    /// Push a slot frame's slim record (ADR-18393 D1): the env handle (an
    /// O(1) clone, so `recover_call_frames_after_panic` and the
    /// `call_frames` readers see the caller's env), the caller code, the
    /// line, the slot window and the stack depth. Nothing else is moved out
    /// of the interpreter, which `VmCallFrame::slot` tells `pop_call_frame`.
    // Cost: O(1).
    /// ADR-19693 D4's debug invariant: a by-name rw writeback drain never runs
    /// in a slot frame. Its body reads and writes no name, so no source it
    /// could produce is `ByName`; a drained name here would write the caller's
    /// variable by name past the slot window the frame keeps.
    ///
    /// A `CATCH` handler run at the throw site (ADR-0072) sits on top of the
    /// frames it will unwind, slot frames included, with the locals of the
    /// routine that installed it: what it drains is that routine's.
    // Cost: O(1).
    #[cfg(debug_assertions)]
    pub(super) fn debug_assert_no_name_drain_in_slot_frame(&self, sources: &[String]) {
        debug_assert!(
            sources.is_empty()
                || !self.control.handled_exceptions.is_empty()
                || !self.call_frames.last().is_some_and(|frame| frame.slot),
            "ADR-19693 D4: a by-name rw writeback drain ran in a slot frame: {sources:?}"
        );
    }

    fn push_slot_call_frame(&mut self) {
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        let frame = VmCallFrame {
            saved_env: self.env().clone(),
            caller_code: self.current_code,
            call_capture: None,
            saved_cur_line: self.cur_source_line,
            readonly_mark: 0,
            saved_locals_base: Some(self.locals.push_frame(0)),
            saved_spill: None,
            saved_stack_depth: self.stack.len(),
            saved_inline_given_depth: self.topic_state.inline_given_scopes.len(),
            saved_loop_local_vars: None,
            saved_loop_local_saved_env: None,
            saved_block_declared_vars: None,
            saved_active_loop_param_names: None,
            saved_active_loop_rw_param_names: None,
            slot: true,
        };
        self.call_frames.push(frame);
    }
}

/// Whether `MUTSU_DIRECT_FRAME=off` has switched the slot and direct frames
/// off for this process (ADR-22636 D8): every planned call then takes the
/// lean frame, so a parity run can compare both.
// Cost: O(1) after the first call.
pub(super) fn direct_frame_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| {
        !matches!(
            std::env::var("MUTSU_DIRECT_FRAME").as_deref(),
            Ok("off") | Ok("0") | Ok("false")
        )
    })
}

/// Whether `MUTSU_DIRECT_FRAME=why` asks for [`report_slot_frame_refusal`].
// Cost: O(1) after the first call.
pub(super) fn direct_frame_why() -> bool {
    static WHY: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *WHY.get_or_init(|| std::env::var("MUTSU_DIRECT_FRAME").as_deref() == Ok("why"))
}

/// Print to stderr why a lean plan of `owner.method` is not a slot frame:
/// the per-plan flags that refuse it, and every op the admission refuses
/// with its [`FrameOpClass`]. A development aid for widening the admission
/// (ADR-22636), asked for by `MUTSU_DIRECT_FRAME=why`.
// Cost: O(n + l), n = ops, l = local slots.
pub(super) fn report_slot_frame_refusal(
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    owner: Symbol,
    method: Symbol,
    merge_ok: bool,
) {
    let who = format!("{} {}", owner.as_str(), method.as_str());
    if !merge_ok {
        eprintln!("direct-frame {who}: the frame merges names out");
    }
    if !slot_frame_flags_ok_but_return(def, cc) {
        eprintln!(
            "direct-frame {who}: flags: return={:?} rw={} free-writes={} static-lookup={} \
             reflective={} topic={}/{} routine-state={}/{}",
            def.return_type,
            def.is_rw,
            !cc.free_var_writes.is_empty()
                || !cc.free_var_container_writes.is_empty()
                || !cc.nested_sub_written_free.is_empty(),
            cc.static_name_lookup,
            cc.needs_reflective_capture,
            cc.reads_topic,
            cc.writes_topic,
            cc.uses_routine_state,
            cc.sets_routine_state,
        );
    }
    let mut report = |op: &OpCode, class: FrameOpClass| {
        eprintln!("direct-frame {who}: {class:?}: {op:?}");
    };
    if !slot_frame_ops_ok_reporting(def, cc, owner, Some(&mut report)) {
        if !slot_body_passes_params(def, cc, owner).is_some() {
            eprintln!(
                "direct-frame {who}: an argument is a local's own value, or the stack model fails"
            );
        }
        eprintln!("direct-frame {who}: refused");
        for (i, op) in cc.ops.iter().enumerate() {
            eprintln!("direct-frame {who}:   {i:3} {op:?}");
        }
    }
}
