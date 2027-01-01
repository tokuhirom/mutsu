//! Calls of small integer bodies without a frame
//! ([`crate::opcode::int_leaf`]).
//!
//! A call of `sub rotl(uint32 $n, $b) { $n +< $b +| $n +> (32 - $b) }` or of
//! `{ $^x +^ ($^y +| +^$^z) }` spends several thousand instructions on a frame
//! around a handful of machine operations. The light sub call and the light
//! closure call ask here first. The body has no effect, reads no name and can
//! raise nothing, so nobody can tell that the frame was missing; whatever is
//! not plain `Int` arithmetic declines, and the call goes on as it would have.
//!
//! `MUTSU_SPEC_TIER=off` turns this off with the rest of the tier, and so do
//! `MUTSU_CALL_FRAME=full` and the profiler.

use super::*;
use crate::light_closure_shape::LightClosureShape;
use crate::opcode::CompoundBaseOp;
use crate::opcode::FastParamCheck;
use crate::opcode::FastParamType;
use crate::opcode::int_leaf::{IntLeaf, IntLeafOp, MAX_INT_LEAF_OPS, MAX_INT_LEAF_PARAMS};

/// Every `Int` a machine integer holds: the range of a boxed parameter.
const ANY_INT: (i64, i64) = (i64::MIN, i64::MAX);

/// The integer leaf of chunk `cc`, whose slot `s` holds parameter
/// `param_of(s)` and whose parameters take the values in `ranges`.
// Cost: O(n), n = ops of the chunk.
fn compile(
    cc: &CompiledCode,
    ranges: Vec<(i64, i64)>,
    param_of: impl Fn(u32) -> Option<usize>,
) -> Option<IntLeaf> {
    if ranges.is_empty()
        || ranges.len() > MAX_INT_LEAF_PARAMS
        || cc.ops.len() > 2 * MAX_INT_LEAF_OPS
    {
        return None;
    }
    let mut ops = Vec::with_capacity(cc.ops.len());
    for op in &cc.ops {
        ops.push(match op {
            OpCode::GetLocal(slot) => IntLeafOp::Param(u8::try_from(param_of(*slot)?).ok()?),
            OpCode::LoadConst(i) => {
                IntLeafOp::Const(cc.constants.get(*i as usize).and_then(Value::as_int)?)
            }
            OpCode::Add => IntLeafOp::Add,
            OpCode::Sub => IntLeafOp::Sub,
            OpCode::Mul => IntLeafOp::Mul,
            OpCode::IntDiv => IntLeafOp::Div,
            OpCode::Mod | OpCode::IntMod => IntLeafOp::Mod,
            OpCode::Pow => IntLeafOp::Pow,
            // Of `my int`s: it wraps where the leaf stops.
            OpCode::NativeIntArithmetic {
                op,
                unsigned: false,
            } => match op {
                CompoundBaseOp::Add => IntLeafOp::Add,
                CompoundBaseOp::Sub => IntLeafOp::Sub,
                CompoundBaseOp::Mul => IntLeafOp::Mul,
                CompoundBaseOp::Pow => IntLeafOp::Pow,
                _ => return None,
            },
            OpCode::Negate => IntLeafOp::Negate,
            OpCode::BitAnd => IntLeafOp::BitAnd,
            OpCode::BitOr => IntLeafOp::BitOr,
            OpCode::BitXor => IntLeafOp::BitXor,
            OpCode::BitShiftLeft => IntLeafOp::ShiftLeft,
            OpCode::BitShiftRight => IntLeafOp::ShiftRight,
            OpCode::IntBitNeg => IntLeafOp::BitNeg,
            _ => return None,
        });
    }
    IntLeaf::new(ops, ranges)
}

/// The leaf of routine `cf`, when its signature is plain and its body fits.
// Cost: O(p + n), p = parameters, n = ops of the body.
fn compile_sub(cf: &CompiledFunction) -> Option<IntLeaf> {
    if cf.is_rw
        || cf.is_raw
        || cf.uses_return_rw
        || cf.deprecated_info.is_some()
        || cf.has_rw_positional_param
        || cf.has_raw_positional_param
        || cf.has_copy_positional_param
        || cf.aggregate_positional_params != 0
        || cf.return_smiley.is_some()
        || cf.return_type.is_some()
        || cf.named_call_plan.is_some()
        || cf.param_fast_types.len() != cf.param_defs.len()
    {
        return None;
    }
    let slots = cf.param_local_slots.as_ref()?;
    if slots.len() != cf.param_defs.len() {
        return None;
    }
    let mut ranges = Vec::with_capacity(slots.len());
    for (pd, check) in cf.param_defs.iter().zip(&cf.param_fast_types) {
        if pd.named
            || pd.slurpy
            || pd.where_constraint.is_some()
            || pd.sub_signature.is_some()
            || pd.outer_sub_signature.is_some()
            || pd.code_signature.is_some()
            || pd.literal_value.is_some()
            || pd.type_capture.is_some()
            || !pd.traits.is_empty()
        {
            return None;
        }
        ranges.push(match check {
            FastParamCheck::Unconstrained | FastParamCheck::RequiresAny => ANY_INT,
            FastParamCheck::Fast {
                kind: FastParamType::Int | FastParamType::Wild | FastParamType::NativeInt,
                smiley: None | Some(crate::opcode::TypeSmiley::Definite),
                ..
            } => ANY_INT,
            FastParamCheck::Fast {
                kind: FastParamType::NativeIntSized,
                name_sym,
                smiley: None,
            } => name_sym.with_str(crate::opcode::int_leaf::native_int_range)?,
            _ => return None,
        });
    }
    compile(&cf.code, ranges, |slot| {
        slots.iter().position(|s| *s == slot as usize)
    })
}

/// Whether the parameters of closure `data` (code `cc`) only give plain `Int`
/// arguments their names, by any of the light call's ways to bind them.
// Cost: O(p), p = parameters.
pub(super) fn names_ints(data: &crate::value::SubData, cc: &CompiledCode) -> bool {
    use crate::value::LightCallLegacy;
    let syms = data.param_name_syms();
    if syms.light_bindable {
        return true;
    }
    match syms.light_call_legacy {
        Some(LightCallLegacy::Placeholders) => true,
        Some(LightCallLegacy::Topic) => cc.is_whatever_code,
        None => syms
            .light_def_params
            .as_deref()
            .or(syms.light_call_params.as_deref())
            .is_some_and(|params| params.iter().all(crate::vm::LightDefParam::names_an_int)),
    }
}

/// What the parameters hold when given `args`, each an `Int` or a variable
/// holding one.
// Cost: O(a), a = arguments.
#[inline]
fn int_args(leaf: &IntLeaf, args: &[Value]) -> Option<[i64; MAX_INT_LEAF_PARAMS]> {
    if args.len() != leaf.arity() {
        return None;
    }
    let mut ints = [0i64; MAX_INT_LEAF_PARAMS];
    for (i, (dst, arg)) in ints.iter_mut().zip(args).enumerate() {
        let n = match arg.as_int() {
            Some(n) => n,
            None => super::vm_call_light::arg_binding_value(arg)
                .deref_container()
                .as_int()?,
        };
        *dst = leaf.bound(i, n)?;
    }
    Some(ints)
}

/// Whether leaves may run now: the tier is on, and no operator in the program
/// could be a user's.
// Cost: O(1).
#[inline]
pub(super) fn leaves_enabled() -> bool {
    super::vm_spec_tier::spec_tier_enabled() && !super::vm_jit::user_infix_declared()
}

impl Interpreter {
    /// The light call of `cf` on the arguments `stack[args_base..]` as its
    /// integer leaf. `Some`: the call's value, the arguments consumed. `None`:
    /// nothing changed, and the light frame runs the call.
    // Cost: O(a + n), a = arguments, n = leaf ops; one compile a routine.
    #[inline(never)]
    pub(super) fn try_int_leaf_sub(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
    ) -> Option<Value> {
        let value = self.int_leaf_sub_value(cf, self.stack.get(args_base..)?)?;
        self.stack.truncate(args_base);
        Some(value)
    }

    /// The value of the call of `cf` on `args` as its integer leaf.
    // Cost: as `try_int_leaf_sub`.
    pub(super) fn int_leaf_sub_value(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
    ) -> Option<Value> {
        let leaf = cf
            .code
            .jit
            .leaf
            .int
            .get_or_init(|| compile_sub(cf).map(Box::new))
            .as_deref()?;
        if !leaves_enabled() {
            return None;
        }
        let args = int_args(leaf, args)?;
        let value = leaf.run(&args)?;
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        Some(Value::int(value))
    }

    /// The call of code value `callee` with the elements of `slip` as its
    /// integer leaf, behind the checks the light value call makes
    /// (`call_closure_light_at`).
    // Cost: as `try_int_leaf_closure`.
    pub(super) fn try_int_leaf_spread(&self, callee: &Value, slip: &Value) -> Option<Value> {
        let ValueView::Sub(data) = callee.view() else {
            return None;
        };
        let slip = std::slice::from_ref(slip);
        let (data, cc) = super::vm_closure_light_call::light_closure_of(&data, slip)?;
        if matches!(cc.jit.leaf.int.get(), Some(None))
            || self.in_lvalue_assignment
            || data.is_decl_expr_thunk
            || self.has_wrap_chain(&data)
            || data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            || Self::sub_multi_method_dispatcher_name(&data).is_some()
        {
            return None;
        }
        let shape = cc.light_closure_shape.get()?.as_ref()?;
        self.try_int_leaf_closure(&data, &cc, shape, (slip, true))
    }

    /// The light call of closure `data` (code `cc` of shape `shape`) on `args`
    /// as its integer leaf; `slip`: the only argument is a slip of them.
    /// `None`: the caller goes on with the call.
    // Cost: as `try_int_leaf_sub`, plus O(1) capture probes.
    #[inline(never)]
    pub(super) fn try_int_leaf_closure(
        &self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        (args, slip): (&[Value], bool),
    ) -> Option<Value> {
        let leaf = cc
            .jit
            .leaf
            .int
            .get_or_init(|| {
                if shape.routine || shape.bare || !(shape.topic_param || names_ints(data, cc)) {
                    return None;
                }
                let ranges = vec![ANY_INT; shape.params as usize];
                compile(cc, ranges, |slot| shape.arg_of_slot(slot)).map(Box::new)
            })
            .as_deref()?;
        // A return type the closure inherits is checked on its value, and a
        // name that is read through a table is not in the slot.
        if !leaves_enabled()
            || (crate::local_read_names::any()
                && cc
                    .locals
                    .iter()
                    .any(|name| crate::local_read_names::possible(name)))
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
            || data
                .env
                .get_sym(crate::symbol::well_known::return_type())
                .is_some()
        {
            return None;
        }
        let args = match args {
            [only] if slip => match only.view() {
                ValueView::Slip(crate::value::SlipItems::Owned(items)) => int_args(leaf, &items)?,
                _ => return None,
            },
            _ if slip => return None,
            _ => int_args(leaf, args)?,
        };
        let value = leaf.run(&args)?;
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        Some(Value::int(value))
    }
}
