//! Frameless calls of small pure closures from compiled method bodies
//! (ADR-22739 S4, leaf inlining).
//!
//! A specialized body that calls a code value (`&!integrand($x)`, `$f($x)`)
//! pays a whole closure frame per call: the env, the caller frame, the
//! signature bind and the JIT entry cost ~15k instructions around a body of a
//! few arithmetic ops. When the closure's chunk compiles to a
//! [`LeafOp`] list (its body reads only its parameters and numeric constants,
//! does arithmetic, and calls only built-in one-argument math routines) the
//! call runs that list on the interpreter stack instead.
//!
//! The list has no effect, so the call runs before the body commits its
//! buffered stores, and anything it cannot finish (an argument or an
//! intermediate result that is not an `Int` or a `Num`, an error) declines:
//! the caller then makes the ordinary call, which computes the same value or
//! raises the same error with the closure's own frame.

use super::*;
use crate::opcode::leaf_closure::{LeafOp, MAX_LEAF_OPS};

/// The most parameters a leaf closure may have.
const MAX_LEAF_PARAMS: usize = 4;

/// The built-in routines a leaf closure may call: one-argument math on a
/// real number, with no effect and no dependence on the caller's scope.
const LEAF_ROUTINES: &[&str] = &[
    "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", "sec", "cosec", "cotan",
    "exp", "log", "log10", "log2", "sqrt", "abs", "floor", "ceiling", "round", "truncate", "sign",
];

/// The [`LeafOp`] list of closure chunk `cc` whose plain positional
/// parameters are `params` (in order), when its whole body has that form;
/// it must leave exactly one value on the stack.
// Cost: O(n), n = ops of the chunk.
fn compile_leaf(cc: &CompiledCode, params: &[String]) -> Option<Box<[LeafOp]>> {
    if params.is_empty() || params.len() > MAX_LEAF_PARAMS || cc.ops.len() > 2 * MAX_LEAF_OPS {
        return None;
    }
    // A `-` or a division of native integers answers by its place in the chunk.
    if !cc.native_divisions.is_empty() {
        return None;
    }
    let mut out = Vec::with_capacity(cc.ops.len());
    let mut depth = 0usize;
    for op in &cc.ops {
        let (leaf, pops) = match op {
            OpCode::GetLocal(slot) => {
                let name = cc.locals.get(*slot as usize)?;
                let i = params.iter().position(|p| p == name)?;
                (LeafOp::Param(i as u8), 0)
            }
            // A plain number is no Pair, and a built-in reads a variable's
            // value, not its container: both wrappers are the identity here.
            OpCode::ContainerizePair | OpCode::WrapVarRef { .. } => {
                if depth == 0 {
                    return None;
                }
                continue;
            }
            OpCode::LoadConst(i) => {
                let c = cc.constants.get(*i as usize)?;
                if !matches!(c.view(), ValueView::Int(_) | ValueView::Num(_)) {
                    return None;
                }
                (LeafOp::Const(*i), 0)
            }
            OpCode::Add => (LeafOp::Add, 2),
            OpCode::Sub => (LeafOp::Sub, 2),
            OpCode::Mul => (LeafOp::Mul, 2),
            OpCode::Div => (LeafOp::Div, 2),
            OpCode::Pow => (LeafOp::Pow, 2),
            OpCode::NativeIntArithmetic { op, unsigned } => (
                LeafOp::NativeInt {
                    op: *op,
                    unsigned: *unsigned,
                },
                2,
            ),
            OpCode::Negate => (LeafOp::Negate, 1),
            OpCode::CallFunc {
                name_idx,
                arity: 1,
                arg_sources_idx,
                literal_native_args,
                ..
            } => {
                let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(cc, *arg_sources_idx);
                if kinds.named
                    || kinds.slip
                    || cc.lexical_routine_at(*name_idx).is_some()
                    || !LEAF_ROUTINES
                        .contains(&crate::vm::vm_value_helpers::const_str(cc, *name_idx))
                {
                    return None;
                }
                let call = LeafOp::Call1 {
                    name_idx: *name_idx,
                    literal: *literal_native_args,
                };
                (call, 1)
            }
            _ => return None,
        };
        depth = depth.checked_sub(pops)? + 1;
        out.push(leaf);
    }
    (depth == 1 && out.len() <= MAX_LEAF_OPS).then(|| out.into_boxed_slice())
}

impl Interpreter {
    /// Run the call of code value `target` with `args` as its leaf form, if
    /// it has one and every guard holds. `None`: nothing was changed, and
    /// the caller makes the ordinary call.
    // Cost: O(n), n = leaf ops, plus the routine-name probes when the
    // routine table or the lexical imports changed since the last check.
    pub(super) fn try_spec_leaf_closure(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Value> {
        if target.is_mixin_value() {
            return None;
        }
        let ValueView::Sub(data) = target.view() else {
            return None;
        };
        let cc = data.compiled_code.as_ref()?;
        // Every shape the value-call path treats specially before it reaches
        // the closure body: a routine code object, a declaration thunk,
        // `assuming` arguments, a routine with roles composed in or wrappers,
        // a `nextcallee` continuation, a multi dispatcher. (A block with an
        // implicit topic has no plain parameter: `light_bindable` refuses it.)
        if data.compiled_routine.is_some()
            || data.is_decl_expr_thunk
            || data.is_rw
            || data.is_raw
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
            || data.params.len() != args.len()
            || data.routine_cell.get().is_some()
            || data.routine_cell.has_wrappers()
            || self.dispatch.compiled_bodies_miss_a_wrap()
            || self.caches.nextcallee_chain_template.is_some()
            || !self.dispatch.lexical_operator_scopes.is_empty()
            || !self.dispatch.user_declared_infix_ops.is_empty()
        {
            return None;
        }
        let ops = cc
            .jit
            .leaf
            .ops
            .get_or_init(|| {
                let syms = data.param_name_syms();
                if !syms.light_bindable || !data.param_defs.is_empty() {
                    return None;
                }
                compile_leaf(cc, &data.params)
            })
            .as_deref()?;
        if data
            .env
            .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            || Self::sub_multi_method_dispatcher_name(&data).is_some()
        {
            return None;
        }
        let mut vals: [Value; MAX_LEAF_PARAMS] = std::array::from_fn(|_| Value::NIL);
        for (dst, a) in vals.iter_mut().zip(args) {
            let a = a.unwrap_varref();
            let a = if a.is_container_ref() {
                a.clone().into_deref()
            } else {
                a.clone()
            };
            if !matches!(a.view(), ValueView::Int(_) | ValueView::Num(_)) {
                return None;
            }
            *dst = a;
        }
        if ops.iter().any(|op| matches!(op, LeafOp::Call1 { .. }))
            && !self.leaf_routines_are_builtin(cc, &data, ops)
        {
            return None;
        }
        let base = self.stack.len();
        let r = self.run_leaf_ops(cc, ops, &vals);
        let v = match r {
            Some(()) if self.stack.len() == base + 1 => self.stack.pop(),
            _ => None,
        };
        self.stack.truncate(base);
        v
    }

    /// Run `ops` over `vals`, leaving the result on the stack; `None` when an
    /// op fails or makes a value that is not an `Int` or a `Num`.
    // Cost: O(n), n = ops.
    fn run_leaf_ops(
        &mut self,
        cc: &CompiledCode,
        ops: &[LeafOp],
        vals: &[Value; MAX_LEAF_PARAMS],
    ) -> Option<()> {
        for op in ops {
            match *op {
                LeafOp::Param(i) => self.stack.push(vals[usize::from(i)].clone()),
                LeafOp::Const(i) => self.stack.push(cc.constants[i as usize].clone()),
                LeafOp::Add => self.exec_add_op().ok()?,
                LeafOp::Sub => self.exec_sub_op().ok()?,
                LeafOp::Mul => self.exec_mul_op().ok()?,
                LeafOp::Div => self.exec_div_op().ok()?,
                LeafOp::Pow => self.exec_pow_op().ok()?,
                LeafOp::NativeInt { op, unsigned } => {
                    self.exec_native_int_arithmetic_op(op, unsigned).ok()?
                }
                LeafOp::Negate => self.exec_negate_op().ok()?,
                LeafOp::Call1 { name_idx, literal } => {
                    let arg = self.stack.pop()?;
                    let mut args = vec![arg];
                    let r = self.try_native_function(cc.const_sym(name_idx), &mut args, literal)?;
                    self.stack.push(r.ok()?);
                }
            }
            let top = self.stack.last()?;
            if !matches!(top.view(), ValueView::Int(_) | ValueView::Num(_)) {
                return None;
            }
        }
        Some(())
    }

    /// Whether every routine `ops` call by name still reaches its built-in
    /// from closure `data`: no routine of that name is declared or imported
    /// anywhere, and the closure's scope binds no `&name`. The answer is kept
    /// in the chunk under the routine-table and lexical-import generations it
    /// was found under.
    // Cost: O(1) while both generations hold; else O(c) probes, c = calls.
    fn leaf_routines_are_builtin(
        &mut self,
        cc: &CompiledCode,
        data: &crate::value::SubData,
        ops: &[LeafOp],
    ) -> bool {
        use std::sync::atomic::Ordering::Relaxed;
        let gens = [
            self.types.routines().functions_version(),
            self.module.lexical_imports.generation(),
        ];
        let gate = &cc.jit.leaf.gate;
        if gate
            .iter()
            .zip(gens)
            .all(|(g, v)| g.load(Relaxed) == v.wrapping_add(1))
        {
            return true;
        }
        for op in ops {
            let LeafOp::Call1 { name_idx, .. } = *op else {
                continue;
            };
            let name = crate::vm::vm_value_helpers::const_str(cc, name_idx);
            let amp = Symbol::intern(&format!("&{name}"));
            if !self.fn_keys_for_base(name).is_empty() || data.env.get_sym(amp).is_some() {
                return false;
            }
        }
        // Stored off by one, so a fresh gate (all zeros) never matches.
        for (g, v) in gate.iter().zip(gens) {
            g.store(v.wrapping_add(1), Relaxed);
        }
        true
    }
}
