//! Omitted named parameters whose default is arithmetic, in the specializing
//! tier (ADR-23196 C3).
//!
//! `sub is-zero($x, :$tolerance = 2 * $EPSILON)`: the default is code, which
//! the light named bind runs inside the finished frame
//! (`vm_call_light_named_prologue`). A compiled body has no such frame. But a
//! default that only adds, subtracts, multiplies or divides numbers held by
//! constants and variables of the routine's own file has no effect and reads
//! nothing the call binds, so its value can be computed before the body
//! starts. Any other default, and any operand that is not a plain number,
//! leaves the call to the light bind, which evaluates the default itself.

use super::vm_hyper_numeric::is_plain_number;
use super::*;
use crate::builtins::arith::{arith_add, arith_div, arith_mul, arith_negate, arith_sub};
use crate::param_code::{DefaultRun, ParamCode};

/// Operands an admitted default may hold at once.
const MAX_OPERANDS: usize = 4;

/// Per parameter of `cf`: whether [`Interpreter::spec_sub_defaults`] may
/// compute its default.
// Cost: O(p * n * l), p = parameters, n = a default's ops, l = the body's
// locals; made once with the routine's entry.
pub(super) fn arithmetic_defaults(cf: &CompiledFunction) -> Box<[bool]> {
    // Only for a routine of the file's own scope is a name that is not a
    // parameter surely the file's or the package's variable.
    let at_unit = cf.code.outer_is_unit && !cf.code.declared_in_routine;
    cf.param_defs
        .iter()
        .map(|pd| {
            at_unit
                && pd.named
                && !pd.name.starts_with(['@', '%', '&'])
                && pd.code.chunks().is_some_and(|chunks| {
                    matches!(
                        chunks.default_run,
                        DefaultRun::Simple | DefaultRun::Operator
                    ) && chunks
                        .default_chunk
                        .as_ref()
                        .is_some_and(|chunk| is_arithmetic(&chunk.code, &cf.code))
                })
        })
        .collect()
}

/// The ops of default `code` without the `SetTopic` that may end it.
// Cost: O(1).
fn value_ops(code: &CompiledCode) -> &[OpCode] {
    match code.ops.as_slice() {
        [ops @ .., OpCode::SetTopic] => ops,
        ops => ops,
    }
}

/// Whether default `code` of a routine with body `body` only combines
/// constants and variables that are not the routine's own.
// Cost: O(n * l), n = ops, l = the body's locals.
fn is_arithmetic(code: &CompiledCode, body: &CompiledCode) -> bool {
    let mut depth = 0usize;
    value_ops(code).iter().all(|op| {
        match op {
            OpCode::LoadConst(_) => depth += 1,
            OpCode::GetGlobal(name_idx, _) => {
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                if !name.starts_with(char::is_alphabetic)
                    || body.locals.iter().any(|l| l == name)
                    || code.is_routine_scoped_free(code.const_sym(*name_idx))
                {
                    return false;
                }
                depth += 1;
            }
            OpCode::Negate => return depth > 0,
            OpCode::Add | OpCode::Sub | OpCode::Mul | OpCode::Div if depth > 1 => depth -= 1,
            _ => return false,
        }
        depth <= MAX_OPERANDS
    }) && depth == 1
}

impl Interpreter {
    /// Compute the defaults of the omitted parameters `omitted` of `cf` into
    /// their places in `args`. `false`: one of them is the light bind's to
    /// evaluate, and nothing happened.
    // Cost: O(d * n), d = `omitted`, n = a default's ops, plus the enter and
    // leave of the routine's frame.
    pub(super) fn spec_sub_defaults(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
        omitted: &[usize],
        args: &mut [Value],
    ) -> bool {
        // The stores a frame's read asks ahead of the file's scope.
        if super::vm_jit::user_infix_declared()
            || self.lexicals.atomic_var_seen()
            || !self.lexicals.escaping_our_lexical_names.is_empty()
            || self.io.is_thread_clone()
        {
            return false;
        }
        // Names are resolved as the routine's own code sees them.
        let caller_code = self.current_code;
        self.current_code = std::sync::Arc::as_ptr(&cf.code) as usize;
        let computed = self.in_sub_frame(cf, func_name_sym, false, |vm| {
            omitted.iter().all(|&i| {
                let pd = &cf.param_defs[i];
                let value = vm
                    .take_matched_default(pd, true)
                    .or_else(|| vm.arithmetic_default(pd));
                match (value, args.get_mut(i)) {
                    (Some(value), Some(arg)) => {
                        *arg = value;
                        true
                    }
                    _ => false,
                }
            })
        });
        self.current_code = caller_code;
        computed
    }

    /// The value of `pd`'s default, which `arithmetic_defaults` admitted, in
    /// the frame of its routine; `None` when an operand is no plain number.
    // Cost: O(n), n = the default's ops.
    fn arithmetic_default(&self, pd: &crate::ast::ParamDef) -> Option<Value> {
        let code = &*pd.code.chunks()?.default_chunk.as_ref()?.code;
        let mut held: [Value; MAX_OPERANDS] = [const { Value::NIL }; MAX_OPERANDS];
        let mut depth = 0usize;
        for op in value_ops(code) {
            let pushed = match op {
                OpCode::LoadConst(k) => code.constants.get(*k as usize)?.clone(),
                OpCode::GetGlobal(name_idx, _) => self.unit_scalar(code, *name_idx)?,
                OpCode::Negate => {
                    depth = depth.checked_sub(1)?;
                    arith_negate(std::mem::replace(&mut held[depth], Value::NIL)).ok()?
                }
                _ => {
                    depth = depth.checked_sub(2)?;
                    let left = std::mem::replace(&mut held[depth], Value::NIL);
                    let right = std::mem::replace(&mut held[depth + 1], Value::NIL);
                    match op {
                        OpCode::Add => arith_add(left, right).ok()?,
                        OpCode::Sub => arith_sub(left, right),
                        OpCode::Mul => arith_mul(left, right),
                        OpCode::Div if right.truthy() => arith_div(left, right).ok()?,
                        _ => return None,
                    }
                }
            };
            if !is_plain_number(&pushed) {
                return None;
            }
            *held.get_mut(depth)? = pushed;
            depth += 1;
        }
        Some(std::mem::replace(&mut held[0], Value::NIL))
    }

    /// What `GetGlobal` of name `name_idx` finds ahead of the frame's env: a
    /// `my` of the file or the package, else an `our`, which the compiler
    /// spells with its package (`get_global_chain_value`).
    // Cost: O(1) expected.
    fn unit_scalar(&self, code: &CompiledCode, name_idx: u32) -> Option<Value> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let sym = code.const_sym(name_idx);
        if crate::qualified::is_qualified(sym) {
            return self
                .eval_unit_package_capture(name)
                .or_else(|| self.package_scope_lexical_in(code, name))
                .or_else(|| self.get_our_var_sym(sym))
                .map(Value::into_deref);
        }
        self.spec_hash_var(code, name_idx).or_else(|| {
            (!self.running_code_routine_scoped(name, Some(sym)))
                .then(|| self.our_package_scalar_for(name, Some(sym)))?
                .map(Value::into_deref)
        })
    }
}
