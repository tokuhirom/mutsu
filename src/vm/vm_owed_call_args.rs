//! ADR-20111 Option S: settling the owed read-only Scalars of a call's
//! arguments at the one `CallFunc` entry ([`Interpreter::exec_call_func_site`]).
//!
//! A routine called from an owed-argument site returns a plain parameter
//! bare and the light call path records its result position as owing the
//! Scalar (`OwedArgs`). The enclosing call is the only reader of that
//! position. At its entry it pays the Scalars, unless the call reaches,
//! through the light-call cache, a routine whose parameters at every owed
//! position bind the value (a plain `$` parameter, `Itemize` or `Decont`):
//! such a parameter binds a read-only cell argument's value anyway, so the
//! bare value is the same argument.

use super::*;

impl Interpreter {
    /// Settle the owed arguments of the `CallFunc` at `ip`: pay or keep the
    /// owed positions a consumer site lists, then, at a producer site, clear
    /// the position its own result will take (a completion that owes it sets
    /// it again).
    // Cost: O(a) plus one light-cache probe when an argument is owed, a =
    // the owed positions.
    pub(super) fn settle_owed_call_args(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        compiled_fns: &CompiledFns,
    ) {
        let OpCode::CallFunc {
            name_idx,
            arity,
            arg_sources_idx,
            static_arg_types,
            ..
        } = code.ops[ip]
        else {
            return;
        };
        let Some(base) = self.stack.len().checked_sub(arity as usize) else {
            return;
        };
        if static_arg_types.owed_arg_consumer() {
            let owed = self
                .locals
                .owed_mut()
                .take_mask(base, code.owed_arg_mask(ip));
            if owed != 0
                && !self.owed_args_bind_by_value(
                    code,
                    name_idx,
                    arg_sources_idx,
                    owed,
                    compiled_fns,
                )
            {
                let mut rest = owed;
                while rest != 0 {
                    let index = base + rest.trailing_zeros() as usize;
                    rest &= rest - 1;
                    let val = std::mem::replace(&mut self.stack[index], Value::NIL);
                    self.stack[index] = Self::readonly_param_cell(val);
                }
            }
        }
        if static_arg_types.owed_arg_result() {
            self.locals.owed_mut().take(base);
        }
    }

    /// Whether the call would reach, through the light-call cache, a routine
    /// that binds every argument in `owed` by value: no wrapper, and a plain
    /// `$` parameter (`ScalarParamBind::Itemize` or `Decont`) at each
    /// position.
    // Cost: O(1), the cache probe.
    #[cfg(feature = "jit")]
    fn owed_args_bind_by_value(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arg_sources_idx: Option<u32>,
        owed: u32,
        compiled_fns: &CompiledFns,
    ) -> bool {
        if self
            .dispatch
            .routine_name_ever_wrapped(code.const_sym(name_idx))
        {
            return false;
        }
        let Some((cf, _, _)) =
            self.light_cache_callee(code, name_idx, arg_sources_idx, compiled_fns)
        else {
            return false;
        };
        // Argument `pos` binds parameter `pos` only while every parameter up to
        // it is a plain positional one.
        let last = 31 - owed.leading_zeros() as usize;
        if cf.param_defs.len() <= last
            || cf.param_defs[..=last]
                .iter()
                .any(|pd| pd.named || pd.slurpy || pd.double_slurpy)
        {
            return false;
        }
        (0..=last).filter(|pos| owed & (1 << pos) != 0).all(|pos| {
            matches!(
                cf.param_itemize_on_bind.get(pos),
                Some(
                    super::vm_scalar_param_bind::ScalarParamBind::Itemize
                        | super::vm_scalar_param_bind::ScalarParamBind::Copy
                        | super::vm_scalar_param_bind::ScalarParamBind::Decont
                )
            )
        })
    }

    /// Without the light-call cache probe (no `jit` feature), every owed
    /// argument is paid.
    #[cfg(not(feature = "jit"))]
    fn owed_args_bind_by_value(
        &mut self,
        _code: &CompiledCode,
        _name_idx: u32,
        _arg_sources_idx: Option<u32>,
        _owed: u32,
        _compiled_fns: &CompiledFns,
    ) -> bool {
        false
    }

    /// Pop the value a `Return` hands out. ADR-20111: `return f(...)` of a
    /// call that returned a parameter bare still owes that parameter's
    /// Scalar, which [`Self::settle_owed_return`] settles.
    // Cost: O(1), plus `settle_owed_return` for an owed value.
    #[inline]
    pub(super) fn pop_return_value(&mut self, code: &CompiledCode) -> Value {
        let owed = self
            .stack
            .len()
            .checked_sub(1)
            .is_some_and(|top| self.locals.owed_mut().take(top));
        let val = self.stack.pop().unwrap_or(Value::NIL);
        if owed {
            self.settle_owed_return(code, val)
        } else {
            val
        }
    }

    /// ADR-20111: the routine returns `val`, a callee's result that still owes
    /// the callee parameter's read-only Scalar. It is the routine's result as
    /// [`Self::exec_readonly_param_cell_at`] would hand out its own parameter:
    /// still owed to an owed-argument site (the light call completion records
    /// it), bare to a value-only caller, and paid to any other caller.
    // Cost: O(f), as `routine_result_value_only`.
    fn settle_owed_return(&mut self, code: &CompiledCode, val: Value) -> Value {
        if self
            .locals
            .owed_mut()
            .claim_owed_result(code as *const CompiledCode as usize)
            || self.routine_result_value_only(code)
        {
            val
        } else {
            Self::readonly_param_cell(val)
        }
    }

    /// ADR-20111: a light call from an owed-argument site returned its
    /// parameter `val` bare; record its result position `index` as owing the
    /// Scalar. A Pair is paid at once: the argument compiler's
    /// `ContainerizePair` would turn the bare Pair into a positional one that
    /// the read-only Scalar never was. A position outside the record's
    /// window is paid at once too.
    // Cost: O(1).
    #[cold]
    pub(super) fn owe_call_result(&mut self, val: Value, index: usize) -> Value {
        if !val.is_any_pair_value() && self.locals.owed_mut().set(index) {
            val
        } else {
            Self::readonly_param_cell(val)
        }
    }
}
