//! What a light closure call does for a parameter the body alone cannot answer
//! for (#17497): the `where` clauses, run in the finished frame as the light
//! routine call's prologue runs them, and the type record a typed `is copy`
//! parameter's stores are checked against.

use super::vm_closure_light_call::LightBind;
use super::*;
use crate::param_code::ParamCode;

impl Interpreter {
    /// Record the type of each typed `is copy` parameter in the call's own env
    /// tier, where the body's stores look for it.
    // Cost: O(p), p = parameters.
    pub(super) fn record_light_copy_types(
        &mut self,
        data: &crate::value::SubData,
        bind: &LightBind<'_>,
    ) {
        let LightBind::Def(params) = bind else {
            return;
        };
        for (param, pd) in params.iter().zip(data.param_defs.iter()) {
            if param.copy() && param.nominal().is_some() {
                self.bind_param_type_constraint_sym(
                    &pd.name,
                    param.sym(),
                    self.param_container_type(pd).as_deref(),
                );
            }
        }
    }

    /// Run the parameters' `where` clauses, in order, in the finished frame.
    /// A failure leaves the arguments in `unbound`, for
    /// [`Self::light_closure_bind_error`].
    // Cost: O(p), p = parameters, plus the user code of each clause.
    #[inline(never)]
    pub(super) fn run_light_closure_wheres(
        &mut self,
        data: &crate::value::SubData,
        bind: &LightBind<'_>,
        unbound: &mut Option<Vec<Value>>,
    ) -> Result<(), RuntimeError> {
        let LightBind::Def(params) = bind else {
            return Ok(());
        };
        for (i, (param, pd)) in params.iter().zip(data.param_defs.iter()).enumerate() {
            if !param.checked() {
                continue;
            }
            let value = self.locals[i].clone().into_deref();
            if let Some(cmp) = pd.code.chunks().and_then(|chunks| chunks.where_int_compare)
                && self.topic_int_compare_holds(cmp, &value) == Some(true)
            {
                continue;
            }
            let checked = self.check_positional_param_where_constraint(
                pd,
                &pd.name,
                param.sym(),
                &value,
                false,
                false,
                false,
            );
            if checked.is_err() {
                *unbound = Some((0..params.len()).map(|i| self.locals[i].clone()).collect());
                return checked;
            }
        }
        Ok(())
    }

    /// The error of a call of `data` with `args` whose `where` failed with
    /// `e`, once the caller's state is back.
    // Cost: O(a), a = arguments.
    #[cold]
    #[inline(never)]
    pub(super) fn light_closure_bind_error(
        &mut self,
        e: RuntimeError,
        data: &crate::value::SubData,
        args: &[Value],
    ) -> RuntimeError {
        self.enhance_binding_error_at_site(
            e,
            &crate::runtime::call_site::CallSite::none(),
            data.package,
            data.name.as_str(),
            &data.param_defs,
            args,
        )
    }
}
