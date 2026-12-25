//! Dispatching a role's `multi submethod BUILD`/`TWEAK` in a construction
//! phase: one candidate runs, the one the constructor's arguments bind to.

use super::*;

impl Interpreter {
    /// The candidate of a role's `multi submethod` phase step (`defs`, in
    /// declaration order) that the constructor's named arguments `args`
    /// select, ranked as any multi-method dispatch ranks them. No candidate
    /// binding is `X::Multi::NoMatch`, and an ambiguous pick is
    /// `X::Multi::Ambiguous`, as rakudo reports for `C.new(...)`.
    // Cost: O(c * b + c^2 * h), c = candidates, b = one trial bind,
    // h = one nominal-type relation walk (`pick_method_winner`).
    pub(super) fn pick_role_phase_candidate(
        &mut self,
        class_name: &str,
        role_sym: Symbol,
        method_name: &str,
        defs: &[MethodDef],
        args: &[Value],
        inv: &Value,
    ) -> Result<MethodDef, RuntimeError> {
        let role_bindings = self.types.registry().get_role_param_bindings(class_name);
        let mut matches = Vec::new();
        let mut rivals = Vec::new();
        for def in defs {
            if self.method_args_match_for_invocant(
                class_name,
                def,
                args,
                role_bindings.as_ref(),
                Some(inv),
            )? {
                matches.push((role_sym, def.clone()));
            } else {
                rivals.push((role_sym, Rival::owned(def.clone())));
            }
        }
        let saved_ambiguous = std::mem::take(&mut self.dispatch.dispatch_ambiguous);
        let picked = self.pick_method_winner(&[role_sym], args, Some(inv), matches, rivals);
        let ambiguous = std::mem::replace(&mut self.dispatch.dispatch_ambiguous, saved_ambiguous);
        // The candidates are the role's, which the class's own method table
        // does not list: the error names them directly.
        let sigs = || {
            defs.iter()
                .map(|def| crate::runtime::class::format_method_def_signature(def, class_name, None))
                .collect::<Vec<_>>()
        };
        if ambiguous {
            return Err(super::methods_signature_errors::make_multi_ambiguous_error(
                method_name,
                class_name,
                &sigs(),
            ));
        }
        match picked {
            Some((_, def)) => Ok(def),
            None => {
                let profile = self.format_call_arg_profile(args);
                Err(super::methods_signature_errors::make_multi_no_match_error_detailed(
                    method_name,
                    class_name,
                    true,
                    &profile,
                    &sigs(),
                ))
            }
        }
    }
}
