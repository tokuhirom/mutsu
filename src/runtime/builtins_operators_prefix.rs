use super::*;

impl Interpreter {
    /// The truth of the one argument of `so(...)` and `not(...)`, whose
    /// signature is `(Mu $, *%)`. A lone named argument is read as a pair.
    // Cost: O(a) to count the arguments, plus the argument's `Bool`.
    pub(crate) fn truth_of_only_argument(&mut self, args: &[Value]) -> Result<bool, RuntimeError> {
        use super::types::arity_message::{too_few_positionals, too_many_positionals};
        if let [only] = args {
            return Ok(self.eval_truthy(only.unwrap_varref()));
        }
        let mut positional = args.iter().filter(|arg| !arg.is_string_pair_value());
        match (positional.next(), positional.count()) {
            (Some(only), 0) => Ok(self.eval_truthy(only.unwrap_varref())),
            (Some(_), more) => Err(RuntimeError::new(too_many_positionals(1, 1, more + 1))),
            (None, _) => Err(RuntimeError::new(too_few_positionals(1, Some(1), 0))),
        }
    }

    /// The core (non-mutating) implementation of a single-argument prefix
    /// operator, bypassing user `multi prefix:<op>` candidates.
    ///
    /// Shared by the call-fallback path (a user `multi prefix:<->` made `-$x`
    /// a call but none of its candidates took the argument) and by the final
    /// leg of `callsame`/`nextsame`/`callwith`/`nextwith` from a user prefix
    /// candidate: core operators are not `FunctionDef`s in the multi list, yet
    /// Raku exposes them as the next candidate (`multi prefix:<->(UInt $n) {
    /// callsame() mod $*modulus }`, the FiniteFields dist). Returns `None` for
    /// an operator this table does not cover.
    // Cost: O(1) dispatch, plus the operator's own cost on `arg`.
    pub(crate) fn core_prefix_op(
        &mut self,
        op: &str,
        arg: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        // An lvalue argument arrives tagged as a `VarRef` (the call site
        // cannot know no user candidate wants `is rw`); the core operators
        // read its value. Without this `-$x` computed `-(VarRef)`, i.e. 0.
        let name = self.core_prefix_operand_name(arg);
        let arg = arg.unwrap_varref();
        if matches!(op, "~" | "-" | "−")
            && let Err(refused) = self.refuse_prefix_outside_any(
                if op == "~" { "prefix:<~>" } else { "prefix:<->" },
                &arg.deref_container(),
            )
        {
            return Some(Err(refused));
        }
        if op == "~" && arg.with_deref(Value::is_package_value) {
            return Some(self.coerce_stringy_operand_named(arg.deref_container(), name.as_deref()));
        }
        // An undefined operand warns, as it does for the operator itself.
        let number;
        let arg = if matches!(op, "+" | "-" | "−")
            && arg.with_deref(|value| value.is_package_value() || value.is_nil())
        {
            let undefined = arg.deref_container();
            if let Err(refused) = crate::runtime::require_numeric_candidate(&undefined) {
                return Some(Err(refused));
            }
            match self.numify_undefined_operand(undefined, "Numeric", name) {
                Ok(zero) => number = zero,
                Err(e) => return Some(Err(e)),
            }
            &number
        } else {
            arg
        };
        Some(match op {
            "!" => Ok(Value::truth(!self.eval_truthy(arg))),
            "+" => crate::runtime::require_numeric_candidate(arg)
                .map(|()| crate::runtime::coerce_to_numeric(arg.clone())),
            "-" | "−" => crate::builtins::arith_negate(arg.clone()),
            "~" => {
                if let Some(err) = self.failure_to_runtime_error_if_unhandled(arg) {
                    return Some(Err(err));
                }
                Ok(Value::str(crate::runtime::utils::coerce_to_str(arg)))
            }
            "?" | "so" => Ok(Value::truth(self.eval_truthy(arg))),
            "not" | "?^" => Ok(Value::truth(!self.eval_truthy(arg))),
            "+^" => crate::runtime::require_numeric_candidate(arg).and_then(|()| {
                let number = crate::runtime::coerce_to_numeric(arg.clone());
                let negated = crate::builtins::int_bitneg(&number);
                Self::unhandled_failure_error(&negated).map(|()| negated)
            }),
            "~^" => Ok(Self::str_bit_neg(arg)),
            "^" => self.build_upto_range(arg.clone()),
            _ => return None,
        })
    }

    /// What a warning calls the operand `arg` of a prefix operator that runs
    /// as a routine: the element a hyper is at, or the variable passed.
    // Cost: O(1) for a defined operand, else `named_operand_container`.
    fn core_prefix_operand_name(&mut self, arg: &Value) -> Option<String> {
        if let Some(names) = self.io.element_operand_names.take() {
            let [name, _] = *names;
            return name;
        }
        self.operator_argument_name(arg, 0)
    }

    /// A routine call can carry a variable on the operand or in the
    /// call site's source table when dispatch already took its value.
    // Cost: O(1) for a defined operand, otherwise as named_operand_container.
    pub(super) fn operator_argument_name(&self, arg: &Value, index: usize) -> Option<String> {
        let value = arg.unwrap_varref();
        if !value.with_deref(Value::is_package_value) {
            return None;
        }
        if let Some(name) = super::scalar_container_name::operand_name(value) {
            return Some(name);
        }
        if let Some(name) = super::scalar_container_name::declared_name(value) {
            return Some(name.resolve());
        }
        let name = match arg.as_varref() {
            Some((name, _, _)) => name.as_str(),
            None => self.dispatch.pending_call_arg_sources()?.get(index)?.as_deref()?,
        };
        if name.contains("__") || name.starts_with(['@', '%', '&']) {
            return None;
        }
        self.named_operand_container(crate::symbol::Symbol::intern(&format!("${name}")))
    }

    /// The core implementation of a non-mutating postfix operator, bypassing
    /// user `multi postfix:<op>` candidates: the call fallback, and a
    /// captured-candidate dispatcher none of whose candidates took the
    /// argument (ADR-8751 stage 2). Returns `None` for an operator this table
    /// does not cover.
    // Cost: O(1) dispatch, plus the selected operator's cost on arg.
    pub(crate) fn core_postfix_op(
        &mut self,
        op: &str,
        arg: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        match op {
            "i" => Some(self.core_postfix_i(arg.unwrap_varref())),
            _ => None,
        }
    }

    // Cost: O(m) plus Numeric coercion, m = an instance's MRO depth.
    fn core_postfix_i(&mut self, arg: &Value) -> Result<Value, RuntimeError> {
        if !self.type_matches_value("Numeric", arg) && !self.type_matches_value("Cool", arg) {
            return Err(RuntimeError::typed_msg("X::Multi::NoMatch", format!(
                "Cannot resolve caller postfix:<i>({}); none of these signatures matches",
                crate::value::types::what_type_name(arg)
            )));
        }
        // An instance or type object coerces through its `.Numeric` first.
        let coerced = if matches!(
            arg.view(),
            ValueView::Instance { .. } | ValueView::Package(..) | ValueView::Str(_)
        ) {
            let number = self.call_method_with_values(arg.clone(), "Numeric", vec![])?;
            if crate::value::failure_class::is_failure_value(&number) {
                return Ok(number);
            }
            // `Cool` multiplies its number by `i`, which has no negative zero.
            if let ValueView::Complex(r, i) = number.view() {
                return Ok(Value::complex(r * 0.0 - i, r + i * 0.0));
            }
            number
        } else {
            arg.clone()
        };
        // Applying `i` to an existing Complex (directly, or via a `.Numeric`
        // coercion that returns one) rotates it 90° (multiplies by i):
        // `(r+ei)\i == -e+ri`.
        if let ValueView::Complex(r, i) = coerced.view() {
            return Ok(Value::complex(-i, r));
        }
        let n = crate::runtime::coerce_to_numeric(coerced);
        let num_val = match n.view() {
            ValueView::Int(i) => i as f64,
            ValueView::Num(f) => f,
            ValueView::Rat(n, d) | ValueView::FatRat(n, d) => crate::value::rat_to_f64(n, d),
            ValueView::BigInt(_) | ValueView::BigRat(..) => n.to_f64(),
            _ => {
                return Err(RuntimeError::new(
                    "Cannot coerce to Numeric for postfix:<i>".to_string(),
                ));
            }
        };
        Ok(Value::complex(0.0, num_val))
    }
}
