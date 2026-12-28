use super::*;

impl Interpreter {
    pub(super) fn call_infix_fallback(
        &mut self,
        name: &str,
        infix_name: Option<&str>,
        call_args: Vec<Value>,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        // No declared candidate took the call: the core operator runs the
        // operand it was handed as a block (`Compiler::thunk_operand`).
        if call_args.len() >= 2 && matches!(name, "andthen" | "orelse" | "notandthen" | "xx") {
            let operands = call_args.into_iter().map(unwrap_operand_value).collect();
            return self.core_thunking_infix(name, operands);
        }
        // When an infix operator is called with a single Iterable argument,
        // flatten it into elements (like a +@foo slurpy) and reduce over them.
        let call_args = if call_args.len() == 1 {
            match call_args[0].view() {
                ValueView::Hash(map) => {
                    // Break Hash into Pairs
                    map.iter()
                        .map(|(k, v)| Value::pair(k.clone(), v.clone()))
                        .collect::<Vec<_>>()
                }
                ValueView::Array(items, ..) => items.iter().cloned().collect(),
                _ => call_args,
            }
        } else {
            call_args
        };
        // A named argument (a trailing adverb, `1 + 2 :adverb`) reaches a core
        // operator no candidate of which declares a named parameter: rakudo
        // rejects the call instead of ignoring the adverb.
        if let Some(op_name) = infix_name
            && call_args
                .iter()
                .skip(1)
                .any(|arg| matches!(arg.view(), ValueView::Pair(..)))
            && !matches!(
                crate::runtime::native_infix_dispatch::core_infix_candidates(op_name),
                crate::runtime::native_infix_dispatch::CoreInfixCandidates::Shadowing
            )
            && !self.user_infix_override(op_name)
        {
            return Err(
                crate::runtime::incdec_rw_sub::core_infix_named_argument_error(op_name, &call_args),
            );
        }
        // A set operand is walked through its elements, as in the operator
        // form (`3 ∈ @c`): a user `Iterable` instance, and a multi-dimensional
        // shaped array through its leaves (#14308).
        let call_args = if call_args.len() == 2 && crate::runtime::is_set_operator(name) {
            let mut walked = Vec::with_capacity(2);
            for arg in call_args {
                let arg = self.iterable_instance_elements(unwrap_operand_value(arg))?;
                let arg = crate::value::shaped_array::shaped_array_leaves_list(&arg).unwrap_or(arg);
                walked.push(arg);
            }
            if let Some(op) = crate::runtime::SetOp::from_op(name)
                && !crate::vm::vm_set_ops::adds_lists_whole(op, &walked[0], &walked[1])
            {
                for arg in &mut walked {
                    *arg = self.flat_set_operand(std::mem::replace(arg, Value::NIL))?;
                }
            }
            walked
        } else {
            call_args
        };
        if let Some(removed) = crate::runtime::removed_operators::removed_infix_error(name) {
            return Err(removed);
        }
        if call_args.len() == 2
            && infix_name.is_none_or(|op| !self.is_candidate_less_proto(op))
            && let Some(value) = self.core_infix_values(
                name,
                &unwrap_operand_value(call_args[0].clone()),
                &unwrap_operand_value(call_args[1].clone()),
                code,
            )?
        {
            return Ok(value);
        }
        if call_args.len() == 2 {
            match name {
                "(elem)" | "∈" => {
                    return self.eval_counting_with_junctions(
                        call_args[0].clone(),
                        call_args[1].clone(),
                        Self::set_elem_core_values,
                    );
                }
                "~&" | "~|" | "~^" => {
                    let bitwise: fn(&mut Interpreter, Value, Value) -> Result<Value, RuntimeError> =
                        match name {
                            "~&" => |vm, l, r| vm.str_bitwise_values("~&", l, r),
                            "~|" => |vm, l, r| vm.str_bitwise_values("~|", l, r),
                            _ => |vm, l, r| vm.str_bitwise_values("~^", l, r),
                        };
                    return self.eval_binary_with_junctions(
                        call_args[0].clone(),
                        call_args[1].clone(),
                        bitwise,
                    );
                }
                "(cont)" | "∋" => {
                    return self.eval_counting_with_junctions(
                        call_args[0].clone(),
                        call_args[1].clone(),
                        Self::set_cont_core_values,
                    );
                }
                "(==)" | "≡" | "≢" => {
                    // The junction helper runs a lazy operand first; only then
                    // are its elements there to walk.
                    let equality: fn(
                        &mut Interpreter,
                        Value,
                        Value,
                    ) -> Result<Value, RuntimeError> = if name == "≢" {
                        |vm, l, r| {
                            vm.set_equality_core_values(l, r)
                                .map(|same| !same)
                                .map(Value::truth)
                        }
                    } else {
                        |vm, l, r| vm.set_equality_core_values(l, r).map(Value::truth)
                    };
                    return self.eval_counting_with_junctions(
                        unwrap_operand_value(call_args[0].clone()),
                        unwrap_operand_value(call_args[1].clone()),
                        equality,
                    );
                }
                // The set relations: a user candidate that lost to the core
                // `(Any, Any)` one (`core_infix_verdict`) lands here.
                "(<=)" | "⊆" | "(>=)" | "⊇" | "(<)" | "⊂" | "(>)" | "⊃" => {
                    super::vm_set_ops::refuse_lazy_sets(
                        &unwrap_operand_value(call_args[0].clone()),
                        &unwrap_operand_value(call_args[1].clone()),
                    )?;
                    let (left, right) = self.walk_set_operands(
                        None,
                        unwrap_operand_value(call_args[0].clone()),
                        unwrap_operand_value(call_args[1].clone()),
                    )?;
                    let relation: fn(
                        &mut Interpreter,
                        Value,
                        Value,
                    ) -> Result<Value, RuntimeError> = match name {
                        "(<=)" | "⊆" => |_, l, r| {
                            Ok(Value::truth(crate::vm::vm_set_ops::quant_hash_subset(
                                &l, &r,
                            )))
                        },
                        "(>=)" | "⊇" => |_, l, r| {
                            Ok(Value::truth(crate::vm::vm_set_ops::quant_hash_subset(
                                &r, &l,
                            )))
                        },
                        "(<)" | "⊂" => |_, l, r| {
                            Ok(Value::truth(
                                crate::vm::vm_set_ops::quant_hash_strict_subset(&l, &r),
                            ))
                        },
                        _ => |_, l, r| {
                            Ok(Value::truth(
                                crate::vm::vm_set_ops::quant_hash_strict_subset(&r, &l),
                            ))
                        },
                    };
                    return self.eval_binary_with_junctions(left, right, relation);
                }
                _ => {}
            }
        }
        // `cmp` is normally a dedicated opcode, but importing a user-defined
        // `infix:<cmp>` causes the compiler to retain the generic infix-call
        // path so that its multi candidates can participate. Once those
        // candidates decline, use the same native structural implementation
        // as the dedicated opcode; the generic reduction only knows about
        // native Range variants and would order an `is Range` instance by its
        // representation instead of its bounds.
        if call_args.len() == 2 && name == "cmp" {
            let left = unwrap_operand_value(call_args[0].clone())
                .deref_container()
                .deitemize_element();
            let right = unwrap_operand_value(call_args[1].clone())
                .deref_container()
                .deitemize_element();
            return self.cmp_value(left, right);
        }
        if let Some(value) = self.core_comparison_or_concat(name, &call_args)? {
            return Ok(value);
        }
        if let Some(value) = self.core_spelled_arithmetic(name, &call_args)? {
            return Ok(value);
        }
        if call_args.len() == 2
            && let Some(result) = self.range_instance_arithmetic(
                name,
                &unwrap_operand_value(call_args[0].clone()),
                &unwrap_operand_value(call_args[1].clone()),
            )?
        {
            return Ok(result);
        }
        if name == "X" && call_args.len() >= 2 {
            // One n-ary product over the operands as written: a parenthesized
            // operand that is itself a product stays one nested column
            // (`(A X B) X C` yields `((a, b), c)`), unlike a pairwise fold
            // that would extend the left operand's rows.
            let mut operands = Vec::with_capacity(call_args.len());
            for arg in &call_args {
                operands.push(self.fetch_proxy_for_store(unwrap_operand_value(arg.clone()))?);
            }
            // An infinite operand makes the product a lazy stage, as for the
            // meta-operator form.
            let combine = crate::vm::vm_meta_ops::meta_row_combine(crate::sym!(""), false);
            if let Some(pipe) = Self::lazy_cross_pipe(&operands, combine) {
                return Ok(pipe);
            }
            let mut columns = Vec::with_capacity(operands.len());
            for operand in &operands {
                columns.push(self.cross_operand_list(operand)?);
            }
            return Ok(Value::seq(
                crate::builtins::cross_product::cross_product_rows(&columns, false),
            ));
        }
        // `eqv` is not a pure table operation: rakudo's rule for user objects
        // (identical, or the same type and equal `.raku`), the lazy-iterable
        // rules and the Seq protocol live in `eqv_values`. A unit that declares
        // its own `infix:<eqv>` candidate compiles the operator to this generic
        // route rather than `OpCode::Eqv`, and the pure `Value::eqv` of the
        // reduction table below compared two equal Red columns structurally
        // (GH-15203).
        if name == "eqv" && call_args.len() == 2 {
            let left = self.fetch_proxy_for_store(unwrap_operand_value(call_args[0].clone()))?;
            let right = self.fetch_proxy_for_store(unwrap_operand_value(call_args[1].clone()))?;
            return self.eqv_values(left, right);
        }
        // `x` coerces its operands through their methods (the count by
        // `.Int`, the string by `.Str`), which the pure reduction table below
        // cannot call: a unit with its own `infix:<x>` candidate compiles the
        // operator to this route, and `$obj x 2` must still be the built-in's.
        if name == "x" && call_args.len() >= 2 {
            let mut operands = Vec::with_capacity(call_args.len());
            for arg in call_args {
                operands.push(self.fetch_proxy_for_store(unwrap_operand_value(arg.clone()))?);
            }
            return self.call_repeat_infix("x", &operands);
        }
        // `1 ^... 3 ^... 1`: one call over all its operands.
        if Self::is_sequence_infix(name) {
            let mut operands = Vec::with_capacity(call_args.len());
            for arg in call_args {
                operands.push(self.fetch_proxy_for_store(unwrap_operand_value(arg))?);
            }
            return self.call_infix_routine(Self::normalize_unicode_infix(name), &operands);
        }
        if call_args.len() >= 2 {
            // `apply_reduction_op` is always a NATIVE reduction (`+`, `mod`,
            // junctions, ...) — never a call that could bind an `is rw`
            // parameter — so unwrap the `WrapVarRef` tag
            // `compile_expr_infix_func` attaches to a variable operand for
            // that possibility (already tried and declined by every caller
            // of this function). Left wrapped, the native op's own type
            // matching (e.g. `arith_mod`) sees an unmatched `VarRef` view and
            // silently defaults instead of computing the real value.
            //
            // A `Proxy` operand (an `is rw` method's answer) is FETCHed here:
            // the native op reads plain values, and the operand only reaches
            // this point raw because user `multi infix:<op>` candidates with
            // `is rw` parameters were tried first and declined.
            let mut acc = self.fetch_proxy_for_store(unwrap_operand_value(call_args[0].clone()))?;
            let mut reduced = true;
            for rhs in &call_args[1..] {
                let rhs = self.fetch_proxy_for_store(unwrap_operand_value(rhs.clone()))?;
                Self::refuse_failure_operands(name, &acc, &rhs)?;
                // The native operators read a `.map` that has not run yet as
                // empty.
                self.reify_map_grep_seq(&acc)?;
                self.reify_map_grep_seq(&rhs)?;
                if name == "minmax" {
                    acc = self.minmax_of([&acc, &rhs].into_iter())?;
                    continue;
                }
                match crate::runtime::Interpreter::apply_reduction_op(name, &acc, &rhs) {
                    Ok(value) => acc = value,
                    Err(_) => {
                        reduced = false;
                        break;
                    }
                }
            }
            if reduced {
                return Ok(acc);
            }
        }
        // Past this point every remaining candidate is looked up by name
        // (`call_user_routine_direct`, `call_function_compiled_first`, the
        // core routine below) — including a purely custom `infix:<op>` sub
        // that `try_user_infix` never saw because it only competes against a
        // CORE-recognized operator name. Such a sub may still declare an
        // `is rw` parameter (French's `&infix:<plus_égal>`), so `call_args`
        // stays wrapped here; only the native reduction above is unwrapped.
        if let Some(op_name) = infix_name
            && let Ok(v) = loan_env!(self, call_user_routine_direct(op_name, call_args.clone()))
        {
            return Ok(v);
        }
        if crate::vm::vm_meta_ops::should_retry_with_canonical_infix_name(name)
            && let Some(op_name) = infix_name
            && let Ok(v) =
                self.call_function_compiled_first(op_name, call_args.clone(), compiled_fns)
        {
            return Ok(v);
        }
        // Everything below reaches a core routine of the operator's *bare*
        // name — the core `sub cross`, not a core `&infix:<cross>`, which
        // rakudo does not have. A user declaration of such a name is a fresh
        // lexical routine that SHADOWS the operator outright (ADR-0093), so
        // once the user's own candidates have declined the call there is
        // nothing left to fall through to: the answer is X::Multi::NoMatch
        // naming only their signatures, exactly as rakudo reports it.
        // Operators rakudo really does declare (`+`, `minmax`, ...) classify as
        // `Modelled`/`Unmodelled` and keep their core candidate, per ADR-0071.
        // `has_multi_function_cached` is the same gate ADR-0071 rule 5 uses: a
        // plain `sub infix:<op>` is a lexical shadow rather than a candidate,
        // so it either resolved above and replaced the operator outright, or it
        // is not visible here at all. Only a `multi` can reach this point
        // having declined the call — and requiring one is also what keeps a
        // module-private `sub infix:<notthere>` (roast
        // S06-operator-overloading/imported-subs.t, declared but never
        // exported) falling through to rakudo's own answer for it,
        // "Two terms in a row", instead of being reported as a candidate set
        // the caller cannot see.
        if let Some(op_name) = infix_name
            && matches!(
                crate::runtime::native_infix_dispatch::core_infix_candidates(op_name),
                crate::runtime::native_infix_dispatch::CoreInfixCandidates::Shadowing
            )
            && self.user_infix_override(op_name)
            && self.has_multi_function_cached(op_name)
        {
            // Candidates that tie are X::Multi::Ambiguous.
            self.resolve_function_with_types(op_name, &call_args)?;
            return Err(self.multi_no_match_error(op_name, &call_args));
        }
        // A user `proto sub infix:<op>` with no candidate: the operator parsed
        // (the proto alone registers it), but nothing can answer the call
        // (mutsu#10531).
        if let Some(op_name) = infix_name
            && self.is_candidate_less_proto(op_name)
        {
            return Err(self.multi_no_candidates_error(op_name, &call_args));
        }
        // A user `proto sub infix:<op>` whose body answers the call itself
        // (no `{*}` dispatch) is an ordinary routine (mutsu#10696); neither
        // the direct routine lookup above nor the by-name call below resolves
        // a proto, so run it here.
        if let Some(op_name) = infix_name
            && let Some(proto) = self.resolve_proto_function(op_name)
        {
            if let Some(result) = self.vm_try_run_resolved_proto_body(
                op_name,
                &proto,
                call_args.clone(),
                compiled_fns,
                &crate::runtime::CallSite::none(),
            ) {
                return result;
            }
            return self.call_proto_function(
                op_name,
                &proto,
                &call_args,
                &crate::runtime::CallSite::none(),
            );
        }
        match self.call_function_compiled_first(name, call_args.clone(), compiled_fns) {
            Ok(v) => Ok(v),
            Err(err) => {
                // `for foo-bar() -> ...` currently produces an infix AST fallback call.
                // If `foo-bar` has explicit empty signature `:()`, retry zero-arg dispatch.
                let is_empty_sig_rejection = err
                    .message
                    .starts_with("Too many positionals passed; expected 0 arguments but got")
                    || err.message.starts_with("Unexpected named argument '");
                if is_empty_sig_rejection {
                    if let Ok(v) = self.call_function_compiled_first(name, Vec::new(), compiled_fns)
                    {
                        return Ok(v);
                    }
                    if crate::vm::vm_meta_ops::should_retry_with_canonical_infix_name(name)
                        && let Some(op_name) = infix_name
                        && let Ok(v) =
                            self.call_function_compiled_first(op_name, Vec::new(), compiled_fns)
                    {
                        return Ok(v);
                    }
                    if let Some(op_name) = infix_name {
                        let op_env_name = format!("&{}", op_name);
                        if let Some(code_val) = self.env().get(&op_env_name).cloned() {
                            return self.vm_call_on_value(code_val, Vec::new(), None);
                        }
                    }
                    let bare_env_name = format!("&{}", name);
                    if let Some(code_val) = self.env().get(&bare_env_name).cloned() {
                        return self.vm_call_on_value(code_val, Vec::new(), None);
                    }
                    let method_name = name
                        .strip_prefix("infix:<")
                        .and_then(|s| s.strip_suffix('>'))
                        .unwrap_or(name);
                    if !method_name.is_empty()
                        && !call_args.is_empty()
                        && call_args[0].to_string_value() == "method"
                    {
                        let mut attrs = std::collections::HashMap::new();
                        attrs.insert("name".to_string(), Value::str(method_name.to_string()));
                        attrs.insert("is_dispatcher".to_string(), Value::FALSE);
                        let mut sig_attrs = std::collections::HashMap::new();
                        sig_attrs.insert("params".to_string(), Value::array(Vec::new()));
                        attrs.insert(
                            "signature".to_string(),
                            Value::make_instance(crate::sym!("Signature"), sig_attrs),
                        );
                        attrs.insert("returns".to_string(), Value::package(crate::sym!("Mu")));
                        attrs.insert("of".to_string(), Value::package(crate::sym!("Mu")));
                        return Ok(Value::make_instance(crate::sym!("Method"), attrs));
                    }
                    Err(RuntimeError::syntax_confused_with_reason(
                        "Two terms in a row",
                    ))
                } else {
                    if let Some(op_name) = infix_name {
                        let op_env_name = format!("&{}", op_name);
                        if let Some(code_val) = self.env().get(&op_env_name).cloned() {
                            return self.vm_call_on_value(code_val, call_args, None);
                        }
                    }
                    let bare_env_name = format!("&{}", name);
                    if let Some(code_val) = self.env().get(&bare_env_name).cloned() {
                        self.vm_call_on_value(code_val, call_args, None)
                    } else {
                        let method_name = name
                            .strip_prefix("infix:<")
                            .and_then(|s| s.strip_suffix('>'))
                            .unwrap_or(name);
                        if !method_name.is_empty()
                            && !call_args.is_empty()
                            && call_args[0].to_string_value() == "method"
                        {
                            let mut attrs = std::collections::HashMap::new();
                            attrs.insert("name".to_string(), Value::str(method_name.to_string()));
                            attrs.insert("is_dispatcher".to_string(), Value::FALSE);
                            let mut sig_attrs = std::collections::HashMap::new();
                            sig_attrs.insert("params".to_string(), Value::array(Vec::new()));
                            attrs.insert(
                                "signature".to_string(),
                                Value::make_instance(crate::sym!("Signature"), sig_attrs),
                            );
                            attrs.insert("returns".to_string(), Value::package(crate::sym!("Mu")));
                            attrs.insert("of".to_string(), Value::package(crate::sym!("Mu")));
                            return Ok(Value::make_instance(crate::sym!("Method"), attrs));
                        }
                        // A core operator exists: what it threw is the error.
                        if crate::compiled_operator::is_builtin_infix(method_name) {
                            return Err(err);
                        }
                        Err(RuntimeError::syntax_confused_with_reason(
                            "Two terms in a row",
                        ))
                    }
                }
            }
        }
    }

    /// The core `andthen`, `orelse`, `notandthen` or `xx` over `operands`,
    /// whose on-demand ones may be blocks.
    // Cost: O(n) plus the blocks run, n = operands (`xx`: the repeat count).
    fn core_thunking_infix(
        &mut self,
        name: &str,
        operands: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut operands = operands.into_iter();
        let mut acc = operands.next().unwrap_or(Value::NIL);
        for operand in operands {
            if name == "xx" {
                acc = self.list_repeat(&acc, &operand, false)?;
                continue;
            }
            let defined = crate::runtime::types::value_is_defined(&acc);
            match name {
                "orelse" if defined => return Ok(acc),
                "andthen" if !defined => return Ok(Value::slip(Vec::new())),
                "notandthen" if defined => return Ok(Value::slip(Vec::new())),
                _ => acc = self.builtin_andthen_finalize(&[acc, operand])?,
            }
        }
        Ok(acc)
    }

    /// Apply the core Range arithmetic candidate to an `is Range` instance.
    /// Native Range values already reach the arithmetic builtins directly, but
    /// a user-defined infix family (Math::Interval's `Rangy` operators are the
    /// representative case) routes a non-matching mixed operand through this
    /// generic fallback. Materialize the inherited/delegated bounds first so
    /// the existing Range arithmetic remains the single implementation.
    pub(crate) fn range_instance_arithmetic(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let as_range = |this: &mut Self, value: &Value| -> Result<Option<_>, RuntimeError> {
            let ValueView::Instance { class_name, .. } = value.view() else {
                return Ok(None);
            };
            if !this
                .types
                .class_mro(class_name.as_str())
                .iter()
                .any(|name| *name == crate::sym!("Range"))
            {
                return Ok(None);
            }
            let Some((min, max, excludes_min, excludes_max)) =
                this.range_parts_via_dispatch(value)?
            else {
                return Ok(None);
            };
            Ok(Some(Value::generic_range(
                min,
                max,
                excludes_min,
                excludes_max,
            )))
        };
        let left_range = as_range(self, left)?;
        let right_range = as_range(self, right)?;
        let instance = if left_range.is_some() { left } else { right };
        let result = match op {
            "+" => left_range
                .map(|range| crate::builtins::arith_add(range, right.clone()))
                .or_else(|| {
                    right_range.map(|range| crate::builtins::arith_add(range, left.clone()))
                })
                .transpose()?,
            "-" => left_range.map(|range| crate::builtins::arith_sub(range, right.clone())),
            "*" => left_range
                .map(|range| crate::builtins::arith_mul(range, right.clone()))
                .or_else(|| {
                    right_range.map(|range| crate::builtins::arith_mul(range, left.clone()))
                }),
            "/" => left_range
                .map(|range| crate::builtins::arith_div(range, right.clone()))
                .transpose()?,
            _ => None,
        };
        Ok(result.map(|range| crate::builtins::arith::range::in_class_of(instance, range)))
    }
}

/// A native operator's operand: the value behind the `WrapVarRef` tag of a
/// variable operand and behind the container cell (`IndexArgRef`) of a
/// subscripted one, which an `is rw` candidate would have bound but a core
/// operator reads through.
// Cost: O(1).
pub(super) fn unwrap_operand_value(value: Value) -> Value {
    let value = crate::vm::vm_call_helpers::unwrap_var_ref_value(value);
    if value.is_container_ref() {
        value.into_deref()
    } else {
        value
    }
}
