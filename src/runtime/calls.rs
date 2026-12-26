use super::*;
use crate::ast::FunctionDef;
use crate::value::ValueMap;

impl Interpreter {
    /// Check if a function has the `is DEPRECATED` trait and record a deprecation event,
    /// using an explicit callsite line if provided.
    pub(crate) fn check_deprecation_for_def_with_line(
        &self,
        def: &FunctionDef,
        callsite_line: Option<i64>,
    ) {
        if let Some(ref msg) = def.deprecated_message {
            let file = self
                .env
                .get("*PROGRAM-NAME")
                .map(|v| v.deref_container().to_string_value())
                .unwrap_or_default();
            let line = callsite_line.unwrap_or(self.cur_source_line);
            let kind = def.declarator.callable_type().unwrap_or("Sub");
            // A sub declared in a routine or closure is of the package around
            // that body, not of the body's own scope key (`P::&f/1`).
            let pkg = def.package.resolve();
            let pkg = pkg.split("::&").next().unwrap_or(&pkg);
            super::deprecation::record_deprecation(
                kind,
                def.name.as_str(),
                pkg,
                msg,
                &file,
                line,
            );
        }
    }

    /// Check deprecation for a method call using name, package, and message.
    pub(crate) fn check_deprecation_for_method(&self, name: &str, package: &str, message: &str) {
        self.check_deprecation_for_method_with_line(name, package, message, None);
    }

    /// Check deprecation for a method call, using an explicit callsite line if provided.
    pub(crate) fn check_deprecation_for_method_with_line(
        &self,
        name: &str,
        package: &str,
        message: &str,
        callsite_line: Option<i64>,
    ) {
        let file = self
            .env
            .get("*PROGRAM-NAME")
            .map(|v| v.deref_container().to_string_value())
            .unwrap_or_default();
        let line = callsite_line.unwrap_or(self.cur_source_line);
        super::deprecation::record_deprecation("Method", name, package, message, &file, line);
    }

    /// Build the positional/named argument type-name list used for the
    /// `arguments` attribute of `X::TypeCheck::Argument` (and call profiles).
    /// Skips the internal callsite-line pair and all named (Pair) arguments,
    /// matching Rakudo's `.arguments` which lists only positional argument types.
    pub(crate) fn arg_type_names(args: &[Value]) -> Vec<String> {
        args.iter()
            .filter(|a| {
                !matches!(
                    a.view(),
                    ValueView::Pair(k, _) if k == "__mutsu_test_callsite_line"
                )
            })
            .filter(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            // The object's own class (`f(F)`), not the generic `Any` that
            // `value_type_name` answers for an instance.
            .map(|a| super::utils::got_type_name(a.unwrap_varref()))
            .collect()
    }

    /// A routine's parameters as an error message shows them (`(Int, Str $x)`),
    /// without a method's invocant.
    // Cost: O(p), p = parameters.
    pub(crate) fn build_signature_string(
        param_defs: &[crate::ast::ParamDef],
        return_type: Option<&str>,
        interp: Option<&Interpreter>,
    ) -> String {
        use crate::value::signature::{SigHome, param_defs_to_sig_info, signature_gist};
        let mut info =
            param_defs_to_sig_info(param_defs, return_type.map(str::to_string), SigHome::Routine);
        info.params.retain(|p| !p.is_invocant);
        signature_gist(&info, interp.map(|i| i as _))
    }



}

/// Extract the expected type name from a binding type-check error message.
/// Handles both message shapes mutsu emits:
///   "... expected Sub, got Block"
///   "... expected Int but got Str"
fn extract_expected_type(message: &str) -> Option<String> {
    let after = message.rsplit_once("expected ")?.1;
    let end = after
        .find([',', ';'])
        .or_else(|| after.find(" but "))
        .unwrap_or(after.len());
    let ty = after[..end].trim();
    if ty.is_empty() {
        None
    } else {
        Some(ty.to_string())
    }
}

/// True for the simple built-in types whose binding failure raku surfaces as
/// a compile-time X::TypeCheck::Argument (rather than a runtime
/// X::TypeCheck::Binding::Parameter). Notably excludes `Sub`/`Block` and other
/// `Callable` refinements, which are only checked at run time.
fn is_simple_argument_type(ty: &str) -> bool {
    matches!(
        ty,
        "Int"
            | "Str"
            | "Bool"
            | "Num"
            | "Rat"
            | "Complex"
            | "Real"
            | "Numeric"
            | "Cool"
            | "Any"
            | "Mu"
            | "IO"
            | "Regex"
            | "Callable"
            | "Positional"
            | "Associative"
            | "Range"
            | "Match"
            | "Pair"
            | "List"
            | "Array"
            | "Hash"
            | "Set"
            | "Bag"
            | "Mix"
            | "Junction"
            | "Seq"
            | "Supply"
            | "Promise"
            | "Channel"
    )
}

/// Enhance a binding error with function name, call profile, and signature info.
///
/// `static_site` says whether the call site's argument types are all known
/// at compile time (`OpCode::CallFunc::static_arg_types`). Only such a call
/// is reported as rakudo's compile-time `X::TypeCheck::Argument` ("Calling
/// f(Str) will never work with declared signature ..."); any other keeps
/// the binder's run-time exception (`X::TypeCheck::Binding::Parameter`, or
/// the plain arity error), exactly as rakudo raises it (#10640).
pub(crate) fn enhance_binding_error(
    mut err: RuntimeError,
    func_name: &str,
    param_defs: &[crate::ast::ParamDef],
    args: &[Value],
    static_site: bool,
) -> RuntimeError {
    // Don't enhance errors that are already enhanced or are control flow
    if err.is_return() || err.is_last() || err.is_next() || func_name.is_empty() {
        return err;
    }
    // A subset/where constraint failure is a genuine *runtime* check in
    // raku; it surfaces verbatim ("Constraint type check failed in binding
    // to parameter ..."), never as a compile-flavored "will never work".
    if err.message.starts_with("Constraint type check failed") {
        return err;
    }
    // Likewise `is rw`/`is raw` binding a non-writable argument
    // (`X::Parameter::RW`) is a genuine runtime check, not a compile-time
    // shape mismatch -- and unlike the exception-carrying errors handled
    // below, wrapping it in "Calling f(Int) will never work..." would
    // destroy the class the error records, losing it to the generic
    // X::AdHoc fallback (`roast/S06-traits/misc.t`). Both spellings are
    // accepted: the real `X::Parameter::RW` instance the signature binder
    // and the `for`-loop bind site now raise, and the older "X::Type:
    // text" message convention that other sites still use.
    if err.message.starts_with("X::Parameter::RW:")
        || err.exception.as_ref().is_some_and(|ex| {
            matches!(ex.as_ref().view(),
                ValueView::Instance { class_name, .. }
                    if class_name.as_str() == "X::Parameter::RW")
        })
    {
        return err;
    }
    // Concreteness failures are already complete runtime exceptions. In
    // particular, wrapping them would both change `.Str` and hide the
    // `:U` invocant hint (`multi` versus `.new`). Ordinary sub calls do
    // not have the routine name on the binder's context stack, so repair
    // that one field here while the call site still knows `func_name`.
    let concreteness = err.exception.as_ref().and_then(|ex| {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = ex.as_ref().view()
        else {
            return None;
        };
        if class_name.as_str() != "X::Parameter::InvalidConcreteness" {
            return None;
        }
        let attrs = attributes.as_map();
        Some((
            attrs
                .get("expected")
                .map(Value::to_string_value)
                .unwrap_or_default(),
            attrs
                .get("got")
                .map(Value::to_string_value)
                .unwrap_or_default(),
            attrs
                .get("routine")
                .map(Value::to_string_value)
                .unwrap_or_default(),
            attrs
                .get("param")
                .map(Value::to_string_value)
                .unwrap_or_default(),
            attrs
                .get("should-be-concrete")
                .is_some_and(|v| matches!(v.view(), ValueView::Bool(true))),
            attrs
                .get("param-is-invocant")
                .is_some_and(|v| matches!(v.view(), ValueView::Bool(true))),
        ))
    });
    if let Some((expected, got, routine, param, should_be_concrete, param_is_invocant)) =
        concreteness
    {
        if !param_is_invocant && routine == "<anon>" {
            let hint = err.take_hint();
            let mut fixed = RuntimeError::parameter_invalid_concreteness(
                &expected,
                &got,
                func_name,
                &param,
                should_be_concrete,
                false,
            );
            fixed.set_hint(hint);
            return fixed;
        }
        return err;
    }
    // So is a value that the parts of a parameter do not take (`|c ($x, $y)`).
    if !static_site
        || err.message.contains(" in sub-signature")
        || surplus_left_to_the_binder(&err, param_defs, args)
    {
        return err;
    }
    // A signature with a generic type capture (`sub c(::T $x, T $y, $z)`)
    // cannot be checked at compile time at all -- what `T` means is only
    // known once `$x` binds -- so rakudo reports a plain RUNTIME
    // `X::TypeCheck::Binding::Parameter` for it, never the compile-time
    // "Calling c(Str, Int, Str) will never work with declared signature"
    // shape this wrapper models. (The `has_type_captures` test below
    // already refuses to *reclassify* such an error as the compile-time
    // `X::TypeCheck::Argument`; the message has to stay honest too.)
    //
    // A capture is recorded on the DECLARING parameter's `type_capture`
    // field (`::T $x` is `ParamDef { name: "x", type_capture: Some("T") }`),
    // not as a parameter of its own.
    let signature_has_type_captures = param_defs.iter().any(|pd| {
        crate::qualified::is_type_capture(&pd.name)
            || pd.is_bare_type_capture()
            || pd.captured_type_name().is_some()
    });
    if signature_has_type_captures
        || super::static_refute_check::left_to_the_binder(&err.message, param_defs, args)
    {
        return err;
    }
    // A mismatch on a parameter that has a default (`Int $ = 5`, `Int = 5`) is
    // not statically rejected by rakudo: it surfaces verbatim at run time
    // (`Type check failed in binding to parameter '<anon>'; ...`) instead of
    // the compile-time "will never work" wrapper.
    if let Some(failing) = err
        .message
        .split_once("parameter '")
        .and_then(|(_, rest)| rest.split_once('\''))
        .map(|(p, _)| p.to_string())
    {
        let bare = failing
            .strip_prefix(['$', '@', '%', '&'])
            .unwrap_or(&failing);
        let failed_has_default = param_defs.iter().any(|pd| {
            pd.default.is_some()
                && !pd.named
                && (pd.name == bare
                    || (failing == "<anon>"
                        && (pd.target == crate::ast::ParamTarget::Anonymous('$') || pd.is_type_only())))
        });
        if failed_has_default {
            return err;
        }
        // So does the default of a parameter the call passes nothing for
        // (`sub f(@a = Nil) {}; f`).
        let positional_args = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .count();
        let default_failed = param_defs
            .iter()
            .filter(|pd| pd.named)
            .chain(param_defs.iter().filter(|pd| !pd.named).skip(positional_args))
            .any(|pd| pd.default.is_some() && pd.name == failing);
        if default_failed {
            return err;
        }
        // Likewise a mismatch on an `is rw` parameter: rakudo defers it to
        // the binder (`Type check failed in binding to parameter ...`).
        let failed_is_rw = param_defs
            .iter()
            .any(|pd| pd.name == bare && pd.traits.iter().any(|t| t == "rw"));
        if failed_is_rw {
            return err;
        }
    }
    // Capture the hint before `err.exception` is (possibly) moved out below,
    // so the later `set_hint` does not clash with that partial move.
    let hint = err.take_hint();
    // Build call profile: func_name(Type1, Type2, ...)
    let arg_types: Vec<String> = crate::runtime::Interpreter::arg_type_names(args);
    let call_profile = format!("{}({})", func_name, arg_types.join(", "));

    // Build signature string: (Type $name, ...)
    let signature = crate::runtime::Interpreter::build_signature_string(param_defs, None, None);

    // Enhance the error message, preserving the original for exception type matching
    // Rakudo's compile-time message is this one line; the binder's own
    // run-time wording is what the call would have died with instead.
    let enhanced_msg = format!(
        "Calling {} will never work with declared signature {}",
        call_profile, signature
    );
    let mut enhanced = RuntimeError::new(enhanced_msg.clone());
    // For binding type-check errors on regular calls, wrap as X::TypeCheck::Argument
    // Only do this when the error has no existing exception and the message is
    // about a type-only parameter (where the parameter name IS the type constraint),
    // or about arity mismatch.
    let is_arity_error = err.message.contains("Too few positionals passed")
        || err.message.contains("Too many positionals passed");
    // Also detect named parameter type mismatches with simple builtin types
    // (e.g. `sub foo(Int $x) {}; foo("hi")` should be X::TypeCheck::Argument),
    // but NOT when type captures are involved (e.g. `sub foo(::T, T $a, T $b)`)
    // and NOT when the constraint is a user-defined type (subset, class, etc.).
    let has_type_captures = param_defs
        .iter()
        .any(|pd| crate::qualified::is_type_capture(&pd.name) || pd.is_bare_type_capture());
    let has_subsignature = param_defs
        .iter()
        .any(|pd| pd.sub_signature.is_some() || pd.outer_sub_signature.is_some());
    let is_binding_param_exception = err.exception.as_ref().is_some_and(|ex| {
        if let ValueView::Instance { class_name, .. } = ex.as_ref().view() {
            class_name.as_str() == "X::TypeCheck::Binding::Parameter"
        } else {
            false
        }
    });
    let named_binding_failure = err
        .message
        .split_once("parameter '")
        .and_then(|(_, rest)| rest.split_once('\''))
        .is_some_and(|(param, _)| {
            let key = param.strip_prefix(['$', '@', '%', '&']).unwrap_or(param);
            args.iter().any(|arg| {
                matches!(
                    arg.view(),
                    ValueView::Pair(pair_key, _) if pair_key == key
                )
            })
        });
    let is_type_only_mismatch = (is_binding_param_exception
        || (err.exception.is_none()
            && err
                .message
                .contains("X::TypeCheck::Binding::Parameter: Type check failed")))
        && !has_type_captures
        // Sigiled parameters such as `@a` and `%h` use container-level
        // constraints (`Positional`/`Associative`), which are still simple
        // enough for a statically visible positional call to receive the
        // compile-time-style wrapper. Runtime where constraints, named
        // colonpairs, and callable-signature checks have already been
        // excluded above or use non-simple expected types.
        // Named colon-pair arguments are bound at run time. Even a simple
        // nominal type such as `Int :$i` must retain its binding exception
        // rather than receive the static-call wrapper.
        && !named_binding_failure
        // Gate on the *failing* parameter's expected type (parsed from the
        // error message), NOT on whether any param happens to be simple. A
        // call like `foo(Sub $c, Str $a); foo(-> {}, "a")` fails on the `Sub`
        // param; the presence of a simple `Str` param must not reclassify it
        // as a compile-time X::TypeCheck::Argument. raku throws a runtime
        // X::TypeCheck::Binding::Parameter when the expected type is one (like
        // Sub/Block) it cannot rule out statically.
        && extract_expected_type(&err.message)
            .as_deref()
            .is_some_and(|expected| {
                // The expected type must be a simple built-in AND must appear
                // as a *declared* constraint on some parameter. A type-capture
                // call (`sub f(::T, T $a); f.assuming(Int)`) reports the
                // resolved `Int` in its message while the declared constraint
                // is still `T`, so it must NOT be reclassified to a
                // compile-time X::TypeCheck::Argument — it stays a runtime
                // X::TypeCheck::Binding::Parameter.
                is_simple_argument_type(expected)
                    && (param_defs
                        .iter()
                        .any(|pd| pd.type_constraint.as_deref() == Some(expected))
                        // The binder supplies these implicit constraints
                        // for ordinary `@`/`%` parameters. A positional
                        // call with a scalar therefore gets the same
                        // compile-time-style diagnostic as an explicit
                        // simple type constraint.
                        || (!has_subsignature
                            && expected == "Positional"
                            && err.message.contains("parameter '@"))
                        || (!has_subsignature
                            && expected == "Associative"
                            && err.message.contains("parameter '%")))
            });
    if !((is_arity_error || is_type_only_mismatch)
        && (err.exception.is_none() || is_binding_param_exception))
    {
        err.set_hint(hint);
        return err;
    }
    if (is_arity_error || is_type_only_mismatch)
        && (err.exception.is_none() || is_binding_param_exception)
    {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(enhanced_msg));
        attrs.insert("objname".to_string(), Value::str(func_name.to_string()));
        attrs.insert("signature".to_string(), Value::str(signature));
        let arg_type_values: Vec<Value> =
            arg_types.iter().map(|t| Value::str(t.clone())).collect();
        attrs.insert("arguments".to_string(), Value::array(arg_type_values));
        enhanced.exception = Some(Box::new(Value::make_instance(
            crate::sym!("X::TypeCheck::Argument"),
            attrs,
        )));
    } else if let Some(ex) = err.exception {
        // Update the exception object's message attribute so $! shows the enhanced message
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = ex.view()
        {
            let mut new_attrs: ValueMap = attributes
                .as_map()
                .iter()
                .map(|(k, v)| (k.resolve(), v.clone()))
                .collect();
            new_attrs.insert("message".to_string(), Value::str(enhanced_msg));
            enhanced.exception = Some(Box::new(Value::make_instance(class_name, new_attrs)));
        } else {
            enhanced.exception = Some(ex);
        }
    }
    enhanced.set_hint(hint);
    enhanced
}

/// Whether `err` refuses a call for its surplus arguments that rakudo leaves to
/// the binder: a default ends its judgement of the signature, and an optional
/// named parameter is room for one argument more
/// (`static_refute_check::only_refutes`).
// Cost: O(p + n), p = parameters, n = arguments.
fn surplus_left_to_the_binder(
    err: &RuntimeError,
    param_defs: &[crate::ast::ParamDef],
    args: &[Value],
) -> bool {
    if !err.message.starts_with("Too many positionals passed") {
        return false;
    }
    if param_defs.iter().any(|param| param.default.is_some()) {
        return true;
    }
    let passed = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .count();
    let (named, positional): (Vec<_>, Vec<_>) = param_defs.iter().partition(|param| param.named);
    passed <= positional.len() + named.len()
}
