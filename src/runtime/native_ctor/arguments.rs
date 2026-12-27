//! What the `new` of a built-in type takes: the arity and type checks that
//! rakudo's signature binder makes before the constructor's body runs. The
//! constructors themselves then only see arguments they can use (#23740).

use crate::runtime::methods_object_dispatch_new::constructor_positional_error;
use crate::runtime::methods_signature_errors::builtin_method_no_match;
use crate::runtime::refused_argument::has_no_text;
use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
use crate::runtime::*;

impl Interpreter {
    /// The error `class.new(|args)` dies with before the native constructor
    /// runs, or `None` when the arguments fit.
    // Cost: O(a), a = arguments.
    pub(in crate::runtime) fn native_ctor_refusal(
        &mut self,
        class: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let positional = || args.iter().filter(|a| !a.is_string_pair_value());
        let given = |name: &str| {
            args.iter()
                .any(|a| matches!(a.view(), ValueView::Pair(k, _) if k == name))
        };
        let got = positional().count();
        // A type that reads its arguments throws a `Failure` among them; a
        // container keeps it.
        if matches!(
            class,
            "Num" | "Duration" | "Date" | "DateTime" | "IO::Path" | "Version"
        ) && let Some(err) =
            positional().find_map(|a| Self::unhandled_failure_error(&a.deref_container()).err())
        {
            return Some(err);
        }
        match class {
            // `Mu.new`, or one more candidate that takes a single value.
            "Str" | "Capture" | "Channel" | "Supplier" | "Supplier::Preserving"
            | "Whatever" | "HyperWhatever"
                if got > 0 =>
            {
                Some(constructor_positional_error(class))
            }
            "Duration" if got == 1 => positional()
                .map(|seconds| seconds.deref_container())
                .find(has_no_text)
                .map(|seconds| builtin_method_no_match(&seconds, "Numeric", &[])),
            "Num" | "Version" | "Duration" if got > 1 => Some(constructor_positional_error(class)),
            // The invocant counts as a positional.
            "Lock" | "Promise" | "Proxy" if got > 0 => {
                Some(RuntimeError::new(too_many_positionals(1, 1, got + 1)))
            }
            "Proxy" => ["FETCH", "STORE"]
                .into_iter()
                .find(|name| !given(name))
                .map(|name| {
                    RuntimeError::new(format!("Required named parameter '{name}' not passed"))
                }),
            "Rat" | "FatRat" if got > 2 => {
                Some(RuntimeError::new(too_many_positionals(1, 3, got + 1)))
            }
            "Rat" | "FatRat" => self.first_misfit(positional(), &[("nu", "Int"), ("de", "Int")]),
            "IntStr" | "NumStr" | "RatStr" | "ComplexStr" => {
                if got != 2 {
                    let message = if got < 2 {
                        too_few_positionals(3, Some(3), got + 1)
                    } else {
                        too_many_positionals(3, 3, got + 1)
                    };
                    return Some(RuntimeError::new(message));
                }
                let number = match class {
                    "IntStr" => ("$i", "Int"),
                    "NumStr" => ("$n", "Num"),
                    "RatStr" => ("$r", "Rat"),
                    _ => ("$c", "Complex"),
                };
                self.first_misfit(positional(), &[number, ("$s", "Str")])
            }
            "Complex" => {
                let fits = got == 0
                    || (got == 2
                        && positional().all(|v| {
                            !v.is_package_value()
                                && !v.is_nil()
                                && self.type_matches_value("Real", &v.deref_container())
                        }));
                (!fits).then(|| {
                    builtin_method_no_match(&Value::package(crate::sym!("Complex")), "new", args)
                })
            }
            _ => None,
        }
    }

    /// The binding error of the first of `values` that is not a defined value
    /// of its parameter's type; `params` holds a name and a type for each.
    // Cost: O(p) type checks, p = parameters.
    fn first_misfit<'v>(
        &mut self,
        values: impl Iterator<Item = &'v Value>,
        params: &[(&str, &str)],
    ) -> Option<RuntimeError> {
        for (value, &(name, ty)) in values.zip(params) {
            let value = value.deref_container();
            if !self.type_matches_value(ty, &value) {
                return Some(self.typecheck_binding_parameter_failure(name, ty, &value));
            }
            if value.is_package_value() || value.is_nil() {
                return Some(RuntimeError::parameter_invalid_concreteness(
                    ty,
                    &crate::value::types::what_type_name(&value),
                    "new",
                    name,
                    true,
                    false,
                ));
            }
        }
        None
    }
}

/// `X::Cannot::New`, for a type that has no `new` of its own to offer.
// Cost: O(n), n = length of the name.
pub(in crate::runtime) fn cannot_new(class: crate::symbol::Symbol) -> RuntimeError {
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert("class".to_string(), Value::package(class));
    attrs.insert(
        "message".to_string(),
        Value::str(format!("Cannot make a {class} object using .new")),
    );
    RuntimeError::typed("X::Cannot::New", attrs)
}
