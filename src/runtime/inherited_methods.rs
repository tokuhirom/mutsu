//! The methods of `Cool`, `Any` and `Mu` that no row answers for the receiver
//! at hand, asked last of all (#24368): what every object has (`is-generic`,
//! `serial`, `print-nl`, `bless`), and `Cool`'s numeric and text methods on an
//! object that is a `Cool` (`StrDistance`, `Slip`, `Stash`, `IO::Path`).

use super::*;

impl Interpreter {
    /// The answer of an inherited `method` on the defined value `target`, or
    /// `None` when none of its built-in ancestors declares it here.
    // Cost: O(m) to decline, m = classes in the invocant's MRO; else the
    // method's own cost.
    pub(super) fn inherited_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // No mutsu type has a type variable left to instantiate here.
        if method == "is-generic" && args.is_empty() {
            return Some(Ok(Value::FALSE));
        }
        if !crate::runtime::types::value_is_defined(target) {
            // `Cool.Version` is `Version.new(self.Str)`.
            if method != "Version" || !args.is_empty() {
                return None;
            }
            let ValueView::Package(name) = target.view() else {
                return None;
            };
            let owners = self.classhow_mro_unhidden_names(target);
            if !owners.iter().any(|owner| owner == "Cool") {
                return None;
            }
            if owners.iter().any(|owner| owner == "Str") {
                return Some(Err(RuntimeError::parameter_invalid_concreteness(
                    "Str",
                    &crate::value::user_facing_type_name(name.as_str()),
                    method,
                    "self",
                    true,
                    true,
                )));
            }
            return Some(
                self.warn_type_object_string_context(&name.resolve(), false)
                    .map(|_| Value::version(Vec::new(), false, false)),
            );
        }
        // Constructors ask nothing of the invocant but its type.
        let constructs = match target.view() {
            ValueView::Capture { .. } => method == "new",
            ValueView::Seq(_) => method == "from-loop",
            ValueView::Instance { class_name, .. } => matches!(
                (class_name.as_str(), method),
                ("Instant", "from-posix") | ("X::AdHoc", "from-slurpy")
            ),
            _ => false,
        };
        if constructs {
            let type_name = crate::value::what_type_name(target);
            let type_object = Value::package(crate::symbol::Symbol::intern(&type_name));
            return Some(self.call_method_with_values(type_object, method, args.to_vec()));
        }
        if args.is_empty() {
            match (method, target.view()) {
                ("serial", _) => return Some(Ok(target.clone())),
                ("is-whitespace", ValueView::Str(text)) => {
                    return Some(Ok(Value::truth(text.chars().all(char::is_whitespace))));
                }
                ("print-nl", _) => {
                    let newline = Value::str("\n".to_string());
                    return Some(self.call_function("print", vec![newline]));
                }
                _ => {}
            }
        }
        let owners = self.classhow_mro_unhidden_names(target);
        if method == "Order" && args.is_empty() && owners.iter().any(|owner| owner == "Cool") {
            return Some(
                self.call_method_with_values(target.clone(), "Int", Vec::new())
                    .and_then(|int| match int.view() {
                        // `Inf.Int` is a Failure, which is the answer.
                        _ if crate::value::failure_class::is_failure_value(&int) => Ok(int),
                        ValueView::BigInt(big) => {
                            Err(RuntimeError::cannot_unbox_bigint(big.bits()))
                        }
                        _ => Ok(make_order(crate::runtime::to_int(&int).cmp(&0))),
                    }),
            );
        }
        if method == "path" && args.is_empty() && owners.iter().any(|owner| owner == "Cool") {
            self.check_deprecation_for_method("path", "Cool", "IO");
            return Some(
                self.call_method_with_values(target.clone(), "Str", Vec::new())
                    .and_then(|text| match text.to_string_value() {
                        path if path.is_empty() => Err(super::io_env::empty_path_error()),
                        path => Ok(self.make_io_path_instance(&path)),
                    }),
            );
        }
        if owners.iter().any(|owner| owner == "Cool")
            && let Some(answer) = self.cool_object_method(target, method, args)
        {
            return Some(answer);
        }
        // An only method called with another number of arguments than it takes
        // (`5.can`).
        let enumeration = ["Enumeration".to_string()];
        let roles = if matches!(target.view(), ValueView::Enum { .. }) {
            &enumeration[..]
        } else {
            &[]
        };
        let facts = owners
            .iter()
            .chain(roles)
            .find_map(|owner| builtin_method_sigs::method_facts(owner, method))
            .or_else(|| {
                // The classes of an allomorph's string part are not listed above.
                let class = crate::value::what_type_name(target);
                builtin_method_sigs::inherited_method_facts(&class, method)
            })?;
        if !facts.only {
            // `Mu.Int` takes a type object only, so `$promise.Int` finds no
            // candidate.
            return (facts.package == "Mu" && matches!(method, "Int" | "Numeric" | "Real"))
                .then(|| Err(methods_signature_errors::builtin_method_no_match(target, method, args)));
        }
        type_object_refusal::arity_refusal(facts.signature, args).map(Err)
    }

    /// A method of `Cool` on an object without a row for it: `self.Numeric`
    /// or `self.Str`, asked the same.
    // Cost: the coercion's and the method's.
    fn cool_object_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Slip(_)
        ) {
            return None;
        }
        if method == "Version" && args.is_empty() {
            let text = self.call_method_with_values(target.clone(), "Str", Vec::new());
            return Some(text.map(|text| {
                crate::builtins::method_table::scalars::version::version_of(&text)
            }));
        }
        let is_numeric_method = matches!(
            method,
            "Int" | "UInt" | "Num" | "Rat" | "FatRat" | "Complex" | "Real" | "Numeric" | "chr"
                | "roots" | "unpolar"
        ) || undefined_numeric::is_numeric_family(method);
        if !is_numeric_method {
            return None;
        }
        let type_name = crate::value::what_type_name(target);
        if let Some(err) = type_object_refusal::core_arity_refusal(&type_name, method, args) {
            return Some(Err(err));
        }
        let number = match target.view() {
            ValueView::Slip(items) => Value::int(items.len() as i64),
            _ if method == "Numeric" => return None,
            _ => match self.call_method_with_values(target.clone(), "Numeric", Vec::new()) {
                Ok(number) if number.is_numeric() => number,
                // A conversion hands on the Failure of `"a".IO.Numeric`, any
                // other method dies with it.
                Ok(failure) if crate::value::failure_class::is_failure_value(&failure) => {
                    let converts = matches!(
                        method,
                        "Int" | "UInt" | "Num" | "Rat" | "FatRat" | "Complex" | "Real"
                    );
                    return Some(if converts {
                        Ok(failure)
                    } else {
                        Self::unhandled_failure_error(&failure).map(|()| Value::NIL)
                    });
                }
                Ok(_) => return None,
                Err(err) => return Some(Err(err)),
            },
        };
        Some(self.call_method_with_values(number, method, args.to_vec()))
    }
}
