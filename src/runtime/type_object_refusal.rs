//! What a method of a built-in class dies with when it is called on the type
//! object: `Pair.key`, `Channel.send(1)`, `Promise.keep` (#24348).
//!
//! mutsu's rows of such a method take the instance only, so the call finds no
//! implementation. The method exists all the same, and rakudo's error says what
//! is wrong with the invocant instead of "No such method".

use super::*;
use crate::builtins::rakudo_candidates::core_method_candidates;

impl Interpreter {
    /// The error of `method` called on the type object `target` when the
    /// built-in class, or the one a user class derives from, declares the
    /// method for its instances; `None` when no built-in class declares it.
    // Cost: O(m * a), m = MRO length of the class, a = ancestry length of a
    // built-in class; then the message's length.
    pub(super) fn type_object_refusal(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let ValueView::Package(class) = target.view() else {
            return None;
        };
        let type_name = crate::value::user_facing_type_name(class.as_str());
        self.type_object_refusal_as(target, &type_name, method, args)
    }

    /// [`Self::type_object_refusal`] with the type called `type_name`.
    // Cost: that of `type_object_refusal`.
    pub(super) fn type_object_refusal_as(
        &mut self,
        target: &Value,
        type_name: &str,
        method: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let ValueView::Package(class) = target.view() else {
            return None;
        };
        // RakuAST models the Declaration role outside the runtime class
        // registry. Both queries need the declaration's scope attribute.
        if args.is_empty()
            && matches!(method, "is-lexical" | "scope")
            && type_name.starts_with("RakuAST::")
            && crate::rakuast::type_object_does(type_name, "RakuAST::Declaration")
        {
            return Some(undefined_numeric::no_attributes(type_name));
        }
        let mut owners = self.types.class_mro(class.as_str()).to_vec();
        if class == crate::sym!("Bool")
            || self.types.registry().enum_types.contains_key(class.as_str())
        {
            owners.push(crate::sym!("Enumeration"));
        }
        // A method every object has is no matter of the invocant's class, and
        // these classes declare no other: `Any.?close` reads no table.
        let every_object = |owner: &str| matches!(owner, "Any" | "Mu" | "Cool");
        if owners.iter().all(|owner| every_object(owner.as_str())) {
            return None;
        }
        let Some(facts) = owners
            .iter()
            .find_map(|owner| builtin_method_sigs::method_facts(owner.as_str(), method))
        else {
            // A method written in NQP (`Match.from`) has no signature to read.
            return owners
                .iter()
                .map(|owner| owner.as_str())
                .take_while(|owner| !every_object(owner))
                .any(|owner| builtin_method_sigs::declares_only_locally(owner, method))
                .then(|| undefined_numeric::no_attributes(type_name));
        };
        if every_object(facts.package) {
            return None;
        }
        let instances_only =
            |signature: &str| signature.split("$::").next().is_some_and(|inv| inv.contains(":D"));
        if let Some(refusal) = arity_refusal(facts.signature, args) {
            return Some(refusal);
        }
        if !facts.only {
            // Rakudo gets past the dispatch only when a candidate takes a type
            // object and this number of arguments.
            let binds = |signature: &&str| {
                !instances_only(signature) && arity_refusal(signature, args).is_none()
            };
            let signatures = builtin_method_sigs::candidate_signatures(facts.package, method)?;
            if !signatures.iter().any(binds) {
                return Some(methods_signature_errors::builtin_type_no_match(
                    type_name, false, method, args,
                ));
            }
        } else if instances_only(facts.signature) && !is_accessor(facts.package, method) {
            let invocant = facts.signature.trim_start_matches('(').split(":D").next()?;
            return Some(RuntimeError::parameter_invalid_concreteness(
                invocant, type_name, method, "self", true, true,
            ));
        }
        Some(undefined_numeric::no_attributes(type_name))
    }
}

/// Rakudo's refusal of a class method of `Promise` (`method in(Promise:U: ...)`)
/// called on a promise; `None` for every other call.
// Cost: O(1).
pub(super) fn promise_class_method_refusal(target: &Value, method: &str) -> Option<RuntimeError> {
    (matches!(target.view(), ValueView::Promise(_))
        && matches!(method, "in" | "at" | "start" | "anyof" | "allof"))
    .then(|| {
        RuntimeError::parameter_invalid_concreteness(
            "Promise", "Promise", method, "self", false, true,
        )
    })
}

impl Interpreter {
    /// The error of `method` called on `target` with `args` that a built-in
    /// ancestor declares and that no signature of it takes: the number of the
    /// arguments, the invocant's definedness, or the arguments' types. `None`
    /// when no ancestor declares the method, and when a candidate would have
    /// taken the call (then a row is missing here, which is no fault of the
    /// caller's).
    // Cost: O(m) hash probes, m = classes in the invocant's MRO, plus
    // O(c * (s + a * t)), c = candidates, s = length of a signature, a =
    // arguments, t = one type check; only on the way to an error.
    pub(super) fn unbound_method_call(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<RuntimeError> {
        let owners = self.classhow_mro_unhidden_names(target);
        let facts = owners
            .iter()
            .find_map(|owner| builtin_method_sigs::method_facts(owner, method))?;
        if let Some(refusal) = arity_refusal(facts.signature, args) {
            return Some(refusal);
        }
        let concrete = types::value_is_defined(target);
        if facts.only {
            let invocant = facts.signature.trim_start_matches('(').split(":D").next()?;
            let wants_instance = facts.signature.split("$::").next()?.contains(":D");
            return (wants_instance && !concrete && !is_accessor(facts.package, method)).then(|| {
                let type_name = methods_signature_errors::builtin_receiver_type_name(target);
                RuntimeError::parameter_invalid_concreteness(
                    invocant, &type_name, method, "self", true, true,
                )
            });
        }
        let signatures = builtin_method_sigs::candidate_signatures(facts.package, method)?;
        let bound = signatures
            .iter()
            .any(|signature| self.core_signature_binds(signature, target, args));
        (!bound).then(|| methods_signature_errors::builtin_method_no_match(target, method, args))
    }

    /// Whether a call on `target` with `args` could bind the core `signature`;
    /// a parameter whose type cannot be checked here takes everything.
    // Cost: O(s + a * t), s = length of the signature (it is parsed), a =
    // arguments, t = one type check.
    fn core_signature_binds(&mut self, signature: &str, target: &Value, args: &[Value]) -> bool {
        if arity_refusal(signature, args).is_some() {
            return false;
        }
        let Some((params, _)) = builtin_method_sigs::signature_params(signature) else {
            return true;
        };
        let (invocants, params): (Vec<_>, Vec<_>) =
            params.into_iter().partition(|param| param.is_invocant);
        let positional = params.iter().filter(|param| !param.named && !param.slurpy);
        let given = args.iter().filter(|arg| !arg.is_string_pair_value());
        std::iter::once(target)
            .chain(given)
            .zip(invocants.iter().chain(positional))
            .all(|(value, param)| self.core_param_takes(param, value))
    }

    // Cost: O(n) for the type's name, plus one type check.
    fn core_param_takes(&mut self, param: &crate::ast::ParamDef, value: &Value) -> bool {
        if param.name.starts_with('&') && !self.type_matches_value("Callable", value) {
            return false;
        }
        let Some(constraint) = param.type_constraint.as_deref() else {
            return true;
        };
        let (name, defined) = match constraint.rsplit_once(':') {
            Some((name, "D")) => (name, Some(true)),
            Some((name, "U")) => (name, Some(false)),
            _ => (constraint, None),
        };
        if defined.is_some_and(|wanted| wanted != types::value_is_defined(value)) {
            return false;
        }
        // A coercion takes what its method makes of the value.
        name.contains('(') || self.type_matches_value(name, value)
    }
}

/// The error of a call of `method` on the core type `type_name` whose `args`
/// are too many or too few for the method, or for the proto of a multi: they
/// are counted before anything is said of the invocant.
// Cost: O(a) hash probes, a = the ancestry length of `type_name`; then that of
// `arity_refusal`.
pub(crate) fn core_arity_refusal(
    type_name: &str,
    method: &str,
    args: &[Value],
) -> Option<RuntimeError> {
    let facts = builtin_method_sigs::inherited_method_facts(type_name, method)?;
    arity_refusal(facts.signature, args)
}

/// The error of `method` on the type object `List`, `Array` or a buffer type,
/// whose own method reads the elements although `Any`'s takes a type object.
// Cost: O(1), then the message's length.
pub(crate) fn undefined_list_refusal(type_name: &str, method: Symbol) -> Option<RuntimeError> {
    if crate::value::buf_class_names::is_buf_or_blob_class(type_name) {
        let shown = if type_name.starts_with("utf") {
            type_name.to_string()
        } else {
            crate::runtime::utils::normalize_buf_type_name(type_name)
        };
        return crate::sym_in!(method, "join" | "reverse").then(|| {
            RuntimeError::parameter_invalid_concreteness(
                &shown,
                &shown,
                method.as_str(),
                "self",
                true,
                true,
            )
        });
    }
    if !matches!(type_name, "List" | "Array") {
        return None;
    }
    if crate::sym_in!(method, "permutations" | "combinations") {
        return Some(undefined_numeric::no_attributes(type_name));
    }
    crate::sym_in!(method, "join" | "eager" | "rotate").then(|| {
        RuntimeError::parameter_invalid_concreteness(
            "List",
            type_name,
            method.as_str(),
            "self",
            true,
            true,
        )
    })
}

/// [`undefined_list_refusal`] of a call on `target`, for a handler that also
/// answers `Any`'s type objects.
// Cost: O(1) for a defined value; else that of `undefined_list_refusal`.
pub(crate) fn undefined_list_call(target: &Value, method: Symbol) -> Option<RuntimeError> {
    let ValueView::Package(name) = target.view() else {
        return None;
    };
    undefined_list_refusal(name.as_str(), method)
}

/// The error of a call that passes `args` to a method with `signature` when
/// their number does not fit: it comes before the check of the invocant.
// Cost: O(s + a), s = length of the signature (it is parsed), a = arguments.
pub(super) fn arity_refusal(signature: &str, args: &[Value]) -> Option<RuntimeError> {
    use super::types::arity_message::{too_few_positionals, too_many_positionals};
    let (params, _) = builtin_method_sigs::signature_params(signature)?;
    let params: Vec<&crate::ast::ParamDef> = params.iter().filter(|p| !p.is_invocant).collect();
    let (most, required) = multi_rank::positional_arity(&params);
    let given = args.iter().filter(|arg| !arg.is_string_pair_value()).count();
    // The wording counts the invocant.
    let most = (!multi_rank::has_slurpy_positional(&params)).then_some(most + 1);
    if given < required {
        return Some(RuntimeError::new(too_few_positionals(required + 1, most, given + 1)));
    }
    most.filter(|most| given + 1 > *most)
        .map(|most| RuntimeError::new(too_many_positionals(required + 1, most, given + 1)))
}

/// The error of a method that `Any` declares only to refuse it (`BIND-POS`,
/// `BIND-KEY`) or to ask the value's list (`combinations`, `permutations`),
/// for a call on the defined value `target` that no row of its type answered.
// Cost: O(a), a = arguments, plus the message's length.
pub(super) fn any_method_refusal(
    target: &Value,
    method: &str,
    args: &[Value],
) -> Option<RuntimeError> {
    if target.is_nil() || target.is_package_value() {
        return None;
    }
    let given = args.iter().filter(|arg| !arg.is_string_pair_value()).count();
    let bind_error = |message: String| {
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message));
        RuntimeError::typed("X::Bind", attrs)
    };
    match method {
        "BIND-POS" => Some(bind_error(
            "Cannot use bind operator with this left-hand side".to_string(),
        )),
        "BIND-KEY" if given == 2 => Some(bind_error(format!(
            "Cannot bind to {}",
            match target.view() {
                ValueView::Array(..) => crate::runtime::utils::value_type_name(target).to_string(),
                _ => crate::value::what_type_name(target),
            }
        ))),
        "combinations" | "permutations" if given > usize::from(method == "combinations") => {
            let list = Value::array(Vec::new());
            Some(methods_signature_errors::builtin_method_no_match(&list, method, args))
        }
        _ => None,
    }
}

/// Whether `method` is the accessor of a public attribute of `package`: it has
/// no line of its own in the setting's sources.
// Cost: O(1).
fn is_accessor(package: &str, method: &str) -> bool {
    // An accessor rakudo generates belongs to `Attribute`.
    if package == "Attribute" {
        return true;
    }
    core_method_candidates(package, method)
        .first()
        .is_some_and(|candidate| !candidate.file.starts_with("SETTING::"))
}
