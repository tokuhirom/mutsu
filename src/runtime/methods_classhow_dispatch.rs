use super::*;

/// The "no such method" answer of `Metamodel::MethodContainer`'s `.^lookup`
/// and `.^find_method`: Rakudo hands back the **`Mu` type object**, not `Nil`.
/// `Int.^lookup("does-not-exist")` gists as `(Mu)` and `.defined` is `False`,
/// so a caller's `//` / boolean test behaves the same either way -- but
/// `.^name`, `.raku` and an `=== Mu` identity check do not, which is what the
/// `Metamodel/MethodContainer.rakudoc` example asserts.
pub(super) fn mop_absent_method() -> Value {
    Value::package(crate::sym!("Mu"))
}

/// `.^add_method`/`.^add_multi_method`'s callable argument used to always be
/// a plain `Sub` (`X.^lookup('other')`'s old return shape). ADR-0019 Phase F
/// box F1 made `.^lookup`/`.^find_method` return a Method/Submethod
/// `Instance` instead (`todo/tickets/classhow-lookup-returns-sub-not-method-
/// instance.md`), so unwrap the `__mutsu_method_callable` attribute back to
/// that same `Sub` before the rest of this file's `ValueView::Sub` match --
/// any other value (a real closure literal, etc.) passes through unchanged.
pub(super) fn unwrap_method_instance_callable(value: &Value) -> Value {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex") => {
            let am = attributes.as_map();
            // A non-dispatcher candidate carries its callable directly. A
            // multi dispatcher has none of its own -- fall back to its first
            // candidate's callable as the carrier body, mirroring the old
            // Sub-shaped dispatcher (itself built from the first candidate
            // found); the lookup-tag rewrite below still marks the RESULT as
            // the dispatcher (no candidate_idx), not that specific candidate.
            let base_callable = am.get("__mutsu_method_callable").cloned().or_else(|| {
                am.get("candidates").and_then(|c| match c.view() {
                    ValueView::Array(items, _) => items.first().cloned(),
                    _ => None,
                })
            });
            let Some(base_callable) = base_callable else {
                return value.clone();
            };
            let callable = unwrap_method_instance_callable(&base_callable);
            // Port the Instance's `__mutsu_lookup_*` attributes back onto the
            // unwrapped Sub's `env` -- this function's callers (below) still
            // read them from `SubData::env` (predating ADR-0019 Phase F box
            // F1's move of that carrier data to Instance attributes) to
            // detect a multi-family alias (`^add_method(name,
            // X.^lookup('other'))` cloning the whole candidate family, not
            // just one carrier candidate). Cleared first, not merely
            // overwritten, since a dispatcher's own attrs carry no
            // `__mutsu_lookup_candidate_idx` but its fallback candidate's
            // unwrapped env still has one from its own unwrap above.
            if let ValueView::Sub(data) = callable.view() {
                let mut new_data: crate::value::SubData = (**data).clone();
                for key in [
                    "__mutsu_lookup_class",
                    "__mutsu_lookup_method",
                    "__mutsu_lookup_candidate_idx",
                ] {
                    new_data.env.remove(key);
                    if let Some(v) = am.get(key) {
                        new_data.env.insert(key.to_string(), v.clone());
                    }
                }
                return Value::sub_value(crate::gc::Gc::new(new_data));
            }
            callable
        }
        _ => value.clone(),
    }
}

/// `Metamodel::Naming.shortname`: the type name with every `Foo::` package
/// qualifier dropped, including inside `[...]` type args -- `Foo::Bar` ->
/// `Bar`, `R[M2::N]` -> `R[N]`. Non-identifier suffixes (`<anon|1>`,
/// `Int:D`, `+{Role}`) pass through unchanged.
pub(super) fn shorten_type_name(name: &str) -> String {
    let is_ident = |c: char| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'';
    let chars: Vec<char> = name.chars().collect();
    let mut out = String::new();
    let mut i = 0;
    while i < chars.len() {
        if chars[i] == ':' && i + 2 < chars.len() && chars[i + 1] == ':' && is_ident(chars[i + 2]) {
            // Drop the qualifier segment just emitted along with the `::`.
            while out.chars().next_back().is_some_and(is_ident) {
                out.pop();
            }
            i += 2;
            continue;
        }
        out.push(chars[i]);
        i += 1;
    }
    out
}

/// The element type `.^array_type` reports for the type named `type_name`.
///
/// A parameterised container names its element type outright
/// (`Buf[uint64]` -> `uint64`, `array[num32]` -> `num32`,
/// `CArray[int32]` -> `int32`). An unparameterised byte-buffer type carries its
/// element width in its own name (`utf16` -> `uint16`), and a bare `Buf`/`Blob`
/// is `uint8`. Anything else is `Mu`, which is what Rakudo's `ClassHOW` answers
/// for a type that is not an array (`Str.^array_type` is `Mu`).
pub(super) fn array_element_type_name(type_name: &str) -> &str {
    if let Some(inner) = type_name
        .split_once('[')
        .and_then(|(_, rest)| rest.strip_suffix(']'))
    {
        return inner;
    }
    match type_name {
        "Buf" | "Blob" | "buf8" | "blob8" | "utf8" | "utf8-c8" => "uint8",
        "buf16" | "blob16" | "utf16" => "uint16",
        "buf32" | "blob32" | "utf32" => "uint32",
        "buf64" | "blob64" => "uint64",
        _ => "Mu",
    }
}

impl Interpreter {


    /// `Type.^meta(args)` where `Type.HOW` is one of the builtin metaclasses
    /// and nobody can have put a method of their own in front of its
    /// metamethod: answer through `dispatch_classhow_method` directly instead
    /// of re-entering the general method-call chain on the HOW instance
    /// (~28k instructions per `.^find_method`, ~4k here). `how_args` is the
    /// argument list `Type.HOW.meta(...)` receives, type object first.
    /// `None` leaves the call to the general path.
    // Cost: O(1) to decide; `dispatch_classhow_method`'s own cost.
    pub(crate) fn try_builtin_how_meta_lane(
        &mut self,
        how: &Value,
        meta_method: &str,
        how_args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::runtime::methods_native_bypass::is_classhow_method(meta_method)
            || self.types.has_any_wrap_chains()
            || self.types.find_method_for(how)
        {
            return None;
        }
        // A role mixed into the metaobject (`$*PACKAGE.HOW does R`, as
        // AttrX::Mooish does for every class it touches) is consulted before
        // the metaobject's own methods: answer only when no mixed-in role
        // provides the metamethod, as a method, a public attribute or a
        // mixed-in value, and then from the metaobject the roles wrap.
        let inner = match how.view() {
            ValueView::Mixin(inner, mixins) => {
                if mixins.get(meta_method).is_some() || self.types.mixin_role_has_method(how, meta_method)
                {
                    return None;
                }
                Value::clone(inner)
            }
            _ => how.clone(),
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = inner.view()
        else {
            return None;
        };
        // A builtin metaclass, or a user subclass of one
        // (`class CustomClassHOW is Metamodel::ClassHOW {}`) that declares no
        // method of this name anywhere on its MRO: either way the answer is
        // the builtin metamethod's.
        let builtin_how = Self::is_metamodel_how(&class_name)
            || self.is_metamodel_how_class(class_name.as_str());
        if !builtin_how || self.has_user_method(class_name.as_str(), meta_method) {
            return None;
        }
        let how_args = self.how_dispatch_args(&attributes, meta_method, how_args);
        Some(self.dispatch_classhow_method(meta_method, how_args))
    }

    /// Answer a direct call of `new_type` on a standalone HOW instance.
    // Cost: O(a), a = arguments, plus the existing HOW constructor.
    pub(crate) fn try_direct_how_new_type(
        &mut self,
        how: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = how.view() else {
            return None;
        };
        if !crate::runtime::accessors_state::is_metamodel_class_name(class_name.as_str())
            || Self::how_target_from_value(how).is_some()
            || self.types.has_any_wrap_chains()
            || self.types.find_method_on(class_name)
            || self.has_user_method_of(class_name, crate::sym!("new_type"))
            || args.iter().any(|arg| {
                arg.is_junction_value()
                    || (arg.is_string_pair_value()
                        && matches!(arg.view(), ValueView::Pair(_, v) if v.is_junction_value()))
            })
        {
            return None;
        }
        Some(self.metamodel_new_type(class_name.as_str(), args))
    }

    pub(super) fn dispatch_classhow_method(
        &mut self,
        method: &str,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A routine is asked with the roles mixed into it, whichever value of
        // it is at hand.
        if let Some(current) = args.first().and_then(|value| self.composed_routine_view(value)) {
            args[0] = current;
        }
        if let Some(answer) = self.plain_metaobject_answer(method, &args) {
            return answer;
        }
        // `Metamodel::DefiniteHOW`'s own two metamethods (ADR-0069).
        if let Some(result) = self.dispatch_definitehow_method(method, &args) {
            return result;
        }
        // `Metamodel::EnumHOW`'s own metamethods, rows of their owner (§9.140).
        if let Some(result) = crate::builtins::method_table::invoke_owner_raw(
            self,
            crate::builtins::method_table::ENUM_HOW_OWNERS,
            method,
            &args,
        ) {
            return result;
        }
        // The metamethods are rows of the `Metamodel::*HOW` owners (ADR-11276
        // slice 3G); the args carry the type object first, then the call's own.
        if let Some(result) = crate::builtins::method_table::invoke_owner_raw(
            self,
            crate::builtins::method_table::MOP_OWNERS,
            method,
            &args,
        ) {
            return result;
        }
        let how = match args.first() {
            Some(invocant) => self.call_method_with_values(invocant.clone(), "HOW", Vec::new())?,
            None => Value::NIL,
        };
        Err(crate::runtime::did_you_mean::method_not_found(
            method,
            &how_class_name(&how),
        ))
    }

    /// Whether `name` is a `package` or a `module` and no type.
    // Cost: O(1) hash probes.
    pub(super) fn is_plain_package(&self, name: &str) -> bool {
        let registry = self.types.registry();
        matches!(
            registry.package_kinds.get(name),
            Some(crate::ast::PackageKind::Package | crate::ast::PackageKind::Module)
        ) && !registry.classes.contains_key(name)
            && !registry.roles.contains_key(name)
            && !registry.enum_types.contains_key(name)
    }

    /// What the metaobject of a `package`, a `module` or a `subset` says to a
    /// metamethod it does not have or answers in its own way, while the shared
    /// rows would answer it as for a class.
    // Cost: O(1) hash probes; a refusal adds the `.HOW` call.
    fn plain_metaobject_answer(
        &mut self,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let invocant = args.first()?;
        if self.how_has_no_such(method, invocant) {
            let how = match self.call_method_with_values(invocant.clone(), "HOW", Vec::new()) {
                Ok(how) => how,
                Err(err) => return Some(Err(err)),
            };
            // A type made by `Metamodel::EnumHOW.new_type` is registered as a
            // class.
            let how = how_class_name(&how);
            if how != "Metamodel::EnumHOW" {
                return Some(Err(crate::runtime::did_you_mean::method_not_found(
                    method, &how,
                )));
            }
        }
        let ValueView::Package(name) = invocant.view() else {
            return None;
        };
        let name = name.as_str();
        let (absent, is_subset, is_package) = {
            let registry = self.types.registry();
            let kind = registry.package_kinds.get(name);
            let is_package = matches!(kind, Some(crate::ast::PackageKind::Package));
            let is_module = matches!(kind, Some(crate::ast::PackageKind::Module));
            let is_subset = registry.subsets.contains_key(name);
            // A class once called like the module (`set_name`) leaves an entry
            // behind; `.HOW` asks for the package first, too.
            if !(is_package || is_module || is_subset)
                || (is_subset && registry.classes.contains_key(name))
                || registry.roles.contains_key(name)
                || registry.enum_types.contains_key(name)
            {
                return None;
            }
            let absent = match method {
                "ver" | "auth" | "api" => is_package,
                "mro" | "language-revision" => !is_subset,
                "is_composed" | "compose" => is_subset,
                _ => ONLY_ON_CLASS_LIKE_HOWS.contains(&method),
            };
            (absent, is_subset, is_package)
        };
        if !absent {
            return match (method, args) {
                // Rakudo's metaobjects of these have no method table to ask:
                // the question fails on its arguments.
                ("can" | "does", [_, _]) => Some(Err(RuntimeError::new(
                    super::types::arity_message::too_many_positionals(2, 2, 3),
                ))),
                ("compose", [_]) => Some(Ok(Value::int(1))),
                // Only `Mu.isa` is left to ask, which takes one argument less.
                ("isa", [_, _]) if !is_subset => {
                    let how = if is_package { "PackageHOW" } else { "ModuleHOW" };
                    let call = super::dispatch_proto_call::multi_call_profile("isa", args);
                    let call = call.trim_start_matches("isa(");
                    Some(Err(super::methods_signature_errors::make_no_match_error_with_message(format!(
                        "Cannot resolve caller isa(Metamodel::{how}:D: {call}; none of these signatures matches:\n    \
                         (Mu \\SELF:: Mu $type, *%_ --> Bool)\n    \
                         (Mu \\SELF:: Str:D $name, *%_ --> Bool)"
                    ))))
                }
                ("isa", [_, other]) if is_subset => {
                    let own = matches!(other.view(), ValueView::Package(other) if other.as_str() == name);
                    let base = self.types.registry().subsets.get(name).map(|def| def.base.clone())?;
                    let base = Value::package(Symbol::intern(&base));
                    Some(if own {
                        Ok(Value::TRUE)
                    } else {
                        self.call_method_with_values(base, "isa", vec![other.clone()])
                    })
                }
                _ => None,
            };
        }
        let how = match self.call_method_with_values(invocant.clone(), "HOW", Vec::new()) {
            Ok(how) => how,
            Err(err) => return Some(Err(err)),
        };
        Some(Err(crate::runtime::did_you_mean::method_not_found(
            method,
            &how_class_name(&how),
        )))
    }
}

impl Interpreter {
    /// Whether the metaobject of the type object `invocant` lacks `method`:
    /// `mro` for a role, `enum_value_list` for a class or a role, and
    /// `parameterize` for a class of the program below `Any`.
    // Cost: O(1) for any other method, else O(m), m = the class's MRO.
    fn how_has_no_such(&mut self, method: &str, invocant: &Value) -> bool {
        if !matches!(method, "mro" | "enum_value_list" | "parameterize") {
            return false;
        }
        let ValueView::Package(name) = invocant.view() else {
            return false;
        };
        let name = name.as_str();
        let (role, class) = {
            let registry = self.types.registry();
            if registry.enum_types.contains_key(name) || registry.subsets.contains_key(name) {
                return false;
            }
            (
                registry.roles.contains_key(name),
                registry.classes.contains_key(name),
            )
        };
        match method {
            "mro" => role && !self.types.user_declared_classes.contains(name),
            "enum_value_list" => role || class,
            _ => {
                class
                    && !role
                    && self.types.class_mro(name).iter().all(|ancestor| {
                        matches!(ancestor.as_str(), "Any" | "Mu")
                            || self.types.user_declared_classes.contains(ancestor.as_str())
                    })
                    && !self.has_user_method(name, "^parameterize")
            }
        }
    }
}

/// The metamethods a class, a role or an enum answers and a package, a module
/// or a subset has not.
const ONLY_ON_CLASS_LIKE_HOWS: &[&str] = &[
    "methods",
    "attributes",
    "parents",
    "roles",
    "lookup",
    "method_table",
    "private_method_table",
    "submethod_table",
    "attribute_table",
    "has_attribute",
    "private_methods",
    "mro_unhidden",
    "role_typecheck_list",
    "curried_role",
    "enum_value_list",
    "hides",
    "hidden",
    "rw",
    "add_method",
    "add_attribute",
    "add_parent",
    "add_role",
];

/// The class of the metaobject `how`, without the roles mixed into it.
// Cost: O(1).
fn how_class_name(how: &Value) -> String {
    match how.view() {
        ValueView::Mixin(inner, _) => how_class_name(inner),
        _ => crate::runtime::utils::got_type_name(how).to_string(),
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `value` is a genuine role reference: a role's own type object
    /// (`ValueView::Package` whose name is a role, not a class — including a
    /// role that happens to ALSO have been punned to a class of the same
    /// name, since a bareword role mention always stays `Package`, never the
    /// `Mixin` `Interpreter::punned_role_type_object` builds), a
    /// parameterised role (`ValueView::ParametricRole`), or one of
    /// `.^candidates`' own per-candidate `Instance` objects.
    ///
    /// `.^candidates` (and any other role-group-only MOP method) is only
    /// defined on `ParametricRoleGroupHOW`/`ParametricRoleHOW`/`CurriedRoleHOW`,
    /// never on `ClassHOW` — so a punned role's class (a `Mixin`) or an
    /// ordinary class (a `Package` whose name is not a role) must NOT match,
    /// and instead fall through to the `X::Method::NotFound` default at the
    /// bottom of `dispatch_classhow_method`, matching Rakudo
    /// (`R.^pun.^candidates` throws; `R.^candidates` answers `((R))`).
    pub(crate) fn is_role_reference_value(&self, value: &Value) -> bool {
        match value.view() {
            ValueView::Package(name) => self.is_role_type_name(name.as_str()),
            ValueView::ParametricRole { .. } => true,
            ValueView::Instance { attributes, .. } => {
                attributes.as_map().contains_key(crate::sym!("__mutsu_role_base_name"))
            }
            _ => false,
        }
    }

    /// Resolve a nominalizable type name to its nominal base type
    /// (`^nominalize`): strip `:D`/`:U`/`:_` definiteness, unwrap a coercion
    /// type (`Int(Rat)` -> `Int`), and walk a subset chain to the first
    /// non-subset base. Plain nominal types return themselves.
    pub(crate) fn nominalize_type_name(&self, name: &str) -> String {
        let mut current = name.to_string();
        loop {
            let stripped = current
                .strip_suffix(":D")
                .or_else(|| current.strip_suffix(":U"))
                .or_else(|| current.strip_suffix(":_"));
            if let Some(s) = stripped {
                current = s.to_string();
                continue;
            }
            if crate::runtime::types::is_coercion_constraint(&current)
                && let Some((target, _)) = crate::runtime::types::parse_coercion_type(&current)
            {
                current = target.to_string();
                continue;
            }
            if let Some(subset) = self.registry().subsets.get(&current) {
                let base = subset.base.clone();
                if !base.is_empty() && base != current {
                    current = base;
                    continue;
                }
            }
            if let Some(base) = crate::value::signature::builtin_subset_base(&current) {
                current = base.to_string();
                continue;
            }
            return current;
        }
    }
}
