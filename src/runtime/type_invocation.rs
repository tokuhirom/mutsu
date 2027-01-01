//! Calling a type object with arguments: the coercion protocol `Foo($x)`
//! (#23323). `Foo.COERCE($x)`, else `Foo.new($x)`, else `$x.Foo`; the answer
//! has to be of the type.

use super::*;

/// The coercion type `name(source)`, for the type object `source`; `None` when
/// it is no type object.
// Cost: O(n), n = length of the type's name.
pub(super) fn coercion_type_literal(name: &str, source: &Value) -> Option<Value> {
    let source = match source.view() {
        ValueView::Package(sym) => sym.resolve(),
        ValueView::ParametricRole {
            base_name,
            type_args,
        } => {
            let type_args: Vec<String> = type_args
                .iter()
                .map(|arg| match arg.view() {
                    ValueView::Package(n) => n.resolve(),
                    _ => arg.to_string_value(),
                })
                .collect();
            format!("{}[{}]", base_name.resolve(), type_args.join(","))
        }
        ValueView::Nil => "Nil".to_string(),
        _ => return None,
    };
    Some(Value::package(Symbol::intern(&format!("{name}({source})"))))
}

/// `X::Coerce::Impossible` from type `source` into type `target`.
pub(super) fn impossible_coercion(source: &str, target: &str, hint: &str) -> RuntimeError {
    let source = crate::value::user_facing_type_name(source);
    let target = crate::value::user_facing_type_name(target);
    let msg = format!("Impossible coercion from '{source}' into '{target}': {hint}");
    RuntimeError::typed(
        "X::Coerce::Impossible",
        ValueMap::from_iter([
            ("target-type".to_string(), Value::str(target.to_string())),
            ("from-type".to_string(), Value::str(source.to_string())),
            ("message".to_string(), Value::str(msg)),
        ]),
    )
}

/// What rakudo says of a coercion method whose answer is not of the target
/// type.
fn wrong_answer_hint(method: &str, answer: &Value) -> String {
    let kind = if matches!(
        answer.view(),
        ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::Nil
    ) {
        "a type object"
    } else {
        "an instance of"
    };
    let ty = if answer.is_nil() {
        "Nil".to_string()
    } else {
        crate::value::user_facing_type_name(&crate::runtime::types::diagnostic_type_name(answer))
            .to_string()
    };
    format!("method {method} returned {kind} {ty}")
}

/// The refusal to coerce the type object `source` into an Int, for the types
/// whose `Int` needs a value.
// Cost: O(1).
pub(crate) fn no_int_of_type_object(source: &str) -> Option<RuntimeError> {
    matches!(source, "Str" | "Num" | "Rat" | "FatRat" | "Complex").then(|| {
        RuntimeError::new(format!("Cannot create an Int from a '{source}' type object"))
    })
}

/// The refusal to call the type `name` without an argument to coerce.
// Cost: O(|name|).
fn no_call_me(name: &str) -> RuntimeError {
    RuntimeError::new(format!(
        "No such method 'CALL-ME' for invocant of type '{}'",
        crate::value::user_facing_type_name(name)
    ))
}

/// The refusal of a type call with named arguments (`Foo(1, :a)`): a coercion
/// takes none, and without a positional one there is nothing to coerce.
/// `None` when every argument is positional.
// Cost: O(n), n = arguments.
pub(crate) fn named_coercion_error(name: &str, args: &[Value]) -> Option<RuntimeError> {
    let is_named = |arg: &&Value| matches!(arg.view(), ValueView::Pair(..));
    if !args.iter().any(|arg| is_named(&arg)) {
        return None;
    }
    let target = crate::value::user_facing_type_name(name);
    let mut positionals = args.iter().filter(|arg| !is_named(arg));
    let Some(first) = positionals.next() else {
        return Some(no_call_me(name));
    };
    let source = match positionals.next() {
        Some(_) => "List".to_string(),
        None => crate::runtime::types::diagnostic_type_name(first),
    };
    Some(impossible_coercion(&source, &target, "named arguments passed"))
}

/// The one value a type call coerces: its argument, or the List of several.
// Cost: O(n), n = arguments.
fn coercee_of(args: &[Value]) -> Value {
    match args {
        [arg] => arg.clone(),
        _ => Value::array(args.to_vec()),
    }
}

/// Whether `name` is a set, bag or mix type with an element type (`Set[Int]`).
// Cost: O(n), n = length of the name.
pub(super) fn is_typed_quanthash(name: &str) -> bool {
    name.ends_with(']')
        && matches!(
            name.split('[').next(),
            Some("Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash")
        )
}

impl Interpreter {
    /// `Foo(Any)` for the values of `Foo` and `Any`: the coercion type, or the
    /// call when `Foo` is a constant holding no type.
    // Cost: O(n), n = length of the types' names, or the call.
    pub(super) fn builtin_coercion_type(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [target, source] = args else {
            return Err(RuntimeError::new("a coercion type takes two type objects"));
        };
        // `Int()(Int)` calls the coercion type `Int()`.
        if let Some(called) = self.call_coercion_type(target, std::slice::from_ref(source)) {
            return called;
        }
        if let ValueView::Package(name) = target.view()
            && let Some(literal) =
                coercion_type_literal(&crate::value::user_facing_type_name(name.as_str()), source)
        {
            return Ok(literal);
        }
        self.vm_call_on_value(target.clone(), vec![source.clone()], None)
    }

    /// Call the coercion type `target` (`Int()("5")`): the `CALL-ME` of the
    /// type it coerces to, else the argument as it is, or the List of several.
    /// Rakudo coerces nothing here. `None` when `target` is no coercion type.
    // Cost: O(n), n = length of the type's name plus the arguments, or the method.
    pub(crate) fn call_coercion_type(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Package(name) = target.view() else {
            return None;
        };
        let (base, _) = crate::runtime::types::parse_coercion_type(name.as_str())?;
        let base = crate::type_smiley::strip_type_smiley(base);
        if self.declares_call_me(base) {
            return Some(self.call_method_with_values(
                Value::package(Symbol::intern(base)),
                "CALL-ME",
                args.to_vec(),
            ));
        }
        if args.is_empty() {
            return Some(Err(no_call_me(name.as_str())));
        }
        Some(match named_coercion_error(name.as_str(), args) {
            Some(refused) => Err(refused),
            None => Ok(coercee_of(args)),
        })
    }

    /// Whether the class or role `name` has a `CALL-ME` of its own or of an
    /// ancestor written in Raku.
    // Cost: O(m), m = the class's MRO.
    fn declares_call_me(&mut self, name: &str) -> bool {
        if self.types.has_role(name) {
            self.types.role_has_method(name, "CALL-ME")
        } else {
            self.types.class_has_user_method(name, "CALL-ME")
        }
    }

    /// Call the definite type `name` (`Int:D("5")`, `(Foo:U)($x)`): the call of
    /// the type without its smiley, whose answer has to be as definite as the
    /// smiley says unless the type's own `CALL-ME` gave it. `None` when `name`
    /// has no smiley or there is nothing to coerce.
    // Cost: O(n), n = length of the type's name, plus the call.
    pub(crate) fn call_definite_type(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (base, Some(smiley)) = crate::type_smiley::split_type_smiley(name) else {
            return None;
        };
        if args.is_empty() {
            return None;
        }
        let own_call = self.declares_call_me(base);
        if !own_call && let Some(refused) = named_coercion_error(name, args) {
            return Some(Err(refused));
        }
        let answer = self.vm_call_on_value(
            Value::package(Symbol::intern(base)),
            args.to_vec(),
            None,
        );
        if own_call || smiley == '_' {
            return Some(answer);
        }
        Some(answer.and_then(|answer| {
            self.checked_coercion(name, name, &coercee_of(args), base, answer)
        }))
    }

    /// `answer`, which `method` gave for coercing `source`, when it is of the
    /// type `ty`; the refusal rakudo raises otherwise, naming `ty` as
    /// `target`. A Failure is handed on.
    // Cost: one type check.
    pub(super) fn checked_coercion(
        &mut self,
        ty: &str,
        target: &str,
        source: &Value,
        method: &str,
        answer: Value,
    ) -> Result<Value, RuntimeError> {
        let value = answer.deref_container();
        if crate::runtime::types::is_failure_value(&value)
            || !value.is_nil() && self.matches_coercion_target(ty, value.descalarize())
        {
            return Ok(answer);
        }
        Err(impossible_coercion(
            &crate::runtime::types::diagnostic_type_name(source),
            &crate::value::user_facing_type_name(target),
            &wrong_answer_hint(method, &value),
        ))
    }

    /// Call the core type `name` with an object whose class declares a method
    /// of that name (`Int($obj)` is `$obj.Int`). `None` when there is no such
    /// method, or the object is of the type already.
    // Cost: O(m), m = the class's MRO, plus the method's.
    pub(super) fn coerce_by_user_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [arg] = args else { return None };
        let class = match arg.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(class_name) => class_name,
            _ => return None,
        };
        if !crate::core_type_names::contains(name)
            || !self.types.class_has_user_method(class.as_str(), name)
            || self.type_matches_value(name, arg)
        {
            return None;
        }
        Some(
            self.call_method_with_values(arg.clone(), name, vec![])
                .and_then(|answer| self.checked_coercion(name, name, arg, name, answer)),
        )
    }

    /// Call the core type `name` with a type object that is a value, not a
    /// written type name (`my $a; Int($a)`), where the answer is not that of
    /// the ordinary coercion. `None` leaves it to that one.
    // Cost: O(1) plus one type check, or one method dispatch.
    pub(super) fn coerce_type_object(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [arg] = args else { return None };
        let ValueView::Package(source) = arg.view() else {
            return None;
        };
        if !crate::core_type_names::contains(name) {
            return None;
        }
        // A type object of the type is of the type (`my Int $a; Int($a)`).
        if self.type_matches_value(name, arg) {
            return Some(Ok(arg.clone()));
        }
        let source = source.as_str();
        match name {
            "Hash" => Some(Ok(Value::hash(ValueMap::default()))),
            "Int" => no_int_of_type_object(source).map(Err),
            "Uni" => Some(Err(RuntimeError::new(format!(
                "Cannot unbox a type object ({source}) to int."
            )))),
            "IO::Path" => Some(Err(self.no_coercion(name, arg))),
            "Rat" | "FatRat" | "Complex" | "Date" | "DateTime" => {
                match self.call_method_with_values(arg.clone(), name, vec![]) {
                    Err(err) if err.is_method_not_found_for(name) => {
                        Some(Err(self.no_coercion(name, arg)))
                    }
                    done => Some(done),
                }
            }
            _ => None,
        }
    }

    /// What the `new` of the core type `name` makes of `args`, a value that has
    /// no method of the type's name: the last step of a coercion to a type
    /// whose `new` takes any value, or the refusal of one that takes none.
    /// `None` for a type whose `new` says nothing about coercions.
    // Cost: one method call.
    pub(super) fn coerce_by_core_new(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let value = coercee_of(args);
        match name {
            "DateTime" => return Some(self.coerce_to_moment(name, &value)),
            "Instant" | "Scalar" => {
                return Some(Err(super::native_ctor::arguments::cannot_new(
                    Symbol::intern(name),
                )));
            }
            "Promise" => return Some(Err(self.no_coercion(name, &value))),
            "Duration" | "Uni" => {}
            _ if is_typed_quanthash(name) => {}
            _ => return None,
        }
        if self.type_matches_value(name, &value) {
            return Some(Ok(value));
        }
        let ty = Value::package(Symbol::intern(name));
        // A Pair is an element here, not a named argument.
        let value = match value.descalarize().view() {
            ValueView::Pair(..) => Value::scalar(value),
            _ => value.descalarize().clone(),
        };
        Some(self.call_method_with_values(ty, "new", vec![value]))
    }

    /// `Date($value)` and `DateTime($value)`: a value of the type stays itself,
    /// then the value's own method of that name answers (a string, a moment),
    /// and `DateTime.new` takes a number.
    // Cost: one method dispatch.
    pub(super) fn coerce_to_moment(
        &mut self,
        name: &str,
        value: &Value,
    ) -> Result<Value, RuntimeError> {
        if self.type_matches_value(name, value) {
            return Ok(value.clone());
        }
        // An object of a class derived from `Str` or a number is read as that.
        let held = value.descalarize();
        if let Some(text) = super::str_subclass_payload(held) {
            return self.coerce_to_moment(name, &text);
        }
        if let Some(number) = crate::value::numeric_payload::numeric_subclass_payload(held) {
            return self
                .coerce_to_moment(name, &number)
                .map_err(|_| self.no_coercion(name, value));
        }
        let own_method = match held.view() {
            ValueView::Str(_) => true,
            ValueView::Instance { class_name, .. } => {
                crate::sym_in!(class_name, "Date" | "DateTime" | "Instant")
            }
            _ => false,
        };
        if own_method {
            return self.call_method_with_values(value.clone(), name, vec![]);
        }
        let is_core_instance = matches!(value.view(), ValueView::Instance { class_name, .. }
            if crate::core_type_names::contains(class_name.as_str()));
        if name == "Date"
            && (is_core_instance
                || !value.is_instance_value()
                || self.type_matches_value("Cool", value))
        {
            Self::unhandled_failure_error(value)?;
            return Err(self.no_coercion(name, value));
        }
        let ty = Value::package(Symbol::intern(name));
        match self.call_method_with_values(ty, "new", vec![value.clone()]) {
            Err(err) if err.is_multi_no_match() => Err(self.no_coercion(name, value)),
            done => done,
        }
    }

    /// Call the *subset* `name`: its base coerces, then the subset's `where`
    /// decides (`subset Short of Int where * < 100; Short("50")` is `50`).
    /// `None` when the subset has no base of its own.
    // Cost: the base's coercion plus one type check.
    pub(super) fn call_subset(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let base = self.types.resolve_subset_base_type(name);
        if base == name || args.is_empty() {
            return None;
        }
        let coercee = coercee_of(args);
        Some(self.coerce_into_subset(name, &base, coercee))
    }

    fn coerce_into_subset(
        &mut self,
        name: &str,
        base: &str,
        coercee: Value,
    ) -> Result<Value, RuntimeError> {
        if self.type_matches_value(name, &coercee) {
            return Ok(coercee);
        }
        // `subset P of Int:D` coerces as `Int` does.
        let base = match crate::type_smiley::strip_type_smiley(base) {
            // Itself a subset of `Int`.
            "UInt" => "Int",
            base => base,
        };
        let own_kind = self.type_matches_value(base, &coercee);
        let (method, coerced) = if own_kind && base.contains('[') {
            ("new".to_string(), coercee.clone())
        } else if base.contains('[') {
            // A parameterized refinee (`subset Names of Array[Name]`)
            // has no method of its own name to call: it coerces as
            // `Array[Name](value)` does.
            let coerced =
                self.try_coerce_value_for_constraint(&format!("{base}()"), coercee.clone())?;
            (base.to_string(), coerced)
        } else if self.types.has_class(base) && !crate::core_type_names::contains(base) {
            match self.class_coercion_answer(base, &coercee)? {
                Some(answered) => answered,
                None => return Err(self.no_coercion(name, &coercee)),
            }
        } else {
            match self.call_method_with_values(coercee.clone(), base, vec![]) {
                Err(err) if err.is_method_not_found_for(base) => {
                    return Err(self.no_coercion(name, &coercee));
                }
                done => (base.to_string(), done?),
            }
        };
        self.checked_coercion(name, name, &coercee, &method, coerced)
    }

    pub(super) fn no_coercion(&self, target: &str, source: &Value) -> RuntimeError {
        impossible_coercion(
            &crate::runtime::types::diagnostic_type_name(source),
            &crate::value::user_facing_type_name(target),
            "no acceptable coercion method found",
        )
    }

    /// What the coercion protocol answers for coercing `coercee` into the
    /// class or punned role `name`, with the method that answered: `COERCE`
    /// first, then `new` when `COERCE` has no candidate for the value, then
    /// the value's own method of the type's name (`Promise($supply)` is
    /// `$supply.Promise`). `None` when none of them takes the value. The
    /// answer is not checked.
    // Cost: O(m), m = the class's MRO, plus the methods called.
    fn class_coercion_answer(
        &mut self,
        name: &str,
        coercee: &Value,
    ) -> Result<Option<(String, Value)>, RuntimeError> {
        // A path is made of the text of a `Cool`, and of no other object.
        let text;
        let coercee = if name == "IO::Path" && coercee.is_instance_value() {
            if !self.type_matches_value("Cool", coercee) {
                return Ok(None);
            }
            text = self.call_reader(coercee, "Str")?;
            &text
        } else {
            coercee
        };
        let is_role = self.types.has_role(name);
        for method in ["COERCE", "new"] {
            let declared = if is_role {
                self.types.role_has_method(name, method)
            } else {
                self.types.class_has_method(name, method)
            };
            if !declared {
                continue;
            }
            match self.try_compiled_method_or_interpret(
                Value::package(Symbol::intern(name)),
                method,
                vec![coercee.clone()],
            ) {
                Ok(answer) => return Ok(Some((method.to_string(), answer))),
                Err(err)
                    if crate::runtime::types::coercion_method_absent(&err, method) => {}
                Err(err) => return Err(err),
            }
        }
        // The method carries the type's full name, so a package-qualified
        // type has none a `method Name` could answer.
        let method = crate::value::user_facing_type_name(name).to_string();
        if crate::qualified::is_qualified_str(&method) {
            return Ok(None);
        }
        match self.call_method_with_values(coercee.clone(), &method, vec![]) {
            Ok(answer) => Ok(Some((method, answer))),
            // An error *raised by* that method is a real failure and must
            // propagate: swallowing it hid the true cause behind a bogus
            // coercion error (a Cro response body supply).
            Err(err) if err.is_method_not_found_for(&method) => Ok(None),
            Err(err) => Err(err),
        }
    }

    /// `value` coerced by the `COERCE` of `role`, a role with arguments
    /// (`ByteString['hex-string']`, spelled `ty`). A refusal names `target`.
    /// `None` when `role` is no such role or declares no `COERCE`.
    // Cost: one method call and one type check.
    pub(super) fn coerce_by_applied_role(
        &mut self,
        role: &Value,
        ty: &str,
        target: &str,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::ParametricRole { base_name, .. } = role.view() else {
            return None;
        };
        if !self
            .types
            .role_or_parent_has_method(base_name.as_str(), "COERCE")
        {
            return None;
        }
        Some(
            match self.call_method_with_values(role.clone(), "COERCE", vec![value.clone()]) {
                // `ty` may name an argument by its type alone (`B[Str]`): the
                // role itself knows its arguments.
                Ok(coerced)
                    if !coerced.deref_container().is_nil()
                        && self
                            .vm_try_smart_match(&coerced.deref_container(), role)
                            .unwrap_or(false) =>
                {
                    Ok(coerced)
                }
                Ok(coerced) => self.checked_coercion(ty, target, value, "COERCE", coerced),
                Err(err) if crate::runtime::types::coercion_method_absent(&err, "COERCE") => {
                    Err(self.no_coercion(target, value))
                }
                Err(err) => Err(err),
            },
        )
    }

    /// Call a role with arguments (`B["h"]("a")`): its `COERCE`. `None` when it
    /// declares a `CALL-ME`, or no `COERCE`.
    // Cost: O(n) plus one coercion, n = arguments.
    pub(crate) fn call_applied_role(
        &mut self,
        role: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::ParametricRole {
            base_name,
            type_args,
        } = role.view() else {
            return None;
        };
        if args.is_empty()
            || self
                .types
                .role_or_parent_has_method(base_name.as_str(), "CALL-ME")
        {
            return None;
        }
        let name = crate::value::parametric_role_name(base_name.as_str(), type_args);
        if let Some(refused) = named_coercion_error(&name, args) {
            return Some(Err(refused));
        }
        self.coerce_by_applied_role(role, &name, &name, &coercee_of(args))
    }

    /// Call the user class or role `name` with arguments. `CALL-ME` wins over
    /// the coercion: a type object carrying one is invocable rather than
    /// coercive. A coercion takes ONE value: `B("q", "r")` coerces the List.
    // Cost: O(m), m = the class's MRO, plus the methods called.
    pub(super) fn call_user_type(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let is_role = self.types.has_role(name);
        let has_call_me = if is_role {
            self.types.role_has_method(name, "CALL-ME")
        } else {
            self.types.class_has_method(name, "CALL-ME")
        };
        if has_call_me {
            return self.call_method_with_values(
                Value::package(Symbol::intern(name)),
                "CALL-ME",
                args.to_vec(),
            );
        }
        if let Some(refused) = named_coercion_error(name, args) {
            return Err(refused);
        }
        let coercee = coercee_of(args);
        if is_role
            && (self.types.role_has_method(name, "COERCE")
                || self.types.role_has_method(name, "new"))
        {
            self.ensure_role_punned_to_class(name)?;
        }
        if let Some((method, answer)) = self.class_coercion_answer(name, &coercee)? {
            return self.checked_coercion(name, name, &coercee, &method, answer);
        }
        // Coercing to a type the value ALREADY conforms to is the identity:
        // `Any(1, 2, 3)` is `(1 2 3)`. Checked last, so a real `COERCE` /
        // `new` still wins for a value that happens to satisfy the target.
        if self.type_matches_value(name, &coercee) {
            return Ok(coercee);
        }
        // A type that INHERITS a built-in one (`class CM is Str {}`, `role
        // Markup is Str {}`) coerces through the parent's `COERCE`; see
        // `coerce_into_builtin_inheriting_role` and #8856.
        let inherited = if is_role {
            self.coerce_into_builtin_inheriting_role(name, &coercee)
        } else {
            self.coerce_into_builtin_inheriting_class(name, &coercee)
        };
        inherited.unwrap_or_else(|| Err(self.no_coercion(name, &coercee)))
    }
}
