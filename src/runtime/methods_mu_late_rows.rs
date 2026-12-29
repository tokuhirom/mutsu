//! The routines behind `Mu`'s and `Cool`'s late rows (ADR-11276 §9.138): the
//! last-resort `gist`, `raku`/`perl`, `DUMP`, `isa`, `REPR`, `Str`/`Stringy`
//! and `EVAL` of a receiver no other answer took. They were the trailing arms
//! of `dispatch_instance_and_fallback`.

use super::*;

impl Interpreter {
    /// `Mu.DUMP`: a type object is `Name()`, anything else its string form.
    // Cost: O(n), n = chars of the rendered string.
    pub(crate) fn mu_dump_late(target: &Value) -> Value {
        match target.view() {
            ValueView::Package(name) => Value::str(format!("{}()", name)),
            _ => Value::str(target.to_string_value()),
        }
    }

    /// `Mu.gist`: a type object is `(ShortName)` (`()` when anonymous),
    /// anything else its string form.
    // Cost: O(n), n = chars of the rendered string.
    pub(crate) fn mu_gist_late(target: &Value) -> Value {
        match target.view() {
            ValueView::Package(name) => {
                let resolved = name.resolve();
                if crate::value::is_nameless_anon_type_name(&resolved) {
                    return Value::str_from("()");
                }
                let shown = crate::value::user_facing_type_name(&resolved);
                let short = crate::value::short_type_name(&shown);
                Value::str(format!("({})", short))
            }
            _ => Value::str(target.to_string_value()),
        }
    }

    /// `Mu.raku`: a type object is its name, a `Junction` its kind over its
    /// values' own `raku`, anything else its string form.
    // Cost: O(v) method calls for a junction, v = its values; O(n) otherwise,
    // n = chars of the rendered string.
    pub(crate) fn mu_raku_late(&mut self, target: &Value) -> Value {
        match target.view() {
            ValueView::Package(name) => {
                Value::str(crate::value::user_facing_type_name(&name.resolve()).into_owned())
            }
            ValueView::Junction { kind, values } => {
                let kind_name = match kind {
                    JunctionKind::Any => "any",
                    JunctionKind::All => "all",
                    JunctionKind::One => "one",
                    JunctionKind::None => "none",
                };
                let mut parts = Vec::with_capacity(values.len());
                for value in values.iter() {
                    if let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = value.view()
                        // A probe: this rendering already answers any failure of
                        // the element's `raku` with the fallback below, which
                        // resolves (and reports) the call itself.
                        && let Some((owner, method_def)) = self
                            .resolve_method_with_owner(class_name.as_str(), "raku", &[])
                            .ok()
                            .flatten()
                    {
                        let attrs_map = attributes.to_map();
                        // Reuse the resolved (owner, method_def) instead of
                        // re-deriving it a second time inside
                        // `run_instance_method`'s own ad-hoc walk (ADR-0019 F6).
                        if let Ok((rendered, _)) = self.run_resolved_method_compiled_or_treewalk(
                            class_name.as_str(),
                            owner.as_str(),
                            "raku",
                            method_def,
                            attrs_map,
                            Vec::new(),
                            None,
                        ) {
                            parts.push(rendered.to_string_value());
                            continue;
                        }
                    }
                    let rendered = self
                        .call_method_with_values(value.clone(), "raku", Vec::new())
                        .unwrap_or_else(|_| Value::str(value.to_string_value()));
                    parts.push(rendered.to_string_value());
                }
                Value::str(format!("{}({})", kind_name, parts.join(", ")))
            }
            _ => Value::str(target.to_string_value()),
        }
    }



    /// `Mu.REPR`: the receiver's representation name.
    // Cost: O(1) lookups, plus O(n) to parse a type-object name, n = chars.
    pub(crate) fn mu_repr_late(&mut self, target: &Value) -> Value {
        // CustomType/CustomTypeInstance report their stored REPR; a class
        // declared `is repr('CStruct')` (or CUnion/CPointer) reports that even
        // as a *type object*, which is where a NativeCall binding gates on it
        // (`die "Need a CStruct" unless T.REPR eq 'CStruct'`); every other type
        // is P6opaque.
        if let Some(repr) = target.custom_repr() {
            return Value::str_from(repr);
        }
        // A role mixin keeps its base's representation (the typed `CArray[T]`
        // upstream's `^parameterize` builds with `.^mixin` is a `CArray`).
        if let ValueView::Mixin(inner, _) = target.view() {
            let inner = Value::clone(inner);
            return self.mu_repr_late(&inner);
        }
        // A curried role cannot be instantiated until it is punned.
        if matches!(target.view(), ValueView::ParametricRole { .. }) {
            return Value::str_from("Uninstantiable");
        }
        // A NativeCall handle (a `nativecast`ed CStruct/CUnion/CArray, a
        // native array): only the class registry tells it from an ordinary
        // instance (`try_native_handle_repr_where`).
        if let Some(repr) = self.try_native_handle_repr_where(target, "REPR") {
            return repr;
        }
        // A native type object: a `native` declaration's `is repr<...>`, or
        // the core's own `int*`/`num*`/`str` (`P6int`/`P6num`/`P6str`).
        if let ValueView::Package(name) = target.view() {
            let name = name.resolve();
            // A definite (`Foo:D`, `Foo:U`) or coercion (`Int(Str)`) type
            // object is made by `DefiniteHOW`/`CoercionHOW`, which cannot be
            // instantiated: `Uninstantiable`, whatever the base type's REPR.
            // NativeCall's `validnctype` accepts a `--> ::?CLASS:D` return by
            // it. (`Foo:_` is `Foo` itself.)
            if matches!(
                crate::runtime::types::strip_type_smiley(&name).1,
                Some(":D" | ":U")
            ) || crate::runtime::types::is_coercion_constraint(&name)
            {
                return Value::str_from("Uninstantiable");
            }
            if let Some(repr) = self.types.native_decl(&name).and_then(|d| d.repr) {
                return Value::str(repr);
            }
            if let Some(repr) = crate::runtime::native_decl::builtin_native_repr(&name) {
                return Value::str_from(repr);
            }
            if let Some(repr) = crate::runtime::native_decl::builtin_buf_type_repr(&name) {
                return Value::str_from(repr);
            }
            // A role type object -- `Blob`, `Positional[Int]`, a user role, a
            // curried `Buf[uint8]` -- cannot be instantiated until it is
            // punned, so it reports `Uninstantiable`, as a role's
            // `ParametricRoleGroupHOW`/`CurriedRoleHOW` does in rakudo.
            // Upstream NativeCall's `validnctype` relies on it to accept a
            // `Blob` parameter. The pun of a parameterized role is a class of
            // the curried role's spelling.
            let is_pun = name.contains('[') && self.types.registry().classes.contains_key(&name);
            if !is_pun && self.types.is_role_type_name(&crate::runtime::types::optional_type_object_name(&name)) {
                return Value::str_from("Uninstantiable");
            }
        }
        // Type objects only. An *instance* reaches here when it has no C
        // storage (a struct with no layout NativeCall can compute), and it must
        // keep under-reporting `P6opaque`: answering the honest name without a
        // body would make `BODY_OF` dereference whatever `.WHERE` returned. A
        // live handle, and a struct that owns its body (ADR-11209), already
        // answer `CStruct` through `try_native_handle_repr_where`. A
        // `NativeCall`- or `CStr`-REPR instance (upstream's `Callsite` and
        // `CStr`) is its body whole, so it has no body for `.REPR` to
        // under-report.
        let class = match target.view() {
            ValueView::Package(name) => Some(name.resolve()),
            ValueView::Instance { class_name, .. }
                if self.types.is_bodied_repr_class(class_name.as_str()) =>
            {
                Some(class_name.resolve())
            }
            _ => None,
        };
        match class.as_deref().and_then(|c| self.declared_class_repr(c)) {
            Some(repr) => Value::str_from(repr),
            None => Value::str_from("P6opaque"),
        }
    }

    /// `Mu.Str` / `Mu.Stringy` for a receiver every other answer declined.
    // Cost: O(n), n = chars of the rendered string, plus a user `Str` call.
    pub(crate) fn mu_str_late(&mut self, target: &Value, method: &str) -> Result<Value, RuntimeError> {
        match target.view() {
            ValueView::Package(name) => {
                // A bare type object stringifies to "" with rakudo's
                // "uninitialized value of type X in string context" warning
                // (matching `~Int`); a user `.Str`/`.Stringy` dispatched before
                // reaching here. `.Stringy`'s default implementation is
                // `self.Str`, so `.Stringy` on a type object with only a user
                // `.Str` delegates to it; `.Str` never falls back to `.Stringy`.
                let n = name.resolve();
                if method == "Stringy" && self.has_user_method(&n, "Str") {
                    self.call_method_with_values(target.clone(), "Str", vec![])
                } else {
                    self.warn_type_object_string_context(&n, false)
                }
            }
            // `Str.Stringy` is `self`: a `Str` subclass answers with the
            // instance itself even when it declares its own `Str` (#11026).
            ValueView::Instance { .. }
                if method == "Stringy" && self.str_subclass_stringy_payload(target).is_some() =>
            {
                Ok(target.clone())
            }
            // `Method.Str` is `Code.Str`: the name, with the coercion warning.
            ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod")
                    && !self.has_user_method(class_name.as_str(), "Str") =>
            {
                self.code_str(target)
                    .unwrap_or_else(|| Ok(Value::str(target.to_string_value())))
            }
            ValueView::Instance { class_name, .. } => {
                // Stringy defaults to Str, but Str does not default back to
                // Stringy. A class that defines only Stringy therefore keeps
                // Mu.Str's object representation for an explicit `.Str` call;
                // only the Stringy direction may delegate to the alternate
                // method.
                if method == "Stringy" && self.has_user_method(class_name.as_str(), "Str") {
                    self.call_method_with_values(target.clone(), "Str", vec![])
                } else {
                    Ok(Value::str(target.to_string_value()))
                }
            }
            _ => Ok(Value::str(target.to_string_value())),
        }
    }

    /// `Mu.so` / `Mu.not` of an object whose class declares its own `Bool`:
    /// Rakudo's `so` is `self.Bool`, so the override decides. `None` for any
    /// other receiver (a value, a class with no `Bool` of its own), which the
    /// pure `so`/`not` rows answer by the one truthiness rule. A class that
    /// declares `so`/`not` itself never reaches this: the native entry checks
    /// for that first.
    // Cost: O(m) for the method lookup, m = classes in the receiver's MRO,
    // plus the receiver's `Bool`.
    pub(crate) fn truth_through_user_bool(
        &mut self,
        target: &Value,
        negate: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            ValueView::Package(name) => name.resolve(),
            _ => return None,
        };
        match self.resolve_method_with_owner(&class, "Bool", &[]) {
            Ok(Some(_)) => {}
            // `Mu.not` tests `self` as a condition does.
            Ok(None) if negate => return None,
            Ok(None) => return Some(self.truth_by_own_defined(target)?.map(Value::truth)),
            Err(e) => return Some(Err(e)),
        }
        Some(
            self.eval_truthy_result(target)
                .map(|truth| Value::truth(truth != negate)),
        )
    }
}

impl Interpreter {
    /// `Mu.Bool` is `self.defined`: what `.Bool`, `.so`, `?` and `so` answer for
    /// an object whose class declares its own `defined`. A condition, `!`, `||`
    /// and `&&` do not call `Bool` for a class that has none, so they do not
    /// come here: such an object is true there. `None` for any other receiver, and where a built-in
    /// parent has a `Bool` of its own (`Hash`, `Str`, `Failure`), which does
    /// not ask `defined`.
    // Cost: O(1) amortized for a class without `defined` (memoized probe);
    // otherwise O(m), m = classes in the MRO, plus the user's `defined`.
    pub(crate) fn truth_by_own_defined(
        &mut self,
        target: &Value,
    ) -> Option<Result<bool, RuntimeError>> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !self.has_user_method(class_name.as_str(), "defined") {
            return None;
        }
        let built_in_bool = self
            .types
            .class_mro(class_name.as_str())
            .iter()
            .take_while(|class| !crate::sym_in!(**class, "Cool" | "Any" | "Mu"))
            .any(|class| {
                crate::builtins::method_introspection::native_method_level(class.as_str(), "Bool")
            });
        if built_in_bool
            || crate::builtins::method_table::composed_roles::role_declares(
                self,
                class_name.as_str(),
                crate::symbol::wk::bool_method(),
            )
        {
            return None;
        }
        Some(
            self.call_method_with_values(target.clone(), "defined", vec![])
                .and_then(|answer| self.eval_truthy_result(&answer)),
        )
    }
}

/// The type the argument of `Mu.isa` names.
// Cost: O(n), n = bytes of the name.
fn isa_target_name(isa_arg: &Value) -> String {
    match isa_arg.view() {
        ValueView::Package(name) => name.resolve(),
        ValueView::ParametricRole { base_name, .. } => base_name.resolve(),
        ValueView::Str(name) => name.to_string(),
        ValueView::Instance { class_name, .. } => class_name.resolve(),
        // `isa(Mu \type)`: any other value stands for its own type.
        _ => crate::value::types::what_type_name(isa_arg),
    }
}

impl crate::runtime::type_state::TypeState {
    /// `Mu.isa` of an instance of `class_name` (ADR-11276 §9.224): whether
    /// its class is the argument's or derives from it. A role that is not
    /// punned to a class is never one (`.does` asks about roles). A grammar's
    /// parse cursor is a `Match` by shape whatever its grammar's registration
    /// (an anonymous `my grammar { ... }` is a bare package with no parents).
    // Cost: O(m), m = the class's MRO length.
    fn mu_isa_instance(&mut self, target: &Value, class_name: &str, isa_arg: &Value) -> Value {
        let target_name = isa_target_name(isa_arg);
        if self.names_a_role(isa_arg, &target_name) {
            return Value::truth(
                matches!(isa_arg.view(), ValueView::Str(_)) && class_name == target_name,
            );
        }
        if self.derives_from(class_name, &target_name) {
            return Value::TRUE;
        }
        if let ValueView::Str(shown) = isa_arg.view()
            && self.mro_shows(class_name, &shown)
        {
            return Value::TRUE;
        }
        Value::truth(target.is_match_instance() && target.isa_check(&target_name))
    }

    /// Whether the class named `class_name` is `ancestor` or derives from it. A
    /// core class that is not in the registry (`Signature`, `Parameter`) has a
    /// chain of only itself there; it is an `Any` all the same.
    // Cost: O(m), m = the class's MRO length.
    fn derives_from(&self, class_name: &str, ancestor: &str) -> bool {
        self.class_mro(class_name)
            .contains(&crate::symbol::Symbol::intern(ancestor))
            || (matches!(ancestor, "Any" | "Mu")
                && !matches!(class_name, "Mu" | "Junction")
                && !self.registry().classes.contains_key(class_name)
                && (class_name == "IO::Special"
                    || crate::ast::core_named_type::is_core_type_name(class_name)))
    }

    /// Whether the argument `isa_arg` of an `isa` call, whose type is
    /// `target_name`, is a role: nothing derives from one, not even the role
    /// itself. A name (`isa('R')`) still names the role's own pun.
    // Cost: O(n), n = bytes of the name.
    fn names_a_role(&self, isa_arg: &Value, target_name: &str) -> bool {
        matches!(
            isa_arg.view(),
            ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::Str(_)
        ) && self.is_role_type_name(target_name.split('[').next().unwrap_or(target_name))
    }

    /// Whether a class of `class_name`'s MRO is a lexical one the program
    /// writes as `shown`: its registered name carries more than that.
    // Cost: O(m * n), m = the class's MRO length, n = chars of a name.
    fn mro_shows(&mut self, class_name: &str, shown: &str) -> bool {
        self.class_mro(class_name).iter().any(|class| {
            class.with_str(|name| crate::value::user_facing_type_name(name) == shown)
        })
    }

    /// `Mu.isa` of a type object: whether the type is the argument's or
    /// derives from it, through a subset's bases, a RakuAST node's hierarchy, a
    /// role's pun or the class MRO; of an instance, [`Self::mu_isa_instance`].
    /// `None` for any other receiver.
    // Cost: O(s + m), s = subset chain length, m = MRO length.
    pub(crate) fn mu_isa_late(&mut self, target: &Value, isa_arg: &Value) -> Option<Value> {
        // A Proxy subclass's `.VAR` object is an instance of its class: `isa`
        // walks that class's MRO (#17459).
        if let ValueView::Proxy {
            subclass: Some((class, _)),
            ..
        } = target.view()
        {
            let target_name = match isa_arg.view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => crate::value::types::what_type_name(isa_arg),
            };
            let class = class.resolve();
            return Some(Value::truth(
                self.class_mro(&class)
                    .iter()
                    .any(|c| c.as_str() == target_name),
            ));
        }
        if let ValueView::Instance { class_name, .. } = target.view() {
            return Some(self.mu_isa_instance(target, class_name.as_str(), isa_arg));
        }
        let name = match target.view() {
            ValueView::Package(name) => name,
            // `R[Int]` answers as `R` does.
            ValueView::ParametricRole { base_name, .. } => base_name,
            _ => return None,
        };
        let pkg_name = name.resolve();
        let target_name = isa_target_name(isa_arg);
        if self.names_a_role(isa_arg, &target_name) {
            return Some(Value::truth(
                matches!(isa_arg.view(), ValueView::Str(_)) && pkg_name == target_name,
            ));
        }
        if pkg_name == target_name
            || (matches!(isa_arg.view(), ValueView::Str(_)) && self.mro_shows(&pkg_name, &target_name))
        {
            return Some(Value::TRUE);
        }
        if pkg_name.starts_with("RakuAST::") && target_name.starts_with("RakuAST::") {
            return Some(Value::truth(crate::rakuast::type_object_isa(
                &pkg_name,
                &target_name,
            )));
        }
        let refined = self
            .registry()
            .subsets
            .get(&pkg_name)
            .map(|s| s.base.clone());
        if let Some(mut base) = refined {
            loop {
                if base == target_name {
                    return Some(Value::TRUE);
                }
                let Some(parent_base) = self.registry().subsets.get(&base).map(|s| s.base.clone())
                else {
                    break;
                };
                if parent_base == base {
                    break;
                }
                base = parent_base;
            }
            // The chain of the type the subset refines in the end.
            let base = Value::package(crate::symbol::Symbol::intern(&base));
            return self.mu_isa_late(&base, isa_arg);
        }
        // A role type object has no class MRO of its own — `class_mro` on a
        // role name yields just that name, so every probe answered False. raku
        // answers `.isa` for it from the chain the role's *pun* would have,
        // which is exactly `Any` then `Mu`: `Associative.isa(Any)`,
        // `Positional.isa(Mu)` and `role R {}; R.isa(Any)` are all True, while
        // `.isa` of any other type — including a role the role itself `does`
        // (`role B does A {}; B.isa(A)`) — is False. `.does` remains the
        // operator that answers role composition.
        if self.is_role_type_name(&pkg_name) {
            return Some(Value::truth(target_name == "Any" || target_name == "Mu"));
        }
        Some(Value::truth(self.derives_from(&pkg_name, &target_name)))
    }
}
