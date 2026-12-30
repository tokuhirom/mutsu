//! The errors of a value that does not fit its parameter, shared by a passed
//! argument and a default (#24150).

use super::*;

const DEFAULT_TYPE_CHECK: &str = "X::Parameter::Default::TypeCheck";

/// `pd` for [`RuntimeError::parameter_invalid_concreteness`]: a name without a
/// sigil is a sigilless one's.
// Cost: O(n), n = length of the name.
pub(crate) fn named_param(pd: &ParamDef) -> String {
    let shown = param_display_name(pd);
    if shown.starts_with(['$', '@', '%', '&', '<']) {
        shown
    } else {
        format!("\\{shown}")
    }
}

impl Interpreter {
    /// The error for binding `value` to the scalar parameter `pd`, whose type
    /// `resolved_constraint` it does not match.
    // Cost: O(1) type matches plus one `.raku` of `value`.
    pub(crate) fn nominal_param_mismatch_error(
        &mut self,
        pd: &ParamDef,
        resolved_constraint: &str,
        value: &Value,
    ) -> RuntimeError {
        // :D/:U smiley mismatch → X::Parameter::InvalidConcreteness
        let (base_type, smiley) =
            crate::runtime::types::strip_type_smiley(resolved_constraint);
        // A native parameter unboxes its argument before anything looks at it.
        if smiley.is_some()
            && let Some(refused) = self.types.native_store_unbox_refusal(base_type, value)
        {
            return refused;
        }
        let should_be_concrete = smiley == Some(":D");
        if (should_be_concrete || smiley == Some(":U"))
            && crate::runtime::types::value_is_concrete(value) != should_be_concrete
            && self.type_matches_value(base_type, value)
        {
            let got_type = if let ValueView::Package(pkg) = value.view() {
                pkg.resolve().to_string()
            } else {
                crate::runtime::value_type_name(value).to_string()
            };
            let routine = self
                .dispatch
                .samewith_context_stack
                .last()
                .map(|ctx| &*ctx.name)
                .unwrap_or("<anon>");
            return RuntimeError::parameter_invalid_concreteness(
                base_type,
                &got_type,
                routine,
                &named_param(pd),
                should_be_concrete,
                pd.is_invocant,
            );
        }
        let display_name = if pd.is_type_only() {
            format!("parameter '{}'", resolved_constraint)
        } else {
            pd.name.clone()
        };
        // A subset failure is a *constraint* failure in raku:
        // "Constraint type check failed in binding to
        // parameter '$x'; expected Even but got Int (3)".
        // It is only a constraint failure when the value already is
        // of the subset's refinee type and the `where` rejected it;
        // a value of another type (`"a"` for `subset P of Int`) is a
        // plain type-check failure, reported by the generic path
        // below. The expected type is named without its smiley
        // (`P:D` reads `expected P`), as in rakudo. `UInt` is core's
        // own `subset UInt of Int where * >= 0`.
        let base = base_type;
        // A parameter typed by a role's or a signature's type capture
        // (`T $x`) fails as a nominal one, whatever type `T` is.
        let declared = pd.type_constraint.as_deref().unwrap_or(resolved_constraint);
        // An imported type keeps its package's name (`Small` is `M::Small`).
        let is_captured_type = !crate::qualified::ends_with_segments(
            crate::value::user_facing_type_name(base).as_ref(),
            crate::value::user_facing_type_name(
                crate::runtime::types::strip_type_smiley(declared).0,
            )
            .as_ref(),
        );
        if !is_captured_type && self.subset_where_refuses(base, value) {
            return self.subset_constraint_binding_error(
                pd,
                &display_name,
                resolved_constraint,
                base,
                value,
            );
        }
        // rakudo's wording for a runtime parameter binding failure is
        // `Type check failed in binding to parameter '$y'; expected
        // Int but got Str ("s")` -- the same shape the subset branch
        // just above already spells, with the sigil restored and an
        // anonymous parameter named `<anon>` (which
        // `param_display_name` handles for every anonymous spelling).
        // Verified against `raku -e 'sub f(::T $x, T $y) {}; f(1, "s")'`
        // and its anonymous-parameter twin.
        let param_display = param_display_name(pd);
        // The value is not even of the nominal type here (a smiley
        // mismatch on a matching base was reported above), and rakudo
        // names that type without its smiley: `Str:D $k` given `123`
        // reads `expected Str but got Int (123)`.
        let expected_shown = crate::runtime::types::strip_type_smiley(resolved_constraint).0;
        self.typecheck_binding_parameter_failure(&param_display, expected_shown, value)
            .with_parameter_object(pd, Some(&*self))
    }

    /// Whether `value`, which does not match `base`, is of the type the subset
    /// `base` refines, so that it is the `where` that refused it.
    // Cost: one hashed probe, plus one type match for a subset.
    pub(crate) fn subset_where_refuses(&mut self, base: &str, value: &Value) -> bool {
        let refinee = if base == "UInt" {
            Some("Int".to_string())
        } else {
            self.types
                .registry()
                .subsets
                .get(base)
                .map(|def| def.base.clone())
        };
        refinee.is_some_and(|refinee| self.type_matches_value(&refinee, value))
    }

    /// Refuses a `value` that is not the `Callable[resolved_constraint]` a
    /// typed `&` parameter asks for: its type names what the callable returns.
    // Cost: O(1) type matches; a refusal adds one `.raku` of `value`.
    pub(super) fn check_callable_param_returns(
        &mut self,
        pd: &ParamDef,
        resolved_constraint: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        if self.type_matches_value("Callable", value)
            && self.callable_return_type(value).as_deref() == Some(resolved_constraint)
        {
            return Ok(());
        }
        Err(self
            .typecheck_binding_parameter_failure(
                &param_display_name(pd),
                &format!("Callable[{resolved_constraint}]"),
                value,
            )
            .with_parameter_object(pd, Some(&*self)))
    }

    /// Checks the value of a parameter's default against the parameter's
    /// type, as an argument is checked.
    // Cost: O(1) type matches; a subset runs its `where` clauses, and a
    // refusal adds one `.raku` of `value`.
    pub(super) fn check_default_param_type(
        &mut self,
        pd: &ParamDef,
        constraint: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let resolved = self.resolved_type_capture_name(constraint);
        if pd.name.starts_with('&') {
            return self.check_callable_param_returns(pd, &resolved, value);
        }
        if let Some(expected) = self.typed_container_param_expected(&pd.name, &resolved) {
            if self.typed_container_param_matches(&pd.name, &resolved, value, None, None) {
                return Ok(());
            }
            return Err(self
                .typecheck_binding_parameter_failure(&param_display_name(pd), &expected, value)
                .with_parameter_object(pd, Some(&*self)));
        }
        // The type the declaration's scope means: a caller's type of the same
        // name is nearer in this frame.
        if let Some(written) = self.written_param_constraint(pd, constraint)
            && self.type_matches_value(&written, value)
        {
            return Ok(());
        }
        if self.type_matches_value(constraint, value) {
            return Ok(());
        }
        Err(self.nominal_param_mismatch_error(pd, &resolved, value))
    }

    /// Refuses a default known when the routine is declared, `value`, that no
    /// call could bind to a parameter of type `constraint`. A role is asked at
    /// the call, and so is the `where` of a subset.
    // Cost: O(d), d = the depth of the subset chain, plus one type match.
    pub(in crate::runtime) fn check_declared_default(
        &mut self,
        constraint: &str,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let own = strip_type_smiley(constraint).0;
        let nominal = match (own, native_types::native_family(own)) {
            ("UInt", _) | (_, Some("int" | "uint")) => "Int".to_string(),
            (_, Some("num")) => "Num".to_string(),
            (_, Some("str")) => "Str".to_string(),
            _ => self.types.resolve_subset_base_type(own),
        };
        let nominal = strip_type_smiley(&nominal).0;
        if self.types.is_role_type_name(nominal) || self.type_matches_value(nominal, &value) {
            return Ok(());
        }
        Err(self.default_type_refusal(value, nominal, "parameter")?)
    }

    /// The compile error of a default `got` that a `what` (`parameter`,
    /// `variable`) of type `expected` never holds.
    // Cost: O(g), g = the gist of `got`.
    pub(in crate::runtime) fn default_type_refusal(
        &mut self,
        got: Value,
        expected: &str,
        what: &str,
    ) -> Result<RuntimeError, RuntimeError> {
        let shown = if got.is_nil() {
            "Nil".to_string()
        } else {
            self.render_gist_value(&got)?
        };
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "Default value '{shown}' will never bind to a {what} of type {expected}"
            )),
        );
        attrs.insert("got".to_string(), got);
        attrs.insert(
            "expected".to_string(),
            crate::value::expected_type_object(expected),
        );
        attrs.insert("what".to_string(), Value::str_from(what));
        let mut error = RuntimeError::typed(DEFAULT_TYPE_CHECK, attrs);
        error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
        if error.line().is_none()
            && let Some(line) = self.current_source_line()
        {
            error.set_line(Some(line as usize));
        }
        Ok(error)
    }
}
