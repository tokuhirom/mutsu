use super::*;
use crate::meta_ns::MetaNs;
use crate::value::ValueView;

impl Interpreter {
    pub(crate) fn is_runtime_stub_method_def(def: &MethodDef) -> bool {
        let body: Vec<_> = def.body.iter().filter(|stmt| !stmt.is_marker()).collect();
        body.len() == 1
            && matches!(
                body[0],
                Stmt::Expr(Expr::Call { name, .. })
                    if crate::ast::stub::is_marker(name.as_str())
            )
    }

    /// A runtime role mixin must satisfy every public stub in the role before
    /// the resulting type is published. Class-header composition performs the
    /// same check in `resolve_class_stub_requirements`, but values and type
    /// objects take the wrapper path through `compose_role_on_value` instead.
    pub(super) fn runtime_value_has_concrete_method(&mut self, value: &Value, method: &str) -> bool {
        match value.view() {
            ValueView::Mixin(inner, mixins) => {
                if mixins.contains_key(method) {
                    return true;
                }
                for role_name in mixins
                    .keys()
                    .filter_map(|key| key.strip_prefix("__mutsu_role__"))
                {
                    let Some(role) = self.types.role_def_for_mixin_role(mixins, role_name) else {
                        continue;
                    };
                    if role.methods.get(method).is_some_and(|defs| {
                        defs.iter()
                            .any(|def| !Self::is_runtime_stub_method_def(def))
                    }) || role
                        .attributes
                        .iter()
                        .any(|attr| attr.is_public && attr.name == method)
                    {
                        return true;
                    }
                }
                self.runtime_value_has_concrete_method(inner, method)
            }
            _ => self.value_can_method(value, method),
        }
    }

    pub(crate) fn resolve_parametric_role_runtime(
        &mut self,
        base_name: &str,
        type_args: &[Value],
    ) -> Option<(RoleDef, Vec<String>)> {
        let mut selected_role = self.types.registry().roles.get(base_name).map(|r| RoleDef::clone(r));
        let mut selected_param_names = self
            .types.registry()
            .role_type_params
            .get(base_name)
            .cloned()
            .unwrap_or_default();
        if let Some(candidate) = self.best_role_candidate(base_name, type_args) {
            selected_param_names = candidate.type_params;
            selected_role = Some(candidate.role_def);
        }
        selected_role.map(|role| (role, selected_param_names))
    }

    /// The candidate of the role group `base_name` that `type_args` bind to,
    /// the most specific one (the latest declared of equals). `None` when none
    /// accepts them. Leaves the environment as it was.
    // Cost: O(c * p) plus the trial bindings, c = candidates, p = parameters.
    pub(crate) fn best_role_candidate(
        &mut self,
        base_name: &str,
        type_args: &[Value],
    ) -> Option<crate::runtime::RoleCandidateDef> {
        // Cloned, so the registry guard drops before the binder re-enters.
        let candidates = self.types.registry().role_candidates.get(base_name).cloned()?;
        let mut best: Option<(i32, crate::runtime::RoleCandidateDef)> = None;
        for candidate in candidates {
            let defs = &candidate.type_param_defs;
            if !self.role_candidate_arity_ok(type_args, defs) {
                continue;
            }
            let names: Vec<String> = defs.iter().map(|pd| pd.name.clone()).collect();
            let saved_env = self.env.clone();
            let bound = self.bind_role_type_args_values(defs, &names, type_args);
            self.env = saved_env;
            if bound.is_err() {
                continue;
            }
            let score = self.types.role_candidate_specificity_score(defs);
            if best.as_ref().is_none_or(|(top, _)| score >= *top) {
                best = Some((score, candidate));
            }
        }
        best.map(|(_, candidate)| candidate)
    }



    /// The mutating form used by the `does` operator: on a real object the role
    /// is composed into *the object* (Rakudo reblesses it into `C+{R}`), so every
    /// alias sees it. Everything else — an `Int`, a `Str`, a punned role — falls
    /// back to the copying wrapper that `but` also uses.
    pub(crate) fn eval_does_values_mutating(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(cell) = self.declaration_cell_for_mixin(&left) {
            return self.does_on_method_object(&cell, left, |this, view| {
                this.eval_does_values(view, right)
            });
        }
        if let Some(application) = self.extract_role_application(&right)
            && let Some(reblessed) = self.does_rebless_instance(&left, &[application])?
        {
            return Ok(reblessed);
        }
        self.check_role_alone(&left, &right)?;
        // An Array/Hash composes onto its shared node (ADR-20967).
        if let Some(result) =
            self.does_on_aggregate(&left, |this, view| this.eval_does_values(view, right.clone()))
        {
            return result;
        }
        // A routine composes in place (ADR-11827): onto its current
        // composition, which the result then becomes.
        let earlier = self.composition_before_mixin(&left);
        let left = Self::routine_current_view(&left).unwrap_or(left);
        let composed = self.eval_does_values(left, right)?;
        Ok(crate::runtime::routine_identity::note_routine_composition(composed, earlier.as_ref()))
    }

    /// The mutating form of `$obj does (RoleA, RoleB)`.
    pub(crate) fn eval_does_values_list_mutating(
        &mut self,
        left: Value,
        roles: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(cell) = self.declaration_cell_for_mixin(&left) {
            return self.does_on_method_object(&cell, left, |this, view| {
                this.eval_does_values_list(view, roles)
            });
        }
        if matches!(left.view(), ValueView::Instance { .. }) {
            let (applied, values): (Vec<Value>, Vec<Value>) = roles
                .iter()
                .cloned()
                .partition(|member| self.is_role_application(member));
            let applications: Vec<(String, Vec<Value>, bool)> = applied
                .iter()
                .filter_map(|role| self.extract_role_application(role))
                .collect();
            if !values.is_empty() {
                self.check_role_set(&left, roles)?;
            }
            // The roles change the object every alias sees; a value among
            // them wraps the result, as `$obj does 5` does.
            if !applications.is_empty()
                && let Some(reblessed) = self.does_rebless_instance(&left, &applications)?
            {
                return if values.is_empty() {
                    Ok(reblessed)
                } else {
                    self.eval_does_values_list(reblessed, &values)
                };
            }
        }
        if let Some(result) =
            self.does_on_aggregate(&left, |this, view| this.eval_does_values_list(view, roles))
        {
            return result;
        }
        let earlier = self.composition_before_mixin(&left);
        let left = Self::routine_current_view(&left).unwrap_or(left);
        let composed = self.eval_does_values_list(left, roles)?;
        Ok(crate::runtime::routine_identity::note_routine_composition(composed, earlier.as_ref()))
    }

    pub(crate) fn eval_does_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some((role_name, args, is_param)) = self.extract_role_application(&right) {
            let result = self.compose_role_on_value(left.clone(), &role_name, &args, is_param)?;
            let mut result =
                self.types.stamp_role_application_group(result, std::slice::from_ref(&role_name));
            // A type-object mixin declares a type; BUILD/TWEAK run only when
            // an instance is constructed from it.
            if !is_type_object_role_mixin(&result) {
                result = self.call_role_build_submethods(result, &role_name)?;
            }
            if let Some(target_name) = var_target_name_from_value(&left) {
                self.set_var_meta_value(&target_name, result.clone());
                self.set_var_mixin_on_container(&target_name, &result);
            }
            // Persist HOW mixin: if the left is a HOW meta-object, store the
            // composed result so future `.HOW` calls return the mixed-in value.
            if let Some(how_target) = Self::how_target_from_value(&left) {
                self.types.registry_mut()
                    .class_how_values
                    .insert(how_target, result.clone());
            }
            return Ok(result);
        }
        let role_name = right.to_string_value();
        Ok(Value::truth(left.does_check(&role_name)))
    }

    /// Compose the members of one `but (A, B, "x")` / `does (A, B)`: roles and
    /// values, as one application.
    // Cost: O(m) role compositions, m = the members.
    pub(crate) fn eval_does_values_list(
        &mut self,
        left: Value,
        members: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.check_role_set(&left, members)?;
        let group = crate::value::next_instance_id() as i64;
        let outer = self.types.open_role_group.replace(group);
        let composed = self.compose_role_set(left.clone(), members, group);
        self.types.open_role_group = outer;
        let result = composed?;
        if let Some(target_name) = var_target_name_from_value(&left) {
            self.set_var_meta_value(&target_name, result.clone());
            self.set_var_mixin_on_container(&target_name, &result);
        }
        Ok(result)
    }

    fn compose_role_set(
        &mut self,
        left: Value,
        members: &[Value],
        group: i64,
    ) -> Result<Value, RuntimeError> {
        let mut result = left;
        let mut composed_role_names = Vec::new();
        for member in members {
            if let Some((role_name, args, is_param)) = self.extract_role_application(member) {
                result = self.compose_role_on_value(result, &role_name, &args, is_param)?;
                result = self
                    .types
                    .stamp_role_application_group(result, std::slice::from_ref(&role_name));
                composed_role_names.push(role_name);
            } else {
                result =
                    crate::vm::vm_mixin_does_ops::apply_value_mixin(result, member.clone(), Some(group));
            }
        }
        if !is_type_object_role_mixin(&result) {
            for role_name in &composed_role_names {
                result = self.call_role_build_submethods(result, role_name)?;
            }
        }
        Ok(result)
    }

    /// Check if a value is a HOW meta-object and return the target class name.
    pub(crate) fn how_target_from_value(value: &Value) -> Option<String> {
        match value.view() {
            ValueView::Instance { attributes, .. } => {
                match attributes
                    .as_map()
                    .get("__mutsu_how_target")
                    .map(|v| v.view())
                {
                    Some(ValueView::Str(name)) => Some(name.to_string()),
                    _ => None,
                }
            }
            ValueView::Mixin(inner, _) => Self::how_target_from_value(inner),
            _ => None,
        }
    }

    /// Check if a value represents a role application (used by VM to decide
    /// whether to fall back to the interpreter for `does` operations).
    pub(crate) fn is_role_application(&self, rhs: &Value) -> bool {
        self.extract_role_application(rhs).is_some()
    }

    /// Decompose a `does`/`but` right-hand side into `(role name, arguments,
    /// is_parameterisation)`.
    ///
    /// The last field separates the two spellings that both arrive here with
    /// arguments and mean opposite things: `R[Int]` PARAMETERISES the role (the
    /// arguments belong in the composed name and bind its type parameters),
    /// while `R(42)` INITIALISES the single public attribute of an
    /// unparameterised role (the argument is a value and must not appear in the
    /// name). They are distinguishable here and nowhere later: the bracketed
    /// form arrives as a `ParametricRole` view, or -- for the built-in
    /// parametric roles, which have no `RoleDef` -- as a `Package` whose name is
    /// already bracketed; the call form arrives as a `Pair` of the role name and
    /// its argument list.
    pub(crate) fn extract_role_application(&self, rhs: &Value) -> Option<(String, Vec<Value>, bool)> {
        // A *built-in* role (`Positional`, `Associative[Int,Int]`, ...) has no
        // `RoleDef` in the registry — mutsu models its behaviour natively — but
        // it is still a role and still composes, so every arm below accepts it
        // alongside a registered one (`compose_role_on_value` already tolerates
        // a body-less builtin role name).
        let is_role = |n: &str| {
            self.types.registry().roles.contains_key(n) || super::type_registry::is_builtin_role_name(n)
        };
        match rhs.view() {
            ValueView::ParametricRole {
                base_name,
                type_args,
            } if is_role(base_name.as_str()) => {
                Some((base_name.resolve(), type_args.clone(), true))
            }
            ValueView::Pair(name, boxed) if is_role(name) => {
                if let ValueView::Array(args, ..) = boxed.view() {
                    Some((name.clone(), args.as_ref().clone().into_items(), false))
                } else {
                    None
                }
            }
            ValueView::Package(name) if is_role(name.as_str()) => {
                Some((name.resolve(), Vec::new(), false))
            }
            // A parameterised role that arrives as a bracketed *type object*
            // name rather than a `ParametricRole` view — which is how the
            // built-in parametric roles are represented
            // (`Associative[Int,Int]`, `Positional[Dog]`).
            ValueView::Package(name)
                if Self::parse_parametric_type_name(name.as_str())
                    .is_some_and(|(base, _)| is_role(&base)) =>
            {
                let (base, args) = Self::parse_parametric_type_name(name.as_str())?;
                Some((
                    base,
                    args.iter()
                        .map(|arg| self.type_arg_value_from_name(arg))
                        .collect(),
                    true,
                ))
            }
            // An INDIVIDUAL parametric role (what a `role` declaration
            // expression evaluates to) applies as its group: composition is
            // group-keyed throughout. See `types/role_candidate.rs`.
            ValueView::Package(name) if self.types.role_candidate_group(name.as_str()).is_some() => {
                Some((self.types.role_group_name(name.as_str()), Vec::new(), false))
            }
            ValueView::Str(name) if is_role(name.as_str()) => {
                Some((name.to_string(), Vec::new(), false))
            }
            // A module-scoped role referenced by its short name at runtime
            // (`$a does NamedAttribute` inside `module NameTrait`'s
            // trait_mod:<is>, where the role registered as
            // `NameTrait::NamedAttribute`). Without this, `does` silently
            // degrades to the boolean conformance check and REBINDS the
            // variable to True/False — how JSON::Name's trait corrupted `$a`.
            ValueView::Package(name) => self.resolve_short_role_name(name.as_str()),
            ValueView::Str(name) => self.resolve_short_role_name(name.as_str()),
            _ => None,
        }
    }

    /// Resolve a short role name to its registered (possibly package-qualified)
    /// form: the current package's `{pkg}::{name}` first (the sub executing a
    /// `does` runs with its defining module as the current package), then the
    /// general declared-type resolution. None when neither names a role.
    fn resolve_short_role_name(&self, name: &str) -> Option<(String, Vec<Value>, bool)> {
        let name_sym = Symbol::intern(name);
        if !crate::qualified::is_qualified(name_sym) {
            let qualified =
                crate::qualified::qualified(self.current_package_sym(), name_sym).as_str();
            if self.types.registry().roles.contains_key(qualified) {
                return Some((qualified.to_string(), Vec::new(), false));
            }
        }
        let resolved = self.resolve_declared_type_name(name);
        self.types.registry()
            .roles
            .contains_key(&resolved)
            .then(|| (resolved, Vec::new(), false))
    }

    /// Bind a parameterised role's type parameters to their DEFAULTS, for a
    /// composition that supplied no explicit arguments (`1 does R` where
    /// `role R[$p = 5]`). Rakudo instantiates the role at composition time, so
    /// the defaults are evaluated even when nothing reads them — which is what
    /// makes a default that raises (`role R[$p = fail("boom")]`) reject the
    /// composition with X::Role::Instantiation instead of silently leaving the
    /// parameter unbound.
    ///
    /// Returns `(declared parameter name, value)` pairs; empty when the role
    /// takes no type parameters or they are not all defaulted (an unsatisfiable
    /// parameterisation is left to the candidate search to report).
    ///
    /// This is the mixin-path counterpart of what the class-header path already
    /// does through `resolve_role_candidate` and what `.new` does through
    /// `materialize_default_parametric_role`.
    pub(crate) fn role_default_type_param_bindings(
        &mut self,
        role_name: &str,
    ) -> Result<Vec<(String, Value)>, RuntimeError> {
        let Some(candidates) = self.types.registry().role_candidates.get(role_name).cloned() else {
            return Ok(Vec::new());
        };
        let Some(candidate) = candidates.into_iter().find(|candidate| {
            !candidate.type_param_defs.is_empty()
                && candidate
                    .type_param_defs
                    .iter()
                    .all(|pd| pd.default.is_some() || pd.optional_marker)
        }) else {
            return Ok(Vec::new());
        };
        let sig_names: Vec<String> = candidate
            .type_param_defs
            .iter()
            .map(|pd| pd.name.clone())
            .collect();
        let saved_env = self.env.clone();
        // A default that dies is reported as X::Role::Instantiation below, so
        // no `CATCH` outside sees the raw exception (ADR-19969).
        let bound = self.with_catch_marker(|this| {
            this.bind_role_type_args_values(&candidate.type_param_defs, &sig_names, &[])
        });
        let mut bindings = Vec::new();
        if bound.is_ok() {
            for (i, sig_name) in sig_names.iter().enumerate() {
                // A TYPE-CAPTURE parameter (`role E[::T = Int]`) binds its
                // signature slot under the generated `__type_capture__T` name
                // and the captured type under the bare capture name; the role
                // body reads the latter. Same lookup `materialize_default_
                // parametric_role` performs for the `.new` path.
                let capture = candidate.type_param_defs[i].captured_type_name();
                let declared = candidate.type_params.get(i).unwrap_or(sig_name);
                let bare_sig_name = sig_name.trim_start_matches(['$', '@', '%', '&']);
                // A sigilless parameter bound its term key (ADR-12441).
                let storage = candidate.type_param_defs[i].storage_name();
                let Some(value) = self
                    .env
                    .get(capture.unwrap_or(&storage))
                    .or_else(|| self.env.get(declared))
                    .or_else(|| self.env.get(sig_name))
                    .or_else(|| self.env.get(bare_sig_name))
                    .cloned()
                else {
                    continue;
                };
                // Key by the role's declared parameter spelling (what the role
                // body reads), recording the signature spelling too when they
                // differ — the same convention `bind_role_type_params` uses.
                bindings.push((declared.clone(), value.clone()));
                if declared != sig_name {
                    bindings.push((sig_name.clone(), value));
                }
            }
        }
        self.env = saved_env;
        match bound {
            Ok(_) => Ok(bindings),
            // `fail(...)` in a default is an exception-like signal, not a scope
            // transfer: raku reports it as X::Role::Instantiation wrapping the
            // X::AdHoc, exactly like a plain `die`. Any other control signal
            // (a `return`/`last` escaping the default) travels on untouched.
            Err(err)
                if err.control.is_none()
                    || matches!(err.control, Some(crate::value::Control::Fail)) =>
            {
                Err(RuntimeError::role_instantiation(role_name, err))
            }
            Err(err) => Err(err),
        }
    }

    // Cost: O(r), r = the cost of composing the role (its candidate
    // resolution runs once per mixin, not once per composition step).
    pub(crate) fn compose_role_on_value(
        &mut self,
        left: Value,
        role_name: &str,
        role_args: &[Value],
        is_parameterisation: bool,
    ) -> Result<Value, RuntimeError> {
        self.compose_role_on(left, role_name, role_args, is_parameterisation, true)
    }

    /// [`Self::compose_role_on_value`]; `is_built` unless the object is only
    /// allocated (`nqp::create`), which asks for no `is required` attribute.
    // Cost: as `compose_role_on_value`.
    pub(crate) fn compose_role_on(
        &mut self,
        left: Value,
        role_name: &str,
        role_args: &[Value],
        is_parameterisation: bool,
        is_built: bool,
    ) -> Result<Value, RuntimeError> {
        if !is_parameterisation || role_args.is_empty() {
            self.check_role_mixed_in_bare(&left, role_name)?;
            return self.compose_role_on_value_in_scope(left, role_name, role_args, false, is_built);
        }
        // The mixin, its pun class and the pun's parent composition each
        // resolve `role_name[role_args]`: scope one resolution to this mixin
        // (`TypeState::role_mixin_resolutions`).
        let outer = self.types.role_mixin_resolutions.replace(Vec::new());
        let result = self.compose_role_on_value_in_scope(left, role_name, role_args, true, is_built);
        self.types.role_mixin_resolutions = outer;
        result
    }

    fn compose_role_on_value_in_scope(
        &mut self,
        left: Value,
        role_name: &str,
        role_args: &[Value],
        is_parameterisation: bool,
        is_built: bool,
    ) -> Result<Value, RuntimeError> {
        // Declaring one role name twice with different parameter lists forms a
        // role GROUP, and `registry().roles` holds only ONE `RoleDef` per name --
        // whichever candidate registered last. `class C does Z[Str]` already
        // selects the right member (`resolve_role_candidate_with_args`); the
        // mixin path used the bare lookup, so `1 but Z[Str]` composed the
        // unparameterised `Z` and the parameterised candidate's attributes and
        // methods never existed. Route it through the same resolution, and keep
        // the bare lookup for everything the resolver declines (an unknown name,
        // a builtin role, an initialiser argument rather than a type argument).
        let resolved = if is_parameterisation && !role_args.is_empty() {
            self.resolve_role_candidate_with_args(role_name, Some(role_args))?
        } else {
            None
        };
        // The selected candidate's OWN parameter names: `role W[::T]` and
        // `role W[::T, ::U]` bind different lists, and `role_type_params` records
        // only one of them per name.
        let candidate_type_params = resolved.as_ref().map(|(_, names, _)| names.clone());
        // The candidate's per-parameter VALUES, already bound by name (not by
        // position) via `bind_function_args_values` inside
        // `resolve_role_candidate_with_args` — required for a named type
        // parameter (`role R[Str:D :$v]`), whose value is not `role_args[i]`
        // at all: `role_args` is call-site order, and for `R[:v<hi>]` that
        // order holds one Pair, not the unwrapped `"hi"`. Falls back to the
        // raw `role_args` only when resolution did not run (no candidate
        // list, i.e. a role with a single unconditional definition).
        let resolved_type_arg_values = resolved.as_ref().map(|(_, _, values)| values.clone());
        let mut role = match &resolved {
            Some((role_def, _, _)) => Some(role_def.clone()),
            None => self.types.registry().roles.get(role_name).map(|r| RoleDef::clone(r)),
        };
        // Role type-parameter keys used for composition are normalized
        // (sigil-less), but a declaration expression still reads the spelling
        // from the parameter declaration: `&code` loads `&code`, not `code`.
        // This matters for role attributes such as `has &.code = &code`, whose
        // default runs while a role is mixed into an Attribute by a trait.
        let role_type_param_defs = role.as_ref().and_then(|role_def| {
            self.types.registry()
                .role_candidates
                .get(role_name)
                .and_then(|candidates| {
                    candidates
                        .iter()
                        .find(|candidate| candidate.role_def.role_id == role_def.role_id)
                })
                .map(|candidate| candidate.type_param_defs.clone())
        });
        if role.is_none()
            && !matches!(role_name, "Cool" | "Any" | "Mu")
            && !super::type_registry::is_builtin_role_name(role_name)
            && role_name != crate::runtime::routine_wrapped_role::WRAPPED_ROLE
        {
            return Err(RuntimeError::new(format!("Unknown role: {}", role_name)));
        }

        // A role mixed in without arguments is instantiated at its defaults,
        // which its body reads too. A default that raises rejects the
        // composition right here.
        let default_bindings = if role.is_some() && (!is_parameterisation || role_args.is_empty()) {
            self.role_default_type_param_bindings(role_name)?
        } else {
            Vec::new()
        };

        // Mixing a role into a value is a composition, so the role's
        // non-declaration body runs — once per composed parameterisation, like
        // Rakudo (which memoises the resulting `Int+{R}` type). This is what
        // makes a guard in the body reject a bad parameterisation:
        //
        //     role Guarded[::T] { die unless T.REPR eq 'CStruct' }
        //     my $o = 5 but Guarded[Ordinary];   # X::Role::Instantiation
        //
        // A parameterised role goes through the pun class so the body sees its
        // type parameters bound; a plain one only needs the body run, and
        // punning it to a class here would change what `R.HOW` reports.
        // The class whose statics hold the body's lexicals, for a role with
        // arguments.
        let mut body_home: Option<String> = None;
        // The package that holds them for a plain role, when an earlier
        // composition with another type took the role's own.
        let mut mixin_home: Option<Symbol> = None;
        if role.is_some() {
            if !role_args.is_empty()
                && self
                    .types.registry()
                    .role_type_params
                    .get(role_name)
                    .is_some_and(|params| !params.is_empty())
            {
                // The pun is composed here only so the role body runs with its
                // parameters bound. A method the role requires (`method
                // signature {...}`) is the VALUE's to provide, which
                // `check_role_set` checks against
                // the value (`&f but Fuzzed[:returns(Int)]`: a Sub has
                // `signature`). The pun class, a class doing only the role,
                // never has it, so its own requirement failure is not this
                // mixin's: rakudo raises it only when the pun is used
                // (`P[Int].new`). Test::Fuzz's `Fuzzed[...]` role.
                match self.ensure_parametric_role_pun_class(role_name, role_args) {
                    Ok(pun) => {
                        // A default in a block of the body reads the run of
                        // the body for these arguments.
                        if let Some(role) = &mut role
                            && let Some(class) =
                                pun.as_ref().and_then(|pun| self.types.registry().classes.get(pun).cloned())
                        {
                            for own in &mut role.attributes {
                                if let Some(bound) = class
                                    .attributes
                                    .iter()
                                    .find(|a| a.name == own.name && a.sigil == own.sigil)
                                {
                                    own.default.clone_from(&bound.default);
                                    own.captured_env.clone_from(&bound.captured_env);
                                }
                            }
                        }
                        body_home = pun;
                    }
                    Err(err) if err.is_role_stub_unimplemented() => {}
                    Err(err) => return Err(err),
                }
            } else {
                // The memo key must include the value's base type, not just
                // the role: Rakudo's memoized composed type is `Int+{R}` vs
                // `Str+{R}` — two DIFFERENT anonymous types — so `1 but R`
                // and `"x" but R` each run R's deferred body once (verified
                // against `raku`; see the case table in
                // news/2026-08/role-composition-memo-key-raku-case-table.md).
                // A role-only key would wrongly treat the second value's
                // composition as already done just because some earlier,
                // unrelated base type already composed the same role.
                let base_type = crate::value::types::what_type_name(&left);
                let body_key = format!("mixin:{base_type}:{role_name}");
                let mixin_type = Symbol::intern(&format!("{base_type}+{{{role_name}}}"));
                // Probe before writing: the registry is world state, and a
                // write publishes a new version (copying it while another
                // thread holds a snapshot), so `1 but R` in a loop must not
                // write once the body has run (ADR-17216 slice 2b).
                if !self.types.registry().composed_role_bodies.contains(&body_key)
                    && self.types.registry_mut().composed_role_bodies.insert(body_key)
                {
                    let (ops, decl_file) = role
                        .as_ref()
                        .map(|r| (r.deferred_body.clone(), r.decl_file.clone()))
                        .unwrap_or_default();
                    // Record what the bodies declare as the role's own
                    // package lexicals, as `run_pun_role_bodies` does: left
                    // only in the live env, a body `my %h` is lost as soon as
                    // the frame that happened to perform the first `does`
                    // returns (a class trait's `$class.HOW does R` during
                    // class registration -- Staticish's `my %bypass`), and
                    // every later call of a mixed-in method reads it empty.
                    let mut declared: HashSet<String> = HashSet::new();
                    crate::runtime::registration_class_augment::collect_role_body_declared_names(&ops, &mut declared);
                    // `::?CLASS` in the body is the type being composed, which
                    // has only its parent's methods yet: the value's base type
                    // (`my &AT-KEY := ::?CLASS.^find_method('AT-KEY')` in a
                    // role mixed into a Hash is `Hash`'s, not the role's own).
                    let saved_constants = self.save_role_body_constant_bindings(&ops);
                    // Each run of the body has variables of its own: a cell the
                    // env holds from an earlier one, or from the caller, is
                    // set aside.
                    let mut outer_vars = self.set_aside_env_names(&declared);
                    for (name, value) in &default_bindings {
                        for key in role_param_spellings(name, role_type_param_defs.as_deref()) {
                            outer_vars.push((key.clone(), self.env.get(&key).cloned()));
                            self.env.insert(key, value.clone());
                        }
                    }
                    // The first mixin type uses the role's own package.
                    let first = declared.is_empty()
                        || self
                            .types
                            .registry_mut()
                            .composed_role_bodies
                            .insert(format!("mixin-first:{role_name}"));
                    let first_statics = if first {
                        Vec::new()
                    } else {
                        self.set_aside_role_statics(role_name, &ops, &declared)
                    };
                    let class_scope = self.begin_class_scope(Symbol::intern(&base_type));
                    let held_defaults = self.types.nested_role_defaults.replace(Vec::new());
                    let body_result = self
                        .run_role_body_for_composition(
                            role_name,
                            role_name,
                            &ops,
                            decl_file.as_deref(),
                        )
                        .and_then(|()| {
                            // An ancestor's body keeps its own (below).
                            let later = role.as_ref().filter(|_| !first).map(|role| (mixin_type, role));
                            self.keep_mixin_body_lexicals(role_name, later, &declared)?;
                            let (names, values): (Vec<String>, Vec<Value>) =
                                default_bindings.iter().cloned().unzip();
                            let arguments = role
                                .as_ref()
                                .map(|role| role.arguments_of_ancestors(&names, &values))
                                .unwrap_or_default();
                            self.run_composed_role_ancestor_bodies(
                                role_name, role_name, &Default::default(), &arguments,
                            )
                        });
                    self.give_role_its_nested_defaults(role_name, role.as_mut(), held_defaults);
                    self.end_scoped_fixtures(class_scope);
                    self.put_back_role_statics(role_name, first_statics);
                    for (name, prior) in outer_vars.into_iter().rev() {
                        crate::runtime::registration_class_compose_body::restore_env_entry(
                            &mut self.env,
                            &name,
                            prior,
                        );
                    }
                    body_result?;
                    self.restore_role_body_constant_bindings(saved_constants);
                    self.run_role_body_block(
                        role_name,
                        Value::package(Symbol::intern(&base_type)),
                    )?;
                }
                mixin_home = self
                    .types
                    .role_body_scope(mixin_type, Symbol::intern(role_name))
                    .map(|_| mixin_type);
            }
        }

        let role_key = MetaNs::Role.owned_key_for_str(role_name);
        // A role the value already does is composed again as a layer of its
        // own around it (`Int+{R}+{R}`), with fresh attributes, as rakudo
        // does (#20004); any other role joins the value's composition.
        let (inner, mut mixins) = match left.view() {
            ValueView::Mixin(_, existing) if existing.contains_key(&role_key) => {
                (left, ValueMap::default().into())
            }
            ValueView::Mixin(inner, existing) => (inner.as_ref().clone(), (**existing).clone()),
            _ => (left, ValueMap::default().into()),
        };
        mixins.insert(role_key, Value::TRUE);
        if let Some(home) = mixin_home {
            mixins.insert(
                MetaNs::RoleBodyHome.owned_key_for_str(role_name),
                Value::package(home),
            );
        }
        // A monotonic application-order stamp: Rakudo resolves a method-name
        // collision between two mixed-in roles by later-wins precedence
        // (`(0 but A) but B).m` answers from B), not alphabetically. The
        // mixin map has no inherent order, so record one at the point of
        // application; `dispatch_mixin_method_call` / `mixin_chain` sort by
        // this instead of by name. See
        // todo/tickets/mixin-role-order-not-tracked.md.
        mixins.insert(
            MetaNs::RoleSeq.owned_key_for_str(role_name),
            Value::int(crate::value::next_instance_id() as i64),
        );
        // The role's type parameters, bound to the values this composition
        // supplies (or to their declared defaults). Recorded in the mixin map
        // for dispatch-time constraint resolution, and injected into the env
        // below so an attribute default may reference one.
        let mut param_bindings: Vec<(String, Value)> = Vec::new();
        // Store the type arguments so that `.does(Role[args])` can check them.
        // ONLY for the bracketed spelling: `R(42)` initialises an attribute and
        // its argument is not a type argument (see `extract_role_application`).
        // Recording every argument here stamped the argument's TYPE into the
        // name of every attribute-initialised mixin (`Int+{R[Int]}` for
        // `1 but R(42)`) and -- because the ADR-0060 composition key includes
        // the type arguments -- also made
        // `(1 but R(2)).WHAT =:= (1 but R(3)).WHAT` False.
        if is_parameterisation && !role_args.is_empty() {
            mixins.insert(
                MetaNs::RoleTypeargs.owned_key_for_str(role_name),
                Value::array(role_args.to_vec()),
            );
            // Store per-parameter bindings so that methods with type-parameterized
            // constraints (e.g. `method hi(vartype $foo)`) can resolve the type
            // variables during dispatch.
            let param_names = candidate_type_params.clone().unwrap_or_else(|| {
                self.types.registry()
                    .role_type_params
                    .get(role_name)
                    .cloned()
                    .unwrap_or_default()
            });
            // `resolved_type_arg_values` (name-bound) when a candidate was
            // resolved; `role_args` (call-site order) only as a fallback for
            // the no-candidate-list case, where every parameter is positional
            // by construction and the order already matches.
            let type_arg_values = resolved_type_arg_values.as_deref().unwrap_or(role_args);
            for (param_name, type_arg) in param_names.iter().zip(type_arg_values.iter()) {
                mixins.insert(
                    MetaNs::RoleParam.owned_key_for_str(param_name),
                    type_arg.clone(),
                );
                param_bindings.push((param_name.clone(), type_arg.clone()));
            }
            // `@x`, and the variable of a `::T $x`, are read by that spelling.
            if let Some(role) = &role {
                for (name, value) in self.role_parameter_variables(
                    role_name,
                    role.role_id,
                    &param_names,
                    type_arg_values,
                )? {
                    mixins.insert(MetaNs::RoleParam.owned_key_for_str(&name), value.clone());
                    param_bindings.push((name, value));
                }
            }
        } else if role.is_some() {
            // No explicit arguments: instantiate the role at its defaults. The
            // composed name stays the unparameterised `Int+{R}` (raku agrees),
            // but the parameters ARE bound.
            for (param_name, value) in default_bindings {
                mixins.insert(
                    MetaNs::RoleParam.owned_key_for_str(&param_name),
                    value.clone(),
                );
                param_bindings.push((param_name, value));
            }
            // `role_name` may itself be a non-parametric role that composed a
            // parametric one (`role Kg does U["g"] {}`): `role_body_does_decl`
            // records that binding under "Kg" in
            // `registry.class_role_param_bindings`, since there is no class to
            // key it by here. Without inheriting it, `5 does Kg` never sees
            // U's parametric attribute default (#9834) -- `class D does Kg {}`
            // has the analogous fix in `compose_role_into_class`.
            if let Some(inherited) = self
                .types.registry()
                .class_role_param_bindings
                .get(role_name)
                .cloned()
            {
                for (param_name, value) in inherited {
                    if !param_bindings.iter().any(|(k, _)| *k == param_name) {
                        mixins.insert(
                            MetaNs::RoleParam.owned_key_for_str(&param_name),
                            value.clone(),
                        );
                        param_bindings.push((param_name, value));
                    }
                }
            }
        }
        // Store the role's unique ID so that different lexical roles with the
        // same name (e.g. two `my role A { }` in different scopes) produce
        // distinct mixin maps, making `===` return False for values mixed with
        // different role instances.
        // The SELECTED candidate's id, not the name's last-registered one --
        // `1 but Z[Str]` and `1 but Z` are different compositions and `===`
        // must see that.
        let role_id = role.as_ref().map_or(0, |r| r.role_id);
        if role_id != 0 {
            mixins.insert(
                MetaNs::RoleId.owned_key_for_str(role_name),
                Value::int(role_id as i64),
            );
        }

        if let Some(role) = role {
            // Supplying an initialization value (`$x but R(v)`) is only legal
            // when the role has exactly one public attribute. Type parameters
            // (`R[T]`) are not initialization values, so skip the check for the
            // bracketed spelling.
            if !role_args.is_empty() && !is_parameterisation {
                let public_attr_count =
                    role.attributes.iter().filter(|attr| attr.is_public).count();
                if public_attr_count != 1 {
                    return Err(RuntimeError::role_initialization(role_name));
                }
            }
            // Temporarily merge captured environment from the role definition
            // so that attribute defaults can reference closure variables, and
            // bind the role's own type parameters so a default may reference
            // one: `role R[$v] { has $.attr = $v }` composed as `R[42]` must
            // evaluate `$v` to 42, and `role R[$v = 7] { ... }` composed bare
            // must evaluate it to 7. Before the parameterisation/initialisation
            // split above, `R[42]` reached the attribute through the
            // initialiser path by accident and never needed the binding; the
            // defaulted spelling had no path at all.
            // The names a default finds before those around the role.
            let mut nearer: Vec<String> = Vec::new();
            let saved_env = if role.captured_env.is_some() || !param_bindings.is_empty() {
                let saved = self.env.clone();
                if let Some(captured) = &role.captured_env {
                    for (k, v) in captured.iter() {
                        if !self.env.contains_key_sym(*k) {
                            self.env.insert_sym(*k, v.clone());
                        }
                    }
                }
                for (name, value) in &param_bindings {
                    for key in role_param_spellings(name, role_type_param_defs.as_deref()) {
                        nearer.push(key.clone());
                        self.env.insert(key, value.clone());
                    }
                }
                Some(saved)
            } else {
                None
            };
            // Attribute defaults are evaluated as methods on the value being
            // composed.  The composition can happen inside another method
            // (for example a custom HOW's trait handler), where `self` in the
            // interpreter environment is still that method's invocant.  Keep
            // that invocant from leaking into a default such as
            // `has $.flag = self.type ~~ Positional`; on a type-object
            // invocant it otherwise produces the misleading "Cannot look up
            // attributes in ... type object" error.  The partial mixin already
            // contains the role markers and parameter bindings, so it also
            // lets a default refer to an earlier role attribute.
            let mut saved_attr_env = Vec::new();
            // Private attribute reads in a declaration-time default use the
            // same env bridge as BUILD/TWEAK.  Seed the attributes that have
            // not reached their real value yet so `$!previous // fallback`
            // sees Raku's normal uninitialized attribute value rather than
            // the composing method's attribute namespace.
            for attr in &role.attributes {
                let key = attr_env_key(attr.sigil, &attr.name);
                saved_attr_env.push((key.clone(), self.env.get(&key).cloned()));
                if !self.env.contains_key(&key) {
                    let seed = match attr.sigil {
                        '@' => Value::real_array(Vec::new()),
                        '%' => Value::hash_with_data(Value::hash_arc(ValueMap::default())),
                        _ => Value::package(crate::symbol::wk::any()),
                    };
                    self.env.insert(key, seed);
                }
            }
            // A default reads the role body's own lexicals and types. The body
            // ran at the first composition of this kind, whose frame may be
            // gone (a routine, an `EVAL`): they are kept under the role.
            let mut saved_statics = Vec::new();
            if role.attributes.iter().any(|attr| attr.default.is_some()) {
                self.inject_class_body_statics_saving(role_name, &mut saved_statics);
                if let Some(home) = mixin_home
                    && let Some(scope) = self.types.role_body_scope(home, Symbol::intern(role_name))
                {
                    self.inject_class_body_statics_saving(scope.as_str(), &mut saved_statics);
                }
                if let Some(home) = &body_home {
                    self.inject_class_body_statics_saving(home, &mut saved_statics);
                }
            }
            nearer.extend(saved_statics.iter().map(|(key, _)| key.as_str().to_string()));
            let nearer: crate::runtime::registration_role_arguments::RoleArguments =
                std::sync::Arc::new(
                    nearer
                        .into_iter()
                        .filter_map(|key| {
                            let value = self.env.get(&key).cloned()?;
                            Some((key, value))
                        })
                        .collect(),
                );
            let mixed = Value::mixin_with_state(inner.clone(), mixins.clone());
            let mixin_class = Symbol::intern(&crate::value::types::what_type_name(&mixed));
            let fixtures_mark =
                self.push_scoped_fixtures(crate::value::frame_fixtures::FrameFixtures {
                    invocant: Some(mixed),
                    class: Some(Value::package(mixin_class)),
                    role: Some(Symbol::intern(role_name)),
                });
            let of_type_object = is_type_object_role_mixin(&Value::mixin_with_state(
                inner.clone(),
                mixins.clone(),
            ));
            let mut refused = if of_type_object || !is_built {
                None
            } else {
                role.missing_required_attribute(|attr| {
                    attr.is_public && !is_parameterisation && !role_args.is_empty()
                })
            };
            for attr in role.attributes.iter().filter(|_| refused.is_none()) {
                let attr_name = &attr.name;
                // An object of the type runs the defaults when it is built.
                // One that was only allocated runs none.
                let default_expr = if of_type_object || !is_built {
                    &None
                } else {
                    &attr.default
                };
                let sigil = &attr.sigil;
                let supplied = role_args
                    .first()
                    .filter(|_| !is_parameterisation && attr.is_public);
                let value = if let Some(arg) = supplied {
                    // Only the `R(v)` spelling initialises an attribute, the
                    // role's one public one; on `role Q[::T] { has $.y }`,
                    // `Q[Str]` binds the type parameter and leaves `$.y` at its
                    // default (raku: `(1 but Q[Str]).y` is `Any`, not `Str`).
                    match self.role_supplied_attr_value(role_name, attr, Some(&mixins), arg) {
                        Ok(value) => value,
                        Err(e) => {
                            refused = Some(e);
                            break;
                        }
                    }
                } else if let Some(default_arg) = default_expr {
                    // The names around the role are those of its declaration,
                    // not of the frame that mixes it in.
                    let constraint = mixed_in_constraint(attr, Some(&mixins));
                    let unset = self.unset_attr_value(*sigil, constraint.as_deref());
                    // The default of an attribute of a role that this one does
                    // reads the variables of that role's body.
                    let declaring = attr.declaring_package.filter(|role| role.as_str() != role_name);
                    let mut declaring_statics = Vec::new();
                    if let Some(scope) = declaring.and_then(|declaring| {
                        self.types.role_body_scope(Symbol::intern(role_name), declaring)
                    }) {
                        self.inject_class_body_statics_saving(scope.as_str(), &mut declaring_statics);
                    }
                    let nearest = if declaring_statics.is_empty() {
                        nearer.clone()
                    } else {
                        let mut names = nearer.as_ref().clone();
                        for (key, _) in &declaring_statics {
                            names.retain(|(name, _)| name != key.as_str());
                            if let Some(value) = self.env.get_sym(*key).cloned() {
                                names.push((key.as_str().to_string(), value));
                            }
                        }
                        std::sync::Arc::new(names)
                    };
                    // It calls the routines of the body by their bare names.
                    let saved_package = self.current_package();
                    self.set_current_package(
                        declaring.map_or(role_name, |role| role.as_str()).to_string(),
                    );
                    let raw = self.with_attr_topic(unset, |interp| {
                        interp.eval_decl_trait_arg_with_captured_env(
                            default_arg,
                            attr.captured_env.as_ref(),
                            Some(&nearest),
                        )
                    });
                    self.set_current_package(saved_package);
                    self.restore_class_body_statics(declaring_statics.into_iter());
                    let raw = match raw {
                        Ok(raw) => raw,
                        Err(e) => {
                            refused = Some(e);
                            break;
                        }
                    };
                    if matches!(sigil, '@' | '%') {
                        let raw = raw.detach_shared_container();
                        match self.role_default_container(role_name, attr, constraint, raw) {
                            Ok(value) => value,
                            Err(e) => {
                                refused = Some(e);
                                break;
                            }
                        }
                    } else {
                        match self.role_scalar_default(role_name, attr, constraint.as_deref(), raw) {
                            Ok(value) => value,
                            Err(e) => {
                                refused = Some(e);
                                break;
                            }
                        }
                    }
                } else if !is_built && !of_type_object && !matches!(sigil, '@' | '%') {
                    let constraint = mixed_in_constraint(attr, Some(&mixins));
                    self.role_attr_cell_default(role_name, attr_name)
                        .unwrap_or_else(|| self.unset_attr_value(*sigil, constraint.as_deref()))
                } else {
                    // Default value based on sigil: @ -> [], % -> {}, $ -> the
                    // type object. An uninitialised scalar attribute is `Any`
                    // in raku (`(1 but role { has $.x }).x` is `Any`, not
                    // `Nil`), narrowed to the declared type by the accessor for
                    // a typed `has Int $.x`.
                    let empty = match sigil {
                        '@' => Value::real_array(Vec::new()),
                        '%' => Value::hash_with_data(Value::hash_arc(ValueMap::default())),
                        _ => Value::package(crate::symbol::wk::any()),
                    };
                    // A typed container attribute (`has T @!v`, `has Int %!h`)
                    // carries its element type, with a role type parameter
                    // resolved through the mixin's bindings, so an unset slot
                    // reads as the type object like an instance attribute.
                    match (sigil, attr.type_constraint.as_deref()) {
                        ('@' | '%', Some(tc)) => {
                            let param_key = MetaNs::RoleParam.owned_key_for_str(tc);
                            let resolved = match mixins.get(&param_key).map(Value::view) {
                                Some(ValueView::Package(name)) => name.resolve(),
                                _ => tc.to_string(),
                            };
                            let (value_type, key_type) = if *sigil == '%' {
                                let (v, k) = crate::runtime::types::split_object_hash_constraint(
                                    &resolved,
                                );
                                (v.to_string(), k.map(str::to_string))
                            } else {
                                (resolved, None)
                            };
                            self.tag_container_metadata(
                                empty,
                                crate::runtime::ContainerTypeInfo {
                                    value_type,
                                    key_type,
                                    declared_type: None,
                                },
                            )
                        }
                        _ => empty,
                    }
                };
                let value = self.with_role_element_default(role_name, attr, value);
                mixins.insert(MetaNs::Attr.owned_key_for_str(attr_name), value);
                self.env.insert(
                    attr_env_key(*sigil, attr_name),
                    mixins
                        .get(&MetaNs::Attr.owned_key_for_str(attr_name))
                        .cloned()
                        .unwrap_or_else(|| Value::package(crate::symbol::wk::any())),
                );
                // Later role-attribute defaults may call an accessor for an
                // earlier attribute (`has $.builder = "build_" ~ self.base-name`).
                // Keep the declaration-time invocant in sync with the mixin
                // map as each attribute is seeded, rather than leaving it on
                // the snapshot created before the loop.
                self.set_scoped_invocant(Value::mixin_with_state(inner.clone(), mixins.clone()));
            }
            self.end_scoped_fixtures(fixtures_mark);
            self.restore_class_body_statics(saved_statics.into_iter());
            for (key, old_value) in saved_attr_env {
                match old_value {
                    Some(value) => {
                        self.env.insert(key, value);
                    }
                    None => {
                        self.env.remove(&key);
                    }
                }
            }
            if let Some(saved) = saved_env {
                self.env = saved;
            }
            if let Some(refused) = refused {
                return Err(refused);
            }
        }

        Ok(Value::mixin_with_state(inner, mixins))
    }

    /// Call BUILD and TWEAK submethods from a role after mixin composition.
    /// In Raku 6.e, when `$obj does Role` or `$obj but Role`, the BUILD and
    /// TWEAK submethods of the role are invoked on the resulting object.
    fn call_role_build_submethods(
        &mut self,
        target: Value,
        role_name: &str,
    ) -> Result<Value, RuntimeError> {
        let role = match self.types.registry().roles.get(role_name).cloned() {
            Some(r) => r,
            None => return Ok(target),
        };
        let mut current_target = target;
        // Run BUILD first, then TWEAK (same order as class construction)
        for submethod_name in &["BUILD", "TWEAK"] {
            let methods = role.methods.get(submethod_name).cloned();
            if let Some(overloads) = methods {
                for def in overloads {
                    // is_my is set to true for submethods in role method registration
                    if def.is_my {
                        current_target =
                            self.run_role_submethod(current_target, role_name, &role, &def)?;
                        break;
                    }
                }
            }
        }
        Ok(current_target)
    }

    /// Run a single BUILD or TWEAK submethod from a role on a mixin value,
    /// properly propagating attribute modifications back to the mixin map.
    fn run_role_submethod(
        &mut self,
        target: Value,
        role_name: &str,
        role: &RoleDef,
        def: &crate::runtime::MethodDef,
    ) -> Result<Value, RuntimeError> {
        // Temporarily merge the role's captured environment so that
        // closure variables from the role definition scope are accessible
        // and modifications propagate back to the original scope.
        if let Some(captured) = &role.captured_env {
            for (k, v) in captured.iter() {
                if !self.env.contains_key_sym(*k) {
                    self.env.insert_sym(*k, v.clone());
                }
            }
        }
        // Set up private attribute env vars from mixin attributes so that
        // `$!foo = 42` / `@!bar.push(...)` / `%!baz<k> = v` work inside
        // BUILD/TWEAK. The env key must carry the attribute's sigil prefix
        // (`!foo`, `@!bar`, `%!baz`) to match what the compiled/interpreted
        // body actually reads/writes — a scalar-only key silently no-ops
        // array/hash attribute mutations (`@!attr`/`%!attr` resolve through
        // the sigil-prefixed key, never seeded by a bare `"!attr"` write).
        let attr_names: Vec<(String, char)> = role
            .attributes
            .iter()
            .map(|attr| (attr.name.clone(), attr.sigil))
            .collect();
        if let ValueView::Mixin(_, mixins) = target.view() {
            for (attr_name, sigil) in &attr_names {
                let key = MetaNs::Attr.owned_key_for_str(attr_name);
                if let Some(val) = mixins
                    .role_attribute(role_name, attr_name)
                    .or_else(|| mixins.get(&key).cloned())
                {
                    self.env
                        .insert(attr_env_key(*sigil, attr_name), val.clone());
                }
            }
        }
        // Seed the role's own type/value parameter(s) (`role RP[$v] { ... }`)
        // into env so a BUILD/TWEAK submethod reading `$v` sees the argument
        // actually supplied to `does`/`but`, not (Any). `compose_role_on_value`
        // already stored each binding on the target's own mixin map under
        // `__mutsu_role_param__{name}` (there is no class to key
        // `class_role_param_bindings` by here — this composition targets a
        // plain, non-Instance value). See
        // todo/tickets/role-submethod-runtime-does-parameterized-value.md.
        let role_param_names = self
            .types.registry()
            .role_type_params
            .get(role_name)
            .cloned()
            .unwrap_or_default();
        let mut saved_role_params: Vec<(String, Option<Value>)> = Vec::new();
        if !role_param_names.is_empty()
            && let ValueView::Mixin(_, mixins) = target.view()
        {
            for param_name in &role_param_names {
                let key = MetaNs::RoleParam.owned_key_for_str(param_name);
                if let Some(val) = mixins.get(&key) {
                    saved_role_params.push((param_name.clone(), self.env.get(param_name).cloned()));
                    self.env.insert(param_name.clone(), val.clone());
                }
            }
        }
        // Set self for the body: `run_nested` seeds the compiled body's `self`
        // slot from the frame record.
        let fixtures_mark = self.begin_scoped_invocant(target.clone());
        // Execute the body directly in current scope so closure variable
        // mutations propagate to the outer scope. `$!attr` reads/writes
        // inside the compiled body resolve to `GetLocal`/`SetLocal` ops on a
        // slot named `"!attr"` (ADR-0019 D8-3). For a Mixin over a non-Instance
        // value, the role-owned attribute cell is the authoritative storage;
        // the locals<->env bridge that `run_nested` performs at entry/exit is
        // retained for the role-body execution path and copied back to that
        // cell below. Run D8-1's precompiled chunk when
        // available instead of re-parsing/re-compiling `def.body` on every
        // composition; a method not yet compiled (e.g. installed via a
        // meta-programming hook) falls back to the raw-AST carrier.
        if let Some(cc) = &def.compiled_code {
            let empty_fns = crate::opcode::CompiledFns::default();
            let fns_ref = def.compiled_fns.as_deref().unwrap_or(&empty_fns);
            // A `return` ends the submethod, as it does when the role is
            // composed into a class; it is not an error of the composition.
            // One an outer `CATCH` raised at the throw site inside the body
            // (ADR-19969) returns from that handler's routine instead, and
            // passes on (#20090).
            if let Err(e) = self.run_compiled_block_raw(cc, fns_ref)
                && !ends_role_submethod(&e)
            {
                self.end_scoped_fixtures(fixtures_mark);
                return Err(e);
            }
        } else if let Err(e) = self.eval_block_value(&def.body)
            && !ends_role_submethod(&e)
        {
            self.end_scoped_fixtures(fixtures_mark);
            return Err(e);
        }
        // Read back modified attribute values from env into the mixin map
        let updated_target = if let ValueView::Mixin(inner, existing_mixins) = target.view() {
            let mut mixins = (**existing_mixins).clone();
            for (attr_name, sigil) in &attr_names {
                let env_key = attr_env_key(*sigil, attr_name);
                if let Some(val) = self.env.get(&env_key) {
                    mixins.set_role_attribute(role_name, attr_name, val.clone());
                    mixins.insert(MetaNs::Attr.owned_key_for_str(attr_name), val.clone());
                }
            }
            // Clean up env vars
            for (attr_name, sigil) in &attr_names {
                self.env.remove(&attr_env_key(*sigil, attr_name));
            }
            Value::mixin_with_state((**inner).clone(), mixins)
        } else {
            target
        };
        self.end_scoped_fixtures(fixtures_mark);
        // Restore any outer binding the role's own params seeding shadowed.
        for (param_name, prev) in saved_role_params {
            match prev {
                Some(v) => self.env.insert(param_name, v),
                None => self.env.remove(&param_name),
            };
        }
        Ok(updated_target)
    }
}

// Cost: O(m), m = mixin layers.
fn is_type_object_role_mixin(value: &Value) -> bool {
    crate::vm::vm_type_object_attributes::is_mixed_in_type_object(value)
}

fn var_target_name_from_value(value: &Value) -> Option<String> {
    match value.view() {
        ValueView::Mixin(inner, _) => var_target_name_from_value(inner),
        ValueView::Instance { attributes, .. } => {
            match attributes
                .as_map()
                .get("__mutsu_var_target")
                .map(|v| v.view())
            {
                Some(ValueView::Str(name)) => Some(name.to_string()),
                _ => None,
            }
        }
        _ => None,
    }
}

/// The private-attribute env key a compiled/interpreted body actually reads
/// and writes for `$!attr`/`@!attr`/`%!attr`, keyed by the attribute's
/// declared sigil. A scalar attribute's key has no sigil prefix (`"!attr"`);
/// array/hash attributes carry their sigil (`"@!attr"`/`"%!attr"`).
fn attr_env_key(sigil: char, attr_name: &str) -> String {
    if sigil == '$' {
        format!("!{attr_name}")
    } else {
        format!("{sigil}!{attr_name}")
    }
}


/// Whether `err` is the role submethod's own `return`, which ends the
/// submethod: not a `return` an outer `CATCH` raised while handling an
/// exception thrown inside it, which belongs to that handler's routine
/// (`RuntimeError::is_outer_catch_return`).
// Cost: O(1).
fn ends_role_submethod(err: &RuntimeError) -> bool {
    err.is_return() && !err.is_outer_catch_return()
}

impl crate::runtime::type_state::TypeState {
    /// Stamp every role composed by ONE `but`/`does` application with a shared
    /// group id (`__mutsu_role_group__{name}`).
    ///
    /// raku brackets the name by application, not by role: `1 but (R1, R2)` is
    /// `Int+{R1,R2}` while `(1 but R1) but R2` is `Int+{R1}+{R2}`, and the two
    /// are different types (`=:=` is False). The per-role
    /// `__mutsu_role_seq__` stamp cannot tell them apart -- both give R1 and R2
    /// consecutive stamps -- so the grouping is recorded separately. Only
    /// stamped when absent, mirroring the seq marker, so a rebuilt mixin map
    /// keeps the grouping it was first given.
    pub(crate) fn stamp_role_application_group(
        &mut self,
        value: Value,
        role_names: &[String],
    ) -> Value {
        if role_names.is_empty() {
            return value;
        }
        let ValueView::Mixin(inner, existing) = value.view() else {
            return value;
        };
        let mut mixins = (**existing).clone();
        // The members of one `but (R1, R2)` (`eval_does_values_list`) share
        // the group it opened.
        let group = match self.open_role_group {
            Some(g) => g,
            None => crate::value::next_instance_id() as i64,
        };
        for name in role_names {
            mixins
                .entry(MetaNs::RoleGroup.owned_key_for_str(name))
                .or_insert_with(|| Value::int(group));
        }
        Value::mixin_with_state(inner.as_ref().clone(), mixins)
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn role_def_for_mixin_role(
        &self,
        mixins: &crate::value::MixinOverrides,
        role_name: &str,
    ) -> Option<RoleDef> {
        let role_id = mixins
            .get(MetaNs::RoleId.str_key_for_str(role_name))
            .and_then(|value| match value.view() {
                ValueView::Int(id) if id != 0 => Some(id as u64),
                _ => None,
            });
        if let Some(role_id) = role_id
            && let Some(candidate) =
                self.registry()
                    .role_candidates
                    .get(role_name)
                    .and_then(|candidates| {
                        candidates
                            .iter()
                            .find(|candidate| candidate.role_def.role_id == role_id)
                    })
        {
            return Some(candidate.role_def.clone());
        }
        self.registry().roles.get(role_name).map(|r| RoleDef::clone(r))
    }

    /// Whether the role `role_name` composed into `mixins` declares the
    /// attribute `attr` (bare name, no twigil), looked up as
    /// [`Self::role_def_for_mixin_role`] does but without cloning the def.
    // Cost: O(c + a), c = candidates of the role name, a = its attributes.
    pub(crate) fn mixin_role_declares_attr(
        &self,
        mixins: &crate::value::MixinOverrides,
        role_name: &str,
        attr: &str,
    ) -> bool {
        self.mixin_role_satisfies(mixins, role_name, |role| {
            role.attributes.iter().any(|a| a.name == attr)
        })
    }

    /// Whether `test` holds for the `RoleDef` of the role `role_name`
    /// composed into `mixins`: the candidate the mixin recorded (a role
    /// group's parametric `R[...]` rather than its plain `R`), else the role
    /// registered under the name. Looked up as
    /// [`Self::role_def_for_mixin_role`] does, without cloning the def.
    // Cost: O(c) plus `test`'s, c = candidates of the role name.
    pub(crate) fn mixin_role_satisfies(
        &self,
        mixins: &crate::value::MixinOverrides,
        role_name: &str,
        test: impl Fn(&RoleDef) -> bool,
    ) -> bool {
        self.with_mixin_role_def(mixins, role_name, test)
            .unwrap_or(false)
    }

    /// Run `f` on the `RoleDef` of `role_name` composed into `mixins`, looked
    /// up as [`Self::role_def_for_mixin_role`] does, but borrowed: that lookup
    /// cloned the whole def (every method) on each call, ~19k Ir per CArray
    /// element store (#16215). `None` when the role is not registered.
    // Cost: O(c) plus `f`'s, c = candidates of the role name.
    pub(crate) fn with_mixin_role_def<R>(
        &self,
        mixins: &crate::value::MixinOverrides,
        role_name: &str,
        f: impl FnOnce(&RoleDef) -> R,
    ) -> Option<R> {
        let role_id = mixins
            .get(MetaNs::RoleId.str_key_for_str(role_name))
            .and_then(|value| match value.view() {
                ValueView::Int(id) if id != 0 => Some(id as u64),
                _ => None,
            });
        let registry = self.registry();
        if let Some(role_id) = role_id
            && let Some(candidate) = registry.role_candidates.get(role_name).and_then(|cs| {
                cs.iter()
                    .find(|candidate| candidate.role_def.role_id == role_id)
            })
        {
            return Some(f(&candidate.role_def));
        }
        registry.roles.get(role_name).map(|r| f(r))
    }

    pub(crate) fn delegated_role_attr_key_from_mixins(
        &self,
        mixins: &crate::value::MixinOverrides,
        method_name: &str,
    ) -> Option<String> {
        for role_name in mixins
            .keys()
            .filter_map(|key| key.strip_prefix("__mutsu_role__"))
        {
            let found = self.with_mixin_role_def(mixins, role_name, |role| {
                role.methods.get(method_name).and_then(|method_defs| {
                    method_defs.iter().find_map(|method_def| {
                        let (attr_var_name, target_method) = method_def.delegation.as_ref()?;
                        (!attr_var_name.starts_with('&') && target_method == method_name)
                            .then(|| attr_var_name.trim_start_matches(['.', '!']).to_string())
                    })
                })
            });
            if let Some(Some(attr_name)) = found {
                return Some(MetaNs::Attr.owned_key_for_str(&attr_name));
            }
        }
        None
    }

    /// Return the live role attribute used by a `handles` delegation method.
    /// The `__mutsu_attr__*` entry is only a construction seed; reads must use
    /// the owner-qualified role cell so a delegated container mutation remains
    /// visible through every alias of the Mixin.
    pub(crate) fn delegated_role_attr_value_from_mixins(
        &self,
        mixins: &crate::value::MixinOverrides,
        method_name: &str,
    ) -> Option<Value> {
        for role_name in mixins
            .keys()
            .filter_map(|key| key.strip_prefix("__mutsu_role__"))
        {
            let attr_name = self
                .with_mixin_role_def(mixins, role_name, |role| {
                    role.methods.get(method_name).and_then(|method_defs| {
                        method_defs.iter().find_map(|method_def| {
                            let (attr_var_name, target_method) =
                                method_def.delegation.as_ref()?;
                            if attr_var_name.starts_with('&') || target_method != method_name {
                                return None;
                            }
                            let attr_name = attr_var_name.trim_start_matches(['.', '!']);
                            mixins
                                .contains_key(&MetaNs::Attr.owned_key_for_str(attr_name))
                                .then(|| attr_name.to_string())
                        })
                    })
                })
                .flatten();
            if let Some(attr_name) = attr_name {
                let marker = MetaNs::Attr.owned_key_for_str(&attr_name);
                return mixins
                    .role_attribute(role_name, &attr_name)
                    .or_else(|| mixins.get(&marker).cloned());
            }
        }
        None
    }
}

/// The env keys the role parameter `name` is read by. It may be declared with a
/// sigil (`$v`) or without (`T`, `::T`), and its binding may be recorded either
/// way: the name as given, the bare name, and each spelling in `defs`.
// Cost: O(p), p = the role's parameters.
fn role_param_spellings(name: &str, defs: Option<&[crate::ast::ParamDef]>) -> Vec<String> {
    fn bare(name: &str) -> &str {
        name.trim_start_matches(':').trim_start_matches(['$', '@', '%', '&'])
    }
    let mut keys = vec![name.to_string()];
    let declared = defs.unwrap_or_default().iter().map(|def| def.name.as_str());
    for key in std::iter::once(bare(name)).chain(declared.filter(|d| bare(d) == bare(name))) {
        if !keys.iter().any(|k| k == key) {
            keys.push(key.to_string());
        }
    }
    keys
}
