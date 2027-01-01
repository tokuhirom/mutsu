//! `register_role_decl` — the AST registration walker for `role`
//! declarations — and parametric-role candidate resolution. ADR-0019 D0
//! split the former single ~920-line walker into named pass functions with
//! explicit inputs (see `registration_role_decl.rs`,
//! `registration_role_body.rs`, and `registration_role_method.rs`); this
//! file keeps the orchestrating entry point and candidate resolution.

use super::registration_class::{
    ResolvedRoleCandidate, builtin_role_def, looks_like_type_arg_expr, parse_role_type_args,
    is_spelled_like_type,
};
use super::registration_role_decl::RoleDeclCx;
use super::*;
use crate::ast::ParamDef;
use crate::symbol::Symbol;

impl Interpreter {
    /// Enter the scope `role` was declared in, for binding its parameters: a
    /// default (`Renderer :$r = PrettyTree`) is written there and names what
    /// that scope sees -- its compilation unit's imports, its package's
    /// classes (`= BasicStrRenderer`) and its captured lexicals -- not what
    /// the composing scope sees. The captured env is laid under the bindings
    /// (the caller restores `env`); [`Self::leave_role_declaring_scope`]
    /// restores the rest.
    // Cost: O(e), e = the role's captured env entries.
    pub(crate) fn enter_role_declaring_scope(
        &mut self,
        role: &str,
        role_def: &RoleDef,
    ) -> (Symbol, String) {
        let saved = (self.current_unit, self.current_package());
        if let Some(unit) = self.module.world.class_declaring_units.read().get(role).copied() {
            self.current_unit = unit;
        }
        if let Some(pkg) = crate::qualified::package_parent(Symbol::intern(role)) {
            self.set_current_package(pkg.resolve());
        }
        if let Some(captured) = role_def.captured_env.as_ref() {
            for (k, v) in captured.iter() {
                if !self.env.contains_key_sym(*k) {
                    self.env.insert_sym(*k, v.clone());
                }
            }
        }
        saved
    }

    // Cost: O(1).
    pub(crate) fn leave_role_declaring_scope(&mut self, saved: (Symbol, String)) {
        self.current_unit = saved.0;
        self.set_current_package(saved.1);
    }

    /// Whether the role argument `arg` is a type expression, which stands for
    /// itself, and not an expression to evaluate. What is spelled like a type
    /// is one unless its head is a routine and no type: `Str(Cool)` is a
    /// coercion type, `f(3)` a call.
    // Cost: O(|arg|) and a few hash lookups.
    pub(super) fn role_arg_names_type(&self, arg: &str) -> bool {
        if !is_spelled_like_type(arg) {
            return false;
        }
        let Some((head, _)) = arg.trim().split_once('(') else {
            return true;
        };
        if head.contains(['[', ' ']) || self.has_type_direct(head) {
            return true;
        }
        !(self.has_declared_function(head) || self.env.get(&format!("&{head}")).is_some())
    }

    /// Whether an argument of the role application `role` (`R[Str:D(Numeric)]`)
    /// is a type expression. Such an application reads all its arguments from
    /// their text ([`Self::eval_role_arg_values`]): compiled as expressions,
    /// a coercion type would be a call.
    // Cost: O(|role|) and a few hash lookups per argument.
    pub(super) fn role_has_type_argument(&self, role: &str) -> bool {
        role.split_once('[')
            .and_then(|(_, args)| args.strip_suffix(']'))
            .is_some_and(|args| {
                parse_role_type_args(args)
                    .iter()
                    .any(|arg| self.role_arg_names_type(arg))
            })
    }

    pub(super) fn eval_role_arg_values(&mut self, arg_exprs: &[String]) -> Result<Vec<Value>, RuntimeError> {
        let mut values = Vec::with_capacity(arg_exprs.len());
        for expr in arg_exprs {
            if crate::qualified::is_type_capture(expr.trim_start()) {
                return Err(RuntimeError::new(
                    "X::Syntax::Malformed: cannot use ::T in role application".to_string(),
                ));
            }
            if self.role_arg_names_type(expr) {
                // A plain qualified name (`P::T`, no brackets) may also be an
                // enum value or a constant: the parameter is then bound to
                // that value, not to a type object of the name.
                let trimmed = expr.trim();
                if !trimmed.contains(['[', '(', ' '])
                    && crate::qualified::is_qualified_str(trimmed)
                    && let Ok(value) = crate::parse_dispatch::parse_fragment(expr)
                        .map_err(RuntimeError::from)
                        .and_then(|(stmts, _)| self.eval_block_value(&stmts))
                    && is_value_of_name(&value, trimmed)
                {
                    values.push(value);
                    continue;
                }
                values.push(Value::package(Symbol::intern(trimmed)));
                continue;
            }
            // A bare block-literal argument (`R[{ .<id> // die }]`) must bind to a
            // `&callable` param as the Block itself. Evaluated as a *statement*, a
            // bare `{ ... }` is a block that mutsu immediately *executes* (yielding
            // its body's value, or dying), so `role R[&f]; class A does R[{ 1 }]`
            // saw an `Int`, not a `Callable`, and matched no candidate. Wrap it in
            // parens to force expression context, where `{ ... }` is a Block term.
            let expr_owned;
            let eval_expr = {
                let t = expr.trim();
                if t.starts_with('{') && t.ends_with('}') {
                    expr_owned = format!("({t})");
                    expr_owned.as_str()
                } else {
                    expr.as_str()
                }
            };
            match crate::parse_dispatch::parse_fragment(eval_expr)
                .map_err(RuntimeError::from)
                .and_then(|(stmts, _)| self.eval_block_value(&stmts))
            {
                Ok(value) if expr.trim_start().starts_with('|') => super::registration_role_arguments::push_flattened(&mut values, value),
                Ok(value) => values.push(namify_reparsed_colonpair_role_arg(expr, value)),
                Err(_) if looks_like_type_arg_expr(expr) => {
                    values.push(Value::package(Symbol::intern(expr.trim())));
                }
                Err(err) => return Err(err),
            }
        }
        Ok(values)
    }




    pub(crate) fn role_candidate_arity_ok(&self, args: &[Value], param_defs: &[ParamDef]) -> bool {
        if param_defs.is_empty() {
            return args.is_empty();
        }
        let positional_arg_count = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .count();
        let positional_params: Vec<&ParamDef> = param_defs.iter().filter(|pd| !pd.named).collect();
        // A one-arg-rule slurpy (`role R[+@set]`) takes any number of
        // arguments, like `*@set` (ProblemSolver's `Domain[1, 2, 3]`).
        let has_positional_slurpy = positional_params
            .iter()
            .any(|pd| {
                (pd.slurpy || (pd.onearg && !pd.name.starts_with(['$', '&'])))
                    && !pd.name.starts_with('%')
            });
        let required = positional_params
            .iter()
            .filter(|pd| {
                !pd.slurpy && !pd.onearg && pd.default.is_none() && !pd.optional_marker
            })
            .count();
        if positional_arg_count < required {
            return false;
        }
        if !has_positional_slurpy && positional_arg_count > positional_params.len() {
            return false;
        }
        true
    }


    pub(crate) fn resolve_role_candidate(
        &mut self,
        parent: &str,
    ) -> Result<Option<ResolvedRoleCandidate>, RuntimeError> {
        self.resolve_role_candidate_with_args(parent, None)
    }

    /// [`Self::resolve_role_candidate`], but with the bracket arguments
    /// already evaluated (ADR-0019 D4-3) instead of re-parsing them out of
    /// the concatenated `parent` string. `pre_args` is `None` for every
    /// call site that has no precompiled chunk for this parent — a
    /// computed/dynamic role application (`resolve_role_candidate`'s
    /// existing callers), or a bracket whose content did not parse as a
    /// clean expression list (D4-1) — and behaves exactly as before.
    pub(crate) fn resolve_role_candidate_with_args(
        &mut self,
        parent: &str,
        pre_args: Option<&[Value]>,
    ) -> Result<Option<ResolvedRoleCandidate>, RuntimeError> {
        let parent = self.resolve_declared_type_name(parent);
        self.resolve_role_candidate_named(&parent, pre_args)
    }

    /// [`Self::resolve_role_candidate_with_args`] for a `parent` that already
    /// names the registry entry to compose, never re-resolved through the
    /// running scope (a role's pun class composing that role, #18233).
    // Cost: O(c * b), c = candidates, b = the cost of trial-binding one
    // candidate's signature.
    pub(super) fn resolve_role_candidate_uncached(
        &mut self,
        parent: &str,
        pre_args: Option<&[Value]>,
    ) -> Result<Option<ResolvedRoleCandidate>, RuntimeError> {
        if let Some(bracket_start) = parent.find('[') {
            let args_str = &parent[bracket_start + 1..parent.len() - 1];
            let arg_exprs = parse_role_type_args(args_str);
            if arg_exprs
                .iter()
                .any(|expr| crate::qualified::is_type_capture(expr.trim_start()))
            {
                return Err(RuntimeError::new(
                    "X::Syntax::Malformed: cannot use ::T in role application".to_string(),
                ));
            }
        }

        let base_role_name = if let Some(bracket) = parent.find('[') {
            &parent[..bracket]
        } else {
            parent
        };
        let Some(candidates) = self.types.registry().role_candidates.get(base_role_name).cloned() else {
            if let Some(role) = self.types.registry().roles.get(base_role_name).map(|r| RoleDef::clone(r)) {
                return Ok(Some((role, Vec::new(), Vec::new())));
            }
            if matches!(base_role_name, "Positional" | "Associative" | "Callable") {
                return Ok(Some((builtin_role_def(), Vec::new(), Vec::new())));
            }
            return Ok(None);
        };

        let arg_values = if let Some(pre_args) = pre_args {
            pre_args.to_vec()
        } else {
            let arg_exprs = if let Some(bracket_start) = parent.find('[') {
                let args_str = &parent[bracket_start + 1..parent.len() - 1];
                parse_role_type_args(args_str)
            } else {
                Vec::new()
            };
            self.eval_role_arg_values(&arg_exprs)?
        };

        // When NO arguments were supplied and a candidate's parameters are all
        // defaulted, a binding failure can only come from evaluating one of
        // those defaults — `role R[$p = fail("boom")]` — which raku reports as
        // X::Role::Instantiation wrapping the original, not as "no candidate".
        // Remember the first such error so the empty-match path below can
        // report the real cause instead of swallowing it.
        let mut default_eval_error: Option<RuntimeError> = None;
        let mut matches: Vec<(RoleCandidateDef, i32, usize, Vec<Value>)> = candidates
            .into_iter()
            .enumerate()
            .filter_map(|(idx, candidate)| {
                let candidate_param_names = candidate
                    .type_param_defs
                    .iter()
                    .map(|pd| pd.name.clone())
                    .collect::<Vec<_>>();
                let ok = if self.role_candidate_arity_ok(&arg_values, &candidate.type_param_defs) {
                    // The trial binding is the role's own scope: neither its
                    // bindings nor the readonly marks of its parameters may
                    // stay on the resolving scope's same-named lexicals.
                    let saved_env = self.env.clone();
                    let readonly_mark = self.lexicals.enter_readonly_frame();
                    let saved_scope =
                        self.enter_role_declaring_scope(base_role_name, &candidate.role_def);
                    // A candidate probe: a default that dies is reported as
                    // X::Role::Instantiation, or not at all if another
                    // candidate matches (ADR-19969).
                    let bound = self.with_catch_marker(|this| {
                        this.bind_role_type_args_values(
                            &candidate.type_param_defs,
                            &candidate_param_names,
                            &arg_values,
                        )
                    });
                    self.leave_role_declaring_scope(saved_scope);
                    // The values this binding gave the parameters, read
                    // before the scope is restored: the selected candidate's
                    // are the resolution's, so it is not bound a second time.
                    let values = bound.as_ref().ok().map(|_| self.bound_role_param_values(&candidate));
                    self.lexicals.exit_readonly_frame(readonly_mark);
                    self.env = saved_env;
                    match bound {
                        Ok(_) => values,
                        Err(err) => {
                            let all_defaulted = !candidate.type_param_defs.is_empty()
                                && candidate
                                    .type_param_defs
                                    .iter()
                                    .all(|pd| pd.default.is_some() || pd.optional_marker);
                            if arg_values.is_empty()
                                && all_defaulted
                                && default_eval_error.is_none()
                            {
                                default_eval_error = Some(err);
                            }
                            None
                        }
                    }
                } else {
                    None
                };
                // A type-only parameter naming an enum value (`role
                // Event[ASSIGN]`) is a value constraint, as in multi dispatch:
                // the nominal binding above accepts any value of the enum
                // (#20468).
                let values = ok.filter(|_| {
                    candidate
                        .type_param_defs
                        .iter()
                        .filter(|pd| !pd.named)
                        .zip(arg_values.iter().filter(|a| !a.is_string_pair_value()))
                        .all(|(pd, arg)| match pd.type_constraint.as_deref() {
                            Some(c) if self.type_only_enum_value_shadows_alias(pd, c) => {
                                self.type_only_param_value_matches(pd, c, arg)
                            }
                            _ => true,
                        })
                });
                values.map(|values| {
                    (
                        candidate.clone(),
                        self.types.role_candidate_specificity_score(&candidate.type_param_defs),
                        idx,
                        values,
                    )
                })
            })
            .collect();

        if matches.is_empty() {
            if let Some(err) = default_eval_error {
                return Err(RuntimeError::role_instantiation(base_role_name, err));
            }
            return Err(self.no_role_candidate(base_role_name, &arg_values));
        }

        matches.sort_by(|a, b| b.1.cmp(&a.1).then(b.2.cmp(&a.2)));
        let (selected, _, _, bound_values) = matches.remove(0);
        // The selected candidate's trial binding (handling named params,
        // defaults, etc.) already read its values per param name.
        let resolved_values = if selected.type_param_defs.is_empty() {
            arg_values
        } else {
            bound_values
        };
        // A sigilless type parameter (`role R[\u]`) is a term: its binding is
        // keyed by its term key, so a same-named `$u` parameter keeps its own
        // (ADR-12441, #13551).
        let param_keys = selected
            .type_params
            .iter()
            .enumerate()
            .map(|(i, name)| match selected.type_param_defs.get(i) {
                Some(pd) if pd.sigilless && pd.name == *name => pd.storage_name().into_owned(),
                _ => name.clone(),
            })
            .collect();
        Ok(Some((selected.role_def, param_keys, resolved_values)))
    }

    #[allow(clippy::too_many_arguments)]
    pub(crate) fn register_role_decl(
        &mut self,
        name: &str,
        type_params: &[String],
        type_param_defs: &[ParamDef],
        body_plan: &[crate::opcode::RoleBodyOp],
        role_is_rw: bool,
        language_version: &str,
        own_attribute_names: &[Symbol],
        body_used_modules: &[String],
        body_declared_types: &[String],
        attr_decls: &[(Symbol, crate::opcode::CompiledAttrDecl)],
        method_name_chunks: &[Option<crate::opcode::CompiledDeclExpr>],
        method_decls: &[crate::opcode::CompiledMethodDecl],
        is_stub_body: bool,
        our_scope_violation: Option<&str>,
        parent_ops: &[crate::opcode::RoleParentOp],
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
        compiled_fns: &crate::opcode::CompiledFns,
        role_id: u64,
        is_hoisted_shell: bool,
        traits: Option<&crate::opcode::DeclTraits>,
    ) -> Result<(), RuntimeError> {
        self.caches.clear_private_zeroarg_method_cache();
        // Like a class, a role remembers the compilation unit that declared
        // it, so a lexical (`my role R`) one is visible in that unit's own
        // `UNIT::` and not in an importer's (`my_scoped_type_visible_here`).
        let declaring_unit = self.io.unit_of_declaring_file(self.current_source_file().as_deref());
        crate::runtime::cow_table_mut(&mut self.module.world.class_declaring_units.write_guard())
            .insert(name.to_string(), declaring_unit);

        if let Some(decl) = our_scope_violation {
            return Err(crate::runtime::role_our_scope_check::our_scope_in_role(decl));
        }
        let type_param_defs = &*self.resolve_role_type_params(type_param_defs)?;
        if crate::runtime::method_type_decls::methods_declare_types(method_decls) {
            self.types
                .registry_mut()
                .classes_with_method_type_decls
                .insert(name.to_string());
        }

        // If this is a stub declaration (body is `...`, `!!!`, or `???`)
        // and a real (non-stub) role already exists under this name, treat
        // the stub as a forward declaration / no-op — don't register a new
        // stub candidate that would shadow the real one.
        if is_stub_body
            && type_params.is_empty()
            && self
                .types.registry()
                .roles
                .get(name)
                .is_some_and(|existing| !existing.is_stub_role)
        {
            return Ok(());
        }
        // A role declared with a compound name (`unit role PDF::COS::Bool`) is
        // not a declaration inside `PDF::COS`, exactly as for a class: a bare
        // `Bool` in code under `PDF::COS` stays the core `Bool` (#12907).
        self.note_compound_declared_type(name);
        let prev_parents = self.types.reset_role_registration_state(name, type_params);
        let role_def = RoleDef {
            attributes: Vec::new(),
            attribute_built: HashMap::new(),
            methods: Default::default(),
            // A yada-body forward declaration (`role Foo { ... }`) is a stub role:
            // mark it so the real definition that follows replaces it instead of
            // being treated as a second, conflicting role of the same name (which
            // made transitively-composed methods like `add_route` look like a
            // cross-role X::Role::Composition::Conflict).
            is_stub_role: is_stub_body,
            named: Default::default(),
repr: None,
            is_hidden: false,
            captured_env: None,
            wildcard_handles: Vec::new(),
            ancestor_arguments: Vec::new(),
            // Minted once per declaration site at compile time (see
            // `CompiledRoleDeclPlan::role_id`), not fresh on every runtime
            // registration — a role body inside a repeatedly-invoked
            // sub/block must keep the same identity across calls, matching
            // Rakudo (two `mk()` calls composing the same anon/named role
            // literal share one `.WHAT`).
            role_id,
            attribute_conflicts: Vec::new(),
            own_attribute_names: HashSet::new(),
            deferred_body: deferred_body_ops.into(),
            body_bind_cells: Vec::new(),
            // Captured here, while the role's OWN compunit is still the
            // ambient one: the body is re-run at each composition, from the
            // composing scope, where `?FILE` names the composer instead. See
            // `RoleDef::decl_file`.
            decl_file: self.current_source_file(),
            deferred_custom_traits: Vec::new(),
            pending_param_type_checks: Vec::new(),
        };
        let mut cx = RoleDeclCx {
            language_version,
            name,
            type_params,
            is_hoisted_shell,
            role_is_rw,
            role_def,
            role_own_attrs: own_attribute_names.iter().map(|s| s.resolve()).collect(),
            body_used_modules: body_used_modules.iter().cloned().collect(),
            body_declared_types: body_declared_types.iter().cloned().collect(),
            attr_decls,
            method_name_chunks,
            method_decls,
            method_name_chunk_idx: 0,
            parent_ops,
            parent_op_idx: 0,
            compiled_fns,
        };
        let previously_declaring = self
            .types.registry_mut()
            .declaring_role_ids
            .insert(name.to_string(), role_id);
        let walked = self.walk_role_body(body_plan, &mut cx, traits);
        {
            let mut reg = self.types.registry_mut();
            match previously_declaring {
                Some(prev) => reg.declaring_role_ids.insert(name.to_string(), prev),
                None => reg.declaring_role_ids.remove(name),
            };
        }
        walked?;
        self.types.adopt_methods_added_in_body(name, &mut cx.role_def);
        self.finish_role_registration(
            name,
            type_params,
            type_param_defs,
            language_version,
            cx.role_def,
            prev_parents,
        );
        Ok(())
    }
}

/// Whether evaluating the qualified name `name` gave a value it stands for,
/// and not a type object or, for a name nothing declares, the name itself.
// Cost: O(|name|).
fn is_value_of_name(value: &Value, name: &str) -> bool {
    match value.view() {
        ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::Nil => false,
        ValueView::Str(s) => s.as_str() != name,
        _ => !crate::runtime::types::is_failure_value(value),
    }
}
/// A role type/parameter argument (`R[:a(1)]`) is re-parsed and evaluated
/// as a standalone source string, outside any argument-list AST node —
/// so the compiler's call-site named-ness detection (ADR-0021 I3, keyed
/// off `is_named_arg_expr`) never sees it, and a genuine colonpair
/// argument compiles through the data-minting default (positional)
/// instead of the named flavour `role_candidate_arity_ok` expects for a
/// `:$name`-shaped role parameter. `R[:a(1)]` IS argument-list syntax
/// conceptually (this is exactly the "internal runtime argument
/// synthesis" case the ADR carves out as correct to mint named on
/// purpose) — restore the named flavour when the source was a genuine
/// bareword colonpair (`:name(...)`/`:name`/`:!name`, not `::Type`).
fn namify_reparsed_colonpair_role_arg(source: &str, value: Value) -> Value {
    let trimmed = source.trim_start();
    if !trimmed.starts_with(':') || crate::qualified::is_type_capture(trimmed) {
        return value;
    }
    match value.view() {
        ValueView::ValuePair(key, val) => match key.view() {
            ValueView::Str(s) => Value::pair(s.to_string(), val.clone()),
            _ => value,
        },
        _ => value,
    }
}

impl crate::runtime::type_state::TypeState {
    fn role_constraint_specificity(&self, constraint: Option<&str>) -> i32 {
        let Some(constraint) = constraint else {
            return 0;
        };
        if crate::qualified::is_type_capture(constraint) {
            return 1;
        }
        if constraint == "Any" || constraint == "Mu" {
            return 2;
        }
        if let Some(def) = self.registry().classes.get(constraint) {
            return 10 + def.parents.len() as i32;
        }
        if self.registry().roles.contains_key(constraint) {
            return 9;
        }
        8
    }

    pub(crate) fn role_candidate_specificity_score(&self, param_defs: &[ParamDef]) -> i32 {
        let mut score = 0i32;
        for pd in param_defs.iter().filter(|pd| !pd.named) {
            // A bare `::T` type parameter is generic: it scores 1, like the
            // legacy `"::T"` constraint spelling it replaced (#7984).
            score += match (pd.type_constraint.as_deref(), pd.captured_type_name()) {
                (None, Some(_)) => 1,
                (constraint, _) => self.role_constraint_specificity(constraint),
            };
            if pd.where_constraint.is_some() {
                score += 20;
            }
            if pd.literal_value.is_some() {
                score += 30;
            }
        }
        score
    }

    /// The variable half of a `::T $x` role parameter. A role parameter list
    /// entry that both captures a type and names a variable binds two names
    /// (`T` and `$x`); the resolved candidate lists only the capture's name,
    /// so the variable's binding is recovered here, keyed by its storage name
    /// (the spelling the role body reads from the env). So is that of an `@x`
    /// or `%x`, which the candidate lists without the sigil.
    // Cost: O(c + p) scanning the base role's candidates and their parameters,
    // c = candidates, p = parameters of the matched candidate.
    pub(crate) fn role_capture_variable_bindings(
        &self,
        base_role_name: &str,
        role_id: u64,
        param_names: &[String],
        values: &[Value],
    ) -> Vec<(String, Value)> {
        let registry = self.registry();
        let Some(candidates) = registry.role_candidates.get(base_role_name) else {
            return Vec::new();
        };
        let Some(candidate) = candidates
            .iter()
            .find(|c| c.role_def.role_id == role_id && c.type_params.len() == param_names.len())
        else {
            return Vec::new();
        };
        let mut out = Vec::new();
        for (i, pd) in candidate.type_param_defs.iter().enumerate() {
            let Some(value) = values.get(i) else { break };
            let captures = pd.captured_type_name().is_some() && !pd.is_bare_type_capture();
            if !captures && !pd.name.starts_with(['@', '%']) {
                continue;
            }
            let key = pd.storage_name().into_owned();
            if param_names.get(i).is_none_or(|n| *n != key) {
                out.push((key, value.clone()));
            }
        }
        out
    }
}
