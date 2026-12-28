//! Named phases of `register_class_decl` (ADR-0019 D0): composition of the
//! roles named in the class header (`does Role` / `is Role`) into the class
//! under construction. Pure mechanical extraction from
//! `registration_class_decl.rs` — no behavior change.

use super::registration_class::{
    ResolvedRoleCandidate, parse_role_type_args, resolve_role_pseudo_types_in_method,
    substitute_type_params_in_method, type_value_name,
};
use super::registration_class_decl::BUILTIN_PARENT_TYPES;
use super::registration_role_arguments::{
    RoleArguments, fill_role_arguments, first_composed_attribute, role_arguments,
};
use super::role_candidate_errors::composed_into;
use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

/// Replace whole type-name tokens in `name` that exactly match a role type
/// parameter with its concrete type name. Tokens are delimited by brackets
/// (`Array[TV]`, a hash's key type `Any{TV}`, a coercion `Str(TV)`), `,`, `;`
/// and whitespace, so `Array[TV]` with `TV -> Rat:D` becomes `Array[Rat:D]`
/// while a nested-class name like `G::A` (no embedded param) is left
/// untouched. A smiley on the parameter stays unless its type has one.
// Cost: O(n * s), n = length of `name`, s = substitutions.
pub(super) fn substitute_type_param_tokens(name: &str, subs: &[(String, String)]) -> String {
    if subs.is_empty() {
        return name.to_string();
    }
    let mut result = String::with_capacity(name.len());
    let mut token = String::new();
    let flush = |token: &mut String, result: &mut String| {
        if !token.is_empty() {
            let bound = |name: &str| subs.iter().find(|(p, _)| p == name).map(|(_, r)| r.as_str());
            match (bound(token), crate::runtime::types::strip_type_smiley(token)) {
                (Some(bound), _) => result.push_str(bound),
                (None, (base, Some(smiley))) if let Some(bound) = bound(base) => {
                    result.push_str(bound);
                    if crate::runtime::types::strip_type_smiley(bound).1.is_none() {
                        result.push_str(smiley);
                    }
                }
                _ => result.push_str(token),
            }
            token.clear();
        }
    };
    for ch in name.chars() {
        if matches!(ch, '[' | ']' | '{' | '}' | '(' | ')' | ',' | ';' | ' ') {
            flush(&mut token, &mut result);
            result.push(ch);
        } else {
            token.push(ch);
        }
    }
    flush(&mut token, &mut result);
    result
}

/// The type of a role's attribute written `name`, its type parameters replaced
/// as [`substitute_type_param_tokens`] does. An attribute whose type a native
/// argument gives (`role R[::T] { has T $.x }`, `R[int]`) is an ordinary one
/// of the boxed type, as in rakudo: it starts as `Int`, not as `0`.
// Cost: O(n * s), n = length of `name`, s = substitutions.
pub(super) fn substitute_attribute_type(name: &str, subs: &[(String, String)]) -> String {
    let boxed = |argument: &str| crate::runtime::box_native::boxed_type_name(argument);
    // `has Array[T] $.x` stays an `Array[int]`.
    if name.contains(['[', '(', '{']) {
        return substitute_type_param_tokens(name, subs);
    }
    if !subs.iter().any(|(_, argument)| boxed(argument).is_some()) {
        return substitute_type_param_tokens(name, subs);
    }
    let subs: Vec<(String, String)> = subs
        .iter()
        .map(|(param, argument)| {
            let argument = boxed(argument).unwrap_or(argument);
            (param.clone(), argument.to_string())
        })
        .collect();
    substitute_type_param_tokens(name, &subs)
}

/// Everything the role-composition walk over the class-header parents
/// produces besides the mutations to the `ClassDef` itself. Consumed by the
/// binding store, the pun installer, and the composed-role recorder that run
/// right after the walk.
#[derive(Default)]
pub(super) struct RoleCompositionOutcome {
    pub(super) composed_roles_list: Vec<String>,
    /// The DIRECTLY-declared role parents (one per class-header `does`/`is`
    /// role), captured before any transitive sub-role concretizations are
    /// flattened into `composed_roles_list`. Used for qualified-call
    /// concretization resolution (see `class_direct_composed_roles`).
    pub(super) direct_composed_roles: Vec<String>,
    pub(super) punned_roles: Vec<String>,
    pub(super) hidden_punned_role_bases: HashSet<String>,
    pub(super) class_role_param_bindings: rustc_hash::FxHashMap<String, Value>,
    /// Role bodies held back until the class body has run (see
    /// [`RoleCompositionCx::defer_role_bodies`]).
    pub(super) deferred_role_bodies: Vec<DeferredRoleBody>,
}

/// A composed role whose body runs after the composing class's body.
pub(super) struct DeferredRoleBody {
    pub(super) base_role_name: String,
    pub(super) resolved_parent_name: String,
    pub(super) role: RoleDef,
    pub(super) role_param_values: ValueMap,
    pub(super) role_arg_values: Vec<Value>,
}

/// Shared state of the role-composition phase, passed by `&mut` instead of
/// threading the individual locals through every helper (ADR-0019 D0).
pub(super) struct RoleCompositionCx<'a> {
    pub(super) name: &'a str,
    pub(super) class_lang_rev: &'a str,
    pub(super) class_def: &'a mut ClassDef,
    pub(super) out: RoleCompositionOutcome,
    /// See [`super::registration_class::ClassDeclModifiers::is_hoisted_shell`].
    pub(super) is_hoisted_shell: super::registration_class::HoistedShell,
    /// The composing class's own `has` declarations, not yet registered while
    /// its header roles compose (see `run_composed_role_deferred_body`).
    pub(super) pending_attrs: &'a [(Symbol, crate::opcode::CompiledAttrDecl)],
    /// The composing class's own body, not yet run while its header roles
    /// compose: a `sub` it declares keeps its name from a role body's copy
    /// (see `register_role_body_subs_per_composer`).
    pub(super) class_body_names: &'a crate::opcode::ClassBodyNames,
    /// Hold each composed role's body back in `out.deferred_role_bodies`
    /// instead of running it now: a class declaration composes its header
    /// roles before its body, but Rakudo runs a role's body when it
    /// specializes the role at the class's closing brace, after the class
    /// body's attribute traits (#21526).
    pub(super) defer_role_bodies: bool,
    /// The class body has run: its attribute traits have been applied, so
    /// the role body needs no stand-in trait pass.
    pub(super) class_body_ran: bool,
}

impl Interpreter {
    /// Compose roles listed in the parents (from "does Role" or "is Role" in
    /// the class header).
    pub(super) fn compose_class_parent_roles(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        parents: &[String],
        does_parents: &[String],
        parent_pre_args: &[Option<&[crate::opcode::DeclTraitArg]>],
    ) -> Result<(), RuntimeError> {
        const BUILTIN_TYPES: &[&str] = BUILTIN_PARENT_TYPES;
        for (i, parent) in parents.iter().enumerate() {
            // The `Grammar` every `grammar` inherits by default (and `is Grammar`)
            // is the core class: a user role group of the same name (`role
            // Grammar[...]`) is not an `is` parent, so reading `Grammar` as a role
            // here asked it for a candidate with no arguments (EEL's
            // `EEL::Slang::Grammar`, #16888). An imported one does not count either.
            let core_grammar_parent = parent == "Grammar" && !does_parents.contains(parent);
            let resolved_parent_name = if core_grammar_parent {
                parent.clone()
            } else {
                self.resolve_class_header_parent_name(cx.name, parent, does_parents)
            };
            let base_role_name = resolved_parent_name
                .split_once('[')
                .map(|(b, _)| b)
                .unwrap_or(resolved_parent_name.as_str());
            // Evaluate this parent's precompiled bracket-argument chunks
            // (ADR-0019 D4-3), if any, instead of leaving candidate
            // resolution to re-parse the concatenated parent string.
            //
            // A coercion-type argument (`R[Str:D(Numeric)]`) parses cleanly
            // as an `Expr` (D4-1) — `Str:D(Numeric)` is syntactically a call
            // — but it must NOT be evaluated as one: `eval_role_arg_values`'s
            // `role_arg_names_type` check exists
            // precisely to turn this shape into a `Package` marker instead
            // of calling it, and the value path has no equivalent. Reuse
            // that same classification here as a bail-out: if any raw
            // argument in this parent's bracket would trigger it, skip the
            // chunk path for the WHOLE application and fall back to the
            // string path, which already handles it correctly.
            // Arguments that arrive as already-evaluated values (a run-time
            // `$obj does R[...]` / `but R[...]` pun) are never re-read from the
            // pun name's text, whose stringified values (`model\tA::B`) are
            // not source and must not be classified as one.
            let pre_evaluated = parent_pre_args
                .get(i)
                .copied()
                .flatten()
                .is_some_and(|chunks| {
                    chunks
                        .iter()
                        .all(|c| matches!(c, crate::opcode::DeclTraitArg::Literal(_)))
                });
            let has_type_expr_arg =
                !pre_evaluated && self.role_has_type_argument(&resolved_parent_name);
            let pre_args = if has_type_expr_arg {
                None
            } else {
                match parent_pre_args.get(i).copied().flatten() {
                    Some(chunks) => {
                        Some(self.eval_role_argument_chunks(&resolved_parent_name, chunks)
.map_err(|err| self.role_argument_error_at_compile_time(err, &resolved_parent_name))?)
                    }
                    None => None,
                }
            };
            // The base of a mixin class (`P[Any]+{R}`, `ensure_mixin_class`)
            // is its inheritance parent even when it is a role's pun
            // (`P[Any]`): the class inherits the pun's attributes and methods,
            // so composing the role once more would declare its attributes a
            // second time on the mixin class.
            // A base that is itself a mixin type (`A+{R[..]}` mixed with
            // another role is `A+{R[..],S[..]}`) is a class, never a role: its
            // name is not qualified or read as a role's arguments either
            // (Red's `does` on an attribute a `require` declares again).
            let mixin_base_pun = i == 0
                && !does_parents.contains(parent)
                && cx.name.ends_with('}')
                && ((cx.name.starts_with(&format!("{resolved_parent_name}+{{"))
                    && self.types.registry().classes.contains_key(&resolved_parent_name))
                    || (parent.contains("+{")
                        && parent.ends_with('}')
                        && self.types.registry().classes.contains_key(parent)));
            let resolved_role = if core_grammar_parent || mixin_base_pun {
                None
            } else {
                // A role written through its package is that very one, also
                // behind a `my role` of its name (`does GLOBAL::Q`, #23541).
                let pinned = (parent.starts_with("GLOBAL::") || parent.starts_with("CORE::"))
                    && self.types.registry().roles.contains_key(base_role_name);
                if pinned
                    || crate::runtime::role_plain_pun::plain_role_pun_source(cx.name) == Some(parent.as_str())
                {
                    // A pun composes exactly its role (#18233).
                    self.resolve_role_candidate_named(&resolved_parent_name, pre_args.as_deref())
                } else {
                    self.resolve_role_candidate_with_args(
                        &resolved_parent_name,
                        pre_args.as_deref(),
                    )
                }
                .map_err(|err| composed_into(err, cx.name))?
            };
            if let Some(resolved) = resolved_role {
                // Check if this role was specified via `is` (punning) vs `does` (composition)
                // `does` keeps the role's spelling while `parents` may carry
                // its resolved name (`does CP` of an imported `P3::CP`): match
                // by what each names, or the role is taken for an `is CP` pun
                // and a class of the role's own name shadows its real pun
                // (#20512).
                // Arguments are compared through the base role: their spelling
                // differs between the two lists (`R[Int, :cmp(...)]`).
                let is_punned = !does_parents.contains(parent)
                    && !does_parents.iter().any(|d| {
                        let resolved = self.resolve_class_header_parent_name(cx.name, d, does_parents);
                        resolved == resolved_parent_name
                            || resolved.split_once('[').map_or(resolved.as_str(), |(b, _)| b)
                                == base_role_name
                    });
                // `class C is R` with a plain role puns `R` and inherits from
                // the pun, as rakudo does: the pun and `C` each own their
                // attributes (`has $.x` in both is no duplicate), and `C`'s
                // methods override the pun's, reaching them via `callsame`
                // (#20633, and #23425 for a role with parameters).
                if is_punned
                    && crate::runtime::role_plain_pun::plain_role_pun_source(cx.name).is_none()
                    && let Some(pun_name) =
                        self.inherited_role_pun(&resolved_parent_name, base_role_name, pre_args, &resolved)?
                {
                    self.inherit_role_pun(
                        cx,
                        parent,
                        &resolved_parent_name,
                        &pun_name,
                        resolved.0.is_hidden,
                    );
                    continue;
                }
                self.compose_role_into_class(
                    cx,
                    &resolved_parent_name,
                    base_role_name,
                    is_punned,
                    resolved,
                )?;
            } else if does_parents.contains(parent)
                && self.types.registry().enum_types.contains_key(base_role_name)
            {
                // Enum used as a role via `does`: record it for method dispatch
                self.types.registry_mut()
                    .class_enum_roles
                    .entry(cx.name.to_string())
                    .or_default()
                    .push(base_role_name.to_string());
            } else if does_parents.contains(parent)
                && (BUILTIN_TYPES.contains(&base_role_name)
                    || crate::runtime::types::is_builtin_role_name(base_role_name))
                && !self.types.registry().roles.contains_key(base_role_name)
                && !cx.out.composed_roles_list.contains(&resolved_parent_name)
            {
                // Built-in type used as a role via `does` (e.g., `does Numeric`,
                // `does Real`): record in composed_roles_list so that role-based
                // method dispatch (e.g., .Numeric on type objects) works correctly.
                // `is_builtin_role_name` covers the core roles that are NOT also
                // legal `is` parents and so are absent from `BUILTIN_TYPES`
                // (`PositionalBindFailover`, `Sequence`, `QuantHash`).
                cx.out
                    .composed_roles_list
                    .push(resolved_parent_name.clone());
            }
        }
        Ok(())
    }


    /// Record the shown name of the role application `registered` (`R[4]`,
    /// shown as `R[Int]`) and its arguments, for `composer`'s `.^roles`. `values` are what the candidate's parameters are
    /// bound to: the positional arguments the header wrote name the role, its
    /// defaults and named arguments do not, and a slurpy parameter holds
    /// several.
    // Cost: O(n + c + a), n = |registered|, c = candidates of the role, a =
    // arguments.
    fn note_composed_role_name(
        &self,
        composer: &str,
        registered: &str,
        base: &str,
        role_id: u64,
        values: &[Value],
    ) {
        let Some(written) = registered
            .split_once('[')
            .and_then(|(_, args)| args.strip_suffix(']'))
        else {
            return;
        };
        // An argument evaluated before (`$obj does R[:a]`) is spelled as its
        // `Pair`'s `Str`, with a tab behind the key.
        let written = parse_role_type_args(written);
        // A flattened argument stands for any number of them.
        let flattened = written.iter().any(|arg| arg.trim_start().starts_with('|'));
        let written = written
            .iter()
            .filter(|arg| !arg.trim_start().starts_with(':') && !arg.contains('\t'))
            .count();
        let registry = self.types.registry();
        let defs = registry
            .role_candidates
            .get(base)
            .and_then(|all| all.iter().find(|c| c.role_def.role_id == role_id))
            .map_or(&[][..], |c| &c.type_param_defs[..]);
        let mut args: Vec<Value> = Vec::with_capacity(written);
        for (k, value) in values.iter().enumerate() {
            match defs.get(k) {
                Some(def) if def.named => {}
                Some(def) if def.slurpy => match value.view() {
                    ValueView::Array(items, _) => args.extend(items.iter().cloned()),
                    _ => args.push(value.clone()),
                },
                _ => args.push(value.clone()),
            }
        }
        if !flattened {
            args.truncate(written);
        }
        drop(registry);
        crate::value::value_arg_role_display::note_value_arg_role(registered, base, &args);
        self.types.note_composed_role_values(composer, registered, &args);
    }

    /// Compose one resolved role candidate (attributes, methods, deferred
    /// body, transitive parents) into the class under construction.
    pub(super) fn compose_role_into_class(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        resolved_parent_name: &str,
        base_role_name: &str,
        is_punned: bool,
        resolved: ResolvedRoleCandidate,
    ) -> Result<(), RuntimeError> {
        let (role, role_param_names, role_arg_values) = resolved;
        if role.is_stub_role {
            // The stub body declares no candidate a composition could select.
            // rakudo lists the composing class without a smiley.
            let mut caller = crate::value::user_facing_type_name(cx.name).to_string();
            if !role_arg_values.is_empty() {
                caller.push_str(", ");
                caller.push_str(&super::methods_signature_errors::argument_types(
                    &role_arg_values,
                ));
            }
            return Err(RuntimeError::typed_msg(
                "X::Role::Parametric::NoSuchCandidate",
                format!(
                    "No appropriate parametric role variant available for '{base_role_name}':\n    \
                     Cannot resolve caller ({caller}); Routine does not have any candidates.  \
                     Is only the proto defined?"
                ),
            ));
        }
        self.compose_role_array_type(cx.name, base_role_name, &role_param_names, &role_arg_values)?;
        // Check for attribute conflicts detected during role composition
        if let Some((attr_name, role_a, role_b)) = role.attribute_conflicts.first() {
            return Err(crate::runtime::types::attribute_conflict_error(
                attr_name, base_role_name, role_a, role_b,
            ));
        }
        if is_punned {
            cx.out.punned_roles.push(resolved_parent_name.to_string());
            if role.is_hidden {
                cx.out
                    .hidden_punned_role_bases
                    .insert(base_role_name.to_string());
            }
        }
        self.note_composed_role_name(cx.name, resolved_parent_name, base_role_name, role.role_id, &role_arg_values);
        self.types.queue_role_how_specialize(cx.name, base_role_name, role.role_id);
        cx.out
            .composed_roles_list
            .push(resolved_parent_name.to_string());
        cx.out
            .direct_composed_roles
            .push(resolved_parent_name.to_string());
        // Look up the role's language revision for submethod composition rules.
        let role_lang_rev = self
            .types
            .type_metadata
            .get(base_role_name)
            .and_then(|m| m.get("language-revision"))
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| "c".to_string());
        // BUILD/TWEAK/DESTROY submethods from roles compose into the flat
        // method table at 6.c and 6.d, like every other public submethod
        // (rakudo: `C.new.TWEAK` / `$obj.DESTROY` on a consuming class runs
        // the role's submethod; DB calls `$db.DESTROY`, #21571) -- see the
        // `CONSTRUCTION_PHASE_SUBMETHODS` doc comment below for the 6.e+ case.
        // The construction walk still runs them once.
        let compose_submethods = !(cx.class_lang_rev >= "e" || role_lang_rev.as_str() >= "e");
        // Every OTHER public submethod composes normally in 6.c AND 6.d, but
        // NOT in 6.e+ -- verified against `raku`: a role's plain `submethod
        // foo` is reachable as an ordinary `.foo` call on the consuming
        // class at the default (6.d) revision, but at 6.e+ only the
        // role-qualified form (`.R::foo`) works and `.foo` raises
        // X::Method::NotFound (`roast/S14-roles/submethods-6e.t`'s own
        // comment: "Since 6.e submethods are not composed into consuming
        // classes"). Either side being 6.e+ suppresses it (checked against
        // `raku` with the class and the role declared in separately
        // `use`d, differently-versioned compilation units).
        let either_side_is_6e_plus = cx.class_lang_rev >= "e" || role_lang_rev.as_str() >= "e";
        // Collect type parameter substitutions for method type constraints.
        let type_subs: Vec<(String, String)> = role_param_names
            .iter()
            .zip(role_arg_values.iter())
            .map(|(p, v)| {
                let spelling = crate::runtime::term_names::term_spelling(p).unwrap_or(p);
                (spelling.to_string(), type_value_name(v))
            })
            .collect();
        // Inherit any bindings the composed role itself picked up from a
        // role IT composed (`role Kg does U["g"] {}` records "unit" -> "g"
        // under "Kg" via `role_body_does_decl`). Without this, that binding
        // is orphaned the moment a class reaches the parametric role U
        // through the intermediate, non-parametric role Kg instead of
        // composing U directly (#9834).
        if let Some(inherited) = self
            .types.registry()
            .class_role_param_bindings
            .get(base_role_name)
        {
            for (p, v) in inherited {
                cx.out
                    .class_role_param_bindings
                    .entry(p.clone())
                    .or_insert_with(|| v.clone());
            }
        }
        let capture_variables = self.role_parameter_variables(
            base_role_name,
            role.role_id,
            &role_param_names,
            &role_arg_values,
        )?;
        for (p, v) in &capture_variables {
            cx.out
                .class_role_param_bindings
                .insert(p.clone(), v.clone());
        }
        for (p, v) in role_param_names.iter().zip(role_arg_values.iter()) {
            cx.out
                .class_role_param_bindings
                .insert(p.clone(), v.clone());
            if let Some((marker, flag)) = crate::runtime::types::role_type_capture_marker(p, v) {
                cx.out.class_role_param_bindings.insert(marker, flag);
            }
            // Signature binding publishes callable parameters under both their
            // sigilless name and their `&` code-variable spelling. Role
            // composition stores the parameter bindings directly, so preserve
            // that alias for a role method such as `:&cmp` as well as `cmp(...)`.
            if crate::runtime::types::binds_as_code_variable(v) {
                cx.out
                    .class_role_param_bindings
                    .insert(format!("&{p}"), v.clone());
            }
        }
        // Per-candidate role param bindings (`T => Int`), stamped onto each
        // composed MethodDef below in addition to the flat per-class map
        // above. The flat map is last-write-wins when the same role is
        // composed twice with different type args (`does R[Int] does
        // R[Str]`), so a candidate's own body must carry its OWN binding to
        // read the right `T` at dispatch time instead of whichever
        // composition ran last (see
        // news/2026-08/role-double-parametric-multi-dispatch.md).
        let candidate_role_bindings: Option<std::sync::Arc<Vec<(String, Value)>>> =
            if role_param_names.is_empty() {
                None
            } else {
                let mut bindings = capture_variables.clone();
                bindings.extend(
                    role_arguments(role_param_names.iter().zip(role_arg_values.iter()))
                        .iter()
                        .cloned(),
                );
                Some(std::sync::Arc::new(bindings))
            };
        // A member the role got from a role it does has bindings of its own.
        let member_bindings = |own: &Option<RoleArguments>| match own {
            Some(own) => Some(fill_role_arguments(own, &role_param_names, &role_arg_values))
                .filter(|own| !own.is_empty()),
            None => candidate_role_bindings.clone(),
        };
        // The role named last is initialized first, right after the class's own
        // attributes.
        let mut place = first_composed_attribute(&cx.class_def.attributes, Symbol::intern(cx.name));
        for attr in &role.attributes {
            if cx
                .class_def
                .attributes
                .iter()
                .any(|a| a.name == attr.name && a.sigil == attr.sigil)
            {
                // The class composes its roles as one set, whether the header
                // or the body (`also does`) names them.
                let mut composed = if cx.defer_role_bodies {
                    Vec::new()
                } else {
                    self.types
                        .registry()
                        .class_direct_composed_roles
                        .get(cx.name)
                        .cloned()
                        .unwrap_or_default()
                };
                composed.extend(cx.out.direct_composed_roles.iter().cloned());
                if let Some(earlier) =
                    self.types
                        .other_role_declaring_attribute(&composed, base_role_name, &role, attr)
                {
                    return Err(crate::runtime::types::attribute_conflict_error(
                        &crate::runtime::types::attribute_spelling(attr),
                        &crate::runtime::types::anonymous_role_display(),
                        base_role_name,
                        &earlier,
                    ));
                }
            }
            if !cx
                .class_def
                .attributes
                .iter()
                .any(|a| a.name == attr.name && a.sigil == attr.sigil)
            {
                if crate::runtime::attribute_accessor_conflicts(
                    &cx.class_def.attributes,
                    &attr.name,
                    attr.sigil,
                    attr.is_public,
                ) {
                    return Err(RuntimeError::new(format!(
                        "Two or more attributes declared that both want an accessor method '{}'",
                        attr.name
                    )));
                }
                if let Some(constraint) = attr.type_constraint.as_deref()
                    && crate::native_types::is_native_array_element_type(constraint)
                {
                    self.validate_static_attribute_default(
                        &attr.name,
                        attr.sigil,
                        attr.default.as_ref(),
                        Some(constraint),
                        None,
                        false,
                    )?;
                }
                let mut attr = attr.clone();
                attr.role_param_bindings = member_bindings(&attr.role_param_bindings);
                if let Some(constraint) = attr.type_constraint.take() {
                    let boxed = substitute_attribute_type(&constraint, &type_subs);
                    let native = boxed != substitute_type_param_tokens(&constraint, &type_subs);
                    if native && attr.default_is_seed {
                        // The type object that `T` names is the native one.
                        attr.default = Some(crate::opcode::DeclTraitArg::Literal(
                            Value::package(Symbol::intern(&boxed)),
                        ));
                    }
                    attr.type_constraint = Some(if native { boxed } else { constraint });
                }
                cx.class_def.attributes.insert(place, attr);
                place += 1;
            }
            // Carry the role attribute's `is built(:bind)`/`is built` trait
            // onto the composing class too (#8573) -- without this, a
            // private role attribute so marked (e.g. core `X::Wrapper`'s
            // `has Mu $!exception is required is built(:bind)`) never binds
            // from a same-named constructor argument once composed, since
            // `attribute_built` is what the constructor's BUILD-argument
            // binding actually consults, not `ClassAttributeDef` itself.
            if let Some(&built) = role.attribute_built.get(&attr.name) {
                cx.class_def
                    .attribute_built
                    .entry(attr.name.clone())
                    .or_insert(built);
            }
        }
        // Carry each composed-role class-level attribute (`my $.x`/`our $.x`)
        // onto the consuming class as a class-level attribute, so the accessor
        // works on the class type object (`C.x`), matching raku. The default
        // expr is evaluated now (role param bindings, if any, are in scope).
        let role_class_level: Vec<(String, super::decl_types::RoleClassLevelAttr)> = self
            .types.registry()
            .role_class_level_attrs
            .iter()
            .filter(|((r, _), _)| r == base_role_name)
            .map(|((_, attr), decl)| (attr.clone(), decl.clone()))
            .collect();
        for (attr, decl) in role_class_level {
            let value = self.role_class_level_value(&attr, &decl, cx.name)?;
            self.types.registry_mut()
                .note_class_level_attr(cx.name, &attr);
            cx.class_def.class_level_attrs.insert(attr, value);
        }
        // Carry each composed-role attribute's deferred `is default(...)`
        // expression onto the consuming class so it can be evaluated at
        // construction with this class's type-param bindings in scope.
        let role_default_exprs: Vec<(String, crate::opcode::DeclTraitArg)> = self
            .types.registry()
            .role_attribute_default_exprs
            .iter()
            .filter(|((r, _), _)| r == base_role_name)
            .map(|((_, attr), arg)| (attr.clone(), arg.clone()))
            .collect();
        for (attr, arg) in role_default_exprs {
            // A type parameter (`is default(T)`) is known from here on, and
            // no longer in scope when the default is wanted.
            let arg = match self.default_naming_a_type(&arg, &role_param_names, &role_arg_values) {
                Some(value) => crate::opcode::DeclTraitArg::Literal(value),
                None => arg,
            };
            let mut registry = self.types.registry_mut();
            // A class shelled ahead of the program took the expression from
            // the role's shell. The role's declaration has since computed the
            // one value every consumer shares.
            let shell_left_expression = matches!(arg, crate::opcode::DeclTraitArg::Literal(_))
                && matches!(
                    registry.class_attribute_default_exprs.get(cx.name, &attr),
                    Some(crate::opcode::DeclTraitArg::Compiled(_))
                );
            if shell_left_expression {
                registry.class_attribute_default_exprs.insert(cx.name, &attr, arg);
            } else {
                registry.class_attribute_default_exprs.insert_if_absent(cx.name, &attr, arg);
            }
        }
        // Carry each composed-role attribute's `is Type` container trait
        // (`has @.a is Array[TV]`, `has @.a is G::A`) onto the consuming
        // class so its element type is enforced at construction. Type
        // parameters embedded in the type name (`Array[TV]`) are resolved
        // to their concrete args (`Array[Rat:D]`); a nested-class trait
        // (`G::A`) has no embedded param and is repointed to the
        // parameterized class by the rename pass below.
        let role_is_types: Vec<(String, String)> = self
            .types.registry()
            .role_attribute_is_types
            .iter()
            .filter(|((r, _), _)| r == base_role_name)
            .map(|((_, attr), ty)| (attr.clone(), substitute_type_param_tokens(ty, &type_subs)))
            .collect();
        for (attr, ty) in role_is_types {
            // `has Str %.h is SetHash` is a `SetHash[Str]` here too.
            let of = self
                .types.registry()
                .role_attribute_types
                .get(&(base_role_name.to_string(), attr.clone()))
                .map(|of| substitute_type_param_tokens(of, &type_subs));
            let ty = match of {
                Some(of) => self.typed_attr_container(&ty, &of)?,
                None => ty,
            };
            self.types.registry_mut()
                .class_attribute_is_types
                .entry((cx.name.to_string(), attr))
                .or_insert(ty);
        }
        // Carry each composed-role attribute's declared type constraint
        // (`role R { has Int $.x }`) onto the consuming class, so it is
        // enforced and introspectable exactly like a class-declared one.
        // `::?CLASS` in a role attribute names the consuming class, and
        // a role type parameter (`has T $.v`) resolves to this
        // composition's argument.
        let role_attr_types: Vec<(String, String)> = self
            .types.registry()
            .role_attribute_types
            .iter()
            // Same-named roles (`role Some[::T] { has T $.value }` beside
            // `role Some { has $.value }`) share this (role, attr) key, so
            // take the type only where the candidate being composed declares
            // that attribute with one (Definitely's plain `Some` was checking
            // its untyped `$.value` against the parametric role's `T`).
            .filter(|((r, attr), _)| {
                r == base_role_name
                    && role
                        .attributes
                        .iter()
                        .any(|a| &a.name == attr && a.type_constraint.is_some())
            })
            .map(|((_, attr), tc)| {
                (
                    attr.clone(),
                    substitute_attribute_type(&tc.replace("::?CLASS", cx.name), &type_subs),
                )
            })
            .collect();
        for (attr, tc) in role_attr_types {
            cx.class_def.attribute_types.entry(attr).or_insert(tc);
        }
        let role_attr_smileys: Vec<(String, String)> = self
            .types.registry()
            .role_attribute_smileys
            .iter()
            .filter(|((r, _), _)| r == base_role_name)
            .map(|((_, attr), s)| (attr.clone(), s.clone()))
            .collect();
        for (attr, s) in role_attr_smileys {
            cx.class_def.attribute_smileys.entry(attr).or_insert(s);
        }
        // Rakudo specializes the role (running its body) before composing its
        // methods into the class, so the body's `::?CLASS.^find_method` sees
        // the class's parents but not the role's own methods (#11628). The
        // rows are collected here and pushed after the body has run.
        let mut pending_method_pushes: Vec<(Symbol, Vec<MethodDef>)> = Vec::new();
        for (mname, overloads) in role.methods.iter() {
            // Skip methods declared with `my` scope -- they are role-private
            // and should not be composed into consuming classes.
            //
            // Submethods (is_submethod=true) compose into the class's own
            // method table like any other role method for most shapes --
            // raku flattens role composition textually -- but three
            // exceptions carry their own rule, checked in order:
            //
            // 1. BUILD/TWEAK/DESTROY are invoked through a SEPARATE
            //    role-submethod-ordering walk (`ordered_role_submethods_for_class`
            //    / `build_construction_phase_steps`) that reads the role
            //    definitions directly, regardless of whether they are also
            //    composed here. Composing them into the flat table too would
            //    run them a second time for a 6.e+ class --
            //    `run_pending_instance_destroys_inner`'s "class's own
            //    DESTROY" scan does not filter by `role_origin`, so it would
            //    pick up a role-composed DESTROY there in addition to the
            //    dedicated walk. So these three stay gated on 6.c/6.c
            //    (`compose_submethods`).
            // 2. A PRIVATE submethod always composes, at every language
            //    revision (verified against `raku`, including 6.e.PREVIEW;
            //    see #8815) -- `self!name` from the consuming class's own
            //    method body must reach it.
            // 3. Every other (public, non-construction-phase) submethod
            //    composes at 6.c/6.d but NOT at 6.e+ (`either_side_is_6e_plus`),
            //    unless it is a `multi`, whose candidates always compose.
            const CONSTRUCTION_PHASE_SUBMETHODS: [&str; 3] = ["BUILD", "TWEAK", "DESTROY"];
            let non_my_overloads: Vec<&MethodDef> = overloads
                .iter()
                .filter(|md| {
                    if !md.is_my {
                        return true;
                    }
                    if !md.is_submethod {
                        return false;
                    }
                    if CONSTRUCTION_PHASE_SUBMETHODS.contains(&mname.as_str()) {
                        // The candidates of a `multi` BUILD/TWEAK are one
                        // dispatch, which reads them here (`ctor_phase_plan`).
                        return compose_submethods || md.is_multi && mname != "DESTROY";
                    }
                    if md.is_private {
                        return true;
                    }
                    !either_side_is_6e_plus || md.is_multi
                })
                .collect();
            if non_my_overloads.is_empty() {
                continue;
            }
            let composed: Vec<MethodDef> = if type_subs.is_empty() {
                non_my_overloads
                    .into_iter()
                    .map(|md| {
                        let mut method = md.clone();
                        if method.original_role.is_none() {
                            method.original_role = method.role_origin.clone();
                        }
                        let source_role = method
                            .original_role
                            .as_deref()
                            .or(method.role_origin.as_deref())
                            .unwrap_or(base_role_name)
                            .to_string();
                        resolve_role_pseudo_types_in_method(&mut method, cx.name, &source_role);
                        method.role_origin = Some(base_role_name.to_string());
                        method.role_param_bindings = member_bindings(&method.role_param_bindings);
                        method
                    })
                    .collect()
            } else {
                non_my_overloads
                    .into_iter()
                    .map(|md| {
                        let mut method = substitute_type_params_in_method(md, &type_subs);
                        if method.original_role.is_none() {
                            method.original_role = method.role_origin.clone();
                        }
                        let source_role = method
                            .original_role
                            .as_deref()
                            .or(method.role_origin.as_deref())
                            .unwrap_or(base_role_name)
                            .to_string();
                        resolve_role_pseudo_types_in_method(&mut method, cx.name, &source_role);
                        method.role_origin = Some(base_role_name.to_string());
                        method.role_param_bindings = member_bindings(&method.role_param_bindings);
                        method
                    })
                    .collect()
            };
            pending_method_pushes.push((Symbol::intern(mname), composed));
        }
        // Transfer wildcard handles from role to class
        for wh in &role.wildcard_handles {
            if !cx.class_def.wildcard_handles.contains(wh) {
                cx.class_def.wildcard_handles.push(wh.clone());
            }
        }
        let mut role_param_values: ValueMap = role_param_names
            .iter()
            .cloned()
            .zip(role_arg_values.iter().cloned())
            .chain(capture_variables.iter().cloned())
            .collect();
        for (name, value) in role_param_names.iter().zip(role_arg_values.iter()) {
            if matches!(
                value.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            ) {
                role_param_values.insert(format!("&{name}"), value.clone());
            }
        }
        // A role's deferred body must run once per (class, role) composition,
        // not once per `register_class_decl` call. Rakudo memoises the
        // composed *type*: `class A does R {}` re-executed against the same
        // already-existing type object `A` (e.g. from inside a `for` loop
        // that redeclares the class each pass, or a re-`EVAL`) does not
        // re-run `R`'s deferred body a second time, even though `A`'s own
        // mainline statements DO re-run every pass — only role composition
        // is idempotent, not the class body itself. Two DISTINCT classes
        // composing the same role each get their own run (verified against
        // `raku`; see the case table in
        // news/2026-08/role-composition-memo-key-raku-case-table.md), so the
        // key must include the target class name, not just the role.
        //
        // A class that composes a role after a run-time statement no longer
        // gets a forward shell: the BEGIN prologue takes the declaration
        // itself (`begin_prologue::composes_roles`, #10667), so the body runs
        // once there. What follows covers the shells that remain.
        //
        // A hoisted forward-reference shell (see
        // `ClassDeclModifiers::is_hoisted_shell`'s doc comment) is exempt
        // from this memo and always runs the deferred body unconditionally,
        // the same as pre-guard mutsu: the shell's registration is
        // throwaway and superseded at runtime by the real, source-position
        // declaration re-registering the SAME (class, role) pair later, so
        // memoising the shell's run under the guarded key would "use up"
        // the one real run and leave the actual declaration's composition
        // silently skipped (`t/run-nested-role-body.t`'s
        // `$side = @outer.elems * 100` caught this: `$side` never got set,
        // because it lives in the mainline's env, which the shell's own
        // transient registration-time env never reaches).
        //
        // The shell's run is NOT a no-op to skip, either: a role body can
        // declare structural state a LATER statement in the SAME shell
        // registration needs to already be visible, e.g. `my constant
        // rname = 'rsecond'; method ::(rname) { ... }` -- the indirect
        // method name has to resolve during the shell's own registration
        // for the shell's copy of that method to register under the right
        // name (`t/indirect-declarator-names.t`). A registry-level
        // declaration like that constant persists from the shell's
        // registration (unlike a mainline lexical write), so running the
        // body twice (once in the shell, once for real) is observably safe
        // for structural effects -- but it does mean a WRITE TO A GLOBAL
        // from a hoisted class's role body is visible twice, which is a
        // mutsu-internal two-pass-registration artifact with no equivalent
        // in Rakudo's genuine single-pass compile-time composition. Tests
        // pinning "the body runs exactly once" for a class-header
        // composition must therefore avoid placing the class declaration
        // where it gets shelled (only a declaration preceded by a genuine
        // runtime statement is; see `hoist_type_decl_shells`'s doc comment)
        // — `t/role-body-composition-timing.t`'s class-header cases live in
        // their own file for exactly this reason.
        //
        // A nested declaration's shell (`HoistedShell::Nested`) is the
        // compile-time composition itself, so it goes through the memo like a
        // real declaration: its run is the one that counts, and the in-place
        // registration, repeated on every entry of the enclosing code, runs
        // the body no more.
        if cx.defer_role_bodies {
            // The class body's attribute traits run first: Rakudo specializes
            // the role at the class's closing brace (#21526).
            cx.out.deferred_role_bodies.push(DeferredRoleBody {
                base_role_name: base_role_name.to_string(),
                resolved_parent_name: resolved_parent_name.to_string(),
                role: role.clone(),
                role_param_values: role_param_values.clone(),
                role_arg_values: role_arg_values.clone(),
            });
        } else {
            self.run_role_bodies_of_composition(
                cx,
                base_role_name,
                resolved_parent_name,
                &role,
                &role_param_values,
                &role_arg_values,
            )?;
        }
        {
            let owner = Symbol::intern(cx.name);
            let mut registry = self.types.registry_mut();
            for (method_sym, composed) in pending_method_pushes {
                for def in composed {
                    registry.push_user_method(owner, method_sym, def);
                }
            }
        }
        // The methods now exist, so give them the captures the role body
        // filed. On a first run `apply_nested_method_captures` stored them;
        // when the composition was done before (a shell, or an earlier pass
        // of a loop redeclaring the class) the body does not run again, but
        // the rebuilt methods still close over its one run.
        self.reapply_composed_nested_method_captures(base_role_name, cx.name);
        for ancestor in self.types.role_ancestor_names(base_role_name) {
            self.reapply_composed_nested_method_captures(&ancestor, cx.name);
        }
        // #8083: re-validate every param-type check deferred at role
        // registration because the role body's `use` had not loaded yet.
        // By now that `use` has run -- either just above (a fresh
        // composition) or during an earlier composition of the same role
        // (the `composed_role_bodies` memo skipped re-running it, but the
        // module it loaded is still loaded) -- so a name that still does
        // not resolve is a genuine typo, not a type some `use`d module
        // just hadn't supplied yet.
        // A held-back body has not run its `use` yet: the check follows it
        // (`run_deferred_role_bodies`).
        if !cx.defer_role_bodies {
            self.revalidate_pending_role_param_type_checks(&role.pending_param_type_checks)?;
        }
        // A forward-reference shell composes before the declarations that
        // follow the first runtime statement (a trait handler's own `my role`
        // among them) have registered; the in-place declaration composes for
        // real.
        if cx.is_hoisted_shell != super::registration_class::HoistedShell::Forward {
            self.apply_pending_role_attribute_traits(Some(cx), base_role_name)?;
            self.types.copy_role_attribute_trait_objects(cx, base_role_name, &role);
        }
        let ancestors = role.arguments_of_ancestors(&role_param_names, &role_arg_values);
        self.propagate_composed_role_parent_specs(
            cx,
            base_role_name,
            &role,
            &role_param_values,
            &ancestors,
        );
        Ok(())
    }
}

/// A copy of a role attribute's meta-object owned by the composing class
/// `owner` (`.package` reports the class, as in Rakudo), keeping the trait's
/// mixins and the values they hold.
// Cost: O(k), k = keys on the attribute object.
fn rehome_attribute_object(obj: &Value, owner: &str) -> Value {
    match obj.view() {
        ValueView::Mixin(inner, overrides) => Value::mixin_parts(
            std::sync::Arc::new(rehome_attribute_object(inner, owner)),
            overrides.clone(),
        ),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => {
            let mut map = attributes.as_map().clone();
            map.insert("__mutsu_attr_owner", Value::str(owner.to_string()));
            // A role's own meta-object names the role's generic `$?CLASS` as
            // its package; the class's copy belongs to the class.
            map.remove("__mutsu_attr_package");
            Value::make_instance(class_name, map)
        }
        _ => obj.clone(),
    }
}

impl Interpreter {
    /// [`Interpreter::apply_pending_role_attribute_traits`] for a role no
    /// class is composing (`Metamodel::ClassHOW but R`): the traits run, with
    /// no class to fold their core effects into.
    // Cost: as `apply_pending_role_attribute_traits`.
    pub(crate) fn apply_pending_role_attribute_traits_standalone(
        &mut self,
        role_name: &str,
    ) -> Result<(), RuntimeError> {
        self.apply_pending_role_attribute_traits(None, role_name)
    }

    /// Run the custom attribute traits `record_role_attribute_traits` stashed
    /// for `role_name` and its ancestor roles, now that a composition has run
    /// the role body's `use` statements and the trait handlers are callable.
    /// Each runs once per role (the stash entry is consumed); the resulting
    /// meta-object is stored under (role, attr).
    ///
    /// Cost: O(r * p), r = the role and its ancestors, p = pending entries.
    fn apply_pending_role_attribute_traits(
        &mut self,
        mut cx: Option<&mut RoleCompositionCx<'_>>,
        role_name: &str,
    ) -> Result<(), RuntimeError> {
        if self.types.registry().role_attribute_pending_traits.is_empty() {
            return Ok(());
        }
        let mut roles = vec![role_name.to_string()];
        roles.extend(self.types.role_ancestor_names(role_name));
        for role in roles {
            let pending: Vec<(String, crate::opcode::CompiledAttrDecl)> = self
                .types.registry()
                .role_attribute_pending_traits
                .iter()
                .filter(|((r, _), _)| *r == role)
                .map(|((_, attr), decl)| (attr.clone(), decl.clone()))
                .collect();
            if pending.is_empty() {
                continue;
            }
            let declared: std::collections::HashSet<String> = self.role_method_names(&role);
            for (attr, decl) in pending {
                self.types.registry_mut()
                    .role_attribute_pending_traits
                    .remove(&(role.clone(), attr.clone()));
                let saved_package = self.current_package();
                self.set_current_package(role.clone());
                // A role has no composed class of its own: its attributes'
                // `compose` hooks fire per consuming class (`run_class_body`).
                let mut role_level_composes = Vec::new();
                let applied =
                    self.apply_attribute_traits(&decl, &attr, &role, &mut role_level_composes);
                self.set_current_package(saved_package);
                let core_effects = applied?;
                // A CORE `:rw` / `:built` re-dispatch changes the role's
                // attribute for every consumer, and the copy this composition
                // already made of it.
                if !core_effects.is_empty() {
                    if let Some(role_def) = self.types.registry_mut().roles.get_mut(&role) {
                        let role_def: &mut crate::runtime::RoleDef = role_def;
                        core_effects.fold_into(
                            &mut role_def.attributes,
                            &mut role_def.attribute_built,
                            &attr,
                        );
                    }
                    if let Some(cx) = cx.as_deref_mut() {
                        let class_def = &mut *cx.class_def;
                        core_effects.fold_into(
                            &mut class_def.attributes,
                            &mut class_def.attribute_built,
                            &attr,
                        );
                    }
                }
            }
            if let Some(cx) = cx.as_deref() {
                self.compose_methods_added_to_role(&role, &declared, cx.name);
            }
        }
        Ok(())
    }

    /// The names of the methods the role `role` holds.
    // Cost: O(m), m = the role's methods.
    fn role_method_names(&self, role: &str) -> std::collections::HashSet<String> {
        let registry = self.types.registry();
        registry
            .roles
            .get(role)
            .map(|def| def.methods.keys().cloned().collect())
            .unwrap_or_default()
    }

    /// Give `class_name` the methods a trait added to `role`
    /// (`$*PACKAGE.^add_method`) after the ones it had, `declared`, were
    /// composed. A method the class has under that name stays.
    // Cost: O(m), m = the role's methods.
    fn compose_methods_added_to_role(
        &mut self,
        role: &str,
        declared: &std::collections::HashSet<String>,
        class_name: &str,
    ) {
        let added: Vec<(String, Vec<MethodDef>)> = {
            let registry = self.types.registry();
            let Some(def) = registry.roles.get(role) else {
                return;
            };
            def.methods
                .iter()
                .filter(|(name, _)| !declared.contains(*name))
                .map(|(name, defs)| (name.clone(), defs.clone()))
                .collect()
        };
        let owner = Symbol::intern(class_name);
        for (name, defs) in added {
            let mut registry = self.types.registry_mut();
            if registry.user_method_overloads(class_name, &name).is_some() {
                continue;
            }
            for mut def in defs {
                def.original_role = Some(role.to_string());
                resolve_role_pseudo_types_in_method(&mut def, class_name, role);
                def.role_origin = Some(role.to_string());
                registry.push_user_method(owner, Symbol::intern(&name), def);
            }
        }
    }

}

impl crate::runtime::type_state::TypeState {
    /// Queue a post-registration `specialize` call for `class_name`: rakudo
    /// drives `ParametricRoleHOW.specialize` when a class composes the role,
    /// so a user `specialize` mixed into the role's HOW (the individual
    /// role's, or the group's) runs.
    pub(super) fn queue_role_how_specialize(&mut self, class_name: &str, role_name: &str, role_id: u64) {
        // Queued unconditionally: a role attribute's trait (`has $.a is mooish`)
        // mixes the hook into the role's HOW while the class composes the
        // role's attributes, i.e. after this point. `drive_role_how_specialize`
        // decides whether a user `specialize` is there.
        let candidate_key = crate::runtime::types::role_candidate_type_name(role_name, role_id);
        self.registry_mut().pending_role_specialize.push((
            class_name.to_string(),
            candidate_key,
            role_name.to_string(),
        ));
    }

    /// Give the composing class its own copy of each composed role
    /// attribute's trait-mutated meta-object (`has $.x is entry` →
    /// `$att does COSDictAttrHOW`), as Rakudo instantiates the role's
    /// attribute into the class; its `compose` hook is fired by
    /// `run_class_body`.
    ///
    /// Cost: O(a * r), a = the role's attributes, r = the role and its ancestors.
    fn copy_role_attribute_trait_objects(
        &mut self,
        cx: &mut RoleCompositionCx<'_>,
        role_name: &str,
        role: &RoleDef,
    ) {
        let mut owners = vec![role_name.to_string()];
        owners.extend(self.role_ancestor_names(role_name));
        for attr in &role.attributes {
            let key = (cx.name.to_string(), attr.name.clone());
            let mut declared = attr
                .declaring_package
                .map(|p| p.resolve())
                .into_iter()
                .chain(owners.iter().cloned());
            // `has @.x does R`: the class's container does it too.
            let mixed_in = declared.clone().find_map(|owner| {
                self.registry()
                    .class_attribute_does_roles
                    .get(&(owner, attr.name.clone()))
                    .cloned()
            });
            if let Some(roles) = mixed_in {
                self.registry_mut()
                    .class_attribute_does_roles
                    .insert(key.clone(), roles);
            }
            if self
                .registry()
                .class_attribute_trait_objects
                .contains_key(&key)
            {
                continue;
            }
            let found = declared.find_map(|owner| {
                self.registry()
                    .class_attribute_trait_objects
                    .get(&(owner, attr.name.clone()))
                    .cloned()
            });
            if let Some(obj) = found {
                let rehomed = rehome_attribute_object(&obj, cx.name);
                self.registry_mut()
                    .class_attribute_trait_objects
                    .insert(key, rehomed);
            }
        }
    }
}
