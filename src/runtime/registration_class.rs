use super::*;
use crate::ast::{HandleSpec, ParamDef};
use crate::symbol::Symbol;

pub(super) type ResolvedRoleCandidate = (RoleDef, Vec<String>, Vec<Value>);

/// Whether a built-in type is a concrete (non-composable) class that cannot be
/// `does`-composed by a class — `class B does Int {}` is
/// X::Composition::NotComposable. This is a denylist of the concrete value/object
/// types; everything else built-in that is `does`-able is a role
/// (Real/Numeric/Positional/Baggy/Setty/Stringy/...) and composes fine. A
/// denylist is used (rather than an allowlist of composable roles) so new or
/// uncommon built-in roles like Baggy/Setty/Mixy are not wrongly rejected.
pub(super) fn is_non_composable_builtin(name: &str) -> bool {
    matches!(
        name,
        "Int" | "UInt" | "Str" | "Num" | "Rat" | "FatRat" | "Complex" | "Cool" | "Any" | "Mu"
    )
}

pub(crate) fn type_value_name(value: &Value) -> String {
    match value.view() {
        ValueView::Package(name) => name.resolve(),
        ValueView::ParametricRole {
            base_name,
            type_args,
        } => {
            let registered = format!(
                "{}[{}]",
                base_name.as_str(),
                type_args
                    .iter()
                    .map(type_value_name)
                    .collect::<Vec<_>>()
                    .join(",")
            );
            crate::value::value_arg_role_display::note_value_arg_role(
                &registered,
                base_name.as_str(),
                type_args,
            );
            registered
        }
        // A named argument (`:g(B)`): `parametric_role_arg_name`'s spelling,
        // not the Pair's `Str` (`"g\t"` for a type-object value).
        ValueView::Pair(..) | ValueView::ValuePair(..) => {
            crate::value::types::parametric_role_arg_name(value)
        }
        _ => value
            .to_string_value()
            .trim_start_matches('(')
            .trim_end_matches(')')
            .to_string(),
    }
}

pub(super) fn builtin_role_def() -> RoleDef {
    RoleDef {
        attributes: Vec::new(),
        attribute_built: HashMap::new(),
        methods: Default::default(),
        is_stub_role: false,
        repr: None,
        is_hidden: false,
        captured_env: None,
        wildcard_handles: Vec::new(),
        ancestor_arguments: Vec::new(),
        role_id: 0,
        attribute_conflicts: Vec::new(),
        own_attribute_names: HashSet::new(),
        deferred_body: std::sync::Arc::from([]),
        body_bind_cells: Vec::new(),
        decl_file: None,
        deferred_custom_traits: Vec::new(),
        pending_param_type_checks: Vec::new(),
    }
}

/// The refusal of a second method `method` in the package `package`.
pub(super) fn already_has_method(package: &str, method: &str) -> RuntimeError {
    RuntimeError::new(format!(
        "Package '{package}' already has a method '{method}' (did you mean to declare a multi method?)"
    ))
}

/// Intermediate representation for resolved handle specs.
pub(crate) enum ResolvedHandle {
    /// Forward `exposed` method to `target` method on the object in `attr_var`.
    Method {
        exposed: String,
        target: String,
        attr_var: String,
    },
    /// Regex-based delegation: forward methods matching `pattern`.
    Regex { attr_var: String, pattern: String },
    /// Type-based delegation: forward the methods `type_name` can do.
    Type { attr_var: String, type_name: String },
    /// Wildcard delegation: forward all unknown methods.
    WildcardHandle(String),
}

impl ResolvedHandle {
    /// The `wildcard_handles` entry of a delegation that is asked when a call
    /// finds no method; `None` for one that is a method of its own.
    // Cost: O(k), k = length of the entry.
    pub(super) fn wildcard_entry(&self) -> Option<String> {
        match self {
            Self::Method { .. } => None,
            Self::Regex { attr_var, pattern } => Some(format!("{attr_var}:regex:{pattern}")),
            Self::Type {
                attr_var,
                type_name,
            } => Some(format!("{attr_var}:type:{type_name}")),
            Self::WildcardHandle(attr_var) => Some(attr_var.clone()),
        }
    }
}

/// Apply resolved handles to methods map and wildcard handles.
pub(super) fn apply_resolved_handles(
    handles: &[ResolvedHandle],
    methods: &mut super::declared_map::DeclaredMap<Vec<MethodDef>>,
    wildcard_handles: &mut Vec<String>,
) {
    for handle in handles {
        match handle {
            ResolvedHandle::Method {
                exposed,
                target,
                attr_var,
            } => {
                methods
                    .or_default(exposed)
                    .push(make_delegation_method(attr_var, target));
            }
            other => wildcard_handles.extend(other.wildcard_entry()),
        }
    }
}

/// Create the slurpy `*@_` parameter used by delegation forwarding methods.
/// This ensures the method matches any number of positional/named arguments.
fn delegation_slurpy_param() -> ParamDef {
    ParamDef { spans: Default::default(), trait_host: Default::default(),
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: "@_".to_string(),
        default: None,
        multi_invocant: false,
        required: false,
        named: false,
        named_alias: false,
        slurpy: true,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: false,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

/// Create a delegation MethodDef that forwards method calls to `target_method`
/// on the object in `attr_var_name`.
pub(super) fn make_delegation_method(attr_var_name: &str, target_method: &str) -> MethodDef {
    MethodDef {
        value_prototype: None,
        syms: Default::default(),
        lexical_package: crate::symbol::wk::global_package(),
        lexical_import_chain: Default::default(),
        params: (vec!["@_".to_string(), "%_".to_string()]).into(),
        param_defs: (vec![delegation_slurpy_param(), delegation_double_slurpy_param()]).into(),
        body: std::sync::Arc::new(Vec::new()),
        is_rw: false,
        // The delegate's element accessors answer the element's container.
        is_raw: matches!(target_method, "AT-POS" | "AT-KEY"),
        is_private: false,
        is_multi: false,
        is_my: false,
        role_origin: None,
        original_role: None,
        return_type: None,
        compiled_code: None,
        compiled_fns: None,
        delegation: Some((attr_var_name.to_string(), target_method.to_string())),
        is_default: false,
        deprecated_message: None,
        is_submethod: false,
        is_hidden_from_backtrace: false,
        captured_env: None,
        capture_cell: None,
        source_file: None,
        role_param_bindings: None,
        nested_capture_index: None,
        captured_readonly: None,
        routine_cell: Default::default(),
        augment_epoch: 0,
    }
}

/// Create the double-slurpy `**@_` parameter for named arg forwarding.
fn delegation_double_slurpy_param() -> ParamDef {
    ParamDef { spans: Default::default(), trait_host: Default::default(),
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: "%_".to_string(),
        default: None,
        multi_invocant: false,
        required: false,
        named: false,
        named_alias: false,
        slurpy: true,
        double_slurpy: true,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: false,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

pub(crate) struct ClassDeclModifiers<'a> {
    /// The user traits to run between the type's publication and its body, as
    /// rakudo does. `None` when a compile-time shell already ran them, and on
    /// the synthesized paths.
    pub(crate) type_traits: Option<crate::vm::vm_class_traits::ClassTraits<'a>>,
    /// A `grammar` declaration (`CompiledClassDeclPlan::is_grammar`): with no
    /// inheritance parent left once its `is` traits are set aside, it
    /// inherits `Grammar` (#21410). `false` on the synthesized paths.
    pub(crate) is_grammar: bool,
    pub(crate) class_is_rw: bool,
    pub(crate) is_hidden: bool,
    pub(crate) is_lexical: bool,
    pub(crate) hidden_parents: &'a [String],
    pub(crate) does_parents: &'a [String],
    /// The subset of the `parents` argument contributed by an `also is Parent`
    /// statement in the class *body* rather than by the declaration header
    /// (`ast::Stmt::ClassDecl::body_parents`). Rakudo applies `also is` at its
    /// position in the body, so a parent named there may only become
    /// resolvable once the body has run -- brought in by a `use` inside the
    /// body, or declared by the body itself. Such a parent is therefore not an
    /// immediate X::Inheritance::UnknownParent: it is dropped from the header
    /// phase and re-resolved after `run_class_body`, before the MRO is
    /// computed. Empty for registration paths with no compiled plan available
    /// (role-pun/mixin synthesis, `augment class`).
    pub(crate) body_parents: &'a [String],
    /// Language version of the class being declared (e.g. "6.c", "6.d", "6.e").
    /// Used to determine whether submethods from composed roles should be included.
    pub(crate) language_version: &'a str,
    /// Whether the declared body is a yada stub (`...`, `!!!`, or `???`).
    /// Precomputed by the compiler at plan lowering (ADR-0019 D1), so
    /// registration never re-walks the body to judge this.
    pub(crate) is_stub: bool,
    /// `trusts SomeClass` declarations at the top level of the body,
    /// precomputed by the compiler at plan lowering (ADR-0019 D1) instead of
    /// `publish_class_shell` scanning the body for `Stmt::TrustsDecl` at
    /// registration time.
    pub(crate) trusts: &'a [Symbol],
    /// Attribute names the class declares directly in its own body,
    /// precomputed by the compiler at plan lowering (ADR-0019 D2a) instead
    /// of `run_class_body` re-scanning the body for `Stmt::HasDecl` at
    /// registration time.
    pub(crate) own_attribute_names: &'a [Symbol],
    /// Precompiled typed descriptor for each of the class's own attributes
    /// (ADR-0019 D2b remainder), keyed by attribute name, threaded down to
    /// `class_body_has_decl` via `ClassBodyCx`. Empty for registration paths
    /// with no compiled plan available (role bodies, `augment class`) —
    /// those keep building a descriptor from the raw AST statement.
    pub(crate) attr_decls: &'a [(Symbol, crate::opcode::CompiledAttrDecl)],
    /// `(alias, aliased type)` for each `constant` alias that heads a
    /// parameterized attribute type (`has CA2[uint16] $.k` under `constant CA2
    /// = CArray`), resolved by the declaring frame, whose pad the registry
    /// cannot read by name. Empty where the declaration has no such frame.
    pub(crate) attr_type_aliases: &'a [(String, String)],
    /// Precompiled runtime-resolved-name chunk for each top-level `method`/
    /// `submethod` declaration in the body (ADR-0019 D3-1), read by position
    /// in `class_body_method_decl` via `ClassBodyCx`. Empty for registration
    /// paths with no compiled plan available (`augment class`, and the
    /// role-pun/mixin synthesis paths that call this with an empty body).
    pub(crate) method_name_chunks: &'a [Option<crate::opcode::CompiledDeclExpr>],
    /// Precompiled typed mirror of each top-level `method`/`submethod`
    /// declaration in the body (ADR-0019 D3-7), position-aligned with
    /// `method_name_chunks`, threaded down to `class_body_method_decl` via
    /// `ClassBodyCx`. Empty for registration paths with no compiled plan
    /// available (the role-pun/mixin synthesis paths that call this with an
    /// empty body).
    pub(crate) method_decls: &'a [crate::opcode::CompiledMethodDecl],
    /// Names the class body `my`/`state`-declares at its own top level
    /// (ADR-0019 D6-1), precomputed by the compiler at plan lowering instead
    /// of `persist_class_body_statics` re-walking the raw body at
    /// registration time. Empty for registration paths with no compiled plan
    /// available (role-pun/mixin synthesis, `augment class`).
    pub(crate) declared_static_names: &'a [Symbol],
    /// See [`crate::opcode::CompiledClassDeclPlan::body_names`].
    pub(crate) body_names: &'a crate::opcode::ClassBodyNames,
    /// See [`crate::opcode::CompiledClassDeclPlan::nested_decl_names`].
    pub(crate) nested_decl_names: &'a [Symbol],
    /// Precompiled declaration-trait-arg chunks for each `is`/`does`/`hides`
    /// parent's bracket arguments (ADR-0019 D4-2/D4-3), position-aligned
    /// with the `parents` argument to `register_class_decl` (looked up by
    /// the plan's original parent string before any lexical/sibling
    /// remapping, then carried through the same filter that can drop a
    /// parent — see the call site). `None` at a position means either the
    /// parent had no bracket arguments or its bracket content did not parse
    /// as a clean expression list (D4-1) — `compose_class_parent_roles`
    /// falls back to re-parsing the concatenated parent string in both
    /// cases. Empty for registration paths with no compiled plan available
    /// (role-pun/mixin synthesis, `augment class`).
    pub(crate) parent_pre_args: &'a [Option<&'a [crate::opcode::DeclTraitArg]>],
    /// The ambient program-wide compiled-function pool (ADR-0019 D3-8b),
    /// threaded down to `class_body_method_decl` via `ClassBodyCx` so it can
    /// look up each `method_decls[i].compiled_routine_key` and install the
    /// main-pass-compiled bytecode (ADR-0019 D3-8a,
    /// `Compiler::compile_method_body`) directly, instead of leaving
    /// `MethodDef::compiled_code` `None` for the registration-time
    /// throwaway-compile fallback (`compile_method_def_in_place_with_dist`)
    /// to fill in later. Call sites with no compiled plan available
    /// (role-pun/mixin synthesis, `augment class`) pass an empty table —
    /// harmless, since their `method_decls` is empty too, so the lookup is
    /// never reached.
    pub(crate) compiled_fns: &'a crate::opcode::CompiledFns,
    /// Precomputed, position-aligned, typed mirror of the body statement
    /// walk (ADR-0019 D6-3a-c), threaded down to `run_class_body` so its
    /// small statement arms can run a precompiled chunk instead of
    /// on-the-fly compiling the raw statement (D6-3d/e). Empty for
    /// registration paths with no compiled plan available (role-pun/mixin
    /// synthesis, `augment class`) — those keep the on-the-fly
    /// `run_block_raw` path unconditionally, same as an empty body.
    pub(crate) body_plan: &'a [crate::opcode::ClassBodyOp],
    /// True for a hoisted forward-reference shell's throwaway
    /// registration (`hoist_type_decl_shells`): the shell composes roles
    /// too (so a forward reference sees role-provided methods), but its
    /// registration is superseded at runtime by the real, source-position
    /// declaration re-registering later. A role's deferred body must
    /// therefore run again at that real registration even though the shell
    /// already ran it once for the same (class, role) pair — the
    /// class/role composition memo (`Registry::composed_role_bodies`) is
    /// exempted for a hoisted-shell pass so it does not "use up" the one
    /// real run the shell's own (usually-discarded) execution shouldn't
    /// count as. `t/run-nested-role-body.t`'s `$side = @outer.elems * 100`
    /// caught a regression here: memoising the shell's run left the real
    /// declaration's run skipped, so `$side` never got set.
    /// The declaration's compile-time shell already dispatched its
    /// `trait_mod:<is>` traits (#12708), so a role those traits mixed into
    /// the class's HOW (`$class.HOW does R`) is current, not stale: the
    /// in-place registration must keep it, since the traits do not run again.
    pub(crate) traits_ran_in_shell: bool,
    pub(crate) is_hoisted_shell: HoistedShell,
}

/// Which kind of hoisted declaration-only shell a class registration is,
/// if any (see [`ClassDeclModifiers::is_hoisted_shell`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum HoistedShell {
    /// The real, source-position declaration.
    No,
    /// A unit-level forward-reference shell (`hoist_type_decl_shells`). It
    /// runs no composed role body: the real declaration runs later in the
    /// same scope and its run is the only one (#21526).
    Forward,
    /// A shell of a declaration nested in code (`Stmt::NestedTypeShells`,
    /// #10470). It is the compile-time composition Rakudo performs: it runs
    /// at BEGIN time, at the declaration's place among the unit's BEGIN-time
    /// effects, and runs the composed roles' bodies through the composition
    /// memo (#10494), so the in-place registration, which repeats on every
    /// entry of the enclosing code, runs them no more. That registration
    /// rebuilds the composed methods and gives them back the captures the
    /// shell's body run filed
    /// (`Interpreter::reapply_composed_nested_method_captures`).
    Nested,
}

impl HoistedShell {
    // Cost: O(1).
    pub(crate) fn is_shell(self) -> bool {
        self != HoistedShell::No
    }
}

pub(super) fn parse_role_type_args(input: &str) -> Vec<String> {
    split_balanced_comma_list(input)
}

pub(super) fn looks_like_type_arg_expr(input: &str) -> bool {
    let trimmed = input.trim();
    if trimmed.is_empty() {
        return false;
    }
    trimmed.chars().all(|ch| {
        ch.is_ascii_alphanumeric()
            || matches!(
                ch,
                ':' | '?' | '_' | '[' | ']' | '(' | ')' | ',' | ' ' | '\t'
            )
    })
}

/// Whether the role argument `input` is spelled like a type: `P::T`,
/// `Str:D(Numeric)`. A call (`f(3)`) or a constant (`P::K`) may be spelled the
/// same way: [`Interpreter::role_arg_names_type`] tells them apart.
// Cost: O(|input|).
pub(super) fn is_spelled_like_type(input: &str) -> bool {
    let trimmed = input.trim();
    // Colonpair syntax like `:a(1)` or `:foo(42)` is a named argument, not a type.
    if trimmed.starts_with(':')
        && trimmed
            .chars()
            .nth(1)
            .is_some_and(|c| c.is_ascii_lowercase())
    {
        return false;
    }
    // A type minted under an already used name (`new_type(:name<Foo>)` twice)
    // is stored under `Foo\0<digits>`: a registry key, not source text.
    if is_site_keyed_type_name(trimmed) {
        return true;
    }
    // `(1,2)`, `[1,2]` and `3` begin no type.
    trimmed.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_' || c == ':')
        && looks_like_type_arg_expr(trimmed)
        && (trimmed.contains(':')
            || trimmed.contains('(')
            || crate::qualified::is_qualified_str(trimmed))
}

/// Whether `name` is the storage key of a type that shares its name with an
/// earlier one: the bare name, a NUL, then digits (`Foo\0123`). The bare name
/// is whatever `new_type(:name)` was given (`typed_child_untyped-parent` has a
/// hyphen), so only the NUL-and-digits suffix, which source text cannot hold,
/// identifies the key.
// Cost: O(|name|).
fn is_site_keyed_type_name(name: &str) -> bool {
    let Some((bare, id)) = name.split_once('\u{0}') else {
        return false;
    };
    !id.is_empty()
        && id.bytes().all(|b| b.is_ascii_digit())
        && !bare.is_empty()
}

/// Substitute type parameters in a method definition.
/// E.g., if type_subs = [("T", "Str:D(Numeric)")], then any param with
/// type_constraint "T" becomes "Str:D(Numeric)".
pub(super) fn substitute_type_params_in_method(
    method: &MethodDef,
    type_subs: &[(String, String)],
) -> MethodDef {
    fn replace_type_name(type_name: &str, type_subs: &[(String, String)]) -> String {
        for (param_name, replacement) in type_subs {
            if type_name == param_name {
                return replacement.clone();
            }
        }
        type_name.to_string()
    }

    /// The boxed type of a type parameter bound to a native one, as a scalar
    /// parameter and a return type take it: `T:D` of `R[int]` is `Int:D`.
    // Cost: O(n * s), n = length of `type_name`, s = substitutions.
    fn boxed_replacement(type_name: &str, type_subs: &[(String, String)]) -> Option<String> {
        let (base, smiley) = crate::runtime::types::strip_type_smiley(type_name);
        let (_, replacement) = type_subs.iter().find(|(param, _)| param == base)?;
        let boxed = crate::runtime::box_native::boxed_type_name(replacement)?;
        Some(format!("{boxed}{}", smiley.unwrap_or_default()))
    }

    fn substitute_param_def(pd: &ParamDef, type_subs: &[(String, String)]) -> ParamDef {
        let mut new_pd = pd.clone();
        if let Some(tc) = &new_pd.type_constraint {
            let aggregate = pd.name.starts_with(['@', '%', '&']);
            let boxed = if aggregate { None } else { boxed_replacement(tc, type_subs) };
            new_pd.type_constraint =
                Some(boxed.unwrap_or_else(|| replace_type_name(tc, type_subs)));
        }
        if let Some(sub) = &new_pd.sub_signature {
            new_pd.sub_signature = Some(
                sub.iter()
                    .map(|p| substitute_param_def(p, type_subs))
                    .collect(),
            );
        }
        if let Some(outer) = &new_pd.outer_sub_signature {
            new_pd.outer_sub_signature = Some(
                outer
                    .iter()
                    .map(|p| substitute_param_def(p, type_subs))
                    .collect(),
            );
        }
        if let Some((sig_params, sig_ret)) = &new_pd.code_signature {
            let next_params = sig_params
                .iter()
                .map(|p| substitute_param_def(p, type_subs))
                .collect();
            let next_ret = sig_ret.as_ref().map(|r| replace_type_name(r, type_subs));
            new_pd.code_signature = Some((next_params, next_ret));
        }
        new_pd
    }

    let new_param_defs = method
        .param_defs
        .iter()
        .map(|pd| substitute_param_def(pd, type_subs))
        .collect::<Vec<_>>()
        .into();
    MethodDef {
        value_prototype: method.value_prototype.clone(),
        syms: Default::default(),
        lexical_package: method.lexical_package,
        lexical_import_chain: method.lexical_import_chain.clone(),
        params: method.params.clone(),
        param_defs: new_param_defs,
        body: method.body.clone(),
        is_rw: method.is_rw,
        is_raw: method.is_raw,
        is_private: method.is_private,
        is_multi: method.is_multi,
        is_my: method.is_my,
        role_origin: method.role_origin.clone(),
        original_role: method.original_role.clone(),
        return_type: method
            .return_type
            .as_deref()
            .and_then(|written| boxed_replacement(written, type_subs))
            .or_else(|| method.return_type.clone()),
        compiled_code: method.compiled_code.clone(),
        compiled_fns: method.compiled_fns.clone(),
        delegation: method.delegation.clone(),
        is_default: method.is_default,
        deprecated_message: method.deprecated_message.clone(),
        is_submethod: method.is_submethod,
        is_hidden_from_backtrace: method.is_hidden_from_backtrace,
        // Carried over like every other field: a role declared inside a routine
        // records its methods' lexical captures on its own `MethodDef`s, and a
        // PARAMETERIZED role reaches its composing class through here rather
        // than through the plain `md.clone()` path. Dropping it made
        // `sub f { my $v = 8; role P[::T] { method go { $v } };
        // class H does P[Int] {}; H.new }` read `Nil`.
        captured_env: method.captured_env.clone(),
        capture_cell: method.capture_cell.clone(),
        source_file: method.source_file.clone(),
        role_param_bindings: method.role_param_bindings.clone(),
        nested_capture_index: method.nested_capture_index,
        captured_readonly: method.captured_readonly.clone(),
        routine_cell: Default::default(),
        augment_epoch: 0,
    }
}

/// Resolve role pseudo-types after a role method is copied into a concrete
/// class. `::?CLASS` names the class receiving the role, while `::?ROLE` names
/// the role that originally declared the method. Keep the transformation on
/// the copied `MethodDef`: the role's own definition must retain the pseudo
/// types until a consuming class (or a role pun) provides their meaning.
pub(super) fn resolve_role_pseudo_types_in_method(
    method: &mut MethodDef,
    class_name: &str,
    role_name: &str,
) {
    fn resolve_type_name(type_name: &str, class_name: &str, role_name: &str) -> String {
        type_name
            .replace("::?CLASS", class_name)
            .replace("::?ROLE", role_name)
    }

    fn resolve_param_def(pd: &ParamDef, class_name: &str, role_name: &str) -> ParamDef {
        let mut resolved = pd.clone();
        if let Some(type_constraint) = &resolved.type_constraint {
            resolved.type_constraint =
                Some(resolve_type_name(type_constraint, class_name, role_name));
        }
        if let Some(sub_signature) = &resolved.sub_signature {
            resolved.sub_signature = Some(
                sub_signature
                    .iter()
                    .map(|p| resolve_param_def(p, class_name, role_name))
                    .collect(),
            );
        }
        if let Some(outer_sub_signature) = &resolved.outer_sub_signature {
            resolved.outer_sub_signature = Some(
                outer_sub_signature
                    .iter()
                    .map(|p| resolve_param_def(p, class_name, role_name))
                    .collect(),
            );
        }
        if let Some((signature_params, signature_return)) = &resolved.code_signature {
            let resolved_params = signature_params
                .iter()
                .map(|p| resolve_param_def(p, class_name, role_name))
                .collect();
            let resolved_return = signature_return
                .as_ref()
                .map(|r| resolve_type_name(r, class_name, role_name));
            resolved.code_signature = Some((resolved_params, resolved_return));
        }
        resolved
    }

    method.param_defs = method
        .param_defs
        .iter()
        .map(|pd| resolve_param_def(pd, class_name, role_name))
        .collect::<Vec<_>>()
        .into();
    // The rebuilt `param_defs` must not keep a name cache filled from the old.
    method.syms = Default::default();
    method.return_type = method
        .return_type
        .as_ref()
        .map(|rt| resolve_type_name(rt, class_name, role_name));
}

/// Context threaded through the `$!attr` declaration validators so that an
/// undeclared private attribute can be reported as a fully-populated
/// `X::Attribute::Undeclared` (with `package-name`/`package-kind`).
pub(crate) struct AttrValidationCtx<'a> {
    pub(crate) attrs: &'a HashSet<String>,
    pub(crate) pkg_name: &'a str,
    pub(crate) pkg_kind: &'a str,
}

/// Extract the language revision letter from a version string like "6.c", "6.d", "6.e".
pub(super) fn language_revision_letter(version: &str) -> String {
    // Version is like "6.c", "6.d", "6.e" — extract the letter after the dot
    if let Some(letter) = version.strip_prefix("6.") {
        letter.chars().next().unwrap_or('c').to_string()
    } else {
        "c".to_string()
    }
}

impl Interpreter {
    /// Apply `handles` specifications to a class definition. A name the class
    /// already has a method or an accessor of is refused, as a second
    /// `method` of that name is.
    // Cost: O(h * a), h = forwarded names, a = attributes of the class.
    pub(crate) fn apply_handle_specs(
        &mut self,
        class_name: &str,
        specs: &[HandleSpec],
        attr_var_name: &str,
        class_def: &mut ClassDef,
    ) -> Result<(), RuntimeError> {
        let resolved = self.resolve_handle_specs_to_names(specs, attr_var_name);
        // ADR-0019 F4c-9b: unlike `apply_handle_specs_to_role` below, the
        // class path writes methods straight to the registry -- there is no
        // `ClassDef::methods` for `apply_resolved_handles`' shared
        // implementation to target anymore (`RoleDef::methods` stays out of
        // scope for the registry index, see the F4c design note section
        // (1), so the role path keeps using that shared helper unchanged).
        let owner = Symbol::intern(class_name);
        let mut registry = self.types.registry_mut();
        for handle in &resolved {
            match handle {
                ResolvedHandle::Method {
                    exposed,
                    target,
                    attr_var,
                } => {
                    let has_method = registry
                        .user_method_overloads(class_name, exposed)
                        .is_some_and(|defs| {
                            defs.iter()
                                .any(|d| d.role_origin.is_none() && !d.is_private && !d.is_multi)
                        });
                    if has_method
                        || class_def
                            .attributes
                            .iter()
                            .any(|a| a.is_public && a.name == *exposed)
                    {
                        return Err(already_has_method(class_name, exposed));
                    }
                    registry.push_user_method(
                        owner,
                        Symbol::intern(exposed),
                        make_delegation_method(attr_var, target),
                    );
                }
                other => class_def.wildcard_handles.extend(other.wildcard_entry()),
            }
        }
        Ok(())
    }

    /// Apply `handles` specifications to a role definition.
    pub(crate) fn apply_handle_specs_to_role(
        &mut self,
        specs: &[HandleSpec],
        attr_var_name: &str,
        role_def: &mut RoleDef,
    ) {
        let resolved = self.resolve_handle_specs_to_names(specs, attr_var_name);
        apply_resolved_handles(
            &resolved,
            &mut role_def.methods,
            &mut role_def.wildcard_handles,
        );
    }

    /// Resolve handle specs to concrete (exposed_name, target_method, attr_var_name) tuples
    /// or wildcard/regex entries. This step only reads from self (immutable borrow).
    pub(crate) fn resolve_handle_specs_to_names(
        &mut self,
        specs: &[HandleSpec],
        attr_var_name: &str,
    ) -> Vec<ResolvedHandle> {
        let mut result = Vec::new();
        for spec in self.expand_handle_specs(specs) {
            match spec {
                HandleSpec::Name(name) => {
                    result.push(ResolvedHandle::Method {
                        exposed: name.clone(),
                        target: name,
                        attr_var: attr_var_name.to_string(),
                    });
                }
                HandleSpec::Rename { exposed, target } => {
                    result.push(ResolvedHandle::Method {
                        exposed: exposed.clone(),
                        target: target.clone(),
                        attr_var: attr_var_name.to_string(),
                    });
                }
                HandleSpec::Type(type_name) => {
                    result.push(ResolvedHandle::Type {
                        attr_var: attr_var_name.to_string(),
                        type_name,
                    });
                }
                HandleSpec::Regex(pattern) => {
                    result.push(ResolvedHandle::Regex {
                        attr_var: attr_var_name.to_string(),
                        pattern: pattern.clone(),
                    });
                }
                HandleSpec::Wildcard => {
                    result.push(ResolvedHandle::WildcardHandle(attr_var_name.to_string()));
                }
                // Expression-backed specs are consumed by `expand_handle_specs`.
                // Keep this arm non-panicking for callers that provide a spec
                // list from a partially-composed declaration.
                HandleSpec::Expr(_) => {}
            }
        }
        result
    }

    /// Evaluate expression-backed `handles` entries and turn their positional
    /// values into ordinary method-name specs. A scalar value is one method
    /// name; a list-like value contributes one name per element.
    pub(crate) fn expand_handle_specs(&mut self, specs: &[HandleSpec]) -> Vec<HandleSpec> {
        self.expand_handle_specs_with(specs, &[])
    }

    /// [`Self::expand_handle_specs`] for an attribute whose expression entries
    /// were compiled in the declaring scope: `exprs` holds one chunk per
    /// `HandleSpec::Expr`, in order, so a constant the expression names is
    /// visible (#21992). An entry without a chunk is evaluated from its AST.
    // Cost: O(s) plus the cost of each expression entry.
    pub(crate) fn expand_handle_specs_with(
        &mut self,
        specs: &[HandleSpec],
        exprs: &[crate::opcode::DeclTraitArg],
    ) -> Vec<HandleSpec> {
        let mut expanded = Vec::new();
        let mut exprs = exprs.iter();
        for spec in specs {
            match spec {
                HandleSpec::Expr(expr) => {
                    let value = match exprs.next() {
                        Some(arg) => self.eval_decl_trait_arg(arg),
                        None => self.eval_block_value(&[crate::ast::Stmt::Expr((**expr).clone())]),
                    };
                    // A bare name that is no term names a method.
                    if let crate::ast::Expr::BareWord(name) = &**expr
                        && value.as_ref().map_or(true, |v| v.as_str() == Some(name.as_str()))
                    {
                        // A method's `handles` has no chunk: a type of the
                        // enclosing block is found by its lexical name.
                        let key = self
                            .resolve_lexical_type_key(name)
                            .unwrap_or_else(|| name.clone());
                        expanded.push(if self.has_type(&key) {
                            HandleSpec::Type(key)
                        } else {
                            HandleSpec::Name(key)
                        });
                        continue;
                    }
                    // A Hash or Map is a matcher, as any non-Positional,
                    // non-Pair value is in rakudo: a method delegates under
                    // its own name when it is a key (`handles { up => "uc" }`
                    // forwards `.up`, not to `.uc`; #22991).
                    if let Ok(value) = &value
                        && let ValueView::Hash(map) = value.deref_container().view()
                    {
                        for key in map.map.keys() {
                            expanded.push(HandleSpec::Name(key.to_string()));
                        }
                        continue;
                    }
                    if let Ok(value) = value
                    {
                        // Each item reads as a `handles` thunk's value does: a
                        // name, a pair that renames (`handles«:exposed<target>»`),
                        // a type or a regex.
                        for item in crate::runtime::utils::value_to_list(&value) {
                            if crate::runtime::attribute_handles_trait::handle_specs_from_value(
                                &item,
                                1,
                                &mut expanded,
                            )
                            .is_err()
                            {
                                expanded.push(HandleSpec::Name(item.to_string_value()));
                            }
                        }
                    }
                }
                other => expanded.push(other.clone()),
            }
        }
        expanded
    }

    /// The method names a user class `type_name` answers to: its own, its
    /// parents' and its composed roles'. Empty for a built-in type. Rakudo
    /// offers these beside the built-in ones in an `X::Method::NotFound` tip.
    /// An enum answers to the methods of its values' type.
    // Cost: O(m), m = methods declared along the MRO and its roles (error path only).
    pub(crate) fn user_method_names_for_suggestions(&mut self, type_name: &str) -> Vec<String> {
        if !self.types.registry().classes.contains_key(type_name) {
            let Some(base) = self.enum_value_type(type_name) else {
                return Vec::new();
            };
            return super::did_you_mean::candidate_names(&base)
                .iter()
                .map(|name| name.to_string())
                .collect();
        }
        let mut names: Vec<String> = Vec::new();
        // A user grammar is a `Grammar`, hence a `Match` and a `Capture`: the
        // methods Rakudo declares on those (`TOP` suggests `to`) are offered too.
        if self.class_is_grammar(type_name) {
            for builtin in ["Grammar", "Match", "Capture"] {
                for &name in super::did_you_mean::candidate_names(builtin).iter() {
                    if !names.iter().any(|n| n == name) {
                        names.push(name.to_string());
                    }
                }
            }
        }
        let mro = self.types.class_mro(type_name);
        // What Rakudo declares on the built-in classes and roles among them
        // (`class A is Supply`, `does Positional`).
        let mut built_in: rustc_hash::FxHashSet<&'static str> = rustc_hash::FxHashSet::default();
        let mut offer_built_in = |owner: &str, names: &mut Vec<String>| {
            let base = owner.split_once('[').map_or(owner, |(base, _)| base);
            for &name in crate::builtins::method_introspection::snapshot_declared_base(base) {
                if !name.starts_with('!')
                    && built_in.insert(name)
                    && !names.iter().any(|n| n == name)
                {
                    names.push(name.to_string());
                }
            }
        };
        for class in mro.iter() {
            let class = class.resolve();
            if !matches!(class.as_str(), "Any" | "Mu") {
                offer_built_in(&class, &mut names);
            }
            for name in self.types.collect_type_method_names(&class) {
                if !names.contains(&name) {
                    names.push(name);
                }
            }
            let composed = self
                .types.registry()
                .class_composed_roles
                .get(class.as_str())
                .cloned()
                .unwrap_or_default();
            for role in composed {
                offer_built_in(&role, &mut names);
                for name in self.types.collect_type_method_names(&role) {
                    if !names.contains(&name) {
                        names.push(name);
                    }
                }
            }
        }
        // The accessors of the public attributes (`has $.attr`).
        for attr in self.types.collect_class_attributes_display_order(type_name) {
            if attr.is_public && !names.contains(&attr.name) {
                names.push(attr.name);
            }
        }
        // A private method (`method !m`) is not callable as `.m`.
        let private: Vec<String> = self
            .class_private_method_entries(type_name)
            .into_iter()
            .map(|(name, _)| name)
            .collect();
        names.retain(|n| !n.starts_with('!') && !private.contains(n));
        names
    }


    /// Qualify a bare inheritance-parent name with the current package when a
    /// same-named sibling class/role is declared there. Inside
    /// `module M { class X is Exception {}; class X::Decode is X {} }`, the parent
    /// `X` collides with the built-in `X::` exception namespace; without this the
    /// MRO links `X::Decode` to the built-in namespace (an unknown parent, so it
    /// falls back to `Any`) instead of the module-local `M::X`.
    ///
    /// Rewrites a name when `{current_package}::{name}` names a registered
    /// class/role. Type arguments, when present, are kept on the qualified
    /// base (`Packet[Type::Connect]` becomes `M::Packet[Type::Connect]`). A
    /// module-local class lexically shadows any same-named outer or built-in
    /// type, so the package-qualified sibling is preferred even when a bare
    /// built-in of that name also exists (e.g. `X`, which is registered as the
    /// built-in `X::` exception namespace class); genuine built-in and
    /// cross-package parents, which have no current-package-qualified sibling,
    /// are left untouched.
    ///
    /// A *nested* parent name is qualified the same way — the third link of
    /// `class X {}; class X::Decode is X {}; class X::Decode::Length is X::Decode {}`
    /// inside a module has to reach `M::X::Decode`, not a bare `X::Decode` that
    /// nothing declared.
    pub(crate) fn qualify_sibling_parent_name(&self, parent: &str) -> String {
        let (base, suffix) = parent
            .find('[')
            .map(|start| (&parent[..start], &parent[start..]))
            .unwrap_or((parent, ""));
        // The `Grammar` metatype, when it appears as an inheritance parent, is the
        // implicit default parent the parser auto-adds to every grammar. In Raku a
        // grammar with no explicit `is` clause always inherits the *core* `Grammar`
        // Cursor, even inside a `module M` that declares its own `grammar Grammar`
        // (which qualifies to `M::Grammar`). Without this guard a sibling grammar
        // like `grammar Schema::JSON` in the same module would qualify its default
        // `Grammar` parent to `M::Grammar` and wrongly inherit that user grammar's
        // tokens/actions/`parse` override (the YAMLish `Schema::*` reduce bug).
        // Direct references (`Grammar.parse`) still resolve to the module-local
        // grammar via bare-word resolution, so the module-local shadow is intact.
        if base == "Grammar" {
            return parent.to_string();
        }
        let pkg = self.current_package();
        if crate::qualified::is_global_package(crate::qualified::known_symbol(&pkg)) {
            return parent.to_string();
        }
        let qualified = crate::qualified::qualified_text(&pkg, base)
            .as_str()
            .to_string();
        let registered = {
            let reg = self.types.registry();
            reg.classes.contains_key(&qualified) || reg.roles.contains_key(&qualified)
        };
        if registered {
            format!("{qualified}{suffix}")
        } else {
            parent.to_string()
        }
    }

    /// Keep a self-named core role in a class header bound to the core role.
    ///
    /// A declaration such as `unit package P; class Iterator does Iterator {}`
    /// has a package-qualified class name, but the bare `Iterator` on the
    /// right-hand side still names the core role.  The ordinary sibling
    /// qualification pass runs after the class shell is published and would
    /// otherwise rewrite that parent to `P::Iterator`, the class being defined.
    pub(crate) fn qualify_class_header_parent_name(
        &self,
        child_name: &str,
        parent: &str,
        does_parents: &[String],
    ) -> String {
        if self.is_self_named_builtin_role_parent(child_name, parent, does_parents) {
            parent.to_string()
        } else {
            self.qualify_sibling_parent_name(parent)
        }
    }

    /// Resolve a class-header parent while preserving the self-named core-role
    /// spelling described by [`Self::qualify_class_header_parent_name`].
    pub(crate) fn resolve_class_header_parent_name(
        &self,
        child_name: &str,
        parent: &str,
        does_parents: &[String],
    ) -> String {
        // A role's pun class composes exactly that role (#18233, see
        // `register_class_decl`).
        if self.is_self_named_builtin_role_parent(child_name, parent, does_parents)
            || crate::runtime::role_plain_pun::plain_role_pun_source(child_name) == Some(parent)
        {
            parent.to_string()
        } else {
            let resolved = self.resolve_declared_type_name(parent);
            if resolved == parent
                && let Some(aliased) = self.child_package_type_alias(child_name, parent)
            {
                return aliased;
            }
            resolved
        }
    }

    /// A short parent name the declaring compunit imported for its own scope
    /// (`use A::B::Base; unit class A::B::Kid is Base`): the `use` filed the
    /// alias under the package that was current when it ran, which the class
    /// header's own running package may not reach, so also walk up from the
    /// child's own name. Only a name nothing registers directly is aliased.
    // Cost: O(d), d = `::` segments of the child name.
    pub(crate) fn child_package_type_alias(&self, child_name: &str, parent: &str) -> Option<String> {
        let (base, suffix) = parent.split_once('[').map_or((parent, ""), |(b, _)| {
            (b, &parent[b.len()..])
        });
        if base.is_empty() || crate::qualified::is_qualified_str(base) {
            return None;
        }
        let child = crate::value::user_facing_type_name(child_name);
        let target = Self::lookup_in_package_chain(&self.types.package_type_aliases, &child, base)?;
        if self.has_type_direct(base) || !self.has_type_direct(target) {
            return None;
        }
        Some(format!("{target}{suffix}"))
    }

    pub(crate) fn is_self_named_builtin_role_parent(
        &self,
        child_name: &str,
        parent: &str,
        does_parents: &[String],
    ) -> bool {
        let base = parent
            .split_once('[')
            .map(|(base, _)| base)
            .unwrap_or(parent);
        let child_name = crate::value::user_facing_type_name(child_name);
        let child_short =
            crate::qualified::last_segment(crate::qualified::known_symbol(&child_name)).as_str();
        does_parents.iter().any(|candidate| candidate == parent)
            && base == child_short
            && crate::runtime::types::is_builtin_role_name(base)
    }

    pub(crate) fn resolve_declared_type_name(&self, name: &str) -> String {
        let (base, suffix) = if let Some(bracket) = name.find('[') {
            (&name[..bracket], &name[bracket..])
        } else {
            (name, "")
        };
        let lookup = crate::qualified::type_capture_name(base).unwrap_or(base);
        // Well-known builtin parent types should not be resolved to a
        // package-scoped variant (e.g. "Grammar" → "HTTP::Parser::Grammar").
        if !crate::qualified::is_qualified_str(lookup)
            && matches!(
                lookup,
                "Any"
                    | "Cool"
                    | "Mu"
                    | "Grammar"
                    | "Match"
                    | "Int"
                    | "Str"
                    | "Num"
                    | "Rat"
                    | "Bool"
                    | "IO"
                    | "Exception"
                    | "Stash"
                    | "PseudoStash"
            )
        {
            return format!("{}{}", lookup, suffix);
        }
        // A lexical class can shadow a package class with the same
        // source-facing qualified name (`module M { my class C is M::C {} }`).
        // For a qualified parent spelling, prefer the actual package member
        // over the lexical env binding that the declaration installed for its
        // own source name. Bare parent names still go through the lexical env
        // remapping in the VM, so explicit `my class C is C` remains a genuine
        // self-inheritance error.
        if crate::qualified::is_qualified_str(lookup) {
            let registry = self.types.registry();
            if registry.classes.contains_key(lookup)
                || registry.roles.contains_key(lookup)
                || registry.enum_types.contains_key(lookup)
            {
                return format!("{}{}", lookup, suffix);
            }
            // `constant VT = Some::Pkg; role R does VT::Node`: the leading
            // component names a package through a constant.
            if let Some(real) = self.resolve_package_alias_prefix(lookup) {
                let registry = self.types.registry();
                if registry.classes.contains_key(real.as_str())
                    || registry.roles.contains_key(real.as_str())
                    || registry.enum_types.contains_key(real.as_str())
                {
                    return format!("{}{}", real, suffix);
                }
            }
            // A core type that no registry holds (`RakuAST::Name`) is not the
            // `Name` its last part happens to mean here.
            if lookup.starts_with("RakuAST::") && crate::rakuast::is_registered_type_object(lookup) {
                return format!("{lookup}{suffix}");
            }
        }
        // A compiler-qualified spelling (`M::Backend` for `does Backend` in
        // `unit module M`) can name the bare namespace a nested declaration
        // vivified (`class Backend::Q` makes `M::Backend`); that is no type,
        // so it must not shadow the imported role the bare name means. Only a
        // real type, or the name as given, answers here (Rakuish, #22496).
        let qualified_namespace_only = |pkg: &str| {
            crate::qualified::is_qualified_str(lookup) && pkg == lookup && !registry_has_lookup(self, pkg)
        };
        if let ValueView::Package(pkg) = self.resolve_indirect_type_name(lookup).view()
            && !qualified_namespace_only(pkg.as_str())
        {
            return format!("{}{}", pkg.resolve(), suffix);
        }
        if let Some(ValueView::Package(pkg)) = self.env.get(lookup).map(Value::view)
            && !qualified_namespace_only(pkg.as_str())
        {
            return format!("{}{}", pkg.resolve(), suffix);
        }
        // A bare binding this frame hides (a block-scoped `use`'s import of
        // the name, ADR-8751) is no binding of its own: the program's own
        // `my role`/`my class` answers through its type-only key.
        if !crate::qualified::is_qualified_str(lookup)
            && let Some(sym) = Symbol::lookup(lookup)
            && self.env.frame_hides_unit_name(sym)
            && let Some(ValueView::Package(pkg)) =
                self.lexical_type_binding_sym(sym).as_ref().map(Value::view)
        {
            return format!("{}{}", pkg.resolve(), suffix);
        }
        // A short name a module imported for its OWN scope (`package_type_alias`)
        // is not necessarily in `env`: a re-`use` of an already-loaded module (the
        // module's exports were first imported into a *different* importer, e.g. a
        // transitively-`use`d role's own compunit) takes a short-circuit path that
        // never writes the bare env binding for THIS importer — see
        // `use_module_with_tags_inner`'s already-loaded branch. `has_type` (general
        // type-name validity, consulted by e.g. bareword `.^name` resolution)
        // already falls back to this alias table; `is`/`does`/`hides` parent
        // resolution must too, or a `does`-role imported this way is wrongly
        // rejected as an unknown typename (ecosystem `IP::Addr`'s `IPv4-Basic`).
        if !crate::qualified::is_qualified_str(lookup)
            && let Some(resolved) = self.package_type_alias(lookup)
        {
            return format!("{}{}", resolved, suffix);
        }
        // Fallback: when a compile-time pre-qualified name like `M::C1` cannot
        // be resolved (e.g. because `C1` lives outside module `M`), try the
        // bare suffix (`C1`).  This handles cross-package parents in classes
        // declared inside a `unit module`/`unit class` body.
        if crate::qualified::is_qualified_str(lookup) {
            let bare = crate::qualified::split_qualified(crate::qualified::known_symbol(lookup))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
                .map(|(_, b)| b)
                .unwrap_or(lookup);
            // Single guard for all four lookups (avoids stacking read guards).
            let needs_bare = {
                let registry = self.types.registry();
                !registry.classes.contains_key(lookup)
                    && !registry.roles.contains_key(lookup)
                    && (registry.classes.contains_key(bare) || registry.roles.contains_key(bare))
            };
            if needs_bare {
                return format!("{}{}", bare, suffix);
            }
            // The bare name may be a short alias a `use` installed for a type
            // declared under a longer name (`unit class A::B::T is export`
            // imported into `unit module M; class C is T`, pre-qualified `M::T`).
            if !registry_has_lookup(self, lookup)
                && let Some(resolved) = self.package_type_alias(bare)
            {
                return format!("{}{}", resolved, suffix);
            }
            if let ValueView::Package(pkg) = self.resolve_indirect_type_name(bare).view() {
                let resolved = pkg.resolve();
                if self.types.registry().classes.contains_key(resolved.as_str())
                    || self.types.registry().roles.contains_key(resolved.as_str())
                {
                    return format!("{}{}", resolved, suffix);
                }
            }
        }
        name.to_string()
    }
}

/// True when `name` is itself a registered class or role.
fn registry_has_lookup(interp: &Interpreter, name: &str) -> bool {
    let registry = interp.types.registry();
    registry.classes.contains_key(name) || registry.roles.contains_key(name)
}

impl crate::runtime::type_state::TypeState {
    /// Collect method names from a class or role by name.
    fn collect_type_method_names(&self, type_name: &str) -> Vec<String> {
        let mut names = Vec::new();
        let registry = self.registry();
        if registry.classes.contains_key(type_name) {
            // ADR-0019 F4c-1: enumerate via the canonical reverse index
            // instead of `class_def.methods.keys()` (zero-mismatch
            // shadow-checked across the full local `t/` suite before this
            // cutover). The existence check stays on `classes` -- an empty
            // `owner_method_names(type_name)` cannot distinguish "no class of
            // this name" from "a class with zero declared methods", and only
            // the former should fall through to the role branch below.
            names.extend(
                registry
                    .owner_method_names(type_name)
                    .iter()
                    .map(Symbol::resolve),
            );
        } else if let Some(role_def) = registry.roles.get(type_name) {
            names.extend(role_def.methods.keys().cloned());
            // Also include methods from composed roles
            if let Some(composed) = self.registry().class_composed_roles.get(type_name) {
                for role_name in composed {
                    if let Some(rd) = self.registry().roles.get(role_name) {
                        for key in rd.methods.keys() {
                            if !names.contains(key) {
                                names.push(key.clone());
                            }
                        }
                    }
                }
            }
        }
        // A metamethod (`method ^foo`) is the HOW's, not the type's.
        names.retain(|name| !name.starts_with('^'));
        names
    }
}
