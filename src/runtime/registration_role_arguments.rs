//! The type arguments a role method or attribute was composed with.
//!
//! `role O[::X] does I[X]` copies the members of `I` into `O`. Their own
//! parameters (`K` of `role I[::K]`) are bound there and then, not by whatever
//! `O` or a class above it calls its parameters: two roles may both say `T`,
//! and one role may do `I` twice with other arguments (#23737). So each copied
//! member carries its bindings (`role_param_bindings`). An argument that is a
//! parameter of `O` has no value until `O` itself is composed: it is held as a
//! placeholder ([`forwarded_param`]), which the next composition fills in.

use std::sync::Arc;

use super::*;
use crate::runtime::types::{binds_as_code_variable, role_type_capture_marker, type_capture_marker_key};

/// The parameter bindings of a composed role member, with the capture markers
/// and `&name` aliases a composition installs next to them.
pub(crate) type RoleArguments = Arc<Vec<(String, Value)>>;

/// Stands for the value of the parameter `name` of the role being declared.
/// The NUL keeps it apart from every type a program can name.
// Cost: O(n), n = bytes of the name.
pub(super) fn forwarded_param(name: &str) -> Value {
    Value::package(Symbol::intern(&format!("\u{0}{name}")))
}

/// The parameter a [`forwarded_param`] value stands for.
// Cost: O(1).
pub(super) fn forwarded_param_name(value: &Value) -> Option<&'static str> {
    match value.view() {
        ValueView::Package(name) => name.as_str().strip_prefix('\u{0}'),
        _ => None,
    }
}

/// The bindings of parameters `names` to `values`.
// Cost: O(p), p = parameters.
pub(super) fn role_arguments<'a>(
    pairs: impl IntoIterator<Item = (&'a String, &'a Value)>,
) -> RoleArguments {
    let mut bindings = Vec::new();
    for (name, value) in pairs {
        bindings.push((name.clone(), value.clone()));
        if forwarded_param_name(value).is_some() {
            continue;
        }
        bindings.extend(role_type_capture_marker(name, value));
        if binds_as_code_variable(value) && !name.starts_with('&') {
            bindings.push((format!("&{name}"), value.clone()));
        }
    }
    Arc::new(bindings)
}

/// `bindings` with every placeholder filled in from the parameters `names` of
/// the role now composed, bound to `values`.
// Cost: O(1) without a placeholder but for the scan, O(b); O(b * p) with one,
// b = bindings, p = parameters.
pub(super) fn fill_role_arguments(
    bindings: &RoleArguments,
    names: &[String],
    values: &[Value],
) -> RoleArguments {
    if !bindings.iter().any(|(_, value)| forwarded_param_name(value).is_some()) {
        return bindings.clone();
    }
    let mut filled = Vec::with_capacity(bindings.len());
    for (name, value) in bindings.iter() {
        match forwarded_param_name(value).and_then(|param| names.iter().position(|n| n == param)) {
            Some(at) if at < values.len() => {
                let value = &values[at];
                filled.extend(role_arguments([(name, value)]).iter().cloned());
            }
            _ => filled.push((name.clone(), value.clone())),
        }
    }
    Arc::new(filled)
}

impl RoleDef {
    /// The arguments of the roles this one composes, now that its own
    /// parameters `names` are bound to `values`.
    // Cost: O(r * b * p), r = composed roles with arguments, b = their
    // bindings, p = parameters.
    pub(crate) fn arguments_of_ancestors(
        &self,
        names: &[String],
        values: &[Value],
    ) -> Vec<(String, RoleArguments)> {
        self.ancestor_arguments
            .iter()
            .map(|(role, arguments)| (role.clone(), fill_role_arguments(arguments, names, values)))
            .collect()
    }
}

/// Two members' bindings name the same composition. A member of a role without
/// parameters has none, or an empty list.
// Cost: O(b), b = bindings.
pub(super) fn same_role_arguments(a: &Option<RoleArguments>, b: &Option<RoleArguments>) -> bool {
    let list = |x: &Option<RoleArguments>| x.clone().filter(|list| !list.is_empty());
    list(a) == list(b)
}

/// Where the attributes a type gets from its roles begin in its list `attrs`:
/// they follow those declared in the body of `owner`, the type itself.
// Cost: O(a), a = attributes.
pub(super) fn first_composed_attribute(attrs: &[ClassAttributeDef], owner: Symbol) -> usize {
    attrs
        .iter()
        .position(|attr| attr.declaring_package.is_some_and(|package| package != owner))
        .unwrap_or(attrs.len())
}

/// Add an attribute declared in a type's own body to its list `attrs`. It is
/// initialized before any that a role brought (#23800).
// Cost: O(a), a = attributes.
pub(super) fn insert_own_attribute(attrs: &mut Vec<ClassAttributeDef>, own: ClassAttributeDef) {
    let at = own
        .declaring_package
        .map_or(attrs.len(), |owner| first_composed_attribute(attrs, owner));
    attrs.insert(at, own);
}

impl Interpreter {
    /// Leave the arguments of the role around a class body that is about to run
    /// (`LexicalState::role_body_arguments`) without the names `body` declares
    /// itself, and answer what they were, to put back after it.
    // Cost: O(1) outside a role's body; else O(b * v), b = arguments, v =
    // variables of the class body.
    pub(super) fn narrow_role_body_arguments(
        &mut self,
        body: &crate::opcode::ClassBodyNames,
    ) -> Option<RoleArguments> {
        let outer = self.lexicals.role_body_arguments.clone()?;
        let hidden = |name: &str| body.vars.iter().any(|var| var.as_str() == name);
        if outer.iter().any(|(name, _)| hidden(name)) {
            let narrowed = outer.iter().filter(|(name, _)| !hidden(name)).cloned();
            self.lexicals.role_body_arguments = Some(Arc::new(narrowed.collect()));
        }
        Some(outer)
    }

    /// Let the subs in the body of `class` read the arguments of the role
    /// around it, as they read the variables of that body.
    // Cost: O(1) outside a role's body, else O(b), b = arguments.
    pub(super) fn publish_role_body_arguments(&mut self, class: &str) {
        let Some(arguments) = self.lexicals.role_body_arguments.clone() else {
            return;
        };
        self.lexicals.package_lexicals_write(|table| {
            let store = table.entry(class.to_string()).or_default();
            for (name, value) in arguments.iter() {
                store.insert(name.clone(), value.clone());
            }
        });
    }

    /// Give the methods of `class`, which an earlier composition of the role
    /// around it registered, the arguments of the composition that reaches its
    /// declaration now.
    // Cost: O(1) outside a role's body; else that of
    // `narrow_role_body_arguments` and O(m), m = methods of the class.
    pub(crate) fn renew_role_body_arguments(
        &mut self,
        class: &str,
        body: &crate::opcode::ClassBodyNames,
    ) {
        let Some(outer) = self.narrow_role_body_arguments(body) else {
            return;
        };
        self.publish_role_body_arguments(class);
        if let Some(own) = self.lexicals.role_body_arguments.replace(outer) {
            self.types
                .registry_mut()
                .map_user_methods_in_place(Symbol::intern(class), |def| {
                    if def.declaring_role().is_none() {
                        def.role_param_bindings = Some(own.clone());
                    }
                });
        }
    }

    /// Give the methods of the classes that earlier compositions made of the
    /// declaration `base` (`R::K[Int]`) the arguments of the newest one,
    /// `newest`: Rakudo has one class for them all.
    // Cost: O(s * m), s = those classes, m = the methods of one. Only a class
    // declared in a role with type parameters asks.
    pub(super) fn renew_sibling_compositions(&mut self, base: &str, newest: Symbol) {
        let mut registry = self.types.registry_mut();
        let siblings: Vec<Symbol> = registry
            .note_role_body_class(base, newest)
            .iter()
            .copied()
            .filter(|class| *class != newest)
            .collect();
        if siblings.is_empty() {
            return;
        }
        let own = |def: &MethodDef| {
            def.declaring_role()
                .is_none()
                .then(|| def.role_param_bindings.clone())
                .flatten()
        };
        let arguments = registry
            .owner_method_names(newest.as_str())
            .into_iter()
            .find_map(|name| registry.user_methods(newest, name)?.iter().find_map(own));
        let Some(arguments) = arguments else {
            return;
        };
        for sibling in siblings {
            registry.map_user_methods_in_place(sibling, |def| {
                if def.declaring_role().is_none() {
                    def.role_param_bindings = Some(arguments.clone());
                }
            });
        }
    }

    /// The type object the `is default(...)` argument `arg` of a role's
    /// attribute names when the role is composed with `values` for its
    /// parameters `names`. `None` when the argument is anything else, which
    /// is left to be evaluated when the default is wanted.
    // Cost: O(p) parameters, plus the evaluation of the argument.
    pub(super) fn default_naming_a_type(
        &mut self,
        arg: &crate::opcode::DeclTraitArg,
        names: &[String],
        values: &[Value],
    ) -> Option<Value> {
        if !matches!(arg, crate::opcode::DeclTraitArg::Compiled(_)) {
            return None;
        }
        let saved = self.env.clone();
        for (name, value) in names.iter().zip(values) {
            self.env.insert(name.clone(), value.clone());
        }
        let default = self.eval_decl_trait_arg(arg);
        self.env = saved;
        default
            .ok()
            .filter(|value| matches!(value.view(), ValueView::Package(_)))
    }

    /// The candidate of the role `parent` (`I[X, 3]`) that a role with the
    /// parameters `own_params` does, those among the arguments standing as
    /// placeholders. `None` when the placeholders alone do not select one
    /// (a typed parameter, `role I[Numeric ::K]`).
    // Cost: O(c * b), c = candidates of the role, b = binding one of them.
    pub(super) fn resolve_forwarding_role_candidate(
        &mut self,
        parent: &str,
        own_params: &[String],
    ) -> Option<super::registration_class::ResolvedRoleCandidate> {
        let start = parent.find('[')?;
        let mut values = Vec::new();
        for arg in super::registration_class::parse_role_type_args(&parent[start + 1..parent.len() - 1]) {
            let trimmed = arg.trim();
            let bare = trimmed.trim_start_matches("::");
            if own_params.iter().any(|param| param == bare) {
                values.push(forwarded_param(bare));
            } else {
                values.extend(self.eval_role_arg_values(&[arg]).ok()?);
            }
        }
        self.resolve_role_candidate_with_args(parent, Some(&values))
            .ok()
            .flatten()
    }

    /// Put a role attribute's own parameter bindings into the env while its
    /// default is evaluated; the values they shadow, for the caller to restore.
    // Cost: O(b), b = bindings.
    pub(super) fn install_attribute_role_arguments(
        &mut self,
        bindings: Option<&RoleArguments>,
    ) -> Vec<(Symbol, Option<Value>)> {
        let mut saved = Vec::new();
        for (name, value) in bindings.into_iter().flat_map(|list| list.iter()) {
            let key = Symbol::intern(name);
            saved.push((key, self.env.get_sym(key).cloned()));
            self.env.insert_sym(key, value.clone());
            // Another composition may have left the marker of a type here.
            if role_type_capture_marker(name, value).is_none() {
                let marker = Symbol::intern(&type_capture_marker_key(name));
                if let Some(old) = self.env.get_sym(marker).cloned() {
                    saved.push((marker, Some(old)));
                    self.env.remove_sym(marker);
                }
            }
        }
        saved
    }
}

impl Registry {
    /// Record that a composition made `class` (`R::K[Int]`) of the declaration
    /// `base` (`R::K`), and answer all the classes made of it, the newest last.
    // Cost: O(s), s = those classes.
    pub(super) fn note_role_body_class(&mut self, base: &str, class: Symbol) -> &[Symbol] {
        let classes = self
            .role_body_class_compositions
            .entry(base.to_string())
            .or_default();
        classes.retain(|made| *made != class);
        classes.push(class);
        classes
    }
}

impl crate::runtime::type_state::TypeState {
    /// Record the declared types of the attribute `attr` that the role `name`
    /// got from the role `parent`: a consumer looks them up under the role it
    /// composes. `subs` maps the parent's parameters to the arguments.
    // Cost: O(n), n = bytes of the type names.
    pub(super) fn copy_role_attribute_types(
        &mut self,
        parent: &str,
        name: &str,
        attr: &ClassAttributeDef,
        subs: &[(String, String)],
    ) {
        use super::registration_class_compose::{
            substitute_attribute_type, substitute_type_param_tokens,
        };
        let from = (parent.to_string(), attr.name.clone());
        let to = (name.to_string(), attr.name.clone());
        let mut registry = self.registry_mut();
        if attr.type_constraint.is_some()
            && let Some(tc) = registry.role_attribute_types.get(&from).cloned()
        {
            let tc = substitute_attribute_type(&tc, subs);
            registry.role_attribute_types.insert(to.clone(), tc);
        }
        if let Some(smiley) = registry.role_attribute_smileys.get(&from).cloned() {
            registry.role_attribute_smileys.insert(to.clone(), smiley);
        }
        if let Some(ty) = registry.role_attribute_is_types.get(&from).cloned() {
            let ty = substitute_type_param_tokens(&ty, subs);
            registry.role_attribute_is_types.insert(to.clone(), ty);
        }
        if let Some(default) = registry.role_attribute_default_exprs.get(&from).cloned() {
            registry.role_attribute_default_exprs.insert(to, default);
        }
    }
}

/// Append the arguments a flattened role argument (`R[|(1, 2)]`, `R[|%h]`)
/// stands for: the items of its `Slip`, a pair among them as a named one.
// Cost: O(k), k = the items of `value`.
pub(super) fn push_flattened(values: &mut Vec<Value>, value: Value) {
    let ValueView::Slip(items) = value.view() else {
        values.push(value);
        return;
    };
    values.extend(items.iter().map(|item| match item.view() {
        ValueView::ValuePair(key, val) => match key.view() {
            ValueView::Str(name) => Value::pair(name.to_string(), val.clone()),
            _ => item.clone(),
        },
        _ => item.clone(),
    }));
}

impl Interpreter {
    /// The values of the compiled bracket arguments `chunks` of `role`
    /// (`R[1, |@rest]`), a flattened one spread.
    // Cost: O(a) plus the arguments' own evaluation, a = the arguments; one
    // scan of `role` for each `Slip` among them.
    pub(super) fn eval_role_argument_chunks(
        &mut self,
        role: &str,
        chunks: &[crate::opcode::DeclTraitArg],
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut values = Vec::with_capacity(chunks.len());
        for (k, chunk) in chunks.iter().enumerate() {
            let value = self.eval_decl_trait_arg(chunk)?;
            // An argument that merely is a `Slip` stays one.
            if matches!(value.view(), ValueView::Slip(_)) && is_flattened_argument(role, k) {
                push_flattened(&mut values, value);
            } else {
                values.push(value);
            }
        }
        Ok(values)
    }
}

/// Whether the `k`th bracket argument of the role spelling `role` is written
/// with a `|`.
// Cost: O(|role|).
fn is_flattened_argument(role: &str, k: usize) -> bool {
    role.split_once('[')
        .and_then(|(_, args)| args.strip_suffix(']'))
        .is_some_and(|args| {
            super::registration_class::parse_role_type_args(args)
                .get(k)
                .is_some_and(|arg| arg.trim_start().starts_with('|'))
        })
}
