//! Named phases of `register_class_decl` (ADR-0019 D0): the `has`-attribute
//! arm of the class-body walk plus the attribute-default validation it and
//! runtime `has` registration share. Pure mechanical extraction from
//! `registration_class_decl.rs` — no behavior change.

use super::class_scoped_accessor::ClassLevelScalar;
use super::registration_class_body::{ClassBodyCx, ClassBodyFlow};
use super::*;

use super::registration_role_arguments::insert_own_attribute;

/// The default of an attribute declared in a block, with what it reads of the
/// scope that the block's run bound it in.
#[derive(Clone)]
pub(crate) struct NestedAttributeDefault {
    name: String,
    sigil: char,
    default: Option<crate::opcode::DeclTraitArg>,
    is_seed: bool,
    captured_env: Option<crate::env_capture_view::CapturedScope>,
}

impl NestedAttributeDefault {
    /// Give the default to the attribute of `attributes` it belongs to, and
    /// say whether there is one.
    // Cost: O(a), a = attributes of the class.
    pub(crate) fn give_to(&self, attributes: &mut [ClassAttributeDef]) -> bool {
        let Some(attribute) = attributes
            .iter_mut()
            .find(|a| a.name == self.name && a.sigil == self.sigil)
        else {
            return false;
        };
        attribute.default.clone_from(&self.default);
        attribute.default_is_seed = self.is_seed;
        attribute.captured_env.clone_from(&self.captured_env);
        true
    }
}

impl Interpreter {
    /// The `is required` trait of `decl` as its attribute keeps it: a reason
    /// that is no constant string runs now, as the class is composed, which
    /// is rakudo's compile time for it (#23015).
    // Cost: O(1) besides running the reason.
    pub(crate) fn attr_required_trait(
        &mut self,
        decl: &crate::opcode::CompiledAttrDecl,
    ) -> Result<Option<Option<String>>, RuntimeError> {
        let Some(reason) = &decl.required_reason else {
            return Ok(decl.is_required.clone());
        };
        let value = self.eval_decl_trait_arg(reason)?;
        Ok(Some(Some(self.stringify_value(value)?)))
    }

    /// Resolve `has @.a[N]`'s declared shape when `N` is not a literal
    /// integer (`declared_shape` is `None`, `dynamic_shape` is `true`) — a
    /// named `constant`, an enum, or any other expression a normal read
    /// would resolve through the current env (#8032). `default` is exactly
    /// the compiler-generated `Array.new(:shape(N))`, so evaluating it here
    /// — at registration time, with the declaring scope's env still current
    /// — runs nothing beyond what building the attribute's own default value
    /// already runs, and reads back the shape the same way an instance's own
    /// `.shape` already does. Returns `None` (same as before this fallback
    /// existed) when `default` fails to evaluate, e.g. because a dimension
    /// referenced instance state (`self`) that class-registration time has
    /// no way to supply.
    pub(crate) fn resolve_dynamic_attr_shape(
        &mut self,
        decl: &crate::opcode::CompiledAttrDecl,
    ) -> Option<Vec<usize>> {
        if !decl.dynamic_shape {
            return None;
        }
        let default = decl.default.as_ref()?;
        let value = self.eval_decl_trait_arg(default).ok()?;
        crate::runtime::utils::shaped_array_shape(&value)
    }

    /// A `has` in a block or routine of a class body runs: its attribute, which
    /// the class declares whether it runs or not, takes the default from here,
    /// which can read the variables and routines of this scope
    /// (`{ my $n = 3; has $.a = $n }`). The class is the first of `classes`
    /// that has the attribute.
    // Cost: O(a + f), a = attributes of the class, f = free variables of the
    // default, each as `capture_attr_decl_lexicals`; O(1) without a default.
    pub(crate) fn bind_nested_attribute_default(
        &mut self,
        classes: &[&str],
        spec: &crate::opcode::RuntimeHasDeclSpec,
    ) {
        let decl = &spec.decl;
        if !matches!(
            decl.default,
            Some(crate::opcode::DeclTraitArg::Compiled(_) | crate::opcode::DeclTraitArg::Literal(_))
        ) {
            return;
        }
        let bound = NestedAttributeDefault {
            name: decl.name.clone(),
            sigil: decl.sigil,
            default: decl.default.clone(),
            is_seed: decl.default_is_seed,
            captured_env: self.capture_attr_decl_lexicals(
                decl.default.as_ref(),
                &spec.routines,
                true,
            ),
        };
        let mut registry = self.types.registry_mut();
        for class_name in classes {
            if let Some(class_def) = registry.classes.get_mut(class_name)
                && bound.give_to(&mut class_def.attributes)
            {
                return;
            }
        }
        drop(registry);
        if let Some(defaults) = &mut self.types.nested_role_defaults {
            defaults.push(bound);
        }
    }

    /// Whether the class or role `name` has the attribute that `decl` declares.
    // Cost: O(a), a = attributes of a class; O(1) for a role.
    pub(crate) fn type_declares_attribute(
        &self,
        name: &str,
        decl: &crate::opcode::CompiledAttrDecl,
    ) -> bool {
        let registry = self.types.registry();
        registry.classes.get(name).is_some_and(|class_def| {
            class_def
                .attributes
                .iter()
                .any(|a| a.name == decl.name && a.sigil == decl.sigil)
                || class_def.class_level_attrs.contains_key(&decl.name)
        }) || registry
            .roles
            .get(name)
            .is_some_and(|role| role.own_attribute_names.contains(&decl.name))
    }

    /// Give the defaults that a run of the body of a role bound to the role's
    /// own attributes, which a pun or a mixin builds its values from, and to
    /// those of the `copy` the caller holds, and go on collecting for the run around it, which had `held`.
    // Cost: O(d * a), d = defaults bound, a = attributes of the role.
    pub(crate) fn give_role_its_nested_defaults(
        &mut self,
        role_name: &str,
        copy: Option<&mut RoleDef>,
        held: Option<Vec<NestedAttributeDefault>>,
    ) {
        let defaults = std::mem::replace(&mut self.types.nested_role_defaults, held);
        let Some(defaults) = defaults.filter(|defaults| !defaults.is_empty()) else {
            return;
        };
        let mut registry = self.types.registry_mut();
        let own = registry.roles.get_mut(role_name).map(|role| &mut **role);
        for role in own.into_iter().chain(copy) {
            for bound in &defaults {
                bound.give_to(&mut role.attributes);
            }
        }
    }

    /// Register an attribute onto a class whose body is still being defined,
    /// driven by a `has`-declaration that reached the VM at runtime (mainline /
    /// EVAL'd source: `class Foo { BEGIN EVAL q[has $.x] }`). This mirrors the
    /// per-instance-attribute branch of `register_class_decl` for the common
    /// case (name/type/smiley/built + accessor visibility); traits, `handles`,
    /// `where`, `is default`, and role composition are not supported here
    /// (an EVAL'd `has` carrying those is exceedingly rare).
    pub(crate) fn register_runtime_attribute(
        &mut self,
        class_name: &str,
        spec: &crate::opcode::RuntimeHasDeclSpec,
    ) -> Result<(), RuntimeError> {
        let decl = &spec.decl;
        let attr_name = &decl.name;
        let Some(mut class_def) = self.types.registry().classes.get(class_name).cloned() else {
            return Ok(());
        };
        // Already declared (e.g. a duplicate EVAL): no-op rather than abort. A
        // block of the body comes here too.
        if class_def
            .attributes
            .iter()
            .any(|a| &a.name == attr_name && a.sigil == decl.sigil)
        {
            self.bind_nested_attribute_default(&[class_name], spec);
            return Ok(());
        }
        if crate::runtime::attribute_accessor_conflicts(
            &class_def.attributes,
            attr_name,
            decl.sigil,
            decl.is_public,
        ) {
            return Err(RuntimeError::new(format!(
                "Two or more attributes declared that both want an accessor method '{}'",
                attr_name
            )));
        }
        self.validate_static_attribute_default(
            attr_name,
            decl.sigil,
            // A seeded default (the type object an attribute with no
            // initializer starts as) is not written, so not checked here.
            decl.default.as_ref().filter(|_| {
                decl.where_constraint.is_none() && !decl.default_is_seed && !(decl.sigil == '$' && (decl.is_my || decl.is_our))
            }),
            decl.type_constraint.as_deref(),
            decl.type_smiley.as_deref(),
            decl.default_is_trait,
        )?;
        let effective_is_rw = !decl.is_readonly && decl.is_rw;
        let declared_shape = decl
            .declared_shape
            .clone()
            .or_else(|| self.resolve_dynamic_attr_shape(decl));
        let own = ClassAttributeDef {
            name: attr_name.clone(),
            is_public: decl.is_public,
            default: decl.default.clone(),
            captured_env: None,
            captured_unit: None,
            role_param_bindings: None,
            declaring_package: Some(crate::symbol::Symbol::intern(class_name)),
            is_rw: effective_is_rw,
            is_required: self.attr_required_trait(decl)?,
            sigil: decl.sigil,
            type_constraint: decl
                .type_constraint
                .as_ref()
                .map(|tc| self.lexical_type_storage_name(tc.replace("::?CLASS", class_name))),
            where_constraint: None,
            declared_shape,
            source_line: decl.decl_line,
            source_file: self.current_source_file_sym(),
            default_is_seed: decl.default_is_seed,
            default_is_trait: decl.default_is_trait,
        };
        insert_own_attribute(&mut class_def.attributes, own);
        if let Some(tc) = &decl.type_constraint {
            let resolved_tc =
                self.resolve_parameterized_alias_base(&tc.replace("::?CLASS", class_name), &[]);
            class_def
                .attribute_types
                .insert(attr_name.clone(), resolved_tc);
        }
        if let Some(ts) = &decl.type_smiley {
            class_def
                .attribute_smileys
                .insert(attr_name.clone(), ts.clone());
        }
        if let Some(built) = decl.is_built {
            class_def.attribute_built.insert(attr_name.clone(), built);
        }
        if decl.is_embedded {
            class_def.embedded_attributes.insert(attr_name.clone());
        }
        self.types.registry_mut()
            .classes
            .insert(class_name.to_string(), class_def);
        self.caches.clear_private_zeroarg_method_cache();
        Ok(())
    }

    /// Rakudo decides at *compile* time that an attribute initializer can never
    /// satisfy its constraint and reports X::TypeCheck::Attribute::Default
    /// ("Can never assign default value ..."). The decidable case is a *defined*
    /// literal default: of the wrong type, any defined value under `:U`, or a
    /// type object under `:D` (`has Int:D $.n = Int`).
    pub(super) fn validate_static_attribute_default(
        &mut self,
        attr_name: &str,
        sigil: char,
        default: Option<&crate::opcode::DeclTraitArg>,
        type_constraint: Option<&str>,
        type_smiley: Option<&str>,
        from_default_trait: bool,
    ) -> Result<(), RuntimeError> {
        // `@`/`%` constraints apply to the elements, not the container.
        if sigil != '$' {
            return Ok(());
        }
        // A bare type name (`= Int`) is a compiled `GetBareWord` chunk; it is
        // that type object when the name is a visible type.
        let bare_type = match default {
            Some(crate::opcode::DeclTraitArg::Compiled(chunk)) => chunk
                .bare_word()
                .filter(|name| name.as_str() != "Mu" && self.names_type(name.as_str()))
                .map(Value::package),
            Some(crate::opcode::DeclTraitArg::Ast(expr)) => match &**expr {
                crate::ast::Expr::BareWord(name) if name != "Mu" && self.names_type(name) => {
                    Some(Value::package(crate::symbol::Symbol::intern(name)))
                }
                _ => None,
            },
            _ => None,
        };
        let Some(val) = bare_type
            .map(std::borrow::Cow::Owned)
            .or_else(|| default.and_then(|d| d.literal()))
        else {
            return Ok(());
        };
        let val = &*val;
        // A type-object default (`= Int`) is decidable too: it can never
        // satisfy a `:D` constraint, nor a constraint its type does not match
        // (`has Int $.a = Str`). Any other undefined default (`Nil`, which
        // resets to the default) is checked when the instance is built.
        let is_type_object = matches!(val.view(), ValueView::Package(_));
        if !is_type_object && !crate::runtime::types::value_is_defined(val) {
            return Ok(());
        }
        // `= False`, `= pi` and `= 3i` are terms and an expression to rakudo,
        // whose values are checked when the instance is built.
        if !from_default_trait
            && (matches!(val.view(), ValueView::Bool(_) | ValueView::Complex(..))
                || val.as_num().is_some_and(is_named_constant))
        {
            return Ok(());
        }
        let Some(base) = type_constraint.map(str::to_string) else {
            return Ok(());
        };
        // A `subset` (`UInt` is one) is a refinement checked when the instance is built
        // (its `where` may even depend on the run-time environment, e.g.
        // `subset DevicePath of Str where { .IO ~~ :e }`), never at declaration.
        if base == "UInt" || self.types.constraint_is_user_subset(&base) {
            return Ok(());
        }
        if !from_default_trait && crate::native_types::is_native_array_element_type(&base) {
            return self.validate_native_attribute_default(&base, val);
        }
        let smiley = type_smiley.unwrap_or("_");
        let smiley_ok = if is_type_object {
            smiley != "D"
        } else {
            smiley != "U"
        };
        if smiley_ok && is_type_object {
            // The default's own name is the constraint's (`has Pointer $.p =
            // Pointer`), or a name that may be an alias of it (an imported
            // short name of a qualified type): only two CORE names are
            // compared here; the rest is checked when the instance is built.
            let name = match val.view() {
                ValueView::Package(p) => p.resolve().to_string(),
                _ => String::new(),
            };
            if name == base
                || !crate::known_types::is_known_type_constraint(&base)
                || !crate::known_types::is_known_type_constraint(&name)
                || self.type_matches_value(&base, val)
            {
                return Ok(());
            }
        } else if smiley_ok && self.type_matches_value(&base, val) {
            return Ok(());
        }
        let constraint = Self::join_constraint_smiley(&base, smiley);
        Err(crate::runtime::utils::attribute_default_never_assign_error(
            attr_name,
            sigil,
            &constraint,
            val,
            from_default_trait,
        ))
    }

    /// The default `val` of an attribute of the native type `base`. rakudo
    /// unboxes a constant while it composes the class; what a type object or a
    /// `str` holds is decided when the instance is built.
    // Cost: one type match.
    fn validate_native_attribute_default(
        &mut self,
        base: &str,
        val: &Value,
    ) -> Result<(), RuntimeError> {
        // Of an unsigned type, too, this one says "integer".
        let what = match crate::native_types::native_family_name(base) {
            "str" => return Ok(()),
            "num" => "number",
            _ => "integer",
        };
        if matches!(val.view(), ValueView::Package(_)) || self.type_matches_value(base, val) {
            return Ok(());
        }
        Err(RuntimeError::typed_msg(
            "X::Comp::AdHoc",
            crate::runtime::nqp_ops_coerce::cannot_unbox(what, val)
                .message
                .clone(),
        ))
    }

    /// Whether a bare word in a declaration names a type: a declared one or a
    /// CORE one (`Int`, `Str`).
    /// A parameterized name (`CArray[uint8]`) is left to construction time:
    /// matching it needs the parameterization, which is not resolved here.
    fn names_type(&self, name: &str) -> bool {
        if name.contains(['[', '(']) {
            return false;
        }
        crate::known_types::is_known_type_constraint(name) || self.has_type(name)
    }

    /// The parser takes every capitalized `is NAME` on an `@`/`%` attribute
    /// for a container type. A name that is no type is an ordinary trait: it
    /// runs a user's `trait_mod:<is>` candidate, or is refused as unknown. A
    /// hoisted shell runs before imports and declarations it may need, so only
    /// the declaration itself decides.
    // Cost: O(1) lookups.
    fn container_trait_that_names_no_type(
        &mut self,
        cx: &ClassBodyCx<'_>,
        decl: &mut crate::opcode::CompiledAttrDecl,
    ) {
        if cx.is_hoisted_shell.is_shell() {
            return;
        }
        if let Some(name) = decl.is_type.take_if(|name| {
            !name.contains('[')
                && !crate::known_types::is_known_type_constraint(name)
                && !crate::runtime::native_ctor::has_native_ctor(name)
                && !self.is_type_alias_constant(name)
                && self.resolve_type_object(name).is_none()
        }) {
            decl.unknown_traits.push(("is".to_string(), name, None));
        }
    }

    /// The container class of `has Str %.h is SetHash`: the type of the
    /// attribute parameterizes the class its trait names, as it does for a
    /// variable (`SetHash[Str]`, `M[Any,Int]` for `has %.h{Int} is M`).
    // Cost: O(m + n), m = length of the class's MRO, n = length of the names.
    pub(super) fn typed_attr_container(
        &mut self,
        container: &str,
        of: &str,
    ) -> Result<String, RuntimeError> {
        let keyed = crate::ast::keyed_hash::split(of);
        let head = container.split('[').next().unwrap_or(container);
        let quant = crate::runtime::methods_quanthash_ctor::is_quanthash_ctor_type(head);
        if quant && keyed.is_some() {
            return Err(RuntimeError::new(
                "Too many positionals passed; expected 3 arguments but got 4",
            ));
        }
        if matches!(container, "Map" | "List") || self.class_takes_no_type(container) {
            return Err(RuntimeError::new(
                "Cannot find method 'parameterize' on object of type Perl6::Metamodel::ClassHOW",
            ));
        }
        let user_container = !container.contains('[')
            && self.types.registry().classes.contains_key(container)
            && self.quanthash_base_kind(container).is_none()
            && !self.has_user_method(container, "^parameterize");
        // An `Array[Int]` of a `Str` attribute holds `Str`s.
        if !quant && !user_container && !matches!(head, "Array" | "Hash") {
            return Ok(container.to_string());
        }
        let class = if user_container { container } else { head };
        Ok(match keyed {
            Some((value, key)) => format!("{class}[{value},{key}]"),
            None => format!("{class}[{of}]"),
        })
    }

    /// What a class-level `$.x` declared without a value holds: the type
    /// object of its type, `Any` when it has none. `owner` is what `::?CLASS`
    /// stands for.
    // Cost: one type-name resolution.
    pub(super) fn unset_class_attr(&self, constraint: Option<&str>, owner: &str) -> Value {
        match constraint {
            Some(constraint) => {
                let constraint = constraint.replace("::?CLASS", owner);
                let (base, _) = crate::runtime::types::strip_type_smiley(&constraint);
                crate::value::expected_type_object(&self.attr_type_object_name(base))
            }
            None => Value::package(crate::symbol::wk::any()),
        }
    }

    /// The type the declared constraint of a class-level attribute of
    /// `class_name` names. A type whose spelling is also a core type's (`use
    /// M` exporting a `class Failure`) goes by its registered name: a store
    /// from another scope would read the core type by the spelling (#24712).
    // Cost: O(n), n = bytes of the constraint, plus one scope lookup.
    fn class_level_attr_type(&self, constraint: &str, class_name: &str) -> String {
        let constraint = constraint.replace("::?CLASS", class_name);
        let storage = self
            .lexical_type_binding_storage(crate::qualified::known_symbol(&constraint))
            .or_else(|| self.bound_lexical_type_storage(&constraint));
        match storage {
            Some(storage) => storage.as_str().to_string(),
            None => constraint,
        }
    }

    /// The value the class-level attribute `decl` (`my $.x = 1`, `our @.y`) of
    /// `class_name` starts with, in the container its declaration describes.
    // Cost: the initializer's, plus O(e) for the e elements an aggregate copies.
    fn class_level_attr_initial_value(
        &mut self,
        class_name: &str,
        decl: &crate::opcode::CompiledAttrDecl,
    ) -> Result<Value, RuntimeError> {
        // Evaluate the default value if present
        let initial_value = if let Some(arg) = &decl.default {
            let value = self.eval_decl_trait_arg(arg)?;
            if let Some(container) = &decl.is_type
                && !decl.default_is_bind
            {
                // `my @.x is List = 1, 2`: the declared container takes
                // the values as they are.
                self.coerce_value_to_is_type(container, decl.sigil, value, true)?
            } else if decl.default_is_bind {
                // `our @.x := @c` BINDS: the accessor hands back the very
                // container on the right, so a later push to `@c` shows
                // through it (Math::Symbolic's `our @.operations :=
                // @operations`).
                value
            } else {
                // `our @.x = @c` ASSIGNS, so the attribute gets a COPY.
                // Storing the evaluated value made the two spellings
                // indistinguishable, which is the actual bug: `=` aliased
                // whatever container it was given (#8150). A default that
                // built its own fresh container owns its `Gc` already, so
                // this is free on the common path.
                //
                // Coerce to the attribute's sigil FIRST (#8175): every
                // other attribute-store path runs the evaluated value
                // through `coerce_attr_value_by_sigil` -- the ONE
                // list-assignment rule -- which is why `our @.x = (1, 2,
                // 3)` becomes an `Array` (matching `has @.x = ...`)
                // instead of staying a bare `List`. Detach after
                // coercing, since a same-sigil `Array` source shares its
                // `Gc` through the coercion (the common, cheap path) and
                // still needs its own copy.
                let value = self.class_attr_assignment_source(
                    decl.type_constraint.as_deref(),
                    decl.sigil,
                    value,
                )?;
                let value = crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, decl.sigil);
                match decl.sigil {
                    '@' | '%' => value.detach_shared_container(),
                    // A `$` one holds the array or hash itself (#26014).
                    _ => value,
                }
            }
        } else {
            // Class-level aggregate attributes are real containers from
            // their declaration onward.  Besides matching the ordinary
            // `my @a`/`my %h` default, this gives a typed declaration an
            // object on which its element constraint can be carried.
            match (decl.sigil, &decl.is_type) {
                (sigil, Some(container)) => self.build_is_type_container(container, sigil),
                ('@', None) => Value::real_array(Vec::new()),
                ('%', None) => Value::hash(ValueMap::default()),
                _ => self.unset_class_attr(decl.type_constraint.as_deref(), class_name),
            }
        };
        let initial_value = if let Some(type_constraint) = &decl.type_constraint
            && matches!(decl.sigil, '@' | '%')
            && decl.is_type.is_none()
        {
            let type_constraint = self.class_level_attr_type(type_constraint, class_name);
            self.finalize_typed_container_attr(
                None,
                &decl.name,
                decl.sigil,
                &type_constraint,
                initial_value,
            )?
        } else {
            initial_value
        };
        if matches!(decl.sigil, '$' | '&') {
            let scalar = ClassLevelScalar {
                type_constraint: decl
                    .type_constraint
                    .as_ref()
                    .map(|tc| self.class_level_attr_type(tc, class_name)),
                is_default: decl.is_default.clone(),
            };
            let written = decl.default.is_some().then_some(initial_value);
            self.class_level_scalar((decl.sigil, &decl.name), &scalar, written)
        } else if let Some(default) = &decl.is_default {
            let default = self.eval_decl_trait_arg(default)?;
            Ok(self.tag_container_default(initial_value, default))
        } else {
            Ok(initial_value)
        }
    }

    /// Give the class-level attribute `name` of a class whose declaration is
    /// entered again its initial value again (#24374).
    // Cost: O(a), a = the class's attributes, plus the initializer's.
    pub(super) fn reset_class_level_attr(
        &mut self,
        cx: &ClassBodyCx<'_>,
        name: crate::symbol::Symbol,
        sigil: char,
    ) -> Result<(), RuntimeError> {
        let Some((_, decl)) = cx
            .attr_decls
            .iter()
            .find(|(n, decl)| *n == name && decl.sigil == sigil)
        else {
            return Ok(());
        };
        if !super::registration_class_site::resets_on_reentry(decl) {
            return Ok(());
        }
        let value = self.class_level_attr_initial_value(cx.name, decl)?;
        if let Some(class_def) = self.types.registry_mut().classes.get_mut(cx.name) {
            class_def.class_level_attrs.insert(decl.name.clone(), value);
        }
        Ok(())
    }

    /// The `has` arm of the class-body walk: register the declared attribute
    /// (or class-level attribute) on the class under construction.
    pub(super) fn class_body_has_decl(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        name: crate::symbol::Symbol,
        sigil: char,
    ) -> Result<ClassBodyFlow, RuntimeError> {
        // Look up this attribute's precompiled descriptor (ADR-0019 D2b
        // remainder/D10) by name — `compile_class_attr_decls` walks the same
        // (flattened, nested-sub-surfaced) statement sequence as
        // `class_body_plan`, unfiltered, so every `Attr` op this walk visits
        // has a matching entry here by construction.
        let mut decl = cx
            .attr_decls
            .iter()
            .find(|(n, decl)| *n == name && decl.sigil == sigil)
            .map(|(_, decl)| decl.clone())
            .expect("class_body_has_decl: no attr_decls entry for this Attr op's name");
        let attr_name_str = decl.name.clone();
        self.container_trait_that_names_no_type(cx, &mut decl);

        // An initializer that can never satisfy the constraint is a
        // declaration-time error in rakudo, before anything is built.
        if let Err(err) = self.validate_static_attribute_default(
            &attr_name_str,
            decl.sigil,
            // A seeded default (the type object an attribute with no
            // initializer starts as) is not written, so not checked here. The
            // container of a `my $.x` checks what it is assigned.
            decl.default.as_ref().filter(|_| {
                decl.where_constraint.is_none() && !decl.default_is_seed && !(decl.sigil == '$' && (decl.is_my || decl.is_our))
            }),
            decl.type_constraint.as_deref(),
            decl.type_smiley.as_deref(),
            decl.default_is_trait,
        ) {
            self.set_current_package(cx.saved_package.clone());
            self.env = cx.saved_env.clone();
            return Err(err);
        }

        // Handle class-level attributes (our $.x / my $.x)
        if decl.is_our || decl.is_my {
            // Its accessor is a method of the class, so a second one of the
            // name is refused, whichever of the two is written first.
            if decl.is_public
                && self
                    .types
                    .registry()
                    .user_method_overloads(cx.name, &attr_name_str)
                    .is_some_and(|defs| {
                        defs.iter()
                            .any(|d| d.role_origin.is_none() && !d.is_private && !d.is_multi)
                    })
            {
                return Err(super::registration_class::already_has_method(
                    cx.name,
                    &attr_name_str,
                ));
            }
            let initial_value = self.class_level_attr_initial_value(cx.name, &decl)?;
            cx.class_def
                .class_level_attrs
                .insert(attr_name_str.clone(), initial_value);
            self.types.registry_mut()
                .note_class_level_attr(cx.name, &attr_name_str);
            self.apply_class_body_attribute_traits(cx, &decl, &attr_name_str)?;
            // Skip per-instance attribute registration
            return Ok(ClassBodyFlow::SkipTail);
        }

        // Check for duplicate attribute from role composition
        if cx
            .class_def
            .attributes
            .iter()
            .any(|a| a.name == attr_name_str && a.sigil == decl.sigil)
        {
            self.set_current_package(cx.saved_package.clone());
            self.env = cx.saved_env.clone();
            return Err(RuntimeError::typed_msg(
                "X::Role::Attribute::Exists",
                format!(
                    "Attribute '{}!{attr_name_str}' already exists in the class '{}', but a role also wishes to compose it",
                    decl.sigil,
                    crate::value::user_facing_type_name(cx.name),
                ),
            ));
        }
        // Rakudo complains only when it would have to generate the accessor:
        // a method of that name declared in the class body suppresses the
        // generated ones (Opt::Handler: `has @.modes; has %.modes; method
        // modes`).
        if crate::runtime::attribute_accessor_conflicts(
            &cx.class_def.attributes,
            &attr_name_str,
            decl.sigil,
            decl.is_public,
        ) && !cx
            .method_decls
            .iter()
            .any(|m| !m.is_private && m.name.as_str() == attr_name_str)
        {
            self.set_current_package(cx.saved_package.clone());
            self.env = cx.saved_env.clone();
            return Err(RuntimeError::new(format!(
                "Two or more attributes declared that both want an accessor method '{}'",
                attr_name_str
            )));
        }
        let effective_is_rw =
            !decl.is_readonly && (decl.is_rw || cx.class_is_rw);
        let declared_shape = decl
            .declared_shape
            .clone()
            .or_else(|| self.resolve_dynamic_attr_shape(&decl));
        let own = ClassAttributeDef {
            name: attr_name_str.clone(),
            is_public: decl.is_public,
            default: decl.default.clone(),
            captured_env: self.capture_attr_decl_lexicals(decl.default.as_ref(), &[], false),
            captured_unit: None,
            role_param_bindings: None,
            declaring_package: Some(crate::symbol::Symbol::intern(cx.name)),
            is_rw: effective_is_rw,
            // A forward shell runs before the unit's earlier statements have
            // stored what the reason reads; the real declaration evaluates it
            // (#23027).
            is_required: if cx.is_hoisted_shell == HoistedShell::Forward {
                decl.is_required.clone()
            } else {
                self.attr_required_trait(&decl)?
            },
            sigil: decl.sigil,
            // A lexical `my class P` named as the type is resolved to the
            // storage name it is registered under while it is still in
            // scope, so the attribute's `.type` is that type object even when
            // introspected after the declaring scope has exited.
            type_constraint: decl
                .type_constraint
                .as_ref()
                .map(|tc| tc.replace("::?CLASS", cx.name))
                .map(|tc| self.resolve_parameterized_alias_base(&tc, cx.attr_type_aliases))
                .map(|tc| self.lexical_type_storage_name(tc)),
            where_constraint: decl.where_constraint.clone(),
            declared_shape,
            source_line: decl.decl_line,
            source_file: self.current_source_file_sym(),
            default_is_seed: decl.default_is_seed,
            default_is_trait: decl.default_is_trait,
        };
        insert_own_attribute(&mut cx.class_def.attributes, own);
        // `has C[T] $.a` where `C` declares `^parameterize` (NativeCall's
        // `CArray[uint8]`): evaluate the type once, in the declaring scope, under
        // the spelling the attribute stores, so `Attribute.type` can answer the
        // type object the declaration denotes rather than a bare package.
        if let Some(tc) = cx
            .class_def
            .attributes
            .last()
            .and_then(|a| a.type_constraint.clone())
            && tc.contains('[')
        {
            self.meta_parameterized_type(&tc);
        }
        // A typed `%`/`@` attribute's element type, as this (the declaring)
        // scope names it (ADR-21102 Amendment 1).
        if let Some(tc) = cx
            .class_def
            .attributes
            .last()
            .and_then(|a| a.type_constraint.clone())
        {
            self.record_attr_elem_type_storage(cx.name, &attr_name_str, decl.sigil, &tc);
        }
        if decl.where_constraint.is_some() {
            Self::mark_attr_where_constraint_seen();
        }
        // Store `is default(...)` trait value for this attribute.
        // When is_default is set, the evaluated value is stored for
        // .VAR.default and Nil-restore behavior.
        // When only `default` is set (from `is default(X)` without `= value`),
        // also store it as the is_default trait value.
        // A forward shell leaves it to the real declaration, which runs after
        // the statements the value may read (#23027).
        if let Some(is_default_arg) = &decl.is_default
            && cx.is_hoisted_shell != HoistedShell::Forward
        {
            if let Ok(val) = self.eval_decl_trait_arg(is_default_arg) {
                // Type-check the default value against the attribute's type
                // constraint. For an object hash (`%.a{KeyType}`) the
                // constraint is `ValueType{KeyType}`; the `is default`
                // value is an *element* default, so check it against the
                // value type only.
                if let Some(tc) = &decl.type_constraint {
                    let tc = tc
                        .split_once('{')
                        .map(|(value_tc, _)| value_tc)
                        .unwrap_or(tc.as_str());
                    let type_ok = if crate::native_types::is_core_native_type_name(tc) {
                        // Every value is boxed; only the type object fits.
                        matches!(val.view(), ValueView::Package(name) if name.as_str() == tc)
                    } else if val.is_nil() {
                        // `Nil` is a kind of `Cool`; a smiley or a type of
                        // another family refuses it.
                        crate::builtin_types::ancestry::builtin_type_is_a("Nil", tc)
                            || tc.contains("Nil")
                    } else {
                        self.type_matches_value(tc, &val)
                    };
                    if !type_ok {
                        let err = crate::runtime::utils::attribute_default_never_assign_error(
                            &attr_name_str,
                            decl.sigil,
                            tc,
                            &val,
                            true,
                        );
                        self.set_current_package(cx.saved_package.clone());
                        self.env = cx.saved_env.clone();
                        return Err(err);
                    }
                }
                // `is default(X)` without `= value` also gives each instance
                // its starting value: X itself, evaluated this once as rakudo
                // does, not again per `.new` (#23043).
                if decl.default_is_trait
                    && let Some(attr) = cx
                        .class_def
                        .attributes
                        .iter_mut()
                        .find(|attr| attr.name == attr_name_str && attr.sigil == decl.sigil)
                {
                    attr.default = Some(crate::opcode::DeclTraitArg::Literal(val.clone()));
                }
                self.types.registry_mut()
                    .class_attribute_defaults
                    .insert(cx.name, &attr_name_str, val);
            }
        } else if decl.default.is_some() {
            // No explicit `is default(X)`, but there IS a `default` expr.
            // This means either `has $.a = expr` or `has $.a is default(expr)` without `= value`.
            // We can't distinguish here, so we DON'T set class_attribute_defaults
            // (it would be wrong for `has $.a = 42` — Nil should give (Any), not 42).
        }
        if let Some(tc) = &decl.type_constraint {
            // Resolve ::?CLASS to the current class name
            let resolved_tc = self.resolve_parameterized_alias_base(
                &tc.replace("::?CLASS", cx.name),
                cx.attr_type_aliases,
            );
            // A class imported under its short name resolves to the class it
            // names here, in the declaring scope that maps the spelling.
            let resolved_tc = self.lexical_type_storage_name(resolved_tc);
            cx.class_def
                .attribute_types
                .insert(attr_name_str.clone(), resolved_tc);
        }
        if let Some(ts) = &decl.type_smiley {
            cx.class_def
                .attribute_smileys
                .insert(attr_name_str.clone(), ts.clone());
        }
        if let Some(built) = decl.is_built {
            cx.class_def
                .attribute_built
                .insert(attr_name_str.clone(), built);
        }
        if decl.is_embedded {
            cx.class_def
                .embedded_attributes
                .insert(attr_name_str.clone());
        }
        if crate::runtime::box_target::declares_box_target(&decl) {
            self.types.register_box_target(cx.name, &attr_name_str);
        }
        if let Some(it) = &decl.is_type {
            // A lexical (`my class`) container type is registered under its
            // storage name (`Name\0<id>`); resolve it here, where the lexical
            // is in scope, so construction elsewhere builds the right type.
            let stored = if it.contains('[') {
                it.clone()
            } else {
                match self.resolve_type_object(it).as_ref().map(|v| v.view()) {
                    Some(ValueView::Package(p)) => {
                        // A class nested in this one goes by its full name.
                        let name = p.resolve().to_string();
                        let nested = self.current_package_qualified(&name).to_string();
                        if self.types.registry().classes.contains_key(&nested) {
                            nested
                        } else {
                            name
                        }
                    }
                    _ => it.clone(),
                }
            };
            let stored = match decl.type_constraint.as_deref() {
                Some(of) => self.typed_attr_container(&stored, of)?,
                None => stored,
            };
            self.types.registry_mut()
                .class_attribute_is_types
                .insert((cx.name.to_string(), attr_name_str.clone()), stored);
        }
        if let Some(dm) = &decl.deprecated_message {
            self.types.registry_mut()
                .class_attribute_deprecated
                .insert((cx.name.to_string(), attr_name_str.clone()), dm.clone());
        }
        let attr_var_name = if decl.is_public {
            format!(".{}", attr_name_str)
        } else {
            format!("!{}", attr_name_str)
        };
        // A hoisted shell runs before the mainline has stored what a
        // `handles` expression reads (`handles«"{CONST}"»`); the real
        // declaration evaluates it (#21992).
        let handles = if cx.is_hoisted_shell.is_shell() {
            decl.handles
                .iter()
                .filter(|spec| !matches!(spec, crate::ast::HandleSpec::Expr(_)))
                .cloned()
                .collect()
        } else {
            self.expand_handle_specs_with(&decl.handles, &decl.handle_exprs)
        };
        self.apply_handle_specs(cx.name, &handles, &attr_var_name, &mut cx.class_def)?;
        self.apply_class_body_attribute_traits(cx, &decl, &attr_name_str)?;
        Ok(ClassBodyFlow::RunTail)
    }

    /// The deferred half of `X::Syntax::Variable::MissingInitializer`: the
    /// parser skips the check for an attribute with a custom trait, because
    /// Rakudo applies the traits first and a trait may mark the attribute
    /// required (AttrX::Mooish does for `:lazy`, through
    /// `nqp::bindattr($attr, Attribute, '$!required', 1)`).
    // Cost: O(1) lookups.
    fn check_definite_attribute_initialized(
        &mut self,
        cx: &ClassBodyCx<'_>,
        decl: &crate::opcode::CompiledAttrDecl,
        attr_name: &str,
    ) -> Result<(), RuntimeError> {
        let has_written_default = decl.default.is_some() && !decl.default_is_seed;
        // `constant K = 5; has K $.x`: no type object is a `K`.
        if !has_written_default
            && decl.is_required.is_none()
            && !matches!(decl.sigil, '@' | '%')
            && let Some(constraint) = decl.type_constraint.as_deref()
            && let Some((_, nominal)) = self.declared_value_constraint(constraint)
        {
            return Err(missing_attribute_initializer(attr_name, &nominal));
        }
        if decl.type_smiley.as_deref() != Some("D")
            || matches!(decl.sigil, '@' | '%')
            || has_written_default
            || decl.is_required.is_some()
            || decl.unknown_traits.is_empty()
        {
            return Ok(());
        }
        // Ask the trait-time Attribute object itself (it may carry role mixins
        // such as AttrX::Mooish::Attribute, and `nqp::bindattr` lands wherever
        // `.required` reads from).
        let trait_obj = self
            .types.registry()
            .class_attribute_trait_objects
            .get(&(cx.name.to_string(), attr_name.to_string()))
            .cloned();
        let marked_required = match trait_obj {
            Some(obj) => self
                .call_method_with_values(obj, "required", Vec::new())
                .is_ok_and(|v| !matches!(v.view(), ValueView::Package(_) | ValueView::Nil)),
            None => false,
        };
        if marked_required {
            return Ok(());
        }
        let type_name = decl.type_constraint.as_deref().unwrap_or("Any");
        Err(missing_attribute_initializer(attr_name, &format!("{type_name}:D")))
    }

    /// Publish the in-progress class definition before dispatching an
    /// attribute trait. Rakudo exposes the generated accessor to a trait
    /// handler, and handlers such as Attribute::Lazy use that Method object
    /// to install a wrapper during class composition. The body driver normally
    /// publishes after each statement; this earlier publication is needed for
    /// the handler's declaration-time MOP view.
    fn apply_class_body_attribute_traits(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        decl: &crate::opcode::CompiledAttrDecl,
        attr_name: &str,
    ) -> Result<(), RuntimeError> {
        self.types.registry_mut()
            .classes
            .insert(cx.name.to_string(), cx.class_def.clone().into());
        self.types.registry_mut()
            .sync_accessor_entries(Symbol::intern(cx.name));
        let core_effects = match self.apply_attribute_traits_once(cx, decl, attr_name) {
            Ok(effects) => effects,
            Err(err) => {
                self.set_current_package(cx.saved_package.clone());
                self.env = cx.saved_env.clone();
                return Err(err);
            }
        };
        if !decl.unknown_traits.is_empty() {
            self.adopt_attributes_added_by_traits(cx);
        }
        self.check_definite_attribute_initialized(cx, decl, attr_name)?;
        // A custom trait that re-dispatched to CORE's `:rw` / `:built` /
        // `:default` candidates changes the attribute as if the trait were
        // written on the `has` line; republish so the accessor (and `.new`'s
        // default) is regenerated.
        if !core_effects.is_empty() {
            let class_def = &mut cx.class_def;
            core_effects.fold_into(
                &mut class_def.attributes,
                &mut class_def.attribute_built,
                attr_name,
            );
            self.types.registry_mut()
                .classes
                .insert(cx.name.to_string(), cx.class_def.clone().into());
            self.types.registry_mut()
                .sync_accessor_entries(Symbol::intern(cx.name));
        }
        Ok(())
    }
}

/// Whether `n` is the value of a numeric term (`pi`, `e`, `tau`, `Inf`,
/// `NaN`), which the parser folds to its number.
// Cost: O(1).
fn is_named_constant(n: f64) -> bool {
    use std::f64::consts::{E, PI, TAU};
    !n.is_finite() || [E, PI, TAU].contains(&n)
}

/// The `X::Syntax::Variable::MissingInitializer` for the attribute `attr_name`
/// of the type `type_name`, which no type object satisfies.
// Cost: O(n), n = the names' length.
fn missing_attribute_initializer(attr_name: &str, type_name: &str) -> RuntimeError {
    let message = format!(
        "Attribute definition of type {type_name} needs to be marked as required or given an initializer"
    );
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert("what".to_string(), Value::str("attribute".to_string()));
    attrs.insert("type".to_string(), Value::str(type_name.to_string()));
    attrs.insert("name".to_string(), Value::str(format!("$!{attr_name}")));
    attrs.insert("message".to_string(), Value::str(message));
    RuntimeError::typed("X::Syntax::Variable::MissingInitializer", attrs)
}
