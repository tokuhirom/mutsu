use crate::value::StmtConstantExt;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::ValueView;

impl Interpreter {
    pub(super) fn collect_class_methods(
        &self,
        class_name: &str,
        include_private: bool,
        result: &mut Vec<Value>,
    ) {
        let registry = self.types.registry();
        let Some(class_def) = registry.classes.get(class_name) else {
            return;
        };
        // A public attribute's auto-generated accessor is not yet installed
        // while `class_name`'s custom-HOW `compose` hook is still running
        // (see `classes_composing_accessors`'s doc comment, #8836).
        let accessors_installed = !self.types.classes_composing_accessors.contains(class_name);
        if accessors_installed {
            // Class-level attributes (`my $.x` / `our $.x`) also get a reader
            // accessor, but they are never entries of `class_def.attributes`
            // (real Raku: `Foo.^attributes` is empty for one of these — the
            // declaration is a class-scoped lexical, not an instance attribute).
            // Every name here is public by construction (a `!`-twigil is a parse
            // error on `my`/`our`), so no `is_public` gate is needed. The
            // declaration itself installs it, so it precedes the methods.
            for attr_name in registry.class_level_attrs_as_declared(class_name) {
                if registry
                    .user_method_overloads(class_name, attr_name)
                    .is_none()
                {
                    result.push(self.make_native_method_object(attr_name, class_name));
                }
            }
        }
        // Then the explicit methods, up to those added after the class was
        // composed. The overload data comes from the canonical
        // `Registry::method_entries[(owner, name)].user_candidates` table
        // (ADR-0019 Phase F box F1 item 1); the name enumeration itself is the
        // canonical reverse index (F4c-1: `owner_method_names`).
        let names = registry.owner_method_names(class_name);
        let declared = registry
            .methods_at_compose
            .get(class_name)
            .map_or(names.len(), |count| (*count).min(names.len()));
        let mut delegated = Vec::new();
        for method_name in &names[..declared] {
            let is_delegated = registry
                .user_method_overloads(class_name, method_name.as_str())
                .is_some_and(|defs| defs.first().is_some_and(|def| def.delegation.is_some()));
            let list = if is_delegated {
                &mut delegated
            } else {
                &mut *result
            };
            self.push_class_method(class_name, *method_name, include_private, list);
        }
        self.collect_grammar_token_methods(class_name, result);
        // Composing the class adds the accessors of its public attributes, the
        // methods their `handles` names, and then `POPULATE`.
        if accessors_installed {
            for attr in &class_def.attributes {
                if attr.is_public
                    && registry
                        .user_method_overloads(class_name, &attr.name)
                        .is_none()
                {
                    result.push(
                        self.make_native_accessor_method_object(&attr.name, class_name, attr.is_rw),
                    );
                }
            }
        }
        result.append(&mut delegated);
        if registry.has_composed_populate(class_name) {
            result.push(self.composed_populate_object(class_name));
        }
        for method_name in &names[declared..] {
            self.push_class_method(class_name, *method_name, include_private, result);
        }
        // Also include native (built-in) methods
        for native_name in &class_def.native_methods {
            let method_obj = self.make_native_method_object(native_name, class_name);
            result.push(method_obj);
        }
    }

    /// Append the object of the method `method_name` that `class_name` itself
    /// declares. A private method only with `include_private`, and a `^name`
    /// method, which belongs to the metaobject, never.
    // Cost: O(c), c = the method's candidates.
    fn push_class_method(
        &self,
        class_name: &str,
        method_name: Symbol,
        include_private: bool,
        result: &mut Vec<Value>,
    ) {
        let method_name = method_name.resolve();
        if method_name.starts_with('^') {
            return;
        }
        let overloads = self
            .types
            .registry()
            .user_method_overloads(class_name, &method_name);
        let Some(overloads) = overloads else {
            return;
        };
        let Some(first) = overloads.first() else {
            return;
        };
        if first.is_private && !include_private {
            return;
        }
        result.push(self.make_method_object_with_owner(
            &method_name,
            first,
            overloads.len() > 1,
            first.return_type.clone(),
            Some(&overloads),
            Some(class_name),
        ));
    }

    /// The submethods of `class_name` once more: `.^methods` lists those of
    /// every parent a second time, from the parent's submethod table.
    // Cost: O(m), m = methods declared directly on the class.
    pub(super) fn collect_inherited_submethods(&self, class_name: &str, result: &mut Vec<Value>) {
        let registry = self.types.registry();
        if !registry.classes.contains_key(class_name) {
            return;
        }
        for method_name in registry.owner_method_names(class_name) {
            let is_submethod = registry
                .user_method_overloads(class_name, method_name.as_str())
                .is_some_and(|defs| defs.first().is_some_and(|def| def.is_submethod));
            if is_submethod {
                self.push_class_method(class_name, method_name, false, result);
            }
        }
        if registry.has_composed_populate(class_name) {
            result.push(self.composed_populate_object(class_name));
        }
    }

    /// Build the class's own method table (`.^method_table`): the methods
    /// declared directly on `class_name`, keyed by name.
    ///
    /// Rakudo keeps submethods in `.^submethod_table` and private methods in
    /// `.^private_method_table`, so neither appears here; public attribute
    /// accessors and role-composed methods do, and a `multi` contributes a
    /// single dispatcher entry. A public attribute's accessor is temporarily
    /// absent while `class_name` is still inside a custom-HOW `compose` hook
    /// (`classes_composing_accessors`, #8836) — Rakudo installs it as part of
    /// the native `compose` step the hook reaches via `callsame`.
    pub(super) fn class_method_table(&self, class_name: &str) -> ValueMap {
        let mut table = ValueMap::default();
        // RakuAST model classes are native type objects and therefore have no
        // ClassDef entry. Keep method_table in lockstep with
        // `.^methods(:local)` by deriving both from the same model metadata.
        if let Some(names) = crate::builtins::method_table::rakuast_reflection::local_method_names(class_name) {
            for name in names {
                table.insert(
                    name.to_string(),
                    self.make_native_method_object(name, class_name),
                );
            }
            return table;
        }
        let registry = self.types.registry();
        let routines = self.types.routines();
        let Some(class_def) = registry.classes.get(class_name) else {
            // A core type with no registry ClassDef (Int, Str, Num, ...): its
            // methods are the built-in catalog entries, the same source
            // `.^methods(:local)` reads (`collect_builtin_type_methods`), so
            // the two introspection routes cannot disagree (#9388).
            for name in registry.builtin_method_names(class_name) {
                table.insert(
                    name.to_string(),
                    self.make_native_method_object(name, class_name),
                );
            }
            return table;
        };
        // A public attribute's auto-generated accessor is not yet installed
        // while `class_name`'s custom-HOW `compose` hook is still running
        // (see `classes_composing_accessors`'s doc comment, #8836).
        if !self.types.classes_composing_accessors.contains(class_name) {
            for attr in &class_def.attributes {
                if attr.is_public
                    && registry
                        .user_method_overloads(class_name, &attr.name)
                        .is_none()
                {
                    table.insert(
                        attr.name.clone(),
                        self.make_native_accessor_method_object(&attr.name, class_name, attr.is_rw),
                    );
                }
            }
            // Class-level attributes (`my $.x` / `our $.x`) — see the matching
            // comment in `collect_class_methods`.
            for attr_name in registry.class_level_attrs_as_declared(class_name) {
                if registry
                    .user_method_overloads(class_name, attr_name)
                    .is_none()
                {
                    table.insert(
                        attr_name.clone(),
                        self.make_native_method_object(attr_name, class_name),
                    );
                }
            }
        }
        // ADR-0019 F4c-1: enumerate via the canonical reverse index instead
        // of `class_def.methods.keys()` (zero-mismatch shadow-checked across
        // the full local `t/` suite before this cutover).
        for method_name in registry.listed_method_names(class_name) {
            let method_name = method_name.resolve();
            let Some(overloads) = registry.user_method_overloads(class_name, &method_name) else {
                continue;
            };
            let Some(first) = overloads.first() else {
                continue;
            };
            if first.is_private || first.is_submethod {
                continue;
            }
            table.insert(
                method_name.clone(),
                self.mark_method_table_entry(self.make_method_object_with_owner(
                    &method_name,
                    first,
                    overloads.len() > 1,
                    first.return_type.clone(),
                    Some(&overloads),
                    Some(class_name),
                )),
            );
        }
        for native_name in &class_def.native_methods {
            table.insert(
                native_name.clone(),
                self.make_native_method_object(native_name, class_name),
            );
        }
        // A grammar's `token`/`rule`/`regex` declarations (and `proto token`
        // dispatchers) are methods too; a composed role's are re-registered
        // under the composing class (`registration_class_compose_body`).
        // Cost: O(t), t = all registered token/rule keys (scans the tables).
        let class_sym = Symbol::intern(class_name);
        for key in routines
            .token_defs
            .keys()
            .copied()
            .chain(routines.proto_tokens.iter().map(|k| Symbol::intern(k)))
        {
            if crate::qualified::package_parent(key) != Some(class_sym) {
                continue;
            }
            let rest = &key.as_str()[class_name.len() + 2..];
            if table.contains_key(rest) {
                continue;
            }
            table.insert(
                rest.to_string(),
                self.make_native_method_object_ex(rest, class_name, true),
            );
        }
        table
    }

    /// Collect methods from a runtime-mixed-in role definition.
    pub(super) fn collect_role_methods(
        &self,
        role_name: &str,
        include_private: bool,
        result: &mut Vec<Value>,
    ) {
        if let Some(role_def) = self.types.registry().roles.get(role_name) {
            for (method_name, overloads) in role_def.methods.iter() {
                if overloads.is_empty() {
                    continue;
                }
                let first = &overloads[0];
                if first.is_private && !include_private {
                    continue;
                }
                let is_multi = overloads.len() > 1;
                let return_type = first.return_type.clone();
                let method_obj = self.make_method_object_with_owner(
                    method_name,
                    first,
                    is_multi,
                    return_type,
                    Some(overloads),
                    Some(role_name),
                );
                result.push(method_obj);
            }
            // The accessors follow, as in a declared class.
            for attr in &role_def.attributes {
                if attr.is_public && !role_def.methods.contains_key(&attr.name) {
                    result.push(
                        self.make_native_accessor_method_object(&attr.name, role_name, attr.is_rw),
                    );
                }
            }
        }
    }

    /// `owner` is the catalog type this native method is being reported for.
    /// `.package`, `.signature` and `.returns` are Rakudo's (`Str.uc` is
    /// `Cool`'s, `(Cool $:: *%)`), read from the table of its method objects.
    /// A method the table lacks answers `owner` and a generic shape
    /// ([`crate::value::signature::synthesize_native_signature`]).
    // Cost: O(1) amortized: a signature is built once per thread.
    pub(super) fn make_native_method_object(&self, name: &str, owner: &str) -> Value {
        // One object per declaration, so `Array.^find_method('pick') ===
        // List.^find_method('pick')` and `.WHERE` agree.
        let method = self.make_native_method_object_ex(name, owner, false);
        self.add_built_in_facts(&method, name, owner);
        self.method_with_mixed_in_roles(super::methods_classhow_private_methods::stable_method_object(
            method,
            &format!("native:{owner}"),
            name,
        ))
    }

    /// The `POPULATE` that composing `class_name` adds: a submethod of the
    /// class itself, which `$method ~~ Method` tells from its methods.
    // Cost: O(1) lookups; the first call per class parses the signature.
    pub(super) fn composed_populate_object(&self, class_name: &str) -> Value {
        use crate::value::signature;
        let method =
            self.make_native_method_object_ex_loc("POPULATE", class_name, false, None, None, None);
        if let ValueView::Instance { attributes, .. } = method.view()
            && let Some((params, returns)) =
                super::builtin_method_sigs::signature_params("(Any:D $:: *%_)")
        {
            let mut params = params;
            if let Some(invocant) = params.first_mut() {
                invocant.type_constraint = Some(format!("{class_name}:D"));
            }
            let info = signature::param_defs_to_sig_info(&params, returns, signature::SigHome::Routine);
            attributes.insert("signature", signature::make_signature_value(info, Some(self)));
        }
        super::methods_classhow_private_methods::stable_method_object(
            method,
            &format!("native:{class_name}"),
            "POPULATE",
        )
    }

    /// What the table of built-in methods knows of `owner`'s `name`, written to
    /// its method object.
    // Cost: O(1) lookups; the first call per signature parses it.
    fn add_built_in_facts(&self, method: &Value, name: &str, owner: &str) {
        if let ValueView::Instance { attributes, .. } = method.view() {
            let facts = super::builtin_method_sigs::method_facts(owner, name);
            if let Some(facts) = facts {
                attributes.insert("package", Value::package(Symbol::intern(facts.package)));
                if let Some((signature, returns)) = self.built_in_signature(facts.signature) {
                    attributes.insert("signature", signature);
                    attributes.insert("returns", returns.clone());
                    attributes.insert("of", returns);
                }
            }
            // A built-in dispatcher is spelled as its proto.
            let only = facts.is_some_and(|facts| facts.only);
            attributes.insert(super::methods_code_render::BUILT_IN_METHOD, Value::truth(!only));
            attributes.insert("is_dispatcher", Value::truth(!only));
        }
    }

    /// The object of a method the enum `enum_name` has from the role
    /// `Enumeration`. Composing the role gives each enum a copy of its own, so
    /// a `.wrap` of one does not reach the other enums.
    // Cost: O(1) registry and cache lookups.
    pub(super) fn native_enum_method_object(&self, name: &str, enum_name: &str) -> Value {
        let method = self.make_native_method_object_ex(name, "Enumeration", false);
        if let ValueView::Instance { attributes, .. } = method.view() {
            attributes.insert("__mutsu_lookup_class", Value::str(enum_name.to_string()));
        }
        self.add_built_in_facts(&method, name, "Enumeration");
        self.method_with_mixed_in_roles(super::methods_classhow_private_methods::stable_method_object(
            method,
            &format!("native-enum:{enum_name}"),
            name,
        ))
    }

    /// The signature the table spells `gist`, with its return type; `None`
    /// when the gist is no signature the parser reads.
    // Cost: O(1) after the first call per gist and thread; the parse of the
    // gist for that one.
    fn built_in_signature(&self, gist: &'static str) -> Option<(Value, Value)> {
        use crate::value::signature;
        let value = signature::cached_native_signature(gist).or_else(|| {
            let (params, returns) = super::builtin_method_sigs::signature_params(gist)?;
            let info = signature::param_defs_to_sig_info(&params, returns, signature::SigHome::Routine);
            let value = signature::make_signature_value(info, Some(self));
            signature::cache_native_signature(gist, value.clone());
            Some(value)
        })?;
        let returns = match value.view() {
            ValueView::Instance { attributes, .. } => attributes.as_map().get("returns").cloned()?,
            _ => return None,
        };
        Some((value, returns))
    }

    /// A public attribute's auto-generated accessor method object, carrying
    /// the attribute's own `is rw` -- introspecting it (`.^method_table`,
    /// `.^lookup`) otherwise always answered `.rw == False`, even for `has
    /// $.x is rw`. That mismatch broke `Test::Mock`, which asks each
    /// `.^method_table` entry's `.rw` to decide whether to install its own
    /// generated mock method `is rw` (Test::Mock.rakumod), and wrapped every
    /// mocked `is rw` accessor in a read-only shim instead (X::Assignment::RO
    /// on the very next `.name = ...`, `App::six-pm::SixPM`'s `init`).
    pub(super) fn make_native_accessor_method_object(
        &self,
        name: &str,
        owner: &str,
        is_rw: bool,
    ) -> Value {
        self.accessor_method_object(name, owner, is_rw, None, None, true)
    }

    /// `is_regex`: the method is a grammar `token`/`rule`/`regex` -- its
    /// `__mutsu_method_callable` payload must carry that flag so invoking the
    /// returned Method `Instance` (`CALL-ME`) runs it against a `Cursor` like
    /// `call_sub_value`'s own `ValueView::Routine { is_regex, .. }` branch
    /// already does for a bare token value.
    pub(super) fn make_native_method_object_ex(
        &self,
        name: &str,
        owner: &str,
        is_regex: bool,
    ) -> Value {
        self.make_native_method_object_ex_loc(name, owner, is_regex, None, None, None)
    }

    /// [`Self::make_native_method_object_ex`] plus an explicit `Code.line`/
    /// `Code.file` and the declared parameters -- used for a grammar
    /// `token`/`rule`/`regex`, whose declaration site and signature both live
    /// on its `FunctionDef` (`Registry::token_defs`), not on a compiled body
    /// the way a `Sub`/`Method` carries them (ADR-0009: a token/rule has no
    /// compiled body at all).
    pub(super) fn make_native_method_object_ex_loc(
        &self,
        name: &str,
        owner: &str,
        is_regex: bool,
        line: Option<i64>,
        file: Option<String>,
        declared_params: Option<&[crate::ast::ParamDef]>,
    ) -> Value {
        let mut attrs = std::collections::HashMap::new();
        // A body's `my regex g` is filed as `&g`; its routine is named `g`.
        let routine_name = if is_regex {
            name.strip_prefix('&').unwrap_or(name)
        } else {
            name
        };
        attrs.insert("name".to_string(), Value::str(routine_name.to_string()));
        attrs.insert("is_dispatcher".to_string(), Value::FALSE);
        attrs.insert("multi".to_string(), Value::int(0));
        // A native method (or a grammar token) has a body, not a `...` stub.
        attrs.insert("yada".to_string(), Value::FALSE);
        attrs.insert("rw".to_string(), Value::FALSE);
        attrs.insert("readonly".to_string(), Value::TRUE);
        attrs.insert("package".to_string(), Value::package(Symbol::intern(owner)));
        // A grammar `token`/`rule`/`regex` has a real, declared signature --
        // build the `Routine` shape a `Regex` answers (`Mu`-slot invocant
        // replaced by the declaring grammar, plus the implicit `*%_`) rather
        // than the raw-capture placeholder every genuinely-native method
        // falls back to. Without this, `G.^lookup('foo').signature` answered
        // `:(G $:: |)` where rakudo answers `:(G $:: $x, *%_)` (#8318).
        let signature = match declared_params {
            Some(params) => crate::value::signature::make_signature_value(
                crate::runtime::methods_regex_routine::regex_routine_sig_info(params),
                Some(self),
            ),
            None => crate::value::signature::native_signature_value(owner, self),
        };
        attrs.insert("signature".to_string(), signature);
        attrs.insert("returns".to_string(), Value::package(crate::sym!("Mu")));
        attrs.insert("of".to_string(), Value::package(crate::sym!("Mu")));
        // `Code.line`/`Code.file`: a native method implemented in Rust has no
        // Raku declaration to point at, so it answers `Nil` for both (`line`/
        // `file` stay `None` from every caller but the grammar token/rule
        // lookup, which passes its `FunctionDef`'s recorded location). Never a
        // fabricated location.
        attrs.insert(
            "line".to_string(),
            line.map(Value::int).unwrap_or(Value::NIL),
        );
        attrs.insert(
            "file".to_string(),
            file.map(|f| {
                let source_file = Symbol::intern(&f);
                Value::str(self.format_routine_file(f, Some(source_file)))
            })
            .unwrap_or(Value::NIL),
        );
        // `.WHY` (`dispatch_why`'s `Instance` branch) builds its doc-comment
        // lookup key from these two, the same way it does for a plain user
        // method -- without them, a grammar token/rule/regex's `#|` comment
        // was unreachable (roast S26-documentation/why-leading.t's "regex"
        // case).
        attrs.insert(
            "__mutsu_lookup_class".to_string(),
            Value::str(owner.to_string()),
        );
        attrs.insert(
            "__mutsu_lookup_method".to_string(),
            Value::str(name.to_string()),
        );
        // Attribute accessors are represented as native Method objects, but
        // they still have candidate slot zero for the method-wrap registry.
        // This lets a declaration-time trait such as `will lazy { ... }` use
        // the same `.wrap` protocol as an explicitly declared method.
        attrs.insert("__mutsu_lookup_candidate_idx".to_string(), Value::int(0));
        attrs.insert(
            "__mutsu_method_callable".to_string(),
            Value::routine_parts(Symbol::intern(owner), Symbol::intern(name), is_regex),
        );
        // Real Raku: a grammar `token`/`rule`/`regex`'s `.^lookup`/`.^name` is
        // `Regex`, not `Method` (`raku -e 'grammar G { regex X {} }; say
        // G.^lookup("X").^name'` -> `Regex`) -- verified for all three
        // declarators, which are otherwise indistinguishable at this point.
        let class_name = if is_regex {
            "Regex"
        } else if name == "POPULATE" && !crate::sym_in!(Symbol::intern(owner), "Mu" | "Any") {
            // The one that composing a class adds is its submethod.
            "Submethod"
        } else {
            "Method"
        };
        if is_regex && let Some(src) = self.types.token_declaration_source(owner, name) {
            attrs.insert("__mutsu_regex_source".to_string(), Value::str(src));
        }
        // Like a user's single method, a native one is its own sole candidate
        // (`.candidates` is what a signature-checking caller walks).
        let method_obj = Value::make_instance(Symbol::intern(class_name), attrs);
        if let ValueView::Instance { attributes, .. } = method_obj.view() {
            attributes.insert("candidates", Value::array(vec![method_obj.clone()]));
        }
        if is_regex {
            self.regex_with_declared_roles(method_obj)
        } else {
            method_obj
        }
    }


    /// Records the owning class/role so a `.wrap` on the returned Method
    /// object (e.g. from `.^methods(:local)` in a custom metaclass `compose`,
    /// `advent2011-day14`) can wrap the method's cell (ADR-21055)
    /// and take effect for later dispatch.
    pub(super) fn make_method_object_with_owner(
        &self,
        name: &str,
        method_def: &MethodDef,
        is_dispatcher: bool,
        return_type: Option<String>,
        overloads: Option<&[MethodDef]>,
        owner_class: Option<&str>,
    ) -> Value {
        self.make_method_object_with_owner_ex(
            name,
            method_def,
            is_dispatcher,
            return_type,
            overloads,
            owner_class,
            false,
            None,
            0,
        )
    }

    /// Mark entries returned by `.^method_table`/`.^private_method_table` so
    /// `CALL-ME` can distinguish them from ordinary `.^lookup` results. The
    /// latter must invoke their attached callable directly: grammar tokens and
    /// private NQP cursor methods carry the same lookup metadata but their
    /// first argument is a cursor, not the object on which the method name
    /// should be redispatched.
    pub(super) fn mark_method_table_entry(&self, value: Value) -> Value {
        match value.view() {
            ValueView::Instance {
                class_name,
                attributes,
                id,
            } => {
                let mut attrs = attributes.as_map().clone();
                attrs.insert("__mutsu_method_table_entry".to_string(), Value::TRUE);
                // A plain method is its own sole candidate: the marked copy
                // must be, not the object it was copied from.
                let own_candidate = attrs.get("candidates").is_some_and(|c| match c.view() {
                    ValueView::Array(items, _) => {
                        items.len() == 1 && crate::value::identity::values_identical(&items[0], &value)
                    }
                    _ => false,
                });
                let marked = Value::make_instance_with_id(class_name, attrs, id);
                if own_candidate && let ValueView::Instance { attributes, .. } = marked.view() {
                    attributes.insert("candidates", Value::array(vec![marked.clone()]));
                }
                marked
            }
            _ => value,
        }
    }

    /// The parameters of the dispatcher of the multi method `name` that `owner`
    /// declares: those of its `proto`, or of the one Rakudo generates, whose
    /// signature is `(::T  $:: |)`.
    // Cost: O(p), p = the proto's parameters.
    fn method_dispatcher_param_defs(&self, owner: Option<&str>, name: &str) -> Vec<ParamDef> {
        let proto = owner.and_then(|owner| self.types.registry().method_entry_proto(owner, name));
        if let Some(proto) = proto {
            return crate::method_signature_shared::effective_method_param_defs(&proto.param_defs, false);
        }
        let invocant = ParamDef {
            type_capture: Some("T".to_string()),
            type_constraint: None,
            ..crate::runtime::methods_classhow_lookup::make_invocant_param("")
        };
        let capture = ParamDef {
            slurpy: true,
            ..super::methods_format::positional_param("_capture")
        };
        vec![invocant, capture]
    }

    /// `is_multi_candidate`: this object is one entry of a multi family's
    /// `.candidates` array (real Raku: `.multi` answers `True` there, `False`
    /// on a plain single method and on the dispatcher itself -- see the
    /// `is_dispatcher`/`multi` handling `methods_instance_ops.rs` implements
    /// for the older Sub-shaped `.^lookup` return, which this generalizes to
    /// the `Instance` shape). Always `false` from the public wrapper; set
    /// `true` only by the recursive `candidates` build below.
    ///
    /// `explicit_candidates`, when `Some`, is used as the `.candidates` array
    /// verbatim instead of building it from `overloads`/`owner_class` --
    /// needed when a multi family combines candidates declared on more than
    /// one class in the MRO (`classhow_lookup_all_candidates`), where each
    /// candidate has its own owner and the single-`owner_class` builder below
    /// cannot represent that (roast S06-advanced/wrap.t "multi methods with
    /// a wrapped one are in order").
    #[allow(clippy::too_many_arguments)]
    pub(super) fn make_method_object_with_owner_ex(
        &self,
        name: &str,
        method_def: &MethodDef,
        is_dispatcher: bool,
        return_type: Option<String>,
        overloads: Option<&[MethodDef]>,
        owner_class: Option<&str>,
        is_multi_candidate: bool,
        explicit_candidates: Option<Vec<Value>>,
        candidate_idx: usize,
    ) -> Value {
        let mut attrs = std::collections::HashMap::new();

        // A private method's `.name` is its bare name (`method !z` reports
        // `z`, verified against `raku`); the `!` is call syntax, not part of
        // the name.
        let reported_name = owner_class
            .and_then(|owner| self.types.registry().method_candidate_rename(owner, name, candidate_idx))
            .unwrap_or_else(|| name.to_string());
        attrs.insert("name".to_string(), Value::str(reported_name));
        // Privacy is recorded separately, since the name no longer says it:
        // `CALL-ME` on a `.^private_method_table` entry re-dispatches as a
        // private call (`self!name`) only when this is set.
        if method_def.is_private {
            attrs.insert("__mutsu_private_method".to_string(), Value::TRUE);
        }
        attrs.insert("is_dispatcher".to_string(), Value::truth(is_dispatcher));
        // A method that is no candidate answers `0`, as in Rakudo.
        let multi = if is_multi_candidate { Value::TRUE } else { Value::int(0) };
        attrs.insert("multi".to_string(), multi);
        // `Routine.yada`: the body is a bare `...` (`method m { ... }`).
        attrs.insert(
            "yada".to_string(),
            Value::truth(!is_dispatcher && crate::runtime::methods_instance_ops::sub_body_is_yada_stub(&method_def.body)),
        );
        // rakudo's `is raw` sets the same `rw` flag as `is rw`.
        let rw = method_def.is_rw || method_def.is_raw;
        attrs.insert("rw".to_string(), Value::truth(rw));
        attrs.insert("readonly".to_string(), Value::truth(!rw));
        // `Code.line`/`Code.file` — the declaration site, reported for a
        // `Method` the same way `SubData::source_line`/`source_file` report it
        // for a `Sub`. The line rides on the method's own compiled body
        // (stamped by `Compiler::compile_method_body`); the file is the one
        // registration already recorded on the `MethodDef` for backtrace
        // attribution. A method with neither (a synthetic/native method, or one
        // installed through the MOP) reports `Nil`, never a fabricated
        // location.
        attrs.insert(
            "line".to_string(),
            method_def
                .compiled_code
                .as_ref()
                .and_then(|cc| cc.source_line)
                .map(Value::int)
                .unwrap_or(Value::NIL),
        );
        attrs.insert(
            "file".to_string(),
            method_def
                .source_file
                .as_ref()
                .map(|f| {
                    let source_file = Symbol::intern(f);
                    Value::str(self.format_routine_file(f.clone(), Some(source_file)))
                })
                .unwrap_or(Value::NIL),
        );
        // The method name is always recorded so `CALL-ME` on a dispatcher
        // (no single callable of its own) can re-dispatch on the first
        // argument, mirroring the old Sub-shaped dispatcher's
        // `sub_multi_method_dispatcher_name` re-dispatch.
        attrs.insert(
            "__mutsu_lookup_method".to_string(),
            Value::str(name.to_string()),
        );
        // The owning class is likewise recorded whenever known, dispatcher or
        // not: `^add_method`'s multi-family alias detection
        // (`unwrap_method_instance_callable`) needs `__mutsu_lookup_class`
        // present on a DISPATCHER too, mirroring the pre-Instance code, which
        // set the equivalent Sub env tag unconditionally.
        if let Some(owner) = owner_class {
            attrs.insert(
                "__mutsu_lookup_class".to_string(),
                Value::str(owner.to_string()),
            );
        }
        // Record the candidate slot + callable so a `.wrap` on this Method
        // object can register a class-keyed wrap chain (see `wrap` dispatch
        // for Method instances), and so `CALL-ME` can invoke it directly.
        // Single (non-multi) methods are candidate 0; multi methods are
        // wrapped through their `.candidates[N]` entries instead. `.package`
        // shares the same gate: a real Rakudo multi *dispatcher*'s own
        // `.package` is an internal synthetic type (`(Dummy)`), not the
        // declaring class, so it is deliberately left unset here rather than
        // guessed -- but each individual (non-dispatcher) candidate's
        // `.package` is `owner_class`, or the role a composed method was
        // written in (#23800).
        //
        // ADR-0019 Phase F box F1: `__mutsu_method_callable` is the Sub value
        // that `CALL-ME` invokes, unifying this Instance's representation
        // with the plain-Sub shape `.^lookup`/`.^find_method` used to return
        // directly (`todo/tickets/classhow-lookup-returns-sub-not-method-
        // instance.md`) -- a dispatcher has no single callable (it must
        // re-dispatch on the first argument the way the old Sub-shaped
        // dispatcher's `sub_multi_method_dispatcher_name` did), so only a
        // non-dispatcher candidate gets one.
        if let Some(owner) = owner_class
            && !is_dispatcher
        {
            attrs.insert(
                "__mutsu_lookup_candidate_idx".to_string(),
                Value::int(candidate_idx as i64),
            );
            attrs.insert(
                "package".to_string(),
                Value::package(Symbol::intern(method_def.declaring_role().unwrap_or(owner))),
            );
            attrs.insert(
                "__mutsu_method_callable".to_string(),
                crate::runtime::methods_classhow_lookup::method_def_callable(
                    owner,
                    name,
                    method_def,
                    self.types.has_role(owner),
                ),
            );
        }

        // Build a Signature object for this method, threading the return type
        // so that `.signature.returns` reflects a `--> Type` declaration. Real
        // Rakudo's `Method.signature` always carries the invocant as
        // `params[0]` (`B.^find_method('foo').signature.gist` is
        // `(B $:: $!a, *%_)`, not `($!a, *%_)`) -- prepend one the same way
        // `method_def_callable` does for the actual callable, unless the
        // declaration already names one explicitly. Without this,
        // `.signature.params[N]` was off by one against the invocant-carrying
        // `Sub`-shaped signature `.^lookup`/`.^find_method` used to return
        // directly (roast S06-signature/introspection.t).
        // A dispatcher's signature is its proto's, never a candidate's.
        let declared = if is_dispatcher {
            self.method_dispatcher_param_defs(owner_class, name)
        } else {
            method_def.param_defs.to_vec()
        };
        let has_explicit_invocant = declared.iter().any(|pd| pd.is_invocant);
        let mut full_param_defs = Vec::with_capacity(declared.len() + 1);
        if let Some(owner) = owner_class
            && !has_explicit_invocant
        {
            // A role's method takes the class the role is composed into.
            let invocant = if self.types.has_role(owner) {
                crate::runtime::GENERIC_CLASS_TYPE
            } else {
                owner
            };
            full_param_defs.push(crate::runtime::methods_classhow_lookup::make_invocant_param(invocant));
        }
        full_param_defs.extend(declared);
        // Cache the materialized Signature under a stable per-(owner, name,
        // candidate) key when one is available (a real candidate, not the
        // synthetic multi dispatcher -- mirrors the `__mutsu_lookup_
        // candidate_idx`/`package`/`__mutsu_method_callable` gate just
        // above), so repeated `.^find_method(...).signature` reads for the
        // SAME declaration return the same `Signature`/`Parameter` objects
        // instead of a fresh, un-mixin-able one every time -- see
        // `crate::value::signature::SubSignatureKey::Method`'s doc comment.
        let method_sig_cache_key = owner_class.filter(|_| !is_dispatcher).map(|owner| {
            crate::value::signature::SubSignatureKey::from_method(owner, name, candidate_idx)
        });
        if let Some(key) = &method_sig_cache_key
            && let Some(cached) = crate::value::signature::cached_sub_signature(key)
        {
            attrs.insert("signature".to_string(), cached);
        } else {
            let sig_info = crate::value::signature::param_defs_to_sig_info(
                &full_param_defs,
                return_type.clone(),
                crate::value::signature::SigHome::Routine,
            );
            // Thread an owner key so a parameter's own `#=`/`#|` doc comment
            // is reachable through `.signature.params[N].WHY` -- mirrors
            // `sub_signature_value`'s owner-key format exactly (`"ClassName::
            // name"`), without which `__mutsu_owner_sub` was never set on the
            // Parameter object and the comment was unreachable (roast
            // S26-documentation/why-trailing.t's "invocant comment" case).
            let owner_key = owner_class.map(|owner| {
                crate::qualified::qualified_text(owner, name)
                    .as_str()
                    .to_string()
            });
            let signature = crate::value::signature::make_signature_value_with_owner(
                sig_info,
                owner_key,
                Some(self),
            );
            if let Some(key) = method_sig_cache_key {
                crate::value::signature::cache_sub_signature(key, signature.clone());
            }
            attrs.insert("signature".to_string(), signature);
        }
        if let Some(signature) = attrs.get("signature")
            && let Some(ty) = method_def.routine_cell.return_type()
            && let ValueView::Instance { attributes, .. } = signature.view()
        {
            attributes.bind_attr_through("returns", ty);
        }

        // Return type
        let rt = return_type.unwrap_or_else(|| "Mu".to_string());
        let rt_value = method_def.routine_cell.return_type().unwrap_or_else(|| {
            self.caches.cached_meta_parameterized_type(&rt)
                .unwrap_or_else(|| Value::package(Symbol::intern(&rt)))
        });
        attrs.insert("returns".to_string(), rt_value.clone());
        attrs.insert("of".to_string(), rt_value);

        // For a multi method dispatcher, attach one Method object per
        // candidate so that `.candidates` returns them. A non-multi (single)
        // method is its own sole candidate.
        let candidates: Vec<Value> = match explicit_candidates {
            Some(cands) => cands,
            None => match overloads {
                Some(defs) if is_dispatcher => defs
                    .iter()
                    .enumerate()
                    .map(|(idx, def)| {
                        self.make_method_object_with_owner_ex(
                            name,
                            def,
                            false,
                            def.return_type.clone(),
                            None,
                            owner_class,
                            true,
                            None,
                            idx,
                        )
                    })
                    .collect(),
                _ => Vec::new(),
            },
        };
        // A dispatcher answers its candidates even when it has none (a lone
        // `proto method`).
        if !candidates.is_empty() || is_dispatcher {
            attrs.insert("candidates".to_string(), Value::array(candidates));
        }

        // Real Raku: `.^lookup`/`.^find_method` walk the whole MRO and DO
        // surface a submethod (`.^methods`/`.^method_table`, this function's
        // other callers, filter submethods out before ever reaching here --
        // see `collect_class_methods`'s doc comment -- so this case was
        // previously unreachable); its `.^name` is `Submethod`, not `Method`
        // (`raku -e 'class C { submethod BUILD {} }; say C.^lookup("BUILD")
        // .^name'` -> `Submethod`). A multi dispatcher's own submethod-ness
        // isn't modeled (Raku does not support `multi submethod`), so this
        // only matters for the non-dispatcher/candidate case.
        let instance_class_name = if method_def.is_submethod {
            "Submethod"
        } else {
            "Method"
        };
        // A declared method keeps one identity per owning class, however
        // often its object is rebuilt (#18107); a dispatcher is synthetic.
        let method_obj = match owner_class.filter(|_| !is_dispatcher) {
            Some(owner) => Value::make_instance_with_id(
                Symbol::intern(instance_class_name),
                attrs,
                method_def
                    .routine_cell
                    .method_object_id(Symbol::intern(owner)),
            ),
            None => Value::make_instance(Symbol::intern(instance_class_name), attrs),
        };
        // A non-multi (single) method's own `.candidates` is itself, a
        // one-element list -- verified against `raku`
        // (`Foo.^lookup('bar').candidates[0]` on a plain method, not just a
        // multi's). Set once the Instance exists so it can hold a self-copy.
        if !is_dispatcher && let ValueView::Instance { attributes, .. } = method_obj.view() {
            // The method itself, not a copy: `$m.candidates[0] === $m`.
            attributes.insert("candidates", Value::array(vec![method_obj.clone()]));
        }
        self.types.method_object_with_routine_mixins(method_obj, method_def, name, owner_class, is_dispatcher)
    }


    pub(super) fn classhow_methods_tree(
        &self,
        class_name: &str,
        include_private: bool,
    ) -> Result<Value, RuntimeError> {
        let mut result = Vec::new();

        // First: own methods
        self.collect_class_methods(class_name, include_private, &mut result);

        // Then: each parent's tree as a nested array
        if let Some(class_def) = self.types.registry().classes.get(class_name) {
            for parent in &class_def.parents {
                let subtree = self.classhow_methods_tree(parent, include_private)?;
                result.push(subtree);
            }
        }

        Ok(Value::array(result))
    }

    /// Collect all methods named `method_name` across the MRO of `target`.
    /// Returns a list of callable Sub values, one per class in the MRO that
    /// defines the method. This implements `.can(method-name)`.
    /// Whether `^can` must not see `method_name` on `target` yet: the class is
    /// not composed, and every candidate of that name it has came from
    /// `^add_multi_method` (rakudo holds those until `compose`), with no
    /// inherited method of the name behind them.
    // Cost: O(d), d = the class's MRO depth.
    pub(super) fn can_hides_pending_multi(&mut self, target: &Value, method_name: &str) -> bool {
        if self.types.registry().pending_multi_methods.is_empty() {
            return false;
        }
        let class = match target.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => return false,
        };
        if !self
            .types.registry()
            .pending_multi_methods
            .contains(&(class.clone(), method_name.to_string()))
        {
            return false;
        }
        let owner = Symbol::intern(&class);
        let name = Symbol::intern(method_name);
        if self
            .types.registry()
            .user_methods(owner, name)
            .is_some_and(|defs| defs.iter().any(|def| !def.is_multi))
        {
            return false;
        }
        let mro = self.types.class_mro(&class);
        let inherited: Vec<String> = mro.iter().skip(1).map(|c| c.resolve()).collect();
        // A probe: `^can` asks whether a method exists, which rakudo answers
        // without running a `where` clause, so a dying one reads as absent.
        !inherited.iter().any(|parent| {
            self.resolve_method_with_owner(parent, method_name, &[])
                .ok()
                .flatten()
                .is_some()
        })
    }

    pub(crate) fn collect_can_methods(&mut self, target: &Value, method_name: &str) -> Vec<Value> {
        if method_name == "DEPRECATED"
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && crate::value::attribute_class::is_attribute_class(class_name)
            && attributes.as_map().contains_key(crate::sym!("DEPRECATED"))
        {
            return vec![Value::routine_parts(
                crate::sym!("Attribute"),
                crate::sym!("DEPRECATED"),
                false,
            )];
        }
        // A metamethod (`method ^foo`) is the HOW's, not the type's.
        if method_name.starts_with('^') || self.can_hides_pending_multi(target, method_name) {
            return Vec::new();
        }
        // A Mixin (`but`/`does`, or a trait handler's `$routine does Role`) has
        // no entry of its own in the class registry, so the generic MRO walk
        // below (keyed by `mop_receiver_owner`) never sees it and mixin-added
        // methods are invisible to `.^can` / `nqp::can` even though `.can`
        // (dispatch_mixin_method_call) already finds them. Delegate to the
        // wrapped value for the base MRO, then add methods contributed by
        // the mixed-in roles, mirroring the `.can` handling above.
        if let ValueView::Mixin(inner, mixins) = target.view() {
            // A method `.^add_method` installed on a value mixin's
            // composition (#20956).
            if let Some(added) = mixins.added_method(method_name) {
                return vec![added];
            }
            // The type object of `Class.^mixin(R)` has a registered class of
            // its own: the methods installed on it (`^add_method`) count.
            if let Some(mixin_class) = self.types.mixin_class_of_type_object(target) {
                let found = self.collect_can_methods(
                    &Value::package(Symbol::intern(&mixin_class)),
                    method_name,
                );
                if !found.is_empty() {
                    return found;
                }
            }
            let mut results = self.collect_can_methods(inner.as_ref(), method_name);
            if (mixins.contains_key(method_name)
                || mixins.contains_key(MetaNs::Attr.str_key_for_str(method_name)))
                && results.is_empty()
            {
                results.push(Value::routine_parts(
                    crate::sym!("Mixin"),
                    Symbol::intern(method_name),
                    false,
                ));
            }
            for role_name in mixins.keys().filter_map(|key| {
                key.strip_prefix("__mutsu_role__")
                    .map(|name| name.to_string())
            }) {
                if let Some(role) = self.types.registry().roles.get(&role_name)
                    && let Some(defs) = role.methods.get(method_name)
                {
                    for def in defs {
                        results.push(Value::make_sub(
                            Symbol::intern(&role_name),
                            Symbol::intern(method_name),
                            def.params.clone(),
                            def.param_defs.clone(),
                            (*def.body).clone(),
                            def.is_rw,
                            crate::env::Env::new(),
                        ));
                    }
                }
            }
            self.methods_of_mixed_in_class(target, method_name, &mut results);
            self.mixin_of_can_entry(target, method_name, &mut results);
            return results;
        }
        // A built-in iterator does `Iterator` and, when it knows its count,
        // `PredictiveIterator`: its protocol methods are those roles' rows, found
        // by the owners of its opaque shape (ADR-11276 §9.126).
        if let Some(owners) = crate::builtins::method_table::opaque_owners_of(target)
            && matches!(
                target.receiver_shape(),
                Some(crate::value::DispatchShape::Iterator | crate::value::DispatchShape::PredictiveIterator)
            )
        {
            let method = Symbol::intern(method_name);
            if let Some(owner) = owners
                .iter()
                .find(|owner| crate::builtins::method_table::owner_declares(owner, method))
            {
                return vec![Value::routine_parts(
                    Symbol::intern(owner),
                    method,
                    false,
                )];
            }
        }
        let class_name = match target.view() {
            ValueView::RakuAst(node) => node.class.printed_name().to_string(),
            ValueView::Enum { enum_type, .. } => enum_type.resolve(),
            _ => self.mop_receiver_owner(target),
        };
        // RakuAST model classes are native type objects rather than ordinary
        // ClassDef entries. Keep `.^can` in lockstep with `.^methods` and
        // `.^method_table` by consulting their shared model metadata. Like an
        // ordinary `.^can` this spans the whole MRO, not just the receiver's
        // own class, so an inherited model method is found too.
        if let Some(names) = crate::builtins::method_table::rakuast_reflection::inherited_method_names(&class_name) {
            return if names.contains(&method_name) {
                vec![Value::routine_parts(
                    Symbol::intern(&class_name),
                    Symbol::intern(method_name),
                    false,
                )]
            } else {
                Vec::new()
            };
        }
        // A meta-object (`$type.HOW`) is a `Metamodel::*HOW` type object here;
        // its metamethods are the `ctors_mop` rows owned by that HOW class
        // (`nqp::can($type.HOW, "roles")`, the probe `RakuAST::Utils` makes).
        if class_name.starts_with("Metamodel::")
            && class_name.ends_with("HOW")
            && crate::builtins::method_table::owner_declares(&class_name, Symbol::intern(method_name))
        {
            return vec![Value::routine_parts(
                Symbol::intern(&class_name),
                Symbol::intern(method_name),
                false,
            )];
        }
        let mro = self.classhow_mro_unhidden_names(target);
        let mut results = Vec::new();
        // Built-in MRO levels that declare `method_name` themselves (#9869):
        // `.^can` answers one candidate per declaring class, most-derived
        // first (`Str.^can("uc")` is Str's and Cool's). They sit at the tail
        // of any MRO, so they are appended after the user-class candidates
        // and the attribute-accessor probes below.
        let mut native_declared: Vec<&str> = Vec::new();
        let mro_strs: Vec<&str> = mro.iter().map(String::as_str).collect();
        for (m, cn) in mro.iter().enumerate() {
            // The candidate list comes from the canonical `Registry::method_
            // entries[(owner, name)].user_candidates` table (ADR-0019 Phase F
            // box F1 item 2) rather than `ClassDef::methods` directly --
            // `sync_user_method_entries` keeps the two in lockstep, verified
            // with zero mismatches across a full `t/`+roast sweep by the
            // shadow check this cutover retires (#6402).
            // An enum's own methods are those of the roles it does.
            if self.types.enum_declares(cn, method_name) {
                native_declared.push("Enumeration");
                continue;
            }
            let defs = if self.types.registry().classes.contains_key(cn) {
                self.types.registry().user_method_overloads(cn, method_name)
            } else {
                self.types.registry()
                    .get_method_overloads_with_role_fallback(cn, method_name)
            };
            // Rakudo flattens a role's methods into the class that does it
            // (`List.^can('of')` finds `Positional.of` as List's), so a role the
            // catalog composes at this level counts as declared by the level.
            if defs.is_none()
                && (crate::builtins::method_introspection::native_method_declared(cn, method_name)
                    || crate::builtin_types::catalog::builtin_type_roles_strs(cn)
                        .iter()
                        .any(|role| {
                            crate::builtin_types::catalog::composes_role_at(&mro_strs, m, role)
                                && crate::builtins::method_introspection::native_method_declared(
                                    role.split_once('[').map_or(*role, |(base, _)| base),
                                    method_name,
                                )
                        }))
            {
                native_declared.push(cn);
            }
            if let Some(defs) = defs {
                let visible: Vec<&MethodDef> = defs
                    .iter()
                    .filter(|def| !def.is_my || cn == &class_name)
                    .collect();
                // A multi method contributes ONE dispatcher entry per class
                // (Raku's `.can` returns the dispatcher Method, not one entry
                // per candidate). The dispatcher-shaped Sub re-dispatches on
                // invocation (see sub_multi_method_dispatcher_name).
                if visible.len() > 1 || visible.iter().any(|d| d.is_multi) {
                    if let Some(def) = visible.first() {
                        let mut full_param_defs = vec![crate::runtime::methods_classhow_lookup::make_invocant_param(cn)];
                        full_param_defs.extend(
                            def.param_defs
                                .iter()
                                .filter(|p| p.name.as_str() != "self")
                                .cloned(),
                        );
                        let mut env = crate::env::Env::new();
                        env.insert(
                            "__mutsu_callable_type".to_string(),
                            Value::str_from(if def.is_submethod {
                                "Submethod"
                            } else {
                                "Method"
                            }),
                        );
                        env.insert(
                            "__mutsu_lookup_class".to_string(),
                            Value::str(cn.to_string()),
                        );
                        env.insert(
                            "__mutsu_lookup_method".to_string(),
                            Value::str(method_name.to_string()),
                        );
                        results.push(Value::make_sub(
                            Symbol::intern(cn),
                            Symbol::intern(method_name),
                            def.params.clone(),
                            full_param_defs,
                            (*def.body).clone(),
                            def.is_rw,
                            env,
                        ));
                    }
                    continue;
                }
                for def in visible {
                    // The candidate slot of the method-wrap registry, so a
                    // `.wrap` on this Sub wraps the method's later dispatch
                    // (see `.wrap` in `methods_sub.rs`), as it does for the
                    // `.^lookup` / `.^find_method` object.
                    let candidate_idx = defs.iter().position(|d| std::ptr::eq(d, def));
                    // A real method with an AST body is answered with the same
                    // `Method` object `.^lookup` / `.^find_method` build, so a
                    // role mixed into the method (`$method does R`) and a
                    // `.wrap` are visible through `.^can` too (hide-methods
                    // filters `.^can` results by `~~ MethodWrapped`).
                    if !def.body.is_empty() && !def.is_submethod {
                        results.push(self.make_method_object_with_owner(
                            method_name,
                            def,
                            false,
                            def.return_type.clone(),
                            None,
                            Some(cn),
                        ));
                        continue;
                    }
                    // Prepend "self" to params so the method can be called
                    // as $meth($invocant) — the first argument binds as self.
                    // Code handed to `^add_method` (`sub ($a, $b = 5) {...}`)
                    // already carries its invocant as the first positional,
                    // so it keeps its own signature instead of gaining a
                    // second synthetic one (arity 1, not 2).
                    let has_explicit_invocant = def
                        .param_defs
                        .iter()
                        .any(|pd| pd.is_invocant);
                    let (params, param_defs) = if has_explicit_invocant {
                        (def.params.clone(), def.param_defs.clone())
                    } else {
                        let mut params = vec!["self".to_string()];
                        params.extend(def.params.iter().filter(|p| p.as_str() != "self").cloned());
                        let mut param_defs = vec![crate::runtime::methods_classhow_lookup::make_invocant_param(cn)];
                        param_defs.extend(
                            def.param_defs
                                .iter()
                                .filter(|p| p.name.as_str() != "self")
                                .cloned(),
                        );
                        (std::sync::Arc::new(params), std::sync::Arc::new(param_defs))
                    };
                    let mut env = crate::env::Env::new();
                    env.insert(
                        "__mutsu_lookup_class".to_string(),
                        Value::str(cn.to_string()),
                    );
                    env.insert(
                        "__mutsu_lookup_method".to_string(),
                        Value::str(method_name.to_string()),
                    );
                    if def.body.is_empty() && def.compiled_code.is_some() {
                        // The method's code lives only in its compiled form
                        // (`^add_method` of a declared `sub`), so this Sub has
                        // no AST body to run: shape it like a dispatcher,
                        // which re-dispatches by name with the first argument
                        // as the invocant.
                        env.insert(
                            "__mutsu_callable_type".to_string(),
                            Value::str_from(if def.is_submethod {
                                "Submethod"
                            } else {
                                "Method"
                            }),
                        );
                    } else if let Some(idx) = candidate_idx {
                        env.insert(
                            "__mutsu_lookup_candidate_idx".to_string(),
                            Value::int(idx as i64),
                        );
                    }
                    results.push(Value::make_sub(
                        Symbol::intern(cn),
                        Symbol::intern(method_name),
                        params,
                        param_defs,
                        (*def.body).clone(),
                        def.is_rw,
                        env,
                    ));
                }
            }
        }
        // Check for auto-generated attribute accessors (has $.x creates an accessor method).
        if results.is_empty() {
            let mut class_attrs = self.types.collect_class_attributes(&class_name);
            // A role type object answers `.can` as its pun: a public attribute
            // the role declares has its accessor there (`R.can('request')`,
            // WebService::FootballData).
            if class_attrs.is_empty()
                && let Some(role) = self.types.registry().roles.get(&class_name)
            {
                class_attrs = role.attributes.clone();
            }
            if let Some(attr) = class_attrs
                .iter()
                .find(|attr| attr.is_public && attr.name == method_name)
            {
                // The same object `.^lookup` answers, carrying the accessor's
                // wrap identity: Object::Permission wraps the accessor it gets
                // from `$package.^can($name)[0]`.
                let owner = self
                    .attribute_accessor_owner(&class_name, method_name)
                    .map_or_else(|| class_name.clone(), |owner| owner.resolve());
                results.push(self.instance_accessor_method_object(
                    method_name,
                    &owner,
                    attr.is_rw,
                    attr.source_line,
                    attr.source_file.map(|f| f.as_str()),
                ));
            }
        }
        // Class-level attributes (`my $.x` / `our $.x`) get a reader accessor
        // too, but they are never in `collect_class_attributes` (they are not
        // instance attributes at all — see `collect_class_methods`'s matching
        // comment), so probe `class_level_attrs` (with its own MRO walk)
        // directly.
        if results.is_empty() && self.types.has_class_level_attr(&class_name, method_name) {
            results.push(Value::routine_parts(
                Symbol::intern(&class_name),
                Symbol::intern(method_name),
                false,
            ));
        }
        // The objects `.^lookup` answers (`"a".can("uc")[0].signature`).
        results.extend(
            native_declared
                .into_iter()
                .map(|cn| self.make_native_method_object(method_name, cn)),
        );
        // Also check for native/builtin methods if no user-defined methods found.
        // For built-in types, consult the native-method-row catalog to see if
        // the method exists.
        if results.is_empty() {
            let method_sym = Symbol::intern(method_name);
            // ADR-0019 Phase E box E11 (`todo/deep/adr0019-e5-e7-entry-
            // routing.md` "E7 step 4"): the arity-cascade catalog
            // (`Interpreter::e2_native_method_exists`) replaces invoking
            // `native_method_0arg`/`native_method_1arg` with a dummy
            // `Value::NIL` arg just to answer an EXISTENCE question --
            // `MUTSU_VM_STATS=1` shadow-checked against the dummy-probe it
            // replaces over the full `t/` suite with zero mismatches after
            // the E11 slice 2 catalog-completeness pass (Cool/Any/Mu/Code/
            // Signature/IO::Path/IO::Handle rows, plus the native-int-coerce
            // family). The declared per-type list and `classhow_find_method`
            // branches stay: they cover slow-path methods invisible to the
            // pure arity cascade (`Buf.allocate`) and class-registry-only
            // methods outside `BUILTIN_METHOD_OWNERS` (e.g. `Cancellation`'s
            // `cancel`, the one case that still diverges from the catalog).
            let e2_exists = self.e2_native_method_exists(target, method_sym.as_str());
            let has_native = e2_exists
                // Slow-path builtin methods (block-taking / `&mut self`, e.g.
                // `Buf.allocate`) are invisible to the pure native probe; the
                // declared per-type lists cover them. NativeHelpers::Blob's
                // `blob-from-pointer` branches on `$type.can('allocate')` and
                // takes a REPR-poking fallback when it wrongly answers false.
                || crate::builtins::builtin_type_methods::builtin_type_method_listed(&class_name, method_name)
                // Check native methods registered on the target class or its
                // MRO. A proto with no candidates has no user overload row,
                // but its marker is still an introspectable method.
                || mro.iter().any(|owner| {
                    self.types.registry()
                        .method_entry_proto(owner, method_name)
                        .is_some()
                })
                // Built-in systemic classes such as Distro and Kernel keep
                // their native methods in ClassDef rather than in the user
                // method table. Preserve those entries even when their name
                // also matches a ClassHOW meta-method (Distro.^can('name')
                // must describe the instance's native accessor).
                || mro.iter().any(|owner| {
                    self.types.registry()
                        .classes
                        .get(owner)
                        .is_some_and(|class_def| class_def.native_methods.contains(method_name))
                })
                // A declaration of the class the MRO walk above does not list
                // as a method: a grammar's `token` / `rule` / `regex` (and its
                // `proto`), found by the same lookup `.^lookup` makes. The
                // built-in methods are rows, answered above; ClassHOW's own
                // meta-methods are not methods of the introspected type
                // (ADR-21132 D6 condition 3).
                || {
                    let pkg = Value::package(Symbol::intern(&class_name));
                    self.classhow_lookup_impl(&pkg, method_name, false).is_some()
                };
            if has_native {
                results.push(Value::routine_parts(
                    Symbol::intern(&class_name),
                    Symbol::intern(method_name),
                    false,
                ));
            }
        }
        // Grammars inherit parse/subparse/parsefile from the built-in Grammar
        // type. These are dispatched natively (no ClassDef.methods entry), so the
        // MRO walk above misses them — probe the grammar-ness of the target.
        if results.is_empty()
            && super::GrammarParse::of(method_name).is_some()
            && self.class_is_grammar(&class_name)
        {
            results.push(Value::routine_parts(
                Symbol::intern(&class_name),
                Symbol::intern(method_name),
                false,
            ));
        }
        // Built-in exception instances expose their attributes as accessor
        // methods (e.g. X::Undeclared.suggestions, .symbol). The HOW
        // metamodel has no user class def for these, so probe the instance's own
        // attribute map directly. Do not use the X:: namespace alone as the
        // test: user classes may be declared there too (for example DB model
        // classes named X::Model::*).
        if results.is_empty()
            && let ValueView::Instance {
                class_name: cn,
                attributes,
                ..
            } = target.view()
            && self
                .types.class_mro(cn.as_str())
                .iter()
                .any(|parent| *parent == crate::sym!("Exception"))
            && attributes.contains_key(method_name)
        {
            results.push(Value::routine_parts(
                Symbol::intern(&class_name),
                Symbol::intern(method_name),
                false,
            ));
        }
        // For enum values, also check enum-specific methods (key, value, Int, Str, etc.)
        if results.is_empty()
            && matches!(target.view(), ValueView::Enum { .. })
            && crate::runtime::methods_enum_dispatch::enum_member_has_method(target, method_name)
        {
            results.push(Value::routine_parts(
                Symbol::intern(&class_name),
                Symbol::intern(method_name),
                false,
            ));
        }
        results
    }
}

impl crate::runtime::type_state::TypeState {
    // Cost: O(n), n = size of the declaration's source tree.
    /// The `.gist` of a grammar `token`/`rule`/`regex` method object: the
    /// declarator, its name and the braced body, e.g. `token love { '<3' | love }`
    /// (Rakudo prints the declaration source). The body is re-rendered from the
    /// source-level regex tree, so its spacing is normalized rather than verbatim.
    fn token_declaration_source(&self, owner: &str, name: &str) -> Option<String> {
        let registry = self.routines();
        let key =
            crate::qualified::qualified(Symbol::intern(owner), Symbol::intern(name)).resolve();
        let Some(first) = registry
            .token_defs
            .get(&Symbol::intern(&key))
            .and_then(|defs| defs.first())
        else {
            // A `proto token name {*}` has no body of its own.
            return registry
                .proto_tokens
                .contains(&key)
                .then(|| format!("token {name} {{*}}"));
        };
        token_def_source(first, name)
    }

    /// A role composed onto a method at declaration (`multi sub
    /// trait_mod:<is>(Method $m, :$tag!) { $m does Tag }`) belongs to the
    /// method itself, so every method object the metaclass hands out for it
    /// (`.^methods`, `.^find_method`, `.^lookup`) carries it:
    /// `C.^methods.grep(Tag)` finds the tagged methods (Tinky's
    /// `is before-apply-workflow` callbacks).
    fn method_object_with_routine_mixins(
        &self,
        method_obj: Value,
        method_def: &MethodDef,
        name: &str,
        owner_class: Option<&str>,
        is_dispatcher: bool,
    ) -> Value {
        // A dispatcher is the `proto method` itself: its traits ran on the
        // proto's cell, not on any candidate's.
        // The dispatcher of a plain `multi` is generated: it has what the
        // program mixed into it.
        let cell = if is_dispatcher {
            owner_class.and_then(|owner| self.dispatcher_cell(owner, name))
        } else {
            Some(method_def.routine_cell.clone())
        };
        match cell {
            Some(cell) => cell.composed_view(method_obj.clone()).unwrap_or(method_obj),
            None => method_obj,
        }
    }
}

/// The declaration of the `token`/`rule`/`regex` `def`, spelled `name`.
// Cost: O(n), n = size of the declaration's source tree.
pub(super) fn token_def_source(def: &FunctionDef, name: &str) -> Option<String> {
    let lit = def.body.first().and_then(crate::ast::Stmt::expr_constant)?;
    if let Some(src) = lit.regex_declared_source() {
            return Some(src.to_string());
        }
        let tree = lit.regex_source_tree()?;
        let kind = match tree.declaration_kind? {
            crate::regex_tree::RegexDeclKind::Token => "token",
            crate::regex_tree::RegexDeclKind::Rule => "rule",
            crate::regex_tree::RegexDeclKind::Regex => "regex",
        };
        Some(format!("{kind} {name} {{ {} }}", tree.to_source().trim()))
}
