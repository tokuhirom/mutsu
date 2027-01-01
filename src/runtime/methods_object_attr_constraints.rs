use super::*;
use crate::symbol::Symbol;
use crate::value::AttrMap;

/// Where an attribute declaration was written -- see
/// [`crate::runtime::module_state::ModuleState::attribute_decl_scope`].
#[derive(Clone, Copy)]
pub(crate) struct AttrWhereScope {
    pub(crate) unit: Option<Symbol>,
    pub(crate) package: Symbol,
}

impl Interpreter {

    /// Does `value` satisfy an attribute's `where` predicate? `scope` is where
    /// the declaration was written (see [`crate::runtime::module_state::ModuleState::attribute_decl_scope`]): the
    /// predicate is checked during construction or through an accessor called
    /// from another compunit, so -- like an attribute default
    /// (`eval_attr_default_expr`) -- it has to run with its own unit and
    /// package in effect, or a bare call to a sub declared beside a `unit
    /// class` (`where { check-locale($_) }`) dies with "Unknown function" and
    /// the constraint reads as failed (ecosystem `Date::Calendar::Gregorian`).
    /// A predicate that dies hands its exception on, as rakudo's does.
    // Cost: O(P), P = cost of evaluating and invoking the predicate.
    pub(crate) fn check_attribute_where_constraint(
        &mut self,
        pred: &crate::opcode::DeclTraitArg,
        value: &Value,
        scope: AttrWhereScope,
    ) -> Result<bool, RuntimeError> {
        let saved_unit = self.current_unit;
        if let Some(unit) = scope.unit {
            self.current_unit = unit;
        }
        let saved_package_sym = self.current_package_sym();
        self.set_current_package_sym(scope.package);
        // The predicate's names (`Term` in `has @.t where { all($_) ~~ Term }`)
        // resolve relative to the declaring class, not to the method that
        // happens to be constructing the object: anchor the running-package
        // lookups on it for the duration of the check.
        self.types.push_method_class_sym(scope.package, None);
        // Closures the predicate builds (`where { chk($^a) }`) stamp the file of
        // the innermost routine frame as their own `source_file`, and enter
        // that compunit when called. Construction runs under the caller's
        // frame, so without a frame for the declaring unit the closure belongs
        // to whoever called `.new` and cannot see the declaring file's imports
        // (a proto/multi family `use`d beside the class: ecosystem Net::BGP).
        let decl_file = match scope.unit {
            Some(unit) if unit != crate::runtime::main_unit() => Some(unit),
            _ => self.io.program_path_sym,
        };
        self.push_block_routine_with_location(
            scope.package,
            crate::sym!(""),
            None,
            self.executing_source_file_sym(),
            decl_file,
        );
        let ok = self.check_attribute_where_constraint_in_scope(pred, value);
        if matches!(ok, Ok(true)) {
            self.note_clause_accepted(super::ctor_checks::clause_address(pred), value);
        }
        self.pop_routine();
        self.types.pop_method_class();
        self.set_current_package_sym(saved_package_sym);
        self.current_unit = saved_unit;
        ok
    }

    fn check_attribute_where_constraint_in_scope(
        &mut self,
        pred: &crate::opcode::DeclTraitArg,
        value: &Value,
    ) -> Result<bool, RuntimeError> {
        // The implicit topic `$_` is seeded to the candidate value BEFORE
        // evaluating the predicate, unconditionally -- mirroring the subset
        // `where`-predicate's own inline execution (`type_matches_value`'s
        // `Expr::Block`/`Expr::Lambda` handling), which always binds the
        // candidate to `$_`/the param name rather than trying to detect
        // whether the predicate "uses" it first.
        //
        // A prior version only seeded `_` when the compiled chunk's
        // `free_var_syms` recorded a read of it, to cover `where .so` /
        // `where .all ~~ Cool` (implicit-topic method calls) without
        // disturbing a plain value/type/Junction predicate. But `$_` is a
        // magic/dynamic variable resolved through env, not a genuine lexical
        // closure capture, so an ordinary BLOCK predicate that reads it
        // explicitly (`has Numeric $.lat where { -90 <= $_ <= 90 }`) does
        // NOT reliably show up in `free_var_syms` either -- `_` then stayed
        // unseeded, the block evaluated against a stale/absent topic, and
        // the predicate silently always passed (ecosystem `Date::Event`
        // t/5-lat-lon.t: `$o.lat: 999` never died).
        //
        // Seeding unconditionally is safe for every predicate shape: a
        // plain value/type/Junction predicate (`where Int`, `where 42|3`)
        // never reads `_`, so seeding it is a no-op for evaluation, and
        // `smart_match_values` below already implements "a Bool RHS is the
        // match result regardless of the topic" (rakudo: smartmatch against
        // `True` always matches) -- so a block/`.so` predicate's boolean
        // result and a plain value/type/Junction predicate both resolve
        // correctly through the same `smart_match_values` call, and the
        // `uses_topic` branch this replaced is no longer needed.
        let saved_topic = self.env().get("_").cloned();
        self.env_mut().insert("_".to_string(), value.clone());
        let pred_val = self.eval_decl_trait_arg(pred);
        match saved_topic {
            Some(v) => {
                self.env_mut().insert("_".to_string(), v);
            }
            None => {
                self.env_mut().remove("_");
            }
        }
        // `has $.x is default(V) where PRED` passes iff `value ~~ PRED`.
        // Smartmatch handles every predicate shape uniformly: a
        // Callable/WhateverCode (`* == 42`) is invoked with the value, a Junction
        // (`42|3`) is threaded, and a plain value/type is compared. Calling the
        // predicate directly only worked for Callables and mis-handled a Junction
        // predicate (S02-types/whatever.t "compile time Junction in `where`").
        let pred_val = pred_val?;
        // A block sees the value without a container, as a subset's does.
        if let ValueView::Sub(data) = pred_val.view()
            && data.compiled_code.is_some()
            && data.takes_topic()
        {
            let mut why = None;
            let accepted = self.call_subset_predicate(pred_val.clone(), value.clone(), &mut why);
            return why.map_or(Ok(accepted), |error| Err(*error));
        }
        self.vm_try_smart_match(value, &pred_val)
    }

    /// The attribute type constraints of `class_name`'s MRO, shared. A registered
    /// class answers from its memoized [`NativeCtorPlan`] (dropped at every
    /// class-shape mutation), so a construction does not re-walk the MRO and
    /// re-clone every `attribute_types` entry once per phase that asks; an
    /// unregistered one is collected on the spot.
    // Cost: O(1) for a registered class with a memoized plan; otherwise
    // O(m * a), m = MRO length, a = attributes per class.
    pub(crate) fn attribute_type_constraints_shared(
        &mut self,
        class_name: &str,
    ) -> std::sync::Arc<HashMap<String, String>> {
        if self.types.registry().classes.contains_key(class_name) {
            let plan = self.native_ctor_plan(crate::symbol::Symbol::intern(class_name));
            return plan.type_constraints.clone();
        }
        std::sync::Arc::new(self.collect_attribute_type_constraints(class_name))
    }

    /// [`crate::runtime::type_state::TypeState::collect_per_class_attrs`] for `class_name`, shared: a registered
    /// class answers from its memoized plan.
    // Cost: O(1) for a registered class with a memoized plan; otherwise
    // O(m * a), m = MRO length, a = attributes per class.
    pub(crate) fn per_class_attrs_shared(
        &mut self,
        class_name: &str,
    ) -> std::sync::Arc<Vec<(String, ClassAttributeDef)>> {
        if self.types.registry().classes.contains_key(class_name) {
            let plan = self.native_ctor_plan(crate::symbol::Symbol::intern(class_name));
            if let Some(shared) = plan.per_class_attrs.get() {
                return shared.clone();
            }
            let shared = std::sync::Arc::new(self.types.collect_per_class_attrs(class_name));
            let _ = plan.per_class_attrs.set(shared.clone());
            return shared;
        }
        std::sync::Arc::new(self.types.collect_per_class_attrs(class_name))
    }

    pub(crate) fn collect_attribute_type_constraints(
        &mut self,
        class_name: &str,
    ) -> HashMap<String, String> {
        let mut constraints = HashMap::new();
        // Names a more-derived class already declared: its declaration is the
        // attribute, typed or not, so a base's same-named type does not
        // apply (#17994, as `get_attr_type_constraint`).
        let mut declared: std::collections::HashSet<String> = Default::default();
        let mro = self.types.class_mro(class_name);
        for owner in mro.iter() {
            let owned: Vec<(String, String)> = match self.types.registry().classes.get(owner.as_str()) {
                Some(class_def) => {
                    let owned = class_def
                        .attribute_types
                        .iter()
                        .filter(|(k, _)| !declared.contains(*k))
                        .map(|(k, v)| (k.clone(), v.clone()))
                        .collect();
                    declared.extend(class_def.attributes.iter().map(|a| a.name.clone()));
                    owned
                }
                None => continue,
            };
            for (attr_name, tc) in owned {
                // See `get_attr_type_constraint`: a type declared in the owning
                // package is named `Owner::Name`, and the short name recorded at
                // the declaration site has to be resolved to it.
                let tc = self.resolve_type_name_for_owner(owner.as_str(), tc);
                constraints.entry(attr_name).or_insert(tc);
            }
        }
        constraints
    }

    pub(crate) fn enforce_attribute_where_constraints(
        &mut self,
        class_name: &str,
        class_attrs_info: &[ClassAttributeDef],
        attrs: &AttrMap,
    ) -> Result<(), RuntimeError> {
        let type_constraints = self.attribute_type_constraints_shared(class_name);
        for attr in class_attrs_info {
            let attr_name = &attr.name;
            let sigil = &attr.sigil;
            let where_constraint = &attr.where_constraint;
            let storage_key = super::attribute_storage_key(class_attrs_info, attr_name, *sigil);
            if let Some(constraint) =
                super::attribute_type_constraint(class_attrs_info, attr, &type_constraints)
                && (constraint.starts_with(char::is_uppercase)
                    || crate::qualified::is_type_capture(&constraint)
                    // A user `subset` may be spelled lower-case (`bom-ref`);
                    // only the native types (`int`, `str`) stay exempt.
                    || self.types.is_subset_type_name(&constraint))
                && let Some(value) = attrs.get(storage_key)
                && !value.is_nil()
            {
                // For array/hash attributes, the type constraint applies to
                // elements/values, not to the container itself.
                if *sigil == '@' || *sigil == '%' {
                    // Skip container-level type check for @ and % attributes;
                    // element-level checking happens at assignment time.
                } else if self.types.coercion_of(&constraint).is_some()
                    && crate::runtime::types::is_failure_value(value)
                {
                    // A conversion that answered a Failure stored it.
                } else if self.clause_accepted(self.subset_clause(&constraint), storage_key, value) {
                    // The store of the value checked it.
                } else if !self.declared_type_accepts(
                    // The declaration stored a lexical type under its
                    // registered name: a plain one is the outermost type.
                    self.written_type_spelling(&constraint, &constraint)
                        .as_deref()
                        .unwrap_or(&constraint),
                    value,
                )? && !self.is_container_subclass(&constraint)
                {
                    // Rakudo raises a typed X::TypeCheck::Assignment here (with
                    // the `expected X but got Y (repr)` wording), not an
                    // untyped AdHoc. The reported type carries the attribute's
                    // smiley (`Str:D`), which the constraint map drops.
                    let reported =
                        self.attribute_reported_constraint(class_name, attr_name, &constraint);
                    return Err(self.refused_attribute_value(class_name, attr, &reported, value));
                } else {
                    self.claim_last_check(self.subset_clause(&constraint), storage_key);
                }
            }
            let Some(pred) = where_constraint else {
                continue;
            };
            let Some(value) = attrs.get(storage_key) else {
                continue;
            };
            if value.is_nil() {
                continue;
            }
            // An attribute left unset holds its (undefined) type object, which
            // Rakudo never runs the `where` predicate against: `has $.x where
            // Positional|Associative` (or `has Int $.y where * > 5`) constructs
            // fine with no value given (JSON::Marshal's type-constraint tests).
            // A typed attribute's synthesized default is that type object too.
            if matches!(value.view(), ValueView::Package(_)) {
                continue;
            }
            if self.clause_accepted(super::ctor_checks::clause_address(pred), storage_key, value) {
                continue;
            }
            let scope = self.module.attribute_decl_scope(attr, class_name);
            // On an `@` or `%` attribute the `where` refines the element type,
            // as the declared type does: rakudo checks each element (each
            // value of a hash), never the collection (#21857).
            if matches!(*sigil, '@' | '%') {
                let elements: Vec<Value> = match value.view() {
                    ValueView::Array(items, _) => items.iter().cloned().collect(),
                    ValueView::Hash(map) => map.values().cloned().collect(),
                    _ => vec![value.clone()],
                };
                for element in elements {
                    if !self.check_attribute_where_constraint(pred, &element, scope)? {
                        let err = self.type_check_assignment_failure(
                            &format!("{}!{}", sigil, attr_name),
                            "<anon>",
                            &element,
                        );
                        return Err(self.with_attribute_complaint(class_name, attr_name, err));
                    }
                }
                continue;
            }
            if !self.check_attribute_where_constraint(pred, value, scope)? {
                // Rakudo throws a typed X::TypeCheck::Assignment, naming the
                // anonymous `where` refinement as the expected type.
                return Err(self.refused_attribute_value(class_name, attr, "<anon>", value));
            }
            self.claim_last_check(super::ctor_checks::clause_address(pred), storage_key);
        }
        Ok(())
    }

    /// The error of building the scalar attribute `attr` with a `value` that
    /// is not `expected`: of a binding for one that is `is built(:bind)`.
    // Cost: O(m * a), m = MRO classes, a = attributes per class.
    fn refused_attribute_value(
        &mut self,
        class: &str,
        attr: &ClassAttributeDef,
        expected: &str,
        value: &Value,
    ) -> RuntimeError {
        if self.attribute_binds_in_mro(class, attr) {
            return self.type_check_binding_failure(expected, value);
        }
        let err = self.type_check_assignment_failure(
            &scalar_attr_display(attr.sigil, &attr.name),
            expected,
            value,
        );
        self.with_attribute_complaint(class, &attr.name, err)
    }

    /// Enforce type smiley constraints (`:U`, `:D`) on attribute values during `.new`.
    ///
    /// `provided` — the attribute names explicitly passed to the constructor,
    /// when the call site knows them (pre-BUILD assembly). An `is required`
    /// `:D` attribute that WAS provided with an undefined value throws
    /// X::TypeCheck::Assignment; one that is merely still unset is left to the
    /// required check (X::Attribute::Required). Pass `None` post-BUILD or when
    /// the arg list is unavailable — then required attrs are skipped entirely
    /// (the old behavior).
    /// The attribute's declared type with its smiley reattached (`Int:D`), the
    /// form rakudo names in a type-check message. `Any` when the attribute is
    /// untyped; the bare type when the smiley is `_` (no constraint).
    pub(crate) fn attribute_constraint_with_smiley(
        &self,
        class_name: &str,
        attr_name: &str,
        smiley: &str,
    ) -> String {
        let base = self
            .types.registry()
            .classes
            .get(class_name)
            .and_then(|cd| cd.attribute_types.get(attr_name))
            .cloned()
            .unwrap_or_else(|| "Any".to_string());
        Self::join_constraint_smiley(&base, smiley)
    }

    /// Same, for a caller that already resolved the constraint (possibly from a
    /// parent class): look the smiley up by attribute name and reattach it.
    pub(crate) fn attribute_reported_constraint(
        &mut self,
        class_name: &str,
        attr_name: &str,
        constraint: &str,
    ) -> String {
        let smiley = self
            .types.class_mro(class_name)
            .iter()
            .find_map(|c| {
                self.types.registry()
                    .classes
                    .get(c.as_str())
                    .and_then(|cd| cd.attribute_smileys.get(attr_name))
                    .cloned()
            })
            .unwrap_or_else(|| "_".to_string());
        Self::join_constraint_smiley(constraint, &smiley)
    }

    pub(crate) fn join_constraint_smiley(base: &str, smiley: &str) -> String {
        // An object-hash constraint (`Str{Int}`): the smiley belongs to the
        // value type, ahead of the key part.
        if let (value_type, Some(key_type)) =
            crate::runtime::types::split_object_hash_constraint(base)
        {
            return format!(
                "{}{{{}}}",
                Self::join_constraint_smiley(value_type, smiley),
                key_type
            );
        }
        let base = base
            .trim_end_matches(":D")
            .trim_end_matches(":U")
            .trim_end_matches(":_");
        match smiley {
            "D" | "U" => format!("{}:{}", base, smiley),
            _ => base.to_string(),
        }
    }



    pub(crate) fn enforce_attribute_smiley_constraints(
        &mut self,
        class_name: &str,
        attrs: &AttrMap,
        provided: Option<crate::runtime::ProvidedNamed<'_>>,
    ) -> Result<(), RuntimeError> {
        // A registered class answers from its memoized plan; an unregistered
        // one (whose plan is not memoized) is collected on the spot.
        let (rules, class_attrs, attr_type_constraints) =
            if self.types.registry().classes.contains_key(class_name) {
                let plan = self.native_ctor_plan(crate::symbol::Symbol::intern(class_name));
                let rules = self.types.plan_smiley_rules(class_name, &plan);
                (rules, plan.class_attrs.clone(), plan.type_constraints.clone())
            } else {
                let rules = std::sync::Arc::new(self.types.collect_smiley_rules(class_name));
                if rules.smileys.is_empty() {
                    return Ok(());
                }
                (
                    rules,
                    std::sync::Arc::new(self.types.collect_class_attributes(class_name)),
                    std::sync::Arc::new(self.collect_attribute_type_constraints(class_name)),
                )
            };
        if rules.smileys.is_empty() {
            return Ok(());
        }
        let smileys = &rules.smileys;
        let class_attrs = &class_attrs;
        let attr_type_constraints = &attr_type_constraints;

        for (attr_name, smiley, is_required) in smileys {
            // For an @/% attribute the declared type and its definedness smiley
            // constrain each element/value, not the collection itself. An empty
            // collection is therefore valid for either :D or :U, while a
            // populated collection must check the smiley on every stored item.
            if let Some(attr) = class_attrs.iter().find(|attr| attr.name == *attr_name)
                && matches!(attr.sigil, '@' | '%')
            {
                let storage_key = super::attribute_storage_key(class_attrs, attr_name, attr.sigil);
                if let Some(value) = attrs.get(storage_key) {
                    let base = super::attribute_type_constraint(
                        class_attrs,
                        attr,
                        attr_type_constraints,
                    )
                    .unwrap_or_else(|| "Any".to_string());
                    // Elements are checked against the value type alone; an
                    // object hash's key part (`Str{Int}`) is not theirs.
                    let (value_type, _) =
                        crate::runtime::types::split_object_hash_constraint(&base);
                    let constraint = Self::join_constraint_smiley(value_type, smiley);
                    let display = format!("{}!{}", attr.sigil, attr_name);
                    let mut elements = Vec::new();
                    match value.view() {
                        ValueView::Array(items, kind) => {
                            fn collect_shaped_elements(
                                items: &crate::value::ArrayData,
                                out: &mut Vec<Value>,
                            ) {
                                for item in items.iter() {
                                    match item.view() {
                                        ValueView::Array(nested, _) => {
                                            collect_shaped_elements(&nested, out)
                                        }
                                        _ => out.push(item.clone()),
                                    }
                                }
                            }
                            if matches!(kind, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped) {
                                collect_shaped_elements(&items, &mut elements);
                            } else {
                                elements.extend(items.iter().cloned());
                            }
                        }
                        ValueView::Hash(map) => elements.extend(map.values().cloned()),
                        _ => {}
                    }
                    for element in elements {
                        if !self.declared_type_accepts(&constraint, &element)? {
                            return Err(self.type_check_element_failure(
                                &display,
                                &constraint,
                                &element,
                            ));
                        }
                    }
                }
                continue;
            }
            // For required attributes the missing-value case is left to the
            // required check (it produces the better error) — but a required
            // attribute that WAS supplied with a value violating its smiley
            // fails the assignment typecheck, like rakudo (JSON::Unmarshal
            // 040 supplies an undefined value to a required `:D` attribute).
            if *is_required {
                if provided.is_some_and(|p| p.contains(attr_name))
                    && let Some(value) = attrs.get(attr_name)
                    && ((smiley == "D" && !super::types::value_is_defined(value))
                        || (smiley == "U" && super::types::value_is_defined(value)))
                {
                    let constraint =
                        self.attribute_constraint_with_smiley(class_name, attr_name, smiley);
                    let err = self.type_check_assignment_failure(
                        &format!("$!{}", attr_name),
                        &constraint,
                        value,
                    );
                    return Err(self.with_attribute_complaint(class_name, attr_name, err));
                }
                continue;
            }
            let Some(value) = attrs.get(attr_name) else {
                continue;
            };
            match smiley.as_str() {
                // `:U` wants a type object. A *defined* value reaching the slot
                // at construction -- a constructor argument or a default
                // computed then (`has Int:U $.n = f()`) -- is an assignment
                // failure; a default that can never fit is rejected when the
                // class is declared (`validate_static_attribute_default`).
                "U" if super::types::value_is_defined(value) => {
                    let constraint =
                        self.attribute_constraint_with_smiley(class_name, attr_name, smiley);
                    let err = self.type_check_assignment_failure(
                        &format!("$!{}", attr_name),
                        &constraint,
                        value,
                    );
                    return Err(self.with_attribute_complaint(class_name, attr_name, err));
                }
                // `:D` wants a defined value; a type object reaching the slot is
                // the ordinary assignment type-check failure.
                "D" if !super::types::value_is_defined(value) => {
                    let constraint =
                        self.attribute_constraint_with_smiley(class_name, attr_name, smiley);
                    let err = self.type_check_assignment_failure(
                        &format!("$!{}", attr_name),
                        &constraint,
                        value,
                    );
                    return Err(self.with_attribute_complaint(class_name, attr_name, err));
                }
                _ => {} // "_" or anything else: no constraint
            }
        }
        Ok(())
    }

    /// Construct a Proxy subclass instance: extracts FETCH/STORE from args and
    /// seeds the subclass attributes, returning a Proxy with shared mutable
    /// subclass attrs.
    ///
    /// `Proxy.new` builds the container directly: it binds only `FETCH` and
    /// `STORE`, so another named argument is refused, and no `BUILDALL` runs,
    /// so an attribute's default expression is not evaluated (#17459). Each
    /// attribute still holds what an ordinary unset one does — its type object,
    /// or its `is default` value (#14259).
    pub(crate) fn construct_proxy_subclass(
        &mut self,
        class_name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut fetcher = Value::NIL;
        let mut storer = Value::NIL;

        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "FETCH" => fetcher = value.deref_container(),
                    "STORE" => storer = value.deref_container(),
                    other => {
                        return Err(RuntimeError::new(format!(
                            "Unexpected named argument '{other}' passed"
                        )));
                    }
                }
            }
        }

        let class_sym = Symbol::intern(class_name);
        let attributes = self.proxy_subclass_seeds(class_sym)?;
        let subclass_attrs =
            crate::value::proxy_subclass_attrs(class_sym, attributes);
        Ok(Value::proxy_parts(
            fetcher,
            storer,
            Some((class_sym, subclass_attrs)),
            false,
        ))
    }

    /// The attributes a fresh object of the `Proxy` subclass `class_sym` holds.
    // Cost: O(a), a = attributes; the first call per class builds each seed.
    fn proxy_subclass_seeds(&mut self, class_sym: Symbol) -> Result<AttrMap, RuntimeError> {
        let class_name = class_sym.as_str();
        let plan = self.native_ctor_plan(class_sym);
        let class_attrs_info = self.class_attributes_shared(class_name);
        let attr_type_constraints = self.attribute_type_constraints_shared(class_name);
        if let Some(seeds) = plan.proxy_slots.get() {
            let mut seeds = seeds.clone();
            for attr in class_attrs_info.iter().filter(|attr| attr.sigil != '$') {
                let own =
                    self.seed_attr_value(class_name, &attr.name, attr.sigil, &attr_type_constraints);
                seeds.insert(attr.name.clone(), own);
            }
            return Ok(seeds);
        }
        let mut seeds = AttrMap::with_layout(plan.layout.clone());
        for attr in class_attrs_info.iter() {
            // `is default(...)` is recorded under the class that declares the
            // attribute (a parent Proxy subclass, for an inherited one).
            let declarer = attr
                .declaring_package
                .map_or_else(|| class_name.to_string(), |p| p.resolve());
            let seeded = match self
                .types.class_attribute_default(&declarer, &attr.name)
                .or_else(|| self.types.class_attribute_default(class_name, &attr.name))
            {
                Some(is_default) if attr.sigil == '$' => is_default,
                _ => self.seed_attr_value(class_name, &attr.name, attr.sigil, &attr_type_constraints),
            };
            seeds.insert(attr.name.clone(), seeded);
        }
        self.enforce_attribute_where_constraints(class_name, &class_attrs_info, &seeds)?;
        // A `where` clause is the program's code: it runs for every object.
        let clauses = plan.has_subset_attr
            || class_attrs_info.iter().any(|attr| attr.where_constraint.is_some());
        if !clauses {
            let _ = plan.proxy_slots.set(seeds.clone());
        }
        Ok(seeds)
    }

    /// Create a Collation instance with the given level settings.
    pub(crate) fn make_collation_instance(
        primary: i64,
        secondary: i64,
        tertiary: i64,
        quaternary: i64,
    ) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("primary".to_string(), Value::int(primary));
        attrs.insert("secondary".to_string(), Value::int(secondary));
        attrs.insert("tertiary".to_string(), Value::int(tertiary));
        attrs.insert("quaternary".to_string(), Value::int(quaternary));
        Value::make_instance(crate::sym!("Collation"), attrs)
    }



    /// Construct an instance for a class that does Baggy/Setty.
    /// Positional args are counted like a Bag (or treated as Set elements),
    /// and the result is stored as an Instance with internal storage.
    pub(crate) fn construct_baggy_instance(
        &mut self,
        class_name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // A concrete QuantHash base in the MRO decides both the element
        // semantics and the mutability of the backing store: `class C is
        // BagHash` must be backed by a MUTABLE bag so `%c<a> = 5` works, while
        // `class C is Bag` keeps the immutable one and still raises. Only a
        // class that composes the bare `Baggy`/`Setty` role (no concrete base)
        // falls back to the immutable default.
        if let Some(base) = self.quanthash_base_kind(class_name) {
            let storage = self.quanthash_base_storage(base, args.to_vec())?;
            return Ok(self.box_payload(Symbol::intern(class_name), "__baggy_data__", storage));
        }
        let is_setty = self.types.class_is_setty(class_name);

        if is_setty {
            // Set-like construction: delegate to Set.new
            // TODO: properly track the subclass type on the resulting value
            self.dispatch_new(Value::package(crate::sym!("Set")), args.to_vec())
        } else {
            // Bag-like construction: delegate to dispatch_to_bag_with_what for
            // proper handling (pairs, hashes, etc.), then wrap as an Instance
            // so that isa-ok checks for the subclass still work.
            let items_array = Value::array(args.to_vec());
            let bag_value = self.dispatch_to_bag_with_what(items_array, "Bag")?;

            // Store the real Bag as __baggy_data__ on an Instance of the subclass
            let mut attrs = HashMap::new();
            attrs.insert("__baggy_data__".to_string(), bag_value);
            Ok(Value::make_instance(Symbol::intern(class_name), attrs))
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The scope an attribute declaration was written in: its compunit (the
    /// captured unit of a role-composed declaration, else the unit that
    /// declared its owning package) and that owning package, falling back to
    /// `fallback_class` for a declaration that does not record its package.
    // Cost: O(1) hash lookups.
    pub(crate) fn attribute_decl_scope(
        &self,
        attr: &ClassAttributeDef,
        fallback_class: &str,
    ) -> AttrWhereScope {
        let package = attr
            .declaring_package
            .unwrap_or_else(|| Symbol::intern(fallback_class));
        let unit = attr
            .captured_unit
            .or_else(|| {
                self.world.class_declaring_units.read()
                    .get(package.as_str())
                    .copied()
            })
            .or_else(|| {
                self.world.class_declaring_units.read()
                    .get(fallback_class)
                    .copied()
            });
        AttrWhereScope { unit, package }
    }
}

impl crate::runtime::type_state::TypeState {
    /// [`Self::collect_smiley_rules`] for the registered class `class_name`,
    /// memoized on its `plan`.
    // Cost: O(1) once memoized.
    pub(crate) fn plan_smiley_rules(
        &mut self,
        class_name: &str,
        plan: &crate::runtime::NativeCtorPlan,
    ) -> std::sync::Arc<crate::runtime::SmileyRules> {
        match plan.smiley_rules.get() {
            Some(rules) => rules.clone(),
            None => {
                let rules = std::sync::Arc::new(self.collect_smiley_rules(class_name));
                let _ = plan.smiley_rules.set(rules.clone());
                rules
            }
        }
    }

    /// The smileys and `is required` names of `class_name`'s MRO: the most
    /// derived declaration of a name wins. Pure class shape, memoized on the
    /// class's `NativeCtorPlan`.
    // Cost: O(m * a), m = MRO length, a = attributes per class.
    fn collect_smiley_rules(&mut self, class_name: &str) -> crate::runtime::SmileyRules {
        let mut rules = crate::runtime::SmileyRules::default();
        let mut required = std::collections::HashSet::new();
        // A name a more derived class declares is that class's attribute, with
        // a smiley or without (#26014).
        let mut declared = std::collections::HashSet::new();
        let mro = self.class_mro(class_name);
        let registry = self.registry();
        for mro_class in mro.iter().map(|s| s.as_str()) {
            if let Some(class_def) = registry.classes.get(mro_class) {
                for (attr_name, smiley) in &class_def.attribute_smileys {
                    if !declared.contains(attr_name) {
                        rules.smileys.push((attr_name.clone(), smiley.clone(), false));
                    }
                }
                for attr in &class_def.attributes {
                    if declared.insert(attr.name.clone()) && attr.is_required.is_some() {
                        required.insert(attr.name.clone());
                    }
                }
            }
        }
        for (name, _, is_required) in &mut rules.smileys {
            *is_required = required.contains(name);
        }
        rules
    }

    /// Check if a class composes the Baggy or Setty role (directly or transitively).
    pub(crate) fn class_does_baggy_or_setty(&self, class_name: &str) -> bool {
        // Direct builtin Setty/Baggy types
        const SETTY_BAGGY_TYPES: &[&str] = &[
            "Set",
            "SetHash",
            "Bag",
            "BagHash",
            "Mix",
            "MixHash",
            "Baggy",
            "Setty",
            "QuantHash",
        ];
        // Check the class definition's parents and MRO for Baggy/Setty
        if let Some(class_def) = self.registry().classes.get(class_name) {
            if class_def
                .parents
                .iter()
                .any(|p| SETTY_BAGGY_TYPES.contains(&p.as_str()))
            {
                return true;
            }
            if class_def
                .mro
                .iter()
                .any(|p| SETTY_BAGGY_TYPES.contains(&p.as_str()))
            {
                return true;
            }
        }
        // Also check composed roles
        if let Some(roles) = self.registry().class_composed_roles.get(class_name)
            && roles
                .iter()
                .any(|r| SETTY_BAGGY_TYPES.contains(&r.as_str()))
        {
            return true;
        }
        false
    }

    /// Determine whether a class inherits from a Set-like type (vs Bag-like).
    pub(crate) fn class_is_setty(&self, class_name: &str) -> bool {
        const SETTY_TYPES: &[&str] = &["Set", "SetHash"];
        if let Some(class_def) = self.registry().classes.get(class_name) {
            if class_def
                .parents
                .iter()
                .any(|p| SETTY_TYPES.contains(&p.as_str()))
            {
                return true;
            }
            if class_def
                .mro
                .iter()
                .any(|p| SETTY_TYPES.contains(&p.as_str()))
            {
                return true;
            }
        }
        if let Some(roles) = self.registry().class_composed_roles.get(class_name)
            && roles
                .iter()
                .any(|r| r == "Setty" || r == "Set" || r == "SetHash")
        {
            return true;
        }
        false
    }
}

/// The name an error gives the attribute `name` of a `$` or `&` declaration:
/// `$!name`, `&!name`.
// Cost: O(n), n = length of the name.
pub(super) fn scalar_attr_display(sigil: char, name: &str) -> String {
    let sigil = if sigil == '&' { '&' } else { '$' };
    format!("{sigil}!{name}")
}
