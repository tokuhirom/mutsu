//! `Routine`'s `is_dispatcher`, `dispatcher`, `multi` and `package` (ADR-11276
//! §9.121), for a `Sub` and for a `&name` handle on a routine the registry
//! holds (`ValueView::Routine`). The rows are in
//! `builtins/method_table/instances/routine.rs`; each calls one method here.

use super::*;

impl Interpreter {
    /// Whether the routine `name` of `package` is a multi: it has a proto or
    /// multi candidates.
    // Cost: O(c), c = the multi candidates it looks up.
    fn routine_name_is_multi(&mut self, package: &str, name: &str) -> bool {
        let qualified = crate::qualified::qualified_text(package, name)
            .as_str()
            .to_string();
        self.resolve_proto_function(&qualified).is_some()
            || self.resolve_proto_function_with_alias(name).is_some()
            || self.has_multi_candidates(name)
    }

    /// `Routine.is_dispatcher`. A `Routine` handle names a whole multi, so it
    /// *is* the dispatcher. A `multi sub`'s dispatcher is the `Sub` carrying
    /// its captured candidates; each `.candidates` entry carries none, and an
    /// ordinary routine answers `False`.
    // Cost: O(c), c = multi candidates, for a handle; O(1) for a `Sub`.
    pub(crate) fn routine_is_dispatcher(&mut self, target: &Value) -> Option<Value> {
        match target.view() {
            // Of the rules, a `proto token` is one.
            ValueView::Routine {
                name,
                package,
                is_regex: true,
                ..
            } => Some(Value::truth(
                self.types
                    .routines()
                    .proto_tokens
                    .contains(crate::qualified::qualified(package, name).as_str()),
            )),
            // All but a few built-in routines are protos in Rakudo.
            ValueView::Routine { name, package, .. } => Some(Value::truth(
                self.routine_name_is_multi(package.as_str(), name.as_str())
                    || is_core_operator_handle(name.as_str())
                    || (is_core_routine_handle(name.as_str())
                        && !super::methods_code_render::CORE_ONLY_SUBS.contains(&name.as_str())),
            )),
            ValueView::Sub(data) => Some(Value::truth(
                Self::sub_multi_method_dispatcher_name(&data).is_some()
                    || data.env.contains_key("__mutsu_multi_dispatch_candidates")
                    || data.routine_cell.is_proto_stand_in(),
            )),
            _ => None,
        }
    }


    /// `Routine.derive_dispatcher` (`$proto.clone.derive_dispatcher`,
    /// CompUnit::Util's `push-lexical-multi`): a dispatcher of its own that
    /// starts from this one's candidates. A built-in routine's derived
    /// dispatcher has no user candidates and falls back to the routine for a
    /// call none of the added ones accepts. `None` for a routine that is no
    /// dispatcher.
    // Cost: O(e), e = the dispatcher's captured env (one code object built).
    pub(crate) fn routine_derive_dispatcher(
        &mut self,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let source = match target.view() {
            ValueView::Routine { name, package, .. } => {
                let (name, package) = (name.resolve(), package.resolve());
                if self.routine_name_is_multi(&package, &name) {
                    let qualified = crate::qualified::qualified_text(&package, &name);
                    self.resolve_code_var(qualified.as_str())
                } else if is_core_routine_handle(&name) {
                    let dispatcher = self.sub_value_from_multi_candidates(&name, Vec::new());
                    return Some(Ok(Self::with_builtin_operator_fallback(dispatcher)));
                } else {
                    return None;
                }
            }
            _ => target.clone(),
        };
        let ValueView::Sub(data) = source.view() else {
            return None;
        };
        data.env.get_sym(crate::symbol::wk::multi_dispatch_candidates())?;
        let mut fresh: crate::value::SubData = (**data).clone();
        fresh.id = crate::value::next_instance_id();
        fresh.is_rebuilt = false;
        fresh.routine_cell = fresh.routine_cell.forked();
        Some(Ok(Value::sub_value(crate::gc::Gc::new(fresh))))
    }

    /// `Routine.onlystar`: whether the routine is a `proto` whose body is the
    /// onlystar `{*}`. A `&name` handle names a user proto when the registry
    /// holds one (its body decides) and a built-in routine otherwise, which
    /// Rakudo declares as a proto of its candidates (True). A `Sub` is one only
    /// when it is the dispatcher of a multi and its body is `{*}`.
    // Cost: O(c), c = multi candidates (the proto lookup).
    pub(crate) fn routine_onlystar(&mut self, target: &Value) -> Option<Value> {
        match target.view() {
            ValueView::Routine { is_regex: true, .. } => Some(Value::FALSE),
            ValueView::Routine { name, package, .. } => {
                let (name, package) = (name.resolve(), package.resolve());
                let qualified = crate::qualified::qualified_text(&package, &name)
                    .as_str()
                    .to_string();
                let proto = self
                    .resolve_proto_function(&qualified)
                    .or_else(|| self.resolve_proto_function_with_alias(&name).map(|(_, def)| def));
                Some(Value::truth(proto.is_none_or(|def| {
                    super::dispatch_proto_rewrite::is_only_star_block(&def.body)
                })))
            }
            ValueView::Sub(data) => {
                let dispatcher = self
                    .routine_is_dispatcher(target)
                    .is_some_and(|v| v.truthy());
                // The proto's own body is `{*}` (the onlystar term, or the bare
                // `*` the registry's copy keeps), or empty.
                // A dispatcher built around its family's proto answers that
                // proto's body: one doing more than dispatch is run by the call
                // (`multi_dispatch_proto`), an only-star one is kept for
                // introspection (`multi_dispatch_declared_proto`).
                if data
                    .env
                    .get_sym(crate::symbol::wk::multi_dispatch_proto())
                    .is_some()
                {
                    return Some(Value::FALSE);
                }
                let only_star = data.body.is_empty()
                    || super::dispatch_proto_rewrite::is_only_star_block(&data.body)
                    || matches!(data.body.as_slice(),
                        [crate::ast::Stmt::Expr(e)] if e.is_onlystar_dispatch());
                Some(Value::truth(dispatcher && only_star))
            }
            ValueView::Instance { class_name, attributes, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod") =>
            {
                let attributes = attributes.as_map();
                let holds = |key| attributes.get(key).is_some_and(Value::truthy);
                if holds(super::methods_code_render::BUILT_IN_METHOD) {
                    return Some(Value::TRUE);
                }
                let text = |key| attributes.get(key).map(Value::to_string_value);
                let proto = text("__mutsu_lookup_class")
                    .zip(text("__mutsu_lookup_method"))
                    .and_then(|(owner, name)| self.types.registry().method_entry_proto(&owner, &name));
                Some(Value::truth(
                    holds("is_dispatcher")
                        && proto.is_none_or(|proto| {
                            super::dispatch_proto_rewrite::is_only_star_block(&proto.body)
                        }),
                ))
            }
            _ => None,
        }
    }

    /// `Routine.multi`: whether the routine is one candidate of a multi. A
    /// `Routine` handle names the dispatcher, which is not.
    // Cost: O(1).
    pub(crate) fn routine_multi(&mut self, target: &Value) -> Option<Value> {
        match target.view() {
            // A routine that is no candidate answers `0`, as in Rakudo.
            ValueView::Sub(data) if data.env.get("__mutsu_is_multi_candidate").is_some() => {
                Some(Value::TRUE)
            }
            ValueView::Routine { .. } | ValueView::Sub(_) => Some(Value::int(0)),
            _ => None,
        }
    }

    /// `Routine.dispatcher`: the proto that dispatches a multi candidate. Raku
    /// generates one even when the source declares no `proto`, and
    /// `.dispatcher` returns it in either case: re-exporting `.dispatcher`
    /// under the routine's name (the `NativeLibs` custom-`EXPORT` idiom, which
    /// hands its importers `'&trait_mod:<is>' => $candidate.dispatcher`) must
    /// not narrow the multi to the one candidate that was introspected.
    ///
    /// A routine that is part of no multi has no dispatcher; Rakudo answers an
    /// NQPMu there, which is falsy, so `Nil` is the observable match
    /// (`&plain.dispatcher` is `?? !!`-tested by callers, not named).
    ///
    /// TODO: asking a dispatcher for its own `.dispatcher` should be `Nil` too.
    /// mutsu cannot yet tell `&mm` from `&mm.candidates[0]` -- neither carries
    /// the `__mutsu_is_multi_candidate` fact [`Self::routine_multi`] reads -- so
    /// it answers a handle to itself.
    // Cost: O(m + s + n), m = owner MRO length, s = family signature metadata,
    // n = qualified routine name bytes. Rakudo: O(1) -- see #14279.
    pub(crate) fn routine_dispatcher(&mut self, target: &Value) -> Option<Value> {
        match target.view() {
            ValueView::Routine { name, package, .. } => {
                if self.routine_name_is_multi(package.as_str(), name.as_str()) {
                    Some(Value::routine_parts(package, name, false))
                } else {
                    Some(target.clone())
                }
            }
            ValueView::Sub(data) => {
                if let Some((owner, name)) = data.routine_cell.method_family() {
                    return Some(self.classhow_lookup(&Value::package(owner), name.as_str())
                        .unwrap_or(Value::NIL));
                }
                let name = data.name.resolve();
                let qualified = crate::qualified::qualified_text(data.package.resolve(), &name)
                    .as_str()
                    .to_string();
                if self.has_multi_candidates(&name) {
                    // The dispatcher captures the candidates visible now, the
                    // way `&name` of a multi does (`sub_value_from_multi_candidates`).
                    // A by-name handle dangled once the candidates' scope ended:
                    // a `multi` declared inside `sub EXPORT` is lexical to it,
                    // so `'&trait_mod:<is>' => $t.dispatcher` reached the
                    // importer with no candidates at all (#11530).
                    let candidates = self.resolve_all_multi_candidates(&name);
                    let dispatcher = self.sub_value_from_multi_candidates(&name, candidates);
                    Some(self.dispatcher_containing(dispatcher, target))
                } else if self.resolve_proto_function(&qualified).is_some()
                    || self.resolve_proto_function_with_alias(&name).is_some()
                {
                    Some(Value::routine_parts(data.package, data.name, false))
                } else {
                    Some(Value::NIL)
                }
            }
            // A candidate of a multi method: its class's dispatcher.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::sym_in!(class_name, "Method" | "Submethod") => {
                let map = attributes.as_map();
                if !map.get("multi").is_some_and(Value::truthy) {
                    return Some(Value::NIL);
                }
                let owner = Symbol::intern(&map.get("__mutsu_lookup_class")?.to_string_value());
                let name = map.get("__mutsu_lookup_method")?.to_string_value();
                Some(
                    self.classhow_lookup(&Value::package(owner), &name)
                        .unwrap_or(Value::NIL),
                )
            }
            _ => None,
        }
    }

    /// `Routine.package`: the package the routine was declared in. A `&Pkg::name`
    /// handle's package is the one its name spells. A `Method` object built by
    /// `.^methods` for a multi's dispatcher records no package (Rakudo reports
    /// a stub one). A `sub` of a role body belongs to the role, also in the
    /// scope one composition runs it in.
    // Cost: O(n), n = the length of the package's or the handle's name.
    pub(crate) fn routine_package(&self, target: &Value) -> Option<Value> {
        match target.view() {
            // The dispatcher made for a multi that declares no `proto` is
            // written nowhere.
            ValueView::Sub(data) if Self::is_generated_dispatcher(&data) => {
                Some(Value::package(crate::sym!("Mu")))
            }
            ValueView::Sub(data) => {
                // A `sub` written in a method registers under the package the
                // method runs in; its compiled body knows where it was written.
                let written_in = data
                    .compiled_code
                    .as_deref()
                    .or_else(|| data.compiled_routine.as_deref().map(|routine| &*routine.code))
                    .and_then(|code| code.package)
                    .filter(|_| crate::qualified::is_global_package(data.package));
                let package = written_in.unwrap_or(data.package);
                Some(Value::package(
                    crate::runtime::registration_role_composition_scope::role_of_composition_scope(package)
                        .unwrap_or(package),
                ))
            }
            // A rule that a role gave to a grammar belongs to the role.
            ValueView::Routine {
                package,
                name,
                is_regex: true,
                ..
            } => Some(Value::package(
                self.types
                    .regex_routine_defs(package, name)
                    .and_then(|defs| {
                        defs.first()
                            .map(|def| crate::runtime::lexical_tokens::rule_declaring_package(def))
                    })
                    .unwrap_or(package),
            )),
            ValueView::Routine { package, name, .. } => Some(Value::package(
                crate::qualified::package_parent(name)
                    .filter(|_| crate::qualified::is_qualified(name))
                    .or_else(|| self.composing_role_of(package, name))
                    .unwrap_or(package),
            )),
            ValueView::Instance { .. } => Some(Value::NIL),
            _ => None,
        }
    }
}

impl Interpreter {
    /// Whether `data` dispatches the candidates of a `multi sub` for which the
    /// program declares no `proto`.
    // Cost: O(1), hashed probes.
    fn is_generated_dispatcher(data: &crate::value::SubData) -> bool {
        use crate::symbol::wk;
        let holds = |key| data.env.get_sym(key).is_some();
        holds(wk::multi_dispatch_candidates())
            && !holds(wk::multi_dispatch_proto())
            && !holds(wk::multi_dispatch_declared_proto())
    }

    /// The one role that every method `name` of the class `class` was written
    /// in, `None` when the class declares one itself.
    // Cost: O(c), c = candidates of the method.
    fn composing_role_of(&self, class: Symbol, name: Symbol) -> Option<Symbol> {
        let registry = self.types.registry();
        let mut roles = registry.user_methods(class, name)?.iter().map(|def| def.declaring_role());
        let role = roles.next()??;
        roles.all(|other| other == Some(role)).then(|| Symbol::intern(role))
    }
}

/// Whether `name` spells an operator (`infix:<+>`): of a built-in one, always
/// a proto in Rakudo.
// Cost: O(1).
fn is_core_operator_handle(name: &str) -> bool {
    ["infix:<", "prefix:<", "postfix:<", "circumfix:<", "postcircumfix:<"]
        .iter()
        .any(|category| name.starts_with(category))
}

/// Whether `name` (a `Routine` handle's) names a built-in routine.
// Cost: O(1).
fn is_core_routine_handle(name: &str) -> bool {
    crate::runtime::Interpreter::is_builtin_function(name) || crate::runtime::Interpreter::is_core_code_ref_function(name)
}
