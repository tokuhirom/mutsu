use super::methods_signature_errors::{
    make_method_not_found_error, make_private_permission_error, make_private_unqualified_error,
};
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

/// Byte offset of the first extended-name adverb in a method name (`:sym<…>`,
/// `:sym«…»`, `:sym[…]`, and the nameless `:<…>` spelling), or the name's length
/// when it has none.
///
/// A proto-regex candidate puts arbitrary text inside that adverb, `::`
/// included: `rule pseudo:sym<::element>` is real Raku (CSS::Grammar::CSS3
/// spells the CSS3 pseudo-element selector exactly that way), and so is the
/// action method `method pseudo:sym<::element>($/)` that matches it. Splitting
/// such a name on `::` invented a package qualifier `pseudo:sym<` and a method
/// `element>`, so the action never dispatched.
fn extended_name_adverb_start(method: &str) -> usize {
    let b = method.as_bytes();
    let mut i = 0;
    while i < b.len() {
        if b[i] != b':' || b.get(i + 1) == Some(&b':') {
            i += 1;
            continue;
        }
        let mut j = i + 1;
        while j < b.len() && (b[j].is_ascii_alphanumeric() || b[j] == b'_' || b[j] == b'-') {
            j += 1;
        }
        let opens_value = method[j..].starts_with(['<', '[']) || method[j..].starts_with('\u{ab}');
        if opens_value {
            return i;
        }
        i = j.max(i + 1);
    }
    method.len()
}

/// Split a method name into `(package qualifier, method)` at the LAST `::` that
/// is a package separator — one outside any extended-name adverb (see
/// [`extended_name_adverb_start`]).
pub(super) fn split_method_qualifier_last(method: &str) -> Option<(&str, &str)> {
    let cut = extended_name_adverb_start(method);
    // A name with no `:` at all has no qualifier: skip the symbol lookup
    // the split below needs (nearly every method call asks this).
    if !method.as_bytes()[..cut].contains(&b':') {
        return None;
    }
    let (head, _) =
        crate::qualified::split_qualified(crate::qualified::known_symbol(&method[..cut]))?;
    // The adverb (from `cut` on) stays on the method half.
    Some((head.as_str(), &method[head.as_str().len() + 2..]))
}

impl Interpreter {
    /// Rebless a native scalar produced by a qualified ancestor constructor.
    ///
    /// Builtin scalar constructors return a value-level `Rat`/`Int`/etc., not
    /// an `Instance`, but `self.Rat::new(...)` must still return an instance of
    /// the subclass that supplied `self`.  Store the native result in the same
    /// backing slot used by the coercion path for native-scalar subclasses.
    fn rebless_native_scalar_constructor_result(
        &mut self,
        receiver: &Value,
        qualifier: &str,
        built: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let class_name = match receiver.view() {
            ValueView::Package(name)
            | ValueView::Instance {
                class_name: name, ..
            } => name.resolve(),
            _ => return None,
        };
        // `self.Range::new(...)` from a user subclass of Range: the native
        // range is carried under the Range payload attribute, as the
        // subclass's own `.new` builds it.
        if qualifier == "Range"
            && class_name != "Range"
            && built.is_range()
            && self.types.class_mro(&class_name).iter().any(|c| *c == crate::sym!("Range"))
        {
            let mut attrs = HashMap::new();
            attrs.insert(
                crate::builtins::native_base::RANGE_PAYLOAD.to_string(),
                built.clone(),
            );
            return Some(Ok(Value::make_instance(Symbol::intern(&class_name), attrs)));
        }
        let backing = self.types.native_scalar_backing_parent(&class_name)?;
        if backing != qualifier {
            return None;
        }
        let instance = match self.dispatch_bless(receiver, Vec::new()) {
            Ok(instance) => instance,
            Err(error) => return Some(Err(error)),
        };
        if !matches!(instance.view(), ValueView::Instance { .. }) {
            return None;
        }
        crate::runtime::types::box_native_backing(&instance, built.clone());
        Some(Ok(instance))
    }

    /// `Sub.new(args)` where `Sub` is a class inheriting from a builtin
    /// temporal type (`Date`, `DateTime`) and none of its own `new`
    /// candidates accepted `args`: Raku keeps the inherited `Date.new`
    /// candidates in the multi, so build through the ancestor's native
    /// constructor and bless the result as `Sub`. `None` when `class_name`
    /// has no such ancestor or the ancestor rejects the arguments too.
    // Cost: O(d + c), d = MRO depth, c = cost of the ancestor constructor.
    pub(super) fn construct_via_temporal_ancestor(
        &mut self,
        class_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let mro = self.types.class_mro(class_name);
        let ancestor = mro
            .iter()
            .map(|c| c.as_str())
            .find(|c| matches!(*c, "Date" | "DateTime") && *c != class_name)?
            .to_string();
        let built = self
            .dispatch_new(Value::package(Symbol::intern(&ancestor)), args.to_vec())
            .ok()?;
        let ValueView::Instance { attributes, id, .. } = built.view() else {
            return None;
        };
        let target_sym = Symbol::intern(class_name);
        Some(Ok(Value::instance_parts(
            target_sym,
            crate::gc::Gc::new(crate::value::InstanceAttrs::new(
                target_sym,
                attributes.to_map(),
                id,
                true,
            )),
            id,
        )))
    }

    /// Handle private method calls on non-Instance, non-Package values.
    /// Returns Some(err) if handled, None to continue.
    /// `$proxy.VAR!m(...)` on a `Proxy` subclass instance: the class's
    /// private method, run with the Proxy as `self` (its attributes are the
    /// cell the Proxy carries, #14259). The access rules are an instance's:
    /// an unqualified call is allowed from the class itself (or code whose
    /// lexical `self` is one), a qualified one from a trusted caller.
    pub(crate) fn dispatch_private_method_on_proxy_subclass(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let private_rest = method.strip_prefix('!')?;
        let ValueView::Proxy {
            subclass: Some((class_sym, _)),
            ..
        } = target.view()
        else {
            return None;
        };
        let class_sym = *class_sym;
        let class_name = class_sym.as_str();
        let caller_class = self.private_calling_package();
        let (pm_name, resolved) =
            match crate::qualified::split_qualified(crate::qualified::known_symbol(private_rest))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                Some((owner_class, pm_name)) => {
                    let (canonical_owner, _) = self.resolve_and_check_private_owner_on(
                        caller_class.as_deref(),
                        owner_class,
                        Some(class_name),
                    );
                    let resolved = self.resolve_private_method_with_owner(
                        class_name,
                        &canonical_owner,
                        pm_name,
                        args,
                    )
                    .map(|found| {
                        found.map(|(owner, def)| (Symbol::intern(&owner), std::sync::Arc::new(def)))
                    });
                    (pm_name, resolved)
                }
                None => (
                    private_rest,
                    self.resolve_private_method_for_vm_sym(class_sym, Symbol::intern(method), args),
                ),
            };
        let (owner, method_def) = match resolved {
            Ok(resolved) => resolved?,
            Err(e) => return Some(Err(e)),
        };
        if !self.private_owner_trusts_caller(caller_class.as_deref(), owner.as_str())
            && !self.lexical_self_allows_private(owner.as_str())
        {
            return Some(Err(make_private_permission_error(
                pm_name,
                class_name,
                caller_class.as_deref().unwrap_or("GLOBAL"),
            )));
        }
        let on_var_object = target.is_proxy_var_object();
        let result = self
            .run_resolved_method_shared(
                class_name,
                (owner, Symbol::intern(pm_name)),
                &method_def,
                AttrMap::new(),
                args.to_vec(),
                Some(target.clone()),
            )
            .map(|(result, _)| result);
        // `$proxy.VAR!meth` runs with the Proxy container itself as `self`, and
        // a method that hands `self` back hands back that container, which a
        // later `my $x = ...` FETCHes (AttrX::Mooish's `AttrProxy.new`).
        // Only the `.VAR` call site itself yields the unfetched object.
        Some(match result {
            Ok(value) if on_var_object && value.is_proxy_var_object() => {
                Ok(proxy_container_of(value))
            }
            other => other,
        })
    }


    pub(super) fn dispatch_private_method_on_non_instance(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let private_rest = method.strip_prefix('!')?;
        if matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Package(_) | ValueView::Mixin(..)
        ) {
            return None;
        }
        // Owner-qualified: !Owner::method. Split at the LAST `::` so a nested owner
        // class name (`$x!Jar::Cookie::secret`) keeps its full qualifier.
        if let Some((owner_class, private_name)) =
            crate::qualified::split_qualified(crate::qualified::known_symbol(private_rest))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
        {
            let caller_class = self.private_calling_package();
            let (canonical_owner, caller_allowed) =
                self.resolve_and_check_private_owner(caller_class.as_deref(), owner_class);
            if !caller_allowed {
                return Some(Err(make_private_permission_error(
                    private_name,
                    &canonical_owner,
                    caller_class.as_deref().unwrap_or("GLOBAL"),
                )));
            }
            // Owner trusts the caller but the value is not an instance of it:
            // the private method genuinely does not exist on this invocant.
            return Some(Err(make_method_not_found_error(private_name, "Any", true)));
        }
        // A private method an `augment` composed onto a built-in type
        // (`augment class Str { also does R }`, whose `R` method calls
        // `self!priv`): found on the receiver's type like an instance's.
        // An enum's member is of the enum.
        let type_name = match target.view() {
            ValueView::Enum { enum_type, .. } => enum_type.resolve(),
            _ => crate::runtime::utils::value_type_name(target).to_string(),
        };
        if self.types.registry().classes.contains_key(type_name.as_str()) {
            match self.resolve_private_method_any_owner(&type_name, private_rest, args) {
                Ok(Some((owner, method_def))) => {
                    let caller_class = self.private_calling_package();
                    // A method of the role that brought the private method
                    // calls it as its own.
                    let from_own_role = method_def.role_origin.is_some()
                        && method_def.role_origin.as_deref() == caller_class.as_deref();
                    if !from_own_role
                        && !self.private_owner_trusts_caller(caller_class.as_deref(), &owner)
                        && !self.lexical_self_allows_private(&owner)
                    {
                        return Some(Err(make_private_permission_error(
                            private_rest,
                            &type_name,
                            caller_class.as_deref().unwrap_or("GLOBAL"),
                        )));
                    }
                    return Some(
                        self.run_resolved_method_compiled_or_treewalk(
                            &type_name,
                            &owner,
                            private_rest,
                            method_def,
                            AttrMap::new(),
                            args.to_vec(),
                            Some(target.clone()),
                        )
                        .map(|(result, _)| result),
                    );
                }
                Ok(None) => {}
                Err(e) => return Some(Err(e)),
            }
        }
        // An unqualified private call (`$o!meth`) on something other than `self`
        // must name the defining package; Raku reports X::Method::Private::Unqualified.
        Some(Err(make_private_unqualified_error(private_rest)))
    }

    /// `Mu`/`Any`/`Cool` are the implicit roots of every type's MRO but carry no
    /// user-defined methods of their own, so a qualified coercion call to one of
    /// them (`self.Mu::Str`, `self.Any::gist`) must reach the BUILT-IN default
    /// coercion, bypassing any user/role override on the receiver. Hash::Agnostic
    /// and friends rely on this: `multi method Str(::?ROLE:U:) { self.Mu::Str }`.
    ///
    /// Without this, the type-object path re-dispatches the receiver's own
    /// overriding `.Str`/`.gist` (via `dispatch_qualified_non_instance_method`,
    /// which loses the class name and re-enters unqualified dispatch) and recurses
    /// until the stack overflows; the instance path is wrongly rejected as
    /// "not inherited".
    ///
    /// The qualifier must actually sit in the receiver's MRO (so `self.Cool::Str`
    /// on a non-Cool class still errors, matching Rakudo), and only the base
    /// coercion/introspection methods that Mu/Any/Cool provide as defaults are
    /// intercepted — anything else falls through to normal dispatch.
    pub(super) fn dispatch_universal_base_coercion(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method.starts_with('!') || !args.is_empty() {
            return None;
        }
        let (qualifier, actual_method) = split_method_qualifier_last(method)?;
        if !matches!(qualifier, "Mu" | "Any" | "Cool") {
            return None;
        }
        let cn = match target.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => return None,
        };
        // `Mu` and `Any` are the implicit roots of every type, so a qualified
        // coercion to them is always valid — and `class_mro` does not always
        // materialize them (a role-only class `C does R` linearizes to `[C, R]`).
        // `Cool` is only reachable from Cool-derived types, so it must actually
        // appear in the MRO (matching Rakudo's "not inherited" rejection otherwise).
        if qualifier == "Cool" && !self.types.class_mro(&cn).iter().any(|c| *c == crate::sym!("Cool")) {
            return None;
        }
        if !matches!(
            target.view(),
            ValueView::Package(_) | ValueView::Instance { .. }
        ) {
            return None;
        }
        // `$o.Mu::gist` is `Mu`'s own method, whatever the receiver's class
        // overrides: the base candidate a deferral chain ends at (ADR-11276
        // §9.56, §9.150). `Any` and `Cool` declare none of these, so their
        // qualified call reaches `Mu`'s. `Mu.perl` and `Mu.Stringy` are rows
        // that ask the receiver's own `raku`/`Str` (§9.152, §9.222).
        crate::builtins::method_table::invoke_base(
            self,
            "Mu",
            actual_method,
            std::slice::from_ref(target),
        )
    }


    /// A qualified method call (`Class::method`) on an instance, a value
    /// with a role mixed in, or anything else, tried in that order. `None`
    /// when none of them takes it.
    pub(super) fn dispatch_qualified_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        self.dispatch_qualified_instance_method(target, method, args.to_vec())
            .or_else(|| self.dispatch_qualified_mixin_method(target, method, args.to_vec()))
            .or_else(|| self.dispatch_qualified_non_instance_method(target, method, args.to_vec()))
    }

    /// The type a failed qualified call names in its error. A qualifier that
    /// names no type (`C.WHO::<a>`) is `Mu` to rakudo's dispatcher (#23068).
    // Cost: O(1) lookups; runs only when the call fails.
    fn known_qualifier<'a>(&self, qualifier: &'a str) -> &'a str {
        if self.type_name_is_known(qualifier) || self.types.is_known_package(qualifier) {
            // A lexical class is registered under a mangled name.
            super::methods_signature_errors::declared_class_name(qualifier)
        } else {
            "Mu"
        }
    }

    /// Handle qualified method names: Class::method (e.g., $o.Parent::x).
    /// Returns Some(result) if handled, None to continue.
    pub(super) fn dispatch_qualified_instance_method(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (qualifier, actual_method) = split_method_qualifier_last(method)?;
        if method.starts_with('!') {
            return None;
        }
        let ValueView::Instance {
            class_name: inst_class,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };

        // A qualified call names its target class as WRITTEN in the source
        // (`self.Parent::me()`), but a lexical class registers under a
        // mangled storage name (ADR-0047 P1: `Foo\u{0}<decl-id>`) while `env`
        // binds the bare name written here to it. Remap through the current
        // lexical env before comparing against the instance's MRO, or a
        // qualified call to a lexical ancestor/role wrongly reports
        // "not inherited or done by" even though it plainly is.
        let written_qualifier = qualifier;
        let mut qualifier_owned = self.lexical_env_remap_name(qualifier);
        let remapped_written = qualifier_owned.clone();

        // Check that the qualifier class/role is in the instance's MRO or composed roles
        let inst_cn_str = inst_class.resolve();
        let inst_mro = self.types.class_mro(&inst_cn_str);
        let qualifier_found = |interp: &Self, q: &str| {
            inst_mro.iter().any(|c| c.as_str() == q)
                || interp.types.qualifier_in_composed_roles(inst_mro.iter().map(|c| c.as_str()), q)
        };
        // A short name the running package resolves (`self.Opt::m` in a
        // method of `unit module M`, the role `M::Opt`, #20509).
        if !qualifier_found(self, &qualifier_owned)
            && let Some(resolved) = self.resolve_type_in_current_package(&qualifier_owned)
            && qualifier_found(self, &resolved)
        {
            qualifier_owned = resolved;
        }
        let qualifier: &str = &qualifier_owned;
        let in_mro = inst_mro.iter().any(|c| c.as_str() == qualifier);
        let in_composed_roles = if !in_mro {
            self.types.qualifier_in_composed_roles(inst_mro.iter().map(|c| c.as_str()), qualifier)
        } else {
            false
        };
        if !in_mro && !in_composed_roles {
            let named = self.known_qualifier(qualifier);
            return Some(Err(RuntimeError::invalid_qualifier(
                actual_method,
                named,
                target.clone(),
                &inst_cn_str,
            )));
        }
        // A rule of a grammar the receiver inherits: its own subrules are
        // still the receiver's.
        if self.class_is_grammar(&inst_cn_str)
            && self
                .resolve_token_defs(crate::qualified::qualified_text(qualifier, actual_method).as_str())
                .is_some()
        {
            return self
                .call_grammar_rule_of(
                    target,
                    inst_class,
                    crate::symbol::Symbol::intern(qualifier),
                    crate::symbol::Symbol::intern(actual_method),
                    &args,
                )
                .transpose();
        }
        // `self.Mu::new(...)` on an object builds one of its class.
        if qualifier == "Mu" && actual_method == "new" {
            return self.mu_new_base(Value::package(inst_class), args);
        }
        // Relaxed-dispatch ambiguity: if the qualifier names a parametric role and the
        // nearest consumer (the class itself, or a role it composes) composes that base
        // role under two or more *distinct* concretizations, the qualified lookup is
        // ambiguous. Resolution happens against the consumer's immediate roles, so an
        // indirect second concretization (reached through another role) does not count.
        let ambiguity_base = self
            .types.method_class_stack_top()
            .filter(|o| {
                self.types.registry().classes.contains_key(o) || self.types.registry().roles.contains_key(o)
            })
            .unwrap_or_else(|| inst_cn_str.clone());
        if (in_composed_roles || self.types.registry().roles.contains_key(&ambiguity_base))
            && self.types.registry().roles.contains_key(qualifier)
            && self
                .types.role_concretizations_at_nearest(&ambiguity_base, qualifier)
                .len()
                > 1
        {
            return Some(Err(RuntimeError::new(format!(
                "Ambiguous concretization lookup for {}",
                crate::value::user_facing_type_name(qualifier)
            ))));
        }
        // Read: look up the attribute in the qualifier class's attribute definitions
        if args.is_empty() {
            let class_attrs = self.types.collect_class_attributes(qualifier);
            for attr in &class_attrs {
                if attr.is_public && attr.name == actual_method {
                    // A `.wrap` on the accessor's Method object wraps the
                    // qualified call too: share ordinary dispatch's chain
                    // lookup (#10344).
                    if let Some(owner) = self.attribute_accessor_owner(qualifier, actual_method)
                        && let Some(chain) =
                            self.types.get_method_wrap_chain(owner.as_str(), actual_method, 0)
                    {
                        return Some(self.dispatch_wrapped_attribute_accessor(
                            target.clone(),
                            &inst_cn_str,
                            args,
                            chain,
                            super::DeferralEntry::Accessor {
                                owner,
                                name: actual_method.to_string(),
                                want_container: false,
                            },
                        ));
                    }
                    let attrs = attributes.to_map();
                    let own = self.types.qualified_attr_key(&attrs, qualifier, actual_method);
                    return Some(Ok(attrs
                        .get(own.as_deref().unwrap_or(actual_method))
                        .cloned()
                        .unwrap_or(Value::NIL)));
                }
            }
        }
        // When the qualifier names a parametric role base that the receiver
        // consumed under exactly ONE concretization (`class C1 does R1[Int]`),
        // resolve the method from THAT concretization's role definition rather
        // than the by-name `roles` map. Two same-named roles (a parameterized
        // `R1[::T]` and an unparameterized `R1`) collide in `roles`, so the map
        // holds only the last-declared one and `resolve_method_with_owner` below
        // can pick the wrong (unparameterized) variant — leaving the type
        // parameter `T` unbound. Running the resolved method with the receiver
        // class as `receiver_class_name` binds the consumed `T` (`=Int`) from the
        // class's role-param bindings. The >1-concretization (ambiguous) case is
        // rejected above.
        if self.types.registry().roles.contains_key(qualifier) {
            // Pick the concretization of the qualifier role to dispatch to.
            // (1) Context-relative: when executing INSIDE a role method whose role
            //     FORWARDS the qualifier (`role R2[::T] does R1[::T]`), resolve
            //     relative to that role's forwarded parent with its current type
            //     binding — so `self.R1::of-type` called within `R2[Num]`'s method
            //     sees `R1[Num]`, not the receiver class's own `R1[Int]`.
            // (2) Otherwise: the receiver's single directly-declared concretization.
            let conc: Option<String> = {
                let mut ctx = None;
                if let Some(cur_role) = self.types.method_class_stack_top()
                    && cur_role != qualifier
                    && self.types.registry().roles.contains_key(&cur_role)
                    && let Some(parents) = self.types.registry().role_parents.get(&cur_role).cloned()
                    && let Some(parent_spec) = parents.iter().find(|p| {
                        p.split_once('[').map(|(b, _)| b).unwrap_or(p.as_str()) == qualifier
                    })
                    && let Some(bindings) = self
                        .types.registry()
                        .class_role_param_bindings
                        .get(&cur_role)
                        .cloned()
                {
                    let mut spec = parent_spec.clone();
                    for (param, val) in &bindings {
                        spec = spec.replace(
                            &format!("::{param}"),
                            &super::registration_class::type_value_name(val),
                        );
                    }
                    if spec.contains('[') && !crate::qualified::is_qualified_str(&spec) {
                        ctx = Some(spec);
                    }
                }
                ctx.or_else(|| {
                    // Resolve relative to the DEFINING class/role of the currently
                    // executing method (its `method_class_stack` owner) — an
                    // inherited method (`C1.of-type` running on a `C2` instance)
                    // must see `C1`'s `R1[Int]`, not the receiver `C2`'s roles. Fall
                    // back to the receiver instance class.
                    let res_base = self
                        .types.method_class_stack_top()
                        .filter(|o| {
                            self.types.registry().classes.contains_key(o)
                                || self.types.registry().roles.contains_key(o)
                        })
                        .unwrap_or_else(|| inst_cn_str.clone());
                    let concs = self.types.role_concretizations_at_nearest(&res_base, qualifier);
                    if concs.len() == 1 {
                        concs.into_iter().next()
                    } else {
                        None
                    }
                })
            };
            if let Some(conc) = conc
                && conc.contains('[')
                && let Ok(Some((role_def, tparams, tvals))) = self.resolve_role_candidate(&conc)
                && let Some(overloads) = role_def.methods.get(actual_method).cloned()
            {
                {
                    for def in overloads {
                        if !def.is_private
                            && match self.candidate_args_match(&def, &args) {
                                Ok(matched) => matched,
                                Err(e) => return Some(Err(e)),
                            }
                        {
                            let attrs_map = attributes.to_map();
                            let inst_cn = inst_cn_str;
                            // Bind THIS concretization's type parameters (`T`=`Int`)
                            // under the qualifier role name for the duration of the
                            // call. The method body reads `T` from the role-param
                            // bindings; the consuming class's own bindings
                            // (`class_role_param_bindings[C1]`) are keyed by bare
                            // param name and collide when several roles share the
                            // name `T`, so we must use the resolved per-concretization
                            // values instead. The run path prefers the owner's
                            // bindings (`else if` over the receiver's), so setting
                            // them under `qualifier` overrides the collided class
                            // bindings. Save/restore to avoid leaking.
                            let saved = self
                                .types.registry()
                                .class_role_param_bindings
                                .get(qualifier)
                                .cloned();
                            {
                                let bindings: rustc_hash::FxHashMap<String, Value> =
                                    tparams.iter().cloned().zip(tvals.iter().cloned()).collect();
                                self.types.registry_mut()
                                    .class_role_param_bindings
                                    .insert(qualifier.to_string(), bindings);
                            }
                            let run = self.run_resolved_method_compiled_or_treewalk(
                                &inst_cn,
                                qualifier,
                                actual_method,
                                def,
                                attrs_map,
                                args,
                                Some(target.clone()),
                            );
                            match saved {
                                Some(b) => {
                                    self.types.registry_mut()
                                        .class_role_param_bindings
                                        .insert(qualifier.to_string(), b);
                                }
                                None => {
                                    self.types.registry_mut()
                                        .class_role_param_bindings
                                        .remove(qualifier);
                                }
                            }
                            let (result, updated) = match run {
                                Ok(v) => v,
                                Err(e) => return Some(Err(e)),
                            };
                            attributes.commit_attrs(updated);
                            return Some(Ok(result));
                        }
                    }
                }
            }
        }
        // The wrapper of a dispatcher runs before a candidate is looked for.
        if in_mro
            && let Some(result) =
                self.run_qualified_dispatcher_wrap_chain(qualifier, actual_method, &args, target)
        {
            return Some(result);
        }
        // Try running the actual method on the qualifier class
        // A runtime `does` on an instance reblesses it into a synthesized
        // class, while a qualified call resolves against the role named in
        // the source.  The synthesized class owns the default bindings, so
        // seed the role lexicals for this direct qualified-resolution path as
        // well.  Keep the overlay scoped to resolution and execution.
        let saved_role_default_env = if self.types.registry().roles.contains_key(qualifier) {
            let defaults = match self.role_default_type_param_bindings(qualifier) {
                Ok(defaults) => defaults,
                Err(err) => return Some(Err(err)),
            };
            if defaults.is_empty() {
                None
            } else {
                let saved = self.env.clone();
                for (name, value) in defaults {
                    self.env.insert(name, value);
                }
                Some(saved)
            }
        } else {
            None
        };
        // `new` is a universal object method, so resolving it against a
        // builtin ancestor such as Rat would find Mu.new before the native
        // constructor fallback below.  That re-enters the receiver's own
        // overriding `new`; only a user-defined constructor on the qualifier
        // should take the ordinary qualified-method path.
        let qualifier_has_user_new = {
            let registry = self.types.registry();
            registry.declares_user_new(qualifier)
        };
        let resolved =
            if actual_method == "new" && qualifier != inst_cn_str && !qualifier_has_user_new {
                None
            } else {
                // With the invocant, so its `:D`/`:U` constraint takes part
                // in picking the candidate: `Foo.^lookup('h')($obj, 2)` over
                // `multi method h(Foo:U: $x)` / `multi method h(Foo:D: $x)`
                // is the `:D` one.
                match self.resolve_qualified_candidate(qualifier, actual_method, &args, target)
                {
                    Ok(resolved) => resolved,
                    Err(e) => {
                        // Drop the role-default overlay before propagating.
                        if let Some(saved) = saved_role_default_env {
                            self.env = saved;
                        }
                        return Some(Err(e));
                    }
                }
            };
        // ADR-0019 Phase E box E7 (second consumer family, qualified dispatch —
        // see `todo/deep/adr0019-e5-e7-entry-routing.md` "E7 step 2"):
        // shadow-check this ad-hoc `resolve_method_with_owner` MRO walk
        // against the E4 resolver's `resolve_sequence`, for the chain rooted
        // at the QUALIFIER class (not the receiver's own chain — a qualified
        // call resolves relative to `qualifier`, e.g. `self.Mu::Str`, so the
        // shadow chain must be too). `dispatch_qualified_instance_method` has
        // exactly one caller (`methods_call_dispatch.rs`), so this is gated
        // inline rather than threaded through a `site` parameter like
        // `run_instance_method_at` (E7 step 1) — no other call site exists to
        // tag differently. `record_dispatch_entry_intercept`/`_outcome` reuse
        // the generic E5/E6 dispatch-entry counters under a new entry key
        // ("qualifieddispatch"); the per-arm histogram (arm = the called
        // method name) is the traffic-shape breakdown, mirroring E7 step 1's
        // choice. A no-op unless `MUTSU_VM_STATS` is set: zero behavior
        // change.
        if crate::vm::vm_stats::enabled() {
            let method_sym = Symbol::intern(actual_method);
            let qualifier_chain = self.dispatch_mro(&Value::package(Symbol::intern(qualifier)));
            self.shadow_check_resolver_chain(
                "qualifieddispatch",
                qualifier,
                actual_method,
                method_sym,
                &args,
                None,
                &qualifier_chain,
                super::resolution_sequence::MethodVisibility::Public,
                resolved.as_ref(),
            );
            if resolved.is_some() {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "qualifieddispatch",
                    actual_method,
                );
            } else {
                crate::vm::vm_stats::record_dispatch_entry_outcome("qualifieddispatch", "notfound");
            }
        }
        if let Some((owner, mut method_def)) = resolved {
            self.types.bind_composing_class(inst_class, owner, &mut method_def);
            // A `.wrap` of the method wraps the owner-bound call too (a
            // Method object called as a value, `$obj.$m()`, #18049), with the
            // owner's candidate as the chain's winner, as ordinary dispatch
            // enters it (`class_dispatch.rs`).
            let wrapped = self.enter_method_wrap_chain(
                if in_mro { qualifier } else { &inst_cn_str },
                actual_method,
                owner,
                crate::runtime::MethodDefRef::Borrowed(&method_def),
                &args,
                target.clone(),
            );
            match wrapped {
                Ok(Some(outermost)) => {
                    if let Some(saved) = saved_role_default_env {
                        self.env = saved;
                    }
                    let mut call_args = vec![target.clone()];
                    call_args.extend(args);
                    self.dispatch.shift_arg_sources_for_wrap_invocant();
                    let result = self.call_sub_value(outermost, call_args);
                    self.dispatch.pop_method_samewith_context();
                    self.dispatch.method_dispatch_stack.pop();
                    return Some(result);
                }
                Ok(None) => {}
                Err(e) => {
                    if let Some(saved) = saved_role_default_env {
                        self.env = saved;
                    }
                    return Some(Err(e));
                }
            }
            if method_def.is_multi
                && let Some(result) =
                    self.run_proto_from_class(target, qualifier, actual_method, &args)
            {
                if let Some(saved) = saved_role_default_env {
                    self.env = saved;
                }
                return Some(result);
            }
            // A class qualifier named as written resolves the same way for
            // this receiver class until the registry changes: the VM's
            // qualified lane replays it (`vm_qualified_method_lane`).
            if saved_role_default_env.is_none() && qualifier == remapped_written {
                self.record_qualified_method(
                    inst_class,
                    method,
                    (written_qualifier, actual_method),
                    qualifier,
                    owner,
                    &method_def,
                );
            }
            let attrs_map = attributes.to_map();
            // Reuse the (owner, method_def) this box's own E7-step-2 shadow
            // check just verified against `resolve_sequence` above, instead
            // of re-deriving it a second time inside `run_instance_method`'s
            // own ad-hoc walk (ADR-0019 F6, mirroring the role-punned branch
            // above which already avoids the same double-resolve).
            let run = self.run_resolved_method_compiled_or_treewalk(
                qualifier,
                owner.as_str(),
                actual_method,
                method_def,
                attrs_map,
                args,
                Some(target.clone()),
            );
            if let Some(saved) = saved_role_default_env {
                self.env = saved;
            }
            let (result, updated) = match run {
                Ok(v) => v,
                Err(e) => return Some(Err(e)),
            };
            attributes.commit_attrs(updated);
            if result.is_proxy_value()
                && self.should_fetch_returned_proxy(qualifier, actual_method)
                && matches!(result.view(), ValueView::Proxy { .. })
            {
                return Some(self.proxy_fetch(&result, None, qualifier, &attributes.to_map(), 0));
            }
            return Some(Ok(result));
        }
        if let Some(saved) = saved_role_default_env {
            self.env = saved;
        }
        // Fallback: find a method with matching role_origin in the instance's class.
        // Hoist clone to a `let` so the guard drops before re-entry (&mut self).
        let overloads = self
            .types.registry()
            .user_method_overloads(&inst_cn_str, actual_method);
        if let Some(overloads) = overloads {
            for def in overloads {
                if def.role_origin.as_deref() == Some(qualifier)
                    && !def.is_private
                    && match self.candidate_args_match(&def, &args) {
                        Ok(matched) => matched,
                        Err(e) => return Some(Err(e)),
                    }
                {
                    let attrs_map = attributes.to_map();
                    let inst_cn = inst_cn_str;
                    let (result, updated) = match self.run_resolved_method_compiled_or_treewalk(
                        &inst_cn,
                        qualifier,
                        actual_method,
                        def,
                        attrs_map,
                        args,
                        Some(target.clone()),
                    ) {
                        Ok(v) => v,
                        Err(e) => return Some(Err(e)),
                    };
                    attributes.commit_attrs(updated);
                    return Some(Ok(result));
                }
            }
        }
        // Also check the role definition directly
        let role_lookup = self.types.registry().roles.get(qualifier).cloned().or_else(|| {
            self.types.registry()
                .roles
                .iter()
                .find(|(name, _)| {
                    name.starts_with(qualifier) && name[qualifier.len()..].starts_with('[')
                })
                .map(|(_, def)| def.clone())
        });
        if let Some(role_def) = role_lookup
            && let Some(overloads) = role_def.methods.get(actual_method)
        {
            for def in overloads {
                if !def.is_private
                    && match self.candidate_args_match(def, &args) {
                        Ok(matched) => matched,
                        Err(e) => return Some(Err(e)),
                    }
                {
                    let attrs_map = attributes.to_map();
                    let inst_cn = inst_cn_str;
                    let (result, updated) = match self.run_resolved_method_compiled_or_treewalk(
                        &inst_cn,
                        qualifier,
                        actual_method,
                        def.clone(),
                        attrs_map,
                        args,
                        Some(target.clone()),
                    ) {
                        Ok(v) => v,
                        Err(e) => return Some(Err(e)),
                    };
                    attributes.commit_attrs(updated);
                    return Some(Ok(result));
                }
            }
        }

        // A fully-qualified call naming a builtin metamodel ancestor
        // (`self.Metamodel::ClassHOW::add_method($type, $name, $meth)` in a
        // user HOW override — OO::Monitors' MonitorHOW): dispatch to the
        // native ClassHOW metamethod implementation. The MRO membership check
        // above guarantees the receiver really inherits from the metamodel
        // class, and an overriding user method does not recurse (the qualified
        // spelling names the parent implementation on purpose).
        if crate::runtime::accessors_state::is_metamodel_class_name(qualifier) && crate::runtime::methods_native_bypass::is_classhow_method(actual_method) {
            return Some(self.dispatch_classhow_method(actual_method, args));
        }

        // A qualified constructor call to a builtin ancestor with no user
        // `new` of its own, made on an EXISTING instance (`self.Date::new(...)`
        // from inside a Date subclass's own method, as opposed to mid-`new`
        // on the type object — see the identical case in
        // `dispatch_qualified_non_instance_method` for why unqualified
        // fallback is wrong here): build the ancestor via its own native
        // constructor logic, then bless the result as the RECEIVER's type.
        if actual_method == "new" && qualifier != inst_cn_str {
            // `Range`'s constructor is not a native `new` row: build it the
            // way a Range subclass's own `.new` does.
            if matches!(qualifier, "Date" | "DateTime") {
                let class = Value::package(Symbol::intern(&inst_cn_str));
                return Some(self.dispatch_native_new(class, args));
            }
            let built = if qualifier == "Range" {
                self.range_new_late(&args)
            } else {
                self.dispatch_new(Value::package(Symbol::intern(qualifier)), args.clone())
            };
            match built {
                Ok(built_val) => {
                    if let ValueView::Instance {
                        attributes: built_attrs,
                        id,
                        ..
                    } = built_val.view()
                    {
                        let target_sym = Symbol::intern(&inst_cn_str);
                        return Some(Ok(Value::instance_parts(
                            target_sym,
                            crate::gc::Gc::new(crate::value::InstanceAttrs::new(
                                target_sym,
                                built_attrs.to_map(),
                                id,
                                true,
                            )),
                            id,
                        )));
                    }
                    if let Some(result) =
                        self.rebless_native_scalar_constructor_result(target, qualifier, &built_val)
                    {
                        return Some(result);
                    }
                }
                Err(e) => return Some(Err(e)),
            }
        }

        // `self.Hash::BIND-KEY(...)` / `$o.Map::AT-KEY(...)` on a Hash/Map
        // subclass: the Associative state lives in `__mutsu_hash_storage`, so
        // run the base method on it rather than on a storage-less `Hash`.
        if Self::is_associative_base(qualifier)
            && let Some(res) =
                self.try_hash_storage_delegate_qualified(target, actual_method, &args)
        {
            return Some(res);
        }

        // Last resort: the qualifier is a NATIVE builtin ancestor (verified in the
        // MRO above) whose method is Rust-implemented rather than a user method —
        // e.g. `self.IO::Path::slurp` from a class that `is IO::Path`. Dispatch it
        // to the native handler for the qualifier so an overriding derived method
        // does not recurse. (`in_mro` guaranteed above, so this cannot reach a
        // native type outside the receiver's hierarchy.)
        if let Some(res) = self.try_qualified_native_ancestor_method(
            qualifier,
            actual_method,
            &attributes.to_map(),
            args.clone(),
        ) {
            return Some(res);
        }

        // `$obj.Mu::WHAT`, `$obj.Mu::HOW`, ...: a `Mu` row answers any
        // receiver as it is, so it runs on the receiver itself. Viewing it as
        // a plain `Mu` instance (the fallback below) would describe `Mu`
        // (ADR-22082 D4).
        if qualifier == "Mu"
            && let Some(result) = crate::builtins::method_table::invoke_owner(
                self,
                &["Mu"],
                actual_method,
                &args,
                || target.clone(),
            )
        {
            return Some(result);
        }

        // `self.Mu::bless(|%_)` from a class's own `bless` override, made on
        // an EXISTING instance (`Point.new.bless-via-new`): Mu's `bless`
        // creates an instance of the RECEIVER's class, bypassing the
        // override. Viewing the receiver as a plain `Mu` (the fallback below)
        // would build a `Mu` instead. The type-object form takes the native
        // constructor path in `dispatch_qualified_non_instance_method`.
        if qualifier == "Mu" && actual_method == "bless" {
            return Some(self.dispatch_bless_call(&Value::package(inst_class), args));
        }

        // So is a clone: `self.Mu::clone(|%_)` of a class's own `clone` copies
        // the receiver, with its class.
        if matches!(qualifier, "Mu" | "Any")
            && actual_method == "clone"
            && let Some(copy) = self.native_instance_clone_value(target, &args)
        {
            return Some(copy);
        }

        // A qualified call naming a builtin ancestor whose method is not a
        // user method (`$date.Date::succ` from a `class Workdate is Date`
        // whose own `succ` must not be re-entered): view the receiver as a
        // plain instance of the qualifier and run the ordinary builtin
        // dispatch on it. No user method of that name exists on `qualifier`
        // (the lookups above found none), so this cannot re-enter an override.
        if !self.types.registry().roles.contains_key(qualifier)
            && !self.has_user_method(qualifier, actual_method)
        {
            // `self.DateTime::later(...)` etc.: the temporal methods build their
            // result with `self.new`, so it stays the receiver's subclass.
            if matches!(qualifier, "Date" | "DateTime")
                && let Some(res) = self.dispatch_temporal_method(target, actual_method, &args)
            {
                return Some(res);
            }
            let as_qualifier = Value::make_instance(Symbol::intern(qualifier), attributes.to_map());
            return Some(self.call_past_qualifier(
                as_qualifier,
                (qualifier, actual_method),
                args,
                target,
                &inst_cn_str,
            ));
        }
        // Candidates it has, and none takes the call.
        if self.types.has_visible_user_method(qualifier, actual_method) {
            return Some(self.user_multi_no_match(qualifier, actual_method, args, target.clone(), None));
        }

        None
    }

    /// The end of a qualified call `target.Qualifier::method(...)` whose
    /// qualifier has no user method of that name: an ordinary dispatch on
    /// `receiver`, for the built-in one. When there is none either, the call is
    /// rakudo's `X::Method::InvalidQualifier`, and a method the class of
    /// `target` (`type_name`) declares under that name is not the one meant.
    // Cost: O(m), m = MRO length, plus the dispatch.
    fn call_past_qualifier(
        &mut self,
        receiver: Value,
        (qualifier, method): (&str, &str),
        args: Vec<Value>,
        target: &Value,
        type_name: &str,
    ) -> Result<Value, RuntimeError> {
        let invalid = |this: &Self| {
            RuntimeError::invalid_qualifier(method, this.known_qualifier(qualifier), target.clone(), type_name)
        };
        if self.types.has_visible_user_method(type_name, method)
            && !self.types.has_visible_user_method(qualifier, method)
            && !self.class_reaches_builtin_method(qualifier, method)
        {
            return Err(invalid(self));
        }
        self.call_method_with_values(receiver, method, args).map_err(|err| {
            match crate::runtime::methods_call_dispatch::is_method_not_found_for(&err, method) {
                true => invalid(self),
                false => err,
            }
        })
    }


    /// Handle qualified method names on a runtime-mixed-in value (a `Mixin`):
    /// e.g. after `self does Foo2`, calls like `self.Foo::foo`, `self.Foo1::foo`,
    /// `self.Foo2::foo` must still resolve through the inner instance's MRO/roles
    /// and through roles applied at run time.
    /// Returns Some(result) if handled, None to continue.
    pub(super) fn dispatch_qualified_mixin_method(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (qualifier, actual_method) = split_method_qualifier_last(method)?;
        if method.starts_with('!') {
            return None;
        }
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return None;
        };
        // See the identical remap in `dispatch_qualified_instance_method`: a
        // lexical class's mangled storage name (ADR-0047 P1) is what the
        // instance's MRO / composed roles actually name, not the bare
        // source-written qualifier.
        let qualifier_owned = self.lexical_env_remap_name(qualifier);
        let qualifier: &str = &qualifier_owned;

        // 1) Qualifier is a role: applied at run time on this mixin, composed on the
        //    inner instance's class, or otherwise a known role. Dispatch directly to
        //    that role's method, keeping the mixin as self so any run-time mixin
        //    survives the call.
        let inner_class = if let ValueView::Instance { class_name, .. } = inner.as_ref().view() {
            Some(class_name.resolve())
        } else {
            None
        };
        let composed_on_inner = inner_class.as_deref().is_some_and(|cn| {
            self.types.class_mro(cn).iter().any(|c| {
                self.types.registry()
                    .class_composed_roles
                    .get(c.as_str())
                    .is_some_and(|roles| {
                        roles.iter().any(|r| {
                            r == qualifier
                                || r.starts_with(qualifier) && r[qualifier.len()..].starts_with('[')
                        })
                    })
            })
        });
        let role_applied = mixins.contains_key(MetaNs::Role.str_key_for_str(qualifier))
            || mixins.contains_key(qualifier)
            || composed_on_inner;
        if role_applied
            && let Some(role) = self.types.role_def_for_mixin_role(mixins, qualifier)
            && let Some(overloads) = role.methods.get(actual_method).cloned()
        {
            let mut role_param_bindings: Vec<(String, Value)> = mixins
                .iter()
                .filter_map(|(key, value)| {
                    key.strip_prefix("__mutsu_role_param__")
                        .map(|name| (name.to_string(), value.clone()))
                })
                .collect();
            // A runtime mixin can name a parametric role without explicit
            // arguments (`$value does JSON::Class`).  The ordinary mixin
            // dispatch path materializes that role's defaults while resolving
            // the method, but qualified role dispatch reaches this branch
            // directly. Fill any missing bindings here so a qualified call
            // sees the same defaults as its unqualified counterpart.
            match self.role_default_type_param_bindings(qualifier) {
                Ok(defaults) => {
                    for (name, value) in defaults {
                        if !role_param_bindings.iter().any(|(bound, _)| bound == &name) {
                            role_param_bindings.push((name, value));
                        }
                    }
                }
                Err(err) => return Some(Err(err)),
            }
            if let Some(result) = self.run_mixin_role_proto(target, qualifier, actual_method, &args)
            {
                return Some(result);
            }
            for def in overloads {
                if def.is_private
                    || !match self.candidate_args_match(&def, &args) {
                        Ok(matched) => matched,
                        Err(e) => return Some(Err(e)),
                    }
                {
                    continue;
                }
                // Start from the inner instance's attributes (for compose-time
                // roles whose state lives on the class), then layer mixin-stored
                // role attributes on top (for run-time-applied roles).
                let mut role_attrs: AttrMap =
                    if let ValueView::Instance { attributes, .. } = inner.as_ref().view() {
                        attributes.to_map()
                    } else {
                        AttrMap::new()
                    };
                for attr in &role.attributes {
                    if let Some(value) = mixins.role_attribute(qualifier, &attr.name) {
                        role_attrs.insert(attr.name.clone(), value);
                    }
                }
                for (key, value) in mixins.iter() {
                    if let Some(attr) = key.strip_prefix("__mutsu_attr__") {
                        role_attrs
                            .entry(attr.to_string())
                            .or_insert_with(|| value.clone());
                    }
                }
                let mut saved: Vec<(String, Option<Value>)> = Vec::new();
                for (name, value) in &role_param_bindings {
                    saved.push((name.clone(), self.env.get(name).cloned()));
                    self.env.insert(name.clone(), value.clone());
                }
                let res = self.run_resolved_method_compiled_or_treewalk(
                    qualifier,
                    qualifier,
                    actual_method,
                    def,
                    role_attrs,
                    args,
                    Some(target.clone()),
                );
                for (name, prev) in saved {
                    if let Some(prev) = prev {
                        self.env.insert(name, prev);
                    } else {
                        self.env.remove(&name);
                    }
                }
                return Some(res.map(|(result, updated)| {
                    if mixins.contains_key(MetaNs::Role.str_key_for_str(qualifier)) {
                        let inner_cell = Self::self_instance_attrs(inner.as_ref());
                        self.commit_mixin_role_method_attrs(
                            mixins,
                            qualifier,
                            &role
                                .attributes
                                .iter()
                                .map(|attr| attr.name.clone())
                                .collect::<Vec<String>>(),
                            inner_cell.as_ref(),
                            updated,
                        );
                    } else if let Some(cell) = self.method_attr_cell(target, qualifier) {
                        cell.commit_attrs(updated);
                    }
                    result
                }));
            }
        }

        // A class one of the roles inherits from (`role R is Q`).
        let class = Symbol::intern(qualifier);
        if self.classes_from_mixed_in_roles(target).contains(&class)
            && self.has_user_method(qualifier, actual_method)
        {
            return Some(self.call_method_of_mixed_in_class(target, class, actual_method, args));
        }

        // 2) Otherwise the qualifier names a class (or compose-time role) reachable
        //    through the inner instance's MRO. Resolve and run the qualified method,
        //    but keep the Mixin as the invocant so the run-time mixin survives the
        //    call (a plain-instance identity writeback would drop the mixin).
        if let ValueView::Instance {
            class_name: inner_cn,
            ..
        } = inner.as_ref().view()
        {
            let inst_cn_str = inner_cn.resolve();
            let inst_mro = self.types.class_mro(&inst_cn_str);
            let in_mro = inst_mro.iter().any(|c| c.as_str() == qualifier);
            let in_composed_roles = !in_mro
                && self.types.qualifier_in_composed_roles(inst_mro.iter().map(|c| c.as_str()), qualifier);
            if !in_mro && !in_composed_roles {
                return Some(Err(RuntimeError::invalid_qualifier(
                    actual_method,
                    self.known_qualifier(qualifier),
                    target.clone(),
                    &inst_cn_str,
                )));
            }
            // `self.R::output` where `output` is the public attribute accessor
            // of the qualifier class `R` (`has $.output`): the mixin's
            // overriding method is the one being asked to step aside, so the
            // read goes to the inner instance's attribute -- falling through
            // re-entered the mixin's own `output` (the same read the plain
            // instance path does).
            if args.is_empty()
                && in_mro
                && let ValueView::Instance { attributes, .. } = inner.as_ref().view()
                && self
                    .types.collect_class_attributes(qualifier)
                    .iter()
                    .any(|attr| attr.is_public && attr.name == actual_method)
            {
                return Some(Ok(attributes
                    .as_map()
                    .get(actual_method)
                    .cloned()
                    .unwrap_or(Value::NIL)));
            }
            let qualifier_has_user_new = {
                let registry = self.types.registry();
                registry.declares_user_new(qualifier)
            };
            let resolved =
                if actual_method == "new" && qualifier != inst_cn_str && !qualifier_has_user_new {
                    None
                } else {
                    // With the invocant, as in the instance form: a `:U`
                    // candidate is the type object's, a `:D` one is not.
                    match self.resolve_qualified_candidate(
                        qualifier,
                        actual_method,
                        &args,
                        target,
                    ) {
                        Ok(resolved) => resolved,
                        Err(e) => return Some(Err(e)),
                    }
                };
            if let Some((_owner, def)) = resolved {
                // Use the inner instance's attributes so the method body can read
                // attributes, but run with the Mixin target as the invocant.
                let attrs_map =
                    if let ValueView::Instance { attributes, .. } = inner.as_ref().view() {
                        attributes.to_map()
                    } else {
                        AttrMap::new()
                    };
                let res = self.run_resolved_method_compiled_or_treewalk(
                    &inst_cn_str,
                    qualifier,
                    actual_method,
                    def,
                    attrs_map,
                    args,
                    Some(target.clone()),
                );
                return Some(res.map(|(result, updated)| {
                    if let Some(cell) = self.method_attr_cell(target, qualifier) {
                        cell.commit_attrs(updated);
                    }
                    result
                }));
            }
            // A qualified call naming a builtin metamodel ancestor
            // (`self.Metamodel::ClassHOW::compose($type)` in a user HOW's
            // `compose`) on a HOW the program mixed a role into
            // (`$type.HOW does R`): the native ClassHOW implementation, exactly
            // as for the unmixed instance. Falling through re-entered the
            // overriding method.
            if crate::runtime::accessors_state::is_metamodel_class_name(qualifier) && crate::runtime::methods_native_bypass::is_classhow_method(actual_method) {
                return Some(self.dispatch_classhow_method(actual_method, args));
            }
            // Last resort: qualifier is a native builtin ancestor of the mixin's
            // inner instance (e.g. `self.IO::Path::slurp` where `self` is a
            // run-time mixin over an `is IO::Path` instance). Dispatch to the
            // native handler for the qualifier, reading the inner instance's
            // attributes. (`in_mro` verified above.)
            let attrs_map = if let ValueView::Instance { attributes, .. } = inner.as_ref().view() {
                attributes.to_map()
            } else {
                AttrMap::new()
            };
            if let Some(res) = self.try_qualified_native_ancestor_method(
                qualifier,
                actual_method,
                &attrs_map,
                args,
            ) {
                return Some(res);
            }
        }

        None
    }

    /// Handle qualified method calls on non-Instance values: e.g. (-42).Int::abs
    pub(super) fn dispatch_qualified_non_instance_method(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let (qualifier, actual_method) = split_method_qualifier_last(method)?;
        if method.starts_with('!') || matches!(target.view(), ValueView::Instance { .. }) {
            return None;
        }
        // See the identical remap in `dispatch_qualified_instance_method`: a
        // lexical class's mangled storage name (ADR-0047 P1) is what the
        // type's MRO actually names, not the bare source-written qualifier.
        let qualifier_owned = self.lexical_env_remap_name(qualifier);
        let qualifier: &str = &qualifier_owned;
        // Let constructor dispatch handle qualified base-constructor calls like
        // `self.Mu::new(...)`. Routing this through unqualified `.new` re-enters
        // user-defined constructors and recurses indefinitely.
        if matches!(target.view(), ValueView::Package(_))
            && qualifier == "Mu"
            && actual_method == "new"
        {
            return None;
        }
        // `self.Map::new(|c)` from a subclass's own `method new`: the core
        // type's constructor, not a virtual `.new` (which re-enters the
        // subclass). Only a core owner -- a user class takes the path below.
        if actual_method == "new"
            && let ValueView::Package(pkg) = target.view()
            && qualifier != pkg.as_str()
            && !self.types.has_class(qualifier)
            // The other owners keep their own path.
            && matches!(
                qualifier,
                "Map" | "Hash" | "Pair" | "Array" | "List" | "Set" | "SetHash" | "Bag"
                    | "BagHash" | "Mix" | "MixHash" | "Date" | "DateTime"
            )
            && self.types.class_mro(pkg.as_str()).iter().any(|c| c.as_str() == qualifier)
        {
            return Some(self.dispatch_native_new(target.clone(), args));
        }
        // A qualified call on a *type object* (`Foo.Bar::baz`) dispatches to the
        // method defined in the qualifier class `Bar` — NOT the most-derived
        // override on `Foo` — provided `Bar` is `Foo` or an ancestor/role of it.
        // `value_type_name` on a type object reports "Package" (its meta-type),
        // which fails the inheritance check below; resolve against the package's
        // own name instead and run the qualifier-class method on the type object.
        if let ValueView::Package(pkg) = target.view() {
            let pkg_name = pkg.resolve();
            // Mirror the instance path: the qualifier must be reachable through the
            // type's MRO (or a composed role), using the same `class_mro` lookup
            // rather than `type_inherits` (which does not resolve the hierarchy the
            // same way for a bare type object).
            let mro = self.types.class_mro(&pkg_name);
            let in_mro = qualifier == pkg_name || mro.iter().any(|c| c.as_str() == qualifier);
            let in_composed_roles = !in_mro
                && self.types.qualifier_in_composed_roles(mro.iter().map(|c| c.as_str()), qualifier);
            if !in_mro && !in_composed_roles {
                return Some(Err(RuntimeError::invalid_qualifier(
                    actual_method,
                    self.known_qualifier(qualifier),
                    target.clone(),
                    &pkg_name,
                )));
            }
            if in_mro
                && let Some(result) =
                    self.run_qualified_dispatcher_wrap_chain(qualifier, actual_method, &args, target)
            {
                return Some(result);
            }
            let qualifier_has_user_new = {
                let registry = self.types.registry();
                registry.declares_user_new(qualifier)
            };
            let resolved =
                if actual_method == "new" && qualifier != pkg_name && !qualifier_has_user_new {
                    None
                } else {
                    match self.resolve_qualified_candidate(
                        qualifier,
                        actual_method,
                        &args,
                        target,
                    ) {
                        Ok(resolved) => resolved,
                        Err(e) => return Some(Err(e)),
                    }
                };
            // The ancestor has candidates and none accepts the call. The
            // unqualified dispatch below would ask the receiver's own class,
            // whose override may be what made this call.
            if resolved.is_none()
                && actual_method != "new"
                && qualifier != pkg_name
                && self.types.has_visible_user_method(qualifier, actual_method)
            {
                return Some(self.user_multi_no_match(
                    qualifier,
                    actual_method,
                    args,
                    target.clone(),
                    None,
                ));
            }
            if let Some((owner, mut def)) = resolved {
                self.types.bind_composing_class(Symbol::intern(&pkg_name), owner, &mut def);
                if let Some(result) = self.check_method_wrap_chain(
                    qualifier,
                    owner,
                    actual_method,
                    crate::runtime::MethodDefRef::Borrowed(&def),
                    target,
                    &args,
                ) {
                    return Some(result);
                }
                if def.is_multi
                    && let Some(result) =
                        self.run_proto_from_class(target, qualifier, actual_method, &args)
                {
                    return Some(result);
                }
                let res = self.run_resolved_method_compiled_or_treewalk(
                    &pkg_name,
                    qualifier,
                    actual_method,
                    def,
                    AttrMap::new(),
                    args,
                    Some(target.clone()),
                );
                return Some(res.map(|(result, _updated)| result));
            }
            // `self.Metamodel::SubsetHOW::new_type(...)` in a user HOW's own
            // `new_type`: the native metamethod that mints the type. Falling
            // through re-entered the overriding method forever (#16347).
            if actual_method == "new_type" && crate::runtime::accessors_state::is_metamodel_class_name(qualifier) {
                return Some(self.metamodel_new_type(&pkg_name, &args));
            }
            // A qualified constructor call to a builtin ancestor with no user
            // `new` of its own (e.g. `self.Date::new(...)` from inside a
            // `class Foo is Date { multi method new(...) {...} }`): build the
            // ancestor via its own native constructor logic, then bless the
            // result as the ORIGINAL invocant's type. This mirrors Rakudo,
            // where `Date.new`'s implementation does `self.bless(...)` and
            // `self` is dynamically the subclass, so the result comes back as
            // `Foo`, not `Date`. Falling back to unqualified dispatch (below)
            // would instead re-enter the caller's own overriding `new` —
            // exactly the `Mu::new` recursion hazard noted above, just for an
            // ancestor other than `Mu`.
            if actual_method == "new" && qualifier != pkg_name {
                // See the instance form: `Range`'s constructor is not a native
                // `new` row.
                let built = if qualifier == "Range" {
                    self.range_new_late(&args)
                } else {
                    self.dispatch_new(Value::package(Symbol::intern(qualifier)), args.clone())
                };
                match built {
                    Ok(built_val) => {
                        if let ValueView::Instance { attributes, id, .. } = built_val.view() {
                            let target_sym = Symbol::intern(&pkg_name);
                            return Some(Ok(Value::instance_parts(
                                target_sym,
                                crate::gc::Gc::new(crate::value::InstanceAttrs::new(
                                    target_sym,
                                    attributes.to_map(),
                                    id,
                                    true,
                                )),
                                id,
                            )));
                        }
                        if let Some(result) = self
                            .rebless_native_scalar_constructor_result(target, qualifier, &built_val)
                        {
                            return Some(result);
                        }
                        // Not an instance (e.g. the ancestor constructs some
                        // other kind of value) — no rebless target, fall
                        // through to the generic handling below.
                    }
                    Err(e) => return Some(Err(e)),
                }
            }
            // No user method in the qualifier class (e.g. a builtin like
            // `Int::abs`): fall back to ordinary unqualified dispatch.
            return Some(self.call_past_qualifier(target.clone(), (qualifier, actual_method), args, target, &pkg_name));
        }
        // ADR-0019 E1b: authoritative TypeId classifier chain (was
        // `value_type_name` + the `type_inherits`/`builtin_type_mro_chain`
        // divergent MRO table) — see `Interpreter::dispatch_owner_chain` and
        // `todo/deep/adr0019-e1-typeid-receiver-owner.md`. `dispatch_qualified_mixin_method`
        // already tried a role-qualified call on a Mixin receiver before this
        // function runs, so `dispatch_owner_chain`'s role-skip is required here
        // too: an unmatched role name must not satisfy this membership check by
        // literal equality with the chain's first element (confirmed by repro:
        // `(@a but R).R::elems` must still raise `X::Method::InvalidQualifier`
        // when `R` does not define `elems`, not silently re-dispatch through the
        // Mixin's unqualified fallback).
        let chain = self.dispatch_owner_chain(target);
        let type_name = chain
            .first()
            .map(|t| t.as_str())
            .unwrap_or_else(|| crate::type_id::well_known_types().any.as_str());
        let type_matches = qualifier == type_name
            || chain.iter().any(|t| t.as_str() == qualifier)
            || self.types.qualifier_in_composed_roles(chain.iter().map(|c| c.as_str()), qualifier);
        if type_matches {
            // `self.Hash::EXISTS-KEY(key)` from a role mixed into a Hash
            // (Memoize's thread-safe `Multi`): the qualifier names the value's
            // own type, so the call goes past the mixin's overriding method to
            // the inner value's -- re-dispatching on the mixin re-entered the
            // role's method forever.
            if let ValueView::Mixin(inner, mixins) = target.view()
                && !mixins.contains_key(MetaNs::Role.str_key_for_str(qualifier))
                && !mixins.contains_key(qualifier)
            {
                let inner = Value::clone(inner);
                return Some(self.call_past_qualifier(inner, (qualifier, actual_method), args, target, type_name));
            }
            return Some(self.call_past_qualifier(target.clone(), (qualifier, actual_method), args, target, type_name));
        }
        Some(Err(RuntimeError::invalid_qualifier(
            actual_method,
            self.known_qualifier(qualifier),
            target.clone(),
            type_name,
        )))
    }

    /// Route a qualified call `self.Builtin::method` to the native handler for
    /// `qualifier` when `qualifier` is a builtin type whose `method` is
    /// Rust-implemented (not a user method). Used as the last resort by the
    /// instance / mixin qualified-dispatch paths after user-method lookup fails,
    /// e.g. `self.IO::Path::slurp` from a class that `is IO::Path`. The caller has
    /// already verified `qualifier` is in the receiver's MRO, so this only reaches
    /// a native ancestor. Dispatching to the qualifier (not the receiver's most
    /// derived class) means an overriding `method slurp` calling
    /// `self.IO::Path::slurp` gets the parent's native version, not itself.
    pub(super) fn try_qualified_native_ancestor_method(
        &mut self,
        qualifier: &str,
        actual_method: &str,
        attrs: &AttrMap,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.is_native_method(qualifier, actual_method) {
            return None;
        }
        Some(self.call_native_instance_method(qualifier, attrs, actual_method, args))
    }

    /// The address of the array data behind `value` (`0` for a non-array), the
    /// identity a pending Proxy-subclass attribute read is matched against.
    // Cost: O(1).
    pub(crate) fn proxy_attr_array_addr(value: &Value) -> usize {
        match value.deref_container().view() {
            ValueView::Array(items, _) => &*items as *const _ as usize,
            _ => 0,
        }
    }

    /// Handle method calls on Proxy subclass values (accessing subclass attributes).
    pub(super) fn dispatch_proxy_subclass_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Proxy {
            subclass: Some((_, subclass_attrs)),
            ..
        } = target.view()
        else {
            return None;
        };

        {
            let val = subclass_attrs.as_map().get(method).cloned();
            if let Some(val) = val
                && args.is_empty()
            {
                self.types.pending_proxy_subclass_attr = Some((
                    subclass_attrs.clone(),
                    method.to_string(),
                    Self::proxy_attr_array_addr(&val),
                ));
                // A read through the accessor answers the attribute's value;
                // a bound cell (`$!val := nqp::clone_nd($container)`) is not
                // handed out, or a later store into it would change what the
                // caller already took (AttrX::Mooish's `:old-value`).
                return Some(Ok(if val.is_container_ref() {
                    val.deref_container()
                } else {
                    val
                }));
            }
        }
        None
    }

    /// Auto-FETCH Proxy values for most method calls.
    pub(super) fn dispatch_proxy_auto_fetch(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Proxy {
            fetcher,
            decontainerized,
            ..
        } = target.view()
        else {
            return None;
        };
        if decontainerized {
            return None;
        }
        if matches!(
            method,
            "VAR" | "WHICH" | "WHERE" | "HOW" | "WHY" | "REPR" | "DEFINITE"
        ) {
            return None;
        }
        // FETCH receives the Proxy object (decontainerized), as
        // `auto_fetch_proxy` hands it over: a method call on its raw `\SELF:`
        // invocant must not FETCH again (#21467).
        let invocant = match target.clone().into_proxy_parts() {
            Some((fetcher, storer, subclass, _)) => {
                Value::proxy_parts(fetcher, storer, subclass, true)
            }
            None => target.clone(),
        };
        let fetched = match self.call_sub_value(fetcher.clone(), vec![invocant]) {
            Ok(v) => v,
            Err(e) => return Some(Err(e)),
        };
        // A FETCH may answer the rebound lexical's binding cell; the method is
        // called on what the cell holds.
        Some(self.call_method_with_values(fetched.deref_container(), method, args))
    }
}

/// The Proxy `value` (a `.VAR` object) as the container it stands for: a
/// store into the variable it lands in FETCHes, and it is no longer the
/// read-only `.VAR` object.
// Cost: O(1).
fn proxy_container_of(value: Value) -> Value {
    match value.into_proxy_parts() {
        Some((fetcher, storer, subclass, _)) => {
            Value::proxy_parts(fetcher, storer, subclass, false)
        }
        None => Value::NIL,
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `qualifier` is a role reachable by composition from any type in
    /// `mro`: composed directly, or through roles that those roles compose
    /// (`role B does A` consumed by a class or punned/mixed into a value makes
    /// `self.A::m()` valid). A parametric qualifier matches its `Base[..]` form.
    // Cost: O(R), R = roles reachable from the MRO's types.
    pub(super) fn qualifier_in_composed_roles<'a>(
        &self,
        mro: impl IntoIterator<Item = &'a str>,
        qualifier: &str,
    ) -> bool {
        let names_qualifier = |r: &str| {
            r == qualifier || r.starts_with(qualifier) && r[qualifier.len()..].starts_with('[')
        };
        let mut seen: Vec<String> = Vec::new();
        let mut pending: Vec<String> = Vec::new();
        for c in mro {
            // A punned role instance has the role itself in its MRO.
            pending.extend(self.registry().role_parents_of(c));
            if let Some(roles) = self.registry().class_composed_roles.get(c) {
                pending.extend(roles.iter().cloned());
            }
        }
        while let Some(r) = pending.pop() {
            if names_qualifier(&r) {
                return true;
            }
            if seen.contains(&r) {
                continue;
            }
            pending.extend(self.registry().role_parents_of(&r));
            seen.push(r);
        }
        false
    }

    /// Find the distinct concretizations of parametric role `base_role` as composed by
    /// the *nearest* consumer reachable from `class_name`. Resolution follows the
    /// "immediate roles" model: a breadth-first walk over consumer nodes (the class,
    /// then each role it composes, then those roles' composed roles, ...). The first
    /// consumer node that directly composes `base_role` determines the result; its set
    /// of distinct concretizations (e.g. `{"R1[Int]", "R1[Str]"}`) is returned. A second
    /// concretization reached only through a deeper role does not contribute, so it does
    /// not create ambiguity.
    pub(crate) fn role_concretizations_at_nearest(
        &self,
        class_name: &str,
        base_role: &str,
    ) -> std::collections::BTreeSet<String> {
        use std::collections::{BTreeSet, VecDeque};
        let base_of = |full: &str| -> String {
            full.split_once('[')
                .map(|(b, _)| b.to_string())
                .unwrap_or_else(|| full.to_string())
        };
        // The directly-composed roles of `node` (a class concretization, or a role
        // concretization like `R2` / `R2[Num]`). Classes use their DIRECT `does`
        // list (NOT the transitive `class_composed_roles` closure, which would
        // surface a concretization reached only via another role). A role node
        // resolves to its matching `RoleCandidateDef` BY ARITY — preferring the
        // LAST-registered same-arity candidate, matching `resolve_role_candidate`'s
        // "newest wins" so an out-of-scope same-named role from a sibling block
        // does not shadow the current one — and returns THAT candidate's own
        // parents with its type parameters substituted by the node's concrete args.
        // (The by-name `role_parents` MERGES every same-named variant's parents,
        // which falsely conflates a role group / cross-scope redeclarations.)
        let direct_roles = |node: &str| -> Vec<String> {
            if let Some(roles) = self.registry().class_direct_composed_roles.get(node) {
                return roles.clone();
            }
            if let Some(roles) = self.registry().class_composed_roles.get(node) {
                return roles.clone();
            }
            let base = base_of(node);
            let args: Vec<String> = node
                .split_once('[')
                .map(|(_, rest)| {
                    super::registration_class::parse_role_type_args(
                        rest.strip_suffix(']').unwrap_or(rest),
                    )
                })
                .unwrap_or_default();
            if let Some(candidates) = self.registry().role_candidates.get(&base)
                && let Some(cand) = candidates
                    .iter()
                    .rev()
                    .find(|c| c.type_params.len() == args.len())
                    .or_else(|| candidates.last())
            {
                return cand
                    .parents
                    .iter()
                    .map(|p| {
                        let mut s = p.clone();
                        for (tp, arg) in cand.type_params.iter().zip(args.iter()) {
                            s = s.replace(&format!("::{tp}"), arg);
                        }
                        s
                    })
                    .collect();
            }
            self.registry()
                .role_parents
                .get(&base)
                .cloned()
                .unwrap_or_default()
        };
        let mut queue: VecDeque<String> = VecDeque::new();
        let mut seen: BTreeSet<String> = BTreeSet::new();
        queue.push_back(class_name.to_string());
        seen.insert(class_name.to_string());
        while let Some(node) = queue.pop_front() {
            let composed = direct_roles(&node);
            let matches: BTreeSet<String> = composed
                .iter()
                .filter(|r| base_of(r) == base_role)
                .cloned()
                .collect();
            if !matches.is_empty() {
                // Nearest consumer found; ambiguity is decided by its own composition.
                return matches;
            }
            // Descend, carrying the FULL concretization (not just the base) so a
            // forwarded type parameter is substituted at the next level.
            for r in composed {
                if seen.insert(r.clone()) {
                    queue.push_back(r);
                }
            }
            // A class that does not itself compose the role inherits its parent
            // classes' composed roles (`class C3 is C1` sees `C1`'s `R1[Int]`).
            if let Some(class_def) = self.registry().classes.get(&node) {
                for parent in &class_def.parents {
                    let pbase = base_of(parent);
                    if self.registry().classes.contains_key(&pbase) && seen.insert(parent.clone()) {
                        queue.push_back(parent.clone());
                    }
                }
            }
        }
        BTreeSet::new()
    }
}
