//! `Metamodel::*HOW` methods, part 3 (ADR-11276 slice 3G): one Interpreter method per
//! metamethod. The rows that reach them are `method_table/ctors_mop/class_how.rs`.

use super::methods_classhow_dispatch::{mop_absent_method};
use super::*;

impl Interpreter {
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_declares_method(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `Metamodel::MethodContainer.declares_method` is a local
            // declaration probe: unlike `.^lookup`/`.^find_method`, it
            // must not walk the target type's MRO.  Red uses this to
            // decide whether it should wrap a class's existing BUILD or
            // TWEAK method while composing its model roles.
            let target = &args[0];
            let Some(method_arg) = args.last() else {
                return Err(RuntimeError::new(
                    "declares_method requires a target type and method name",
                ));
            };
            let method_name = method_arg.to_string_value();
            let how = self.dispatch_how(target, &[])?;
            // A HOW with roles mixed in (`$how does Role`, as AttrX::Mooish does to
            // the class HOW) is a `Mixin` over the HOW instance.
            let how_base = match how.view() {
                ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                _ => how.clone(),
            };
            let how_name = match how_base.view() {
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => "Mu".to_string(),
            };
            let supported = matches!(
                how_name.as_str(),
                "Metamodel::ClassHOW"
                    | "Metamodel::GrammarHOW"
                    | "Metamodel::EnumHOW"
            ) || (self.is_metamodel_how_class(&how_name)
                && self
                    .types.registry()
                    .classes
                    .get(&how_name)
                    .is_some_and(|class_def| {
                        class_def.mro.iter().any(|parent| {
                            crate::sym_in!(*parent, "Metamodel::ClassHOW"
                                    | "Metamodel::GrammarHOW")
                        })
                    }));
            if !supported {
                // One declaration of a role answers too; the group does not.
                if self.types.is_individual_role_type_object(target) {
                    let owner = self.mop_receiver_owner(target);
                    let table = self.role_method_table(target, &owner).unwrap_or_default();
                    return Ok(Value::int(i64::from(table.contains_key(&method_name))));
                }
                return Err(crate::runtime::did_you_mean::method_not_found(
                    "declares_method",
                    &how_name,
                ));
            }

            let owner = self.mop_receiver_owner(target);
            let name = Symbol::intern(&method_name);
            let registry = self.types.registry();
            let routines = self.types.routines();
            // `is_my` also represents a `submethod` in the canonical
            // table.  Submethods are declarations for this probe, while
            // lexical `my method`s never enter that table at all.
            let user_method = registry
                .user_method_public_presence(Symbol::intern(&owner), name)
                == Some(true);
            let proto_method = registry.method_entry_proto(&owner, &method_name).is_some();
            let public_accessor = registry.accessor_is_public_sym(Symbol::intern(&owner), name)
                == Some(true)
                && !self.types.accessor_waits(&owner, &method_name);
            let class_level_accessor = registry.classes.get(&owner).is_some_and(|class_def| {
                class_def.class_level_attrs.contains_key(&method_name)
            });
            let native_method = registry
                .classes
                .get(&owner)
                .is_some_and(|class_def| class_def.native_methods.contains(&method_name));
            let grammar_token = routines.token_defs.contains_key(&Symbol::intern(
                crate::qualified::qualified_text(&owner, &method_name).as_str(),
            ));

            Ok(Value::int(
                (user_method
                    || proto_method
                    || public_accessor
                    || class_level_accessor
                    || native_method
                    || grammar_token) as i64,
            ))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_does(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let invocant = &args[args.len() - 2];
            let role_arg = args.last().unwrap();
            // Handle ParametricRole directly to compare type args properly
            if let ValueView::ParametricRole {
                base_name,
                type_args,
            } = role_arg.view()
            {
                let base = base_name.resolve();
                let positional = crate::value::positional_role_args(type_args);
                if let Some(does) = self.does_parameterized_role(&base, &positional, invocant) {
                    return Ok(Value::truth(does));
                }
                return Ok(Value::truth(self.type_matches_value(
                    &format!(
                            "{}[{}]",
                            base,
                            type_args
                                .iter()
                                .map(|a| a.to_string_value())
                                .collect::<Vec<_>>()
                                .join(", ")
                        ),
                    invocant,
                )));
            }
            let type_name = match role_arg.view() {
                ValueView::Package(name) => self.types.role_group_name(name.as_str()),
                ValueView::Str(name) => name.to_string(),
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => role_arg.to_string_value(),
            };
            Ok(Value::truth(self.type_matches_value(&type_name, invocant)))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_lookup(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // See `find_method`: prefer the mixin value over its Package.
            let invocant = args
                .iter()
                .find(|a| matches!(a.view(), ValueView::Mixin(..)))
                .unwrap_or(&args[0]);
            // Method name is always the last argument; when ^lookup is called on
            // a concrete value the Package is prepended and the original value
            // sits in between.
            let method_name = args.last().unwrap().to_string_value();
            // A metamethod (`method ^foo`) is the HOW's, not the type's.
            if method_name.starts_with('^') {
                return Ok(mop_absent_method());
            }
            if self.types.is_individual_role_type_object(invocant) {
                let owner = self.mop_receiver_owner(invocant);
                if let Some(method) = self.role_method_table(invocant, &owner).and_then(|mut table| table.remove(&method_name)) {
                    return Ok(method);
                }
            }
            let parent = self.asked_past_accessor(invocant, &method_name);
            Ok(self
                .classhow_lookup(parent.as_ref().unwrap_or(invocant), &method_name)
                .unwrap_or_else(mop_absent_method))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_find_method(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `$mixin.^find_method(...)` prepends the Package; the mixin
            // value itself (which carries the mixed-in roles) sits after it.
            let invocant = args
                .iter()
                .find(|a| matches!(a.view(), ValueView::Mixin(..)))
                .unwrap_or(&args[0]);
            // The method name is the last *positional* argument: calling
            // `$obj.^find_method('v')` on a concrete value prepends the Package and
            // leaves the instance in between (so `args[1]` is not the name), while
            // `.^find_method('foo', :no_fallback)` trails an adverb after it.
            let Some(name_arg) = args
                .iter()
                .rev()
                .find(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
            else {
                return Ok(mop_absent_method());
            };
            let method_name = name_arg.to_string_value();
            if method_name.starts_with('^') {
                return Ok(mop_absent_method());
            }
            // Until a class is composed its MRO holds only the class itself
            // (Rakudo computes it in `compose`), so a HOW's `compose` hook asking
            // `find_method` sees only what the class declares: ValueClass's
            // `unless ValueClass.^find_method("WHICH", :local)` then adds its own
            // `WHICH` instead of finding `Mu`'s.
            let owner = self.mop_receiver_owner(&args[0]);
            if self.types.classes_composing_accessors.contains(&owner)
                && self
                    .types.registry()
                    .user_method_overloads(&owner, &method_name)
                    .is_none()
            {
                return Ok(mop_absent_method());
            }
            let parent = self.asked_past_accessor(invocant, &method_name);
            let asked = parent.as_ref().unwrap_or(invocant);
            if let Some(method) = self.classhow_find_method(asked, &method_name) {
                return Ok(method);
            }
            // A class with a `FALLBACK` answers every missing name.
            Ok(self
                .find_method_fallback(invocant, &method_name, &args)?
                .unwrap_or_else(mop_absent_method))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_parameterize(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `$type.^parameterize($T, ...)` — the metamodel form of the
            // `Type[$T]` postcircumfix parameterization. Build the same
            // `Base[Arg,...]` package name that `vm_var_index_ops.rs` produces
            // for the `[ ]` syntax, so `Set.^parameterize(Str)` and `Set[Str]`
            // yield an identical parameterized type object.
            // Parameterizing is always relative to the *generic base*, not
            // to a previously-curried spelling.  In particular, the MOP
            // permits a caller to reuse one `$type` lexical for successive
            // parameterizations (`Set[Str].^parameterize(Int())` means
            // `Set[Int()]`, not the nonexistent `Set[Str][Int()]`).
            let owner = self.mop_receiver_owner(&args[0]);
            let base = owner
                .split_once('[')
                .map(|(base, _)| base)
                .unwrap_or(owner.as_str());
            // A role is parameterized by its argument *values*, exactly as
            // `R[$v]` is (`Value::parametric_role`): spelling them into a
            // package name lost them, so `R.^parameterize($signature)`
            // named a role `R[Int $a]` whose parameter matched no
            // candidate (Badger's `does SignatureOverload.^parameterize($sig)`).
            // A named argument is a role argument too (`role C[*%rest]`,
            // `role E[:$k]`), passed as a `Pair` the way `C[:x(1)]` passes
            // it (#21608).
            if self.types.is_role(base) {
                let type_args: Vec<Value> = args[1..].to_vec();
                return Ok(if type_args.is_empty() {
                    Value::package(Symbol::intern(base))
                } else {
                    Value::parametric_role(Symbol::intern(base), type_args)
                });
            }
            let mut written = args[1..]
                .iter()
                .filter(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
                .cloned()
                .collect::<Vec<_>>();
            self.refuse_boxed_array_element(base, &written)?;
            if base == "Hash" {
                written = crate::runtime::hash_type_arguments::canonical_hash_arguments(written)?;
                if written.is_empty() {
                    return Ok(Value::package(crate::sym!("Hash")));
                }
            }
            let param_args = written
                .iter()
                .map(|v| match v.view() {
                    ValueView::Package(name) => name.resolve(),
                    _ => {
                        let s = v.to_string_value();
                        s.trim_start_matches('(').trim_end_matches(')').to_string()
                    }
                })
                .collect::<Vec<_>>()
                .join(",");
            Ok(Value::package(Symbol::intern(&format!(
                "{}[{}]",
                base, param_args
            ))))
    }

    // Cost: O(n), n = the length of the coercion type's name.
    pub(crate) fn mop_coercion_part(&mut self, args: Vec<Value>, source: bool) -> Result<Value, RuntimeError> {
        let name = self.mop_receiver_owner(&args[0]);
        let part = crate::type_smiley::split_coercion(&name);
        let picked = match part {
            Some((_, src)) if source => {
                if src.is_empty() { "Any" } else { src }
            }
            Some((target, _)) => target,
            None => name.as_str(),
        };
        Ok(Value::package(Symbol::intern(picked)))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_coerce(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let target_constraint = self.mop_receiver_owner(&args[0]);
            let original = args[1].clone();
            let coercion = crate::type_smiley::split_coercion(&target_constraint);
            if let Some((_, source)) = coercion
                && !source.is_empty()
                && !self.type_matches_value(source, &original)
            {
                return Err(super::types::coerce_impossible_error(
                    &target_constraint,
                    &original,
                ));
            }
            let coerced =
                self.try_coerce_value_for_constraint(&target_constraint, original.clone())?;
            if let Some((target, _)) = coercion
                && !self.type_matches_value(target, &coerced)
            {
                return Err(super::types::coerce_impossible_error(
                    &target_constraint,
                    &original,
                ));
            }
            Ok(coerced)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_add_role(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            if self.types.role_already_has_parent(&args) {
                return Ok(Value::NIL);
            }
            let class_name = match args[0].view() {
                ValueView::Package(name) => name.resolve(),
                ValueView::Str(name) => name.to_string(),
                _ => {
                    return Err(RuntimeError::new("add_role target must be a type object"));
                }
            };
            // A role declaration expression (`role :: { ... }`, `role R
            // { ... }`) evaluates to its individual candidate's site key;
            // composition is keyed by the role group, so normalise first
            // like every other consumer of a role type object.
            let role = self.types.normalize_role_type_object(&args[1]);
            // A role made with `ParametricRoleHOW.new_type` does the role as a
            // declared `role R does A` does: what composes it composes both.
            if self.types.is_role(&class_name) && !self.types.registry().classes.contains_key(&class_name) {
                let role_name = super::registration_class::type_value_name(&role);
                self.types
                    .registry_mut()
                    .role_parents
                    .entry(class_name)
                    .or_default()
                    .push(role_name);
                return Ok(Value::NIL);
            }
            if self.types.registry().composed_classes.contains(&class_name) {
                self.types.registry_mut().deferred_roles.push((class_name, role));
                return Ok(Value::NIL);
            }
            self.compose_added_role(&class_name, &role)?;
            Ok(Value::NIL)
    }

    /// Give the class `class_name` the role `^add_role` was called with.
    // Cost: that of composing the role.
    fn compose_added_role(&mut self, class_name: &str, role: &Value) -> Result<(), RuntimeError> {
            let role_name = super::registration_class::type_value_name(role);
            // A role application carries its evaluated arguments: the name
            // alone loses non-type values (`Numish[* * 10]`).
            let pre_args = match role.view() {
                ValueView::ParametricRole { type_args, .. } => Some(type_args.to_vec()),
                _ => None,
            };
            self.add_role_to_class_with_args(class_name, &role_name, pre_args.as_deref())?;
            Ok(())
    }

    /// Give `class_name` the roles `^add_role` held back because the class was
    /// composed (`Registry::deferred_roles`), in the order they were added.
    // Cost: O(d) plus composing the roles, d = held-back roles of every class.
    pub(super) fn compose_deferred_roles(&mut self, class_name: &str) -> Result<(), RuntimeError> {
        if self.types.registry().deferred_roles.is_empty() {
            return Ok(());
        }
        let mut ready = Vec::new();
        self.types.registry_mut().deferred_roles.retain(|(class, role)| {
            if class == class_name {
                ready.push(role.clone());
                false
            } else {
                true
            }
        });
        for role in ready {
            self.compose_added_role(class_name, &role)?;
        }
        Ok(())
    }


}

impl crate::runtime::type_state::TypeState {
        // `$role.^set_body_block(&block)` on a `ParametricRoleHOW`-built
        // role. Only a role has a body block; Rakudo's class metaclasses
        // have no such method.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_set_body_block(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let ValueView::Package(name) = args[0].view() else {
                unreachable!("guarded above");
            };
            Ok(self.set_role_body_block(name.as_str(), args[1].clone()))
    }

    /// Whether `set_body_block` applies to these arguments (the arm's own guard).
    // Cost: O(1).
    pub(crate) fn mop_set_body_block_applies(&self, args: &[Value]) -> bool {
        matches!(args[0].view(), ValueView::Package(name) if self.registry().roles.contains_key(name.as_str()))
    }
}
