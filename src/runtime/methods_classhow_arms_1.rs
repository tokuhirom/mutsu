//! `Metamodel::*HOW` methods, part 1 (ADR-11276 slice 3G): one Interpreter method per
//! metamethod. The rows that reach them are `method_table/ctors_mop/class_how.rs`.

use super::methods_classhow_dispatch::{array_element_type_name, shorten_type_name};
use super::*;

impl Interpreter {
    /// `Class.^mixin(R)` / `Class but R` on a class type object: make the
    /// mixin class `Class+{R}` now, so the roles' attribute traits and a role
    /// HOW's `specialize` run at the `but` rather than at the first instance.
    /// A no-op for any other receiver or a role that is not a plain registered
    /// one.
    // Cost: O(r) for the role names, plus `ensure_mixin_class`.
    pub(crate) fn ensure_type_object_mixin_class(
        &mut self,
        base: &Value,
        roles: &[Value],
    ) -> Result<(), RuntimeError> {
        if let ValueView::Package(base) = base.view()
            && self.types.registry().classes.contains_key(base.as_str())
        {
            let mut role_names = Vec::new();
            let mut applications = Vec::new();
            for role in roles {
                match self.extract_role_application(&self.types.normalize_role_type_object(role)) {
                    Some((name, role_args, _))
                        if role_args.is_empty() && self.types.registry().roles.contains_key(&name) =>
                    {
                        applications.push((name.clone(), Vec::new()));
                        role_names.push(name)
                    }
                    // A parametric role over type objects (`Bar.^mixin(AT[Str])`)
                    // is composed by its specialized name, as `class C does AT[Str]`
                    // does, so the mixin class stays a class (an Array subclass
                    // keeps `.new` building an Array) and inherits the role's
                    // own parents (`role RP[::T] is Hash`, #20753). Upstream
                    // NativeCall's `CArray.^mixin(TypedCArray[Str])` composes
                    // here too, so `^set_name` renames that class and
                    // `nqp::create` allocates its instances directly instead of
                    // composing the role onto each one (#21074).
                    Some((name, role_args, _))
                        if !role_args.is_empty()
                            && self.types.registry().roles.contains_key(&name)
                            && role_args
                                .iter()
                                .all(|a| matches!(a.view(), ValueView::Package(_))) =>
                    {
                        applications.push((name, role_args));
                        role_names.push(crate::runtime::registration_class::type_value_name(role))
                    }
                    _ => {
                        role_names.clear();
                        break;
                    }
                }
            }
            if !role_names.is_empty() {
                // The arguments go to the composition as values: a role
                // composed while another compunit is current (NativeCall's
                // lexical `TypedCArray` inside `^parameterize`) cannot re-read
                // an argument's name from its spelling (`CArray[N-GE]` with
                // `N-GE` imported only by the caller).
                let role_args: Vec<Option<Vec<Value>>> = applications
                    .iter()
                    .map(|(_, args)| (!args.is_empty()).then(|| args.clone()))
                    .collect();
                let mixin_class =
                    self.ensure_mixin_class_with_args(base.as_str(), &role_names, &role_args)?;
                self.record_carray_mixin_array_type(&mixin_class, &applications)?;
            }
        }
        Ok(())
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_mixin(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `.^mixin(Role)` on a slang-activation handle (ADR-0026):
            // record the composition without composing anything.
            if let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = args[0].view()
                && crate::runtime::slang_activation::is_slang_handle_class(class_name.as_str())
            {
                return Ok(crate::runtime::slang_activation::slang_handle_mixin(
                    class_name.as_str(),
                    &attributes.as_map(),
                    &args[1..],
                ));
            }
            // `$*LANG.HOW.mixin($*LANG.WHAT, $role)` — the same recording,
            // reached through the *type object* rather than a handle
            // instance. `.WHAT` on the `$*LANG` handle is the CompLang
            // type, so mixing a grammar role into the language itself
            // (rather than into a named slang) lands here; without this it
            // fell through to the generic `but`-style composition and the
            // role was lost, taking the whole slang registration with it.
            if let ValueView::Package(sym) = args[0].view()
                && crate::runtime::slang_activation::is_slang_handle_class(sym.as_str())
            {
                return Ok(crate::runtime::slang_activation::slang_handle_mixin(
                    crate::runtime::slang_activation::GRAMMAR_HANDLE_CLASS,
                    &crate::value::AttrMap::default(),
                    &args[1..],
                ));
            }
            // Generic `.^mixin(R)`: same composition as infix `but`
            // (`Str.^mixin(R)` is the `Str+{R}` mixin type object). When
            // `R` is an actual role, route through the same role
            // composition `but`/`does` use (`eval_does_values`) rather
            // than `apply_but_mixin`'s generic by-type-name keying —
            // otherwise the mixin map is keyed by the bare role name
            // instead of the `__mutsu_role__<name>` marker every other
            // role-aware consumer (`.can`, `.^can`, `nqp::can`, `.does`)
            // expects, and (for a routine invocant) the composition is
            // never stored in the routine composition cell
            // on a later rebuild (see
            // news/2026-08/test-assertion-trait-is-not-introspectable.md).
            //
            // On a real object this is a rebless, exactly as for `does`
            // (Rakudo's `does` IS `.HOW.mixin`): every alias sees the
            // role, so `self.^mixin(R)` in a method changes the object
            // itself, not a copy the caller has to keep (Tinky's
            // `apply-workflow`).
            // `@a.VAR.^mixin(R)` / `%h.VAR.^mixin(R)`: an Array's or Hash's
            // `.VAR` is the aggregate itself in rakudo, so the role composes
            // onto the variable's aggregate, as `@a.VAR does R` does
            // (Trait::Traced's traced `@`/`%` variables, #20492).
            if let [reflection, role] = &args[..]
                && Self::var_target_from_meta_value(reflection)
                    .is_some_and(|name| name.starts_with(['@', '%']))
            {
                let role = self.types.normalize_role_type_object(role);
                return self.apply_trait_mod_does(reflection.clone(), role);
            }
            let mut result = args[0].clone();
            // `Class.^mixin(R)` makes the mixin class, composing the roles
            // (their attribute traits run then, as `class C does R` runs
            // them) rather than leaving that to the first instance.
            self.ensure_type_object_mixin_class(&args[0], &args[1..])?;
            if args.len() > 2 {
                let roles: Vec<Value> = args[1..]
                    .iter()
                    .map(|role| self.types.normalize_role_type_object(role))
                    .collect();
                return self.eval_does_values_list_mutating(result, &roles);
            }
            for role in &args[1..] {
                // `role { ... }` evaluates to one candidate of its group.
                let role = &self.types.normalize_role_type_object(role);
                result = if self.is_role_application(role) {
                    self.eval_does_values_mutating(result, role.clone())?
                } else {
                    Self::apply_but_mixin(result, role.clone())?
                };
            }
            Ok(result)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_set_name(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // `$type.^set_name($name)` renames a metaobject (Rakudo's ClassHOW
            // method). It is most often applied to a freshly-composed
            // anonymous type, e.g. `Foo.new but role {...}`, to give it a
            // human-readable name for display. Persist the name so a later
            // `.^name` returns it.
            let new_name = args[1].to_string_value();
            // `.^set_name` on a `Metamodel::Primitives.create_type` type
            // object is `$type.HOW.set_name($type, $name)`, the write half
            // of the same `Metamodel::Naming` protocol `.^name` reads --
            // the name is state on the metaobject, so there is nothing to
            // record on the type itself. A HOW that composes no naming
            // role has nowhere to put the name; leave it anonymous rather
            // than inventing a store the metaobject cannot see.
            if let ValueView::CustomType(c) = args[0].view() {
                let how = (*c.how).clone();
                if self.built_in_how_answers(&how, "set_name") {
                    if let Some(data) = self.types.custom_type_data.get_mut(&c.id) {
                        data.name = new_name.clone();
                    }
                } else if self.value_can_method(&how, "set_name") {
                    self.call_method_with_values(
                        how,
                        "set_name",
                        vec![args[0].clone(), Value::str(new_name.clone())],
                    )?;
                }
                return Ok(Value::str(new_name));
            }
            match args[0].view() {
                ValueView::Mixin(inner, mixins) => {
                    // Resolve to the composition-keyed shared node
                    // (ADR-0060) — the SAME node whether `args[0]` came
                    // from `.WHAT` (`Hash::Restricted`'s
                    // `v.var.WHAT.^set_name(...)`) or is the mixed-in
                    // instance itself (`$obj.^set_name(...)`,
                    // `t/metamodel-set-name.t`'s `Foo.new but role {...}`
                    // scenario) — so a later `.^name` on ANY value with
                    // this exact composition, including one constructed
                    // after this call, observes the rename.
                    // The node is shared with other threads, so the name goes
                    // into its locked slot, never into the map they read
                    // unlocked (#14765).
                    let overrides = self.mixin_instance_composition_overrides(inner, mixins)?;
                    overrides.set_type_name(&new_name);
                    // A type object (`p.^mixin(TypedPointer[t])` renamed
                    // in upstream NativeCall's `^parameterize`) also
                    // carries the name itself, so the interpreter-free
                    // `.raku` / `.gist` render it (the name is not part
                    // of the composition key, so identity is unchanged).
                    if matches!(inner.view(), ValueView::Package(_))
                        && !crate::gc::Gc::ptr_eq(&overrides, mixins)
                    {
                        mixins.set_type_name(&new_name);
                    }
                    // `Class.^mixin(R)` is a registered class: its instances are
                    // tagged with that class, so the rename lands there too.
                    // Its type object (`$instance.WHAT`) displays the new
                    // name as well, as a renamed class's does.
                    if let Some(mixin_class) = self.types.mixin_class_of_type_object(&args[0]) {
                        crate::value::note_type_rename(&mixin_class, &new_name);
                        self.types.type_metadata_mut(mixin_class)
                            .insert("__set_name__".to_string(), Value::str(new_name.clone()));
                    }
                }
                ValueView::Package(name) => {
                    let resolved = name.resolve();
                    // A builtin type's `Package` value (e.g. `Hash`, `Array`) is
                    // the SAME shared value for every variable of that type —
                    // it is not a fresh per-instance metaobject. Renaming it
                    // therefore renames the type process-wide for every value
                    // of it, not just the caller's — which matches real
                    // Rakudo: `Hash.^set_name("X"); say Hash.^name` reports
                    // "X" there too (verified against `raku`). A role-mixed
                    // native value's `.WHAT` (the `ValueView::Mixin` arm
                    // above) is what gives `Hash::Restricted` a distinct
                    // per-composition anonymous type object to rename
                    // instead, when the caller wants a scoped rename rather
                    // than a global one.
                    crate::value::note_type_rename(&resolved, &new_name);
                    self.types.type_metadata_mut(resolved)
                        .insert("__set_name__".to_string(), Value::str(new_name.clone()));
                }
                ValueView::Instance { class_name, .. } => {
                    let resolved = class_name.resolve();
                    crate::value::note_type_rename(&resolved, &new_name);
                    self.types.type_metadata_mut(resolved)
                        .insert("__set_name__".to_string(), Value::str(new_name.clone()));
                }
                _ => {}
            }
            Ok(Value::str(new_name))
    }

        // `Metamodel::Versioning`'s write side. `.^set_ver`/`.^set_auth`/
        // `.^set_api` are the runtime equivalents of the declarative
        // `class C:ver<1.0>:auth<foo>:api<2>` adverbs, and Rakudo stores
        // both in the same slot -- so they land in the very
        // `type_metadata` entry the `:ver(...)` adverb writes and the
        // `"ver"`/`"auth"`/`"api"` readers below already consult. They
        // stay callable after `.^compose` (Rakudo imposes no
        // post-composition lock on metadata), which is what makes the
        // documented `BEGIN { C.^set_ver: v0.0.1 }` idiom work.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_set_meta(&mut self, method: &str, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let key = method.trim_start_matches("set_").to_string();
            let name = self.mop_receiver_owner(&args[0]);
            let stored = if key == "ver" {
                Self::version_from_value(args[1].clone())
            } else {
                Value::str(args[1].to_string_value())
            };
            self.types.type_metadata_mut(name)
                .insert(key, stored.clone());
            Ok(stored)
    }

        // `Metamodel::AttributeContainer`: `.^set_rw` is what the `is rw`
        // class trait calls; `.^rw` reads the flag back as Rakudo's
        // native int (`1` / `0`), in the same `type_metadata` slot
        // `register_class_decl` writes for `class C is rw`.
        // Cost: O(1).
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_set_rw(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            self.types.type_metadata_mut(name)
                .insert("rw".to_string(), Value::TRUE);
            Ok(Value::int(1))
    }

        // A role's HOW (`ParametricRoleGroupHOW`) is no
        // AttributeContainer, so `R.^rw` falls through to NotFound.
        // Cost: O(1).
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_rw(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            let is_rw = self
                .types
                .type_metadata
                .get(&name)
                .and_then(|m| m.get("rw"))
                .is_some_and(|v| v.truthy());
            Ok(Value::int(i64::from(is_rw)))
    }


        // `Metamodel::Documenting`: `.^set_why` attaches a pod object to
        // the METACLASS, so unlike an attribute write it is not blocked
        // once the type is composed. `.WHY` reads it back, both on the
        // HOW (`Documented.HOW.WHY`) and on the type object itself
        // (`Documented.WHY`, via `dispatch_why`).
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_set_why(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            self.types.type_metadata_mut(name)
                .insert("__set_why__".to_string(), args[1].clone());
            Ok(args[1].clone())
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_why_read(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            if let Some(why) = self
                .types
                .type_metadata
                .get(&name)
                .and_then(|m| m.get("__set_why__"))
            {
                return Ok(why.clone());
            }
            let target = args[0].clone();
            self.dispatch_why(&target)
    }

        // `Metamodel::Trusting`: the list of types this class declared
        // `trusts` on, in declaration order. Rakudo answers with a `List`
        // of type objects (empty for a class with no `trusts`), and only
        // `ClassHOW` has the method at all -- a role's
        // `ParametricRoleGroupHOW` throws `X::Method::NotFound`, which is
        // what the `is_classhow_method` gate plus this arm's registry
        // check reproduce.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_trusts(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // Rakudo composes `Metamodel::Trusting` into `ClassHOW` only
            // (and therefore into `GrammarHOW`, which subclasses it):
            // `module M {}; M.^trusts`, `enum E <a b>; E.^trusts` and
            // `subset S of Int; S.^trusts` all throw `X::Method::NotFound`
            // while `Int.^trusts` and `G.^trusts` answer `()`. Ask the
            // metaobject itself rather than re-deriving the taxonomy here,
            // so a new HOW kind cannot silently gain the method.
            let how = self.dispatch_how(&args[0], &[])?;
            let how_is_class_like = matches!(
                how.view(),
                ValueView::Instance { class_name, .. }
                    if crate::sym_in!(class_name, "Metamodel::ClassHOW" | "Metamodel::GrammarHOW")
            );
            if !how_is_class_like {
                let name = self.mop_receiver_owner(&args[0]);
                return Err(RuntimeError::meta_method_not_found("trusts", &name));
            }
            let name = self.mop_receiver_owner(&args[0]);
            let trusted = self
                .types.registry()
                .class_trusts
                .get(&name)
                .cloned()
                .unwrap_or_default();
            let types = trusted
                .iter()
                .map(|t| {
                    let canonical = self.resolve_private_class_name(&name, t);
                    Value::package(Symbol::intern(&canonical))
                })
                .collect::<Vec<_>>();
            Ok(Value::array(types))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_name(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            if let ValueView::Mixin(inner, mixins) = args[0].view() {
                // Same composition-keyed shared node as `set_name`
                // (ADR-0060): a rename made via `.WHAT.^set_name(...)`
                // or directly on the instance is visible here either way.
                // A role-mixed value (`5 but Foo::Bar`, `$x does R`) not
                // renamed reports its base type with a `+{Role,...}` suffix,
                // e.g. `Int+{Foo::Bar}`: `what_type_name` builds this from
                // the recorded role keys; `value_type_name` (a
                // `&'static str`) cannot.
                let name = self.mixin_instance_type_name(&args[0], inner, mixins)?;
                return Ok(Value::str(name));
            }
            if matches!(args[0].view(), ValueView::CustomType(_)) {
                // Same `$type.HOW.name($type)` resolution the `.^name`
                // fast path performs -- one definition, not two.
                return self.dispatch_caret_name(&args[0]);
            }
            let name = match args[0].view() {
                ValueView::Package(name) => self
                    .types
                    .type_metadata
                    .get(name.as_str())
                    .and_then(|m| m.get("__set_name__"))
                    .map(Value::to_string_value)
                    .unwrap_or_else(|| {
                        crate::value::user_facing_type_name(name.as_str()).to_string()
                    }),
                ValueView::Instance { class_name, .. } => self
                    .types
                    .type_metadata
                    .get(class_name.as_str())
                    .and_then(|m| m.get("__set_name__"))
                    .map(Value::to_string_value)
                    .unwrap_or_else(|| {
                        crate::value::user_facing_type_name(class_name.as_str()).to_string()
                    }),
                ValueView::ParametricRole {
                    base_name,
                    type_args,
                } => {
                    crate::value::parametric_role_display_name(base_name.as_str(), type_args)
                }
                // A concrete builtin value (`5`, `"x"`, `%h`, ...): honor
                // a process-wide rename of its type via
                // `Hash.^set_name(...)` etc. — see
                // `Interpreter::builtin_display_name`, the same helper
                // `dispatch_caret_name`'s equivalent fallback uses.
                _ => {
                    let owner = self.dispatch_owner_name(&args[0]);
                    // A value of a lexical enum: its type's name as written.
                    let shown = self.types.builtin_display_name(owner);
                    crate::value::user_facing_type_name(&shown).into_owned()
                }
            };
            Ok(Value::str(name))
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_array_type(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            // A type that recorded one (`is array_type(T)`, a composed
            // role's trait -- a mixin's included --, `.^set_array_type`)
            // answers it.
            if let Some(recorded) = self.type_array_type(&args[0])? {
                return Ok(recorded);
            }
            // The element type of a native array-ish container. Derived from
            // the same name `.^name` reports — `dispatch_caret_name`, which
            // is where a `CArray[int32]` / `array[uint8]` gets its
            // parameterised spelling from the container metadata — so the
            // two can never disagree. `NativeHelpers::Blob` asks every
            // container it is handed for this and feeds the answer to
            // `nativesizeof` and `nativecast(Pointer[T], …)`.
            let name = self.dispatch_caret_name(&args[0])?.to_string_value();
            Ok(Value::package(crate::symbol::Symbol::intern(
                array_element_type_name(&name),
            )))
    }

        // Cost: O(1).
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_set_array_type(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let owner = self.mop_receiver_owner(&args[0]);
            self.types.set_array_type(&owner, args[1].clone());
            Ok(Value::NIL)
    }

    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_shortname(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let full = self
                .dispatch_classhow_method("name", vec![args[0].clone()])?
                .to_string_value();
            Ok(Value::str(shorten_type_name(&full)))
    }

        // `S.^refinement`: the `where` predicate as a callable; `Mu` for a
        // subset without one. `UInt` is a builtin, not in the registry.
        // Cost: O(1) for a declared subset.
    // Cost: O(m), m = the members (methods, attributes, parents) of the type the call reads.
    pub(crate) fn mop_refinement(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
            let name = self.mop_receiver_owner(&args[0]);
            if name == "UInt" {
                return Ok(uint_refinement());
            }
            let Some(def) = self.types.registry().subsets.get(&name).cloned() else {
                let how = self.dispatch_how(&args[0], &[])?;
                let how_name = match how.view() {
                    ValueView::Instance { class_name, .. } => class_name.resolve(),
                    _ => "Mu".to_string(),
                };
                return Err(crate::runtime::did_you_mean::method_not_found(
                    "refinement",
                    &how_name,
                ));
            };
            Ok(def
                .refinement
                .clone()
                .unwrap_or_else(|| Value::package(crate::sym!("Mu"))))
    }
}

/// `UInt.^refinement`: the block `{ $_ >= 0 }`. A built-in subset has no
/// declaration to take it from.
// Cost: O(1) after the first call.
fn uint_refinement() -> Value {
    let body = vec![crate::ast::Stmt::Expr(crate::ast::Expr::Binary {
        left: Box::new(crate::ast::Expr::Var("_".to_string())),
        op: crate::token_kind::TokenKind::Gte,
        right: Box::new(crate::ast::Expr::Literal(crate::ast::Literal::from(Value::int(0)))),
        form: crate::ast::BinaryForm::Infix,
    })];
    let chunk = crate::runtime::synthesized_closure_code("refinement:UInt", &[], &[], &body);
    let block = Value::make_sub_compiled(
        crate::sym!(""),
        Vec::<String>::new(),
        Vec::<crate::ast::ParamDef>::new(),
        body,
        crate::env::Env::new(),
        chunk,
    );
    let ValueView::Sub(data) = block.view() else {
        return block;
    };
    let mut data = (**data).clone();
    data.package = crate::sym!("GLOBAL");
    data.is_bare_block = true;
    Value::sub_value(crate::gc::Gc::new(data))
}

impl crate::runtime::type_state::TypeState {
    /// Whether `rw` applies to these arguments (the arm's own guard).
    // Cost: O(1).
    pub(crate) fn mop_rw_applies(&self, args: &[Value]) -> bool {
        !self.is_role_reference_value(&args[0])
    }
}
