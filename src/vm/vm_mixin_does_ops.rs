//! Mixin (`but`/`does`) and `isa` ops.
use super::*;
use crate::meta_ns::MetaNs;
use crate::value::ValueMap;

impl Interpreter {
    // Cost: O(m) + role composition, m = keys of an existing mixin map (cloned);
    // a role path adds the drain of any by-name caller write its
    // `submethod TWEAK`/`BUILD` recorded (O(1) when none).
    //
    // `tuple`: the right operand is a literal list, whose elements compose.
    pub(super) fn exec_but_mixin_op(
        &mut self,
        code: &CompiledCode,
        tuple: bool,
    ) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        // `(role :: { ... })` on the RHS is the individual parametric role, not
        // the group; composition is group-keyed throughout, so narrow it back.
        let right = self.types.normalize_role_type_object(&right);
        let written = right.clone();
        let right = self.enums_as_roles(right)?;
        let left = self.stack.pop().unwrap();
        let left = self.fetch_operand_proxy(left)?;
        self.reify_hyper_stage(&left)?;
        // `$code but R` mixes into a closure clone of `$code`, as rakudo's
        // `.clone.^mixin` does: the result has its own `state` variables and
        // its own `FIRST` flag (ParaSeq mixes its mapper role into the user's
        // block this way, and expects the block's `FIRST` to fire again).
        let left = match left.view() {
            ValueView::Sub(data) => crate::builtins::method_table::code::closure_clone(&data),
            _ => left,
        };
        if tuple {
            let members = self.mixin_members(&right);
            let composed = self.but_role_set(code, left, members)?;
            self.stack.push(composed);
            return Ok(());
        }
        self.refuse_but_initializer(&left, &written)?;
        // `$obj but R` runs role R's `submethod TWEAK`/`BUILD` via the interpreter,
        // which can mutate a captured-outer caller lexical (`my $invoked; role R
        // { submethod TWEAK { $invoked = True } }`). A captured-and-mutated
        // lexical is a shared cell the caller's slot observes directly; a by-name
        // write recorded for this frame is drained after composition (below), as
        // an ordinary method call drains it.
        // `but` composing a role or another type into a type-object invocant is
        // illegal (no instance); mixing a concrete value (`Method but True`) is
        // allowed, so this only guards the role / type-object-RHS branches.
        let left_type_object = self.types.does_invocant_type_object(&left);
        // `but` and `does` compose the same set of RHS role spellings, so both
        // ask the same oracle. This used to be a hand-rolled `has_role` match
        // that knew only about *registered* roles and only about three of the
        // spellings, so `%h but Associative[Int,Int]` (a built-in parametric
        // role, no `RoleDef`, and a bracketed type-object spelling) fell all the
        // way through to `mixin_not_composable_error`.
        // `obj but R` on an instance is rakudo's `obj.clone.does(R)`: a copy
        // reblessed into the mixin type `C+{R}`, with a parametric role's
        // defaults bound and its `TWEAK` run like an in-place `does` (#17765).
        // A user `specialize` (a trait handler mixed a meta-role into the
        // role's HOW) adds methods to that type. The original is untouched.
        if let Some(reblessed) = self.but_rebless_copy(&left, &right)? {
            self.apply_pending_caller_var_writeback(code);
            self.stack.push(reblessed);
            return Ok(());
        }
        // An iterator over elements that are all there carries its own place
        // in them, which the copy goes on from by itself.
        let left = match left.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Iterator")
                && attributes.contains_key("items")
                && !attributes.contains_key("lazy_source") =>
            {
                Value::make_instance(class_name, attributes.as_map().clone())
            }
            _ => left,
        };
        self.check_role_alone(&left, &right)?;
        if matches!(left.view(), ValueView::Package(_))
            && self.is_role_application(&right)
            && let Some((role_name, ..)) = self.extract_role_application(&right)
        {
            if let ValueView::Package(base) = left.view()
                && !self.types.registry().classes.contains_key(base.as_str())
                && !self.types.is_role_type_name(base.as_str())
            {
                // A native type (`Metamodel::ClassHOW`) has no registered
                // class to specialize the role onto: the role HOW's
                // `specialize` still sees the type object.
                if self.types.role_has_attribute_trait_hooks(&role_name) {
                    self.apply_pending_role_attribute_traits_standalone(&role_name)?;
                    self.call_role_how_specialize(&role_name, &role_name, left.clone())?;
                }
            } else {
                // A `but` on a class type object creates its mixin class at
                // composition time, just as `.^mixin` does. Grammar parsing
                // needs that class's role methods
                // even when the role has no attribute trait hooks.
                self.ensure_type_object_mixin_class(&left, std::slice::from_ref(&right))?;
            }
        }
        // `@a but R` is `@a.clone.does(R)`: a fresh node that carries the
        // composition, so the copy's elements are its own (ADR-20967).
        let role_composed = self.is_role_application(&right).then(|| {
            let rhs = right.clone();
            self.but_on_aggregate(&left, |this, view| {
                loan_env!(this, eval_does_values(view, rhs))
            })
            .unwrap_or_else(|| loan_env!(self, eval_does_values(left.clone(), right.clone())))
        });
        if let Some(composed) = role_composed {
            // A role type object invocant has a ParametricRoleGroupHOW with no
            // `mixin` metamethod (X::Method::NotFound). A *class* type object
            // (builtin or user, incl. parametric like Array[Int]) is fine:
            // `Int but R` creates the mixin type object `Int+{R}`.
            if let Some(tn) = &left_type_object
                && self.types.is_role_type_name(tn)
            {
                return Err(self.but_on_type_object_error(tn));
            }
            let composed = composed?;
            // Drain a captured-outer write made by the role's `submethod
            // TWEAK`/`BUILD` into the caller's slots.
            self.apply_pending_caller_var_writeback(code);
            self.stack.push(composed);
            return Ok(());
        }
        // A type object / class (not a role) on the RHS: into a type-object
        // invocant it is X::Does::TypeObject; otherwise not composable.
        if matches!(right.view(), ValueView::Package(_)) {
            if let Some(tn) = &left_type_object {
                return Err(self.but_on_type_object_error(tn));
            }
            return Err(mixin_not_composable_error(&left, &right));
        }
        let result = Self::apply_but_mixin(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `obj but R` for an instance: rebless a copy of `obj` into the mixin
    /// class `C+{R}` (`None` when `left` is no instance, `right` is no role
    /// application, or `does_rebless_instance` keeps the wrapper path for
    /// them -- a built-in class or role with no registry entry, an internal
    /// descriptor object).
    // Cost: O(a) to copy the attributes, a = attributes of `left`, plus the
    // role composition.
    fn but_rebless_copy(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = left.view()
        else {
            return Ok(None);
        };
        let Some(application) = self.extract_role_application(right) else {
            return Ok(None);
        };
        let copy = Value::make_instance(class_name, attributes.as_map().clone());
        self.does_rebless_instance(&copy, &[application])
    }

    /// `left but (A, B, "x")`: the elements of a literal list are the members
    /// of one composition (`Int+{A,B,<anon|1>}`).
    // Cost: the role compositions, plus the drain of a by-name caller write a
    // `submethod BUILD`/`TWEAK` recorded (O(1) when none).
    fn but_role_set(
        &mut self,
        code: &CompiledCode,
        left: Value,
        members: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let left_type_object = self.types.does_invocant_type_object(&left);
        let has_role = members.iter().any(|m| self.is_role_application(m));
        if has_role
            && let Some(tn) = &left_type_object
            && self.types.is_role_type_name(tn)
        {
            return Err(self.but_on_type_object_error(tn));
        }
        self.refuse_type_members(&left, left_type_object.as_deref(), "but", &members)?;
        let composed = if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = left.view()
            && members.iter().all(|m| self.is_role_application(m))
        {
            let copy = Value::make_instance(class_name, attributes.as_map().clone());
            self.eval_does_values_list_mutating(copy, &members)?
        } else {
            self.ensure_type_object_mixin_class(&left, &members)?;
            match self.but_on_aggregate(&left, |this, view| {
                loan_env!(this, eval_does_values_list(view, &members))
            }) {
                Some(composed) => composed?,
                None => loan_env!(self, eval_does_values_list(left, &members))?,
            }
        };
        self.apply_pending_caller_var_writeback(code);
        Ok(composed)
    }

    /// A class among the members of a mixin list is not composable.
    fn refuse_type_members(
        &self,
        left: &Value,
        left_type_object: Option<&str>,
        op: &str,
        members: &[Value],
    ) -> Result<(), RuntimeError> {
        for member in members {
            if matches!(member.view(), ValueView::Package(_)) && !self.is_role_application(member) {
                return Err(match left_type_object {
                    Some(tn) if op == "but" => self.but_on_type_object_error(tn),
                    Some(tn) => does_type_object_error(op, tn),
                    None => mixin_not_composable_error(left, member),
                });
            }
        }
        Ok(())
    }

    /// The members of the literal list on the right of a mixin operator.
    // Cost: O(m), m = the members.
    fn mixin_members(&self, right: &Value) -> Vec<Value> {
        match right.view() {
            ValueView::Array(items, _) => items
                .iter()
                .map(|item| {
                    self.types
                        .normalize_role_type_object(&item.clone().deref_container())
                })
                .collect(),
            _ => vec![self.types.normalize_role_type_object(right)],
        }
    }

    /// Apply a `but`-style mixin: wrap the left value with the right value
    /// keyed by its type name.
    pub(crate) fn apply_but_mixin(left: Value, right: Value) -> Result<Value, RuntimeError> {
        Ok(apply_value_mixin(left, right, None))
    }

    pub(super) fn exec_isa_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let type_name = right.to_string_value();
        let result = left.isa_check(&type_name);
        self.stack.push(Value::truth(result));
    }

    /// Error for `but` applied to a *type object* invocant. A role type object
    /// (e.g. `Callable but role {...}`) carries a `ParametricRoleGroupHOW`, which
    /// has no `mixin` metamethod, so raku reports X::Method::NotFound. A non-role
    /// type object cannot be mixed into either (no instance) — that path stays
    /// X::Does::TypeObject.
    fn but_on_type_object_error(&self, type_name: &str) -> RuntimeError {
        if self.types.is_role_type_name(type_name) {
            return crate::runtime::did_you_mean::method_not_found(
                "mixin",
                "Metamodel::ParametricRoleGroupHOW",
            );
        }
        does_type_object_error("but", type_name)
    }

    // `pub(super)` (rather than private) so `vm_trait_mod_does_ops`'s
    // `trait_mod:<does>` native helper can reuse the same mixin logic the
    // `does` operator uses, instead of duplicating it.
    pub(super) fn vm_does_values(
        &mut self,
        left: Value,
        right: Value,
        tuple: bool,
    ) -> Result<Value, RuntimeError> {
        // `@a.VAR does R`
        let left = self.aggregate_of_reflection(&left).unwrap_or(left);
        // `(role :: { ... })` on the RHS is the individual parametric role, not
        // the group; composition is group-keyed throughout, so narrow it back.
        let right = self.types.normalize_role_type_object(&right);
        let right = self.enums_as_roles(right)?;
        // `does`/`but` on a type-object invocant (undefined scalars are stored
        // as Nil and act as the `Any` type object) is illegal *when composing a
        // role or another type* — there is no instance to compose into. Mixing a
        // *concrete value* (e.g. `Method but True`) is still allowed, so this
        // check guards only the role / type-object-RHS branches below.
        let left_type_object = self.types.does_invocant_type_object(&left);
        // `$obj does (RoleA, RoleB, "x")`: the members compose as one set.
        if tuple {
            let members = self.mixin_members(&right);
            if let Some(tn) = &left_type_object
                && members.iter().any(|m| self.is_role_application(m))
            {
                return Err(does_type_object_error("does", tn));
            }
            if members.len() != 1 || !self.is_role_application(&members[0]) {
                refuse_does_on_immutable(&left)?;
            }
            self.refuse_type_members(&left, left_type_object.as_deref(), "does", &members)?;
            return loan_env!(self, eval_does_values_list_mutating(left, &members));
        }
        // Check if the RHS is a role that needs to be composed onto the value.
        // If so, delegate to the interpreter which manages role state.
        if self.is_role_application(&right) {
            if let Some(tn) = &left_type_object {
                return Err(super::vm_but_refusals::does_type_object_role_error(tn, &right));
            }
            return loan_env!(self, eval_does_values_mutating(left, right));
        }
        if !matches!(right.view(), ValueView::Package(_)) {
            refuse_does_on_immutable(&left)?;
        }
        // When the RHS is an enum value, `does` acts as a mixin (like `but`).
        if matches!(right.view(), ValueView::Enum { .. }) {
            return Self::apply_but_mixin(left, right);
        }
        // When the RHS is a concrete value (Str, Int, Bool, etc.), `does` acts
        // as a mutating mixin — it overrides the corresponding type method.
        // For example, `$o does "modded"` makes `$o.Str` return "modded".
        if matches!(
            right.view(),
            ValueView::Str(_)
                | ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
        ) {
            return Self::apply_but_mixin(left, right);
        }
        // A list held in a variable is a value: it mixes in a `List`/`Array`
        // method.
        if matches!(right.view(), ValueView::Array(..) | ValueView::Seq(_)) {
            return Self::apply_but_mixin(left, right);
        }
        // When the RHS is an Instance, mix it in so that calling .$ClassName
        // on the result returns that instance.
        if matches!(right.view(), ValueView::Instance { .. }) {
            return Self::apply_but_mixin(left, right);
        }
        // A type object / class (not a role) on the RHS: `(my $foo) does Int`
        // mixes into a type-object invocant (X::Does::TypeObject); otherwise the
        // type itself is not composable (`5 does Int`, `obj does SomeClass`).
        if matches!(right.view(), ValueView::Package(_)) {
            if let Some(tn) = &left_type_object {
                return Err(does_type_object_error("does", tn));
            }
            return Err(mixin_not_composable_error(&left, &right));
        }
        // Pure check: does the value conform to the named role/type?
        let role_name = right.to_string_value();
        Ok(Value::truth(left.does_check(&role_name)))
    }

    // Cost: role composition, plus the drain of any by-name caller write a
    // `submethod BUILD`/`TWEAK` recorded (O(1) when none).
    pub(super) fn exec_does_op(
        &mut self,
        code: &CompiledCode,
        tuple: bool,
    ) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let right = self.enums_as_roles(right)?;
        let left = self.stack.pop().unwrap();
        self.reify_hyper_stage(&left)?;
        // A `submethod BUILD`/`TWEAK` run by the composition reads and writes
        // its free variables the way any method body does: a captured lexical
        // is mirrored to env on every store (or shared as a cell), so no
        // whole-frame locals -> env broadcast is needed first, and a by-name
        // caller write it records is drained below (see exec_but_mixin_op).
        // `does` on a first-class container (`$obj.attr.VAR does Role`): compose
        // onto the inner value and store the mixin back *through* the cell, so
        // every alias of the container (the attribute slot, a `:=`-bound var)
        // observes the mixin. The expression yields the container itself, so a
        // chained `.name` read/write keeps the container identity.
        let left = self
            .types
            .attribute_container_descriptor(&left)
            .unwrap_or(left);
        let left = match left.view() {
            ValueView::ContainerRef(cell) | ValueView::ContainerView(cell) => {
                match self.trait_variable_reflection(&left)? {
                    // Composed onto the variable's reflection below.
                    Some(reflection) => reflection,
                    None => {
                        let result = self.vm_does_values(cell.load(), right, tuple)?;
                        cell.store(result);
                        self.stack.push(left);
                        return Ok(());
                    }
                }
            }
            _ => left,
        };
        // `$a.container.VAR does Role(...)` inside a custom `trait_mod:<is>`:
        // record the role mixin against the owning attribute so construction
        // applies it to each instance's attribute value.
        let attr_container = attr_container_target(&left);
        let attr_trait = attribute_trait_target(&left);
        let result = self.vm_does_values(left, right, tuple)?;
        if let Some((owner, attr_name)) = attr_container {
            self.types
                .record_attr_container_mixin(&owner, &attr_name, &result);
        }
        if let Some((owner, attr_name)) = attr_trait
            && crate::value::attribute_class::is_composed_meta_object(&result)
        {
            self.types
                .registry_mut()
                .class_attribute_trait_objects
                .insert((owner, attr_name), result.clone());
        }
        // BUILD submethods may have modified closure variables: drain the
        // recorded captured-outer writes into the caller's slots.
        self.apply_pending_caller_var_writeback(code);
        // Capture Mixin value for trait_mod writeback (same as DoesVar path).
        // `apply_attribute_traits` reads this to invoke a `compose` hook the
        // mixed-in role may define (`will lazy { ... }`'s mechanism), on
        // WHICHEVER `does` happened last in the handler -- deliberately not
        // scoped to a particular target, since a compose hook can live on a
        // role mixed into `$attr` OR into `$class.HOW` (AttrX::Lazy mixes
        // into both: `$attr does LazyAttribute; ... $class.HOW does
        // LazyAttributeContainerHOW`, and it's the HOW-mixin's `compose` that
        // installs the lazy accessor). See `apply_attribute_traits` for the
        // other half: it must NOT assume this value is $attr's own mixin.
        if crate::value::attribute_class::is_composed_meta_object(&result)
            && self.types.trait_capture.key.is_some()
        {
            let bound = Self::composed_aggregate_node_value(&result);
            self.types.trait_capture.value = Some(bound.unwrap_or_else(|| result.clone()));
            // Separately: capture this specific `does`'s result as the
            // ATTRIBUTE's own value only when it is not itself a `$class.HOW`
            // mixin (see `TraitWritebackCapture::attr_value`'s doc comment).
            if Self::how_target_from_value(&result).is_none() {
                self.types.trait_capture.attr_value = Some(result.clone());
            }
        }
        self.stack.push(result);
        Ok(())
    }
}

/// The method a value mixes in: `True but [1, 2]` answers `.Array`.
pub(crate) fn value_mixin_method(val: &Value) -> String {
    match val.view() {
        ValueView::Array(_, kind) if kind.is_real_array() => "Array".to_string(),
        ValueView::Array(..) | ValueView::Seq(_) => "List".to_string(),
        ValueView::Bool(_) => "Bool".to_string(),
        ValueView::Int(_) | ValueView::BigInt(_) => "Int".to_string(),
        ValueView::Num(_) => "Num".to_string(),
        ValueView::Str(_) => "Str".to_string(),
        ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..) => "Rat".to_string(),
        ValueView::Complex(..) => "Complex".to_string(),
        ValueView::Package(name) => mixin_method_name(name.resolve()),
        ValueView::Enum { enum_type, .. } => mixin_method_name(enum_type.resolve()),
        ValueView::Instance { class_name, .. } => mixin_method_name(class_name.resolve()),
        _ => "Any".to_string(),
    }
}

/// The method a value mixin answers to: its type's name as the program
/// wrote it. A lexical type (`my class Bars`) is stored as `Bars\0<id>`,
/// and `$o does Bars.new` adds a `.Bars` method, not one under that key.
// Cost: O(|name|).
fn mixin_method_name(name: String) -> String {
    if name.contains('\u{0}') {
        crate::value::user_facing_type_name(&name).into_owned()
    } else {
        name
    }
}

/// Apply a single mixin with the given type name.
///
/// raku models `$obj but <some value>` as composing a fresh *anonymous
/// role* that supplies one method named after the value's type, so
/// `(1 but "hi").^name` is `Int+{<anon|1>}` — it is emphatically NOT the
/// `IntStr` allomorph, and `1 but "hi" ~~ Str` is `False` (whereas
/// `<42> ~~ Str` is `True`). mutsu keeps the flat `{type_name => value}`
/// override map as the *mechanism* (that is what makes `.Str` answer
/// "hi"), but records the composition alongside it so identity and display
/// follow raku:
///
/// A single `__mutsu_value_mixin__` key holds the minted anonymous-role
/// name. It does double duty: it names the composition for display
/// (`role_mixin_suffix_excluding` renders it as `<anon|N>`), and its mere
/// presence distinguishes this map from a *genuine* allomorph (`<42>`,
/// `val("42")`), which is built directly by `Value::mixin` and must keep
/// reporting `IntStr` and doing `Str`. Deliberately NOT spelled as a
/// `__mutsu_role__` marker: those drive real role-method lookup, role-body
/// composition, and several `.clone`/dispatch gates, none of which apply to
/// a role that has no declaration behind it.
///
/// `group` is the application the value is composed in (one `but (A, "x")`);
/// `None` makes the value its own.
pub(crate) fn apply_value_mixin(left: Value, right: Value, group: Option<i64>) -> Value {
    let mut mixins = match left.view() {
        ValueView::Mixin(inner, existing_mixins) => {
            let mut mixins = (**existing_mixins).clone();
            if crate::value::types::allomorph_type_name(inner, existing_mixins).is_some()
                && let Some(text) = crate::value::types::allomorph_text(existing_mixins)
            {
                mixins.insert(
                    crate::value::types::ALLOMORPH_TEXT_KEY.to_string(),
                    text.clone(),
                );
            }
            mixins
        }
        _ => ValueMap::default().into(),
    };
    mixins.insert(value_mixin_method(&right), right);
    let anon = crate::parser::next_anon_role_name();
    // The flag half: its PRESENCE is what says "value mixin, not
    // allomorph", which `allomorph_type_name` and the two type-match
    // gates read. It still carries the latest name, so two separately-built
    // `1 but "x"` values stay non-identical.
    mixins.insert(
        crate::value::types::VALUE_MIXIN_MARKER.to_string(),
        Value::str(anon.clone()),
    );
    // The per-application half: one key per composed anonymous role, with
    // the same order/group stamps a named role carries, so two of them
    // coexist (`(1 but "x") but "y"` is `Int+{<anon|1>}+{<anon|2>}`) and
    // interleave with the named ones (`(1 but "x") but A` is
    // `Int+{<anon|1>}+{A}`). A lone `but` is its own application, so its
    // group id is the sequence stamp itself.
    let seq = crate::value::next_instance_id() as i64;
    mixins.insert(
        format!("{}{anon}", crate::value::types::ANON_ROLE_MARKER_PREFIX),
        Value::TRUE,
    );
    mixins.insert(MetaNs::RoleSeq.owned_key_for_str(&anon), Value::int(seq));
    mixins.insert(
        MetaNs::RoleGroup.owned_key_for_str(&anon),
        Value::int(group.unwrap_or(seq)),
    );
    match left.view() {
        ValueView::Mixin(inner, _) => Value::mixin_with_state(inner.as_ref().clone(), mixins),
        _ => Value::mixin_with_state(left, mixins),
    }
}

/// `does` with anything but one role on an `Int` or a `Str`: rakudo has a
/// candidate of the operator that sends the program to `but`.
// Cost: O(d), d = nested mixins, and the message when it refuses.
fn refuse_does_on_immutable(left: &Value) -> Result<(), RuntimeError> {
    let mut value = left.clone();
    loop {
        value = match value.view() {
            ValueView::Mixin(inner, _) => inner.as_ref().clone(),
            ValueView::Enum { value, .. } => value.to_value(),
            _ => break,
        };
    }
    let named = match value.view() {
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => "an Int",
        ValueView::Str(_) => "a Str",
        _ => return Ok(()),
    };
    Err(RuntimeError::new(format!(
        "Cannot use 'does' operator on {named}, did you mean 'but'?"
    )))
}

/// `does`/`but` used with a type object as the invocant is illegal —
/// there is no instance to mix into (`Bool does role {...}`,
/// `(my $x) does Int`).
pub(super) fn does_type_object_error(op: &str, type_name: &str) -> RuntimeError {
    let msg = format!(
        "Cannot use '{}' operator on a type object {}.",
        op, type_name
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("typename".to_string(), Value::str(type_name.to_string()));
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Does::TypeObject"),
        attrs,
    )));
    err
}

/// Mixing a non-composable type (a class or type object, not a role or a
/// concrete value) into an object is illegal (`5 does Int`, `obj does NC`).
/// `target` is the object being mixed into, `rolish` the offending type.
pub(super) fn mixin_not_composable_error(target: &Value, rolish: &Value) -> RuntimeError {
    // Raku names the offending type by its bare name (`B`), not the type
    // object's gist (`(B)`), so use the type name for a Package/type object.
    let mixin_type = match rolish.view() {
        ValueView::Package(_) => crate::value::types::what_type_name(rolish),
        _ => rolish.to_string_value(),
    };
    let into_type = crate::value::types::what_type_name(target);
    let msg = format!(
        "Cannot mix in non-composable type {} into object of type {}",
        mixin_type, into_type
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("target".to_string(), target.clone());
    attrs.insert("rolish".to_string(), rolish.clone());
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Mixin::NotComposable"),
        attrs,
    )));
    err
}

/// Interpreter-native `does` check. Inlines the pure `does_check` path and
/// only falls back to the interpreter for actual role composition.
/// If `value` is the descriptor of an attribute's container
/// (`attribute_container_descriptor`, tagged with
/// `__mutsu_attr_container_owner`), return
/// its `(owner, attr_name)` so a `does` applied to it can be recorded.
fn attr_container_target(value: &Value) -> Option<(String, String)> {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return None;
    };
    let map = attributes.as_map();
    let owner = map.get("__mutsu_attr_container_owner")?.to_string_value();
    let attr = map.get("__mutsu_attr_container_name")?.to_string_value();
    if owner.is_empty() || attr.is_empty() {
        return None;
    }
    Some((owner, attr))
}

/// Return the declaring class and attribute name for an Attribute meta
/// object. Runtime attribute traits (for example JSON::Marshal's
/// `marshalled-by`) apply `does` directly to this object; preserve the
/// resulting mixin so later `.^attributes` calls see its trait metadata.
pub(super) fn attribute_trait_target(value: &Value) -> Option<(String, String)> {
    if let ValueView::Mixin(inner, _) = value.view() {
        return attribute_trait_target(inner);
    }
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
    else {
        return None;
    };
    if !crate::value::attribute_class::is_attribute_class(class_name) {
        return None;
    }
    let map = attributes.as_map();
    let owner = crate::value::attribute_class::attr_owner_key(map.get("__mutsu_attr_owner")?);
    let attr = map.get("__mutsu_attr_name")?.to_string_value();
    if owner.is_empty() || attr.is_empty() {
        return None;
    }
    Some((owner, attr))
}

impl crate::runtime::type_state::TypeState {
    /// If `left` is a *built-in* type object, return its type name. Mixing a
    /// role into such an object via `does`/`but` is illegal (X::Does::TypeObject)
    /// because there is no instance to compose into. A *user-defined* class type
    /// object (including an anonymous `class {}`) may have a role mixed in —
    /// that creates a new anonymous subtype — so it is excluded here. Undefined
    /// scalars are stored as `Nil` and act as the `Any` type object.
    fn does_invocant_type_object(&self, left: &Value) -> Option<String> {
        match left.view() {
            ValueView::Nil => Some("Any".to_string()),
            ValueView::Package(name) => {
                let n = name.resolve();
                // `Any`/`Mu` sit in the class registry but are the
                // undefined-scalar type objects — an uninitialized `my $x`
                // holds the Any type object (PLAN 8.5 step 3), and
                // `(my $x) does Int` must stay X::Does::TypeObject exactly
                // like the old Nil seed did via the arm above.
                if n != "Any" && n != "Mu" && self.has_class(&n) {
                    None
                } else {
                    Some(n)
                }
            }
            _ => None,
        }
    }

    /// Record the role-mixin overrides produced by `$attr.container.VAR does
    /// Role(...)` so instance construction mixes the role into the attribute's
    /// value (see `apply_attribute_does_role_mixins`).
    fn record_attr_container_mixin(&mut self, owner: &str, attr: &str, result: &Value) {
        let ValueView::Mixin(_, overrides) = result.view() else {
            return;
        };
        // Drop the sentinel descriptor's own tag keys; keep only the role/
        // attribute mixin keys that apply to a real attribute value.
        let mut clean: rustc_hash::FxHashMap<String, Value> = overrides
            .iter()
            .filter(|(k, _)| !k.starts_with("__mutsu_attr_container_"))
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect();
        clean.insert(
            super::vm_type_object_attributes::CONTAINER_ROLES.to_string(),
            Value::TRUE,
        );
        self.registry_mut()
            .class_attribute_container_mixins
            .entry((owner.to_string(), attr.to_string()))
            .or_default()
            .push(clean);
    }
}
