//! `has $.x = <default>` initializers relative to `submethod BUILD`.
//!
//! Raku runs a user `BUILD` **first** and only then applies each attribute
//! initializer, and only to attributes `BUILD` did not set. Two things follow,
//! both observable: an initializer that reads a sibling attribute sees the
//! value `BUILD` gave it, and an initializer with a side effect does not run at
//! all when `BUILD` set the attribute.
//!
//! mutsu implements that with a *seed-and-defer* pass. A class with a BUILD
//! phase seeds every not-provided attribute that has an initializer with the
//! same value an initializer-less attribute would get (its nominal type object
//! / native zero / empty container), records the initializer as deferred, runs
//! BUILD against the real instance, and only then applies each deferred
//! initializer — skipping the ones BUILD touched.
//!
//! "BUILD touched it" is two conditions, because rakudo's marker (a null
//! attribute slot) has no equivalent here:
//!
//! 1. an assignment reached the instance's shared cell — recorded by
//!    [`crate::runtime::type_state::TypeState::record_build_attr_write`] into the frame
//!    pushed here. This is what makes an explicit `$!x = Any` (and a
//!    `BUILD(:$!x)` attributive parameter that was never passed) suppress the
//!    initializer, exactly like rakudo;
//! 2. the slot no longer holds its seed — which catches an in-place container
//!    mutation such as `@!xs.push(9)`, whose vivification rakudo also treats as
//!    "set" (`has @.xs = 1,2,3` + that push yields `[9]`, not `[1,2,3,9]`).

use std::collections::HashSet;

use super::{Interpreter, RuntimeError};
use super::registration_role_arguments::RoleArguments;
use crate::opcode::DeclTraitArg;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::{AttrMap, Value, ValueView};

/// Where an attribute initializer has to be evaluated: the scope the
/// declaration was WRITTEN in, not the scope of whatever class is being
/// constructed. The two differ whenever the declaration is inherited or
/// composed -- a subclass in another compunit constructs an attribute whose
/// default names a type only the declaring class ever imported (#8842).
#[derive(Clone, Copy)]
pub(crate) struct AttrDeclScope<'a> {
    /// The attribute, whose container is the default's `$_`: its name and its
    /// sigil.
    pub(crate) attribute: (&'a str, char),
    /// Lexicals captured where a role attribute default was declared.
    pub(crate) env: Option<&'a crate::env_capture_view::CapturedScope>,
    /// Compunit whose imports were visible at the declaration.
    pub(crate) unit: Option<Symbol>,
    /// The class or role body the declaration appears in.
    pub(crate) package: Option<&'a str>,
    /// The parameters of the declaring role.
    pub(crate) role: Option<&'a super::registration_role_arguments::RoleArguments>,
}

impl<'a> AttrDeclScope<'a> {
    /// The scope one registered attribute declaration carries.
    pub(crate) fn of(attr: &'a crate::runtime::ClassAttributeDef) -> Self {
        Self {
            attribute: (&attr.name, attr.sigil),
            env: attr.captured_env.as_ref(),
            unit: attr.captured_unit,
            package: attr.declaring_package.map(|p| p.as_str()),
            role: attr.role_param_bindings.as_ref(),
        }
    }
}

/// An attribute whose initializer was postponed until after the BUILD phase.
#[derive(Clone)]
pub(crate) struct DeferredAttrDefault {
    pub(crate) name: String,
    pub(crate) sigil: char,
    /// The `has $.x = <expr>` initializer, when the attribute has one.
    pub(crate) default: Option<DeclTraitArg>,
    /// Lexicals captured where a role-composed attribute default was declared.
    pub(crate) captured_env: Option<crate::env_capture_view::CapturedScope>,
    /// Compunit whose imports were visible where that default was declared.
    pub(crate) captured_unit: Option<crate::symbol::Symbol>,
    /// The class or role body that default was declared in (#8842).
    pub(crate) declaring_package: Option<Symbol>,
    /// The parameters of the role that declares it.
    pub(crate) role_param_bindings: Option<super::registration_role_arguments::RoleArguments>,
    /// An `is built(&code)` override, which takes precedence over `default`.
    pub(crate) build_override: Option<Value>,
    /// The value the slot was seeded with; the slot still holding it is half of
    /// the "BUILD left this alone" test (see the module docs).
    pub(crate) seed: Value,
    /// `default` is the parser's synthesized type-object default
    /// (`ClassAttributeDef::default_is_seed`), so applying it leaves the slot
    /// seeded.
    pub(crate) default_is_seed: bool,
    /// `default` is the value of `is default(...)`
    /// (`ClassAttributeDef::default_is_trait`).
    pub(crate) default_is_trait: bool,
    /// The attribute's index in the constructing class's `NativeCtorPlan`
    /// (`class_attrs` order), when construction works from that plan: a seed
    /// default is then read from, and memoized into, `seed_defaults` instead
    /// of being evaluated again (see `apply_post_build_attr_defaults`).
    pub(crate) plan_index: Option<usize>,
}

/// Ancestor-attribute initializers waiting for a later class's BUILD step
/// (`Interpreter::stage_ancestor_attr_defaults`).
pub(crate) struct StagedAncestorDefaults {
    class_key: String,
    class_name: Symbol,
    /// The constructed class's MRO, base first, without `Any`/`Mu`.
    mro: Vec<Symbol>,
    /// Each initializer with the MRO position of the class that owns it.
    entries: Vec<(usize, DeferredAttrDefault)>,
}

/// Which classes' staged initializers are due.
#[derive(Clone, Copy)]
pub(crate) enum StagedUpTo {
    /// Those of the classes before this one, base first.
    Before(Symbol),
    /// Those of this class too.
    Through(Symbol),
}

impl DeferredAttrDefault {
    /// Defer `attr`'s own initializer, its slot seeded with `seed`.
    pub(crate) fn of(
        attr: &crate::runtime::ClassAttributeDef,
        seed: Value,
        plan_index: Option<usize>,
    ) -> Self {
        Self {
            name: attr.name.clone(),
            sigil: attr.sigil,
            default: attr.default.clone(),
            captured_env: attr.captured_env.clone(),
            captured_unit: attr.captured_unit,
            declaring_package: attr.declaring_package,
            role_param_bindings: attr.role_param_bindings.clone(),
            build_override: None,
            seed,
            default_is_seed: attr.default_is_seed,
            default_is_trait: attr.default_is_trait,
            plan_index,
        }
    }
}

impl Interpreter {

    /// Arrange for the deferred initializers of an ANCESTOR class's attributes
    /// to run as soon as that ancestor's own BUILD step is over, before the
    /// BUILD of any class after it in the MRO. Rakudo's BUILDALL works class
    /// by class, base first: a class's BUILD, then that class's attribute
    /// initializers. So a subclass's BUILD already sees the parent's
    /// `has $.a = 5` as 5 (Avro's `NamedComplex` / `Aliased`), where the single
    /// post-BUILD pass left the seed there. Call it right after
    /// [`Self::push_build_write_frame`]; whatever is still staged when the
    /// phase ends is left to the caller's post-BUILD pass, which skips the
    /// ones applied here (they are marked written).
    // Cost: O(1) when every deferred attribute belongs to the class itself;
    // otherwise O(d * m), d = deferred attributes, m = MRO length.
    pub(crate) fn stage_ancestor_attr_defaults(
        &self,
        class_key: &str,
        class_name: Symbol,
        inv: &Value,
        deferred: &[DeferredAttrDefault],
    ) {
        let own = |d: &DeferredAttrDefault| {
            d.declaring_package
                .is_none_or(|p| p == class_name || p.as_str() == class_key)
        };
        if deferred.iter().all(own) {
            return;
        }
        let Some(cell) = Self::self_instance_attrs(inv) else {
            return;
        };
        let mro: Vec<Symbol> = self
            .types.class_mro(class_key)
            .iter()
            .rev()
            .filter(|c| !matches!(c.as_str(), "Any" | "Mu"))
            // The MRO lists composed roles too; a role has no BUILD step of
            // its own level (its submethods run at the composing class's).
            .filter(|c| {
                let registry = self.types.registry();
                !registry.roles.contains_key(c.as_str()) || registry.classes.contains_key(c.as_str())
            })
            .copied()
            .collect();
        let Some(last) = mro.len().checked_sub(1) else {
            return;
        };
        let mut entries = Vec::new();
        for d in deferred.iter().filter(|d| !own(d)) {
            let Some(pkg) = d.declaring_package else {
                continue;
            };
            // A class declares it at its own MRO level; a role's attribute
            // belongs to the first (most basal) class that composes the role.
            let rank = mro.iter().position(|c| *c == pkg).or_else(|| {
                mro.iter()
                    .position(|c| self.class_does_role(c.as_str(), pkg.as_str()))
            });
            if let Some(rank) = rank
                && rank < last
            {
                entries.push((rank, d.clone()));
            }
        }
        if entries.is_empty() {
            return;
        }
        let addr = crate::gc::Gc::as_ptr(&cell) as usize;
        let mut frames = self.types.build_attr_writes.borrow_mut();
        if let Some(frame) = frames.iter_mut().rev().find(|f| f.cell_addr == addr) {
            frame.staged = Some(Box::new(StagedAncestorDefaults {
                class_key: class_key.to_string(),
                class_name,
                mro,
                entries,
            }));
        }
    }


    /// Apply the staged initializers of the classes `up_to` covers (see
    /// [`Self::stage_ancestor_attr_defaults`]): those before a class whose
    /// BUILD step comes next, or also that class's own when its TWEAK does.
    pub(crate) fn apply_staged_ancestor_attr_defaults(
        &mut self,
        inv: &Value,
        cell: &crate::gc::Gc<crate::value::InstanceAttrs>,
        up_to: StagedUpTo,
    ) -> Result<(), RuntimeError> {
        let addr = crate::gc::Gc::as_ptr(cell) as usize;
        let (class_key, class_name, due, written) = {
            let mut frames = self.types.build_attr_writes.borrow_mut();
            let Some(frame) = frames.iter_mut().rev().find(|f| f.cell_addr == addr) else {
                return Ok(());
            };
            let Some(staged) = frame.staged.as_mut() else {
                return Ok(());
            };
            let (StagedUpTo::Before(owner) | StagedUpTo::Through(owner)) = up_to;
            let Some(rank) = staged.mro.iter().position(|c| *c == owner) else {
                return Ok(());
            };
            let end = match up_to {
                StagedUpTo::Before(_) => rank,
                StagedUpTo::Through(_) => rank + 1,
            };
            let (due, rest): (Vec<_>, Vec<_>) =
                std::mem::take(&mut staged.entries).into_iter().partition(|(r, _)| *r < end);
            staged.entries = rest;
            if due.is_empty() {
                return Ok(());
            }
            let due: Vec<DeferredAttrDefault> = due.into_iter().map(|(_, d)| d).collect();
            (
                staged.class_key.clone(),
                staged.class_name,
                due,
                frame.written.clone(),
            )
        };
        self.apply_post_build_attr_defaults(&class_key, class_name, inv, &due, &written, None)?;
        // The post-BUILD pass must not run these initializers a second time.
        let class_attrs = self.class_attributes_shared(&class_key);
        let keys: Vec<Symbol> = due
            .iter()
            .map(|d| super::attribute_storage_key(&class_attrs, &d.name, d.sigil))
            .collect();
        let mut frames = self.types.build_attr_writes.borrow_mut();
        if let Some(frame) = frames.iter_mut().rev().find(|f| f.cell_addr == addr) {
            frame.written.extend(keys);
        }
        Ok(())
    }

    /// Start recording attribute writes against `inv`'s shared cell for the
    /// duration of its BUILD phase. Paired with [`crate::runtime::type_state::TypeState::pop_build_write_frame`].
    pub(crate) fn push_build_write_frame(&self, inv: &Value) {
        let Some(cell) = Self::self_instance_attrs(inv) else {
            return;
        };
        self.types
            .build_attr_writes
            .borrow_mut()
            .push(super::BuildWriteFrame {
                cell_addr: crate::gc::Gc::as_ptr(&cell) as usize,
                written: HashSet::new(),
                staged: None,
            });
    }



    /// Apply the deferred initializers to `inv` now that its BUILD phase has
    /// run, skipping every attribute BUILD set. `written` comes from
    /// [`crate::runtime::type_state::TypeState::pop_build_write_frame`].
    pub(crate) fn apply_post_build_attr_defaults(
        &mut self,
        class_key: &str,
        class_name: Symbol,
        inv: &Value,
        deferred: &[DeferredAttrDefault],
        written: &HashSet<Symbol>,
        plan: Option<&crate::runtime::NativeCtorPlan>,
    ) -> Result<(), RuntimeError> {
        let Some(cell) = Self::self_instance_attrs(inv) else {
            return Ok(());
        };
        let attr_type_constraints = self.attribute_type_constraints_shared(class_key);
        let class_attrs = self.class_attributes_shared(class_key);
        let owned_plan = plan.is_none().then(|| self.native_ctor_plan(class_name));
        let descriptor_plan = plan.or(owned_plan.as_deref());
        for d in deferred {
            let key = super::attribute_storage_key(&class_attrs, &d.name, d.sigil);
            if written.contains(&key) {
                continue;
            }
            let current = cell.as_map().get(key).cloned();
            match &current {
                Some(cur) if attr_slot_still_seed(cur, &d.seed) => {}
                // The key vanished (a BUILD that replaced the whole map) or the
                // slot changed: BUILD owns the value now.
                _ => continue,
            }
            // A seed default (the parser's synthesized type-object
            // initializer) evaluates to the same type object every time:
            // `NativeCtorPlan::seed_defaults` holds it once it has.
            let seed_memo = plan
                .zip(d.plan_index)
                .filter(|_| d.default_is_seed && d.build_override.is_none())
                .and_then(|(plan, i)| plan.seed_defaults.get(i));
            let val = if let Some(known) = seed_memo.and_then(|m| m.get()) {
                crate::runtime::methods_signature::coerce_attr_value_by_sigil(known.clone(), d.sigil)
            } else if let Some(build_override) = &d.build_override {
                // `(object, type)`, as in the pre-BUILD pass.
                let attr_type = self
                    .types.class_attribute_default(class_key, &d.name)
                    .unwrap_or_else(|| {
                        self.seed_attr_value(class_key, &d.name, d.sigil, &attr_type_constraints)
                    });
                let val = self.call_sub_value(
                    build_override.clone(),
                    vec![inv.clone(), attr_type])?;
                // A `.map`/`.grep` result is still deferred; the attribute
                // owns its elements, so pull them now (ADR-0058).
                self.reify_map_grep_seq(&val)?;
                // What the closure returns is the container, a SetHash included.
                crate::runtime::methods_signature::coerce_attr_value_by_sigil(val, d.sigil)
            } else if d.default_is_seed
                && attr_type_constraints.get(&d.name).is_some_and(|tc| {
                    super::methods_object::native_scalar_default(tc).is_some()
                        || self.type_object_spelling(tc).is_some()
                })
            {
                // Evaluating the seed's spelling could name a caller's lexical
                // type (#23111).
                self.seed_attr_value(class_key, &d.name, d.sigil, &attr_type_constraints)
            } else if let Some(arg) = &d.default {
                // A literal needs no evaluation context at all — the same fast
                // path the pre-BUILD pass takes for parser-generated zeroes.
                if let Some(lit_val) = arg
                    .literal()
                    .filter(|value| super::literal_needs_no_type_check(d.sigil, value, None))
                {
                    self.attr_initial_value(class_key, &d.name, d.sigil, lit_val.into_owned())?
                } else {
                    let attrs = cell.to_map();
                    let val = self.eval_attr_default_expr(
                        class_key,
                        class_name,
                        arg,
                        inv,
                        &attrs,
                        AttrDeclScope {
                            attribute: (&d.name, d.sigil),
                            env: d.captured_env.as_ref(),
                            unit: d.captured_unit,
                            package: d.declaring_package.map(|p| p.as_str()),
                            role: d.role_param_bindings.as_ref(),
                        },
                    )?;
                    let val = self.list_attr_value(val, d.sigil)?;
                    // The same memo condition as the native constructor's
                    // eager pass: a type object that passes the attribute's
                    // own type check.
                    if let Some(memo) = seed_memo
                        && matches!(val.view(), ValueView::Package(_))
                        && class_attrs
                            .iter()
                            .find(|a| a.name == d.name && a.sigil == d.sigil)
                            .and_then(|a| {
                                super::attribute_type_constraint(
                                    &class_attrs,
                                    a,
                                    &attr_type_constraints,
                                )
                            })
                            .is_none_or(|tc| self.type_matches_value(&tc, &val))
                    {
                        let _ = memo.set(val.clone());
                    }
                    self.attr_initial_value(class_key, &d.name, d.sigil, val)?
                }
            } else {
                continue;
            };
            if !d.default_is_seed
                && class_attrs.iter().find(|attr| attr.name == d.name && attr.sigil == d.sigil)
                    .is_some_and(|attr| self.attribute_binds_in_mro(class_key, attr))
            {
                self.check_bound_attr_value(class_key, &d.name, d.sigil, &val)?;
                cell.with_map_mut(|attrs| crate::runtime::constructor_binding::bind_constructor_attribute(attrs, key, &d.name, val));
                continue;
            }
            let val = if d.default_is_seed {
                val
            } else {
                let constraint = class_attrs
                    .iter()
                    .find(|attr| attr.name == d.name && attr.sigil == d.sigil)
                    .and_then(|attr| {
                        super::attribute_type_constraint(&class_attrs, attr, &attr_type_constraints)
                    });
                self.checked_attr_initial_value(class_key, &d.name, d.sigil, constraint.as_deref(), val)?
            };
            // Raku: assigning `Nil` resets a container to its declared type's
            // default — the nominal type object (`Any` when untyped). An
            // attribute initializer is an assignment too, so `has Str $.n = Nil`
            // reads back as `Str`, not `Nil` (and a `:D` violation then reports
            // `got Str`, the way rakudo does). The `Nil` of `is default(Nil)` is
            // that default itself.
            let val = if val.is_nil() && !d.default_is_trait {
                self.seed_attr_value(class_key, &d.name, d.sigil, &attr_type_constraints)
            } else {
                val
            };
            let mut val = Self::itemize_attr_store_value(d.sigil, val);
            if let Some(plan) = descriptor_plan
                && let Some(slot) = plan.layout.slot_of(key)
                && !plan.attr_binds[slot]
                && let Some(name) = plan.attr_descriptor_names[slot].as_deref()
            {
                // A default expression assigns into the attribute's own
                // container. Detach a source aggregate before naming it, so
                // `has @.a = @source` leaves `@source.VAR.name` intact.
                val = val.detached_container_copy().unwrap_or(val);
                val.stamp_descriptor_name(name);
            }
            // A CStruct object already owns its body (allocated before BUILD).
            // Its zeroed fields need no seed, a field BUILD's native call
            // filled is initialized (rakudo tests a native attribute for
            // zero), and any other initializer lands in C memory too.
            if let Some(set) = crate::runtime::cstruct_body::owned_field_is_set(&cell, key) {
                if set || d.default_is_seed {
                    continue;
                }
                self.cstruct_store_through(&cell, key, &val);
            }
            if d.default_is_seed {
                cell.insert_seed(key, val);
            } else {
                cell.insert(key, val);
            }
        }
        Ok(())
    }

    /// Build the initial container for an `@`/`%` attribute declared with an
    /// `is Type` container trait (`has @.a is Buf`, `has %.h is TypeConverter`).
    /// A parameterized `Array[T]` is built directly with element-type metadata
    /// (a `Package` built from the string name would lose its type parameter on
    /// `.new`); any other type is produced by dispatching to its `.new`, falling
    /// back to a plain empty container when that fails.
    pub(crate) fn build_is_type_container(&mut self, type_name: &str, sigil: char) -> Value {
        if let Some(inner) = type_name
            .strip_prefix("Array[")
            .or_else(|| type_name.strip_prefix("array["))
            .and_then(|s| s.strip_suffix(']'))
        {
            let arr = Value::real_array(Vec::new());
            return self.tag_container_metadata(
                arr,
                super::ContainerTypeInfo {
                    value_type: inner.trim().to_string(),
                    key_type: None,
                    declared_type: Some(type_name.to_string()),
                },
            );
        }
        let type_name = crate::ast::keyed_hash::canonical_name(type_name);
        let type_obj = Value::package(Symbol::intern(&type_name));
        match self.call_method_with_values(type_obj, "new", vec![]) {
            Ok(v) => v,
            Err(_) if sigil == '@' => Value::real_array(Vec::new()),
            Err(_) => Value::hash(ValueMap::default()),
        }
    }

    /// The value an attribute with no initializer starts life with: an empty
    /// container for `@`/`%` (carrying the declared element type / `is Type`
    /// container), a native zero for a native-typed `$`, and otherwise the
    /// attribute's nominal type object (`has $!z` reads as `Any`, `has Int $!x`
    /// as `Int` — not `Nil`, matching raku).
    ///
    /// This is also the *seed* an attribute that DOES have an initializer gets
    /// before BUILD runs, which is why it lives on its own: BUILD observes the
    /// same pre-initializer state rakudo shows it.
    pub(crate) fn seed_attr_value(
        &mut self,
        class_key: &str,
        attr_name: &str,
        sigil: char,
        attr_type_constraints: &std::collections::HashMap<String, String>,
    ) -> Value {
        let class_attrs = self.class_attributes_shared(class_key);
        let declared_type = class_attrs
            .iter()
            .find(|attr| attr.name == attr_name && attr.sigil == sigil)
            .and_then(|attr| {
                super::attribute_type_constraint(&class_attrs, attr, attr_type_constraints)
            });
        // `has Int:D %.h`: the container's element type keeps its smiley
        // (`Hash[Int:D]`), the way the constructor path builds it.
        let declared_type = match declared_type {
            Some(tc) if matches!(sigil, '@' | '%') => {
                Some(self.attribute_reported_constraint(class_key, attr_name, &tc))
            }
            other => other,
        };
        match sigil {
            '@' => {
                // Check for `is Type` trait (e.g. `has @.a is Buf`)
                let is_type = self
                    .types.registry()
                    .class_attribute_is_types
                    .get(&(class_key.to_string(), attr_name.to_string()))
                    .cloned();
                if let Some(type_name) = is_type {
                    self.build_is_type_container(&type_name, '@')
                } else {
                    let arr = Value::real_array(Vec::new());
                    // Register element type constraint for typed array attributes
                    match declared_type {
                        Some(tc) => self.tag_container_metadata(
                            arr,
                            super::ContainerTypeInfo {
                                declared_type:
                                    crate::native_types::native_array_declared_type('@', &tc),
                                value_type: tc,
                                key_type: None,
                            },
                        ),
                        None => arr,
                    }
                }
            }
            '%' => {
                // Check for `is Type` trait (e.g. `has %.h is BagHash`)
                let is_type = self
                    .types.registry()
                    .class_attribute_is_types
                    .get(&(class_key.to_string(), attr_name.to_string()))
                    .cloned();
                if let Some(type_name) = is_type {
                    self.build_is_type_container(&type_name, '%')
                } else {
                    let h = Value::hash(ValueMap::default());
                    // Register value type constraint for typed hash attributes
                    match declared_type {
                        Some(tc) => {
                            let (value_type, key_type) =
                                crate::runtime::types::split_object_hash_constraint(&tc);
                            self.tag_container_metadata(
                                h,
                                super::ContainerTypeInfo {
                                    value_type: value_type.to_string(),
                                    key_type: key_type.map(str::to_string),
                                    declared_type: None,
                                },
                            )
                        }
                        None => h,
                    }
                }
            }
            // The container's `is default(...)` is there before any
            // initializer (#26014).
            _ if let Some(default) = self.types.class_attribute_default(class_key, attr_name) => default,
            _ => match declared_type.as_deref() {
                Some(
                    "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8" | "uint16"
                    | "uint32" | "uint64" | "byte" | "atomicint",
                ) => Value::int(0),
                Some("num" | "num32" | "num64") => Value::num(0.0),
                Some("str") => Value::str("".to_string()),
                Some(tc) => {
                    // `has CArray[uint16] $.k`: a class with its own
                    // `^parameterize` denotes the type object that meta-method
                    // builds, the one `my CArray[uint16] $x` holds and
                    // `~~ CArray[uint16]` compares against.
                    let (base, _) = super::types::strip_type_smiley(tc);
                    if base.contains('[')
                        && !base.contains('(')
                        && let Some(ty) = self.meta_parameterized_type(base)
                    {
                        return ty;
                    }
                    let nominal = self.attr_type_object_name(tc);
                    Value::package(Symbol::intern(&nominal))
                }
                // A `&`-sigil attribute with no type holds the `Callable` type object.
                None if sigil == '&' => Value::package(crate::sym!("Callable")),
                None => Value::package(crate::symbol::wk::any()),
            },
        }
    }

    /// What `::?CLASS` names in the default of an attribute that `declarer`
    /// wrote, while `built` is constructed: the declaring class itself, or for
    /// a role the class that composed it (`has $.Version = ::?CLASS.^ver`),
    /// not the subclass being built.
    // Cost: O(1) when `built` declares it, else O(m), m = its MRO length.
    pub(super) fn attr_default_own_class(&self, built: Symbol, declarer: &str) -> Symbol {
        if built.as_str() == declarer {
            return built;
        }
        let registry = self.types.registry();
        let Some(class) = registry.classes.get(built.as_str()) else {
            return built;
        };
        if !registry.roles.contains_key(declarer) {
            let declarer = Symbol::intern(declarer);
            return if class.mro.contains(&declarer) {
                declarer
            } else {
                built
            };
        }
        // The MRO lists a composed role beside its class.
        let composes = |class: &Symbol| {
            !registry.roles.contains_key(class.as_str())
                && registry
                    .class_composed_roles
                    .get(class.as_str())
                    .is_some_and(|roles| {
                        roles
                            .iter()
                            .any(|role| role.split('[').next() == Some(declarer))
                    })
        };
        class
            .mro
            .iter()
            .rev()
            .copied()
            .find(composes)
            .unwrap_or(built)
    }

    /// Evaluate one `has $.x = <expr>` initializer with `self_val` bound as
    /// `self` and every already-initialized attribute reachable as `$!a` / `$.a`
    /// (so `has $.c = $!a + $!b` and `has $.total = self.a + self.b` work), in
    /// the DECLARING package so class-scoped subs and that package's import
    /// aliases resolve, and with that package marked as the class under
    /// construction so a bare nested-class type name in the default (e.g.
    /// `has Inner $.x` defaulting to the `Inner` type object) resolves too.
    ///
    /// `scope` is what makes the declaring package the anchor rather than
    /// `class_key`: an inherited or role-composed declaration is constructed by
    /// a class that may live in another compunit and never imported the type
    /// its default names (#8842).
    ///
    /// This is the single env-setup shape for evaluating an attribute default,
    /// shared by every construction path: the pre-BUILD attribute fill in
    /// `dispatch_new` (`methods_object_dispatch_new.rs`), the post-BUILD deferred
    /// pass above (which differs only in what `self_val` is: a snapshot instance
    /// before BUILD, the real instance after), the native default-constructor
    /// fast path (`build_native_default_instance`), and `dispatch_bless`
    /// (ADR-0019 D2c-5 — see `todo/tickets/adr0019-d2c5-collapse-default-eval-env-setup.md`
    /// before this ticket's resolution moved it to `news/`).
    pub(crate) fn eval_attr_default_expr(
        &mut self,
        class_key: &str,
        class_name: Symbol,
        arg: &DeclTraitArg,
        self_val: &Value,
        attrs: &AttrMap,
        scope: AttrDeclScope<'_>,
    ) -> Result<Value, RuntimeError> {
        // A literal default (`is default(False)`, `has $.n = 0`) evaluates to
        // itself: the scope set up below -- `self`, `?CLASS`, a `!x`/`.x` pair
        // per attribute, the declaring package and unit -- is restored
        // untouched afterwards and nothing reads it. Skip it; it cost ~13k
        // instructions per default per construction (#9494, `CSV::Field.new`).
        if let DeclTraitArg::Literal(value) = arg {
            return Ok(value.clone().detach_shared_container());
        }
        let AttrDeclScope {
            attribute,
            env: captured_env,
            unit: captured_unit,
            package: declaring_package,
            role,
        } = scope;
        // The declaration's OWN package, which is `class_key` only when the
        // class being constructed is also the one that wrote the `has`. An
        // inherited or composed declaration keeps the scope it was written in:
        // its default resolves bare names through THAT package's import
        // aliases and file-scope lexicals (#8842).
        let decl_package = declaring_package.unwrap_or(class_key);
        // A default that names no attribute (`Lock.new`, `now`, `[]`) runs
        // without the `!x`/`.x` bindings: setting them up and restoring them
        // is O(attributes) per default (`attr_ref_scan`).
        let binds_attributes = match arg {
            DeclTraitArg::Compiled(chunk) => chunk.reads_attributes,
            _ => true,
        };
        let mut saved_attr_env: Vec<(Symbol, Option<Value>)> =
            Vec::with_capacity(if binds_attributes { attrs.len() * 2 } else { 0 });
        for (a_name, a_val) in attrs.iter().filter(|_| binds_attributes) {
            let (bang, dot) = super::attr_env_keys::attr_env_keys(*a_name);
            saved_attr_env.push((bang, self.env.get_sym(bang).cloned()));
            saved_attr_env.push((dot, self.env.get_sym(dot).cloned()));
            self.env.insert_sym(bang, a_val.clone());
            self.env.insert_sym(dot, a_val.clone());
        }
        // The default's `$_` is the attribute, not the topic of whoever
        // constructs the object (#25252).
        let topic = crate::symbol::wk::topic();
        saved_attr_env.push((topic, self.env.get_sym(topic).cloned()));
        let seed = self.attr_default_topic(class_key, arg, attribute);
        self.env.insert_sym(topic, seed);
        saved_attr_env.extend(self.install_attribute_role_arguments(role));
        // A string the default `EVAL`s finds a `my &code` of the class body in
        // the env, as one a method `EVAL`s does.
        if matches!(arg, DeclTraitArg::Compiled(chunk) if chunk.code.static_name_lookup) {
            self.inject_class_body_statics_saving(decl_package, &mut saved_attr_env);
            // A role's body runs per composition: its lexicals are kept under
            // the class it was composed into.
            if decl_package != class_key {
                let home = self
                    .types
                    .role_body_scope(Symbol::intern(class_key), Symbol::intern(decl_package))
                    .map_or(class_key, |scope| scope.as_str());
                self.inject_class_body_statics_saving(home, &mut saved_attr_env);
            }
        }
        // Temporarily switch to the class package so that class-scoped subs
        // (e.g. `sub inner`) are found when evaluating the initializer.
        let saved_package = self.current_package();
        self.set_current_package(decl_package.to_string());
        // Mark the class under construction so a bare nested-class type name in
        // the default resolves within its owning class even where no
        // method-class stack frame is active (`resolve_suppressed_type`'s
        // `constructing_class` fallback).
        let saved_constructing = self.types.constructing_class.take();
        self.types.constructing_class = Some(decl_package.to_string());
        // The default chunk runs during construction, not while the class's
        // compilation unit is active. Restore that lexical unit explicitly so
        // a bare call can reach a compunit-private sub declared beside the
        // class even when a foreign module called `.new`.
        let saved_unit = self.current_unit;
        self.current_unit = captured_unit
            .or_else(|| self.module.world.class_declaring_units.read().get(decl_package).copied())
            .or_else(|| self.module.world.class_declaring_units.read().get(class_key).copied())
            .unwrap_or(saved_unit);
        // Closures built by the default (`has &.p = -> { helper() }`) stamp the
        // file of the innermost routine frame as their own `source_file`, and
        // resolve routine names against that compunit when called later.
        // Construction runs under the caller's frame, so without a frame for
        // the declaring unit the closure belongs to whoever called `.new`
        // (#12517).
        let decl_file = if self.current_unit == crate::runtime::main_unit() {
            self.io.program_path_sym
        } else {
            Some(self.current_unit)
        };
        self.push_block_routine_with_location(
            Symbol::intern(decl_package),
            crate::sym!(""),
            None,
            self.executing_source_file_sym(),
            decl_file,
        );
        // The default sees the object under construction as `self` (and, as a
        // method body's chunk carries it, `__ANON_STATE#`), and the class the
        // declaration belongs to as `::?CLASS`.
        let own_class = self.attr_default_own_class(class_name, decl_package);
        // The default of a role's attribute sees that role as `$?ROLE`.
        let own_role = self
            .types
            .registry()
            .roles
            .contains_key(decl_package)
            .then(|| Symbol::intern(decl_package));
        self.routine_stack
            .attach_fixtures_to_top(crate::value::frame_fixtures::FrameFixtures {
                invocant: Some(self_val.clone()),
                class: Some(Value::package(own_class)),
                role: own_role,
            });
        let result = self.eval_decl_trait_arg_with_captured_env(arg, captured_env, role);
        self.pop_routine();
        self.current_unit = saved_unit;
        self.types.constructing_class = saved_constructing;
        self.set_current_package(saved_package);
        for (key, old_val) in saved_attr_env.into_iter().rev() {
            if let Some(v) = old_val {
                self.env.insert_sym(key, v);
            } else {
                self.env.remove_sym(key);
            }
        }
        // An attribute initializer is an ASSIGNMENT, so an `@` or `%` attribute
        // gets a COPY of whatever container the default evaluated to, not that
        // container itself; a `$` one holds that very array or hash (#26014).
        // `my @c = 1,2; class C { has @.x = @c }` must not
        // let a later `@c.push(3)` show through `.x`. Detaching here -- the
        // single env-setup shape every construction path shares -- covers
        // `dispatch_new`'s pre-BUILD fill, the post-BUILD deferred pass, the
        // native default-constructor fast path and `dispatch_bless` at once.
        // A default that built its own fresh container owns its `Gc` already,
        // so this is free on the common path (#8150).
        // `fail` leaves the initializer with its Failure, as it leaves a routine.
        let result = match result {
            Err(err) if err.is_fail() => Ok(self.fail_error_to_failure_value(&err)),
            other => other,
        };
        match attribute.1 {
            '@' | '%' => result.map(Value::detach_shared_container),
            _ => result,
        }
    }

    /// What `$_` is in the default `arg` of `attribute` (its name and sigil):
    /// what the attribute holds before it is initialized. The type is looked up
    /// only for a default that reads `$_`.
    // Cost: O(m) for a default that reads `$_`, m = the length of the MRO;
    // else O(1).
    fn attr_default_topic(
        &mut self,
        class_key: &str,
        arg: &DeclTraitArg,
        (name, sigil): (&str, char),
    ) -> Value {
        let reads = !matches!(arg, DeclTraitArg::Compiled(chunk) if !chunk.code.reads_topic);
        if !reads {
            return Value::package(crate::symbol::wk::any());
        }
        if let Some(default) = self.types.class_attribute_default(class_key, name) {
            return default;
        }
        let constraints = self
            .get_attr_type_constraint(class_key, name)
            .map(|declared| (name.to_string(), declared))
            .into_iter()
            .collect();
        self.seed_attr_value(class_key, name, sigil, &constraints)
    }

    /// Evaluate a declaration expression with names captured where a role
    /// attribute default was declared. Names already visible in the consuming
    /// class remain authoritative; role-only names are scoped to this eval.
    ///
    /// The captured scope is not copied into the env: the expression runs over
    /// a block tier whose capture fallback is that scope, so a name the running
    /// scope lacks resolves through it, below everything already visible --
    /// the precedence the per-key insertion this replaces built by hand, at
    /// O(1) instead of O(captured scope) env writes per evaluation (#13018).
    /// What the expression writes by name lands in the tier and is merged
    /// back afterwards, except a write to a role-only name: as before, that
    /// stays scoped to this evaluation. `role` holds the arguments of the role
    /// the attribute came from, which are nearer than the captured scope.
    // Cost: O(w + f * b), w = names the expression writes by name, f = those it
    // captures, b = the role's arguments.
    pub(crate) fn eval_decl_trait_arg_with_captured_env(
        &mut self,
        arg: &DeclTraitArg,
        captured_env: Option<&crate::env_capture_view::CapturedScope>,
        role: Option<&RoleArguments>,
    ) -> Result<Value, RuntimeError> {
        let Some(captured) = captured_env else {
            return self.eval_decl_trait_arg(arg);
        };
        if role.is_none_or(|args| args.iter().next().is_none())
            && is_read_in_its_own_frame(arg)
            && self.running_scope_has_terms(captured)
        {
            return self.eval_decl_trait_arg(arg);
        }
        use crate::vm::vm_block_env::{BlockEnvSave, ClosedBlockEnv};
        let save = match self.open_block_env_tier() {
            save @ BlockEnvSave::Tier(_) => save,
            // The chain is at its depth cap and no tier could be opened.
            // TODO: this rare path still inserts the captured names one by
            // one; it goes away once the default is compiled as a closure
            // over the role body's scope (ADR-12529 static link).
            BlockEnvSave::Whole(_) => return self.eval_decl_trait_arg_inserting_scope(arg, captured, role),
        };
        self.env_mut().set_capture_fallback(captured.clone());
        let cells = captured_lexical_cells(arg, captured, role);
        for (key, cell) in &cells {
            self.env_mut().insert_sym(*key, cell.clone());
        }
        let result = self.eval_decl_trait_arg(arg);
        self.env_mut().clear_capture_fallback();
        let ClosedBlockEnv {
            mut base,
            writes,
            removed,
        } = self.close_block_env_tier(save);
        for (key, value) in writes.iter() {
            // A lexical bound to its declaring scope's cell is not the
            // running scope's name, even when it spells the same.
            if cells.iter().any(|(k, _)| k == key) {
                continue;
            }
            if base.contains_key_sym(*key) || captured.get(key).is_none() {
                base.insert_sym(*key, value.clone());
            }
        }
        for key in removed.into_iter().flatten() {
            base.remove_sym(key);
        }
        *self.env_mut() = base;
        result
    }

    /// Whether `captured` holds constants only and the running scope, or that
    /// of its module, reads the same under their names: an evaluation needs no
    /// scope of its own. A container counts only as itself, because a default
    /// can write to it (`has $.a = KV++`). An enum key, a type or a routine of
    /// the name could be nearer here.
    // Cost: O(c * (d + p)), c = names in `captured`, d = env tiers, p =
    // packages the running code could belong to; O(1) expected where it holds
    // anything else.
    fn running_scope_has_terms(
        &mut self,
        captured: &crate::env_capture_view::CapturedScope,
    ) -> bool {
        captured.iter().all(|(key_sym, value)| {
            let same = |own: &Value| {
                own.same_binding(value)
                    || !own.is_container_ref()
                        && !value.is_container_ref()
                        && crate::runtime::values_identical(own, value)
            };
            key_sym.with_str(|key| {
                crate::runtime::term_names::term_spelling(key).is_some_and(|name| {
                    (match self.env.get_sym(*key_sym) {
                        Some(own) => same(own),
                        // (What a package imported under the name is nearer.)
                        None => {
                            !self.module.module_imported_lexical_names.contains_name(key)
                                && self.module_scope_lexical(key).is_some_and(|own| same(&own))
                        }
                    }) && self.enum_bare_value(name).is_none()
                        && self.env.get_sym(super::dispatch_key::amp_sym(Symbol::intern(name))).is_none()
                        && self.names_no_type(name)
                })
            })
        })
    }

    /// Whether no type is known as `name` here (`!has_type`), remembered for
    /// the registry's generation and the running packages. What neither of
    /// them tells is asked every time: the env, an import, and a `my` type,
    /// which a block hides and shows.
    // Cost: O(1) expected once remembered; else that of `has_type`.
    fn names_no_type(&mut self, name: &str) -> bool {
        let sym = Symbol::intern(name);
        if crate::symbol::may_have_lexical_storage(sym)
            || self.types.is_my_scoped_type_name(name)
            || self.types.hides_type_name(name)
            || self.env.get_sym(sym).is_some()
            || self.module.package_symbol_alias(name).is_some()
        {
            return !self.has_type(name);
        }
        let asked = (self.types.registry_write_generation(), self.running_package_context());
        if self.caches.names_of_no_type.get(&sym) == Some(&asked) {
            return true;
        }
        let none = !self.has_type(name);
        if none {
            self.caches.names_of_no_type.insert(sym, asked);
        }
        none
    }

    /// [`Self::eval_decl_trait_arg_with_captured_env`] when no block tier can
    /// be opened: every captured name the running scope lacks is inserted for
    /// the evaluation and removed again.
    // Cost: O(c), c = names in the captured scope.
    fn eval_decl_trait_arg_inserting_scope(
        &mut self,
        arg: &DeclTraitArg,
        captured: &crate::env_capture_view::CapturedScope,
        role: Option<&RoleArguments>,
    ) -> Result<Value, RuntimeError> {
        let mut inserted = Vec::new();
        for (key, value) in captured.iter() {
            if !self.env.contains_key_sym(*key) {
                self.env.insert_sym(*key, value.clone());
                inserted.push(*key);
            }
        }
        let mut shadowed = Vec::new();
        for (key, cell) in captured_lexical_cells(arg, captured, role) {
            shadowed.push((key, self.env.get_sym(key).cloned()));
            self.env.insert_sym(key, cell);
        }
        let result = self.eval_decl_trait_arg(arg);
        for (key, old) in shadowed.into_iter().rev() {
            match old {
                Some(old) => {
                    self.env.insert_sym(key, old);
                }
                None => {
                    self.env.remove_sym(key);
                }
            }
        }
        for key in inserted {
            self.env.remove_sym(key);
        }
        result
    }

    pub(crate) fn eval_decl_trait_arg_with_captured_context(
        &mut self,
        arg: &DeclTraitArg,
        captured_env: Option<&crate::env_capture_view::CapturedScope>,
        captured_unit: Option<crate::symbol::Symbol>,
    ) -> Result<Value, RuntimeError> {
        let saved_unit = self.current_unit;
        if let Some(unit) = captured_unit {
            self.current_unit = unit;
        }
        let result = self.eval_decl_trait_arg_with_captured_env(arg, captured_env, None);
        self.current_unit = saved_unit;
        result
    }
}

/// Whether the slot still holds exactly what the seed pass put there, i.e.
/// nothing in BUILD changed it. Containers compare by emptiness rather than
/// identity: `@!xs.push(9)` mutates the seeded array in place, so identity
/// would still match while the attribute is plainly no longer untouched.
fn attr_slot_still_seed(cur: &Value, seed: &Value) -> bool {
    match (cur.view(), seed.view()) {
        (ValueView::Package(a), ValueView::Package(b)) => a == b,
        (ValueView::Array(items, _), ValueView::Array(..)) => items.is_empty(),
        (ValueView::Hash(map), ValueView::Hash(_)) => map.is_empty(),
        (ValueView::Nil, ValueView::Nil) => true,
        (ValueView::Int(a), ValueView::Int(b)) => a == b,
        (ValueView::Num(a), ValueView::Num(b)) => a == b,
        (ValueView::Str(a), ValueView::Str(b)) => *a == *b,
        _ => false,
    }
}

/// Whether `arg` has no closure and no `EVAL`, which could look its names up
/// by the package they stand in.
// Cost: O(1).
fn is_read_in_its_own_frame(arg: &DeclTraitArg) -> bool {
    let DeclTraitArg::Compiled(chunk) = arg else {
        return false;
    };
    chunk.code.closure_compiled_codes.is_empty() && chunk.code.eval_reachable_syms().next().is_none()
}

/// The plain lexicals a declaration expression names, each paired with the
/// shared cell `captured` (its declaring scope) binds it to. These resolve
/// ahead of the running scope -- a default's `$x` is the `$x` of the scope
/// the declaration was written in, whatever the constructing frame calls
/// `$x` (#13340). A name captured as a plain value is left out: a copy is
/// not the binding, so it keeps resolving the way it did before. The
/// arguments `role` of the role the attribute came from are nearer than that
/// scope: they are returned in place of the cells of their names.
// Cost: O(f * b), f = free variables of the expression's chunk, b = `role`.
fn captured_lexical_cells(
    arg: &DeclTraitArg,
    captured: &crate::env_capture_view::CapturedScope,
    role: Option<&RoleArguments>,
) -> Vec<(Symbol, Value)> {
    let DeclTraitArg::Compiled(chunk) = arg else {
        return Vec::new();
    };
    let binds = |key: &Symbol| {
        role.is_some_and(|args| args.iter().any(|(name, _)| key.with_str(|k| k == name)))
    };
    let mut cells: Vec<(Symbol, Value)> = chunk
        .code
        .free_var_syms
        .iter()
        .filter(|sym| sym.with_str(crate::env::is_declaring_scope_lexical))
        .filter_map(|sym| {
            captured
                .get(sym)
                .filter(|value| value.is_container_ref())
                .map(|cell| (*sym, cell.clone()))
        })
        .collect();
    for name in &chunk.code.lexsub_refs {
        let amp = super::dispatch_key::amp_sym(*name);
        if let Some(value) = captured.get(&amp) {
            cells.push((amp, value.clone()));
        }
    }
    // A constant the default names resolves through its declaring scope,
    // not a same-named one where `.new` runs (#20613).
    for key in bareword_term_keys(&chunk.code) {
        if let Some(value) = captured.get(&key) {
            cells.push((key, value.clone()));
        }
    }
    cells.retain(|(key, _)| !binds(key));
    // Beside the cells: a closure of the default takes what this scope holds
    // before what is around it.
    for (name, value) in role.into_iter().flat_map(|args| args.iter()) {
        cells.push((Symbol::intern(name), value.clone()));
    }
    cells
}

/// The term keys (`\K`) of the bare words `code` reads: the names a constant
/// is bound under. Also those the compiler found bound once.
// Cost: O(o), o = the chunk's ops.
fn bareword_term_keys(code: &crate::opcode::CompiledCode) -> Vec<Symbol> {
    let mut keys: Vec<Symbol> = code.decl_chunk_terms.clone().unwrap_or_default();
    for op in &code.ops {
        if let crate::opcode::OpCode::GetBareWord(idx, _) | crate::opcode::OpCode::GetBareWordOverScalar(idx, _) = op {
            let key = crate::term_names::term_key_sym(code.const_sym(*idx));
            if !keys.contains(&key) {
                keys.push(key);
            }
        }
    }
    keys
}

impl Interpreter {
    /// The bindings, in the running (declaring) scope, of the plain lexicals
    /// a class attribute's default names, captured at registration so the
    /// default resolves them through its declaring scope however long after
    /// and from wherever the class is constructed (#13340). Only a shared
    /// cell is captured: the compiler boxes each such lexical at its
    /// declaration (`Compiler::bubble_attr_decl_captures`), and a name it
    /// could not box keeps resolving by name at construction. A constant the
    /// default reads by its bare name is captured by value (#20613), and so
    /// are `routines`, the running scope's that the default names. `in_block`:
    /// the declaration is in a block that runs now.
    // Cost: O((f + o + e) * d), f = free variables of the default's chunk, o =
    // its ops, e = the names its `EVAL`s may use, d = env tiers; plus a
    // `resolve_code_var` for each of `routines`.
    pub(crate) fn capture_attr_decl_lexicals(
        &self,
        default: Option<&DeclTraitArg>,
        routines: &[Symbol],
        in_block: bool,
    ) -> Option<crate::env_capture_view::CapturedScope> {
        let Some(DeclTraitArg::Compiled(chunk)) = default else {
            return None;
        };
        let mut cells = crate::env_tier::SymMap::default();
        let free = chunk.code.free_var_syms.iter().copied();
        for sym in free.chain(chunk.code.eval_reachable_syms()) {
            // The value of a phaser that ran ahead of a `has` in a block: it
            // lives in a slot of the code around the block, which the slot's
            // name does not reach at construction.
            if in_block && sym.with_str(crate::anon_names::is_phaser_value_slot) {
                if let Some(value) = self.env.get_sym(sym) {
                    cells.insert(sym, value.clone());
                }
                continue;
            }
            if !sym.with_str(crate::env::is_declaring_scope_lexical) {
                continue;
            }
            let Some(value) = self.env.get_sym(sym) else {
                continue;
            };
            if value.is_container_ref() {
                cells.insert(sym, value.clone());
            } else if self.lexicals.is_readonly_sym(sym) {
                // A `constant $z` of the body has no cell, and never another
                // value: one made for it says whose `$z` the default reads.
                let cell = crate::value::ContainerCell::new(value.clone());
                cells.insert(sym, Value::container_ref(crate::gc::Gc::new(cell)));
            }
        }
        // A routine of the declaring block is bound by the registration
        // (`bind_attr_default_lexsubs`).
        for name in &chunk.code.lexsub_refs {
            let amp = super::dispatch_key::amp_sym(*name);
            if let Some(value) = self.env.get_sym(amp) {
                cells.insert(amp, value.clone());
            }
        }
        for name in routines {
            let value = name.with_str(|name| self.resolve_code_var(name));
            if !value.is_nil() {
                cells.insert(super::dispatch_key::amp_sym(*name), value);
            }
        }
        // A constant is bound once: its value is captured as it is now.
        for key in bareword_term_keys(&chunk.code) {
            if let Some(value) = self.env.get_sym(key) {
                cells.insert(key, value.clone());
            }
        }
        if cells.is_empty() {
            return None;
        }
        Some(std::sync::Arc::new(crate::env_capture_view::CaptureView::single(
            std::sync::Arc::new(crate::env_tier::Tier::new(cells)),
        )))
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `cell`'s BUILD phase has ancestor initializers staged.
    pub(crate) fn has_staged_ancestor_attr_defaults(
        &self,
        cell: &crate::gc::Gc<crate::value::InstanceAttrs>,
    ) -> bool {
        let addr = crate::gc::Gc::as_ptr(cell) as usize;
        self.build_attr_writes
            .borrow()
            .iter()
            .rev()
            .find(|f| f.cell_addr == addr)
            .is_some_and(|f| f.staged.is_some())
    }

    /// The attribute cell keys BUILD has assigned so far.
    // Cost: O(n), n = the keys.
    pub(crate) fn build_writes_so_far(&self) -> HashSet<Symbol> {
        self.build_attr_writes
            .borrow()
            .last()
            .map(|f| f.written.clone())
            .unwrap_or_default()
    }

    /// Stop recording and return the attribute cell keys BUILD assigned.
    pub(crate) fn pop_build_write_frame(&self) -> HashSet<Symbol> {
        self.build_attr_writes
            .borrow_mut()
            .pop()
            .map(|f| f.written)
            .unwrap_or_default()
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether an `is required` attribute is still uninitialized once the
    /// BUILD phase is over: its slot holds nothing or the unset seed (the
    /// `Any` type object of an untyped attribute) AND BUILD neither bound nor
    /// assigned it. A BUILD bind counts even when what it bound is undefined
    /// (`submethod BUILD(:$!api)` called without `:api`), as rakudo's
    /// `nqp::attrinited` says (API::Discord's `Message`). `build_writes` is
    /// the BUILD phase's write frame ([`crate::runtime::type_state::TypeState::pop_build_write_frame`]).
    ///
    /// A `:D`-typed attribute cannot hold the undefined value such a bind
    /// leaves: rakudo rejects the bind itself (`X::TypeCheck::Assignment`),
    /// and mutsu still reports it as the missing required value.
    // TODO: raise the type check at the BUILD bind of an undefined value
    // into a `:D` attribute, as rakudo does, instead of the required error.
    // Cost: O(m), m = the class's MRO length (the `:D` probe).
    pub(crate) fn required_attr_unset_after_build(
        &self,
        class_name: &str,
        attrs: &crate::value::AttrMap,
        attr_name: &str,
        key: Symbol,
        build_writes: &HashSet<Symbol>,
    ) -> bool {
        let unset_value = match attrs.get(key.as_str()).map(Value::view) {
            None | Some(ValueView::Nil) => true,
            Some(ValueView::Package(n)) => n == crate::sym!("Any"),
            // An `@` or `%` attribute nobody has touched holds its empty seed.
            Some(ValueView::Array(..) | ValueView::Hash(_)) => !attrs.is_inited(key),
            _ => false,
        };
        if !unset_value {
            return false;
        }
        if !build_writes.contains(&key) {
            return true;
        }
        let registry = self.registry();
        self.class_mro(class_name)
            .iter()
            .find_map(|c| {
                registry
                    .classes
                    .get(c.as_str())
                    .and_then(|def| def.attribute_smileys.get(attr_name))
            })
            .is_some_and(|smiley| smiley == "D")
    }
}
