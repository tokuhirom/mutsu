//! Building an object class by class, for a hierarchy that declares one
//! attribute twice.
//!
//! `class B { has $.a = "b" }; class C is B { has $.a = "c" }` gives a `C`
//! two attributes `$!a`, one per class. The constructors work on the attributes
//! of the whole hierarchy at once and know one per name, so with a `BUILD` or a
//! `TWEAK` in between they gave the parent the child's value, or none. Here
//! every class of the MRO is built on its own, base first, in the order of
//! Rakudo's BUILDALL: the named arguments (or the class's `BUILD`), the `is
//! required` checks, the initializers, `TWEAK`.
//!
//! While a class is built, its attributes are under their bare names, so every
//! helper sees an object of that class. Before a later class declares the name
//! again, the finished value moves to the class's own key (`"B\0a"`), which
//! `$!a` in a method of that class reads first.

use super::attr_build_defaults::DeferredAttrDefault;
use super::ctor_phase_plan::{ConstructionPhase, PhaseResult};
use super::*;
use crate::value::InstanceAttrs;

/// One class of the hierarchy being built.
struct Layer {
    class: Symbol,
    /// The attributes it declares, those of its roles included.
    attrs: Vec<ClassAttributeDef>,
}

/// The object under construction and what its constructor was called with.
struct Construction<'a> {
    class: Symbol,
    instance: Value,
    cell: crate::gc::Gc<InstanceAttrs>,
    args: &'a [Value],
    /// `Build` or `BlessBuild`: how a `fail` in a `BUILD` reaches the caller.
    phase: ConstructionPhase,
    /// What the object held before, when `Mu.POPULATE` was called on it.
    held: Option<AttrMap>,
}

impl Interpreter {
    /// Construct `class` from the named arguments `args` class by class, when
    /// two classes of its MRO declare an attribute of the same name. `phase`
    /// tells how a `fail` in a `BUILD` reaches the caller, and `into` is the
    /// object to fill when it is allocated already. `None` when the class
    /// needs no such care, or has a built-in parent, whose storage the other
    /// constructors set up.
    // Cost: O(1) for a class without such an attribute; otherwise O(m * a) for
    // m classes and a attributes, plus the initializers and submethods.
    pub(super) fn construct_by_layer(
        &mut self,
        class: Symbol,
        args: &[Value],
        phase: ConstructionPhase,
        into: Option<&Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let declared_twice = self.per_class_attrs_shared(class.as_str());
        if declared_twice.is_empty()
            || !self.native_ctor_plan(class).attrs_fully_known
            // A mixin type looks its copies up level by level.
            || class.as_str().contains("+{")
            || args.iter().any(|arg| !arg.is_string_pair_value())
            // Attributes of two sigils share the accessor, not the name.
            || declared_twice.iter().any(|(_, a)| {
                declared_twice.iter().any(|(_, b)| a.name == b.name && a.sigil != b.sigil)
            })
            || self.is_cstruct_class(class.as_str())
        {
            return None;
        }
        Some(self.construct_layers(class, args, phase, into))
    }

    // Cost: see `construct_by_layer`.
    fn construct_layers(
        &mut self,
        class: Symbol,
        args: &[Value],
        phase: ConstructionPhase,
        into: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        let instance = into.cloned().unwrap_or_else(|| self.create_instance(class));
        let Some(cell) = Self::self_instance_attrs(&instance) else {
            return Ok(instance);
        };
        let object = Construction { class, instance: instance.clone(), held: into.map(|_| cell.to_map()), cell, args, phase };
        let mro = self.types.class_mro(class.as_str());
        let layers: Vec<Layer> = {
            let registry = self.types.registry();
            mro.iter()
                .rev()
                .filter_map(|class| {
                    let attrs = registry.classes.get(class.as_str())?.attributes.to_vec();
                    Some(Layer { class: *class, attrs })
                })
                .collect()
        };
        for (i, layer) in layers.iter().enumerate() {
            // The copy of an earlier class makes room for this one's.
            for attr in &layer.attrs {
                if let Some(earlier) = layers[..i]
                    .iter()
                    .rev()
                    .find(|l| l.attrs.iter().any(|a| a.name == attr.name && a.sigil == attr.sigil))
                {
                    let own = own_key(earlier.class, &attr.name);
                    let bare = Symbol::intern(&attr.name);
                    object.cell.with_map_mut(|map| move_attr(map, bare, own));
                }
            }
            let last = |attr: &ClassAttributeDef| {
                !layers[i + 1..].iter().any(|l| l.attrs.iter().any(|a| a.name == attr.name))
            };
            if let Err(failure) = self.construct_layer(&object, layer, last)? {
                return Ok(failure);
            }
        }
        // The accessor reads the bare name, so it holds the copy of the most
        // derived class with a public attribute.
        let twice = self.per_class_attrs_shared(class.as_str());
        for (declarer, attr) in twice.iter() {
            let most_derived = twice.iter().find(|(_, a)| a.name == attr.name);
            let accessor = twice.iter().find(|(_, a)| a.name == attr.name && a.is_public);
            if let (Some((most_derived, _)), Some((owner, _))) = (most_derived, accessor)
                && owner == declarer
                && owner != most_derived
            {
                let bare = Symbol::intern(&attr.name);
                object.cell.with_map_mut(|map| {
                    move_attr(map, bare, own_key(Symbol::intern(most_derived), &attr.name));
                    // No second copy stays: a method of `owner` writes the
                    // value its accessor reads (#26014).
                    let own = own_key(Symbol::intern(owner), &attr.name);
                    move_attr(map, own, bare);
                    map.remove(own);
                });
            }
        }
        Ok(instance)
    }

    /// Build the attributes that `layer`'s class declares; `last` tells
    /// whether no later class declares an attribute's name again.
    // Cost: O(a * n) for a attributes and n named arguments, plus the
    // initializers and submethods.
    fn construct_layer(
        &mut self,
        object: &Construction<'_>,
        layer: &Layer,
        last: impl Fn(&ClassAttributeDef) -> bool,
    ) -> PhaseResult {
        let Construction { class, instance, cell, args, held, .. } = object;
        let name = layer.class.as_str();
        let plan = self.native_ctor_plan(layer.class);
        let constraints = self.attribute_type_constraints_shared(name);
        let mut deferred = Vec::with_capacity(layer.attrs.len());
        let mut container_defaults = Vec::new();
        let mut kept = Vec::new();
        for attr in &layer.attrs {
            let seed = match &attr.declared_shape {
                Some(dims) if attr.sigil == '@' => self.shaped_attr_value(name, &attr.name, dims, None)?,
                _ => self.seed_attr_value(name, &attr.name, attr.sigil, &constraints),
            };
            let key = super::attribute_storage_key(&layer.attrs, &attr.name, attr.sigil);
            cell.insert_seed(key, seed.clone());
            // A value the object had already stays. A read makes a slot
            // `is_inited` too, so one with an initializer counts only once it
            // differs from its seed.
            if let Some(held) = held {
                let own = own_key(layer.class, &attr.name);
                let from = if held.is_inited(own) || !last(attr) { own } else { key };
                if held.is_inited(from)
                    && let Some(value) = held.get(from)
                    && (attr.default.is_none() || *value != seed)
                {
                    cell.with_map_mut(|map| map.insert(key, value.clone()));
                    kept.push(key);
                }
            }
            let mut initializer = DeferredAttrDefault::of(attr, seed, None);
            initializer.build_override = self.types.attribute_build_override(name, &attr.name);
            // An `is default(...)` value belongs to the container: it holds
            // before BUILD.
            if attr.default_is_trait && initializer.build_override.is_none() {
                container_defaults.push(initializer);
            } else if attr.default.is_some() || initializer.build_override.is_some() {
                deferred.push(initializer);
            }
        }
        self.apply_post_build_attr_defaults(
            name, layer.class, instance, &container_defaults, &HashSet::new(), None,
        )?;
        self.push_build_write_frame(instance);
        let filled = self.fill_layer(object, layer, &plan);
        let mut written = self.types.pop_build_write_frame();
        match filled? {
            Ok(provided) => written.extend(provided),
            Err(failure) => return Ok(Err(failure)),
        }
        written.extend(kept);
        for attr in &layer.attrs {
            let key = super::attribute_storage_key(&layer.attrs, &attr.name, attr.sigil);
            if let Some(reason) = &attr.is_required
                && !written.contains(&key)
                && {
                    // A read inits the slot, but leaves the type object.
                    let map = cell.as_map();
                    let value = map.get(key).map(Value::view);
                    !map.is_inited(key) || matches!(value, Some(ValueView::Nil | ValueView::Package(_)))
                }
            {
                return Err(RuntimeError::attribute_required(
                    &format!("{}!{}", attr.sigil, attr.name),
                    reason.as_deref(),
                ));
            }
        }
        self.apply_post_build_attr_defaults(name, layer.class, instance, &deferred, &written, None)?;
        let mut attrs = cell.to_map();
        for attr in layer.attrs.iter().filter(|a| matches!(a.sigil, '@' | '%')) {
            let key = super::attribute_storage_key(&layer.attrs, &attr.name, attr.sigil);
            let element = super::attribute_type_constraint(&layer.attrs, attr, &constraints);
            if let Some(element) = element
                && !plan.attr_is_types.contains_key(&attr.name)
                && let Some(value) = attrs.get(key).cloned()
            {
                let element = self.attribute_reported_constraint(name, &attr.name, &element);
                let value = self.finalize_typed_container_attr(
                    attr.declaring_package, &attr.name, attr.sigil, &element, value,
                )?;
                attrs.rewrite(key, value);
            }
        }
        self.apply_container_attribute_defaults(layer.class, &mut attrs);
        self.types.apply_attribute_does_role_mixins(name, &mut attrs);
        self.enforce_attribute_where_constraints(name, &layer.attrs, &attrs)?;
        self.enforce_attribute_smiley_constraints(name, &attrs, None)?;
        cell.commit_attrs(attrs);
        let tweaks = self.layer_steps(*class, layer.class, ConstructionPhase::Tweak);
        if tweaks.is_empty() {
            return Ok(Ok(()));
        }
        if let Err(failure) =
            self.run_construction_phase_steps(*class, instance, args, ConstructionPhase::Tweak, tweaks)?
        {
            return Ok(Err(failure));
        }
        self.enforce_attribute_where_constraints(name, &layer.attrs, &cell.to_map())?;
        Ok(Ok(()))
    }

    /// Give the class its values from outside: its `BUILD` when it has one,
    /// else the named arguments. The answer is the keys the arguments filled.
    // Cost: O(a * n) for a attributes and n named arguments, or `BUILD`'s.
    fn fill_layer(
        &mut self,
        object: &Construction<'_>,
        layer: &Layer,
        plan: &NativeCtorPlan,
    ) -> Result<Result<Vec<Symbol>, Value>, RuntimeError> {
        let Construction { class, instance, cell, args, phase, .. } = object;
        let builds = self.layer_steps(*class, layer.class, *phase);
        if !builds.is_empty() {
            let built = self.run_construction_phase_steps(*class, instance, args, *phase, builds)?;
            return Ok(built.map(|()| Vec::new()));
        }
        let mut provided = Vec::new();
        let mut given = Vec::new();
        let mut attrs = cell.to_map();
        for attr in &layer.attrs {
            // The last of several arguments of one name counts.
            let value = args.iter().rev().find_map(|arg| match arg.view() {
                ValueView::Pair(key, value) if key.as_str() == attr.name => Some(value.clone()),
                _ => None,
            });
            if let Some(value) = value
                && self.types.is_attribute_built_by(layer.class, attr)
            {
                self.store_ctor_named_value(
                    layer.class.as_str(), plan, &mut attrs, (&attr.name, attr.sigil), value,
                )?;
                provided.push(super::attribute_storage_key(&layer.attrs, &attr.name, attr.sigil));
                given.push(attr.clone());
            }
        }
        // An argument that does not fit is refused before any initializer runs.
        self.enforce_attribute_where_constraints(layer.class.as_str(), &given, &attrs)?;
        cell.commit_attrs(attrs);
        Ok(Ok(provided))
    }

    /// The steps of `phase` that belong to `owner`, in the plan of `class`.
    // Cost: O(s), s = the steps.
    fn layer_steps(&mut self, class: Symbol, owner: Symbol, phase: ConstructionPhase) -> std::ops::Range<usize> {
        let plan = self.native_ctor_plan(class);
        let steps = if phase == ConstructionPhase::Tweak { &plan.tweak_steps } else { &plan.build_steps };
        let first = steps.iter().position(|s| s.owner() == owner).unwrap_or(steps.len());
        let count = steps[first..].iter().take_while(|s| s.owner() == owner).count();
        first..first + count
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether a named argument sets `attr`, which `class` declares: a public
    /// attribute unless `is built(False)`, a private one with `is built`.
    // Cost: O(1).
    fn is_attribute_built_by(&self, class: Symbol, attr: &ClassAttributeDef) -> bool {
        let registry = self.registry();
        let built = registry
            .classes
            .get(class.as_str())
            .and_then(|def| def.attribute_built.get(&attr.name));
        match built {
            Some(built) => built.is_built(),
            None => attr.is_public,
        }
    }
}

/// The key of `class`'s own copy of the attribute `name`.
// Cost: O(n), n = the names' length.
fn own_key(class: Symbol, name: &str) -> Symbol {
    Symbol::intern(&format!("{}\0{name}", class.as_str()))
}

/// Store the value of the key `from` under `to`.
// Cost: O(1).
fn move_attr(map: &mut AttrMap, from: Symbol, to: Symbol) {
    if let Some(value) = map.get(from).cloned() {
        map.insert(to, value);
    }
}
