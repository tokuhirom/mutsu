//! Composition-keyed anonymous type object cache for a role-mixed value's
//! `.WHAT` (ADR-0060). Rakudo builds and permanently caches one anonymous
//! type object per (base type, role set, role type-arguments) composition —
//! not per instance, and not shared with the base type. `dispatch_what()`
//! (`methods_introspect.rs`) and the `.^set_name`/`.^name` handlers
//! (`methods_classhow_dispatch.rs`) both consult the same cache through the
//! helpers here so a rename made through either path is visible through the
//! other.

use super::*;
use crate::meta_ns::MetaNs;

impl Interpreter {
    /// Build the `.WHAT` value for a role-mixed (`Mixin`) value: the base
    /// value's own `.WHAT`, wrapped with the shared, composition-keyed
    /// `overrides` node every value with the same composition uses (see
    /// [`crate::runtime::type_state::TypeState::mixin_composition_overrides`]).
    // Cost: O(1) on a class-instance memo hit, else O(r log r) for the composition key.
    pub(super) fn mixin_what_value(
        &mut self,
        inner: &Arc<Value>,
        mixins: &crate::gc::Gc<crate::value::MixinOverrides>,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // A class instance's composition is fixed by its shared override node
        // (never mutated in place once built) and its class, so the result is
        // memoized by both: a CArray element store re-derived this ~127k Ir
        // per call (#16215).
        let node_key = match (inner.as_ref().view(), args.is_empty()) {
            (ValueView::Instance { class_name, .. }, true) => {
                Some((
                    &**mixins as *const crate::value::MixinOverrides as usize,
                    class_name,
                ))
            }
            _ => None,
        };
        if let Some(key) = node_key
            && let Some((_, what)) = self.caches.mixin_what_by_node.get(&key)
        {
            return Ok(what.clone());
        }
        let (base_what, overrides) = self.mixin_composition(inner, mixins, args)?;
        let what = Value::mixin_parts(Arc::new(base_what), overrides);
        if let Some(key) = node_key {
            let memo = &mut self.caches.mixin_what_by_node;
            if memo.len() >= 4096 {
                memo.clear();
            }
            // The entry owns a clone of the node, so its address stays this
            // composition's for as long as the entry lives.
            memo.insert(key, (mixins.clone(), what.clone()));
        }
        Ok(what)
    }

    /// The type a role composition is layered on: `inner`'s own `.WHAT`, or
    /// the allomorph type when the mixin is itself an allomorph that also
    /// carries a role (`<42> but R` composes onto `IntStr`, not `Int`).
    // Cost: O(k) + inner's `.WHAT`, k = number of mixin override keys.
    pub(super) fn mixin_base_what(
        &mut self,
        inner: &Arc<Value>,
        mixins: &crate::value::MixinOverrides,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(allo) = crate::value::types::allomorph_type_name(inner, mixins) {
            return Ok(Value::package(crate::symbol::Symbol::intern(&allo)));
        }
        self.dispatch_own_what(inner.as_ref(), args.to_vec())
    }


    /// The types between the mixin type object `what` and its base type, the
    /// nearest first: each `but`/`does` application is a level of the MRO
    /// (`Int+{R}+{S}`, `Int+{R}`, `Int`, ...).
    // Cost: O(g * k log k), g = applications, k = keys of the mixin map.
    pub(super) fn mixin_type_levels_below(&mut self, what: &Value) -> Vec<Value> {
        let ValueView::Mixin(base, mixins) = what.view() else {
            return Vec::new();
        };
        let mut later: Vec<(i64, String)> = mixins
            .keys()
            .filter_map(|key| key.strip_prefix(MetaNs::Role.prefix()))
            .map(|role| (crate::value::types::role_application(mixins, role), role.to_string()))
            .collect();
        later.sort_unstable();
        let base_name = base.to_string_value();
        let mut rest = (**mixins).clone();
        let mut levels = Vec::new();
        while let Some((group, _)) = later.last().cloned() {
            while later.last().is_some_and(|(at, _)| *at == group) {
                let Some((_, role)) = later.pop() else { break };
                for ns in [
                    MetaNs::Role,
                    MetaNs::RoleId,
                    MetaNs::RoleBodyHome,
                    MetaNs::RoleSeq,
                    MetaNs::RoleGroup,
                    MetaNs::RoleTypeargs,
                    MetaNs::RoleParam,
                ] {
                    rest.remove(ns.str_key_for_str(&role));
                }
            }
            if later.is_empty() {
                break;
            }
            let key = crate::value::types::mixin_composition_key(&base_name, &rest);
            let overrides = self.types.mixin_composition_overrides(key, &rest);
            levels.push(Value::mixin_parts(Arc::clone(base), overrides));
        }
        levels
    }

    /// Derive a `Mixin` instance's composition key and resolve it to the
    /// shared cache entry, computing the base type name the same way
    /// [`Self::mixin_what_value`] does (`inner`'s own `.WHAT`, stringified).
    /// Used by direct `$obj.^set_name(...)`/`.^name` on a mixin instance, so
    /// they read/write the same composition-keyed identity `.WHAT` uses
    /// rather than the instance's own (per-instance) `overrides` map.
    pub(super) fn mixin_instance_composition_overrides(
        &mut self,
        inner: &Arc<Value>,
        mixins: &crate::value::MixinOverrides,
    ) -> Result<crate::gc::Gc<crate::value::MixinOverrides>, RuntimeError> {
        Ok(self.mixin_composition(inner, mixins, &[])?.1)
    }

    /// The base type and the shared override node of a role-mixed value's
    /// type. A routine declared `--> T` is `Sub+{Callable[T]}` before any
    /// other role joins it: that role heads the node, so the type object is
    /// one mixin over a plain type here as elsewhere.
    // Cost: `mixin_base_what`, one composition-key build and a node probe.
    fn mixin_composition(
        &mut self,
        inner: &Arc<Value>,
        mixins: &crate::value::MixinOverrides,
        args: &[Value],
    ) -> Result<(Value, crate::gc::Gc<crate::value::MixinOverrides>), RuntimeError> {
        let base_what = self.mixin_base_what(inner, mixins, args)?;
        let returns_typed = match inner.view() {
            ValueView::Sub(_) => true,
            ValueView::Instance { class_name, .. } => {
                crate::sym_in!(class_name, "Method" | "Submethod")
            }
            _ => false,
        };
        if returns_typed
            && let ValueView::Mixin(base, composed) = base_what.view()
            && matches!(base.view(), ValueView::Package(_))
        {
            let mut joined = mixins.clone();
            for (key, value) in composed.iter() {
                // The stamps order the roles: `Callable[T]` came first,
                // whenever its composition was built.
                let value = match value.as_int() {
                    Some(stamp)
                        if key.starts_with(MetaNs::RoleSeq.prefix())
                            || key.starts_with(MetaNs::RoleGroup.prefix()) =>
                    {
                        Value::int(stamp - (1 << 60))
                    }
                    _ => value.clone(),
                };
                joined.insert(key.clone(), value);
            }
            let base = base.as_ref().clone();
            let key = crate::value::types::mixin_composition_key(&base.to_string_value(), &joined);
            let overrides = self.types.mixin_composition_overrides(key, &joined);
            return Ok((base, overrides));
        }
        let key = crate::value::types::mixin_composition_key(&base_what.to_string_value(), mixins);
        let overrides = self.types.mixin_composition_overrides(key, mixins);
        Ok((base_what, overrides))
    }

    /// The type name a role-mixed value `target` (a `Mixin` over `inner` with
    /// `mixins`) reports: what `.^set_name` wrote to its composition-keyed
    /// shared node, else the synthesized `Base+{Role,...}`. `.^name`,
    /// `HOW.name` and the `.gist`/`.raku` of an instance all ask this, so a
    /// rename made on the type object (`$w.^set_name(...)` in a
    /// `^parameterize`) reaches every instance built from it.
    // Cost: O(r), r = roles composed into the value (one composition-key build
    // and a shared-node probe).
    pub(super) fn mixin_instance_type_name(
        &mut self,
        target: &Value,
        inner: &Arc<Value>,
        mixins: &crate::value::MixinOverrides,
    ) -> Result<String, RuntimeError> {
        let (base, overrides) = self.mixin_composition(inner, mixins, &[])?;
        if let Some(renamed) = overrides.type_name() {
            return Ok(renamed.to_string());
        }
        // Only the type shows the `Callable[T]` of a declared return type.
        let returns_typed = match inner.view() {
            ValueView::Sub(_) => true,
            ValueView::Instance { class_name, .. } => {
                crate::sym_in!(class_name, "Method" | "Submethod")
            }
            _ => false,
        };
        Ok(if returns_typed {
            crate::value::types::what_type_name(&Value::mixin_parts(Arc::new(base), overrides))
        } else {
            crate::value::types::what_type_name(target)
        })
    }

    /// Build the composition-keyed punned-class type object for a role
    /// (ADR-0060 naming) — the exact value `R.new.WHAT` produces for an
    /// instance of `role_name`'s pun, computed WITHOUT constructing an
    /// instance. `ensure_role_punned_to_class` registers the pun's
    /// `ClassDef` under the role's own name, so a bare `Value::package`
    /// would be ambiguous between "the role group" and "the punned class"
    /// (`.HOW` cannot tell them apart, `todo/tickets/role-pun-metamethod-
    /// returns-role-group.md`); wrapping it in the same `Mixin` shape the
    /// role's own instances carry (`__mutsu_role__{name}` /
    /// `__mutsu_role_id__{name}`, mirroring `mark_punned_role_instance`
    /// in `methods_object_dispatch_new.rs`) disambiguates it the same way
    /// ADR-0060 disambiguates any other role composition's `.WHAT`.
    ///
    /// Used by the `^pun` metamethod (`methods_classhow_dispatch.rs`) and by
    /// MRO emission (`methods_classhow_mro.rs`) for a level that is itself a
    /// punned role (`class C is SomeRole { }`), so `R.^pun === R.new.WHAT`
    /// and an MRO entry for a punned role `eqv`s `R.^pun`
    /// (`roast/6.c/S12-class/mro-6c.t`).
    pub(super) fn punned_role_type_object(
        &mut self,
        role_name: &str,
    ) -> Result<Value, RuntimeError> {
        // A plain role keeps one pun, the persistent `R\0pun` class that
        // `R.m`, `R.new` and `class C is R` all use (#20789), as rakudo keeps
        // one in the role's HOW.
        if let Some(pun) = self.ensure_plain_role_pun_class(role_name)? {
            return Ok(Value::package(Symbol::intern(&pun)));
        }
        if self.role_needs_arguments(role_name) {
            return Err(self.no_role_candidate(role_name, &[]));
        }
        // The pun is registered only so the type object can be described;
        // withdraw it again unless the name was already a class, exactly as
        // every construction path does. Left registered, a later `R.new`
        // resolved `R` as a plain class and built an instance without the
        // role markers, whose `.WHAT` was then not `R.^pun` (Game::Entities
        // keys its component registry by `.^pun` for a role type object and
        // by `.WHAT` for an instance).
        let pre_existing_class = self.types.registry().classes.contains_key(role_name);
        self.ensure_role_punned_to_class(role_name)?;
        if !pre_existing_class {
            self.withdraw_role_pun(role_name);
        }
        let mut mixins: crate::value::MixinOverrides = ValueMap::default().into();
        mixins.insert(MetaNs::Role.owned_key_for_str(role_name), Value::TRUE);
        // Mirrors `mark_punned_role_instance`'s own role-id lookup so a
        // punned instance's `.WHAT` and `^pun`'s return value key to the
        // SAME cache entry (both omit the marker when a role carries no
        // minted id, e.g. mutsu's natively-modelled core roles).
        let role_id = self
            .types.registry()
            .roles
            .get(role_name)
            .map_or(0, |r| r.role_id);
        if role_id != 0 {
            mixins.insert(
                MetaNs::RoleId.owned_key_for_str(role_name),
                Value::int(role_id as i64),
            );
        }
        let base_what = Value::package(Symbol::intern(role_name));
        let base_type_name = base_what.to_string_value();
        let key = crate::value::types::mixin_composition_key(&base_type_name, &mixins);
        let overrides = self.types.mixin_composition_overrides(key, &mixins);
        Ok(Value::mixin_parts(Arc::new(base_what), overrides))
    }
}


impl crate::runtime::resolution_caches::ResolutionCaches {
    /// The symbol a role mixin over a class instance or type object keys as
    /// in a multi-dispatch key: its base class and composition, memoized per
    /// composition node. `None` for any other inner value (an allomorph, a
    /// native value), whose dispatch reads more than the class and the roles.
    // Cost: O(1) on a node seen before; O(r log r) to build the key once,
    // r = composed roles.
    pub(crate) fn mixin_composition_key_sym(
        &mut self,
        inner: &Value,
        mixins: &crate::gc::Gc<crate::value::MixinOverrides>,
    ) -> Option<Symbol> {
        let node = &**mixins as *const crate::value::MixinOverrides as usize;
        if let Some((_, sym)) = self.mixin_key_sym_by_node.get(&node) {
            return Some(*sym);
        }
        let base = match inner.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return None,
        };
        let key = crate::value::types::mixin_composition_key(base.as_str(), mixins);
        let sym = Symbol::intern(&format!("Mixin\u{0}{}\u{0}{}", base.as_str(), key));
        let memo = &mut self.mixin_key_sym_by_node;
        if memo.len() >= 4096 {
            memo.clear();
        }
        memo.insert(node, (mixins.clone(), sym));
        Some(sym)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Get-or-create the shared `Gc<MixinOverrides>` node for a composition
    /// key. Every `.WHAT` call (and every `.^set_name`/`.^name` on a `Mixin`
    /// value, direct or via `.WHAT`) for the same composition resolves to
    /// this exact node, so a rename written into its locked
    /// `MixinOverrides::type_name` slot on one
    /// alias is visible through every other — including instances
    /// constructed AFTER the write (verified against `raku`, see ADR-0060).
    /// The node is shared by threads spawned after it was made, so nothing
    /// may write its `overrides` map in place (#14765).
    ///
    /// On a cache miss, the new node is seeded with `mixins`' filtered
    /// composition markers ([`crate::value::types::filter_composition_markers`])
    /// rather than left empty: `.^name`/`what_type_name` on the `.WHAT`
    /// value itself then synthesizes the right `Base+{Role,...}` display
    /// straight from the shared node, and two different compositions get
    /// content-different (not merely differently-keyed) overrides maps.
    pub(super) fn mixin_composition_overrides(
        &self,
        key: String,
        mixins: &crate::value::MixinOverrides,
    ) -> crate::gc::Gc<crate::value::MixinOverrides> {
        self.registry_mut()
            .mixin_what_cache
            .entry(key)
            .or_insert_with(|| {
                crate::gc::Gc::new(crate::value::types::filter_composition_markers(mixins).into())
            })
            .clone()
    }
}
