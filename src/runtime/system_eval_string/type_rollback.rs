//! The type-registry half of an `EVAL` unit's rollback (ADR-22586 D1): the
//! snapshot taken before the unit runs, and the restore after it, which
//! skips every table the unit did not write.

use super::*;
use crate::symbol::Symbol;

/// The type-registry tables an `EVAL` unit may declare into, as they were
/// before it ran. Every table is copy-on-write, so taking this is O(1) per
/// table.
pub(crate) struct EvalTypeSnapshot {
    roles: crate::runtime::registry::RoleTable,
    user_declared_roles: crate::runtime::registry_cow_table::CowTable<rustc_hash::FxHashSet<String>>,
    role_candidates: crate::runtime::registry::Sharded<String, crate::runtime::registry_cow_table::CowTable<Vec<RoleCandidateDef>>>,
    role_type_params: crate::runtime::registry::Sharded<String, Vec<String>>,
    role_parents: crate::runtime::registry::Sharded<String, Vec<String>>,
    role_hides: crate::runtime::registry::Sharded<String, Vec<String>>,
    classes: crate::runtime::registry_class_table::ClassTable,
    method_rows: crate::runtime::registry_method_table::MethodRowsSnapshot,
    hidden_classes: crate::runtime::registry_cow_table::CowTable<rustc_hash::FxHashSet<String>>,
    implementation_detail_types:
        crate::runtime::registry_cow_table::CowTable<rustc_hash::FxHashSet<String>>,
    hidden_defer_parents: crate::runtime::registry::Sharded<String, rustc_hash::FxHashSet<String>>,
    class_composed_roles: crate::runtime::registry_composed_role_table::ComposedRoleTable,
    class_direct_composed_roles: crate::runtime::registry_composed_role_table::ComposedRoleTable,
    class_role_param_bindings: crate::runtime::registry::Sharded<String, rustc_hash::FxHashMap<String, Value>>,
}

impl Interpreter {
    /// Take the [`EvalTypeSnapshot`] for the unit about to run. It only reads
    /// the registry: a write would tell every memo kept under
    /// `Registry::type_stamp` that the types changed, at each `EVAL` (#25382).
    // Cost: O(t) for the tables (reference-count bumps).
    pub(crate) fn snapshot_eval_types(&self) -> EvalTypeSnapshot {
        let roles_snapshot = self.types.registry().roles.clone();
        let user_declared_roles_snapshot = self.types.registry().user_declared_roles.clone();
        let role_candidates_snapshot = self.types.registry().role_candidates.clone();
        let role_type_params_snapshot = self.types.registry().role_type_params.clone();
        let role_parents_snapshot = self.types.registry().role_parents.clone();
        let role_hides_snapshot = self.types.registry().role_hides.clone();
        let classes_snapshot = self.types.registry().classes.clone();
        // ADR-0019 F4c-9b: `classes_snapshot` carries no method rows, so the
        // canonical table is kept beside it, before the EVAL can change or
        // clear it, for the resurrected-class repair below to restore from.
        let method_rows_snapshot = self.types.registry().method_rows_snapshot();
        let hidden_classes_snapshot = self.types.registry().hidden_classes.clone();
        let implementation_detail_types =
            self.types.registry().implementation_detail_types.clone();
        let hidden_defer_parents_snapshot = self.types.registry().hidden_defer_parents.clone();
        let class_composed_roles_snapshot = self.types.registry().class_composed_roles.clone();
        let class_direct_composed_roles_snapshot =
            self.types.registry().class_direct_composed_roles.clone();
        let class_role_param_bindings_snapshot = self.types.registry().class_role_param_bindings.clone();
        EvalTypeSnapshot {
            roles: roles_snapshot,
            user_declared_roles: user_declared_roles_snapshot,
            role_candidates: role_candidates_snapshot,
            role_type_params: role_type_params_snapshot,
            role_parents: role_parents_snapshot,
            role_hides: role_hides_snapshot,
            classes: classes_snapshot,
            hidden_classes: hidden_classes_snapshot,
            implementation_detail_types,
            hidden_defer_parents: hidden_defer_parents_snapshot,
            class_composed_roles: class_composed_roles_snapshot,
            class_direct_composed_roles: class_direct_composed_roles_snapshot,
            class_role_param_bindings: class_role_param_bindings_snapshot,
            method_rows: method_rows_snapshot,
        }
    }

    /// Put the type registry and the environment's type entries back after
    /// an `EVAL` unit ran, keeping what the caller may still see: a role
    /// the unit returned, and declarations another thread made meanwhile.
    /// `failed_classes` are the classes whose declaration died in the unit
    /// (a trait or `BEGIN` that throws): they are discarded with the unit, as
    /// rakudo does, so a later `EVAL` can declare the name again. A class the
    /// caller already had (an `augment` that died) is not new, so it keeps
    /// its snapshot.
    // Cost: O(t + w) when the unit wrote no type table (t = tables, w = the
    // unit's own environment entries); O(t + w + m) when it declared no role
    // and no class of it failed, m = the entries of the shards it wrote;
    // otherwise O(T + E), T = registry types, E = environment entries.
    pub(crate) fn restore_eval_types(
        &mut self,
        snap: EvalTypeSnapshot,
        result: &Result<Value, RuntimeError>,
        failed_classes: &HashSet<String>,
        current_env: &crate::env::Env,
        env_snapshot: &crate::env::Env,
    ) {
        let eval_role_names: std::collections::HashSet<String> = current_env
            .keys()
            .filter_map(|key| key.strip_prefix_str("__mutsu_eval_role::"))
            .collect();
        if eval_role_names.is_empty()
            && failed_classes.is_empty()
            && !crate::runtime::eval_caller_world::fast_paths_off()
            && self.eval_type_tables_unchanged(&snap)
        {
            self.restore_unwritten_eval_types(current_env, env_snapshot);
            return;
        }
        if eval_role_names.is_empty()
            && failed_classes.is_empty()
            && !crate::runtime::eval_caller_world::fast_paths_off()
        {
            self.refill_eval_types(&snap);
            self.restore_unwritten_eval_types(current_env, env_snapshot);
            return;
        }
        // An EVAL may return a role type object (`my $r = EVAL 'unit role R;'`).
        // That object remains usable by its caller, so preserve exactly that
        // role's registry entries while isolating every other EVAL-local role.
        let returned_role_names: std::collections::HashSet<String> = result
            .as_ref()
            .ok()
            .and_then(|value| match value.view() {
                crate::value::ValueView::Package(name)
                    if eval_role_names.contains(name.as_str()) =>
                {
                    Some(name.resolve())
                }
                _ => None,
            })
            .into_iter()
            .collect();
        let current_roles = self.types.registry().roles.clone();
        let keep_role =
            |name: &str| !eval_role_names.contains(name) || returned_role_names.contains(name);
        let is_eval_role_artifact = |name: &str| {
            eval_role_names.iter().any(|role| {
                !returned_role_names.contains(role)
                    && (name == role
                        || name
                            .strip_prefix(role)
                            .is_some_and(|suffix| suffix.starts_with('[')))
            })
        };
        // A class whose declaration died while the unit compiled it (a trait or
        // `BEGIN` that throws) is discarded with the unit, as rakudo does, so
        // a later `EVAL` can declare the name again. A class the caller already
        // had (an `augment` that died) is not new, so it keeps its snapshot.
        let mut current_classes = self.types.registry().classes.clone();
        current_classes.retain_names(|name| !is_eval_role_artifact(name) && !failed_classes.contains(name));
        let current_type_keys: rustc_hash::FxHashSet<String> = current_roles
            .keys()
            .filter(|name| keep_role(name))
            .chain(current_classes.keys())
            .cloned()
            .collect();
        let snapshot_type_keys: rustc_hash::FxHashSet<String> = snap.roles
            .keys()
            .chain(snap.classes.keys())
            .cloned()
            .collect();
        // ADR-0019 F4c-8(b): the classes whose canonical method table
        // actually needs a registry re-derive after the `classes = snapshot;
        // classes.extend(current)` merge below -- computed now, before that
        // merge consumes `snap.classes`. `extend` makes `current` win
        // for every key `current` has, so the merge's only real effect is
        // *resurrecting* keys the EVAL removed (`withdraw_role_pun`, ...);
        // every other class's
        // `method_entries` rows are already correct, kept in sync live by
        // whatever ran during the EVAL itself.
        let resurrected_classes: Vec<String> = snap.classes
            .keys()
            .filter(|name| !current_classes.contains_key(name))
            .cloned()
            .collect();
        // The merge is `snapshot` overlaid with what the EVAL left (minus its
        // own lexical artifacts), done in place under ONE write guard: the
        // registry is shared by every thread (ADR-17216), and a declaration
        // another thread made while this EVAL ran must survive it. Reading
        // the tables and writing a merged copy back in separate steps lost
        // such a declaration.
        {
            let mut guard = self.types.registry_mut();
            let reg = &mut *guard;
            reg.roles.retain(|name, _| keep_role(name));
            refill(&mut reg.roles, &snap.roles);
            reg.role_candidates.retain(|name, _| keep_role(name));
            refill(&mut reg.role_candidates, &snap.role_candidates);
            reg.role_type_params.retain(|name, _| keep_role(name));
            refill(&mut reg.role_type_params, &snap.role_type_params);
            reg.role_parents.retain(|name, _| keep_role(name));
            refill(&mut reg.role_parents, &snap.role_parents);
            reg.role_hides.retain(|name, _| keep_role(name));
            refill(&mut reg.role_hides, &snap.role_hides);
            reg.classes
                .retain_names(|name| !is_eval_role_artifact(name) && !failed_classes.contains(name));
            reg.classes.refill_from(&snap.classes);
            reg.hidden_classes
                .retain(|name| !failed_classes.contains(name));
            reg.hidden_classes
                .extend(snap.hidden_classes.iter().cloned());
            reg.implementation_detail_types
                .retain(|name| !failed_classes.contains(name));
            reg.implementation_detail_types
                .extend(snap.implementation_detail_types.iter().cloned());
            refill(
                &mut reg.hidden_defer_parents,
                &snap.hidden_defer_parents,
            );
            let drops_composition = |name: &str, roles: &Vec<String>| {
                is_eval_role_artifact(name)
                    || failed_classes.contains(name)
                    || roles.iter().any(|role| eval_role_names.contains(role))
            };
            reg.class_composed_roles
                .retain(|name, roles| !drops_composition(name, roles));
            reg.class_composed_roles.refill_from(&snap.class_composed_roles);
            reg.class_direct_composed_roles
                .retain(|name, roles| !drops_composition(name, roles));
            reg.class_direct_composed_roles.refill_from(&snap.class_direct_composed_roles);
            reg.class_role_param_bindings
                .retain(|name, _| !is_eval_role_artifact(name) && !failed_classes.contains(name));
            refill(
                &mut reg.class_role_param_bindings,
                &snap.class_role_param_bindings,
            );
            // The roles this EVAL declared are not user-declared outside it;
            // another thread's are.
            reg.user_declared_roles
                .retain(|name| !eval_role_names.contains(name));
            reg.user_declared_roles
                .extend(snap.user_declared_roles.iter().cloned());
        }
        // ADR-0019 F4c-8(b): this used to loop over every class in the
        // registry (O(all classes) x O(total table rows), to repair at most
        // a handful of owners); scoping to `resurrected_classes` (computed
        // above, before the merge) is O(resurrected) instead. Every other
        // class's `method_entries` rows are already correct and untouched
        // by the snapshot/extend dance.
        // The method rows a discarded class registered before it died.
        for class_name in failed_classes {
            let owner = crate::symbol::Symbol::intern(class_name);
            self.types.registry_mut().restore_user_method_rows(owner, Vec::new());
        }
        for class_name in resurrected_classes {
            let owner = crate::symbol::Symbol::intern(&class_name);
            let rows = snap.method_rows.rows_for_owner(owner);
            self.types.registry_mut().restore_user_method_rows(owner, rows);
            self.types.registry_mut().sync_accessor_entries(owner);
        }
        for key in current_type_keys.union(&snapshot_type_keys) {
            if let Some(value) = current_env.get(key).cloned() {
                self.env.insert(key.clone(), value);
            } else if let Some(value) = env_snapshot.get(key).cloned() {
                self.env.insert(key.clone(), value);
            } else {
                self.env.remove(key);
            }
        }
    }

    /// The registry half of [`Self::restore_eval_types`] for a unit that
    /// leaves every type it declared to its caller: only what it removed
    /// (`withdraw_role_pun`, ...) goes back.
    // Cost: O(t + m + l), t = tables, m = the entries of the shards written
    // since the snapshot, l = the method rows of the classes that go back.
    fn refill_eval_types(&mut self, snap: &EvalTypeSnapshot) {
        /// Put back the members of `snapshot` the set lost.
        fn refill_set(
            set: &mut crate::runtime::registry_cow_table::CowTable<rustc_hash::FxHashSet<String>>,
            snapshot: &crate::runtime::registry_cow_table::CowTable<rustc_hash::FxHashSet<String>>,
        ) {
            if set.shares_with(snapshot) {
                return;
            }
            let lost: Vec<String> = snapshot.difference(set).cloned().collect();
            if !lost.is_empty() {
                set.extend(lost);
            }
        }
        let lost_classes: Vec<String> = {
            let mut guard = self.types.registry_mut();
            let reg = &mut *guard;
            let lost = snap.classes.keys_added_since(&reg.classes).cloned().collect();
            refill(&mut reg.roles, &snap.roles);
            refill(&mut reg.role_candidates, &snap.role_candidates);
            refill(&mut reg.role_type_params, &snap.role_type_params);
            refill(&mut reg.role_parents, &snap.role_parents);
            refill(&mut reg.role_hides, &snap.role_hides);
            reg.classes.refill_from(&snap.classes);
            refill_set(&mut reg.hidden_classes, &snap.hidden_classes);
            refill_set(
                &mut reg.implementation_detail_types,
                &snap.implementation_detail_types,
            );
            refill(&mut reg.hidden_defer_parents, &snap.hidden_defer_parents);
            reg.class_composed_roles.refill_from(&snap.class_composed_roles);
            reg.class_direct_composed_roles
                .refill_from(&snap.class_direct_composed_roles);
            refill(
                &mut reg.class_role_param_bindings,
                &snap.class_role_param_bindings,
            );
            refill_set(&mut reg.user_declared_roles, &snap.user_declared_roles);
            lost
        };
        for class_name in lost_classes {
            let owner = Symbol::intern(&class_name);
            let rows = snap.method_rows.rows_for_owner(owner);
            let mut reg = self.types.registry_mut();
            reg.restore_user_method_rows(owner, rows);
            reg.sync_accessor_entries(owner);
        }
    }

    /// Take back the bindings of the lexical types an `EVAL` unit declared
    /// (`my subset Str`, `my enum Str`): they end with the unit, and the name
    /// is again whatever it was in the caller's `env_snapshot` (#24384). The
    /// keys of such an enum, bare and as `E::key`, end with it (#25444).
    // Cost: O(w), w = environment entries of the frame's own tier.
    pub(super) fn end_eval_lexical_types(&mut self, env_snapshot: &crate::env::Env) {
        if self.env.ptr_eq(env_snapshot) {
            return;
        }
        let storage_of = |value: &Value| match value.view() {
            crate::value::ValueView::Package(storage) => Some(storage),
            _ => None,
        };
        let enum_of = |value: &Value| match value.view() {
            crate::value::ValueView::Enum { enum_type, .. } => Some(enum_type),
            _ => None,
        };
        let ends_with_enum = |key: Symbol, value: &Value| {
            enum_of(value).is_some_and(|storage| {
                storage.with_str(|text| text.contains('\u{0}'))
                    && key.with_str(|text| {
                        crate::runtime::enum_bare_names::is_enum_bare_key(text)
                            || crate::qualified::is_qualified(key)
                    })
                    && env_snapshot.get_sym(key).and_then(enum_of) != Some(storage)
            })
        };
        let ended: Vec<Symbol> = self
            .env
            .overlay_iter()
            .filter(|(key, value)| {
                storage_of(value).is_some_and(|storage| {
                    is_site_key_of(storage, **key)
                        && env_snapshot.get_sym(**key).and_then(storage_of) != Some(storage)
                }) || ends_with_enum(**key, value)
            })
            .map(|(key, _)| *key)
            .collect();
        for key in ended {
            match env_snapshot.get_sym(key).cloned() {
                Some(value) => {
                    self.env.insert_sym(key, value);
                }
                None => {
                    self.env.remove_sym(key);
                }
            }
        }
    }

    /// Whether the unit wrote none of the type tables `snap` holds: each is
    /// still the very copy-on-write table the snapshot shares (a write
    /// through `DerefMut` replaces it).
    // Cost: O(1).
    fn eval_type_tables_unchanged(&self, snap: &EvalTypeSnapshot) -> bool {
        let reg = self.types.registry();
        reg.user_declared_roles.shares_with(&snap.user_declared_roles)
            && reg.roles.shares_with(&snap.roles)
            && reg.role_candidates.shares_with(&snap.role_candidates)
            && reg.role_type_params.shares_with(&snap.role_type_params)
            && reg.role_parents.shares_with(&snap.role_parents)
            && reg.role_hides.shares_with(&snap.role_hides)
            && reg.classes.shares_with(&snap.classes)
            && reg.hidden_classes.shares_with(&snap.hidden_classes)
            && reg
                .implementation_detail_types
                .shares_with(&snap.implementation_detail_types)
            && reg.hidden_defer_parents.shares_with(&snap.hidden_defer_parents)
            && reg.class_composed_roles.shares_with(&snap.class_composed_roles)
            && reg.class_direct_composed_roles.shares_with(&snap.class_direct_composed_roles)
            && reg.class_role_param_bindings.shares_with(&snap.class_role_param_bindings)
    }

    /// The environment half of [`Self::restore_eval_types`] once the registry
    /// is the caller's: only the environment entries of type names the unit
    /// deleted go back. The full restore re-sets every type name's entry; for a name
    /// the unit did not delete that writes back the value it already reads.
    // Cost: O(w), w = environment entries the unit's own tier wrote or
    // deleted. A deletion of a name some
    // lower tier (parent chain, base, capture fallback) still holds leaves a
    // tombstone, so the overlay and the tombstones see every deletion.
    fn restore_unwritten_eval_types(
        &mut self,
        current_env: &crate::env::Env,
        env_snapshot: &crate::env::Env,
    ) {
        let deleted: Vec<Symbol> = if current_env.ptr_eq(env_snapshot)
            && current_env.tombstoned_keys().next().is_none()
        {
            Vec::new()
        } else {
            let reg = self.types.registry();
            let is_type = |key: &Symbol| {
                key.with_str(|name| reg.classes.contains_key(name) || reg.roles.contains_key(name))
            };
            env_snapshot
                .overlay_iter()
                .map(|(key, _)| *key)
                .chain(current_env.tombstoned_keys())
                .filter(|key| current_env.get_sym(*key).is_none() && is_type(key))
                .collect()
        };
        for key in deleted {
            if let Some(value) = env_snapshot.get_sym(key).cloned() {
                self.env.insert_sym(key, value);
            }
        }
        #[cfg(debug_assertions)]
        {
            let reg = self.types.registry();
            for name in reg.classes.keys().chain(reg.roles.keys()) {
                let key = Symbol::intern(name);
                debug_assert_eq!(
                    self.env.get_sym(key).is_some(),
                    current_env.get_sym(key).is_some() || env_snapshot.get_sym(key).is_some(),
                    "ADR-22586 D1: EVAL rollback fast path lost the entry of type {name}"
                );
            }
        }
    }
}

/// Put back every entry of `snapshot` whose key `table` lost.
// Cost: O(m), m = the entries of the shards written since the snapshot.
fn refill<K, V>(
    table: &mut crate::runtime::registry::Sharded<K, V>,
    snapshot: &crate::runtime::registry::Sharded<K, V>,
) where
    K: std::hash::Hash + Eq + Clone,
    V: Clone,
{
    let lost: Vec<(K, V)> = snapshot
        .iter_not_in(table)
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect();
    for (key, value) in lost {
        table.insert(key, value);
    }
}

/// Whether `storage` is the declaration-site key (`Owner::Name\u{0}<id>`) of a
/// lexical type spelled `name`.
// Cost: O(n), n = length of the key.
fn is_site_key_of(storage: Symbol, name: Symbol) -> bool {
    storage.with_str(|text| text.contains('\u{0}'))
        && crate::qualified::unqualified_part(storage)
            .as_str()
            .split_once('\u{0}')
            .is_some_and(|(spelled, _)| name.with_str(|name| name == spelled))
}
