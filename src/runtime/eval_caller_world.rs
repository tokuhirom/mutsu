//! The names an `EVAL` string's calling unit declares that depend only on the
//! type registry, built once and shared by every `EVAL` until the registry's
//! type keys change (ADR-22586 D2).
//!
//! Every `EVAL` used to collect the registry's ~490 type names (and every enum
//! value) into fresh vectors, then insert them one by one into the parser's
//! root scope, into the frontend's `NameScope` and into the core type fold:
//! about 1M instructions per call that grew with the program, not with the
//! snippet. The parser and the frontend now read these shared sets.

use std::cell::RefCell;
use std::sync::Arc;

use super::*;
use crate::parser::CallerTypes;
use crate::scope::CallerWorld;

/// The shared names: the registry's type keys as the parser seeds them, and
/// the frontend's types (lexical mangling stripped) and enum values.
type WorldNames = (Arc<CallerTypes>, Arc<CallerWorld>);

thread_local! {
    static WORLD_NAMES: RefCell<Option<BuiltNames>> = const { RefCell::new(None) };
}

/// The last [`WorldNames`] built on this thread and what it was built from.
struct BuiltNames {
    /// The registry's type-key stamp. A stamp names one key set of the four
    /// type tables process-wide (`registry_gen::next_generation`), so a hit is
    /// exact whichever interpreter on this thread asks.
    stamp: crate::runtime::registry::TypeKeysStamp,
    /// The tables (shared copy-on-write), to find what was declared since.
    classes: crate::runtime::registry::ClassTable,
    roles: crate::runtime::registry::RoleTable,
    subsets: crate::runtime::registry::Sharded<String, Arc<SubsetDef>>,
    names: WorldNames,
}

impl BuiltNames {
    /// Bring the names up to date with a registry that has only gained
    /// classes, roles and subsets since. `false`, with nothing changed, when it
    /// lost one or its enums changed.
    // Cost: O(m), m = the entries of the table shards written since; plus a
    // copy of the names when an `EVAL` still holds them.
    fn extend(&mut self, reg: &crate::runtime::registry::Registry) -> bool {
        let stamp = reg.type_keys_stamp();
        if stamp.2 != self.stamp.2
            || self.classes.keys_added_since(&reg.classes).next().is_some()
            || self.roles.iter_not_in(&reg.roles).next().is_some()
            || self.subsets.iter_not_in(&reg.subsets).next().is_some()
        {
            return false;
        }
        let added: Vec<String> = reg
            .classes
            .keys_added_since(&self.classes)
            .chain(reg.roles.iter_not_in(&self.roles).map(|(name, _)| name))
            .chain(reg.subsets.iter_not_in(&self.subsets).map(|(name, _)| name))
            .cloned()
            .collect();
        let (raw, world) = &mut self.names;
        let world = Arc::make_mut(world);
        for name in &added {
            world.types.insert(source_name(name).to_string());
        }
        Arc::make_mut(raw).extend(added);
        self.stamp = stamp;
        self.classes = reg.classes.clone();
        self.roles = reg.roles.clone();
        self.subsets = reg.subsets.clone();
        true
    }
}

/// The name of a type as the source spells it (a lexical type's key has its
/// declaration's id behind it).
// Cost: O(n), n = length of the key.
fn source_name(key: &str) -> &str {
    key.split('\u{0}').next().unwrap_or(key)
}

/// `MUTSU_EVAL_FULL_RESTORE=1` turns the ADR-22586 fast paths off: every
/// `EVAL` unit takes the full rollback and builds its caller names afresh, as
/// before them.
// Cost: O(1) after the first call.
pub(crate) fn fast_paths_off() -> bool {
    static FORCED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *FORCED.get_or_init(|| std::env::var_os("MUTSU_EVAL_FULL_RESTORE").is_some_and(|v| v == "1"))
}

impl Interpreter {
    /// The registry-derived names an `EVAL`'s parse and frontend start from.
    // Cost: O(1) while the registry's type keys are unchanged since the last
    // call on this thread; O(m) when types were only added, m = the entries of
    // the table shards written since; otherwise O(T + V), T = registry types,
    // V = enum values.
    pub(crate) fn eval_world_names(&self) -> WorldNames {
        let stamp = self.types.registry().type_keys_stamp();
        if !fast_paths_off()
            && let Some(hit) = WORLD_NAMES.with(|cache| {
                let mut cache = cache.borrow_mut();
                let built = cache.as_mut()?;
                (built.stamp == stamp || built.extend(&self.types.registry()))
                    .then(|| built.names.clone())
            })
        {
            #[cfg(debug_assertions)]
            {
                let fresh = self.build_eval_world_names();
                debug_assert!(
                    *fresh.0 == *hit.0
                        && fresh.1.types == hit.1.types
                        && fresh.1.terms == hit.1.terms,
                    "ADR-22586 D2: cached EVAL caller names differ from the registry's"
                );
            }
            return hit;
        }
        let built = self.build_eval_world_names();
        let reg = self.types.registry();
        // Another thread may have declared a type meanwhile.
        if reg.type_keys_stamp() == stamp {
            let entry = BuiltNames {
                stamp,
                classes: reg.classes.clone(),
                roles: reg.roles.clone(),
                subsets: reg.subsets.clone(),
                names: built.clone(),
            };
            WORLD_NAMES.with(|cache| *cache.borrow_mut() = Some(entry));
        }
        built
    }

    // Cost: O(T + V), T = registry types, V = enum values.
    fn build_eval_world_names(&self) -> WorldNames {
        let raw: CallerTypes = self
            .types
            .collect_eval_user_type_names()
            .into_iter()
            .collect();
        let types = raw.iter().map(|n| source_name(n).to_string()).collect();
        let mut terms = rustc_hash::FxHashSet::default();
        for (owner, variants) in &self.types.registry().enum_types {
            // As the source spells a `my enum` (`E\0<id>`).
            let owner = owner
                .split_once('\u{0}')
                .map_or(owner.as_str(), |(name, _)| name);
            for (variant, _) in variants {
                terms.insert(variant.clone());
                terms.insert(
                    crate::qualified::qualified(Symbol::intern(owner), Symbol::intern(variant))
                        .resolve()
                        .to_string(),
                );
            }
        }
        terms.retain(|name: &String| !crate::rakuast::frontend::is_setting_term(name));
        (Arc::new(raw), Arc::new(CallerWorld { types, terms }))
    }

    /// The packages and modules the caller of an `EVAL` knows, whose members its
    /// parse cannot judge.
    // Cost: O(p), p = the packages.
    pub(super) fn eval_caller_packages(&self) -> Vec<String> {
        let registry = self.types.registry();
        let stubs = registry.package_stubs.iter();
        registry
            .package_kinds
            .keys()
            .chain(stubs)
            .cloned()
            .collect()
    }

    /// [`Self::eval_world_names`] restricted to the names `visible` keeps, for
    /// a unit that does not see every type the registry holds (a REPL
    /// session's, `session_hidden_type_names`). Not cached: rare.
    // Cost: O(T + V).
    pub(crate) fn eval_world_names_where(&self, visible: impl Fn(&String) -> bool) -> WorldNames {
        let (raw, world) = self.eval_world_names();
        (
            Arc::new(raw.iter().filter(|n| visible(n)).cloned().collect()),
            Arc::new(CallerWorld {
                types: world.types.iter().filter(|n| visible(n)).cloned().collect(),
                terms: world.terms.clone(),
            }),
        )
    }
}
