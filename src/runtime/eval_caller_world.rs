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
    /// The last [`WorldNames`] built on this thread and the registry type-key
    /// stamp it was built under. A stamp names one key set of the four type
    /// tables process-wide (`registry_gen::next_generation`), so a hit is
    /// exact whichever interpreter on this thread asks.
    static WORLD_NAMES: RefCell<Option<(crate::runtime::registry::TypeKeysStamp, WorldNames)>> =
        const { RefCell::new(None) };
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
    // call on this thread; otherwise O(T + V), T = registry types, V = enum
    // values.
    pub(crate) fn eval_world_names(&self) -> WorldNames {
        let stamp = self.types.registry().type_keys_stamp();
        if !fast_paths_off()
            && let Some(hit) = WORLD_NAMES.with(|cache| {
                cache
                    .borrow()
                    .as_ref()
                    .filter(|(at, _)| *at == stamp)
                    .map(|(_, names)| names.clone())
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
        WORLD_NAMES.with(|cache| *cache.borrow_mut() = Some((stamp, built.clone())));
        built
    }

    // Cost: O(T + V), T = registry types, V = enum values.
    fn build_eval_world_names(&self) -> WorldNames {
        let raw: CallerTypes = self
            .types
            .collect_eval_user_type_names()
            .into_iter()
            .collect();
        let types = raw
            .iter()
            .map(|n| n.split('\u{0}').next().unwrap_or(n).to_string())
            .collect();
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
