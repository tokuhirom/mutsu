//! Which `our`-scoped subs a routine-registry restore puts back
//! (`restore_routine_registry_impl`).
//!
//! An `our sub` outlives the block that declared it, so a block-scope restore
//! re-inserts every `our_scoped_functions` entry the restored functions map
//! lacks: those of the current package, and those the block itself added. That
//! check walks the whole our-scoped table, O(o) per restore, o = `our` subs
//! registered — paid on every exit of a block that declares a routine, so
//! `for ^N { { sub g {} } }` in a program with many `our` subs cost O(N·o)
//! (#9170).
//!
//! When the block did not touch the our-scoped table, the answer depends only
//! on that table, the restored map's content and the current package, and a
//! loop body that declares a routine restores the same map under the same
//! table on every iteration. So the answer for that case is memoized: one
//! entry, keyed by the table itself (an `Arc` the memo holds, so its address
//! cannot be reused for another table while the entry lives), the restored
//! map's version stamp (a version names one content, `runtime::function_table`)
//! and the package.

use super::*;
use crate::runtime::function_table::FunctionTable;
use std::sync::Arc;

type OurTable = rustc_hash::FxHashMap<Symbol, Arc<FunctionDef>>;

/// The last answer [`Interpreter::our_scoped_to_reinstate`] computed for an
/// untouched our-scoped table.
#[derive(Clone, Default)]
pub(crate) struct OurScopedRestoreMemo {
    table: Option<Arc<OurTable>>,
    functions_version: u64,
    package: Option<Symbol>,
    keep: Arc<[(Symbol, Arc<FunctionDef>)]>,
}

impl Interpreter {
    /// The our-scoped subs a restore to `functions` re-inserts: each entry of
    /// `our_scoped_functions` missing from `functions` whose package is the
    /// current one, or that is absent from `snapshot` (the table the scope
    /// started with) — registered by the scope itself.
    // Cost: O(1) when `snapshot` is still the installed table and the same
    // restore was answered before (the steady state of a loop body that
    // declares a routine); otherwise O(o), o = our-scoped subs registered.
    pub(crate) fn our_scoped_to_reinstate(
        &mut self,
        functions: &FunctionTable,
        snapshot: &Arc<OurTable>,
    ) -> Arc<[(Symbol, Arc<FunctionDef>)]> {
        let package = self.current_package_sym();
        let registry = self.types.routines();
        let table = &registry.our_scoped_functions;
        let untouched = Arc::ptr_eq(snapshot, table);
        if untouched {
            let memo = &registry.our_scoped_restore_memo;
            if memo.table.as_ref().is_some_and(|t| Arc::ptr_eq(t, table))
                && memo.functions_version == functions.version()
                && memo.package == Some(package)
            {
                return memo.keep.clone();
            }
        }
        let keep: Arc<[(Symbol, Arc<FunctionDef>)]> = table
            .iter()
            .filter(|(key, def)| {
                !functions.contains_key(key)
                    && (def.package == package || !snapshot.contains_key(*key))
            })
            .map(|(key, def)| (*key, def.clone()))
            .collect();
        let table = table.clone();
        drop(registry);
        if untouched {
            self.types.routines_mut().our_scoped_restore_memo = OurScopedRestoreMemo {
                table: Some(table),
                functions_version: functions.version(),
                package: Some(package),
                keep: keep.clone(),
            };
        }
        keep
    }
}

/// The routines an EVAL restore to `functions` keeps of those the EVAL added
/// (in `current`, absent from `functions`): a routine's
/// `Pkg::EXPORT::<tag>::name` alias is a symbol of the package's EXPORT
/// stash, not a lexical of the EVAL unit, so `M::EXPORT::DEFAULT::<&g>` still
/// answers after an EVAL'd `unit module M` (#17944). The registry's
/// transition memo does not name these keys (`install_export_aliases` writes
/// them directly), so the table is scanned.
// Cost: O(R · k), R = routine-registry entries, k = segments of a key (memo
// hits); run once per EVAL.
pub(crate) fn export_stash_entries(
    current: &FunctionTable,
    functions: &FunctionTable,
) -> Vec<(Symbol, Arc<FunctionDef>)> {
    // `EXPORT::` keys: exported routines never defer (ADR-21203 §2.2).
    current
        .iter_materialized()
        .filter(|(key, _)| !functions.materialized_contains(**key))
        .filter(|(key, _)| {
            crate::qualified::package_ancestors(**key)
                .any(|package| crate::qualified::last_segment(package) == crate::sym!("EXPORT"))
        })
        .map(|(key, def)| (*key, def.clone()))
        .collect()
}

/// What the scope being left added to the bodies of the types it declared: the
/// `sub`s (and their `proto`s) of a `class` body, which belong to the type and
/// are called by its methods wherever the type goes. A method's own inner
/// `sub` is keyed under the class too, but is no record of `class_subs`.
#[derive(Default)]
pub(crate) struct ClassBodyRoutines {
    pub(crate) functions: Vec<(Symbol, Arc<FunctionDef>)>,
    pub(crate) protos: Vec<(Symbol, Arc<FunctionDef>)>,
}

impl Interpreter {
    /// The keys of the routine table that `functions` does not hold.
    // Cost: O(k) when recorded installs alone lead from `functions` to the
    // table, k = those; else O(R), R = routine-registry entries.
    pub(crate) fn routine_keys_missing_from(&self, functions: &FunctionTable) -> Vec<Symbol> {
        let routines = self.types.routines();
        let mut keys = routines
            .fn_transitions
            .keys_installed_since(functions.version(), routines.functions.version())
            .unwrap_or_else(|| routines.functions.keys_materialized().copied().collect());
        keys.retain(|key| !functions.materialized_contains(*key));
        keys
    }

    /// Whether `routine` is an `our` routine of a package other than `GLOBAL`,
    /// where the code around the block would see the name too.
    // Cost: O(1).
    fn is_package_our_proto(&self, routine: Symbol) -> bool {
        crate::qualified::package_parent(routine)
            .is_some_and(|package| !crate::qualified::is_global_package(package))
            && self.types.our_scoped_routines.contains(routine.as_str())
    }

    /// The class-body routines among the keys `touched` that a restore to
    /// `functions` and `protos` would drop, and the candidates of an `our
    /// proto` of a package.
    // Cost: O(t), t = the touched keys (hash probes each), plus O(p), p = the
    // protos registered, for a scope that declared one.
    pub(crate) fn class_body_routines_to_keep(
        &self,
        touched: &[Symbol],
        functions: &FunctionTable,
        protos: &rustc_hash::FxHashMap<Symbol, Arc<FunctionDef>>,
    ) -> ClassBodyRoutines {
        let mut keep = ClassBodyRoutines::default();
        let types = self.types.registry();
        let routines = self.types.routines();
        for &key in touched {
            if functions.materialized_contains(key) {
                continue;
            }
            let routine = Symbol::intern(super::dispatch_resolve::function_key_strip_arity_suffix(
                key.as_str(),
            ));
            let of_class = crate::qualified::package_parent(routine).is_some_and(|package| {
                types
                    .class_subs
                    .get(package.as_str())
                    .is_some_and(|subs| subs.contains_key(routine.as_str()))
            });
            // A `proto` from before the scope has its own candidates; one that
            // the scope declared is another definition by now.
            let proto = routines.proto_functions.get(&routine);
            let declared_here = match (proto, protos.get(&routine)) {
                (Some(now), Some(before)) => !Arc::ptr_eq(now, before),
                (now, _) => now.is_some(),
            };
            let of_our_proto =
                declared_here && key != routine && self.is_package_our_proto(routine);
            if !of_class && !of_our_proto {
                continue;
            }
            if let Some(def) = routines.functions.get_materialized(key) {
                keep.functions.push((key, def.clone()));
            }
            if (of_our_proto || !protos.contains_key(&routine))
                && !keep.protos.iter().any(|(kept, _)| *kept == routine)
                && let Some(def) = proto
            {
                keep.protos.push((routine, def.clone()));
            }
        }
        // An `our proto` without candidates, whose own body answers.
        if routines.proto_functions.len() > protos.len() {
            let fresh = routines.proto_functions.iter().filter(|(key, _)| {
                !protos.contains_key(*key)
                    && !keep.protos.iter().any(|(kept, _)| kept == *key)
                    && self.is_package_our_proto(**key)
            });
            let fresh: Vec<_> = fresh.map(|(key, def)| (*key, def.clone())).collect();
            keep.protos.extend(fresh);
        }
        keep
    }

    /// Keep the `our proto`s of `GLOBAL` that a scope declared, before a
    /// restore to `protos` drops them, as the package's `&name`:
    /// `&OUR::name` and `GLOBAL::<&name>` find them there, and the code around
    /// the scope does not see the bare name.
    // Cost: O(1) when the scope declared no proto; else O(p + c), p = the
    // protos registered, c = the candidates of those kept.
    pub(crate) fn keep_global_our_protos(
        &mut self,
        protos: &rustc_hash::FxHashMap<Symbol, Arc<FunctionDef>>,
    ) {
        let kept: Vec<Symbol> = {
            let routines = self.types.routines();
            if routines.proto_functions.len() <= protos.len() {
                return;
            }
            let fresh = routines.proto_functions.keys().copied();
            fresh.filter(|key| !protos.contains_key(key)).collect()
        };
        for key in kept {
            let global = crate::qualified::package_parent(key)
                .is_some_and(crate::qualified::is_global_package);
            if !global || !self.types.our_scoped_routines.contains(key.as_str()) {
                continue;
            }
            let name = crate::qualified::last_segment(key);
            if let Some(dispatcher) = self.our_proto_value(key) {
                self.set_our_var(format!("&{}", name.as_str()), dispatcher);
            }
        }
    }

    /// The code object of the `our proto` registered as `key`, with its
    /// candidates.
    // Cost: O(c + e), c = the candidates, e = the proto's captured env.
    fn our_proto_value(&self, key: Symbol) -> Option<Value> {
        let routines = self.types.routines();
        let proto = routines.proto_functions.get(&key).cloned()?;
        // A plain `sub` of the name is another routine.
        let plain = routines.functions.get_materialized(key).cloned();
        drop(routines);
        let mut candidates = self.resolve_all_multi_candidates(key.as_str());
        candidates.retain(|def| !plain.as_ref().is_some_and(|plain| Arc::ptr_eq(plain, def)));
        if candidates.is_empty()
            && !crate::runtime::lexical_imports::proto_body_only_dispatches(&proto.body)
        {
            return Some(self.sub_value_from_function_def((*proto).clone()));
        }
        let name = crate::qualified::last_segment(key);
        let dispatcher = self.sub_value_from_multi_candidates(name.as_str(), candidates);
        let dispatcher = self.with_declared_proto(dispatcher, &proto);
        Some(Self::adopt_routine_proto_cell(dispatcher, &proto))
    }
}
