//! The plan a call of an imported multi family settles on, remembered per
//! dispatcher value and argument types (ADR-18580 Amendment 2, #22600).
//!
//! A lexically imported family is bound as a dispatcher value, and its call
//! asks a chain of questions (is the family live by name, does a `proto` body
//! run first, ...) whose answers do not change between two calls of the same
//! dispatcher with the same argument types. An entry says "that chain ended at
//! the captured candidates, with this plan"; everything that depends on the
//! argument values (`where` clauses, the winner's bind, the redispatch frame)
//! still runs per call.
//!
//! The table owns nothing: the dispatcher and the plan are held weakly, so an
//! entry never delays the release of a captured environment, and an address
//! cannot be reused while a weak handle names it. Its size is fixed.

use crate::gc::{Gc, WeakGc};
use crate::runtime::multi_dispatch_plan::BareMultiPlan;
use crate::symbol::Symbol;
use crate::value::SubData;
use std::sync::{Arc, Weak};

/// Entries kept, a power of two.
const SLOTS: usize = 64;

/// The tables a recorded answer was read from, by generation.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) struct ImportedMultiWorld {
    pub(crate) functions: u64,
    pub(crate) protos: u64,
    pub(crate) subsets: usize,
    pub(crate) operator_imports: u64,
}

/// Where the call is made from.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) struct ImportedMultiScope {
    pub(crate) package: Symbol,
    pub(crate) lexical_package: Option<Symbol>,
    pub(crate) unit: Symbol,
}

/// The question an entry answers.
pub(crate) struct ImportedMultiKey {
    pub(crate) dispatcher: WeakGc<SubData>,
    pub(crate) world: ImportedMultiWorld,
    pub(crate) scope: ImportedMultiScope,
    pub(crate) arg_keys: Vec<Symbol>,
}

struct Entry {
    key: ImportedMultiKey,
    plan: Weak<BareMultiPlan>,
}

/// The name a refused dispatcher's family goes by from one scope: `None` when
/// the call is not one of a package's `Pkg::name`.
type FamilyName = (ImportedMultiScope, Option<Symbol>);

struct Refused {
    dispatcher: WeakGc<SubData>,
    world: ImportedMultiWorld,
    /// Not asked yet, or the answer for the last scope that asked.
    family: Option<FamilyName>,
}

/// See the module docs.
#[derive(Default)]
pub(crate) struct ImportedMultiCache {
    entries: Vec<Option<Entry>>,
    /// Dispatchers whose calls never reach the captured candidates' plan: a
    /// call of one skips the argument keys.
    refused: Vec<Option<Refused>>,
    /// The key of the call the import lane is making, until the dispatcher's
    /// call or another route takes it.
    pub(crate) armed: Option<ImportedMultiKey>,
    /// The armed key, once the dispatcher's call went to its captured
    /// candidates with nothing run before them.
    pub(crate) granted: Option<ImportedMultiKey>,
    /// Whether an armed call recorded its plan since the last arming.
    pub(crate) recorded: bool,
}

fn dispatcher_slot(ptr: *const SubData) -> usize {
    ((ptr as usize as u64 >> 4).wrapping_mul(0x9E37_79B9_7F4A_7C15) >> 58) as usize
}

/// The slot of a call. The scope is part of it: two packages calling one
/// imported family in turn would otherwise evict each other on every call.
// Cost: O(a), a = argument keys.
fn entry_slot(ptr: *const SubData, scope: ImportedMultiScope, arg_keys: &[Symbol]) -> usize {
    let mix = |h: u64, key: Symbol| {
        (h.rotate_left(5) ^ u64::from(key.id())).wrapping_mul(0x9E37_79B9_7F4A_7C15)
    };
    let mut h = mix(mix(ptr as usize as u64 >> 4, scope.package), scope.unit);
    for &key in arg_keys {
        h = mix(h, key);
    }
    (h >> 58) as usize
}

impl ImportedMultiCache {
    /// Whether a call of `dispatcher` in `world` was seen to take a route the
    /// table does not hold.
    // Cost: O(1).
    pub(crate) fn is_refused(&self, dispatcher: &Gc<SubData>, world: ImportedMultiWorld) -> bool {
        self.refusal(dispatcher, world).is_some()
    }

    // Cost: O(1).
    fn refusal(&self, dispatcher: &Gc<SubData>, world: ImportedMultiWorld) -> Option<&Refused> {
        let ptr = Gc::as_ptr(dispatcher);
        self.refused
            .get(dispatcher_slot(ptr))?
            .as_ref()
            .filter(|r| r.dispatcher.as_ptr() == ptr && r.world == world)
    }

    /// The remembered family name of a refused dispatcher called from `scope`,
    /// or `None` when it was not asked there.
    // Cost: O(1).
    pub(crate) fn family_name(
        &self,
        dispatcher: &Gc<SubData>,
        world: ImportedMultiWorld,
        scope: ImportedMultiScope,
    ) -> Option<Option<Symbol>> {
        let (asked, name) = self.refusal(dispatcher, world)?.family?;
        (asked == scope).then_some(name)
    }

    /// Remember the family name of a refused dispatcher.
    // Cost: O(1).
    pub(crate) fn set_family_name(
        &mut self,
        dispatcher: &Gc<SubData>,
        world: ImportedMultiWorld,
        scope: ImportedMultiScope,
        name: Option<Symbol>,
    ) {
        if self.is_refused(dispatcher, world)
            && let Some(Some(refused)) = self
                .refused
                .get_mut(dispatcher_slot(Gc::as_ptr(dispatcher)))
        {
            refused.family = Some((scope, name));
        }
    }

    // Cost: O(1).
    pub(crate) fn refuse(&mut self, dispatcher: &Gc<SubData>, world: ImportedMultiWorld) {
        if self.refused.is_empty() {
            self.refused.resize_with(SLOTS, || None);
        }
        self.refused[dispatcher_slot(Gc::as_ptr(dispatcher))] = Some(Refused {
            dispatcher: Gc::downgrade(dispatcher),
            world,
            family: None,
        });
    }

    /// The plan recorded for this call, if it is still alive.
    // Cost: O(a), a = argument keys.
    pub(crate) fn plan(
        &self,
        dispatcher: &Gc<SubData>,
        world: ImportedMultiWorld,
        scope: ImportedMultiScope,
        arg_keys: &[Symbol],
    ) -> Option<Arc<BareMultiPlan>> {
        let ptr = Gc::as_ptr(dispatcher);
        let entry = self.entries.get(entry_slot(ptr, scope, arg_keys))?.as_ref()?;
        if entry.key.dispatcher.as_ptr() != ptr
            || entry.key.world != world
            || entry.key.scope != scope
            || entry.key.arg_keys != arg_keys
        {
            return None;
        }
        entry.plan.upgrade()
    }

    /// Record `plan` for `key`, over whatever its slot held.
    // Cost: O(a), a = argument keys.
    pub(crate) fn record(&mut self, key: ImportedMultiKey, plan: &Arc<BareMultiPlan>) {
        if self.entries.is_empty() {
            self.entries.resize_with(SLOTS, || None);
        }
        self.recorded = true;
        let slot = entry_slot(key.dispatcher.as_ptr(), key.scope, &key.arg_keys);
        self.entries[slot] = Some(Entry {
            key,
            plan: Arc::downgrade(plan),
        });
    }
}

/// Whether the table is on (`MUTSU_IMPORTED_MULTI_CACHE=off` turns it off).
// Cost: O(1) after the first call.
#[inline]
pub(crate) fn enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        !matches!(std::env::var("MUTSU_IMPORTED_MULTI_CACHE").ok().as_deref(), Some(v)
            if v == "0" || v.eq_ignore_ascii_case("off"))
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::{Value, ValueView};

    fn world(functions: u64) -> ImportedMultiWorld {
        ImportedMultiWorld {
            functions,
            protos: 0,
            subsets: 0,
            operator_imports: 0,
        }
    }

    fn scope() -> ImportedMultiScope {
        let global = Symbol::intern("GLOBAL");
        ImportedMultiScope {
            package: global,
            lexical_package: None,
            unit: global,
        }
    }

    fn key(dispatcher: &Gc<SubData>, arg_keys: &[Symbol]) -> ImportedMultiKey {
        ImportedMultiKey {
            dispatcher: Gc::downgrade(dispatcher),
            world: world(1),
            scope: scope(),
            arg_keys: arg_keys.to_vec(),
        }
    }

    /// A dispatcher holding `held` in its captured environment.
    fn dispatcher(held: Value) -> Gc<SubData> {
        let mut env = crate::env::Env::new();
        env.insert("held".to_string(), held);
        let value = Value::make_sub(
            Symbol::intern("GLOBAL"),
            Symbol::intern("f"),
            Vec::new(),
            Vec::new(),
            Vec::new(),
            false,
            env,
        );
        match value.view() {
            ValueView::Sub(data) => (*data).clone(),
            _ => unreachable!("make_sub answers a Sub"),
        }
    }

    #[test]
    fn an_entry_answers_only_its_own_question() {
        let mut cache = ImportedMultiCache::default();
        let int = [Symbol::intern("Int")];
        let d = dispatcher(Value::int(1));
        let plan = Arc::new(BareMultiPlan::empty_for_tests());
        cache.record(key(&d, &int), &plan);
        assert!(cache.plan(&d, world(1), scope(), &int).is_some());
        assert!(cache.plan(&d, world(2), scope(), &int).is_none());
        assert!(
            cache
                .plan(&d, world(1), scope(), &[Symbol::intern("Str")])
                .is_none()
        );
        let other = dispatcher(Value::int(1));
        assert!(cache.plan(&other, world(1), scope(), &int).is_none());
    }

    #[test]
    fn an_entry_keeps_neither_the_dispatcher_nor_the_plan() {
        let mut cache = ImportedMultiCache::default();
        let int = [Symbol::intern("Int")];
        let held = Gc::new(crate::value::ArrayData::new(Vec::new()));
        let watch = Gc::downgrade(&held);
        let d = dispatcher(Value::array_with_kind(held, crate::value::ArrayKind::List));
        let plan = Arc::new(BareMultiPlan::empty_for_tests());
        cache.record(key(&d, &int), &plan);
        cache.refuse(&d, world(1));
        assert!(watch.upgrade().is_some());
        drop(plan);
        assert!(cache.plan(&d, world(1), scope(), &int).is_none());
        drop(d);
        assert!(watch.upgrade().is_none(), "the captured value is released");
    }

    #[test]
    fn a_family_name_belongs_to_its_scope_and_refusal() {
        let mut cache = ImportedMultiCache::default();
        let d = dispatcher(Value::int(1));
        let name = Some(Symbol::intern("M::f"));
        cache.set_family_name(&d, world(1), scope(), name);
        assert_eq!(cache.family_name(&d, world(1), scope()), None);
        cache.refuse(&d, world(1));
        assert_eq!(cache.family_name(&d, world(1), scope()), None);
        cache.set_family_name(&d, world(1), scope(), name);
        assert_eq!(cache.family_name(&d, world(1), scope()), Some(name));
        assert_eq!(cache.family_name(&d, world(2), scope()), None);
        let elsewhere = ImportedMultiScope {
            package: Symbol::intern("Other"),
            ..scope()
        };
        assert_eq!(cache.family_name(&d, world(1), elsewhere), None);
    }

    #[test]
    fn callers_in_different_packages_do_not_share_a_slot() {
        let num = [Symbol::intern("Num"), Symbol::intern("Num")];
        let d = dispatcher(Value::int(1));
        let slots: std::collections::HashSet<usize> = ["A", "B", "C", "D", "E", "F", "G", "H"]
            .iter()
            .map(|package| {
                let from = ImportedMultiScope {
                    package: Symbol::intern(package),
                    ..scope()
                };
                entry_slot(Gc::as_ptr(&d), from, &num)
            })
            .collect();
        assert!(slots.len() > 1, "the calling package picks the slot");
    }

    #[test]
    fn the_table_does_not_grow() {
        let mut cache = ImportedMultiCache::default();
        let int = [Symbol::intern("Int")];
        let plan = Arc::new(BareMultiPlan::empty_for_tests());
        for i in 0..(SLOTS * 20) {
            let d = dispatcher(Value::int(i as i64));
            cache.record(key(&d, &int), &plan);
            cache.refuse(&d, world(1));
            assert!(cache.plan(&d, world(1), scope(), &int).is_some());
        }
        assert_eq!(cache.entries.len(), SLOTS);
        assert_eq!(cache.refused.len(), SLOTS);
    }
}
