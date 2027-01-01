//! The `our` variable store as one world table (ADR-17216 slice 4b).
//!
//! `our` variables are package state: rakudo keeps one stash per package per
//! process, so an `our` declared, assigned or rebound on one thread is seen by
//! every other. mutsu's store
//! ([`OurVarTable`](crate::runtime::our_var_table::OurVarTable)) is a
//! [`WorldCell`](crate::runtime::world_cell::WorldCell) shared by every
//! interpreter of the process: reads work on this thread's snapshot, writes
//! publish under the table's lock.
//!
//! No `&mut Value` into the table ever escapes its lock. The in-place
//! mutation chokepoint (`env_root_descended_mut`) pins the stored value in the
//! mutating thread's pin slot
//! ([`LexicalState::our_var_pinned_root`](crate::runtime::lexical_state::LexicalState::our_var_pinned_root)) and mutates
//! through the pin: a container (`Array`/`Hash` node, a `ContainerRef` cell)
//! is shared by the table and the pin, so the mutation lands on the very node
//! every thread reads, and the pin keeps it alive while another thread may
//! rebind the key.

use std::sync::Arc;

use rustc_hash::FxHashSet;

use crate::runtime::registry_sharded_map::ShardedMap;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

use super::Interpreter;

/// The `our` variables of the program. See the module docs.
///
/// Copying the table (a write while another thread holds a snapshot) is a
/// reference-count bump per shard of `vars` plus one per index set; the write
/// then copies the one shard it touches (and an index set only when it adds a
/// name to it).
#[derive(Clone, Default, Debug)]
pub(crate) struct OurVarTable {
    /// The variables, keyed by their (package-qualified) store spelling.
    /// A key goes only when its symbol is deleted from the package's stash.
    vars: ShardedMap<String, Value>,
    /// The UNQUALIFIED spelling (`@words`, `$x`) of every key ever stored in
    /// `vars` — the sigil plus the segment after the last `::`.
    ///
    /// `our_package_var_entry` reconstructs a package-qualified candidate for a
    /// bare name by walking up to four candidate packages' `::` chains, one
    /// `format!` + store probe per step, on EVERY `@`/`%` container read once a
    /// program declares any `our` variable at all. Every candidate it builds
    /// ends in `<sigil><bare>`, so a name absent from this set cannot match any
    /// stored key and the whole walk can be skipped — which is the common case
    /// even in a module that does declare `our` variables (#7571).
    ///
    /// Append-only, so a name that is absent never was in `vars`.
    unqualified: Arc<FxHashSet<Symbol>>,
    /// The bare keys (`a`, `@arr`, `%h`) of `vars`: the file-scope `our`
    /// variables, whose package-qualified spelling collapses to the bare name.
    /// A `gather` body's captured env keeps only the body's own free
    /// variables, so a routine it calls would not find these; the gather
    /// creation copies them in (`exec_make_gather_op`).
    global_names: Arc<FxHashSet<Symbol>>,
    /// The `global_names` a `gather` creation hands over: all but the
    /// sigil-less terms (`\C`, an `our constant`). A routine reads a term
    /// through the constant tables, never through the env, so copying a
    /// program's constants into every gather's env made each `gather`
    /// evaluation O(constants declared) (#9170).
    gather_handover_names: Arc<FxHashSet<Symbol>>,
    /// The keys (`Pkg::answer`) that hold a sigil-less `our constant`. The
    /// store spells such a key like a scalar's, so this is the only record
    /// that `answer` is a term and not `$answer` (#11877).
    term_keys: Arc<FxHashSet<Symbol>>,
    /// The keys (`Pkg::Baz`) that hold a `$` scalar. The store spells a
    /// scalar's key without its sigil, and an uppercase-leading tail otherwise
    /// reads as a type or term, so this is the only record that `Baz` is
    /// `$Baz` (#17364).
    scalar_keys: Arc<FxHashSet<Symbol>>,
    /// The packages of `scalar_keys`.
    scalar_packages: Arc<FxHashSet<Symbol>>,
    /// The `our`-scoped routines (`our sub`, a package's `sub`), keyed by
    /// their package-qualified name, as published to the package stash. A
    /// thread's own routine tables are lexical (ADR-17216 §3.2) and keep
    /// their per-thread `our_scoped_functions`; this is the world copy an
    /// `our sub` declared at run time on one thread (`EVAL`, a `require`) is
    /// found through on every other.
    routines: ShardedMap<Symbol, Arc<crate::ast::FunctionDef>>,
    /// The bare names a program bound a routine for into the setting's
    /// stash (`&CORE::none := &f`, `CORE::<&none> := &f`, stored under
    /// `&CORE::none`). A call of such a name that no user declaration
    /// shadows calls the bound routine (#18779). Append-only, like `vars`.
    core_bound_routines: Arc<FxHashSet<Symbol>>,
    /// The stash members (`Pkg::$x`, `Pkg::&f`, `Pkg::Type`) a program deleted
    /// from their package's stash. A store to the member takes it out again.
    deleted_members: Arc<FxHashSet<Symbol>>,
    /// The deleted variables, which the code of their package still reads, under
    /// their store key after [`DELETED_VARIABLE`].
    deleted_variables: ShardedMap<String, Value>,
    /// The stash entries whose key spells no symbol
    /// ([`crate::qualified::is_literal_stash_key`]), by [`literal_member`].
    literal_members: ShardedMap<String, Value>,
    /// Whether a package's constant was stored (`P::\x`). Never reset.
    has_package_terms: bool,
    /// The keys (`P::\x`, `\x`) of the constants that several scopes of a
    /// package declare. Code reads its own scope's; the entry is the one that
    /// ran last, which only the package's name reaches (`P::x`, `OUR::x`).
    /// Append-only.
    repeated_terms: Arc<FxHashSet<Symbol>>,
}

/// The prefix of a key of `OurVarTable::deleted_variables`; no name starts so.
const DELETED_VARIABLE: char = '\u{1}';

/// The entry of `deleted_members` for the stash key `key` of `package`.
// Cost: O(|package| + |key|).
fn deleted_member(package: &str, key: &str) -> Symbol {
    let package = if package.is_empty() { "GLOBAL" } else { package };
    crate::qualified::qualified(Symbol::intern(package), Symbol::intern(key))
}

/// The key of `literal_members` for the stash key `key` of `package`; no
/// package's name holds the separator.
// Cost: O(|package| + |key|).
fn literal_member(package: &str, key: &str) -> String {
    let package = if package.is_empty() { "GLOBAL" } else { package };
    format!("{package}{DELETED_VARIABLE}{key}")
}

impl OurVarTable {
    /// The entry the stash of `package` holds under the literal `key`.
    // Cost: O(1) while no stash holds one, else O(|package| + |key|).
    pub(crate) fn literal_member(&self, package: &str, key: &str) -> Option<&Value> {
        if self.literal_members.is_empty() {
            return None;
        }
        self.literal_members.get(literal_member(package, key).as_str())
    }

    /// The entries the stash of `package` holds under literal keys.
    // Cost: O(m), m = the entries of all stashes under such keys.
    pub(crate) fn literal_members(&self, package: &str) -> impl Iterator<Item = (&str, &Value)> {
        let prefix = literal_member(package, "");
        self.literal_members
            .iter()
            .filter_map(move |(key, value)| Some((key.strip_prefix(prefix.as_str())?, value)))
    }

    // Cost: O(|key|), one hash and one shard probe.
    #[inline]
    pub(crate) fn get(&self, key: &str) -> Option<&Value> {
        self.vars.get(key).or_else(|| {
            key.starts_with(DELETED_VARIABLE)
                .then(|| self.deleted_variables.get(key))
                .flatten()
        })
    }

    /// The key [`Self::get`] reads the variable `key` under once it was deleted
    /// from its package's stash.
    // Cost: O(1) while no variable was deleted, else O(|key|).
    pub(crate) fn deleted_variable_key(&self, key: Symbol) -> Option<Symbol> {
        if self.deleted_variables.is_empty() {
            return None;
        }
        let kept = format!("{DELETED_VARIABLE}{key}");
        self.deleted_variables
            .contains_key(kept.as_str())
            .then(|| Symbol::intern(&kept))
    }

    // Cost: O(|key|).
    #[inline]
    pub(crate) fn contains_key(&self, key: &str) -> bool {
        self.vars.contains_key(key)
    }

    // Cost: O(1).
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.vars.is_empty()
    }

    // Cost: O(n), n = stored variables.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (&String, &Value)> {
        self.vars.iter()
    }

    // Cost: O(n), n = stored variables.
    pub(crate) fn keys(&self) -> impl Iterator<Item = &String> {
        self.vars.keys()
    }

    // Cost: O(n), n = stored variables.
    pub(crate) fn values(&self) -> impl Iterator<Item = &Value> {
        self.vars.values()
    }

    /// Whether some stored key's unqualified part is `unqualified`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_unqualified(&self, unqualified: Symbol) -> bool {
        self.unqualified.contains(&unqualified)
    }

    /// The file-scope `our` variables' bare keys.
    pub(crate) fn global_names(&self) -> &FxHashSet<Symbol> {
        &self.global_names
    }

    /// The file-scope `our` variables a `gather` creation hands over to its
    /// body's env (`exec_make_gather_op`): `global_names` without the terms.
    pub(crate) fn gather_handover_names(&self) -> &FxHashSet<Symbol> {
        &self.gather_handover_names
    }

    /// Whether a routine was bound into the setting's stash under `name`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn core_routine_bound(&self, name: Symbol) -> bool {
        !self.core_bound_routines.is_empty() && self.core_bound_routines.contains(&name)
    }

    // Cost: O(1).
    pub(crate) fn is_term_key(&self, key: Symbol) -> bool {
        self.term_keys.contains(&key)
    }

    /// Whether `key` holds a constant that a bare word does not mean: see
    /// `repeated_terms`.
    // Cost: O(1).
    pub(crate) fn is_repeated_term(&self, key: Symbol) -> bool {
        !self.repeated_terms.is_empty() && self.repeated_terms.contains(&key)
    }

    /// Whether any package has an `our` scalar.
    // Cost: O(1).
    pub(crate) fn has_scalar_keys(&self) -> bool {
        !self.scalar_keys.is_empty()
    }

    /// Whether `package` declares an `our` scalar.
    // Cost: O(1).
    pub(crate) fn declares_scalar(&self, package: Symbol) -> bool {
        self.scalar_packages.contains(&package)
    }

    /// Whether `key` is that of an `our` scalar.
    // Cost: O(1).
    pub(crate) fn is_scalar_key(&self, key: Symbol) -> bool {
        self.scalar_keys.contains(&key)
    }

    /// The key (`P::\x`) that holds the constant `name` (`P::x`), when there is
    /// one.
    // Cost: O(1) in a program whose packages declare no constant, else O(|name|).
    pub(crate) fn package_term_key(&self, name: Symbol) -> Option<Symbol> {
        if !self.has_package_terms {
            return None;
        }
        let (package, bare) = crate::qualified::split_qualified(name)?;
        Some(crate::qualified::qualified(package, crate::term_names::term_key_sym(bare)))
    }

    /// The constant `name` (`P::x`), whether or not the running code sees `P`.
    // Cost: as `package_term_key`, plus one probe.
    pub(crate) fn package_term(&self, name: Symbol) -> Option<&Value> {
        self.get(self.package_term_key(name)?.as_str())
    }

    // Cost: O(1).
    pub(crate) fn has_deleted_members(&self) -> bool {
        !self.deleted_members.is_empty()
    }

    /// Whether `key` was deleted from the stash of `package`.
    // Cost: O(1) while nothing was deleted, else O(|package| + |key|).
    pub(crate) fn member_deleted(&self, package: &str, key: &str) -> bool {
        self.has_deleted_members() && self.deleted_members.contains(&deleted_member(package, key))
    }

    /// The symbol stored under the store key `key` is in its stash again.
    // Cost: O(1) while nothing was deleted, else O(|key|).
    fn undelete(&mut self, key: &str) {
        if !self.has_deleted_members() {
            return;
        }
        let (sigil, rest) = match key.as_bytes().first() {
            Some(b'@' | b'%' | b'&') => key.split_at(1),
            _ => ("", key),
        };
        let rest = Symbol::intern(rest);
        let (package, bare) = match crate::qualified::split_qualified(rest) {
            Some((package, bare)) => (package.as_str(), bare.as_str()),
            None => ("GLOBAL", rest.as_str()),
        };
        let members = if sigil.is_empty() {
            vec![deleted_member(package, &format!("${bare}")), deleted_member(package, bare)]
        } else {
            vec![deleted_member(package, &format!("{sigil}{bare}"))]
        };
        for member in members {
            if self.deleted_members.contains(&member) {
                Arc::make_mut(&mut self.deleted_members).remove(&member);
            }
        }
    }

    /// Store `value` under `key` exactly as spelled, keeping the indexes.
    // Cost: O(|key|) plus, when another thread's snapshot shares it, a copy
    // of the touched shard (and of an index set the key is new to).
    fn insert(&mut self, key: String, value: Value) {
        self.undelete(&key);
        let key_sym = Symbol::intern(&key);
        let unqualified = crate::qualified::unqualified_part(key_sym);
        self.has_package_terms |= unqualified != key_sym
            && unqualified
                .as_str()
                .starts_with(crate::term_names::TERM_PREFIX);
        if !self.unqualified.contains(&unqualified) {
            Arc::make_mut(&mut self.unqualified).insert(unqualified);
        }
        if !crate::qualified::is_qualified(key_sym)
            && !key.contains('\u{0}')
            && !self.global_names.contains(&key_sym)
        {
            Arc::make_mut(&mut self.global_names).insert(key_sym);
            if !key.starts_with('\\') {
                Arc::make_mut(&mut self.gather_handover_names).insert(key_sym);
            }
        }
        if let Some(bare) = key.strip_prefix("&CORE::")
            && !bare.is_empty()
        {
            let bare = Symbol::intern(bare);
            if !self.core_bound_routines.contains(&bare) {
                Arc::make_mut(&mut self.core_bound_routines).insert(bare);
            }
        }
        match self.vars.get_mut(key.as_str()) {
            Some(slot) => *slot = value,
            None => {
                self.vars.insert(key, value);
            }
        }
    }

    /// Mark `key` as a sigil-less term (`true`) or a `$` scalar (`false`).
    // Cost: O(1) plus a copy of a shared index set.
    fn mark_term_or_scalar(&mut self, key: Symbol, term: bool) {
        if !term
            && let Some(package) = crate::qualified::package_parent(key)
            && !self.scalar_packages.contains(&package)
        {
            Arc::make_mut(&mut self.scalar_packages).insert(package);
        }
        let (add, drop) = if term {
            (&mut self.term_keys, &mut self.scalar_keys)
        } else {
            (&mut self.scalar_keys, &mut self.term_keys)
        };
        if !add.contains(&key) {
            Arc::make_mut(add).insert(key);
        }
        if drop.contains(&key) {
            Arc::make_mut(drop).remove(&key);
        }
    }
}

impl Interpreter {

    /// The `our`-scoped routine `key` (package-qualified): this thread's own
    /// (`our_scoped_functions`) first, else the one another thread published.
    // Cost: O(1), two hash probes.
    pub(crate) fn our_scoped_routine(&self, key: Symbol) -> Option<Arc<crate::ast::FunctionDef>> {
        if let Some(def) = self.types.routines().our_scoped_functions.get(&key) {
            return Some(def.clone());
        }
        let table = self.lexicals.our_table();
        if table.routines.is_empty() {
            return None;
        }
        table.routines.get(&key).cloned()
    }

    /// The `our sub` `key` of a block, where the code around the block has a
    /// `my sub` of that name: the routine table answers with the lexical one.
    // Cost: O(1), three hash probes.
    pub(crate) fn our_routine_behind_lexical(
        &self,
        key: Symbol,
    ) -> Option<Arc<crate::ast::FunctionDef>> {
        if !self.types.is_my_scoped_routine(key.as_str()) {
            return None;
        }
        self.our_scoped_routine(key)
    }

    /// The `our`-scoped routines another thread published that this thread's
    /// own routine table does not hold: for a package stash (`Pkg::<&f>`,
    /// `OUR::<&f>`), which lists the routines of the thread that builds it
    /// (ADR-17216 §3.5). `candidates` narrows the read to those keys.
    // Cost: O(r), r = published routines (or the candidates given).
    pub(crate) fn published_routines_not_local(
        &self,
        candidates: Option<&[Symbol]>,
    ) -> Vec<(Symbol, Arc<crate::ast::FunctionDef>)> {
        let table = self.lexicals.our_table();
        if table.routines.is_empty() {
            return Vec::new();
        }
        let local = self.types.routines();
        // A deferred registration counts as seen: it registers here on the
        // first lookup of its name (ADR-21203).
        let unseen = |key: &Symbol| {
            !local.functions.materialized_contains(*key)
                && !local.functions.has_pending_base(
                    crate::runtime::function_table_pending::pending_base_of(*key),
                )
        };
        match candidates {
            Some(names) => names
                .iter()
                .filter(|name| unseen(name))
                .filter_map(|name| table.routines.get(name).map(|def| (*name, def.clone())))
                .collect(),
            None => table
                .routines
                .iter()
                .filter(|(key, _)| unseen(key))
                .map(|(key, def)| (*key, def.clone()))
                .collect(),
        }
    }


    /// Store `value` under `key` as a constant that another scope of the
    /// package declares too (`OurVarTable::repeated_terms`).
    // Cost: O(|key|) plus the table write.
    pub(crate) fn our_table_insert_repeated_term(&self, key: String, value: Value) {
        let key_sym = Symbol::intern(&key);
        self.lexicals.our_table_mark_repeated_term(key_sym);
        self.our_table_insert(key, value);
    }

    /// Whether the store entry `key` (`P::x`) is what a bare `x` means in the
    /// code of `P`: there is one, and it is no constant of several scopes.
    // Cost: O(1).
    pub(crate) fn bare_name_is_our_var(&self, key: &str) -> bool {
        self.has_our_var(key)
            && !self
                .lexicals
                .our_table()
                .is_repeated_term(Symbol::intern(key))
    }

    /// The constant `name` of the file scope's package when several scopes
    /// declare it: the one that ran last.
    // Cost: O(1) in a program without one, else O(|name|).
    pub(crate) fn repeated_file_scope_term(&self, name: &str) -> Option<Value> {
        let table = self.lexicals.our_table();
        if table.repeated_terms.is_empty() {
            return None;
        }
        let key = crate::term_names::term_key(name);
        table
            .is_repeated_term(Symbol::intern(&key))
            .then(|| table.get(&key).cloned())
            .flatten()
            .map(Value::into_deref)
    }

    /// Store `value` under `key` exactly as spelled and publish it to every
    /// thread. A re-store of the cell already stored there is not a write.
    // Cost: O(|key|) plus the table write (`OurVarTable::insert`).
    pub(crate) fn our_table_insert(&self, key: String, value: Value) {
        if let ValueView::ContainerRef(new_cell) = value.view()
            && let Some(ValueView::ContainerRef(old_cell)) =
                self.lexicals.our_table().get(&key).map(Value::view)
            && crate::gc::Gc::ptr_eq(&old_cell, &new_cell)
        {
            return;
        }
        // A routine newly bound into the setting's stash changes what a call
        // of its name reaches: retire the call sites that learned the builtin
        // route (#18779).
        let core_bind = key
            .strip_prefix("&CORE::")
            .is_some_and(|bare| !self.lexicals.our_table().core_routine_bound(Symbol::intern(bare)));
        self.lexicals
            .our_vars
            .write(|table| table.insert(key, value));
        if core_bind {
            self.types.registry_write_gen.store(
                crate::runtime::registry_gen::next_generation(),
                std::sync::atomic::Ordering::Relaxed,
            );
        }
    }




}

/// Whether `value` is a container node whose in-place mutation is seen by
/// every holder of the value (an `Array` or `Hash`).
// Cost: O(1).
fn is_shared_container(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(..) | ValueView::Hash(..))
}

impl crate::runtime::lexical_state::LexicalState {
    /// This thread's snapshot of the `our` variable store.
    // Cost: O(1), see `WorldCell::read`.
    #[inline]
    pub(crate) fn our_table(&self) -> std::cell::Ref<'_, OurVarTable> {
        self.our_vars.read()
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Publish the `our`-scoped routine `key` (package-qualified) to every
    /// thread.
    // Cost: O(1) plus the table write (a copy of one shared shard).
    pub(crate) fn publish_our_routine(&self, key: Symbol, def: Arc<crate::ast::FunctionDef>) {
        if self.our_table()
            .routines
            .get(&key)
            .is_some_and(|stored| Arc::ptr_eq(stored, &def))
        {
            return;
        }
        self.our_vars.write(|table| {
            table.routines.insert(key, def);
        });
    }

    /// Store `value` in the stash of `package` under the literal `key`.
    // Cost: O(|package| + |key|) plus the table write.
    pub(crate) fn our_table_set_literal_member(&self, package: &str, key: &str, value: Value) {
        let member = literal_member(package, key);
        self.our_vars.write(|table| {
            table.literal_members.insert(member, value);
        });
    }

    /// Take the literal `key` out of the stash of `package`: what it held.
    // Cost: O(1) while no stash holds one, else as the store.
    pub(crate) fn our_table_take_literal_member(&self, package: &str, key: &str) -> Option<Value> {
        self.our_table().literal_member(package, key)?;
        let member = literal_member(package, key);
        let mut taken = None;
        self.our_vars
            .write(|table| taken = table.literal_members.remove(member.as_str()));
        taken
    }

    /// Take `key` out of the stash of `package`, and the variable it names out
    /// of the store (`store_key`).
    // Cost: O(|package| + |key|) plus the table write.
    pub(crate) fn our_table_delete_member(&self, package: &str, key: &str, store_key: Option<&str>) {
        let member = deleted_member(package, key);
        self.our_vars.write(|table| {
            Arc::make_mut(&mut table.deleted_members).insert(member);
            if let Some(store_key) = store_key {
                // A second delete takes a later symbol of that name, which the
                // code of the package never saw.
                if let Some(value) = table.vars.remove(store_key) {
                    table
                        .deleted_variables
                        .entry(format!("{DELETED_VARIABLE}{store_key}"))
                        .or_insert(value);
                }
            }
        });
    }

    /// Record that the store key `key` is a sigil-less term (`true`) or a `$`
    /// scalar (`false`). See [`OurVarTable`]'s `term_keys` / `scalar_keys`.
    // Cost: O(1) when already recorded so; otherwise one table write.
    pub(crate) fn our_table_mark_term(&self, key: Symbol, term: bool) {
        {
            let table = self.our_table();
            let (is, is_other) = if term {
                (table.is_term_key(key), table.is_scalar_key(key))
            } else {
                (table.is_scalar_key(key), table.is_term_key(key))
            };
            if is && !is_other {
                return;
            }
        }
        self
            .our_vars
            .write(|table| table.mark_term_or_scalar(key, term));
    }

    /// Record that several scopes of a package declare the constant `key`
    /// (`OurVarTable::repeated_terms`).
    // Cost: O(1) when already recorded; otherwise one table write.
    fn our_table_mark_repeated_term(&self, key: Symbol) {
        if self.our_table().is_repeated_term(key) {
            return;
        }
        self.our_vars.write(|table| {
            Arc::make_mut(&mut table.repeated_terms).insert(key);
        });
    }

    /// Record a package-qualified store key written by a `$` assignment
    /// (`SetGlobal` of `Pkg::name`) as a scalar, unless it is already a term:
    /// a sigil-less qualified env name is a `$` variable (a term's key carries
    /// the `\\` prefix, ADR-12441), but the stash cannot tell an
    /// uppercase-leading one from a type without this mark (#18127).
    // Cost: O(|name|) for the qualified test and the symbol interning; O(1)
    // table probes when already recorded.
    pub(crate) fn note_qualified_scalar_store(&self, name: &str) {
        if name.starts_with(['@', '%', '&', '*', '\\', '$'])
            || !crate::qualified::is_qualified_str(name)
        {
            return;
        }
        if self.our_table().has_deleted_members() {
            self.our_vars.write(|table| table.undelete(name));
        }
        let sym = Symbol::intern(name);
        if self.our_table().is_term_key(sym) {
            return;
        }
        self.our_table_mark_term(sym, false);
    }

    /// A mutable root for the stored `our` variable `key` (as spelled), for
    /// the in-place mutation chokepoint (`env_root_descended_mut`). The stored
    /// value is pinned in this thread's pin slot (`LexicalState::our_var_pin`)
    /// and the reference points at the pin: a container is shared by the
    /// table and the pin, so the mutation lands on the node every thread
    /// reads, and the pin keeps it alive while the reference is held. A
    /// non-container value is boxed into a cell in the table first, so a store
    /// through the root reaches the table too.
    // Cost: O(|key|); one table write for a value not yet in a container.
    pub(crate) fn our_var_pinned_root(&mut self, key: &str) -> Option<&mut Value> {
        let stored = self.our_table().get(key).cloned()?;
        let stored = if stored.is_container_ref() || is_shared_container(&stored) {
            stored
        } else {
            self.our_vars.write(|table| {
                let slot = table.vars.get_mut(key)?;
                if !slot.is_container_ref() && !is_shared_container(slot) {
                    *slot = slot.clone().into_container_ref();
                }
                Some(slot.clone())
            })?
        };
        self.our_var_pin = stored;
        Some(&mut self.our_var_pin)
    }

    /// Store `replacement(old)` under `key` (as spelled) when the key exists,
    /// as one table write; `None` from `replacement` leaves the entry.
    // Cost: O(|key|) plus `replacement` plus the table write.
    pub(crate) fn our_table_update(
        &self,
        key: &str,
        replacement: impl FnOnce(&Value) -> Option<Value>,
    ) -> bool {
        let new_value = {
            let table = self.our_table();
            let Some(old) = table.get(key) else {
                return false;
            };
            replacement(old)
        };
        if let Some(new_value) = new_value {
            self.our_vars.write(|table| {
                if let Some(slot) = table.vars.get_mut(key) {
                    *slot = new_value;
                }
            });
        }
        true
    }
}
