use crate::value::{FunctionDefHostExt};
use crate::value::HostValueExt;
use crate::compiled_lazy::RoutineBodySlot;
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueView;
use std::cell::RefCell;
use std::sync::Arc;
use std::collections::HashSet;

type SharedSignature<'a> = Option<(&'a Arc<Vec<String>>, &'a Arc<Vec<ParamDef>>)>;

/// Outcome of a `register_sub_decl` call, distinguishing a genuine
/// (re-)installation from an idempotent no-op re-registration of an already
/// present, structurally identical declaration. The VM uses this to decide
/// whether the resolution caches must be invalidated: an `Unchanged` outcome
/// means the registry is exactly as it was, so the caches stay valid.
/// Process-wide, monotonic count of `is test-assertion` routine registrations,
/// paired with the set of their bare names below. Zero proves no test-assertion
/// routine exists anywhere in the process, so the per-call
/// `routine_is_test_assertion_by_name` check — which otherwise runs a FULL
/// name resolution (an `Arc<FunctionDef>` walk plus a def clone) on every
/// compiled named call just to read one bool — returns `false` for free. Same
/// conservative monotonic contract as `vm_jit::USER_INFIX_DECLS`: never
/// decremented, so a redeclared-as-plain name only costs speed (it falls back
/// to the exact resolve the check always did), never correctness.
static TEST_ASSERTION_DECLS: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);

/// The bare names ever registered with `is test-assertion` (see
/// [`TEST_ASSERTION_DECLS`]). Insert-only.
static TEST_ASSERTION_NAMES: std::sync::OnceLock<std::sync::RwLock<HashSet<String>>> =
    std::sync::OnceLock::new();

/// Record one `is test-assertion` routine registration.
pub(crate) fn note_test_assertion_decl(name: &str) {
    let names = TEST_ASSERTION_NAMES.get_or_init(|| std::sync::RwLock::new(HashSet::new()));
    names.write().unwrap().insert(name.to_string());
    TEST_ASSERTION_DECLS.fetch_add(1, std::sync::atomic::Ordering::Release);
}

/// Whether `name` might resolve to an `is test-assertion` routine. `false` is
/// authoritative (no such routine was ever registered under this bare name);
/// `true` means "run the real resolution to know".
pub(crate) fn test_assertion_name_possible(name: &str) -> bool {
    if TEST_ASSERTION_DECLS.load(std::sync::atomic::Ordering::Acquire) == 0 {
        return false;
    }
    TEST_ASSERTION_NAMES
        .get()
        .is_some_and(|names| names.read().unwrap().contains(name))
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum SubRegisterOutcome {
    /// The declaration was (re-)derived and installed; resolution state changed.
    ///
    /// `multi_keys` names the registry keys a `multi` candidate was installed
    /// under (empty for a single sub), so the export path can alias just the
    /// new candidate instead of rescanning the registry for its whole family
    /// (#11761).
    Installed { multi_keys: Vec<Symbol> },
    /// An identical declaration was already installed under this key; nothing
    /// was derived or installed beyond refreshing the routine's callable id.
    Unchanged,
}

thread_local! {
    /// Stack (for nested EVALs) of the `&name` code-variable keys that already
    /// existed in the enclosing scope when an `EVAL` began. A sub declared inside
    /// the EVAL may shadow one of these outer names (e.g.
    /// `my &f := EVAL 'sub f {...}'`, or a loop re-binding) without it counting as
    /// a redeclaration — but a name declared *inside* the same EVAL
    /// (`EVAL 'my &x; sub x {}'`) is NOT in this set and still conflicts.
    static EVAL_OUTER_AMP_NAMES: RefCell<Vec<HashSet<String>>> = const { RefCell::new(Vec::new()) };

    /// Per active EVAL, the outer `&name` keys (in `EVAL_OUTER_AMP_NAMES`) the
    /// EVAL assigned: a caller's `my &h` that `EVAL q[&h = { ... }]` stored
    /// into. The EVAL's exit keeps their new values instead of restoring the
    /// pre-EVAL snapshot (#13657).
    static EVAL_OUTER_AMP_WRITES: RefCell<Vec<HashSet<String>>> = const { RefCell::new(Vec::new()) };

    /// The registry counterpart of `EVAL_OUTER_AMP_NAMES`: the routine keys
    /// (`Pkg::name`, and `Pkg::name/arity` for multis) already registered when
    /// an `EVAL` began.
    ///
    /// The `&name` binding and the registry entry are two records of the same
    /// declaration, and the redeclaration checks consult both — so exempting
    /// only the first is not enough. They also do not always agree about what
    /// exists: a `my sub` declared inside a block that runs as a *callable*
    /// leaves a registry entry reachable after the block without leaving an
    /// `&name` in any visible env tier, which is exactly the state
    /// `roast/S04-statements/given.t` EVALs its `sub test-given` into.
    ///
    /// Keyed by interned `Symbol`, so taking the snapshot allocates no strings.
    static EVAL_OUTER_ROUTINE_KEYS: RefCell<Vec<HashSet<Symbol>>> =
        const { RefCell::new(Vec::new()) };

    /// Stack (for nested EVALs) of the routine-stack depth at which each
    /// active `EVAL` began. A `my sub` executed deeper than that runs inside a
    /// routine the EVAL'd code called, so it is a nested lexical declaration,
    /// not one of the EVAL's own top-level declarations.
    static EVAL_ROUTINE_DEPTHS: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
}

/// Record the routine-stack depth as an `EVAL` begins.
pub(crate) fn push_eval_routine_depth(depth: usize) {
    EVAL_ROUTINE_DEPTHS.with(|stack| stack.borrow_mut().push(depth));
}

/// Pop the routine-depth marker when an EVAL finishes.
pub(crate) fn pop_eval_routine_depth() {
    EVAL_ROUTINE_DEPTHS.with(|stack| {
        stack.borrow_mut().pop();
    });
}

/// Whether the innermost active EVAL's code is currently running inside the
/// routine called `name` (deeper than the routine stack was when the EVAL
/// began), i.e. `name` is a nested declaration shadowing that very routine.
fn in_routine_called_by_eval(routine_stack: &[RoutineFrame], name: &str) -> bool {
    EVAL_ROUTINE_DEPTHS.with(|stack| {
        stack
            .borrow()
            .last()
            .is_some_and(|start| routine_stack.len() > *start)
    }) && routine_stack
        .last()
        .is_some_and(|frame| !frame.is_block && frame.name.as_str() == name)
}

/// Push the set of registry routine keys that exist as an `EVAL` begins.
pub(crate) fn push_eval_outer_routine_keys(keys: impl Iterator<Item = Symbol>) {
    let set: HashSet<Symbol> = keys.collect();
    EVAL_OUTER_ROUTINE_KEYS.with(|stack| stack.borrow_mut().push(set));
}

/// Pop the routine-key snapshot when an EVAL finishes.
pub(crate) fn pop_eval_outer_routine_keys() {
    EVAL_OUTER_ROUTINE_KEYS.with(|stack| {
        stack.borrow_mut().pop();
    });
}

/// Whether a routine under `key` was registered before the innermost active EVAL.
fn is_outer_routine_key(key: Symbol) -> bool {
    EVAL_OUTER_ROUTINE_KEYS
        .with(|stack| stack.borrow().last().is_some_and(|set| set.contains(&key)))
}

/// Push the set of `&name` keys currently in `env` as the outer-amp snapshot for
/// an EVAL that is about to run.
pub(crate) fn push_eval_outer_amp_names(amp_names: impl Iterator<Item = String>) {
    let set: HashSet<String> = amp_names.collect();
    EVAL_OUTER_AMP_NAMES.with(|stack| stack.borrow_mut().push(set));
    EVAL_OUTER_AMP_WRITES.with(|stack| stack.borrow_mut().push(HashSet::new()));
}

/// Pop the outer-amp snapshot when an EVAL finishes, with the outer `&name`
/// keys the EVAL assigned ([`note_eval_outer_amp_write`]).
// Cost: O(1).
pub(crate) fn pop_eval_outer_amp_names() -> HashSet<String> {
    EVAL_OUTER_AMP_NAMES.with(|stack| {
        stack.borrow_mut().pop();
    });
    EVAL_OUTER_AMP_WRITES
        .with(|stack| stack.borrow_mut().pop())
        .unwrap_or_default()
}

/// Record that the innermost active EVAL assigned the code variable
/// `code_var_key` (`&name`), when it existed before the EVAL: the caller's
/// `my &h`, whose new value outlives the EVAL. A no-op outside an EVAL.
// Cost: O(|code_var_key|).
pub(crate) fn note_eval_outer_amp_write(code_var_key: &str) {
    if !is_outer_amp_name(code_var_key) {
        return;
    }
    EVAL_OUTER_AMP_WRITES.with(|stack| {
        if let Some(writes) = stack.borrow_mut().last_mut() {
            writes.insert(code_var_key.to_string());
        }
    });
}

thread_local! {
    /// Per module being loaded, the `&name` keys its `use`r's scopes hold.
    static MODULE_OUTER_AMP_NAMES: RefCell<Vec<HashSet<String>>> = const { RefCell::new(Vec::new()) };
}

/// While it lives, a routine the loading unit declares is no redeclaration of
/// a `my &name` around the `use` (`my &plan; sub f { use Test }`).
pub(super) struct ModuleOuterAmpNames;

impl ModuleOuterAmpNames {
    // Cost: O(n), n = names in the env.
    pub(super) fn enter(env: &crate::env::Env) -> Self {
        let names = env.visible_user_keys_where(|key| key.starts_with('&'));
        MODULE_OUTER_AMP_NAMES.with(|stack| stack.borrow_mut().push(names));
        Self
    }

    /// Whether `code_var_key` is a name around the innermost loading `use`.
    // Cost: O(|code_var_key|).
    fn holds(code_var_key: &str) -> bool {
        MODULE_OUTER_AMP_NAMES.with(|stack| {
            stack
                .borrow()
                .last()
                .is_some_and(|names| names.contains(code_var_key))
        })
    }
}

impl Drop for ModuleOuterAmpNames {
    fn drop(&mut self) {
        MODULE_OUTER_AMP_NAMES.with(|stack| {
            stack.borrow_mut().pop();
        });
    }
}

/// Whether `code_var_key` (`&name`) existed before the innermost active EVAL.
fn is_outer_amp_name(code_var_key: &str) -> bool {
    EVAL_OUTER_AMP_NAMES.with(|stack| {
        stack
            .borrow()
            .last()
            .is_some_and(|set| set.contains(code_var_key))
    })
}

/// Line-insensitive identity of a routine declaration for redeclaration
/// comparison (see `crate::ast::registration_identity_fingerprint`). Read
/// through the memoized `RoutineBodyFacts`: a plan-derived def carries the
/// value computed at plan lowering (so it survives the `legacy_body` drop,
/// ADR-0019 C6e-3), and any other def computes it lazily from its body.
/// Whether `trait_name` on a routine is offered to a user `trait_mod:<is>`
/// (the built-in routine traits are not; see the handler loop below).
// Cost: O(1).
fn is_user_routine_trait(trait_name: &str) -> bool {
    !trait_name.starts_with("__")
        && !trait_name.starts_with("DEPRECATED")
        && !matches!(
            trait_name,
            "default" | "hidden-from-USAGE" | "cached" | "implementation-detail" | "test-assertion"
        )
}

pub(crate) fn registration_identity(def: &FunctionDef) -> u64 {
    Interpreter::routine_body_facts(def).registration_identity
}

impl Interpreter {

    /// Whether the installed `existing` is the declaration `new_def` itself,
    /// and whether it is the one the hoist pass installed before the
    /// `constant`/`use` binding a type alias in its signature had run: this
    /// in-sequence registration resolved the alias (#11555), so it replaces
    /// the hoisted def rather than redeclaring it.
    ///
    /// The same declaration is one compilation unit's: an identical `sub` in an
    /// `EVAL` or in the tree a CHECK phaser rewrote (#17644) is a new routine
    /// over that unit's own scope.
    // Cost: O(1) once both bodies' facts are memoized, plus O(p) alias
    // lookups, p = the parameters.
    fn hoisted_twin_of(
        &self,
        existing: &FunctionDef,
        new_def: &FunctionDef,
        multi: bool,
        restarting_unit: bool,
    ) -> (bool, bool) {
        let same_decl = existing.package == new_def.package
            && existing.name == new_def.name
            && existing.source_file == new_def.source_file
            && !restarting_unit
            && registration_identity(existing) == registration_identity(new_def);
        let refines_aliases = same_decl
            && !multi
            && (existing.routine_cell().is_stand_in()
                || existing
                .return_type
                .as_deref()
                .is_some_and(|rt| self.declared_type_alias_target(rt).is_some())
                || self
                    .canonical_signature_param_types(&existing.param_defs)
                    .is_some());
        (same_decl, refines_aliases)
    }

    /// Record the `our sub` `routine` as the package's symbol `key`: in the
    /// table that outlives the block, and in the package stash every thread
    /// shares (ADR-17216 slice 4b).
    // Cost: O(1); O(o) when the table is shared with a snapshot, o = `our`
    // subs registered.
    fn install_our_scoped(&mut self, key: Symbol, routine: std::sync::Arc<FunctionDef>) {
        self.lexicals.publish_our_routine(key, routine.clone());
        std::sync::Arc::make_mut(&mut self.types.routines_mut().our_scoped_functions)
            .insert(key, routine);
    }

    /// The name under which the `our` store keeps the code variable of the
    /// routine `key`: a member of `GLOBAL` stands there without its package.
    // Cost: O(s), s = segments of `key` (memoized).
    pub(crate) fn our_code_variable_name(key: Symbol) -> String {
        let global = crate::qualified::package_parent(key)
            .is_some_and(crate::qualified::is_global_package);
        if global {
            format!("&{}", crate::qualified::last_segment(key).as_str())
        } else {
            format!("&{}", key.as_str())
        }
    }

    /// Re-register the routine at `fq_sym` as a new clone when a run-time
    /// wrap is on the current one, or a `&name` value of it was handed out ([`crate::runtime::dispatch_state::DispatchState::unwrapped_clone_of`]).
    // Cost: O(1) when unwrapped; one `FunctionDef` clone and an install
    // otherwise.
    pub(crate) fn reclone_wrapped_registration(&mut self, fq_sym: Symbol) {
        let Some(current) = self.types.routines().functions.get(&fq_sym).cloned() else {
            return;
        };
        if !current.routine_cell().clone_needs_own_cell() {
            return;
        }
        let fresh = self.dispatch.unwrapped_clone_of(current);
        if let Some(entry) = self.dispatch.registered_fn_fingerprints.get_mut(&fq_sym) {
            entry.1 = fresh.clone();
        }
        self.types.routines_mut()
            .deref_mut_tables()
            .install_function(fq_sym, fresh);
        self.invalidate_fn_resolution_for_keys([fq_sym]);
    }

    /// Whether an `EVAL` forbids a routine declared here to shadow an outer one
    /// of the same name: the `EVAL` unit's own top level may not redeclare what
    /// its caller (or a previous `EVAL`) declared, but a block nested in the unit
    /// follows the ordinary lexical shadowing rules, as in the unit's source text
    /// run outside an `EVAL` (#15869).
    // Cost: O(1).
    fn eval_blocks_lexical_shadow(&self) -> bool {
        matches!(self.env.get("__mutsu_in_eval").map(Value::view), Some(ValueView::Bool(true)))
            && self.block_scope_depth <= self.module.eval_unit_block_depth
            && self.routine_stack.len() <= self.module.eval_unit_routine_depth
            && !self.in_inlined_block_frame()
    }

    /// A routine-local `my sub` or `my subset` is lexical to the routine that
    /// declares it, but stays in the flat routine / subset registry while that
    /// routine's callees run, so a callee's `EVAL` found it by name. When the
    /// `EVAL` is run by a unit-scoped plain sub (declared outside every
    /// routine, so it cannot see its callers' scopes), take out of the
    /// registries the ones registered by its dynamic callers: the subs come
    /// back with the caller's `restore_routine_registry_eval`, the subsets are
    /// returned for [`crate::runtime::type_state::TypeState::restore_hidden_local_subsets`] (#16099).
    // Cost: O(s), s = routine-local subs and subsets registered (usually 0).
    pub(super) fn hide_dynamic_callers_local_subs(&mut self) -> Vec<(String, Arc<SubsetDef>)> {
        let none = Vec::new();
        {
            let registry = self.types.routines();
            if registry.routine_local_subs.is_empty() && registry.routine_local_subsets.is_empty()
            {
                return none;
            }
        }
        let Some(plain_idx) = self.routine_stack.unit_scoped_sub_index() else {
            return none;
        };
        let (hidden, hidden_subsets): (Vec<Symbol>, Vec<String>) = {
            let registry = self.types.registry();
            let routines = self.types.routines();
            (
                routines
                    .routine_local_subs
                    .iter()
                    .filter(|(key, (order, depth))| {
                        *depth <= plain_idx
                            && routines
                                .functions
                                .get(key)
                                .is_some_and(|def| def.decl_order == *order)
                    })
                    .map(|(key, _)| *key)
                    .collect(),
                routines
                    .routine_local_subsets
                    .iter()
                    .filter(|(name, (def, depth))| {
                        *depth <= plain_idx
                            && registry
                                .subsets
                                .get(name.as_str())
                                .is_some_and(|cur| Arc::ptr_eq(cur, def))
                    })
                    .map(|(name, _)| name.clone())
                    .collect(),
            )
        };
        if hidden.is_empty() && hidden_subsets.is_empty() {
            return none;
        }
        let mut registry = self.types.registry_mut();
        let mut routines = self.types.routines_mut();
        for key in hidden {
            routines.functions_mut().remove(&key);
        }
        hidden_subsets
            .into_iter()
            .filter_map(|name| registry.subsets.remove(&name).map(|def| (name, def)))
            .collect()
    }


    /// Whether the running code is inside blocks only (no routine) of an `EVAL`
    /// unit that is nested below the unit's own top level -- a bare block (a block
    /// routine frame) or a `do` block (block depth only): a `sub` declared there
    /// closes over its block like one in a block of the program itself
    /// (#16686, #16694).
    // Cost: O(d), d = routine-stack depth.
    pub(crate) fn in_block_of_eval_unit(&self) -> bool {
        if !self
            .env
            .get("__mutsu_in_eval")
            .is_some_and(|v| v.truthy())
            || (self.routine_stack.is_empty()
                && self.block_scope_depth <= self.module.eval_unit_block_depth)
        {
            return false;
        }
        let depth = self.module.eval_unit_routine_depth;
        let mut frames = self.routine_stack.iter();
        // The block that calls `EVAL` counts by where it is written: a routine
        // may run it (`w({ EVAL ... })`, #24254).
        let written_at_mainline = self.routine_stack.len() > depth
            && depth
                .checked_sub(1)
                .and_then(|caller| frames.clone().nth(caller))
                .is_some_and(|caller| caller.is_block && caller.outer_id == 0);
        if written_at_mainline {
            return frames.skip(depth).all(|f| f.is_block);
        }
        frames.all(|f| f.is_block)
    }

    /// Whether the running code is the top level of an `EVAL` unit (not a block
    /// or routine nested in it): a `sub` declared there is lexical to the unit
    /// and must not outlive it, whereas a block-scoped `sub` nested in the unit
    /// closes over its block like one outside any `EVAL` (#16198).
    // Cost: O(1).
    pub(crate) fn at_eval_unit_top_level(&self) -> bool {
        self.env
            .get("__mutsu_in_eval")
            .is_some_and(|v| v.truthy())
            && self.block_scope_depth <= self.module.eval_unit_block_depth
            && self.routine_stack.len() <= self.module.eval_unit_routine_depth
    }

    /// Insert a multi-overload `def` into the function registry under `base_key`,
    /// falling back to the first free `base_key__m{N}` suffix when `base_key` is
    /// already taken. Uses a SINGLE write guard for all probes — the previous
    /// `match self.routines_mut().functions.entry(..) { Occupied => self.registry_mut()... }`
    /// shape acquired a second write lock inside the arm and deadlocked (the
    /// borrow checker cannot see it because each `registry_mut()` is a fresh guard).
    ///
    /// Returns the key the candidate was installed under, or `None` when the
    /// identical candidate was already present and nothing was written.
    pub(super) fn insert_multi_overload(
        &mut self,
        base_key: &str,
        def: FunctionDef,
    ) -> Option<Symbol> {
        let def = std::sync::Arc::new(def);
        let mut redeclared = self.dispatch.rewritten_unit_candidates.take();
        let installed = {
            let mut registry = self.types.routines_mut();
            let funcs = registry.functions_mut();
            let mut key = Symbol::intern(base_key);
            let mut idx = 1usize;
            loop {
                match funcs.entry(key) {
                    std::collections::hash_map::Entry::Vacant(entry) => {
                        entry.insert(def);
                        if let Some(keys) = redeclared.as_mut() {
                            keys.insert(key);
                        }
                        break Some(key);
                    }
                    // A parametric role body re-runs once per composition, so
                    // the same `multi sub` declaration arrives again under the
                    // same package. The identical candidate is not a second
                    // overload; keeping both makes every call ambiguous.
                    std::collections::hash_map::Entry::Occupied(existing)
                        if existing.get().package == def.package
                            && existing.get().body_fingerprint() == def.body_fingerprint() =>
                    {
                        break None;
                    }
                    // The rewritten tree's declaration of a candidate the
                    // replaced program declared: it takes that candidate's
                    // place (the n-th same-shaped candidate replaces the n-th).
                    std::collections::hash_map::Entry::Occupied(mut existing)
                        if existing.get().package == def.package
                            && redeclared.as_mut().is_some_and(|keys| keys.insert(key)) =>
                    {
                        existing.insert(def);
                        break Some(key);
                    }
                    std::collections::hash_map::Entry::Occupied(_) => {}
                }
                key = Symbol::intern(&format!("{}__m{}", base_key, idx));
                idx += 1;
            }
        };
        // This adds a KEY to the functions map, so every name-keyed cache built
        // over it — the base-name key index above all — is stale until it is
        // told. It was not told: the registration path that calls this bumps
        // `fn_resolve_gen` only on its *single*-sub branch, so a `multi`
        // declaration left the index holding a key set that no longer matched
        // the registry, and a probe running before the next unrelated bump
        // answered from it. Caught by the debug audit in
        // `Registry::any_candidate_key_of` the moment the existence probes
        // started consulting the index
        // ([#8300](https://github.com/tokuhirom/mutsu/issues/8300)):
        // `preregister_inline_package_subs` registers a `multi trait_mod:<is>`
        // and then asks `has_multi_candidates("trait_mod:<is>")` about the
        // candidate it has just inserted.
        //
        // The key written is `base_key` or `base_key__m{N}`; the `__m{N}`
        // tiebreak sits inside the arity suffix, so both spell the same base
        // name and one eviction covers whichever was taken (#8314).
        self.dispatch.rewritten_unit_candidates = redeclared;
        let installed = installed?;
        self.invalidate_fn_resolution_for_keys([Symbol::intern(base_key)]);
        Some(installed)
    }

    /// The routine that `constant &name := &other` made `name` a synonym of:
    /// the lexical env then holds `&name` as a routine carrying the *target*'s
    /// name, and a `multi` declared on the synonym extends the shared routine.
    /// A word names a synonym only for a `multi` of the constant's own scope:
    /// one in a scope inside it (`in_nested_scope`, with no `&name` among the
    /// block's own) shadows `&name` instead.
    // Cost: O(l), l = length of the names.
    fn routine_alias_target(&self, name: &str, in_nested_scope: bool) -> Option<String> {
        let is_operator = |n: &str| {
            (n.starts_with("infix:<") || n.starts_with("prefix:<") || n.starts_with("postfix:<"))
                && n.ends_with('>')
        };
        let operator = is_operator(name);
        let of_this_block = || {
            let sigiled = Symbol::intern(&format!("&{name}"));
            self.lexicals
                .block_declared_vars
                .last()
                .is_some_and(|declared| declared.contains(&sigiled))
        };
        if !operator && in_nested_scope && !of_this_block() {
            return None;
        }
        // A closure that runs an `EVAL` shares the names around it as cells.
        let named = self.env.get(&format!("&{name}"))?.deref_container();
        let target = match named.view() {
            ValueView::Routine { name: target, .. } => target.resolve().to_string(),
            ValueView::Sub(data) => match data.env.get("__mutsu_multi_dispatch_name")?.view() {
                ValueView::Str(target) => target.to_string(),
                _ => return None,
            },
            _ => return None,
        };
        (target != name && is_operator(&target) == operator).then_some(target)
    }


    fn static_default_value_for_typecheck(&mut self, expr: &Expr) -> Option<Value> {
        match expr {
            Expr::Literal(v) => Some(crate::value::Value::from(v.clone())),
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } => {
                self.eval_block_value(&[Stmt::Expr(expr.clone())]).ok()
            }
            Expr::ArrayLiteral(items)
                if items.iter().all(|item| matches!(item, Expr::Literal(_))) =>
            {
                self.eval_block_value(&[Stmt::Expr(expr.clone())]).ok()
            }
            Expr::BareWord(name) if crate::ast::core_named_type::is_core_type_name(name) => {
                // A type of the module or one it imports hides the core's
                // (`Cancellation :$c = Cancellation`): the call checks it.
                let hidden = self.scoped_type_object(name).is_some()
                    || self.package_type_alias(name).is_some()
                    || self.resolve_type_in_current_package(name).is_some();
                (!hidden).then(|| Value::package(Symbol::intern(name)))
            }
            _ => None,
        }
    }

    /// Reject parameter type constraints that name an unknown type. To avoid
    /// false positives we only flag a *simple, undecorated* uppercase type name
    /// (no `[]`/`()`/smiley/`::`/`<`), which is the typo case rakudo reports as
    /// X::Parameter::InvalidType. Decorated forms (parametric, coercion,
    /// smileys, qualified, captures) are left alone. `declared_types` holds the
    /// type names declared anywhere in the current compilation unit (collected
    /// before execution, since subs are pre-registered before their declaring
    /// type executes), so backward/forward references within the unit are valid.
    pub(crate) fn validate_param_type_constraints(
        &self,
        param_defs: &[ParamDef],
        declared_types: &std::collections::HashSet<String>,
        declared_packages: &std::collections::HashSet<String>,
        declared_classes: &std::collections::HashSet<String>,
        inherited_captures: &std::collections::HashSet<String>,
    ) -> Result<(), RuntimeError> {
        // Type-capture names declared in this signature (e.g. `::T`) are valid
        // type names for the rest of the signature.
        let captures: std::collections::HashSet<&str> = param_defs
            .iter()
            .filter_map(|pd| pd.captured_type_name())
            .collect();
        for pd in param_defs {
            let Some(tc) = pd.type_constraint.as_deref() else {
                continue;
            };
            // A native `array[T]` may only be parameterized with a *native*
            // element type (`int`/`uint`/`num`/`str`, …). A boxed type such as
            // `array[Int]` cannot back a native array, so rakudo fails the
            // parameterization at compile time (X::Comp::BeginTime). The boxed
            // `Array[Int]` (capital A) is fine and not matched here.
            if let Some(inner) = tc.strip_prefix("array[").and_then(|r| r.strip_suffix(']')) {
                let inner = inner.trim();
                if !inner.is_empty()
                    && !crate::runtime::native_types::is_native_array_element_type(inner)
                {
                    let mut attrs = ValueMap::default();
                    attrs.insert(
                        "message".to_string(),
                        Value::str(format!(
                            "An exception occurred while parameterizing array\nException details: Can only parameterize array with a native type, not {}",
                            inner
                        )),
                    );
                    return Err(RuntimeError::typed("X::Comp::BeginTime", attrs));
                }
            }
            // A parameterized form `Base[...]` (also how `Base of T` is stored,
            // including the type-only `(Base of T)` param named `__type_only__`)
            // on a non-parametric type (a plain class or a package/module) is
            // X::NotParametric. Built-in containers and roles are parametric and
            // mostly not in these statically-collected sets -- but a few
            // (NativeCall's `Pointer`, ...) ARE spliced in as genuine `class`
            // preludes and so DO land in `declared_classes`; `is_parametric_builtin_type_name`
            // is the same allowlist the runtime `is_non_parametric_type` check
            // uses, kept in one place so a type parameterizes consistently
            // whether or not its own declaration happens to be visible yet.
            // (Runtime `is_non_parametric_type` can't be used here: this
            // pre-pass runs before the type is registered.) This is checked
            // before the synthetic-param skip below because a `(Base of T)`
            // term param IS named `__type_only__`.
            if let Some(base) = tc.split_once('[').map(|(b, _)| b.trim())
                && !base.is_empty()
                && !crate::runtime::runtime_class_query::is_parametric_builtin_type_name(base)
                && (declared_packages.contains(base)
                    || declared_classes.contains(base)
                    // A role of the program may have a built-in type's name.
                    || !declared_types.contains(base)
                        && crate::known_types::is_non_parametric_builtin_type_name(
                            base,
                        ))
            {
                return Err(crate::runtime::runtime_class_query::not_parametric_error(
                    crate::symbol::Symbol::intern(base),
                ));
            }
            // A genuine literal-value param (`(42)`, `("foo")`) smartmatches a
            // value, so its "constraint" is not a type name and must not be
            // validated. A bare *type-only* param `(TypeName)` IS validated
            // below (an undeclared one is X::Parameter::InvalidType).
            if pd.name.starts_with("__") && !pd.is_type_only() {
                continue;
            }
            // A `::`-qualified name (`Foo::Nope`) is checked as a whole
            // (#20015): see `qualified_param_type_is_known`.
            if crate::qualified::is_qualified_str(tc) {
                if self.qualified_param_type_is_known(tc, declared_types, declared_packages) {
                    continue;
                }
            } else if tc.is_empty()
                // Only a bare identifier (letters/digits/_/-) starting uppercase is
                // considered; anything decorated is skipped as potentially valid.
                || !tc.starts_with(|c: char| c.is_ascii_uppercase())
                || !tc
                    .chars()
                    .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
            {
                continue;
            }
            // Bare value-params are not type names and must not be rejected:
            // uppercase value-terms (`Inf`, `NaN`, `True`, `False`) and built-in
            // enum values (`LittleEndian`, `Less`, ... — kept in the global base).
            if captures.contains(tc)
                || inherited_captures.contains(tc)
                || declared_types.contains(tc)
                || self.is_resolvable_type(tc)
                || self.has_type(tc)
                || self.is_type_alias_constant(tc)
                // A sigil-less value constant is a value constraint (#9962).
                || self.term_value(tc).is_some()
                || matches!(tc, "Inf" | "NaN" | "True" | "False" | "Empty")
                || crate::env::global_base_contains(tc)
            {
                continue;
            }
            // A `package`/`module` named `tc` exists but is not type-like enough
            // to qualify a parameter: throw X::Parameter::BadType, not the generic
            // invalid-typename error. Packages are gathered statically because this
            // pre-pass runs before the package is registered at runtime.
            if declared_packages.contains(tc) || self.is_declared_package(tc) {
                let msg = format!(
                    "Package '{}' is insufficiently type-like to qualify a parameter.  Did you mean 'class'?",
                    tc
                );
                let mut attrs = ValueMap::default();
                attrs.insert("type".to_string(), Value::str(tc.to_string()));
                attrs.insert("message".to_string(), Value::str(msg));
                return Err(RuntimeError::typed("X::Parameter::BadType", attrs));
            }
            let mut suggestions = self.types.suggest_type_names(tc);
            // Also suggest type/enum-value names declared in this same
            // compilation unit; they are not yet registered at this pre-pass
            // stage, so `suggest_type_names` (which reads the runtime registry)
            // cannot see them.
            let declared_vec: Vec<String> = declared_types.iter().cloned().collect();
            for s in Self::suggest_from_candidates(tc, &declared_vec) {
                if !suggestions.contains(&s) {
                    suggestions.push(s);
                }
            }
            let mut attrs = ValueMap::default();
            attrs.insert("typename".to_string(), Value::str(tc.to_string()));
            attrs.insert(
                "suggestions".to_string(),
                Value::array(suggestions.iter().cloned().map(Value::str).collect()),
            );
            let mut message = format!("Invalid typename '{}' in parameter declaration.", tc);
            if suggestions.len() == 1 {
                message.push_str(&format!(" Did you mean '{}'?", suggestions[0]));
            } else if suggestions.len() > 1 {
                let quoted: Vec<String> = suggestions.iter().map(|s| format!("'{}'", s)).collect();
                message.push_str(&format!(
                    " Did you mean any of these: {}?",
                    quoted.join(", ")
                ));
            }
            attrs.insert("message".to_string(), Value::str(message));
            return Err(RuntimeError::typed("X::Parameter::InvalidType", attrs));
        }
        Ok(())
    }

    /// Is `name` a `constant` bound to a type object — i.e. an alias usable
    /// wherever a type name is?
    ///
    /// `constant Foo = Int;` / `constant HANDLE = uint32;` puts a type object in
    /// the lexical scope, and Raku accepts the alias in a signature
    /// (`sub f(Foo $x --> Foo)`). C bindings lean on this heavily — the
    /// `NativeHelpers::Blob` tests declare `constant HANDLE = uint32` and return
    /// `--> HANDLE` — so rejecting the alias made the whole declaration fail to
    /// compile. Held as a *type object* value, so a plain env lookup identifies
    /// it: an alias is a `Package` value, unlike an ordinary constant.
    ///
    /// The binding must point at some *other* type. A `package`/`module` binds
    /// its own name to itself, and `my package A {}; sub foo(A $a)` is
    /// X::Parameter::BadType in Raku ("insufficiently type-like") — treating it
    /// as an alias here would swallow that error.
    pub(crate) fn is_type_alias_constant(&self, name: &str) -> bool {
        let Some(target) = self.resolve_type_alias_chain(name) else {
            return false;
        };
        self.is_resolvable_type(&target)
            || self.has_type(&target)
            || crate::runtime::nativecall::CType::from_type_name(&target).is_some()
    }

    /// Reject a sub return type (`--> NoSuchType` / `returns NoSuchType`) that
    /// names a type unknown to this compilation unit -> X::Undeclared (with
    /// `what` => "Type", `symbol` => the bad name). Mirrors the parameter-type
    /// check but uses the X::Undeclared hierarchy, matching rakudo
    /// ("Type 'NoSuchType' is not declared").
    pub(crate) fn validate_return_type_constraint(
        &self,
        return_type: Option<&str>,
        param_defs: &[ParamDef],
        declared_types: &std::collections::HashSet<String>,
        via_trait: bool,
        inherited_captures: &std::collections::HashSet<String>,
    ) -> Result<(), RuntimeError> {
        let Some(rt) = return_type else {
            return Ok(());
        };
        // Type-capture names declared in this signature (e.g. `::T`) are valid
        // return type names too (`sub f(::T $x --> T) {...}`).
        let captures: std::collections::HashSet<&str> = param_defs
            .iter()
            .filter_map(|pd| pd.captured_type_name())
            .collect();
        // Only an identifier starting uppercase, with or without a smiley, is
        // considered; anything else (`Positional[Int]`, lowercase native, …)
        // is skipped.
        let written = rt;
        let rt = crate::type_smiley::strip_type_smiley(rt);
        if !rt.starts_with(char::is_uppercase)
            || !rt
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
        {
            return Ok(());
        }
        // Well-known core constant terms are valid as literal return types
        // (`--> Empty`, `--> True`); they are not type names so
        // `is_resolvable_type` does not cover them.
        if matches!(rt, "Empty" | "True" | "False" | "NaN" | "Inf" | "IterationEnd") {
            return Ok(());
        }
        if captures.contains(rt)
            || inherited_captures.contains(rt)
            || declared_types.contains(rt)
            || self.is_resolvable_type(rt)
            || self.has_type(rt)
            || self.is_type_alias_constant(rt)
            || super::undeclared_decl_type::is_setting_only_type(rt)
        {
            return Ok(());
        }
        let suggestions = self.types.suggest_type_names(rt);
        let refusal = match via_trait {
            true => format!("Invalid typename '{written}'"),
            false => format!("Type '{written}' is not declared"),
        };
        let message = super::undeclared_decl_type::with_suggestions(refusal, &suggestions);
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message));
        attrs.insert(
            "suggestions".to_string(),
            Value::array(suggestions.iter().cloned().map(Value::str).collect()),
        );
        // A `returns`/`of` trait naming an undeclared type is X::InvalidType
        // (with `typename`); a `-->` signature arrow is X::Undeclared (with
        // `what` => "Type", `symbol`).
        if via_trait {
            attrs.insert("typename".to_string(), Value::str(written.to_string()));
            Err(RuntimeError::typed("X::InvalidType", attrs))
        } else {
            attrs.insert("what".to_string(), Value::str("Type".to_string()));
            attrs.insert("symbol".to_string(), Value::str(written.to_string()));
            Err(RuntimeError::typed("X::Undeclared", attrs))
        }
    }

    fn validate_static_default_typechecks(
        &mut self,
        param_defs: &[ParamDef],
    ) -> Result<(), RuntimeError> {
        for pd in param_defs {
            let Some(constraint) = &pd.type_constraint else {
                continue;
            };
            // A container or callable default is checked when a call binds it,
            // and a coercion takes the default through its source type.
            if pd.name.starts_with(['@', '%', '&'])
                || crate::runtime::types::is_coercion_constraint(constraint)
            {
                continue;
            }
            let base_constraint = default_check_constraint_base(constraint);
            if !self.has_type(base_constraint)
                && !crate::ast::core_named_type::is_core_type_name(base_constraint)
            {
                continue;
            }
            let Some(default_expr) = &pd.default else {
                continue;
            };
            // `Cancellation :$c = Cancellation` of an imported type: the parser
            // may have the type's full name, and its default is the same type.
            // One spelling in both places is one type, too: the name of a core
            // class that the unit imports another class for (#25348).
            if let Expr::BareWord(written) = default_expr
                && crate::qualified::last_segment(Symbol::intern(base_constraint)).as_str()
                    == written
            {
                continue;
            }
            let Some(default_value) = self.static_default_value_for_typecheck(default_expr) else {
                continue;
            };
            self.check_declared_default(constraint, default_value)?;
        }
        Ok(())
    }

    /// `register_sub_decl` for one *signature alternate* of a declaration whose
    /// plan compiled a body per alternate. The alternates of a name share one
    /// routine (and therefore one `state` cell, scoped by the compiler's shared
    /// `state_group`), so each alternate must be installed carrying the bytecode
    /// the compiler produced *for that signature* — a body recompiled on demand
    /// would key on the per-alternate signature and split the shared cell.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn register_sub_alternate_decl(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        return_type: Option<&String>,
        associativity: Option<&String>,
        body: &[Stmt],
        multi: bool,
        is_rw: bool,
        is_raw: bool,
        is_test_assertion: bool,
        is_hidden_from_backtrace: bool,
        supersede: bool,
        scope: crate::ast::SubScope,
        pass: crate::ast::DeclPass,
        custom_traits: &crate::opcode::DeclTraits,
        metadata: Option<&crate::opcode::CompiledRoutineMetadata>,
        compiled: Option<&std::sync::Arc<crate::compiled_lazy::LazyFn>>,
    ) -> Result<SubRegisterOutcome, RuntimeError> {
        self.register_sub_decl_with_metadata(
            name,
            params,
            param_defs,
            return_type,
            associativity,
            body,
            multi,
            is_rw,
            is_raw,
            is_test_assertion,
            is_hidden_from_backtrace,
            supersede,
            scope,
            pass,
            custom_traits,
            None,
            metadata,
            compiled,
            None,
        )
    }

    /// Whether registering a sub named `name` would raise `X::Redeclaration`
    /// because a conflicting `&name` (e.g. an earlier `my &name`) is already
    /// bound in the lexical env. Mirrors the env-`&name` check in
    /// `register_sub_decl_with_metadata`; the idempotent fast path consults it so it never
    /// short-circuits past a redeclaration error (the registry can hold an
    /// identical entry from a hoisted pass while a `my &name` declared afterward
    /// must still make the textual `sub name` a redeclaration).
    fn sub_decl_would_redeclare(&self, name: &str, is_lexical_hoist: bool) -> bool {
        let code_var_key = format!("&{}", name);
        let Some(existing) = self.env.get(&code_var_key) else {
            return false;
        };
        if matches!(existing.view(), ValueView::Mixin(..)) {
            return false;
        }
        let allow_lexical_shadow = (self.block_scope_depth > 0
            || is_lexical_hoist
            || self.in_inlined_block_frame())
            && (in_routine_called_by_eval(&self.routine_stack, name)
                || is_lexical_hoist
                || !self.eval_blocks_lexical_shadow());
        if allow_lexical_shadow {
            return false;
        }
        let is_in_eval = matches!(
            self.env.get("__mutsu_in_eval").map(Value::view),
            Some(ValueView::Bool(true))
        );
        let shadows_outer_eval_name = (is_in_eval && is_outer_amp_name(&code_var_key))
            || ModuleOuterAmpNames::holds(&code_var_key);
        !shadows_outer_eval_name && !self.runs_type_body()
    }

    /// Whether the body of a class or a role runs. A `&name` its environment
    /// holds can be a variable of the scope around the type, which a routine of
    /// the body hides; two declarations of the body itself the parser refuses.
    // Cost: O(1), registry probes.
    fn runs_type_body(&self) -> bool {
        let package = self.current_package_sym();
        let registry = self.types.registry();
        registry.classes.contains_key(package.as_str())
            || registry.roles.contains_key(package.as_str())
            || registry.role_composition_scopes.contains(&package)
    }

    #[allow(clippy::too_many_arguments)]
    pub(crate) fn register_compiled_sub_decl(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        return_type: Option<&String>,
        associativity: Option<&String>,
        body: &[Stmt],
        multi: bool,
        is_rw: bool,
        is_raw: bool,
        is_test_assertion: bool,
        is_hidden_from_backtrace: bool,
        supersede: bool,
        scope: crate::ast::SubScope,
        pass: crate::ast::DeclPass,
        custom_traits: &crate::opcode::DeclTraits,
        site_fingerprint: Option<u64>,
        metadata: &crate::opcode::CompiledRoutineMetadata,
        compiled: Option<&std::sync::Arc<crate::compiled_lazy::LazyFn>>,
        shared_signature: SharedSignature<'_>,
    ) -> Result<SubRegisterOutcome, RuntimeError> {
        self.register_sub_decl_with_metadata(
            name,
            params,
            param_defs,
            return_type,
            associativity,
            body,
            multi,
            is_rw,
            is_raw,
            is_test_assertion,
            is_hidden_from_backtrace,
            supersede,
            scope,
            pass,
            custom_traits,
            site_fingerprint,
            Some(metadata),
            compiled,
            shared_signature,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn register_sub_decl_with_metadata(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        return_type: Option<&String>,
        associativity: Option<&String>,
        body: &[Stmt],
        multi: bool,
        is_rw: bool,
        is_raw: bool,
        is_test_assertion: bool,
        is_hidden_from_backtrace: bool,
        supersede: bool,
        scope: crate::ast::SubScope,
        pass: crate::ast::DeclPass,
        custom_traits: &crate::opcode::DeclTraits,
        site_fingerprint: Option<u64>,
        metadata: Option<&crate::opcode::CompiledRoutineMetadata>,
        compiled: Option<&std::sync::Arc<crate::compiled_lazy::LazyFn>>,
        shared_signature: SharedSignature<'_>,
    ) -> Result<SubRegisterOutcome, RuntimeError> {
        self.resolve_decl_parameterizations(param_defs, return_type.map(String::as_str));
        if name.starts_with("infix:<") {
            // Declared here: record the compilation unit so the operator stays
            // lexically scoped to it (and to any EVAL unit nested inside it).
            let unit = self.current_unit;
            let is_new = !self.dispatch.user_declared_infix_ops.contains_key(name);
            let files = crate::runtime::cow_table_mut(&mut self.dispatch.user_declared_infix_ops)
                .entry(name.to_string())
                .or_default();
            // An entry that is already permissive (empty == exported) stays
            // permissive: narrowing it here would hide an operator that is
            // genuinely in scope elsewhere.
            if is_new || !files.is_empty() {
                files.insert(unit);
            }
            self.note_infix_decl(name, multi, param_defs);
        }
        // A plain (non-multi) `sub name` supersedes any earlier empty-signature
        // proto of the same name (e.g. an EVAL-scoped `proto bar {*}` followed
        // by a mainline `sub bar(...)`), so stop gating calls on it.
        if !multi {
            self.dispatch
                .empty_sig_proto_names
                .remove(&Symbol::intern(name));
        }
        // A prelude routine spliced into a host compunit (mutsu's NativeCall
        // helpers) belongs to no package the host declares: it registers under
        // `GLOBAL` so a method body running under any package can call it by
        // bare name, exactly as the prelude's `GLOBAL::`-prefixed classes do.
        // Registering it under the host's own package instead would leave it
        // invisible to those bodies, which is what the `is export` workaround
        // used to paper over — at the cost of re-exporting it to every importer
        // (see `NATIVECALL_SUB_PRELUDES`).
        if custom_traits
            .iter()
            .any(|(t, _)| t == crate::runtime::PRELUDE_SUB_TRAIT)
        {
            let global_key = Symbol::intern(&format!("GLOBAL::{}", name));
            // Only a *single* sub registers under the bare `GLOBAL::name`; a
            // `multi` lands on arity-suffixed keys instead, and claiming the
            // bare name for it would gate somebody else's real `GLOBAL::name`
            // (NativeCall's own exported `trait_mod:<is>` entry) behind this
            // splice's compunit and hide it everywhere else. The multi keys are
            // recorded after registration instead — see the prelude-multi block
            // further down.
            if !multi {
                // Remember that this `GLOBAL::` key is a prelude splice, not an
                // import alias. `reinstate_module_functions` needs the distinction
                // to put it back after a scope rollback — see
                // `prelude_registered_functions`.
                crate::runtime::cow_table_mut(&mut self.module.world.prelude_registered_functions.write_guard())
                    .insert(global_key);
                // ...and record WHICH compunit this copy was spliced into, before
                // the idempotence check below can swallow it. The registration is
                // process-global so that a method body under any package can reach
                // the helper, but rakudo scopes these names to the compunits that
                // `use NativeCall`, so resolution consults this set — see
                // `prelude_declaring_units` / `prelude_visible_here`.
                let unit = self.declaring_unit_sym();
                crate::runtime::cow_table_mut(&mut self.module.world.prelude_declaring_units.write_guard())
                    .entry(global_key)
                    .or_default()
                    .insert(unit);
            }
            // Remember the bare name as ambient, so the post-load seclusion of
            // a compunit's *private* top-level routines
            // (`seclude_private_toplevel_routines`) leaves it in `GLOBAL` where
            // every compunit's bodies can reach it. This is about the NAME, so
            // a `multi` prelude needs it too — its candidates live under
            // `GLOBAL::name/N`, but the name they answer to is the same one.
            crate::runtime::cow_table_mut(&mut self.module.world.prelude_sub_names.write_guard())
                .insert(Symbol::intern(name));
            // Every compunit that uses NativeCall carries its own copy of the
            // declaration, and they are identical by construction, so the first
            // one wins and the rest are no-ops rather than redeclarations.
            if !multi && self.types.routines().functions.contains_key(&global_key) {
                return Ok(SubRegisterOutcome::Unchanged);
            }
            if !self.current_package_is_global_name() {
                let saved = self.current_package();
                self.set_current_package("GLOBAL".to_string());
                let outcome = self.register_sub_decl_with_metadata(
                    name,
                    params,
                    param_defs,
                    return_type,
                    associativity,
                    body,
                    multi,
                    is_rw,
                    is_raw,
                    is_test_assertion,
                    is_hidden_from_backtrace,
                    supersede,
                    scope,
                    pass,
                    custom_traits,
                    site_fingerprint,
                    metadata,
                    compiled,
                    shared_signature,
                );
                self.set_current_package(saved);
                return outcome;
            }
        }
        // Which declarator the source wrote, from the plan's pass (the
        // `Stmt::MethodDecl` lowering in `src/compiler/stmt.rs` sets it);
        // `Sub` for every ordinary `sub` declaration.
        let declarator = pass.declarator;
        let is_method_value_decl = declarator != crate::ast::RoutineDeclarator::Sub;
        let allow_redeclare = supersede || is_method_value_decl;
        let is_our_scoped = scope == crate::ast::SubScope::Our;
        let is_lexical_hoist = pass.lexical_hoist;
        // Declared in a scope nested in its compilation unit's or routine's
        // own (an `if` body, a bare block): it may shadow an outer `&name`
        // binding, as rakudo's lexical `sub` does (#13855).
        let in_nested_scope = is_lexical_hoist || pass.nested_scope;
        let package = self.current_package();
        // Imports are aliases in the importing scope, not declarations in
        // that scope. A later local `sub` replaces the alias; once replaced,
        // the alias marker is consumed so another local declaration still
        // raises X::Redeclaration.
        //
        // The alias itself is recorded under whichever package was current at
        // `use` time (usually the file's top-level package), but a bare `sub`
        // written inside a nested block -- a `class`/`role`/`package` body --
        // registers under THAT block's own package. A plain `&name` env
        // binding the import installed is not package-scoped at all, so the
        // exemption must walk the same enclosing-package chain a bare name
        // would actually resolve through (`bare_name_packages()`), not just
        // the literal declaration-site package. Without this, re-exporting an
        // already-imported multi via `OUR::{'&name'} := &name` (the
        // `JSON::Class`/`META6` re-export idiom) made a class body's own
        // `multi sub` of that name a false "Redeclaration", because the
        // import landed under the file's package while the class-body
        // `multi sub` registers under the class's own package.
        let imported_routine_alias = !is_our_scoped
            && self
                .bare_name_packages()
                .iter()
                .any(|pkg| self.module.imported_routine_alias(pkg, name));
        // `constant &alias := &target` installs a routine value in the lexical environment, but Rakudo permits later `multi`
        // candidates on that alias and makes them visible through both names.
        // The candidate registration below merges the two registry families;
        // do not mistake the constant's routine value for a conflicting
        // ordinary sub declaration.
        let routine_alias = multi && self.routine_alias_target(name, in_nested_scope).is_some();
        // Idempotent re-registration fast path. A `RegisterSub` re-executes every
        // time its enclosing frame runs (e.g. a `my sub` inside a hot routine),
        // but the declaration it installs is constant. When a structurally
        // identical single (non-multi) sub with no user-visible traits is already
        // installed under this key, there is nothing to re-derive: refresh the
        // routine's callable id and return `Unchanged` so the caller leaves the
        // resolution caches intact. The `contains_key` guard keeps this correct
        // across block-scope restoration (a `my sub` removed when its scope exits
        // misses here and takes the full path).
        // A unit restarted from its CHECK-rewritten tree (#17644) declares its
        // routines again: each is a new routine over the restarted mainline's
        // scope, not the first compile's, which closed over a mainline that
        // never ran.
        let restarting_unit = self.dispatch.rewritten_unit_candidates.is_some();
        // A declaration the program's parse installed already (ADR-19959
        // slice 1): the routine is the one the parse installed, which a
        // `use M &name` may have handed out at parse time, so the unit keeps
        // it rather than declaring it a second time.
        if !restarting_unit && !multi && !self.dispatch.parse_installed_subs.is_empty() {
            let fq_sym = Symbol::intern(self.current_package_qualified(name));
            if self.types.routines().functions.contains_key(&fq_sym)
                && self.dispatch.parse_installed_subs.remove(&fq_sym)
            {
                self.note_declared_callable_id(&self.current_package(), name, pass);
                return Ok(SubRegisterOutcome::Unchanged);
            }
        }
        if let Some(site_fp) = site_fingerprint
            && !restarting_unit
            && !multi
            && !is_method_value_decl
            && !custom_traits.iter().any(|(t, _)| !t.starts_with("__"))
            && !self.sub_decl_would_redeclare(name, in_nested_scope)
        {
            let fq = self.current_package_qualified(name).to_string();
            let fq_sym = Symbol::intern(&fq);
            // Identity, not mere presence: `restore_routine_registry` puts a
            // whole snapshot of `registry.functions` back when a routine scope
            // ends, so this name can now hold a DIFFERENT declaration (another
            // routine's same-named inner `sub`) than the one recorded here. A
            // `contains_key` test would then report "already installed" and
            // leave that other routine's definition live inside this body —
            // `Digest::SHA2`'s `sha256` computing with `sha512`'s `rotr`.
            // The same declaration also means the same file: two modules
            // can each declare a same-bodied `sub foo is export` in GLOBAL
            // (roast's `Pseudo6c`/`Pseudo6e` each `sub pseudo-stash { MY:: }`),
            // and the second must not be taken for the first.
            let already_installed = self
                .dispatch
                .registered_fn_fingerprints
                .get(&fq_sym)
                .is_some_and(|(fp, installed)| {
                    *fp == site_fp
                        && !installed.routine_cell().is_stand_in()
                        && self
                            .types.routines()
                            .functions
                            .get(&fq_sym)
                            .is_some_and(|current| std::sync::Arc::ptr_eq(current, installed))
                        && installed.source_file.as_deref()
                            == self
                                .executing_source_file_for_module_load_sym()
                                .map(|file| file.as_str())
                });
            if already_installed {
                self.settle_ahead_registration(fq_sym, compiled);
                self.note_declared_callable_id(&self.current_package(), name, pass);
                // The routine the scope's entry installed may be wrapped or
                // handed out by now: it stays the one.
                // One that stands for a declaration still to run stays until
                // that runs in its place.
                let ahead = self
                    .types.routines()
                    .functions
                    .get(&fq_sym)
                    .is_some_and(|current| current.routine_cell().is_ahead());
                let stays = if ahead {
                    pass.hoisted || crate::runtime::compile_time_begin::is_program_parse()
                } else {
                    pass.entered
                };
                if !stays {
                    self.reclone_wrapped_registration(fq_sym);
                }
                return Ok(SubRegisterOutcome::Unchanged);
            }
        }
        // Derive-once re-install fast path. A `my sub` is removed from the registry
        // when its routine returns (lexical-scope snapshot/restore) and re-installed
        // on the next call. The registry no longer has it (so the idempotent path
        // above missed), but we derived an identical `FunctionDef` on an earlier
        // call — reuse that cached `Arc` instead of re-running the full AST→def
        // derivation. Restricted to simple single subs (no multi/our/traits/assoc)
        // so the streamlined install below covers every side effect the full path
        // would apply for this shape — EXCEPT the one below, which is why a
        // same-named outer multi family excludes this path rather than being
        // "covered": the full path (further down) `retain`s every
        // `{pkg}::{name}/…` candidate key out of the registry so the lexical
        // single takes the name over completely (a `my sub` shadowing a
        // `multi` of the same name). That `retain` ran on this routine's
        // FIRST call, which took the full path (nothing was cached in
        // `prepared_fn_defs` yet) — but a routine-scope restore puts the
        // multi's candidate keys straight back (the whole `functions` map is
        // swapped back to its pre-call snapshot), so every call after the
        // first found `!self.routines().functions.contains_key(&fq_sym)` true
        // again and took THIS path, which never re-runs that `retain` and so
        // left the shadowed multi visible again from the second call on
        // (issue #9080).
        if let Some(site_fp) = site_fingerprint
            && !restarting_unit
            && !multi
            && !is_method_value_decl
            && !is_our_scoped
            && associativity.is_none()
            && !custom_traits.iter().any(|(t, _)| !t.starts_with("__"))
            && !self.sub_decl_would_redeclare(name, in_nested_scope)
        {
            let pkg = self.current_package().to_string();
            let fq = crate::qualified::qualified_text(&pkg, name)
                .as_str()
                .to_string();
            let fq_sym = Symbol::intern(&fq);
            let multi_prefix = format!("{}/", fq_sym.as_str());
            let shadows_outer_multi = self
                .fn_keys_for_base(name)
                .iter()
                .any(|k| k.as_str().starts_with(&multi_prefix));
            if !shadows_outer_multi
                && !self.types.routines().functions.contains_key(&fq_sym)
                && let Some(cached) = self
                    .dispatch
                    .prepared_fn_defs
                    .latest(fq_sym, site_fp)
                    .cloned()
            {
                // `install_function`, not a plain insert: this is THE per-call
                // re-install, and `cached` is the very `Arc` the previous call
                // installed, so the map lands in a state it has already been in
                // and the version stamp should say so rather than name a new one
                // (#8314, `runtime::function_table`).
                let cached = self.dispatch.unwrapped_clone_of(cached);
                self.dispatch
                    .prepared_fn_defs
                    .keep(fq_sym, site_fp, cached.clone());
                self.types.routines_mut()
                    .deref_mut_tables()
                    .install_function(fq_sym, cached.clone());
                self.note_main_unit_routine(&pkg, name);
                // Invalidate name-keyed resolution caches. Exactly one key
                // moved, so the base-name index keeps every other base name:
                // this path is the per-call re-install of a routine-local
                // `my sub`, which runs on every call and used to throw the
                // whole index away (#8314).
                self.invalidate_fn_resolution_for_keys([fq_sym]);
                self.dispatch
                    .registered_fn_fingerprints
                    .insert(fq_sym, (site_fp, cached));
                if !crate::qualified::is_global_name(&pkg) {
                    self.types.mark_my_scoped_routine(fq);
                }
                self.note_declared_callable_id(&pkg, name, pass);
                return Ok(SubRegisterOutcome::Installed {
                    multi_keys: Vec::new(),
                });
            }
        }
        if metadata.is_some_and(|metadata| metadata.has_param_return_redeclaration) {
            return Err(RuntimeError::new(
                "X::Redeclaration: only one way of specifying sub-signature return type allowed",
            ));
        }
        if metadata.is_none() {
            crate::runtime::registration::validate_callable_param_return_redeclaration(param_defs)?;
        }
        // A routine declared inside a module keeps running after the module's
        // loading frame has gone away.  Resolve its bare user-defined type
        // constraints while that declaring package is still current; leaving
        // `Result` in `sub make(--> Result)` makes the later caller-side check
        // look for a global `Result` instead of `Module::Result`.
        // A `constant` alias of a type (`--> size_t` under upstream
        // NativeCall's `constant size_t = NativeCall::Types::size_t`) names
        // the aliased type, also resolved here (#11555).
        // Not in the hoist pass, whose `constant`s are not assigned yet.
        let resolve_aliases = !pass.hoisted;
        let effective_return_type = return_type.map(|rt| {
            let resolved = rt.replace("::?CLASS", &package);
            let resolved = self.resolve_method_type_name(&package, &resolved);
            resolve_aliases
                .then(|| self.declared_type_alias_target(&resolved))
                .flatten()
                .unwrap_or(resolved)
        });
        if let Some(spec) = return_type
            // Prefer the plan-lowered classification when available: it was
            // decided once at compile time against the parser's (already
            // whole-file-complete) type registry, so it is immune to sub
            // hoisting running before an earlier-or-later `subset` statement
            // has actually executed (#8657). `self.is_definite_return_spec`
            // is only a fallback for the theoretical metadata-less path.
            && metadata.map_or_else(
                || self.is_definite_return_spec(spec),
                |metadata| {
                    metadata
                        .is_definite_return_value
                        .unwrap_or_else(|| self.is_definite_return_spec(spec))
                },
            )
            && metadata.map_or_else(
                || crate::runtime::registration::body_contains_non_nil_return(body),
                |metadata| metadata.has_non_nil_return,
            )
        {
            return Err(crate::runtime::registration::malformed_return_value_compile_error(spec));
        }
        // Auto-detect @_ / %_ usage for subs without explicit signatures
        // A plan's signature is immutable across registrations. Keep its Arc
        // until a load-time alias or class-name resolution actually changes a
        // parameter; only that declaration needs a private copy.
        let (mut effective_param_defs, empty_sig) = if let Some(metadata) = metadata {
            // The plan records the declaration as written; a declared
            // signature is `param_defs` itself, which the caller may have
            // rewritten (type aliases its declaring frame resolved, see
            // `exec_register_sub_op_in_registry`). Only a signature-less
            // routine's implicit `*@_`/`*%_` comes from the plan.
            let defs = if param_defs.is_empty() {
                std::sync::Arc::new(metadata.implicit_param_defs.clone())
            } else {
                shared_signature
                    .map(|(_, defs)| (*defs).clone())
                    .unwrap_or_else(|| std::sync::Arc::new(param_defs.to_vec()))
            };
            (defs, metadata.empty_sig)
        } else if param_defs.is_empty() && params.is_empty() {
            let (use_positional, use_named) =
                crate::method_signature_shared::auto_signature_uses(body);
            let mut defs = Vec::new();
            if use_positional {
                defs.push(ParamDef::slurpy("@_"));
            }
            if use_named {
                defs.push(ParamDef::slurpy("%_"));
            }
            // If neither @_ nor %_ is used, this is a true empty signature
            let is_empty = defs.is_empty();
            (std::sync::Arc::new(defs), is_empty)
        } else {
            (std::sync::Arc::new(param_defs.to_vec()), false)
        };
        // `::?CLASS` in a class-scoped sub's signature is fixed to the
        // declaring class at compile time. Methods already receive this
        // substitution in `registration_class_body_method`; ordinary subs
        // (including exported operator multis) are registered through this
        // path while the class package is current and need the same
        // treatment. Leaving the pseudo-type unresolved makes the candidate
        // effectively unconstrained, so a class's `infix:<eqv>` can intercept
        // Array comparisons and its `infix:<*>` can intercept Array math.
        let raw_param_defs_for_key_check = effective_param_defs.clone();
        let current_package = self.current_package();
        let is_class_scoped = self.types.registry().classes.contains_key(&current_package);
        for index in 0..effective_param_defs.len() {
            if let Some(tc) = effective_param_defs[index].type_constraint.clone() {
                let resolved = if is_class_scoped {
                    tc.replace("::?CLASS", &current_package)
                } else {
                    tc.clone()
                };
                // A candidate's nominal constraint belongs to its declaring
                // package too. Its dispatch key must retain that identity
                // after the declaring scope has gone away.
                let resolved = self.resolve_method_type_name(&current_package, &resolved);
                // One the compiler found to be a `my` type of the scope is no
                // import of the name. That type may be declared only later.
                let is_import = !resolved.contains('\u{0}')
                    && crate::param_code::ParamCode::names_lexical_type(
                        &effective_param_defs[index].code,
                    );
                if resolved != tc && !is_import {
                    std::sync::Arc::make_mut(&mut effective_param_defs)[index]
                        .type_constraint = Some(resolved);
                }
            }
        }
        // Type aliases, as for the return type above. Multi candidates retain
        // their existing alias-spelling registration behavior.
        if !multi
            && resolve_aliases
            && let Some(defs) = self.canonical_signature_param_types(&effective_param_defs)
        {
            effective_param_defs = std::sync::Arc::new(defs);
        }
        // An alias of a parameterization (`constant OidArray = CArray[Oid]`)
        // only shows its `C[T]` spelling now.
        self.resolve_decl_parameterizations(
            &effective_param_defs,
            effective_return_type.as_deref(),
        );
        self.validate_static_default_typechecks(&effective_param_defs)?;
        let mut deprecated_message = None;
        for (t, arg) in custom_traits.iter() {
            if t == "DEPRECATED" {
                // `is DEPRECATED($expr)`: the message is the expression's value
                // when the declaration runs, not on the hoisting pass, which
                // precedes the statements the expression may read.
                match arg {
                    Some(arg) if !pass.hoisted => {
                        let value = self.eval_decl_trait_arg(arg)?;
                        deprecated_message = Some(
                            if value.is_nil() || matches!(value.view(), ValueView::Package(_)) {
                                String::new()
                            } else {
                                value.to_string_value()
                            },
                        );
                    }
                    // The hoisting pass does not know the message yet; the
                    // declaration itself installs the deprecated routine.
                    Some(_) => {}
                    None => deprecated_message = Some(String::new()),
                }
                break;
            } else if let Some(msg) = t.strip_prefix("DEPRECATED:") {
                deprecated_message = Some(msg.to_string());
                break;
            }
        }
        if multi {
            let single_key = self.current_package_qualified(name).to_string();
            // Skip this check during the hoist pass. Sub declarations (including
            // multi candidates) are hoisted and registered before the
            // in-sequence `RegisterProtoSub` for an `our proto` runs, so at hoist
            // time the proto is not yet in `proto_subs`. Each multi candidate is
            // also re-registered in textual order, which runs *after* the proto;
            // that in-sequence registration enforces the check with the proto
            // present. (`lexical_hoist` only marks block-scope hoists; the
            // mainline hoist sets `hoisted` instead.)
            let is_hoisted = is_lexical_hoist || pass.hoisted;
            if is_our_scoped
                && !is_hoisted
                && !self.types.routines().proto_subs_contains(&single_key)
                && !self.imports_routine_family(name)
            {
                let mut attrs = ValueMap::default();
                attrs.insert("scope".to_string(), Value::str("our".to_string()));
                attrs.insert(
                    "message".to_string(),
                    // rakudo's own wording, verbatim (v2026.06): the message a
                    // user sees for this should be the one the spec's
                    // implementation gives, and it says what to do about it.
                    Value::str(
                        "Cannot use 'our' with individual multi candidates. \
                         Please declare an our-scoped proto instead"
                            .to_string(),
                    ),
                );
                return Err(RuntimeError::typed("X::Declaration::Scope::Multi", attrs));
            }
        }
        if is_test_assertion {
            note_test_assertion_decl(name);
        }
        let mut new_def = FunctionDef {
            package: Symbol::intern(&self.current_package()),
            name: Symbol::intern(name),
            params: shared_signature
                .map(|(params, _)| (*params).clone())
                .unwrap_or_else(|| std::sync::Arc::new(params.to_vec())),
            param_defs: effective_param_defs,
            body: body.to_vec(),
            is_test_assertion,
            is_hidden_from_backtrace,
            is_cached: custom_traits.iter().any(|(t, _)| t == "cached"),
            is_rw,
            is_raw,
            declarator,
            empty_sig,
            is_stub: metadata.map_or_else(
                || crate::runtime::registration::is_stub_routine_body(body),
                |metadata| metadata.is_stub,
            ),
            return_type: effective_return_type,
            is_default: custom_traits.iter().any(|(t, _)| t == "default"),
            deprecated_message,
            op_prec: custom_traits.iter().find_map(|(t, arg)| {
                (t == "__prec")
                    .then(|| {
                        arg.as_ref()?
                            .literal()?
                            .as_str()
                            .map(crate::op_prec::OpPrec::decode)
                    })
                    .flatten()
            }),
            source_file: self.executing_source_file_for_module_load(),
            source_line: None,
            // Stamped by the parse at the program's top level (ADR-17558 5b).
            decl_order: crate::runtime::compile_time_use::parse_decl_order(custom_traits)
                .unwrap_or_else(crate::runtime::resolution::next_decl_order),
            scope_depth: crate::runtime::compile_time_use::parse_scope_depth(custom_traits),
            is_multi_rule: false,
            parse_order: crate::runtime::compile_time_use::parse_decl_order(custom_traits)
                .or_else(|| crate::runtime::compile_time_use::parse_scope_order(custom_traits)),
            compiled: Default::default(),
            dispatchee_host: Default::default(),
            // Seed the structural fingerprint eagerly from the plan (ADR-0019
            // C6e-3): the lazy fill re-hashes `def.body` on a miss, which a
            // body-less plan-derived def will not be able to serve once
            // `legacy_body` is dropped.
            body_fp_cache: {
                let cell = std::sync::OnceLock::new();
                if let Some(metadata) = metadata {
                    let _ = cell.set(metadata.body_fingerprint);
                }
                cell
            },
            // The declaring frame's readonly marks, for a code value of this
            // routine (#11070; see `sub_value_for_routine`).
            captured_readonly_host: crate::value::captured_readonly_slot(self.lexicals.capture_declaring_readonly_state()),
            // Seed the OTF-gate body facts eagerly from the plan (ADR-0019
            // C6e): same reason as above. A metadata-less caller (the prelude /
            // forward-declaration walkers) keeps the lazy fill.
            body_facts_cache: {
                let cell = std::sync::OnceLock::new();
                if let Some(metadata) = metadata {
                    let _ = cell.set(metadata.body_facts);
                }
                cell
            },
            composed_role: None,
            routine_host: Default::default(),
        };
        if let Some(prec) = &new_def.op_prec {
            new_def.routine_cell().note_op_prec(prec.clone());
        }
        new_def.routine_cell().note_declared_traits(
            custom_traits.iter().map(|(t, _)| t.as_str()),
            new_def.is_hidden_from_backtrace,
            new_def.deprecated_message.as_ref(),
        );
        // The seeded values must equal what the lazy fill would compute while
        // the body is still attached — a divergence here would silently change
        // multi-candidate identity or redeclaration comparison after the
        // `legacy_body` drop, so pin it in debug builds (the whole `t/` suite
        // runs on the debug binary in CI).
        if let Some(metadata) = metadata
            && !new_def.body.is_empty()
        {
            debug_assert_eq!(
                metadata.body_fingerprint,
                crate::ast::function_body_fingerprint(
                    &new_def.params,
                    &raw_param_defs_for_key_check,
                    &new_def.body
                ),
                "plan-seeded body_fingerprint diverges from the def for {name}"
            );
            debug_assert_eq!(
                metadata.body_facts.registration_identity,
                crate::ast::registration_identity_fingerprint(
                    &new_def.params,
                    &raw_param_defs_for_key_check,
                    &new_def.body
                ),
                "plan-seeded registration_identity diverges from the def for {name}"
            );
        }
        if let Some(compiled) = compiled {
            // Decoded and adapted to this def when the routine is first used
            // (ADR-12026 §2.2).
            new_def.compiled = crate::ast::host_slot::HostSlot::new(std::sync::Arc::new(
                crate::compiled_lazy::RoutineBody::adapted_to(
                    compiled.clone(),
                    crate::compiled_lazy::AdaptInputs::of(
                        &new_def,
                        crate::runtime::named_fast_fill,
                    ),
                ),
            ));
        }
        let single_key = self.current_package_qualified(name).to_string();
        let single_key_sym = Symbol::intern(&single_key);
        let has_single = self.types.routines().functions.contains_key(&single_key_sym);
        // `method foo is export` installs a synthetic, arity-qualified
        // function candidate so `import Class` can expose `foo($obj)`.  It is
        // not a package-level multi declaration, and Raku permits a later
        // same-named plain `sub foo(...)` in the class body.  Do not let that
        // export bridge trigger the ordinary sub-vs-multi redeclaration rule;
        // real multi candidates remain part of the check.
        let has_multi = {
            let functions = &self.types.routines().functions;
            // A `MAIN` family another compunit exported into a lexical scope
            // (`{ use App::Stouch; }` ahead of the script's own `BEGIN sub
            // MAIN(|) { }`, as App::Stouch's tests do) is lexical to that
            // scope, so it is no redeclaration of this compunit's `MAIN`.
            let this_unit =
                self.io.unit_of_source_sym(new_def.source_file.as_deref().map(Symbol::intern));
            let foreign_main = name == "MAIN";
            functions.family_keys(single_key_sym.as_str()).iter().any(|k| {
                functions.get(k).is_some_and(|def| {
                    def.declarator != crate::ast::RoutineDeclarator::Method
                        && self.family_visible_to_unit(def.name, def, this_unit)
                        && !(foreign_main
                            && self.io.unit_of_source_sym(
                                def.source_file.as_deref().map(Symbol::intern),
                            ) != this_unit)
                })
            })
        };
        let has_proto = self.types.routines().proto_subs_contains(&single_key);
        let allow_lexical_shadow = (self.block_scope_depth > 0
            || in_nested_scope
            || self.in_inlined_block_frame())
            && (in_routine_called_by_eval(&self.routine_stack, name)
                || in_nested_scope
                || !self.eval_blocks_lexical_shadow());
        let code_var_key = format!("&{}", name);
        // The same declaration re-executing is no redeclaration: a role body's
        // `sub ... is export` runs again every time the role body does (a
        // specialization, `Role.method`), while the first run's export already
        // sits in the importer's `&name` binding (CSS::Units' `sub dimension`).
        // Recorded under the package the FIRST run installed it in, which is
        // not this one's when the role body re-runs for a caller's package, so
        // the whole table is asked; only reached when a conflict would be raised.
        // The hoisted twin of this declaration registered under its own
        // fingerprint when this run resolved a type alias the hoist pass
        // could not see (#21926); its install is this declaration's too.
        let same_site_reexecution = || {
            !multi
                && [site_fingerprint, pass.hoisted_twin]
                    .into_iter()
                    .flatten()
                    .any(|site_fp| {
                        self.dispatch
                            .registered_fn_fingerprints
                            .values()
                            .any(|(fp, _)| *fp == site_fp)
                    })
        };
        // A sub declared inside `EVAL` is lexically scoped to that EVAL and its
        // registry is restored afterwards, so it may shadow an `&name` that
        // already existed in the enclosing scope (e.g. a loop's `my &name := EVAL
        // 'sub name {...}'`, where a previous iteration's binding or a forward
        // `my &name` placeholder still lingers in env). But a name declared
        // *inside* the same EVAL (`EVAL 'my &x; sub x {}'`) still conflicts.
        let is_in_eval = matches!(
            self.env.get("__mutsu_in_eval").map(Value::view),
            Some(ValueView::Bool(true))
        );
        let shadows_outer_eval_name = (is_in_eval && is_outer_amp_name(&code_var_key))
            || ModuleOuterAmpNames::holds(&code_var_key);
        // A replayed deferred registration (ADR-21203) runs long after its
        // unit's mainline, in whatever scope first looked the name up: an
        // `&name` visible there is the caller's lexical, never a declaration of
        // the replayed unit, so it cannot be redeclared by it (#21547).
        let replaying_deferred = self.module.registration_materializing != 0;
        if !replaying_deferred && let Some(existing) = self.env.get(&code_var_key) {
            // Mixin values in &name come from trait_mod and should not block registration.
            // So does the dispatcher of the very family a `multi` joins: an
            // imported `&trait_mod:<is>` (NativeCall's `sub EXPORT`) is not a
            // plain `sub` that the new candidate would redeclare, however many
            // module levels it travelled through to reach this scope.
            if !matches!(existing.view(), ValueView::Mixin(..))
                && !(multi && Self::is_family_dispatcher_of(existing, name))
                && !shadows_outer_eval_name
                && !allow_lexical_shadow
                && !self.runs_type_body()
                && !imported_routine_alias
                && !is_our_scoped
                && !is_method_value_decl
                && !routine_alias
                // A `my &x` placeholder is a Callable type object, not the sub's
                // own earlier install: `my &x; sub x {}` is a redeclaration even
                // though the hoisted run of `sub x {}` already recorded its site.
                // Nor is the hoisted twin, bound here for an `EVAL` of the
                // scope that may have declared a `sub x` of its own.
                && !(matches!(existing.view(), ValueView::Sub(..))
                    && (same_site_reexecution()
                        || self
                            .types
                            .routines()
                            .functions
                            .get(&single_key_sym)
                            .is_some_and(|installed| {
                                self.hoisted_twin_of(installed, &new_def, multi, restarting_unit).0
                            })))
            {
                return Err(RuntimeError::redeclaration_routine(name));
            }
        }
        let has_user_custom_traits = custom_traits.iter().any(|(t, _)| !t.starts_with("__"));
        // Clone the existing def out so the guard drops before mutating self.env
        // (registration cold path, so the FunctionDef clone is cheap enough).
        let existing = self.types.routines().functions.get(&single_key_sym).cloned();
        let mut redeclares_hoisted_twin = false;
        if let Some(existing) = existing {
            let (same_decl, refines_aliases) =
                self.hoisted_twin_of(&existing, &new_def, multi, restarting_unit);
            redeclares_hoisted_twin = refines_aliases;
            // The installed def carries the alias-resolved return type (the
            // in-sequence pass rewrites `--> Pointer` to the type the constant
            // names), so a hoist pass that re-arrives with the written spelling
            // (a parametric role body running again for another
            // parameterization) is the same declaration.
            let same_return = existing.return_type == new_def.return_type
                || new_def.return_type.as_deref().is_some_and(|rt| {
                    self.declared_type_alias_target(rt)
                        .is_some_and(|target| existing.return_type.as_deref() == Some(&*target))
                });
            // Another scope's routine of the same text is another declaration:
            // the names in it are that scope's (`my subset S` of two routines
            // whose `sub f(S $x) { $x }` read alike, #25475).
            let other_scopes = allow_lexical_shadow
                && existing.body_fingerprint() != new_def.body_fingerprint();
            let same = same_decl && !refines_aliases && same_return && !other_scopes;
            // The identical declaration already installed here may have been
            // installed *without* a compiled body (a forward-declaration or
            // prelude pass registers from a source declaration and carries no
            // plan). Hand it this plan's bytecode instead of leaving the routine
            // to compile its body on demand at the first call.
            if same
                && new_def.compiled.is_some()
                && existing.compiled.is_none()
                && let Some(slot) = self.types.routines_mut().functions_mut().get_mut(&single_key_sym)
            {
                std::sync::Arc::make_mut(slot)
                    .compiled
                    .clone_from(&new_def.compiled);
            }
            // What the prepass registered for this declaration is back once the
            // block around it has ended.
            if same_decl && existing.body_fingerprint() == new_def.body_fingerprint() {
                self.settle_ahead_registration(single_key_sym, compiled);
            }
            if same && !has_user_custom_traits {
                // The package's table holds the same routine, its code included.
                let installed = self.types.routines().functions.get(&single_key_sym).cloned();
                if is_our_scoped && let Some(installed) = installed {
                    self.install_our_scoped(single_key_sym, installed);
                }
                if imported_routine_alias {
                    self.module.remove_imported_routine_alias(&package, name);
                    self.env.remove(&format!("&{name}"));
                    self.env.remove(&format!("&{package}::{name}"));
                }
                // A structurally identical stub at a DIFFERENT site (line) is
                // recognized as `same` (registration_identity strips SetLine),
                // so its own site fingerprint must still be remembered here —
                // otherwise its in-place re-arrival after the real definition
                // lands would look like a textually new stub and die (the
                // double-stub-then-define shape).
                if new_def.is_stub
                    && let Some(fp) = site_fingerprint
                {
                    crate::runtime::cow_table_mut(&mut self.dispatch.registered_stub_decl_sites)
                        .insert((single_key_sym, fp));
                }
                self.note_declared_callable_id(&self.current_package(), name, pass);
                return Ok(SubRegisterOutcome::Unchanged);
            }
            // When re-registering a hoisted sub with custom traits, skip redeclaration
            // checks but don't return early — fall through to apply trait_mod:<is>.
            if same && has_user_custom_traits {
                // Fall through to trait dispatch below
            } else {
                let same_signature = existing.package == new_def.package
                    && existing.name == new_def.name
                    && existing.params == new_def.params
                    && format!("{:?}", existing.param_defs) == format!("{:?}", new_def.param_defs);
                // "Declared with no body" must be judged from the declaration
                // (plan metadata), not from the `legacy_body` payload — a
                // body-less plan-derived def re-registers with an empty AST
                // body even when the declaration has a real one (C6e-3).
                let decl_body_is_empty =
                    metadata.map_or_else(|| body.is_empty(), |m| m.body_is_empty);
                if decl_body_is_empty && same_signature {
                    self.note_declared_callable_id(&self.current_package(), name, pass);
                    return Ok(SubRegisterOutcome::Unchanged);
                }
            }
        }
        let existing_is_stub = self
            .types.routines()
            .functions
            .get(&single_key_sym)
            .is_some_and(|existing| existing.is_stub);
        // A `my sub` and an `our sub` of a block below it are two symbols: one
        // is lexical, the other the package's. Two of one scope are refused at
        // compile time.
        let existing_is_our = has_single && {
            let routines = self.types.routines();
            let installed = routines.functions.get(&single_key_sym);
            let of_package = routines.our_scoped_functions.get(&single_key_sym);
            matches!((installed, of_package), (Some(a), Some(b)) if std::sync::Arc::ptr_eq(a, b))
        };
        let other_symbol = !is_method_value_decl
            && if is_our_scoped {
                !multi && !existing_is_our && (has_single || has_multi && !has_proto)
            } else {
                existing_is_our
            };
        // Registered ahead of its block, the package's leaves the name to the
        // lexical one.
        let over_eval_caller = is_in_eval && is_outer_routine_key(single_key_sym);
        if other_symbol
            && is_our_scoped
            && !allow_lexical_shadow
            && (pass.hoisted || !over_eval_caller)
        {
            let routine = std::sync::Arc::new(new_def);
            self.install_our_scoped(single_key_sym, routine);
            self.note_declared_callable_id(&self.current_package(), name, pass);
            return Ok(SubRegisterOutcome::Unchanged);
        }
        // These REGISTRY checks need the EVAL shadow exemption too, and the
        // `&name` snapshot cannot supply it: the two records of a declaration
        // do not always agree about what exists. A `my sub` declared inside a
        // block that runs as a *callable* leaves a registry entry reachable
        // afterwards without leaving an `&name` in any visible env tier — so
        // `shadows_outer_eval_name` was false while `has_single` was true, and
        // an EVAL'd `sub` of that name raised "Redeclaration of routine"
        // instead of shadowing it. `roast/S04-statements/given.t` is exactly
        // that: it EVALs a fresh `sub test-given` per subtest while an earlier
        // subtest's `my sub test-given` is still registered.
        let shadows_outer_eval_single = is_in_eval && is_outer_routine_key(single_key_sym);
        let shadows_outer_eval_multi = is_in_eval
            && self
                .types.routines()
                .functions
                .family_keys(single_key_sym.as_str())
                .into_iter()
                .all(is_outer_routine_key);
        if multi {
            if has_single
                && !has_proto
                && !allow_redeclare
                && !allow_lexical_shadow
                && !imported_routine_alias
                && !shadows_outer_eval_single
                && !has_user_custom_traits
                && !other_symbol
            {
                return Err(RuntimeError::redeclaration_routine(name));
            }
        } else if !allow_redeclare
            && !allow_lexical_shadow
            && !imported_routine_alias
            && !has_user_custom_traits
            && !redeclares_hoisted_twin
            && !other_symbol
        {
            if has_multi && !has_proto && !shadows_outer_eval_multi {
                return Err(RuntimeError::redeclaration_routine(name));
            }
            // A unit restarted from its CHECK-rewritten tree declares the
            // first compile's routines again (#17644, #17886); the first
            // compile already rejected any genuine redeclaration.
            if has_single
                && !existing_is_stub
                && !shadows_outer_eval_single
                && !restarting_unit
                && !same_site_reexecution()
            {
                // A stub declaration re-arriving from its own site: `RegisterSub`
                // executes both hoisted and in place, so by the time the stub's
                // in-place copy runs, the real definition it forward-declared may
                // already have replaced it in the registry. That is the SAME
                // declaration re-executing, not a textually new stub after the
                // definition (a different site, hence a different fingerprint,
                // which still errors like raku). Without this, `sub f {...};
                // sub f {42}` died or survived depending on hoist order — see
                // todo/tickets/stub-redeclaration-is-position-sensitive.md.
                if new_def.is_stub
                    && let Some(fp) = site_fingerprint
                    && self
                        .dispatch
                        .registered_stub_decl_sites
                        .contains(&(single_key_sym, fp))
                {
                    self.note_declared_callable_id(&self.current_package(), name, pass);
                    return Ok(SubRegisterOutcome::Unchanged);
                }
                return Err(RuntimeError::redeclaration_routine(name));
            }
        }
        let mut def = new_def;
        // Resolve the fingerprint through the def (seeded from the plan for
        // plan-derived defs) BEFORE `def` is moved into the registry below;
        // computed only for the rare trait that needs it, so ordinary installs
        // never pay a body hash here.
        let hidden_from_usage_fp = custom_traits
            .iter()
            .any(|(t, _)| t == "hidden-from-USAGE")
            .then(|| def.body_fingerprint());
        if !multi
            && (allow_lexical_shadow || imported_routine_alias)
            && (!is_our_scoped || other_symbol)
        {
            let lexical_single = self.current_package_qualified(name).to_string();
            // Candidates private to another compunit are not the ones shadowed.
            let this_unit =
                self.io.unit_of_source_sym(def.source_file.as_deref().map(Symbol::intern));
            let shadowed: Vec<Symbol> = {
                let functions = &self.types.routines().functions;
                functions
                    .family_keys(&lexical_single)
                    .into_iter()
                    .filter(|key| {
                        functions.get(key).is_some_and(|candidate| {
                            self.family_visible_to_unit(candidate.name, candidate, this_unit)
                        })
                    })
                    .chain([Symbol::intern(&lexical_single)])
                    .collect()
            };
            for key in shadowed {
                self.types.routines_mut().functions_mut().remove(&key);
            }
            // Invalidate name-keyed resolution caches. Every key the `retain`
            // above can drop is `Pkg::name` or `Pkg::name/…`, so they all share
            // one base name (#8314).
            self.invalidate_fn_resolution_for_keys([Symbol::intern(&lexical_single)]);
        }
        // A `multi` that lexically shadows a same-named *single* takes the name
        // over completely, exactly as the `!multi` case above does — otherwise
        // the shadowed single stays registered and keeps answering the call,
        // which is how a sibling block's `sub f` went on being called from a
        // block whose own `multi f` had just been declared. Sibling candidates
        // of this multi's own group are keyed with a `/` suffix and are left
        // alone.
        if multi
            && (allow_lexical_shadow || imported_routine_alias || other_symbol)
            && !is_our_scoped
            && has_single
            && !has_proto
        {
            let lexical_single = crate::qualified::qualified(
                self.current_package_sym(),
                crate::qualified::known_symbol(name),
            );
            self.types.routines_mut().functions_mut().remove(&lexical_single);
            self.invalidate_fn_resolution();
        }
        if let Some(assoc) = associativity {
            crate::runtime::cow_table_mut(&mut self.dispatch.operator_assoc)
                .insert(name.to_string(), assoc.clone());
            let qualified = self.current_package_qualified(name).to_string();
            crate::runtime::cow_table_mut(&mut self.dispatch.operator_assoc)
                .insert(qualified, assoc.clone());
        }
        // The keys this `multi` candidate is installed under, handed to the
        // export path so it aliases only this candidate (#11761).
        let mut installed_multi_keys: Vec<Symbol> = Vec::new();
        if multi {
            let arity = if def.param_defs.is_empty() && !params.is_empty() {
                // Auto-params ($^a, $^b): param_defs is empty but params
                // contains the placeholder variable names.
                params.len()
            } else {
                def.param_defs
                    .iter()
                    .filter(|p| {
                        !p.named
                            && (!p.slurpy || p.name == "_capture")
                            && !p.is_capture_subsignature()
                    })
                    .count()
            };
            let type_sig: Vec<&str> = def
                .param_defs
                .iter()
                .filter(|p| {
                    !p.named && (!p.slurpy || p.name == "_capture") && !p.is_capture_subsignature()
                })
                .map(|p| p.type_constraint.as_deref().unwrap_or("Any"))
                .collect();
            let has_types = type_sig.iter().any(|t| *t != "Any");
            // When `name` is a synonym created via `constant &name := &other`,
            // a later `multi sub name(...)` candidate must extend the *shared* routine
            // so that both names dispatch it (raku: `&name === &other`). Register the
            // candidate under both the declared name and the alias target.
            let mut targets = vec![name.to_string()];
            if let Some(canonical) = self.routine_alias_target(name, in_nested_scope) {
                crate::runtime::cow_table_mut(&mut self.dispatch.synonym_grown_families)
                    .insert(Symbol::intern(&canonical));
                targets.push(canonical);
            }
            for reg_name in targets {
                if has_types {
                    let typed_fq = format!(
                        "{}::{}/{}:{}",
                        self.current_package(),
                        reg_name,
                        arity,
                        type_sig.join(",")
                    );
                    installed_multi_keys.extend(self.insert_multi_overload(&typed_fq, def.clone()));
                }
                let fq = format!("{}::{}/{}", self.current_package(), reg_name, arity);
                if !has_types || reg_name == "trait_mod:<is>" {
                    installed_multi_keys.extend(self.insert_multi_overload(&fq, def.clone()));
                } else {
                    let fq_sym = Symbol::intern(&fq);
                    let mut redeclared = self.dispatch.rewritten_unit_candidates.take();
                    match self.types.routines_mut().functions_mut().entry(fq_sym) {
                        std::collections::hash_map::Entry::Vacant(entry) => {
                            entry.insert(std::sync::Arc::new(def.clone()));
                            installed_multi_keys.push(fq_sym);
                            if let Some(keys) = redeclared.as_mut() {
                                keys.insert(fq_sym);
                            }
                        }
                        // The CHECK-rewritten tree's copy replaces the
                        // program's (`insert_multi_overload`).
                        std::collections::hash_map::Entry::Occupied(mut existing)
                            if existing.get().package == def.package
                                && redeclared.as_mut().is_some_and(|keys| keys.insert(fq_sym)) =>
                        {
                            existing.insert(std::sync::Arc::new(def.clone()));
                            installed_multi_keys.push(fq_sym);
                        }
                        std::collections::hash_map::Entry::Occupied(_) => {}
                    }
                    self.dispatch.rewritten_unit_candidates = redeclared;
                    // Same missed invalidation as `insert_multi_overload`: this
                    // arm also adds a key (#8300) — a single one, named here so
                    // the base-name index keeps the rest (#8314).
                    self.invalidate_fn_resolution_for_keys([Symbol::intern(&fq)]);
                }
            }
            if crate::qualified::is_global_package(self.current_package_sym()) {
                self.scope_main_family_if_contested(name, def.source_file.as_deref());
            }
        } else {
            let pkg = self.current_package().to_string();
            let fq = crate::qualified::qualified_text(&pkg, name)
                .as_str()
                .to_string();
            let fq_sym = Symbol::intern(&fq);
            // What a `BEGIN` did to the routine outlives another declaration of
            // the same name (#24456).
            if !restarting_unit
                && let Some(altered) = site_fingerprint
                    .and_then(|fp| self.dispatch.prepared_fn_defs.altered(fq_sym, fp))
                && altered.source_file == def.source_file
            {
                def.set_routine_cell(self.dispatch.fresh_clone_cell(altered.routine_cell()));
            }
            // The same declaration, registered at its scope's entry, is the
            // same routine: what was done to it since then stays on it. One
            // that stood for the declaration until now hands on its wraps.
            if let Some(twin) = self.types.routines().functions.get(&fq_sym)
                && (pass.entered || twin.routine_cell().is_ahead())
                && self.hoisted_twin_of(twin, &def, multi, restarting_unit).0
            {
                let cell = twin.routine_cell();
                let replaced = cell.is_ahead() && !pass.hoisted;
                def.set_routine_cell(match replaced {
                    true => self.dispatch.fresh_clone_cell(cell),
                    false => cell.clone(),
                });
            }
            if !is_our_scoped && crate::qualified::is_global_name(&pkg) {
                self.scope_main_routine_if_contested(name, def.source_file.as_deref());
            }
            let arc = std::sync::Arc::new(def);
            // Record this declaration's fingerprint so a later re-execution of the
            // same `RegisterSub` site is recognized as an idempotent no-op. Reuse
            // the compile-time `site_fingerprint` rather than recomputing it here:
            // the recomputation would `Debug`-format the body on every install,
            // which (for a `my sub` whose lexical scope is snapshot/restored each
            // enclosing call) is exactly the per-call cost this is meant to avoid.
            if let Some(fp) = site_fingerprint {
                self.dispatch
                    .registered_fn_fingerprints
                    .insert(fq_sym, (fp, arc.clone()));
                // A stub site is remembered permanently (not just as the last
                // fingerprint): the real definition it forward-declares will
                // overwrite `registered_fn_fingerprints`, and the stub's own
                // in-place re-execution must then be recognized as the same
                // declaration re-arriving, not a new conflicting stub (see
                // `registered_stub_decl_sites`).
                if arc.is_stub {
                    crate::runtime::cow_table_mut(&mut self.dispatch.registered_stub_decl_sites)
                        .insert((fq_sym, fp));
                }
                // Cache the derived definition so a later re-install of this exact
                // simple single sub reuses the `Arc` instead of re-deriving it (the
                // derive-once fast path above). Only cache the shapes that fast path
                // accepts, so a cache hit always lands on the streamlined install.
                if !is_our_scoped
                    && associativity.is_none()
                    && !custom_traits.iter().any(|(t, _)| !t.starts_with("__"))
                {
                    self.dispatch
                        .prepared_fn_defs
                        .keep(fq_sym, fp, arc.clone());
                }
            } else {
                self.dispatch.registered_fn_fingerprints.remove(&fq_sym);
            }
            self.types.routines_mut().functions_mut().insert(fq_sym, arc);
            // Invalidate name-keyed resolution caches — one key moved (#8314).
            self.invalidate_fn_resolution_for_keys([fq_sym]);
            self.note_main_unit_routine(&package, name);
        }
        // A proto can be exported before its multi candidates are declared.
        // Keep the candidate family in the module's EXPORT stash as each
        // candidate arrives, so a preload scope can retain it for a later
        // import. This is particularly important for bare-file modules such
        // as P5localtime, whose candidates are initially registered under
        // GLOBAL and would otherwise be removed with the preload aliases.
        if multi
            && !self.module.suppress_exports
            && self.current_package_is_global_name()
            && let Some(owner) = self.module.module_load_stack.last()
            && let Some(tags) = {
                let module_owned_exports_r = self.module.world.module_owned_exports.read();
                module_owned_exports_r
                    .get(owner)
                    .and_then(|exports| exports.get(name))
                    .cloned()
            }
        {
            let tags: Vec<String> = tags.into_iter().collect();
            self.register_exported_multi_candidates(
                &self.current_package(),
                name,
                &tags,
                &installed_multi_keys,
            );
        }
        // A prelude splice declared as a `multi` registers under arity-suffixed
        // keys (`GLOBAL::name/2`, and the chained `…__mN` slots
        // `insert_multi_overload` uses), never under the bare `GLOBAL::name`
        // the single-sub branch above records. Record the real keys here, so
        // `reinstate_module_functions` puts them back when a block scope
        // unwinds rather than dropping them as importer-scoped `GLOBAL::`
        // aliases. Dropping them is what left a module's `sub EXPORT` -- which
        // Raku re-runs on every later import, long after the module's own load
        // -- unable to see the candidates its compunit had spliced in
        // (`NativeLibs` introspecting `&trait_mod:<is>.candidates`).
        if multi
            && custom_traits
                .iter()
                .any(|(t, _)| t == crate::runtime::PRELUDE_SUB_TRAIT)
        {
            let prefix = format!("GLOBAL::{}/", name);
            let unit = self.declaring_unit_sym();
            let keys: Vec<Symbol> = self
                .types.routines()
                .functions
                .keys_materialized()
                .filter(|k| k.as_str().starts_with(&prefix))
                .copied()
                .collect();
            for key in keys {
                crate::runtime::cow_table_mut(&mut self.module.world.prelude_registered_functions.write_guard())
                    .insert(key);
                crate::runtime::cow_table_mut(&mut self.module.world.prelude_declaring_units.write_guard())
                    .entry(key)
                    .or_default()
                    .insert(unit);
            }
        }
        // If this is an our-scoped sub, also store it in the persistent our_scoped_functions
        // so it survives block scope restoration.
        if is_our_scoped {
            let fq = self.current_package_qualified(name).to_string();
            // Share the `Arc` already held in `functions` (read->write on the
            // same lock would deadlock, so clone the handle out first).
            let f = self.types.routines().functions.get(&Symbol::intern(&fq)).cloned();
            if let Some(f) = f {
                self.install_our_scoped(Symbol::intern(&fq), f);
            }
        }
        // If this is NOT our-scoped, mark it as my-scoped so it doesn't appear
        // in the package stash -- including at the root (GLOBAL) package: a
        // plain `sub foo {}` or `my sub foo {}` at file scope is just as
        // lexical as one inside a named package, and `package_stash_value`'s
        // GLOBAL handling relies on this marker the same way it does for any
        // other package.
        if !is_our_scoped {
            let fq = self.current_package_qualified(name).to_string();
            self.types.mark_my_scoped_routine(fq);
        }
        self.note_declared_callable_id(&self.current_package(), name, pass);
        if is_method_value_decl {
            // Build from the def just installed so the value carries the
            // plan's bytecode — a `my method foo {...}` used as a wrap
            // wrapper must still run when its def is body-less (ADR-0019
            // C6e-3). Falls back to the raw declaration shape on a lookup
            // miss (e.g. a multi keyed under `name/arity`).
            let installed = self
                .types.routines()
                .functions
                .get(&Symbol::intern(self.current_package_qualified(name)))
                .cloned();
            // The declarator has to be stamped on the env this value captures:
            // `&name` for a `my method` / `my submethod` is built right here,
            // not through `sub_value_from_function_def`, so nothing downstream
            // gets a second chance to say what type it is. Without it every
            // named method declaration answered `Sub`.
            let mut captured_env = self.env.clone();
            if let Some(callable_type) = declarator.callable_type() {
                captured_env.insert(
                    "__mutsu_callable_type".to_string(),
                    Value::str_from(callable_type),
                );
            }
            let mut sub_val = if multi {
                // A multi method has no plain `Pkg::name` registry entry: its
                // candidates live under arity/type-qualified keys.  Building a
                // method value through the single-routine fallback below would
                // therefore create an empty Sub with the plan's body-less AST,
                // so `&name` silently returned Nil.  Capture the complete
                // candidate family just as a resolved multi code value does.
                let candidates = self.resolve_all_multi_candidates(name);
                self.sub_value_from_multi_candidates(name, candidates)
            } else if let Some(def) = installed {
                Value::make_sub_for_routine(
                    def.package,
                    def.name,
                    def.params.clone(),
                    def.param_defs.clone(),
                    def.body.clone(),
                    def.is_rw,
                    captured_env,
                    def.compiled_fn().cloned(),
                )
            } else {
                Value::make_sub(
                    Symbol::intern(&self.current_package()),
                    Symbol::intern(name),
                    params.to_vec(),
                    param_defs.to_vec(),
                    body.to_vec(),
                    is_rw,
                    captured_env,
                )
            };
            if multi
                && let Some(callable_type) = declarator.callable_type()
                && let ValueView::Sub(data) = sub_val.view()
            {
                let mut new_data = (**data).clone();
                new_data.env.insert(
                    "__mutsu_callable_type".to_string(),
                    Value::str_from(callable_type),
                );
                sub_val = Value::sub_value(crate::gc::Gc::new(new_data));
            }
            self.env.insert(format!("&{}", name), sub_val);
            self.env
                .insert(MetaNs::MethodValue.owned_key_for_str(name), Value::TRUE);
        }
        // Apply custom trait_mod:<is> for each non-builtin trait; a role-body
        // sub's traits run at its first registration only (#18097).
        // What a handler reads as `$*SCOPE` / `$*MULTINESS` (#20471).
        // TODO: `only sub` should report `only`; the declaration plan does not
        // carry the written `only` (it lives in the parse spans only).
        let trait_dynamics = [
            ("*SCOPE", scope.written()),
            ("*MULTINESS", if multi { "multi" } else { "" }),
        ];
        let has_is_handler = self.has_trait_mod_handler("trait_mod:<is>");
        let has_trait_mod = has_is_handler
            || (custom_traits
                .iter()
                .any(|(t, _)| crate::ast::routine_trait::will_phase(t).is_some())
                && self.has_trait_mod_handler("trait_mod:<will>"))
            || custom_traits
                .iter()
                .any(|(t, _)| crate::ast::routine_trait::does_type(t).is_some());
        let role_trait_key = has_trait_mod
            .then(|| {
                let def = self
                    .types.routines()
                    .functions
                    .get(&Symbol::intern(self.current_package_qualified(name)))
                    .cloned()?;
                self.role_body_sub_trait_key(name, registration_identity(&def))
            })
            .flatten();
        // A nested routine's traits run once, at BEGIN time: the unit
        // prologue declares a copy of it there (`begin_prologue`'s trait
        // lift), and each later registration -- every entry to its block --
        // replays what they left (#22290).
        let nested_trait_key = (role_trait_key.is_none()
            && has_trait_mod
            && custom_traits.iter().any(|(t, _)| is_user_routine_trait(t)))
        .then(|| {
            let def = self
                .types.routines()
                .functions
                .get(&Symbol::intern(self.current_package_qualified(name)))
                .cloned()?;
            Some(self.nested_sub_trait_key(name, registration_identity(&def)))
        })
        .flatten();
        let at_begin = self.control.in_begin_time();
        let replayed = match &nested_trait_key {
            Some(key) if !at_begin => self.replay_nested_sub_traits(key, name),
            _ => role_trait_key
                .as_ref()
                .is_some_and(|key| self.replay_role_body_sub_traits(key, name)),
        };
        if !replayed {
            // `is hidden-from-USAGE` on a `MAIN` candidate keeps it dispatchable
            // but drops it from the generated usage message. Record its body
            // fingerprint (the same key `collect_main_candidates` dedupes on) so
            // usage generation can skip it; it is a known built-in trait, not an
            // unknown-`is` error. Read through the def's memoized fingerprint so
            // the recorded key matches the lookup side
            // (`generate_usage_from_candidates`) even for a body-less
            // plan-derived def (ADR-0019 C6e-3).
            if let Some(fp) = hidden_from_usage_fp {
                crate::runtime::cow_table_mut(&mut self.eval.main_hidden_from_usage).insert(fp);
            }
            // ADR-18012 S2a: a recording mainline lists the declaration's
            // `is native` as deferrable when it is the only user routine trait
            // and the pinned NativeCall candidate applied it.
            let deferrable_decl = site_fingerprint.filter(|_| {
                has_trait_mod
                    && crate::runtime::begin_replay::recording()
                    && custom_traits
                        .iter()
                        .filter(|(t, _)| is_user_routine_trait(t))
                        .map(|(t, _)| t.as_str())
                        .eq(["native"])
            });
            for (trait_name, trait_arg) in custom_traits.iter().filter(|(t, _)| {
                if t == crate::ast::routine_trait::BEGIN_EFFECT {
                    // The hoisted copy retains internal marks for reflection.
                    return !pass.hoisted;
                }
                !t.starts_with("__")
                    && t != "default"
                    && !t.starts_with("DEPRECATED")
                    && *t != "hidden-from-USAGE"
                    // `is cached` is a built-in routine trait. It changes
                    // compiled-routine reuse and must not be offered to a
                    // user `trait_mod:<is>` handler (or reported as unknown
                    // when the declaration is loaded from EVAL).
                    && *t != "cached"
                    // `is implementation-detail` is likewise a built-in
                    // routine trait, kept on the routine's cell
                    // (`DeclaredTraits::implementation_detail`).
                    && *t != "implementation-detail"
            }) {
                if trait_name == crate::ast::routine_trait::BEGIN_EFFECT {
                    if let Some(arg) = trait_arg {
                        self.eval_decl_trait_arg(arg)?;
                    }
                    continue;
                }
                // `will PHASE BLOCK` goes to `trait_mod:<will>`; any other
                // entry is an `is` trait.
                let will_phase = crate::ast::routine_trait::will_phase(trait_name);
                let does = crate::ast::routine_trait::does_type(trait_name).is_some();
                if will_phase.is_none() && !does && !has_is_handler {
                    // `test-assertion` is a builtin trait (mutsu's parser
                    // already recorded it on the def via `is_test_assertion`);
                    // it must not be reported as unknown just because no user
                    // `trait_mod:<is>` handler happens to be in scope.
                    // Neither must a trait of rakudo's setting that says
                    // nothing here (`is inlinable`, `is revision-gated`).
                    if !super::unknown_traits::is_user_routine_trait(trait_name) {
                        continue;
                    }
                    // In EVAL context, report the error. Outside EVAL
                    // (e.g. module loading), silently skip unknown traits
                    // because the handler may not be visible yet.
                    let in_eval = self.env.get("__mutsu_in_eval").is_some_and(|v| v.truthy());
                    if in_eval {
                        return Err(super::unknown_traits::unknown_trait_error("is", trait_name, "sub"));
                    }
                    continue;
                }
                // Build the `$r` Routine argument from the def just installed,
                // so it carries the plan's bytecode: a trait_mod that wraps
                // (`$r.wrap(...)`, the `is Cached` idiom) stores this value as
                // the wrappee, and a body-less plan-derived routine (ADR-0019
                // C6e-3) can only run through `compiled_routine`. A multi
                // candidate (keyed under `name/arity`) keeps the plain build.
                let installed_def = self
                    .types.routines()
                    .functions
                    .get(&Symbol::intern(self.current_package_qualified(name)))
                    .cloned();
                // Built the way `&name` builds it, so the handler sees the
                // routine's return type (`$r.returns`, `$r.signature.returns`:
                // upstream NativeCall's `return_hash_for`), its callable type
                // and its stable id.
                let sub_val = if let Some(def) = installed_def {
                    self.sub_value_from_function_def((*def).clone())
                } else if let Some(candidate) = self.declared_candidate_sub(name, param_defs) {
                    // A multi candidate: the one `.candidates` hands out, whose
                    // cell (and `Signature`) the trait's edits must reach.
                    candidate
                } else {
                    Value::make_sub(
                        Symbol::intern(&self.current_package()),
                        Symbol::intern(name),
                        params.to_vec(),
                        param_defs.to_vec(),
                        body.to_vec(),
                        is_rw,
                        self.env.clone(),
                    )
                };
                // Evaluate the trait argument expression if present
                let trait_arg_val = match trait_arg {
                    Some(arg) => Some(self.eval_decl_trait_arg(arg)?),
                    None => None,
                };
                if let Some(phase) = will_phase {
                    self.apply_routine_will_trait(sub_val, trait_arg_val, phase, &trait_dynamics)?;
                    continue;
                }
                if does {
                    let role = trait_arg_val.unwrap_or(Value::NIL);
                    self.apply_routine_does_trait(sub_val, role, &trait_dynamics)?;
                    continue;
                }
                // Try positional dispatch first: if the trait name is a known type/role,
                // pass the type object as a positional argument.
                let type_obj = self.resolve_type_object(trait_name);
                let candidate = multi.then(|| sub_val.clone());
                let mut args = vec![sub_val];
                // Set up writeback so `$r does Role` inside trait_mod propagates
                // the Mixin back to `&name` in the outer scope.
                self.types.trait_capture.key = Some(format!("&{}", name));
                let call_result = if let Some(type_val) = type_obj {
                    args.push(type_val);
                    if let Some(arg_val) = trait_arg_val {
                        // `is Foo(:a<b>)`: the parenthesized argument is ONE
                        // positional value after the type object (raku binds
                        // it to `Pair $p`), never a named argument. The decl
                        // chunk mints a colonpair as the named flavour (the
                        // `role R[:a(1)]` case needs that), so turn it back
                        // into the data flavour here -- the anonymous-sub
                        // path (`vm_register_ops.rs`) already passes data.
                        let arg_val = match arg_val.view() {
                            ValueView::Pair(k, v) => {
                                Value::value_pair(Value::str(k.clone()), v.clone())
                            }
                            _ => arg_val,
                        };
                        args.push(arg_val);
                    }
                    self.with_trait_dynamics(&trait_dynamics, |interp| {
                        interp.call_trait_mod("trait_mod:<is>", args)
                    })
                } else {
                    let named_val = if let Some(arg_val) = trait_arg_val {
                        Value::pair(trait_name.clone(), arg_val)
                    } else {
                        Value::pair(trait_name.clone(), Value::TRUE)
                    };
                    args.push(named_val);
                    self.with_trait_dynamics(&trait_dynamics, |interp| {
                        interp.call_trait_mod("trait_mod:<is>", args)
                    })
                };
                self.types.trait_capture.key = None;
                // Taken whatever the handler returns: a mixin left here would
                // become the `&name` of the next routine with a trait.
                let captured_mixin = self.types.trait_capture.value.take();
                if let Some(reg_fp) = deferrable_decl
                    && trait_name == "native"
                    && call_result.is_ok()
                    && self
                        .imported_trait_dispatcher("trait_mod:<is>")
                        .is_some_and(|d| {
                            crate::runtime::begin_replay::native_trait::dispatcher_is_pinned_nativecall(&d)
                        })
                {
                    crate::runtime::begin_replay::note_native_trait_applied(reg_fp);
                }
                // Check if the trait_mod returned a Mixin or if the
                // trait_mod modified the routine parameter via `$r does Role`.
                // The writeback mechanism captures the Mixin from DoesVar
                // inside the trait_mod and propagates it back to &name.
                let code_var_key = format!("&{}", name);
                match call_result {
                    // A multi candidate's roles live in its own cell, where
                    // dispatch finds them once the candidate has won. `&name`
                    // is the dispatcher: bound to one candidate, it would take
                    // the calls that belong to the others (#23839).
                    Ok(_) if candidate.is_some() => {
                        self.types.trait_capture.value.take();
                        if let Some(candidate) = &candidate {
                            self.bind_multi_candidate_call_me_body(candidate)?;
                        }
                    }
                    Ok(ref result) if matches!(result.view(), ValueView::Mixin(..)) => {
                        self.env.insert(code_var_key, result.clone());
                    }
                    Ok(_) => {
                        if let Some(mixin_val) = captured_mixin {
                            self.env.insert(code_var_key, mixin_val);
                        }
                    }
                    // No user candidate accepted this trait. `has_trait_mod`
                    // only proves SOME `trait_mod:<is>` multi exists somewhere
                    // (e.g. `Test.rakumod`'s own `:$test-assertion!`
                    // candidate) -- it says nothing about whether any of them
                    // actually claims THIS trait, so a `is_trait_mod_no_candidate`
                    // verdict here is exactly as "unknown" as the `!has_trait_mod`
                    // case just above and must be reported the same way (raku:
                    // `sub yulia is krassivaya { }` still dies "Can't use
                    // unknown trait" even with an unrelated `trait_mod:<is>`
                    // multi in scope). Previously this arm silently swallowed
                    // the verdict and kept the routine undecorated -- the sub
                    // declaration itself never failed, so the caller had no way
                    // to learn the trait was rejected
                    // (`roast/S14-traits/routines.t` under `MUTSU_REAL_TEST=1`:
                    // merely `use Test;` supplies a `:$test-assertion!`
                    // candidate, so every OTHER unknown routine trait silently
                    // no-op'd instead of raising `X::Comp::Trait::Unknown`).
                    // `test-assertion` keeps its exemption (mutsu's parser
                    // already recorded its builtin meaning) and the `in_eval`
                    // gate mirrors the sibling branch above -- outside EVAL
                    // (plain module loading) a handler may simply not be
                    // registered yet, so stay silent there as before.
                    Err(e) if Self::is_trait_mod_no_candidate(&e) => {
                        if super::unknown_traits::is_user_routine_trait(trait_name)
                            && self.env.get("__mutsu_in_eval").is_some_and(|v| v.truthy())
                        {
                            return Err(super::unknown_traits::unknown_trait_error("is", trait_name, "sub"));
                        }
                    }
                    // A real error raised from inside a handler that DID
                    // match (e.g. it `die`s) must propagate, not be silently
                    // swallowed.
                    Err(e) => return Err(e),
                }
            }
            if let Some(key) = role_trait_key
                && !custom_traits.is_empty()
            {
                self.record_role_body_sub_traits(key, name);
            }
            if let Some(key) = nested_trait_key
                && at_begin
            {
                self.record_nested_sub_traits(key, name);
            }
        }
        if imported_routine_alias {
            self.module.remove_imported_routine_alias(&package, name);
            // A custom `sub EXPORT` may have installed a callable value in
            // env in addition to the registry alias. Remove both spellings
            // so an explicit `&name` follows the local declaration too.
            self.env.remove(&format!("&{name}"));
            self.env.remove(&format!("&{package}::{name}"));
        }
        if !multi && crate::runtime::compile_time_begin::is_program_parse() {
            self.types.note_routine_ahead(
                self.current_package_sym(),
                Symbol::intern(name),
                false,
            );
        }
        Ok(SubRegisterOutcome::Installed {
            multi_keys: installed_multi_keys,
        })
    }

    /// Resolve a name to a type object (Package value) if the name refers to a known class or role.
    pub(crate) fn resolve_type_object(&self, name: &str) -> Option<Value> {
        let fq_name = self.current_package_qualified(name).to_string();
        if self.types.registry().classes.contains_key(name)
            || self.types.registry().classes.contains_key(fq_name.as_str())
            || self.types.registry().roles.contains_key(name)
            || self.types.registry().roles.contains_key(fq_name.as_str())
        {
            Some(Value::package(Symbol::intern(name)))
        } else if let Some(val) = self.env.get(name) {
            // Also check env for type objects (e.g. lexical roles/classes).
            // Exclude the `my TYPE $name` declaration placeholder: SetVarType
            // seeds env[name] with the TYPE object under the scalar's key, but
            // that does not make `name` a type — `my Str $json;` in scope must
            // not turn the `is json` attribute trait into a positional-type
            // dispatch (JSON::Marshal t/140-opt-in.t). A declared variable is
            // recognizable by its recorded type constraint.
            //
            // The Package must also BE a type of that name: a scalar holding a
            // type object (a parametric role's `Str :$xml-element` parameter
            // binds `Str` under the bare key `xml-element`) names no type, and
            // treating it as one made `is xml-element` dispatch positionally.
            // A lexical class/role's storage name is `Name\0<id>`; its
            // user-facing form compares equal to the bare name.
            let names_this_type = |p: &Symbol| {
                let resolved = p.resolve();
                let facing = crate::value::user_facing_type_name(&resolved);
                facing.as_ref() == name
            };
            if matches!(val.view(), ValueView::Package(p) if names_this_type(&p))
                && (self.var_type_constraint(name).is_none() || self.has_type_direct(name))
            {
                Some(val.clone())
            } else {
                None
            }
        } else {
            None
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(crate) fn register_token_decl(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        body: &[Stmt],
        multi: bool,
        source_line: Option<i64>,
    ) -> Result<(), RuntimeError> {
        let package = self.current_package();
        let resolved = self.resolve_deferred_decl_name(name)?;
        let name = resolved.as_deref().unwrap_or(name);
        let def = self.token_function_def(&package, name, params, param_defs, body, source_line);
        self.note_rule_declaring_routine(&package, name);
        self.insert_token_def_in(&package, name, def, multi);
        Ok(())
    }

    /// [`Self::register_token_decl`] into an explicit `package`: the
    /// `Metamodel` path, where `$type.^add_method('x', $regex)` installs a
    /// regex value as the type's grammar rule `x`.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn register_token_decl_in(
        &mut self,
        package: &str,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        body: &[Stmt],
        multi: bool,
        source_line: Option<i64>,
    ) -> Result<(), RuntimeError> {
        let resolved = self.resolve_deferred_decl_name(name)?;
        let name = resolved.as_deref().unwrap_or(name);
        let def = self.token_function_def(package, name, params, param_defs, body, source_line);
        self.insert_token_def_in(package, name, def, multi);
        Ok(())
    }

    /// Record `our token name` of the current package as a member `&name` of
    /// the package's stash.
    // Cost: O(1) expected.
    pub(crate) fn note_our_token(&mut self, name: &str) {
        let key = crate::qualified::qualified(self.current_package_sym(), Symbol::intern(name));
        std::sync::Arc::make_mut(&mut self.types.routines_mut().our_tokens).insert(key);
    }

    /// [`Self::register_token_decl`], extracting its arguments from a raw
    /// `Stmt::TokenDecl`/`RuleDecl` directly instead of an already-compiled
    /// plan. Used by `run_composed_role_deferred_body`/
    /// `run_role_body_for_composition` for a role's `TokenRule` deferred op:
    /// unlike every other op kind, a `TokenRule` has no compiled `chunk`
    /// (the composing package is unknown until composition — see
    /// `DeferredBodyOp::chunk`'s doc comment), so recompiling `raw` through
    /// `run_block_raw` would lose `source_line` (a *fresh* `Compiler::new()`
    /// has no line history of its own). Calling straight through, under
    /// `current_package` already set to the composing class, is equivalent
    /// to what that recompile does at runtime and keeps the line.
    pub(crate) fn register_token_decl_from_stmt(
        &mut self,
        stmt: &Stmt,
        source_line: Option<i64>,
        qq_thunk_chunks: &[(Symbol, crate::opcode::CompiledDeclExpr)],
    ) -> Result<(), RuntimeError> {
        let (name, params, param_defs, body, multi, lexical, traits) = match stmt {
            Stmt::TokenDecl {
                name,
                params,
                param_defs,
                body,
                multi,
                is_my,
                is_our,
                custom_traits,
                ..
            }
            | Stmt::RuleDecl {
                name,
                params,
                param_defs,
                body,
                multi,
                is_my,
                is_our,
                custom_traits,
                ..
            } => {
                let lexical = *is_my || *is_our;
                (name, params, param_defs, body, *multi, lexical, custom_traits)
            }
            _ => unreachable!("register_token_decl_from_stmt expects TokenDecl/RuleDecl"),
        };
        let captured_body = self.token_body_with_qq_thunks(body, qq_thunk_chunks)?;
        // A role body's `my token` is the body's lexical, not a method, and
        // so is its `our token`.
        let register = if lexical {
            Self::register_lexical_token_decl
        } else {
            Self::register_token_decl
        };
        register(
            self,
            name.as_str(),
            params,
            param_defs,
            captured_body.as_deref().unwrap_or(body),
            multi,
            source_line,
        )?;
        self.apply_regex_is_traits(super::regex_traits::TraitedRegex {
            name: name.as_str(),
            body,
            source_line,
            traits,
        })
    }

    #[allow(clippy::too_many_arguments)]
    pub(crate) fn register_proto_decl(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        return_type: Option<&String>,
        body: &[Stmt],
        is_our: bool,
        compiled: Option<&std::sync::Arc<crate::compiled_lazy::LazyFn>>,
        is_lexical_hoist: bool,
        site: crate::ast::parsed::RoutineSite,
    ) -> Result<(), RuntimeError> {
        if name.starts_with("infix:<") {
            // The dispatcher itself may answer for any operands.
            self.note_infix_decl(name, false, &[]);
        }
        let key = self.current_package_qualified(name).to_string();
        // `our proto sub f(|) {*}` makes the whole multi a package symbol. Its
        // candidates are declared bare (`multi sub f(...)`) and each of those
        // marks `Pkg::f` my-scoped, which would hide the routine from the
        // package stash however the proto was declared — so record the
        // our-visibility up front and let it win. This applies at the root
        // (GLOBAL) package too, same as `mark_my_scoped_routine` above.
        if is_our {
            self.types.mark_our_scoped_routine(key.clone());
        } else {
            // ... and the negative half, for the same reason: a BARE proto keeps
            // the whole multi lexical however its candidates are declared, so
            // `module M { proto sub f($) {*}; our multi sub f(Int) {…} }` leaves
            // no `&f` in `M`'s stash and rakudo answers "Could not find symbol
            // '&f' in 'M'" for `M::f(1)`. Without this the key was marked by
            // neither side -- a plain `sub` marks itself my-scoped, but a
            // candidate that says `our` does not, and the proto said nothing --
            // so the qualified call resolved.
            self.types.mark_my_scoped_routine(key.clone());
        }
        // A `proto` declared inside an inner lexical scope SHADOWS an outer
        // routine of the same name instead of redeclaring it: raku gives the
        // inner proto a fresh candidate set, and the outer routine comes back
        // when the scope exits. mutsu's registry is keyed by the fully-qualified
        // `Package::name`, so both protos collide on one key; the block-scope
        // routine-registry snapshot/restore (`snapshot_routine_registry`) is what
        // makes the shadow come back, exactly as it does for a plain `my sub`.
        // Without this exemption a perfectly valid inner `proto` was rejected
        // outright with "Redeclaration of routine". Mirrors the identical
        // exemption in `register_sub_decl_with_metadata`; EVAL is excluded there
        // for the same reason (an EVAL'd declaration has its own restore path and
        // its own outer-name bookkeeping).
        //
        // `our` is the exception: it installs the routine in the *package*, not
        // in the lexical scope, so a second `our proto` for the same name is a
        // genuine redeclaration however deeply nested its block is. raku refuses
        // it at compile time ("already defined in package GLOBAL"); the
        // shadow exemption must not cover it.
        let allow_lexical_shadow = !is_our
            // The unit's own top level may not shadow what its caller
            // declared; a block nested in it shadows as it does outside an
            // EVAL (#15869).
            && (is_lexical_hoist
                || self.block_scope_depth > 0 && !self.eval_blocks_lexical_shadow());
        // The CHECK-time inline-package prepass may have installed THIS proto
        // already, so the package's `our multi` candidates could pass their
        // `our`-scope check (`preregister_inline_package_subs`). Its marker
        // says the entry in `proto_subs` is that pre-registration and not a
        // redeclaration -- the proto protocol twin of
        // `__mutsu_inline_package_sub_preregistered`. Consumed here, so a
        // genuine second `our proto` for the same name in the same body is
        // still refused.
        let prepass_marker =
            MetaNs::InlinePackageProto.owned_key_pair_for_strs(&self.current_package(), name);
        let is_prepass_reregistration = self.env.get(&prepass_marker).is_some();
        if is_prepass_reregistration {
            self.env.remove(&prepass_marker);
        }
        // The same declaration runs again when the body of its class does: once
        // for the class's shell and once for each entry of the block around it.
        let is_same_declaration = site.0 != 0
            && self.types.routines().proto_sub_sites.get(&key) == Some(&site.0);
        if name == "MAIN" && self.collect_main_candidates().is_empty() {
            // Left behind by a module whose `MAIN` was not imported.
            self.types
                .drop_foreign_global_main_proto(self.io.program_path_sym);
        }
        if !allow_lexical_shadow && !is_prepass_reregistration && !is_same_declaration {
            if self
                .types.routines()
                .functions
                .contains_key(&Symbol::intern(&key))
            {
                return Err(RuntimeError::redeclaration_routine(name));
            }
            if self.types.routines().proto_subs_contains(&key) {
                return Err(RuntimeError::redeclaration_routine(name));
            }
        }
        let prefix = format!("{key}/");
        // A CHECK-time inline-package prepass may have installed the package's
        // multi candidates before the proto's source-order registration. Keep
        // those candidates when the proto clears stale entries; the ordinary
        // RegisterDecl opcodes will recognize their pre-registration markers
        // and skip the duplicate install later.
        // The prepass writes the empty-site marker beside each per-site one,
        // so this is a lookup through the whole chain, not a scan of the
        // running tier's keys (which would miss a marker below a block tier).
        let has_inline_markers = self
            .env
            .get(&MetaNs::InlinePackageSub.owned_key_from_parts(&[
                &self.current_package(),
                name,
                "",
            ]))
            .is_some();
        // Nor does it reach the candidates another compunit keeps to itself.
        let this_unit = self.declaring_unit_sym();
        let foreign: Vec<Symbol> = {
            let functions = &self.types.routines().functions;
            functions
                .family_keys(&key)
                .into_iter()
                .filter(|candidate| {
                    functions.get(candidate).is_some_and(|def| {
                        !self.family_visible_to_unit(def.name, def, this_unit)
                    })
                })
                .collect()
        };
        let mut removed: Vec<Symbol> = Vec::new();
        self.types.routines_mut()
            .functions_mut()
            .retain(|existing, _def| {
                let resolved = existing.resolve();
                let keep = resolved != key
                    && (!resolved.starts_with(&prefix)
                        || has_inline_markers
                        || foreign.contains(existing));
                if !keep {
                    removed.push(*existing);
                }
                keep
            });
        // Invalidate name-keyed resolution caches; the base-name key index
        // drops only the candidates removed (#12026).
        self.invalidate_fn_resolution_changing_keys(removed);
        {
            let mut routines = self.types.routines_mut();
            routines.proto_sub_sites.insert(key.clone(), site.0);
            routines.proto_subs_insert(key);
        }
        let fq = self.current_package_qualified(name).to_string();
        // `proto bar {*}` declares an empty signature; record it so dispatch
        // can reject calls with arguments ("will never work with signature of
        // the proto ()"), like rakudo. A body that reads @_/%_ implies a
        // slurpy auto-signature and is NOT empty.
        let proto_empty_sig = params.is_empty() && param_defs.is_empty() && {
            let (use_pos, use_named) = crate::method_signature_shared::auto_signature_uses(body);
            !use_pos && !use_named
        };
        if proto_empty_sig {
            self.dispatch
                .empty_sig_proto_names
                .insert(Symbol::intern(name));
        }
        self.types.routines_mut().proto_functions_mut().insert(
            Symbol::intern(&fq),
            std::sync::Arc::new(FunctionDef {
                is_cached: false,
                package: Symbol::intern(&self.current_package()),
                name: Symbol::intern(name),
                params: params.to_vec().into(),
                param_defs: param_defs.to_vec().into(),
                body: body.to_vec(),
                is_test_assertion: false,
                is_hidden_from_backtrace: false,
                is_rw: false,
                is_raw: false,
                declarator: crate::ast::RoutineDeclarator::Sub,
                empty_sig: proto_empty_sig,
                is_stub: crate::runtime::registration::is_stub_routine_body(body),
                return_type: return_type.cloned(),
                is_default: false,
                deprecated_message: None,
                op_prec: None,
                source_file: self.current_source_file(),
                source_line: None,
                decl_order: crate::runtime::resolution::next_decl_order(),
                // A proto a routine declares is cloned with each entry of the
                // routine, and its family's run-time `.wrap` chain stays on
                // the entry's clone (`adopt_scope_proto_cell`, #20889). The
                // parse stamps a depth on candidates only, so 1 marks it.
                scope_depth: u32::from(self.enclosing_routine_exists()),
                is_multi_rule: false,
                parse_order: None,
                compiled: compiled.map_or_else(Default::default, |lazy| {
                    crate::ast::host_slot::HostSlot::new(std::sync::Arc::new(
                        crate::compiled_lazy::RoutineBody::plain(lazy.clone()),
                    ))
                }),
                dispatchee_host: Default::default(),
                body_fp_cache: std::sync::OnceLock::new(),
                captured_readonly_host: Default::default(),
                body_facts_cache: std::sync::OnceLock::new(),
                composed_role: None,
                routine_host: Default::default(),
            }),
        );
        if crate::qualified::is_global_package(self.current_package_sym()) {
            let source_file = self.current_source_file();
            self.scope_main_family_if_contested(name, source_file.as_deref());
        }
        Ok(())
    }

    /// Register a proto sub under GLOBAL:: (used for `is export` trait).
    pub(crate) fn register_proto_decl_as_global(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        return_type: Option<&String>,
        body: &[Stmt],
        compiled: Option<&std::sync::Arc<crate::compiled_lazy::LazyFn>>,
    ) -> Result<(), RuntimeError> {
        if name.starts_with("infix:<") {
            // The dispatcher itself may answer for any operands.
            self.note_infix_decl(name, false, &[]);
        }
        let key = format!("GLOBAL::{}", name);
        if self
            .types.routines()
            .functions
            .contains_key(&Symbol::intern(&key))
        {
            // An exported proto in a namespaced unit may be loaded lazily
            // after its caller imported a same-named wrapper.  That wrapper
            // occupies GLOBAL::name as an import alias, but it is not a
            // declaration in GLOBAL and must not block the unit's own export
            // proto.  Keep the existing callable in place: the importing
            // lexical binding still points at it, while the new proto/multi
            // family is recorded for qualified consumers.
            if crate::qualified::is_global_package(self.current_package_sym()) {
                return Err(RuntimeError::redeclaration_routine(name));
            }
        }
        if self.types.routines().proto_subs_contains(&key) {
            // A proto with this name is already visible in GLOBAL. This happens
            // when `is export` on a GLOBAL proto hits both local/global paths,
            // or when an outer (mainline) `proto sub` of the same name already
            // exists before a module declares its own exported proto. In both
            // cases the existing proto subsumes the exported one; the actual
            // candidates are merged later at `import` time. Re-registering would
            // be a spurious redeclaration error, so skip it.
            return Ok(());
        }
        self.types.routines_mut().proto_subs_insert(key.clone());
        let proto_empty_sig = params.is_empty() && param_defs.is_empty() && {
            let (use_pos, use_named) = crate::method_signature_shared::auto_signature_uses(body);
            !use_pos && !use_named
        };
        if proto_empty_sig {
            self.dispatch
                .empty_sig_proto_names
                .insert(Symbol::intern(name));
        }
        self.types.routines_mut().proto_functions_mut().insert(
            Symbol::intern(&key),
            std::sync::Arc::new(FunctionDef {
                is_cached: false,
                package: crate::sym!("GLOBAL"),
                name: Symbol::intern(name),
                params: params.to_vec().into(),
                param_defs: param_defs.to_vec().into(),
                body: body.to_vec(),
                is_test_assertion: false,
                is_hidden_from_backtrace: false,
                is_rw: false,
                is_raw: false,
                declarator: crate::ast::RoutineDeclarator::Sub,
                empty_sig: proto_empty_sig,
                is_stub: crate::runtime::registration::is_stub_routine_body(body),
                return_type: return_type.cloned(),
                is_default: false,
                deprecated_message: None,
                op_prec: None,
                source_file: self.current_source_file(),
                source_line: None,
                decl_order: crate::runtime::resolution::next_decl_order(),
                scope_depth: 0,
                is_multi_rule: false,
                parse_order: None,
                compiled: compiled.map_or_else(Default::default, |lazy| {
                    crate::ast::host_slot::HostSlot::new(std::sync::Arc::new(
                        crate::compiled_lazy::RoutineBody::plain(lazy.clone()),
                    ))
                }),
                dispatchee_host: Default::default(),
                body_fp_cache: std::sync::OnceLock::new(),
                captured_readonly_host: Default::default(),
                body_facts_cache: std::sync::OnceLock::new(),
                composed_role: None,
                routine_host: Default::default(),
            }),
        );
        Ok(())
    }

    pub(crate) fn register_proto_token_decl(
        &mut self,
        name: &str,
        param_defs: &[crate::ast::ParamDef],
    ) {
        let key = self.current_package_qualified(name).to_string();
        let mut published_params = None;
        if param_defs.iter().any(|pd| !pd.named && !pd.slurpy) {
            crate::runtime::regex::regex_dynparams::note_token_def_params(param_defs);
            let params = std::sync::Arc::new(param_defs.to_vec());
            published_params = Some(params.clone());
            self.types.routines_mut()
                .proto_token_params
                .insert(key.clone(), params);
        }
        std::sync::Arc::make_mut(&mut self.types.routines_mut().proto_tokens).insert(key.clone());
        self.publish_world_proto_token(&key, published_params);
    }

    /// The registry key -- the type identity -- of an enum declared as `name`
    /// in the current package: the package-qualified name, like a nested
    /// class's. Two packages declaring the same short enum name therefore get
    /// two distinct types (#9654); the declared `name` stays the display name
    /// (`crate::value::note_enum_display_name`).
    // Cost: O(len(package) + len(name)) for the qualified-name build.
    pub(crate) fn enum_registry_key(&self, name: &str) -> String {
        if self.current_package_is_global() {
            name.to_string()
        } else {
            crate::qualified::qualified(self.current_package_sym(), Symbol::intern(name))
                .as_str()
                .to_string()
        }
    }

    pub(crate) fn register_enum_decl(
        &mut self,
        name: &str,
        variants: &[(String, Option<Expr>)],
        // `Some(tags)` for `is export`/`is export(:tag)`, `None` when the enum
        // is not exported -- folds the old separate `is_export: bool` into
        // this one slot so adding `is_my` below did not need a
        // `#[allow(clippy::too_many_arguments)]` (`export_tags` was already
        // meaningless whenever `is_export` was false).
        export_tags: Option<&[String]>,
        base_type: Option<&str>,
        roles: &[String],
        site: EnumSite,
    ) -> Result<Value, RuntimeError> {
        let (is_my, is_shell) = (
            matches!(site, EnumSite::My(..) | EnumSite::Early(_)),
            matches!(site, EnumSite::Shell(_)),
        );
        let my_site = match site {
            EnumSite::My(id, _) | EnumSite::Early(id) => Some(id),
            EnumSite::Package(..) | EnumSite::Shell(_) => None,
        };
        // An earlier same-named `package`/`module` (a sibling block's `my
        // module Foo`) is no longer what the name means: the enum's own
        // metaobject replaces the one cached for it.
        // Probed through the shared registry first: a write copies it on a
        // thread clone (`tests/my_enum_thread_registry_cow.rs`).
        if self.types.registry().package_kinds.contains_key(name) {
            self.types.registry_mut().package_kinds.remove(name);
        }
        // What the enum's own traits mixed into it stays: they ran once.
        let (EnumSite::My(id, _)
        | EnumSite::Package(id, _)
        | EnumSite::Shell(id)
        | EnumSite::Early(id)) = site;
        let traits_ran = {
            let registry = self.types.registry();
            registry.nested_shell_traits_applied.contains(&id)
        };
        if !traits_ran && self.types.registry().class_how_values.contains_key(name) {
            self.types.registry_mut().class_how_values.remove(name);
        }
        // Handle dynamic enum body: `enum Stuff (@variable)`
        let expanded;
        let computed;
        let known = match site {
            EnumSite::Package(id, _) | EnumSite::My(id, _) if id != 0 => {
                self.types.enum_shell_values.get(&id)
            }
            _ => None,
        };
        let variants: &[(String, Option<Expr>)] =
            if let Some(known) = known {
                computed = known
                    .variants
                    .iter()
                    .map(|(key, val)| {
                        let host = crate::ast::HostValue::new(val.to_value());
                        (key.clone(), Some(Expr::Host(host)))
                    })
                    .collect::<Vec<_>>();
                &computed[..]
            } else if variants.len() == 1 && variants[0].0 == "__DYNAMIC__" && variants[0].1.is_some() {
                let expr = variants[0].1.as_ref().unwrap();
                let v = self.eval_block_value(&[Stmt::Expr(expr.clone())])?;
                // A lazy list (`(^3).map({ ... })`, a gather) yields its
                // elements only once iterated: reify it, as rakudo's enum
                // does with its list (#22053).
                let v = if matches!(v.view(), ValueView::Seq(_) | ValueView::LazyList(_)) {
                    self.call_method_with_values(v, "eager", vec![])?
                } else {
                    v
                };
                let raw_items: Vec<Value> = match v.view() {
                    ValueView::Array(items, _) => items.as_ref().clone().into_items(),
                    ValueView::Seq(items) => items.to_vec(),
                    ValueView::Slip(items) => items.to_vec(),
                    ValueView::Hash(map) => map
                        .iter()
                        .map(|(k, v)| Value::pair(k.clone(), v.clone()))
                        .collect(),
                    // A Range body (`enum E ('S'..'U')`, `enum E (R)` for a
                    // range constant) is iterated, one value per element; a
                    // range inside a list stays one stringified key, as in
                    // rakudo (#22136).
                    _ if v.is_range() => crate::value::to_list::value_to_list(&v),
                    // A variable that has no value yet: no list at all.
                    ValueView::Package(_) | ValueView::Nil => Vec::new(),
                    _ => vec![v.clone()],
                };
                // Flatten any Slips in the list
                let items: Vec<Value> = raw_items
                    .into_iter()
                    .flat_map(|item| {
                        if let ValueView::Slip(inner) = item.view() {
                            inner.to_vec()
                        } else {
                            vec![item]
                        }
                    })
                    .collect();
                expanded = items
                    .iter()
                    .map(|item| match item.view() {
                        ValueView::Pair(k, v) => (k.clone(), Some(Expr::Host(crate::ast::HostValue::new(v.clone())))),
                        ValueView::ValuePair(k, v) => {
                            (k.to_str_context(), Some(Expr::Host(crate::ast::HostValue::new(v.clone()))))
                        }
                        _ => (item.to_str_context(), None::<Expr>),
                    })
                    .collect::<Vec<_>>();
                if expanded.is_empty() {
                    super::enum_without_values::worry(name, expr, self.env.get("?FILE"));
                }
                &expanded[..]
            } else {
                variants
            };
        let mut enum_variants = Vec::new();
        let mut numbering = crate::runtime::enum_auto_value::EnumAutoValues::default();
        for (key, value_expr) in variants {
            let val = if let Some(expr) = value_expr {
                let v = self.eval_block_value(&[Stmt::Expr(expr.clone())])?;
                // A value written `(1, 2)` / `[...]` in the pair is the
                // list itself (`Map.new((:a((1, 2))))`), not an
                // itemized copy.
                let listed = match v.view() {
                    ValueView::Array(items, kind) if kind.is_itemized() => {
                        Value::array_with_kind(items.clone(), kind.decontainerize())
                    }
                    ValueView::Scalar(inner) => (*inner).clone(),
                    _ => v,
                };
                numbering.given(listed)
            } else {
                match numbering.auto() {
                    Ok(val) => val,
                    Err(last) => {
                        let next = self.call_method_with_values(last, "succ", vec![])?;
                        numbering.given(next)
                    }
                }
            };
            if base_type.is_none() {
                numbering.check_type(name, key)?;
            }
            enum_variants.push((key.clone(), val));
        }
        let has_type_object = enum_variants
            .iter()
            .any(|(_, val)| matches!(val, EnumValue::Generic(v) if v.is_nil() || matches!(v.view(), ValueView::Package(_))));
        if has_type_object && !matches!(site, EnumSite::Shell(_)) {
            return Err(RuntimeError::new(
                "Using a type object as a value for an enum not yet implemented. Sorry.",
            ));
        }
        if let EnumSite::Shell(id) | EnumSite::Early(id) = site {
            // The declaration reports the type object when it is reached.
            if has_type_object {
                return Ok(Value::NIL);
            }
            // The map a nameless one is, is computed where it stands as well.
            if id != 0 && !(name.is_empty() && matches!(site, EnumSite::Early(_))) {
                let shell = EnumShell {
                    package: self.current_package(),
                    variants: enum_variants.clone(),
                };
                std::sync::Arc::make_mut(&mut self.types.enum_shell_values).insert(id, shell);
            }
        }
        // Validate base type constraint if specified
        if let Some(bt) = base_type {
            for (key, val) in &enum_variants {
                let type_ok = match (bt, val) {
                    ("Int", EnumValue::Int(_)) => true,
                    ("Str", EnumValue::Str(_)) => true,
                    ("Array", EnumValue::Generic(v)) => {
                        matches!(v.as_ref().view(), ValueView::Array(..))
                    }
                    ("Cool", _) => true, // Cool covers both Int and Str
                    ("Bool", EnumValue::Generic(v)) => matches!(v.view(), ValueView::Bool(_)),
                    _ => false,
                };
                if !type_ok {
                    return Err(RuntimeError::new(format!(
                        "Type check failed in assignment to enum value '{}'; expected {} but got {}",
                        key,
                        bt,
                        match val {
                            EnumValue::Int(_) => "Int",
                            EnumValue::Str(_) => "Str",
                            EnumValue::Generic(_) => "other",
                        }
                    )));
                }
            }
        }

        let is_anonymous = name.is_empty();
        let enum_type_key = if is_anonymous {
            "__ANON_ENUM__".to_string()
        } else {
            self.types.enum_storage_key(
                self.enum_registry_key(name),
                is_my,
                my_site.unwrap_or(0),
            )
        };
        let enum_type_name = enum_type_key.as_str();
        if enum_type_name != name && !is_anonymous {
            crate::value::note_enum_display_name(enum_type_name, name);
        }
        // A declaration that runs again (a `my enum` in a routine or supply
        // body, once per run) usually re-registers the same variants. Leave
        // the shared registry alone then: the write copied the whole registry
        // on a thread clone that still shared it, and the clone kept the copy
        // (#12981).
        if self.types.registry().enum_types.get(enum_type_name) != Some(&enum_variants) {
            let mut registry = self.types.registry_mut();
            // The role the enum composed as before had the old members.
            let role_key = format!("{enum_type_name}{}", crate::value::ENUM_ROLE_SITE);
            if registry.roles.contains_key(&role_key) {
                registry.roles.remove(&role_key);
            }
            // What is derived from the type keys (`type_keys_stamp`) has the
            // members too, so other members make it another key.
            if registry.enum_types.contains_key(enum_type_name) {
                registry.enum_types.remove(enum_type_name);
            }
            registry
                .enum_types
                .insert(enum_type_name.to_string(), enum_variants.clone());
        }
        if !is_anonymous {
            self.types.note_enum_site(enum_type_name, is_my, my_site.unwrap_or(0));
        }
        // A `my enum` dies with its enclosing block: `block_declared_vars`
        // (see the caller) tears down its ENV bindings at block exit, but the
        // `enum_types` registry entry above is never removed. Mark it
        // `my`-scoped so an indirect `::('Name')` lookup -- which otherwise
        // reads the registry directly to survive a returned call frame that
        // declared a non-`my` type (#8683) -- does not resurrect it once its
        // block has exited.
        if is_my && !is_anonymous {
            self.types.mark_my_scoped_package_item(enum_type_name.to_string());
        }
        // `enum Flags does Weird (...)`: record the composition the same way a
        // class's `does` does, so type checks (`A ~~ Weird`), method dispatch on
        // the enum's values and type object, and the smartmatch `ACCEPTS`
        // protocol all see the role.
        self.compose_roles_onto_enum(enum_type_name, roles)?;
        if !is_anonymous {
            self.publish_same_named_outer_package(enum_type_name);
            let type_object = Value::package(Symbol::intern(enum_type_name));
            self.env.insert(name.to_string(), type_object.clone());
            // Also register with fully-qualified package name
            if enum_type_name != name {
                if !self.qualified_identity_binding_is_redundant(enum_type_name, enum_type_name) {
                    self.env.insert(enum_type_name.to_string(), type_object);
                }
                // An enum declared in a class or role body is a nested type:
                // the body's exit drops the short-name binding
                // (`restore_nested_type_short_names`), so the owner's methods
                // reach it through the owner-package probe of
                // `resolve_suppressed_type`, exactly like a nested class.
                let owner = self.current_package();
                if !crate::qualified::is_qualified(Symbol::intern(name))
                    && (self.types.has_class(&owner) || self.types.is_role(&owner))
                {
                    self.types.register_class_scoped_short_name(name);
                }
            }
        }
        for (index, (key, val)) in enum_variants.iter().enumerate() {
            let enum_val = Value::enum_parts(
                Symbol::intern(enum_type_name),
                Symbol::intern(key),
                val.clone(),
                index,
            );
            if !is_anonymous {
                self.bind_enum_short_symbol(name, key, enum_val.clone(), export_tags.is_some());
                // Also register with fully-qualified package name
                if !self.current_package_is_global_name() {
                    self.bind_package_symbol(
                        format!("{}::{}::{}", self.current_package(), name, key),
                        enum_val.clone(),
                    );
                }
            }
            // Also register bare variant with package prefix for import lookup.
            // A `my enum` installs nothing in the package: its keys are
            // lexical, and a package-qualified spelling (`Pkg::Body`) still
            // names the package's own symbol (HTTP::Request::Supply's
            // `my enum <… Body …>` beside its `class Body`).
            if is_shell {
                // The key goes into the package, where a type of its name
                // stays what the name means.
                if !self.has_type(key) {
                    if !self.current_package_is_global_name() {
                        self.bind_package_symbol(
                            self.current_package_qualified(key).to_string(),
                            enum_val.clone(),
                        );
                    }
                    self.record_package_enum_key(key, enum_val);
                }
                continue;
            }
            if !is_my && !self.current_package_is_global_name() {
                self.bind_package_symbol(
                    self.current_package_qualified(key).to_string(),
                    enum_val.clone(),
                );
            }
            // Track for poisoned alias detection before inserting
            if !is_anonymous {
                let scope = match site {
                    EnumSite::My(_, scope) | EnumSite::Package(_, scope) => scope,
                    EnumSite::Early(_) | EnumSite::Shell(_) => 0,
                };
                self.register_enum_bare_name(key, enum_type_name, scope);
                if enum_variants[..index].iter().any(|(earlier, _)| earlier == key) {
                    crate::runtime::cow_table_mut(&mut self.types.poisoned_enum_aliases)
                        .insert(key.clone(), name.to_string());
                }
            }
            // The bare spelling goes into the enum-key namespace, NOT under the
            // plain env key: `$s` is stored sigil-stripped as `"s"`, so a plain
            // insert here would make an enum key and a same-named scalar one
            // symbol (#7914). See `runtime::enum_bare_names`.
            if !is_my && !self.at_module_toplevel() && !self.has_type(key) {
                self.record_package_enum_key(key, enum_val.clone());
            }
            // The compiler knows the written keys of a class body's `my enum`
            // in the methods, but not computed ones, nor those that a string
            // evaluated in the body names.
            if is_my && !self.at_module_toplevel() {
                self.record_type_body_enum_key(key, enum_val.clone());
            }
            if is_my
                && !self.at_module_toplevel()
                && self.routine_stack().is_empty()
                && self.lexicals.block_declared_vars.last().is_none()
            {
                self.record_unit_enum_key(key, enum_val.clone());
            }
            self.insert_enum_bare_value(key, enum_val);
        }
        // Register exports if `is export`
        if let Some(export_tags) = export_tags
            && !is_anonymous
        {
            let pkg = self.current_package();
            for (key, _) in &enum_variants {
                self.register_exported_var(pkg.clone(), key.clone(), export_tags.to_vec());
            }
            // The type name travels too: a package-scoped enum is registered
            // under its qualified identity, so an importer only sees the
            // short name through the export (#9654), like a class or role.
            // A qualified declaration (`enum LogP6::Level is export`) exports
            // its type too, whose last name part (`Level`) the importer can
            // then use, as for a qualified class.
            if enum_type_name != name || crate::qualified::is_qualified(Symbol::intern(name)) {
                self.register_exported_var(pkg, name.to_string(), export_tags.to_vec());
            }
        }

        // The value of an `enum <a b c>` / `enum Foo <a b c>` expression is a Map in
        // raku (`.^name`/`.WHAT` is `Map`, `.raku` is `Map.new((...))`), not a plain
        // Hash — for BOTH the anonymous and named forms. Embed the `Map` declared-type
        // via `to_map` so introspection and rendering match — the same tag the
        // `%`-constant / `.Map` paths use. The named form also installs the type and
        // its values above; this return value is only consumed when the declaration is
        // used in expression position (`my $e = enum Foo <a b c>`) — a bare statement
        // pushes it as a harmless sink (see `exec_register_enum_op`).
        let mut map = ValueMap::default();
        for (key, val) in &enum_variants {
            map.insert(key.clone(), val.to_value());
        }
        crate::builtins::map_hash_coerce::to_map(Value::hash(map))
    }
}

/// What the ahead-of-the-program registration of an enum left for the one in
/// place.
#[derive(Clone)]
pub(crate) struct EnumShell {
    /// The package the enum is in. The code that declares it may run with
    /// another one current: a method body does.
    pub(crate) package: String,
    pub(crate) variants: Vec<(String, EnumValue)>,
}

/// Which registration of an enum declaration runs, with the declaration's
/// `decl_id` (0 for a declaration nobody wrote).
#[derive(Clone, Copy)]
pub(crate) enum EnumSite {
    /// A `my enum`, where the program declares it, with the number of its
    /// scope (`OpCode::RegisterEnum`).
    My(u64, u32),
    /// A package's enum, or a nameless one, where the program declares it.
    Package(u64, u32),
    /// An enum declared inside code whose values the unit's prologue computes,
    /// ahead of the program. The declaration in place takes them over.
    Early(u64),
    /// A package's enum declared inside code, ahead of the program
    /// (`OpCode::RegisterEnumShell`).
    Shell(u64),
}

fn default_check_constraint_base(constraint: &str) -> &str {
    let bytes = constraint.as_bytes();
    let mut end = constraint.len();
    for (idx, ch) in constraint.char_indices() {
        // A `:` ends the name only as a type smiley (`Int:D`); the `::` of a
        // package-qualified name (`X::AdHoc`) is part of it.
        let package_separator = ch == ':'
            && (bytes.get(idx + 1) == Some(&b':') || (idx > 0 && bytes[idx - 1] == b':'));
        if ch == '[' || ch == '(' || (ch == ':' && !package_separator) {
            end = idx;
            break;
        }
    }
    &constraint[..end]
}

impl Interpreter {
    /// Whether the innermost frame is an inlined bare block (`PushBlockFrame`,
    /// a statement-level `{ ... }` that is the unit's last statement): a
    /// lexical scope whose `sub` may shadow an outer `&name`, as a block run
    /// under `BlockScope` may (#13855).
    // Cost: O(1).
    fn in_inlined_block_frame(&self) -> bool {
        self.routine_stack.last().is_some_and(|f| f.is_inlined_block)
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// `def`, or, when a run-time `.wrap` left a chain on it or a `&name`
    /// value of it was handed out (#20889), a copy with a fresh cell: each execution of a routine's declaration makes a new
    /// clone of it (rakudo's closure clone per scope entry), and a run-time wrap
    /// stays on the clone it was made on (ADR-20889 W1).
    // Cost: O(1) when unwrapped; one `FunctionDef` clone otherwise.
    fn unwrapped_clone_of(&self, def: std::sync::Arc<FunctionDef>) -> std::sync::Arc<FunctionDef> {
        if !def.routine_cell().clone_needs_own_cell() {
            return def;
        }
        let mut fresh = (*def).clone();
        fresh.set_routine_cell(self.fresh_clone_cell(def.routine_cell()));
        std::sync::Arc::new(fresh)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Note that the routine `name` of `package` is installed before its
    /// declaration runs: the clone that makes takes over the wraps put on it.
    /// `stand_in`: the declaration's own routine replaces it, too.
    // Cost: O(1), one table probe.
    pub(super) fn note_routine_ahead(&self, package: Symbol, name: Symbol, stand_in: bool) {
        let own = crate::qualified::qualified(package, name);
        if let Some(def) = self.routines().functions.get(&own) {
            match stand_in {
                true => def.routine_cell().note_stand_in(),
                false => def.routine_cell().note_ahead(),
            }
        }
    }

    /// Put back the subsets [`crate::runtime::Interpreter::hide_dynamic_callers_local_subs`] took out,
    /// unless the `EVAL` unit declared one of the same name meanwhile.
    // Cost: O(h), h = hidden subsets.
    pub(super) fn restore_hidden_local_subsets(&mut self, hidden: Vec<(String, Arc<SubsetDef>)>) {
        if hidden.is_empty() {
            return;
        }
        let mut registry = self.registry_mut();
        for (name, def) in hidden {
            registry.subsets.entry(name).or_insert(def);
        }
    }
}
