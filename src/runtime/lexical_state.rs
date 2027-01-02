//! The `lexicals` subsystem of ADR-10779: variable storage and lexical
//! bookkeeping that lives outside the VM frames -- `our` variables and the
//! package/unit lexical tables, `state` variables and their scope ids, the
//! escaping-`our` cells, lexical-sub aliasing, nested method captures,
//! readonly tracking and the per-block declaration sets.

use super::*;

/// A routine body that owns an ADR-0024 unit-lexical bucket
/// (`LexicalState::mainline_lexical_subs`).
#[derive(Clone)]
pub(crate) struct MainlineLexicalOwner {
    /// The `unit_lexicals` bucket the body's free variables were captured in.
    pub(crate) bucket: String,
    /// The compiled body. Held, not only its address: the address identifies
    /// the running body (`Interpreter::current_code`), and a freed body's
    /// address could be reused by an unrelated one.
    code: std::sync::Arc<crate::opcode::CompiledCode>,
    /// The id of the body's TRIR lowering, which runs without `current_code`.
    trir_id: Option<u64>,
}

impl MainlineLexicalOwner {
    pub(crate) fn new(bucket: String, cf: &crate::opcode::CompiledFunction) -> Self {
        Self {
            bucket,
            code: cf.code.clone(),
            trir_id: cf.trir.as_ref().map(|chunk| chunk.id),
        }
    }

    /// Whether this owner's body is the bytecode at `code_addr`.
    // Cost: O(1).
    pub(crate) fn runs_code(&self, code_addr: usize) -> bool {
        std::sync::Arc::as_ptr(&self.code) as usize == code_addr
    }

    /// Whether `other` is the same body with another bucket.
    // Cost: O(1), plus a comparison of the bucket names for the same body.
    pub(crate) fn same_body_elsewhere(&self, other: &Self) -> bool {
        std::sync::Arc::ptr_eq(&self.code, &other.code) && self.bucket != other.bucket
    }

    /// Whether this owner's body was lowered to the TRIR chunk `chunk_id`.
    // Cost: O(1).
    pub(crate) fn runs_trir_chunk(&self, chunk_id: u64) -> bool {
        self.trir_id == Some(chunk_id)
    }
}

impl LexicalState {
    /// Record that the compiled body `cf` of the sub `name` captured its free
    /// variables in the `unit_lexicals` bucket `bucket`.
    // Cost: O(b), b = the bodies recorded for `name`.
    pub(crate) fn note_bucket_owner(
        &mut self,
        name: &str,
        bucket: &str,
        cf: &crate::opcode::CompiledFunction,
    ) {
        let addr = std::sync::Arc::as_ptr(&cf.code) as usize;
        let known = self
            .mainline_lexical_subs
            .get(name)
            .and_then(|owners| owners.iter().find(|owner| owner.runs_code(addr)))
            .is_some_and(|owner| owner.bucket == bucket);
        if known {
            return;
        }
        let owners = crate::runtime::cow_table_mut(&mut self.mainline_lexical_subs)
            .entry(name.to_string())
            .or_default();
        owners.retain(|owner| !owner.runs_code(addr));
        owners.push(MainlineLexicalOwner::new(bucket.to_string(), cf));
    }
}

/// See [`LexicalState::unreached_block_variables`].
pub(crate) struct UnreachedBlock {
    /// The empty variables.
    pub(crate) cells: ValueMap,
    /// Set when the declaration is reached, by whichever thread runs the block.
    pub(crate) reached: std::sync::atomic::AtomicBool,
}

pub(crate) struct LexicalState {
    /// The class or role whose package body (or role body, re-run at a
    /// composition) is running, innermost last. A block's
    /// `OpCode::CaptureNestedMethodEnv` files its capture under the innermost
    /// owner: a role body runs in the COMPOSING class's package, so the
    /// current package alone would mix up a class's own nested-block methods
    /// with a composed role's.
    pub(crate) nested_capture_owners: Vec<Symbol>,
    /// The arguments of the role whose body is running a class declaration, for
    /// the methods of that class (`narrow_role_body_arguments`).
    pub(crate) role_body_arguments: Option<super::registration_role_arguments::RoleArguments>,
    /// Lexical captures of `method`s declared in nested blocks of a package
    /// body, keyed by (owner, per-body declaration index): written by
    /// `OpCode::CaptureNestedMethodEnv` when the block runs, taken when the
    /// hoisted method with that index is installed (a class) or composed (a
    /// role). See `vm_nested_method_capture`.
    pub(crate) nested_method_captures: HashMap<(Symbol, u32), crate::env::Env>,
    /// The nested-block method captures each class/role composition's role
    /// body filed, keyed by (composing class, role). A role body runs once per
    /// composition (`Registry::composed_role_bodies`), but the class may be
    /// registered again (the in-place registration after a nested
    /// declaration's compile-time shell, or a redeclaration in a loop); the
    /// re-registration rebuilds the composed methods and gives them these
    /// captures back. See `apply_nested_method_captures`.
    pub(crate) composed_nested_method_captures:
        HashMap<(Symbol, Symbol), rustc_hash::FxHashMap<u32, crate::env::Env>>,
    /// The scalars a package body's nested blocks shared with their methods
    /// as cells (#13044), by owner. The block's own binding of such a name
    /// can outlive the block in the body's env, and the class body's exit
    /// must not record that stale plain copy as a body static, which method
    /// code would read ahead of the cell. See `vm_nested_method_capture`.
    pub(crate) nested_capture_cell_names: HashMap<Symbol, rustc_hash::FxHashSet<Symbol>>,
    /// The `our` variables and their name indexes: one world table shared by
    /// every thread (ADR-17216 slice 4b), so an `our` declared, assigned or
    /// rebound on one thread is visible on every other. See
    /// [`OurVarTable`](crate::runtime::our_var_table::OurVarTable).
    pub(crate) our_vars:
        crate::runtime::world_cell::WorldCell<crate::runtime::our_var_table::OurVarTable>,
    /// The `our` variable an in-place mutation is running on, held here while
    /// the mutation's reference into it lives
    /// ([`LexicalState::our_var_pinned_root`](crate::runtime::lexical_state::LexicalState::our_var_pinned_root)):
    /// another thread's rebind of the key cannot free it meanwhile. One slot:
    /// the next pin replaces it, once the previous reference is gone.
    pub(crate) our_var_pin: Value,
    /// This thread's pin slot for an in-place mutation of a `unit_lexicals`
    /// entry (`Interpreter::unit_lexical_slot_mut`, #18136): the same device
    /// as `our_var_pin`, for the compunit statics world table.
    pub(crate) unit_lexical_pin: Value,
    /// The process-level dynamics written at run time (`$PROCESS::OUT = ...`,
    /// `PROCESS::<$name> := value`, a `$*name = ...` that lands on the process
    /// binding), keyed by the dynamic-var env key (`*name`/`@*name`/`%*name`).
    ///
    /// One store for the whole lineage: thread clones share it, so a write on
    /// one thread is seen by a thread that was already running (ADR-11318,
    /// #11318). It is also what makes such a write durable across frames: it
    /// never lands in a frame's env overlay, which a nested block/sub frame
    /// drops on exit (#8682). Reads reach it through
    /// [`Interpreter::resolve_process_dynamic`].
    pub(crate) process_dynamics: process_stash::ProcessStash,
    /// The NQP/MoarVM HLL symbol table (`nqp::bindhllsym`/`nqp::gethllsym`),
    /// keyed by `(hll, name)`. Real MoarVM keeps one such table per process,
    /// shared by every HLL; mutsu instead seeds it fresh on every
    /// [`Interpreter::new`] / thread-spawn construction (see
    /// `bootstrap_hll_syms`) rather than sharing it across interpreter
    /// clones, mirroring how `process_dynamics` above already does not
    /// propagate to a spawned thread's interpreter. That is sufficient for
    /// the one binding mutsu itself installs (`"default"` -> `"SysConfig"`,
    /// Rakudo core's own bootstrap symbol) and for any nqp code that binds
    /// and reads a symbol within one interpreter's lifetime.
    pub(crate) hll_syms: rustc_hash::FxHashMap<(String, String), Value>,
    /// Package-block `my` lexicals, keyed by package name then env var name.
    /// A named sub defined in a `package Foo { my $x = ...; sub f { $x } }` block
    /// closes over `$x`, but mutsu's registry subs have no per-sub closure env and
    /// resolve free vars from the call-time env; the block scope is dropped on exit
    /// (`exec_package_scope_op`) so a by-name/exported call (`Foo::f`, an exported
    /// `MAIN`) can no longer see `$x`. After the block runs, its `my` lexicals are
    /// recorded here keyed by the package, and a `GetGlobal` miss falls back to
    /// `package_lexicals[current_package]`. This fires ONLY inside that package's
    /// subs (where `current_package == Foo`), so it does not leak the lexical to
    /// bare references after the block (which run under `GLOBAL`).
    /// One world table shared by every thread (ADR-17216 slice 4a): a
    /// package static created or rebound on one thread is visible on every
    /// other.
    pub(crate) package_lexicals: crate::runtime::world_cell::WorldCell<PackageLexicals>,
    /// The packages whose bodies have run inside the one that is running now,
    /// at any depth: they see its variables (#25789).
    pub(crate) nested_package_bodies: Vec<Symbol>,
    /// Where the package body stands that last ran for a package: the address
    /// of its code and its position there. A body that runs again finds what
    /// its previous run left in `package_lexicals`.
    pub(crate) package_body_ran_at: HashMap<Symbol, (usize, usize)>,
    /// Names in `package_lexicals` that are class-body `my` statics
    /// (`class C { my $x = ...; method m { $x } }`), keyed by class. These are
    /// stored in `package_lexicals` so a method's BARE `$x` read/write and the
    /// `writeback_package_scope_var` mutation path reuse the existing machinery,
    /// but — unlike a `package Foo { my $x }` block lexical — they must NOT be
    /// reachable through a QUALIFIED `$C::x`, which is a distinct package variable
    /// (see t/package-lookup.t). `package_scope_lexical`'s qualified branch skips
    /// any (class, name) recorded here.
    /// World state like `package_lexicals` (ADR-17216 slice 4a).
    pub(crate) class_body_static_names: crate::runtime::world_cell::WorldCell<
        rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<String>>,
    >,
    /// The declared scalar type of each typed class-body `my` static
    /// (`class C { my Int $x; ... }`), keyed by class then the static's
    /// `package_lexicals` name. A by-name store from one of the class's
    /// methods checks against this record, not against the name-keyed env
    /// lane, which belongs to the calling scope: the body's own
    /// `__mutsu_type::` entry is restored with its binding when the body is
    /// left, so a second class with a same-named static no longer imposes its
    /// type on the first class's methods (#10524). An `@`/`%` static's lanes
    /// are kept here under their own `__mutsu_type::` keys, which method entry
    /// re-injects (#12903); a key type travels on the hash itself (#21148).
    /// World state like `package_lexicals` (ADR-17216 slice 4a).
    pub(crate) class_body_static_types:
        crate::runtime::world_cell::WorldCell<HashMap<String, HashMap<String, String>>>,
    /// File-scope `my` lexicals of a loaded `unit` compunit, keyed by the unit
    /// package name then env var name, each holding a shared `ContainerRef` cell.
    ///
    /// A module body runs in the env of whatever frame loaded it, so a file-scope
    /// `my $output` lands in that flat env under the plain key `output` — the SAME
    /// storage a script's own `my $output` uses. The two then alias one another and
    /// writes go both ways (`todo/deep/module-file-scope-my-shares-the-callers-env.md`).
    /// After the module body has run, `load_module` moves those names out of `env`
    /// into this store and restores whatever the loading scope had under them; the
    /// module's own routines — which run with `current_package` set to the unit
    /// package — resolve them here instead, read through `unit_scope_lexical` and
    /// written through `unit_scope_lexical_write`. Cells, not snapshots, so a write
    /// from one routine is seen by every other (`_init_io` sets `$output`, `proclaim`
    /// reads it).
    ///
    /// Distinct from `module_scope_lexicals`, which is a *last-resort* read-only
    /// snapshot keeping a module's bare names reachable once the loading frame is
    /// gone; this store is authoritative and consulted BEFORE `env`.
    pub(crate) unit_lexicals: crate::runtime::world_cell::WorldCell<PackageLexicals>,
    /// The declared element types of a unit's own file-scope `@`/`%`
    /// lexicals, keyed by unit and then by the env metadata lane
    /// (`__mutsu_type::%h`), each a `Str`; a key type travels on the hash.
    /// The module body runs in its loader's env, so those lanes are taken out
    /// of it when the load ends, like the values moving into `unit_lexicals`;
    /// the unit's routines read them here (#13086, `vm_unit_lexical_meta_lanes`).
    pub(crate) unit_lexical_meta_lanes: crate::runtime::world_cell::WorldCell<PackageLexicals>,
    /// The compunits of loaded module files with no `unit` declarator whose
    /// own file-scope lexicals live in `unit_lexicals` under the compunit's
    /// own key (its source path) rather than a unit package's. Their routines
    /// run in `GLOBAL`, so no package candidate finds them; the running
    /// frame's declaring file does (`Interpreter::compunit_lexical_bucket`,
    /// ADR-12529 §3, slice 24). Empty unless such a module was loaded.
    pub(crate) compunit_lexical_units: crate::runtime::world_cell::WorldCell<rustc_hash::FxHashSet<Symbol>>,
    /// The compunit and routine-stack depth of a multi candidate being
    /// matched (`Interpreter::with_candidate_scope`). Its `where` clauses run
    /// before any frame of the candidate exists, so the running frame is the
    /// caller's; while the stack is still that deep, a package-less module
    /// file's lexical is read from this unit instead of the caller's
    /// (`Interpreter::running_compunit_lexical_unit`).
    pub(crate) candidate_scope_unit: Option<(Symbol, usize)>,
    /// Bumped by [`crate::runtime::lexical_state::LexicalState::unit_lexicals_write`] and
    /// [`crate::runtime::lexical_state::LexicalState::package_lexicals_write`], the funnels through which
    /// `unit_lexicals` and `package_lexicals` are mutated. TRIR's per-routine
    /// free-variable cache (`trir_outer_cache`) is keyed on it together with
    /// the world generation of `package_lexicals`
    /// ([`crate::runtime::lexical_state::LexicalState::trir_outer_cache_gen`]), so a bucket or binding added
    /// anywhere, on any thread, invalidates every cached resolution.
    /// Writing *through* a cell already in the table does not bump it, and
    /// must not: the cell is what the cache holds, so such a write is
    /// visible without re-resolving.
    pub(crate) unit_lexical_gen: u64,
    /// Named subs that captured at least one enclosing-scope `my` free
    /// variable into `unit_lexicals` at registration time (ADR-0024), mapped to
    /// the `unit_lexicals` bucket key holding their cells.
    ///
    /// A sub declared at mainline maps to [`MAINLINE_UNIT_KEY`] (all mainline
    /// subs share one bucket, because mainline is one scope). A sub declared
    /// inside a *bare block* maps to its own
    /// [`BLOCK_LEXICAL_UNIT_PREFIX`]-keyed bucket, because sibling blocks are
    /// distinct scopes that may declare the same name.
    ///
    /// A free-variable read/write resolves through those cells ONLY while the
    /// last (non-block) routine frame's name is a key here AND its package is
    /// `GLOBAL` — see `Interpreter::active_unit_lexical_bucket`. Empty for a
    /// program with no such capture: zero cost beyond the map-presence check
    /// already paid by `unit_lexical_slot`.
    ///
    /// The name alone does not identify the routine: a routine-nested
    /// `sub acc` and a mainline or block `sub acc` share it, and only the
    /// latter captured the bucket. Each entry therefore lists the compiled
    /// bodies registered with a bucket ([`MainlineLexicalOwner`]), and a
    /// lookup takes the bucket of the body that is running.
    pub(crate) mainline_lexical_subs:
        std::sync::Arc<rustc_hash::FxHashMap<String, Vec<MainlineLexicalOwner>>>,
    /// mutsu#9111: a sub declared inside a ROUTINE maps to its free variables
    /// and the hidden local of the declaring frame each is aliased to. A
    /// free-variable access from such a sub's frame reads the alias from env
    /// first (see `vm/vm_lexsub_aliases.rs`). Empty unless a routine declared
    /// a `my sub` with free variables.
    pub(crate) lexsub_free_aliases: std::sync::Arc<crate::vm::LexSubAliasTable>,
    /// Alias local name -> the sub it was made for: `lexsub_free_aliases` is
    /// keyed by the bare sub name, which an imported sub may share.
    pub(crate) lexsub_alias_owners: std::sync::Arc<crate::vm::LexSubAliasOwners>,
    /// The (sub, variable) pairs of `lexsub_free_aliases` of which a block of
    /// the sub declares a variable of the name too.
    pub(crate) lexsub_hidden_inside: std::sync::Arc<rustc_hash::FxHashSet<(Symbol, Symbol)>>,
    /// The latest activation's cell per routine-nested sub free variable
    /// (see `vm::LexSubLatestCells`).
    pub(crate) lexsub_latest_cells: std::sync::Arc<crate::vm::LexSubLatestCells>,
    /// What the `our sub`s registered by threads hold, and how much of it
    /// this interpreter has taken over (`vm/vm_lexsub_thread_cells.rs`).
    pub(crate) lexsub_thread_cells: std::sync::Arc<crate::vm::LexSubThreadCells>,
    pub(crate) lexsub_thread_cells_seen: u64,
    /// Declaration identities and per-activation cells for compiled reads.
    pub(crate) lexsub_code_captures:
        rustc_hash::FxHashMap<usize, Vec<crate::vm::LexSubCodeCapture>>,
    pub(crate) lexsub_activations: Vec<crate::vm::LexSubActivation>,
    /// The mainline blocks' routine registrations over a unit-level routine
    /// of the same key, which a unit-level routine's call does not see
    /// (ADR-20766, `runtime/block_routine_shadow.rs`). Empty unless a block
    /// shadows a unit-level routine.
    pub(crate) block_routine_shadows: Vec<crate::runtime::block_routine_shadow::BlockRoutineShadow>,
    /// The multi families, as `(name, module)`, that a block of the main script
    /// imported from the module and declares a `multi` of
    /// (`share_block_family_with`). The candidate joins the module's family, so
    /// the module's own calls see it. One pair per such family.
    pub(crate) block_joined_families: Vec<(Symbol, Symbol)>,
    /// Whether the registry holds the unit's definitions for those keys
    /// (a unit-level routine is running) rather than the blocks'.
    pub(crate) unit_routine_view: bool,
    /// The cells each running routine-nested sub call selected at entry,
    /// keyed by the call's frame (see `vm/vm_lexsub_call_cells.rs`).
    pub(crate) lexsub_call_cells: rustc_hash::FxHashMap<u64, crate::vm::LexSubCallCells>,
    /// The alias cells the running routine-nested sub's free-variable reads
    /// resolved to, keyed by that call's frame (see
    /// `vm/vm_lexsub_free_cache.rs`). Holds one frame's entries at a time.
    pub(crate) lexsub_free_cache: crate::vm::LexSubFreeCache,
    /// The file-scope lexical cells `GetUpvalue`'s by-name fallback resolved
    /// in the running activations (see `vm/vm_upvalue_unit_memo.rs`).
    pub(crate) unit_read_memo: crate::vm::UnitReadMemo,
    /// Shared cells for block lexicals captured by an `our`-scoped named sub
    /// declared inside a *bare* block (not a package block). Unlike a `my sub`, an
    /// `our sub` is installed into the package registry and stays callable after
    /// the block exits, but a registry routine carries no per-sub closure env. When
    /// the captured local (`my $a`) is declared, the VM boxes it into a shared
    /// `ContainerRef` cell and records it here under the sub's package and name (two
    /// blocks, or two packages in one block, may each have the variable), then
    /// under the variable's; a
    /// free-var read inside the escaped sub resolves through this cell
    /// (`escaping_our_read`), so `our sub f { $a }` called after the block sees the
    /// live value (Raku semantics). Populated by the sub's source-order
    /// `RegisterSub` (`exec_register_sub_op`) once the captured local has been boxed
    /// — keyed to the sub's declaration, not the box site, so a same-named sibling-
    /// block `my` cannot pollute it. A read BEFORE the block runs misses (the cell is
    /// not yet recorded), correctly yielding the undefined value.
    pub(crate) escaped_our_lexical_cells: HashMap<(Symbol, Symbol), ValueMap>,
    /// Per `our sub` of a block in a package body that is registered ahead of
    /// the body: the variables its blocks declare, empty. They are what the
    /// sub reads and writes until its declaration is reached
    /// (`my $c = { my $x; our sub f { $x } }`, with `$c` never called).
    pub(crate) unreached_block_variables:
        std::sync::Arc<HashMap<(Symbol, Symbol), std::sync::Arc<UnreachedBlock>>>,
    /// Names of block lexicals that are captured by an `our`-scoped named sub
    /// (the union of every code's `needs_cell_escaping_our_sub`). Seeded once at the
    /// start of `run()` from the top-level code, so it is known BEFORE the declaring
    /// block executes. A free-variable read of such a name from inside a routine
    /// resolves through `escaped_our_lexical_cells` ONLY — never the shared env —
    /// so an unrelated leaked `env` value from a sibling block cannot shadow it, and
    /// a read before the block correctly yields the undefined value (the cell is not
    /// recorded yet). Empty for ordinary programs: zero cost.
    pub(crate) escaping_our_lexical_names: std::sync::Arc<std::collections::HashSet<String>>,
    /// The subset of `escaping_our_lexical_names` that are slotless `for`
    /// parameters (`CompiledCode::escaping_our_env_params`): `RegisterSub`
    /// boxes their env binding itself, as there is no declaration to do it.
    pub(crate) escaping_our_env_param_names: std::sync::Arc<std::collections::HashSet<String>>,
    /// Names of the `our`-scoped subs declared in bare blocks (the subs whose
    /// free-variable reads/writes may resolve through `escaped_our_lexical_cells`).
    /// The cell resolution fires ONLY while the innermost named routine frame is
    /// one of these subs — a plain `my sub` that merely shares a captured
    /// variable's name must keep resolving through its own live env capture.
    pub(crate) escaped_our_sub_names: std::sync::Arc<crate::vm::EscapedOurSubs>,
    /// Bare (sigil-less) names of the plain `our` SCALARS whose canonical home
    /// is a shared `ContainerRef` cell published under a package-qualified key
    /// (`OpCode::DeclareOurScalar` — see `vm_our_package_vars`). Recorded only
    /// for a declaration inside a real package (a file-scope `our $x` collapses
    /// its qualified name to the bare name and is therefore never redirected).
    ///
    /// This is a cheap pre-gate, not the resolution itself: a bare-name read or
    /// write consults `our_package_scalar_*` only when the name is in this set,
    /// so the ordinary program — which never declares a package `our` scalar —
    /// pays a single empty-set check on the variable hot path.
    pub(crate) our_scalar_cell_names: std::sync::Arc<rustc_hash::FxHashSet<String>>,
    /// The package variables `our @x` / `our %x` declarations made
    /// (`OpCode::RedeclareOurContainer`), by store key. A file-scope one is
    /// spelled as the bare name, which other by-name stores use too.
    pub(crate) declared_our_containers: std::sync::Arc<std::collections::HashSet<Symbol>>,
    /// Keyed by `(base key symbol, closure scope id)` instead of a formatted
    /// `String` — see `scoped_state_key`/`state_key_display`. Typed scopes
    /// distinguish routines, block clones, invocations and method-owning types.
    /// `FxHashMap`, not the SipHash
    /// default: every `state` read/write on a call hashes this tuple, and the
    /// key is two small integers (no DoS surface).
    pub(crate) state_vars: rustc_hash::FxHashMap<crate::state_scope::StateKey, Value>,
    /// Keys inserted into `state_vars` since the last `start` spawn migrated
    /// them into the cross-thread store (see `seed_unmigrated_state_vars`).
    /// Every key whose entry existed at an earlier spawn was already seeded
    /// then (`seed_if_absent`, so a second seed is a no-op), so the spawn only
    /// has to visit what was inserted since: O(new keys) per spawn instead of
    /// O(every state entry the program ever created) (#9504).
    pub(crate) state_vars_unmigrated: Vec<crate::state_scope::StateKey>,
    /// Cells a hoisted named-sub registration seeded for a free variable whose
    /// declaration has not run yet (#9911, ADR-0024's textual-order edge); the
    /// declaration's store adopts its cell. See `vm/vm_hoist_capture_cells.rs`.
    /// Empty unless a sub is called before a variable it reads is declared.
    pub(crate) hoist_pending_cells: Vec<crate::vm::HoistPendingCell>,
    /// Variable dynamic-scope metadata used by `.VAR.dynamic`.
    pub(crate) var_dynamic_flags: rustc_hash::FxHashMap<String, bool>,
    /// Monotonic flag: set once any `atomicint` variable / atomic storage has been
    /// registered in this interpreter (or inherited from a parent thread). The
    /// per-`GetGlobal`/`GetLocal` atomic-variable check is expensive (a `format!`
    /// plus two `var_type_constraint` lookups, each itself a `format!`), yet
    /// atomics are exotic; when this flag is clear the entire check is skipped,
    /// which removes that cost from the hot variable-read path. Never cleared, so
    /// a program that stops using an atomic still resolves correctly. See also the
    /// process-global `atomic_var_seen_anywhere`, which the reset path needs
    /// because a worker thread's `cas` marks only the WORKER's copy of this field.
    /// pub(crate) so `vm_jit_layout` can `offset_of!` it: the Tier B inline
    /// GetLocal fast path reads this flag from native code.
    pub(crate) atomic_var_seen: bool,
    /// Monotonic flag: set once any sigilless-parameter alias
    /// (`__mutsu_sigilless_alias::name` env key, created when binding a `\target`
    /// raw/sigilless parameter or a `:=`-style alias) has been registered. The hot
    /// write-back path calls `propagate_sigilless_alias_chain` on every inc-dec /
    /// compound-assign, which builds the `__mutsu_sigilless_alias::<name>` key
    /// plus an env lookup to walk the alias chain. Sigilless aliases are rare; when
    /// this flag is clear no alias key exists, the chain is empty, and the whole
    /// walk (and its key construction) is skipped. Set at every alias-insert site (see
    /// `sigilless_alias_key`). Never cleared, so removing an alias still resolves.
    pub(crate) sigilless_alias_seen: bool,
    /// Set of variable names that are readonly (default parameter binding).
    /// Copy-on-write and `Symbol`-keyed — see [`ReadonlySet`]. Boxed (its own
    /// heap allocation, separate from `Interpreter`'s) so
    /// [`crate::vm::vm_call_state_guard::ReadonlyFrameGuard`] can hold a raw
    /// pointer into it that survives intervening `&mut self` calls — see that
    /// guard's doc comment and the module doc in `vm_call_state_guard.rs`
    /// ("v3": each guarded field is its own separate heap allocation).
    pub(crate) readonly_vars: Box<std::cell::RefCell<ReadonlySet>>,
    /// Journal of readonly-set mutations made while at least one readonly
    /// scope is open (newest last); `exit_readonly_frame` replays the
    /// inverses back to its scope's mark. `Scope` sentinels bound each open
    /// frame's entries (see `enter_readonly_frame`). Journaling is off at top
    /// level (`readonly_frames == 0`), so the journal cannot grow across a
    /// program's lifetime. Boxed for the same reason as [`Self::readonly_vars`].
    pub(crate) readonly_undo: Box<std::cell::RefCell<Vec<ReadonlyUndo>>>,
    /// Number of currently-open readonly scopes (see `enter_readonly_frame`).
    /// Boxed for the same reason as [`Self::readonly_vars`].
    pub(crate) readonly_frames: Box<Cell<u32>>,
    /// The aggregate an `is rw` routine's tail handed back through a READONLY
    /// binding (`sub w($p) is rw { $p }` with `w(%r)`), set by
    /// `OpCode::MarkReadonlyRwTail`. The routine-call assignment checks the call result
    /// against it by identity and refuses the store (#11108): such a tail is
    /// a value, while an `@`/`%`/sigilless tail aliasing the same aggregate
    /// would be a container.
    pub(crate) readonly_rw_tail: Option<Value>,
    /// `Box<Cell<_>>`-backed for the same reason as `bind_context` et al.
    /// above: `vm_call_state_guard::StateScopeGuard::Drop` restores it via a
    /// raw pointer into this separate heap allocation, immune to Stacked
    /// Borrows retags of `Interpreter`'s own memory.
    pub(crate) state_scope_id: Box<Cell<Option<crate::state_scope::StateScopeId>>>,
    /// One-shot handoff of a `state` scope into the next nested run: the
    /// interpreter-fallback call path runs a routine body via `run_nested`,
    /// whose register reset clears `state_scope_id` — this field survives the
    /// reset and is consumed by `with_nested_registers` as the nested run's
    /// initial scope, so a fallback-dispatched named sub still keys its state
    /// by its registration clone id (per-clone `state` in nested named subs).
    pub(crate) pending_nested_state_scope: Option<crate::state_scope::StateScopeId>,
    /// Bare names that appear as a `&`-sigil parameter in some registered sub
    /// (e.g. `foo` from `sub callit(&foo) {...}`). A call to such a name may be
    /// shadowed by a lexical `&name` binding in the current frame, so the
    /// name-keyed light-call caches must be bypassed for it (the slow path's
    /// `lexical_override` check resolves the correct callable). Populated at sub
    /// registration; checked cheaply (guarded by `is_empty()`) on each call.
    pub(crate) amp_param_shadowed_names: rustc_hash::FxHashSet<Symbol>,
    /// Frame-lexical routines (ADR-0113) whose definition this interpreter
    /// has derived, keyed by the compile-time identity both their
    /// declaration and their call sites carry. A declaration derives its
    /// entry the first time it runs; every later declaration and every call
    /// is a lookup. Shared (copy-on-write) with thread clones, which run
    /// closures that call routines their parent already declared.
    pub(crate) frame_lexical_routines:
        Arc<rustc_hash::FxHashMap<crate::opcode::FrameLexicalRef, crate::vm::FrameLexicalTarget>>,
    /// The `my multi` families among them, derived whole
    /// (`vm/vm_lexical_multi.rs`). Shared the same way.
    pub(crate) lexical_families: Arc<crate::vm::LexicalFamilies>,
    /// The family whose next call goes by name: its candidates are in the
    /// registry for that call. Taken by the call it is set for.
    pub(crate) lexical_family_by_name: Option<crate::opcode::FrameLexicalRef>,
    /// Closure bodies whose compiled chunk calls a frame-lexical routine
    /// (ADR-0113), keyed by the address of the body's shared statement
    /// buffer. A carrier path that compiles such a body again from its AST
    /// looks its origin chunk up here and inherits the call table. The entry
    /// keeps the body `Arc` alive, so an address is never reused for another
    /// body while it is in the table.
    pub(crate) frame_lexical_closure_bodies: Arc<crate::vm::FrameLexicalClosureBodies>,
    pub(crate) block_declared_vars: ScopeStack<NameSet>,
    /// Names of every `constant $name = ...` scalar ever declared in this run
    /// (ADR-0022 Slice 5's `__mutsu_constant_var::` marker). Lets
    /// `exec_set_local_op_inner` skip the marker-removal `format!` + env
    /// lookup on an ordinary (non-constant) scalar `my`/`state` whose name was
    /// never used by a `constant` — the overwhelming common case, and NOT the
    /// same as "no constant has been declared anywhere": a single
    /// program-wide bool here previously made every subsequent `my`/`state`
    /// in the whole program (any name) pay the removal cost the instant just
    /// one `constant` existed anywhere (`benchmarks/debug-guard.raku`'s
    /// `constant DEBUG = False` followed by a hot-loop `my $y`, e.g.). Per-name
    /// membership is the actual precondition for the marker existing at all.
    /// Entries are never removed; a name is either "never a constant" (never
    /// pays the removal) or "was once a constant" (pays it — still correct,
    /// just no longer free to skip for THAT name). Keyed by the interned
    /// name: the declaration lanes ask with the slot's pre-interned symbol,
    /// a u32 probe instead of a string hash and compare.
    pub(crate) constant_var_names_seen: rustc_hash::FxHashSet<Symbol>,
    /// ADR-0041 §9: hoist-pass sub registrations whose own in-sequence
    /// `RegisterDecl` has not executed yet, keyed by `Pkg::name`. A BEGIN-time
    /// region (`constant` initializer, `BEGIN`/`CHECK` body) rolls these back
    /// so a name reference evaluated there sees only what the program has
    /// textually reached, as rakudo's compile-time pad install does.
    pub(crate) hoisted_unreached_decls:
        rustc_hash::FxHashMap<Symbol, Vec<crate::runtime::hoist_visibility::HoistedDeclRecord>>,
    /// Whether a `trait_mod:<...>` routine was declared (`Interpreter::at_trait_time`).
    pub(crate) unit_trait_handlers: bool,
    /// The holder cells the closures of a running `EVAL`'d unit recorded its
    /// scalars in for `UNIT::` (#19009), as (`block_scope_depth` at the
    /// closure's creation, name, holder). The unit fills each with the
    /// variable's final value when its mainline ends
    /// (`Interpreter::settle_eval_unit_holders`).
    pub(crate) eval_unit_holders: Vec<(usize, Symbol, Value)>,
}

impl LexicalState {
    /// The main interpreter's state.
    // Cost: O(1).
    pub(crate) fn new() -> Self {
        Self {
            nested_capture_owners: Vec::new(),
            role_body_arguments: None,
            nested_method_captures: Default::default(),
            composed_nested_method_captures: Default::default(),
            nested_capture_cell_names: Default::default(),
            our_vars: Default::default(),
            our_var_pin: Value::NIL,
            unit_lexical_pin: Value::NIL,
            process_dynamics: process_stash::ProcessStash::default(),
            hll_syms: rustc_hash::FxHashMap::default(),
            package_lexicals: Default::default(),
            nested_package_bodies: Vec::new(),
            package_body_ran_at: HashMap::default(),
            class_body_static_names: Default::default(),
            class_body_static_types: Default::default(),
            unit_lexicals: Default::default(),
            unit_lexical_meta_lanes: Default::default(),
            compunit_lexical_units: Default::default(),
            candidate_scope_unit: None,
            mainline_lexical_subs: Default::default(),
            lexsub_free_aliases: Default::default(),
            lexsub_alias_owners: Default::default(),
            lexsub_hidden_inside: Default::default(),
            lexsub_latest_cells: Default::default(),
            lexsub_thread_cells: Default::default(),
            lexsub_thread_cells_seen: 0,
            lexsub_code_captures: Default::default(),
            block_routine_shadows: Vec::new(),
            block_joined_families: Vec::new(),
            unit_routine_view: false,
            lexsub_activations: Default::default(),
            lexsub_call_cells: Default::default(),
            lexsub_free_cache: Default::default(),
            unit_read_memo: Default::default(),
            escaped_our_lexical_cells: HashMap::default(),
            unreached_block_variables: Default::default(),
            escaping_our_lexical_names: Default::default(),
            escaping_our_env_param_names: Default::default(),
            escaped_our_sub_names: Default::default(),
            our_scalar_cell_names: Default::default(),
            declared_our_containers: Default::default(),
            state_vars: rustc_hash::FxHashMap::default(),
            state_vars_unmigrated: Vec::new(),
            hoist_pending_cells: Vec::new(),
            var_dynamic_flags: rustc_hash::FxHashMap::default(),
            atomic_var_seen: false,
            sigilless_alias_seen: false,
            readonly_vars: Box::new(std::cell::RefCell::new(
                crate::runtime::ReadonlySet::default(),
            )),
            readonly_undo: Box::new(std::cell::RefCell::new(Vec::new())),
            readonly_frames: Box::new(std::cell::Cell::new(0)),
            unit_lexical_gen: 0,
            readonly_rw_tail: None,
            state_scope_id: Box::new(std::cell::Cell::new(None)),
            pending_nested_state_scope: None,
            amp_param_shadowed_names: Default::default(),
            frame_lexical_routines: Default::default(),
            lexical_families: Default::default(),
            lexical_family_by_name: None,
            frame_lexical_closure_bodies: Default::default(),
            block_declared_vars: crate::runtime::ScopeStack::new(),
            constant_var_names_seen: rustc_hash::FxHashSet::default(),
            hoisted_unreached_decls: rustc_hash::FxHashMap::default(),
            unit_trait_handlers: false,
            eval_unit_holders: Vec::new(),
        }
    }

    /// The body of `package` that declared `name` is left: its `our` subs mean
    /// that variable. They were registered ahead of the declaration, when the
    /// name showed `outer`, the variable of the code around the body.
    // Cost: O(r), r = the recorded `our` subs.
    pub(crate) fn drop_captures_of_outer_name(
        &mut self,
        package: &str,
        name: &str,
        outer: &Value,
    ) {
        for ((owner, _), cells) in &mut self.escaped_our_lexical_cells {
            if owner.as_str() == package
                && cells.get(name).is_some_and(|cell| cell.same_binding(outer))
            {
                cells.remove(name);
            }
        }
    }

    /// The state a spawned thread starts with: the program-wide tables
    /// (package/unit lexicals, escaping-`our` cells, lexical-sub aliases,
    /// frame-lexical routines, ...) carried over, mostly as `Arc` shares, and
    /// the per-execution state (`state` vars, readonly frames, block
    /// declarations) fresh.
    // Cost: O(c), c = entries of the tables cloned by value (the `Arc`-held
    // ones are refcount bumps).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self {
            nested_capture_owners: Vec::new(),
            role_body_arguments: None,
            nested_method_captures: Default::default(),
            composed_nested_method_captures: self.composed_nested_method_captures.clone(),
            nested_capture_cell_names: self.nested_capture_cell_names.clone(),
            // ADR-17216 slice 4b: one `our` store for the whole process.
            our_vars: self.our_vars.share(),
            our_var_pin: Value::NIL,
            unit_lexical_pin: Value::NIL,
            // ADR-11318: one `PROCESS::` stash for the whole lineage.
            process_dynamics: self.process_dynamics.clone(),
            hll_syms: rustc_hash::FxHashMap::default(),
            package_lexicals: self.package_lexicals.share(),
            nested_package_bodies: Vec::new(),
            package_body_ran_at: self.package_body_ran_at.clone(),
            class_body_static_names: self.class_body_static_names.share(),
            class_body_static_types: self.class_body_static_types.share(),
            // ADR-17216 §2.5: compunit statics are one world table (#18136).
            unit_lexicals: self.unit_lexicals.share(),
            unit_lexical_meta_lanes: self.unit_lexical_meta_lanes.share(),
            compunit_lexical_units: self.compunit_lexical_units.share(),
            candidate_scope_unit: None,
            mainline_lexical_subs: self.mainline_lexical_subs.clone(),
            lexsub_free_aliases: self.lexsub_free_aliases.clone(),
            lexsub_alias_owners: self.lexsub_alias_owners.clone(),
            lexsub_hidden_inside: self.lexsub_hidden_inside.clone(),
            lexsub_latest_cells: self.lexsub_latest_cells.clone(),
            lexsub_thread_cells: std::sync::Arc::clone(&self.lexsub_thread_cells),
            lexsub_thread_cells_seen: self.lexsub_thread_cells_seen,
            lexsub_code_captures: self.lexsub_code_captures.clone(),
            // A thread has its own stack. Calls there may use the latest
            // capture, but cannot inherit an activation on this stack.
            lexsub_activations: Default::default(),
            lexsub_call_cells: Default::default(),
            // A thread starts outside every mainline block of this one.
            block_routine_shadows: Vec::new(),
            block_joined_families: Vec::new(),
            unit_routine_view: false,
            // Per frame of this interpreter: a thread starts with none.
            lexsub_free_cache: Default::default(),
            unit_read_memo: Default::default(),
            escaped_our_lexical_cells: self.escaped_our_lexical_cells.clone(),
            unreached_block_variables: self.unreached_block_variables.clone(),
            escaping_our_lexical_names: self.escaping_our_lexical_names.clone(),
            escaping_our_env_param_names: self.escaping_our_env_param_names.clone(),
            escaped_our_sub_names: self.escaped_our_sub_names.clone(),
            our_scalar_cell_names: self.our_scalar_cell_names.clone(),
            declared_our_containers: self.declared_our_containers.clone(),
            state_vars: rustc_hash::FxHashMap::default(),
            state_vars_unmigrated: Vec::new(),
            // Pending hoist cells belong to the parent's frames.
            hoist_pending_cells: Vec::new(),
            // The child re-binds its own env-bound parameters if it runs any.
            // A worker can instantiate a type registered on the parent, so the
            // set of method-written lexicals travels with the clone.
            var_dynamic_flags: self.var_dynamic_flags.clone(),
            // Inherit monotonically: if the parent ever registered an atomic var,
            // the child (which shares the atomic storage via shared_vars) must keep
            // running the atomic-variable read check.
            // Inherit monotonically: the parent's sigilless-alias env keys are
            // copied into the child env, so the child must keep walking the chain.
            atomic_var_seen: self.atomic_var_seen,
            sigilless_alias_seen: self.sigilless_alias_seen,
            // A thread starts with no light frame of its own.
            readonly_vars: Box::new(std::cell::RefCell::new(
                self.readonly_vars.borrow().package_constants(),
            )),
            readonly_undo: Box::new(std::cell::RefCell::new(Vec::new())),
            readonly_frames: Box::new(std::cell::Cell::new(0)),
            unit_lexical_gen: 0,
            readonly_rw_tail: None,
            state_scope_id: Box::new(std::cell::Cell::new(None)),
            pending_nested_state_scope: None,
            amp_param_shadowed_names: Default::default(),
            frame_lexical_routines: Arc::clone(&self.frame_lexical_routines),
            lexical_families: Arc::clone(&self.lexical_families),
            lexical_family_by_name: None,
            frame_lexical_closure_bodies: Arc::clone(&self.frame_lexical_closure_bodies),
            block_declared_vars: crate::runtime::ScopeStack::new(),
            constant_var_names_seen: rustc_hash::FxHashSet::default(),
            hoisted_unreached_decls: rustc_hash::FxHashMap::default(),
            unit_trait_handlers: false,
            eval_unit_holders: Vec::new(),
        }
    }
}
