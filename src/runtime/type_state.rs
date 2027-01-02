//! The `types` subsystem of ADR-10779: the type registry and its write
//! generation, type metadata, and the declaration state of classes, roles,
//! enums and subsets (the class being defined or constructed, attribute
//! defaults, lexical and package-scoped type names, reblessing).

use super::*;
pub(crate) use super::type_state_memos::{
    ClassDoesRoleMemo, NominalBindMemo, PredictiveSeqIter, RoleMixinResolutions,
};

/// A `my class` or `my role` declaration an open scope recorded in
/// [`TypeState::lexical_class_pending`].
#[derive(Clone)]
pub(crate) struct PendingLexicalClass {
    pub(crate) qualified: String,
    pub(crate) storage: String,
    /// What the map held for the name before.
    pub(crate) outer: Option<String>,
}

/// The scope marks of a routine ([`TypeState::take_routine_scope`]).
pub(crate) struct RoutineScope {
    pub(super) is_my: bool,
    pub(super) is_our: bool,
}

/// A bare enum key that a scope declared.
#[derive(Debug, Clone)]
pub(crate) struct DeclaredEnumKey {
    pub(crate) name: String,
    /// The invocation of the routine it was declared in.
    pub(crate) invocation: u64,
    /// The number of its lexical scope (`OpCode::RegisterEnum`).
    pub(crate) scope: u32,
    pub(crate) enum_type: String,
}

pub(crate) struct TypeState {
    /// Reflection while a class's header and body run, outermost first.
    pub(super) class_headers: Vec<super::registration_class_header::Header>,
    pub(crate) method_class_stack: Vec<MethodClassFrame>,
    /// The class whose instance is currently being constructed, set only while
    /// evaluating typed-attribute default type objects so a suppressed nested
    /// class name resolves within its owning class (see `resolve_suppressed_type`).
    pub(crate) constructing_class: Option<String>,
    /// The registry storage key (the fully-qualified/mangled name actually
    /// used as the registry key, NOT the source-level bare name) of the
    /// class most recently registered by `exec_register_class_op`. Set right
    /// before that function returns `Ok`, and consumed immediately by the
    /// very next opcode when it is `PushLastRegisteredClass` — the compiler
    /// only ever emits that opcode directly after `RegisterClass` for a
    /// NAMED `class` declaration used in expression position (`(class A
    /// { ... })`), so nothing else can run between the write and the read.
    /// Exists so that expression evaluates to the type object the
    /// declaration just created, rather than a bareword lookup of `A` that
    /// can resolve to an unrelated, same-named class from a different scope
    /// (e.g. one declared inside `EVAL`'d code running in a different
    /// package than the caller). See
    /// `news/2026-08/class-decl-expr-is-not-a-name-lookup.md`.
    pub(crate) last_registered_class_key: Option<String>,
    /// Registry state from just before the class `register_class_decl` last
    /// registered WITH a parent deferred to `trait_mod:<is>` dispatch, keyed
    /// by that class's storage name. Set only on that path, and consumed by
    /// `exec_register_class_op`: if the dispatch then reports that no
    /// candidate claims the trait, the name really was an unknown parent, the
    /// declaration must fail, and — because the class shell was already
    /// published so the trait handler could see the type object — it has to be
    /// rolled back here rather than by `register_class_decl`'s own snapshot,
    /// which has already gone out of scope. Without it a failed `class B is
    /// NoSuchParent { }` left `B` registered and the next real `class B`
    /// declaration died as a redeclaration.
    pub(crate) deferred_trait_class_rollback: Option<(
        String,
        crate::runtime::registration_class_validate::ClassRegSnapshot,
    )>,
    /// Defaults of attributes that a block of a role body declared while the
    /// body ran for a class whose stand-in lacks them, for the composition to
    /// give to the class; `None` while no role body runs.
    pub(crate) nested_role_defaults:
        Option<Vec<super::registration_class_body_attr::NestedAttributeDefault>>,
    /// The qualified registry key most recently installed by
    /// `exec_register_role_op`. Consumed immediately by
    /// `PushLastRegisteredRole` for a named role declaration expression.
    pub(crate) last_registered_role_key: Option<String>,
    /// Attribute writes observed through an instance's shared cell while its
    /// BUILD phase runs, one frame per instance under construction (BUILD may
    /// itself construct objects, so the frames nest). A frame is keyed by the
    /// cell's address; `write_attr_cell_by_key` records into the matching frame.
    /// Raku applies a `has $.x = <default>` initializer *after* BUILD and only
    /// for attributes BUILD did not set, so this is what "BUILD set it" means
    /// (an explicit `$!x = Any` counts, exactly like rakudo's null check).
    /// Interior mutability: the write path takes `&self`.
    pub(crate) build_attr_writes: std::cell::RefCell<Vec<BuildWriteFrame>>,
    /// Attribute cells of the instances built before their user `POPULATE`
    /// runs (`build_through_user_populate`): `Mu.POPULATE` hands such an
    /// instance back unchanged, and builds any other receiver from its
    /// `%attrinit`.
    pub(crate) prebuilt_cells: Vec<usize>,
    /// The class whose body is currently being registered, set only while
    /// executing `BEGIN`/`EVAL` code inside a class body (see
    /// `register_class_decl`). Lets a `has`-attribute declaration that reaches
    /// the VM at runtime (`class Foo { BEGIN EVAL q[has $.x] }`) attach the
    /// attribute to the class still under construction rather than throwing
    /// `X::Attribute::NoPackage`.
    pub(crate) defining_class: Option<String>,
    /// The changes a `BEGIN` made to a class before its declaration ran, by
    /// class name (`open_class_changes`).
    pub(crate) open_class_changes:
        HashMap<String, Vec<(crate::runtime::open_class_changes::ClassChange, Vec<Value>)>>,
    /// The role-APPLICATION group id of the `but (R1, R2)` being composed (see
    /// `Interpreter::eval_does_values_list`). `None` outside one, so an
    /// ordinary single-role `but`/`does` mints its own group.
    pub(crate) open_role_group: Option<i64>,
    pub(crate) type_metadata: std::sync::Arc<HashMap<String, std::sync::Arc<ValueMap>>>,
    /// The declaration registry: classes, roles, enums, subsets, method
    /// tables -- world state, one per program, shared live by every thread
    /// (ADR-17216 §2.1-2.3). A spawn shares the slot; a read takes this
    /// thread's snapshot, a write publishes to every thread. Lock discipline:
    /// never hold a write guard across user-code re-entry.
    pub(crate) registry: super::world_cell::WorldCell<Registry>,
    /// The world registry generation [`Self::registry_write_gen`] was last
    /// reconciled with (`Interpreter::registry_write_generation`).
    pub(crate) registry_world_seen: std::sync::atomic::AtomicU64,
    /// This execution context's routine tables (ADR-17216 §3.2): lexical
    /// state, forked copy-on-write per spawn like the registry snapshot.
    pub(crate) routines: Arc<RwLock<Arc<super::routine_tables::RoutineTables>>>,
    /// Monotonic counter bumped on every `registry_mut()` acquisition, i.e. every
    /// time the declaration registry may have been mutated. Several resolution
    /// caches consult it to detect "did anything write the registry since I last
    /// checked". `AtomicU64` (not `Cell`) so `Interpreter` stays `Send`/`Sync` —
    /// `registry_mut()` takes `&self`.
    pub(crate) registry_write_gen: std::sync::atomic::AtomicU64,
    /// [`Self::registry_write_gen`] for what the registry alone answers: it
    /// moves with every registry write (here or published by another thread)
    /// but not with a routine-table write or swap, so a memo of class and
    /// method facts survives a call that installs another thread's routine
    /// tables for a closure (#14812). See
    /// `Interpreter::registry_decl_generation`.
    pub(crate) registry_decl_gen: std::sync::atomic::AtomicU64,
    /// The generations recent routine-table swaps assigned (#14812).
    pub(crate) swap_generations: super::routine_context::SwapGenerations,
    /// Per-`(class, attribute)` memo of `self_attr_type_constraint`, keyed by
    /// the same `registry_write_gen` (ADR-0121). See `vm_attr_type_constraint`.
    pub(crate) attr_type_constraint_cache: std::cell::RefCell<crate::vm::AttrTypeConstraintCache>,
    /// Which kinds of values typed scalar attributes take as they are.
    pub(crate) attr_store_admits: crate::vm::AttrStoreAdmits,
    /// Per-`(class, role)` memo of `class_does_role`, valid for one
    /// `registry_write_gen` (the answer reads the registry and the builtin
    /// catalog only). Its generation is `None` until first used.
    pub(crate) class_does_role_memo: std::cell::RefCell<ClassDoesRoleMemo>,
    /// Per-type memo of whether a `$` parameter of that user nominal type
    /// binds its value bare (`Interpreter::resolve_param_bind`), valid for
    /// one `registry_write_gen` like `class_does_role_memo`.
    pub(crate) nominal_bind_memo: std::cell::RefCell<NominalBindMemo>,
    /// Classes/roles hidden from package stash lookups (e.g. `Example2::.keys`).
    /// Populated when a `use X::Y` loads modules whose dependency chain neither
    /// declares a class matching the module name nor includes a `package X {}`
    /// declaration, hiding transitive dependencies from the namespace stash.
    pub(crate) package_stash_hidden: std::sync::Arc<HashSet<String>>,
    /// PredictiveIterator backing a `Seq.new(iterator)`, keyed by the
    /// sequence's identity (`SeqBody::identity`, the shared reification
    /// core's address — NOT one handle's `Arc`, so a retagged handle such as
    /// `.cache`'s List view or a `$`-store's `ItemSeq` still finds it).
    /// Kept off the scoped `env` so the association
    /// survives sub/block returns between Seq creation and `.tail`/`.Numeric`
    /// (an env-keyed side table was lost on scope exit).
    /// Each entry keeps a weak handle on the Seq's core: while it exists the
    /// core's allocation cannot be handed to a different `Seq`, so an entry
    /// never answers for a later sequence at the same address (#20061). An
    /// entry whose Seq is gone is dropped when the next one is recorded.
    pub(crate) predictive_seq_iters: HashMap<usize, PredictiveSeqIter>,
    /// What the innermost object being built has had checked.
    pub(crate) ctor_checks: Option<super::ctor_checks::CtorChecks>,
    /// Compiled bytecode for subset `where` predicates, keyed by subset name.
    /// A subset's predicate is a fixed `Expr`, so it is compiled once and reused
    /// across all type checks instead of recompiling + cloning the entire
    /// function/proto registry on every check (the old `eval_block_value` path).
    /// Cleared per-name on subset redeclaration; starts empty per thread (the
    /// cache is a pure recomputable optimization). See `type_matches_value`.
    pub(crate) subset_predicate_cache: HashMap<String, SubsetPredicateCompiled>,
    /// Runtime-generated names for inline object-hash key subsets such as
    /// `subset :: of Str where ...`. The declaration parser keeps those key
    /// constraints as source text, so materialize each one lazily on its first
    /// type check and reuse the registered predicate thereafter.
    pub(crate) inline_subset_constraints: HashMap<String, String>,
    /// Short type names a module imported for its OWN lexical scope, keyed by the
    /// module name and by every class/role that module declares:
    /// `{"Drv2" | "Drv2::Native" => {"THING2" => "Drv2::Native::THING2"}}`.
    ///
    /// A module body runs in the *caller's* env (`load_module` → `run_block`), so
    /// the `Package` aliases its own `use` statements install land in whatever
    /// frame triggered the load and die with it. That is invisible for a
    /// compile-time `use` at file scope (the alias outlives every later call),
    /// but a `require` executed inside a method frame loses them the moment the
    /// method returns — and the module's own methods then cannot resolve their
    /// own imported type names. Recording the aliases against the module makes
    /// the resolution lexical to the module instead of dynamic to the frame.
    /// Consulted by `package_type_alias` from `has_type` / `GetBareWord`.
    pub(crate) package_type_aliases: std::sync::Arc<PackageKeyed<String>>,
    /// Attribute `is default(...)` values, keyed by the twigil names a method
    /// body reads them by (`!x`, `.x`, `@!x`, ...), each with the class or
    /// role it was registered for: attributes of one name in two classes have
    /// nothing in common. A lexical's default is NOT here: it lives in the env
    /// under `MetaNs::VarDefault` (#10796).
    pub(crate) attr_var_defaults: rustc_hash::FxHashMap<String, Vec<(crate::symbol::Symbol, Value)>>,
    /// Bumped on every change to `attr_var_defaults`; see
    /// `Interpreter::attr_var_defaults_are_current`.
    pub(crate) attr_var_defaults_epoch: u64,
    /// `(owner class, receiver class)` -> the `(attr_var_defaults_epoch, method
    /// generation)` at which method dispatch last registered that pair's
    /// attribute defaults. See `Interpreter::attr_var_defaults_are_current`.
    pub(crate) attr_var_defaults_current:
        rustc_hash::FxHashMap<(crate::symbol::Symbol, crate::symbol::Symbol), (u64, u64)>,
    // Array/Hash element defaults are embedded in `ArrayData.default` /
    // `HashData.default`.
    // An object hash's key type (`%h{Str}`) is carried by `HashData::key_type`
    // on the value alone (#21148) — the process-global side table that used
    // to mirror it was retired with ADR-0042 slice 3, and its env-scoped
    // name-keyed lane with ADR-0097 slice 2.
    // Array/Hash/Set/Bag/Mix type metadata and object-hash original keys are
    // embedded in their backing data structs (ArrayData/HashData/SetData/
    // BagData/MixData) — no side tables.
    /// Type metadata for instance values keyed by stable instance id. Lifted
    /// behind `Arc<RwLock>` so the VM and Interpreter can reach it as peers and
    /// CP-3 can fold it by handle transfer rather than ownership reasoning. It
    /// is a *per-thread snapshot*, not live-shared (ADR-17216 §6 leaves open
    /// whether it is world state): `spawn_clone` shares the inner `Arc` (O(1); see the
    /// `registry` field's copy-on-write doc, docs/per-task-clone-slimming.md
    /// slice 4) into a fresh outer `Arc<RwLock<...>>`, so the lock never
    /// contends across threads and the first write on either side after a
    /// share pays the one deep clone via `Arc::make_mut`. Collapses to a plain
    /// VM field once the Interpreter execution path is removed (PLAN.md ④/⑤).
    pub(crate) instance_type_metadata: Arc<RwLock<Arc<HashMap<u64, ContainerTypeInfo>>>>,
    /// Roles whose `.new` is currently constructing through their pun. `.new` on
    /// a role composes it into a class of the same name and re-enters
    /// `dispatch_new` to run *that class's* constructor; the role name is pushed
    /// here for the duration so the re-entry takes the class path instead of
    /// recognising the name as a role again and looping.
    pub(crate) role_pun_construction: Vec<String>,
    /// Pending Proxy subclass attribute reference for writeback on mutating methods.
    /// Set when reading a Proxy subclass attribute; consumed by a subsequent
    /// .push/.pop etc. on THAT array: the third field is the address of the
    /// array data that was read, so an unrelated array's mutator never takes it.
    pub(crate) pending_proxy_subclass_attr: Option<(crate::value::ProxySubclassAttrs, String, usize)>,
    /// The type object of the DECLARE'd class whose registration is currently
    /// driving the user HOW protocol (`new_type` → `add_method`* → `compose`).
    /// A `callsame` from a user `new_type` override returns it as the base
    /// candidate — the native part of `new_type` (creating and registering the
    /// type) has already run by the time the user hook is called.
    pub(crate) pending_declare_new_type: Option<Value>,
    /// The classes whose registered methods are being handed to a user HOW's
    /// `add_method` right now (`declare_drive_how_protocol`): a method it adds
    /// again is the declared one, not a duplicate.
    pub(crate) classes_adding_declared_methods: Vec<Symbol>,
    /// Classes whose custom-HOW `compose` hook is currently running, before
    /// the native accessor-installation step it reaches via `callsame`
    /// (`methods_classhow_dispatch.rs`'s `"compose"` arm) has executed. Raku
    /// installs a public attribute's auto-generated reader into
    /// `.^method_table` as part of that native step, not at attribute
    /// declaration time — a custom `compose` override that inspects
    /// `type.^method_table` before calling `callsame` (AttrX::Lazy's
    /// `LazyAttributeContainerHOW.compose`) must see it still absent (#8836).
    /// `class_method_table`/`collect_class_methods` consult this set to hide
    /// a class's own auto-accessors while it is composing; the native
    /// `compose` arm removes the entry (the accessors are installed from
    /// then on, so a hook reading `.^method_table` after its `callsame`
    /// sees them, as in Rakudo), and the caller removes it once the hook
    /// call returns, whether it succeeded or not.
    pub(crate) classes_composing_accessors: HashSet<String>,
    /// While the `compose` hook of an attribute of a class runs: the class and
    /// its attributes that are not composed yet, whose accessors its methods
    /// do not show. Innermost class last. `Attribute.compose` takes the
    /// attribute it composes out.
    pub(crate) attributes_to_compose: Vec<(String, Vec<String>)>,
    /// The containers `Attribute.container` answered, one per attribute.
    pub(crate) attribute_containers: super::attribute_containers::AttributeContainers,
    /// Metamodel method fallbacks registered via `.^add_fallback(cond, calc)`:
    /// class_name -> list of (condition, calculator) code pairs. When a method
    /// is not found on a value of that class, each condition is called with
    /// `(invocant, method_name)`; the first that returns True has its calculator
    /// called with `(invocant, method_name)` to produce the method body, which is
    /// then invoked with the invocant.
    pub(crate) method_fallbacks: std::sync::Arc<HashMap<String, Vec<(Value, Value)>>>,
    /// Names suppressed by `anon class`. These bare words should error as undeclared.
    pub(crate) suppressed_names: std::sync::Arc<HashSet<String>>,
    /// Short names of types declared *inside a class body* (`class Outer { grammar
    /// Inner {...} }` records `Inner`). Unlike `suppressed_names` this set is never
    /// cleared: it records the fact that the short name belongs to some owner
    /// package, which stays true for the rest of the program even after another
    /// module registers an unrelated type of the same short name. It gates the
    /// owner-package-chain probe in `resolve_suppressed_type`, so a method body
    /// keeps seeing its own class's nested type (see `resolve_suppressed_type`).
    pub(crate) class_scoped_short_names: std::sync::Arc<HashSet<String>>,
    /// Types and packages declared inside a module or package block, by
    /// qualified name (`M::G`) -> storage name (`M::G`, or `M::G\0<id>` for a
    /// `my class`). The block binds the short name lexically, so its routines
    /// still read `G` as `M::G` after the block ended (#18481). Keyed by the
    /// qualified name, so a `class Other::G` declared outside `module Other`
    /// does not shadow an outer `G` there, as on rakudo.
    pub(crate) package_block_types: std::sync::Arc<HashMap<crate::symbol::Symbol, crate::symbol::Symbol>>,
    /// The short names of the types declared inside a lexical package
    /// (`my class Shelf { class Iterable { } }`). In that package such a name
    /// is the package's type, whatever type is registered under the plain
    /// name (#23902). Nearly every program has none.
    pub(crate) lexical_package_members: std::sync::Arc<HashSet<crate::symbol::Symbol>>,
    /// The core type names (`Failure`, `int8`) some import bound to a module's
    /// own type; see `Interpreter::note_imported_core_type_name`.
    pub(crate) imported_core_type_names: std::sync::Arc<HashSet<crate::symbol::Symbol>>,
    /// The native types' names that a `my subset` of the program declares. Only
    /// a type the compiler spelled `int8:_` means the subset: elsewhere the
    /// name is the native type (#24875).
    pub(crate) own_native_type_names: std::sync::Arc<HashSet<crate::symbol::Symbol>>,
    /// Keys of enums declared inside a class body whose body has exited with
    /// no outer binding of the same name (`class CC { enum E <bar> }`). A
    /// bareword `bar` that nothing else resolves is undeclared out there
    /// (rakudo: "Undeclared routine"), not the string "bar" (#11719). Only the
    /// bareword fallback reads it, so unlike `suppressed_names` it never hides
    /// a type of the same name (`enum F <array>` keeps `array[int]` working).
    pub(crate) class_body_enum_keys: std::sync::Arc<HashSet<String>>,
    /// Bare enum variant names poisoned by redeclaration from different enums.
    /// Maps bare name -> latest enum package name.
    pub(crate) poisoned_enum_aliases: std::sync::Arc<HashMap<String, String>>,
    /// The variants of each `our` enum installed ahead of the code that
    /// declares it, by `decl_id`: the declaration does not compute them again.
    pub(crate) enum_shell_values: std::sync::Arc<HashMap<u64, super::registration_sub::EnumShell>>,
    /// Per-scope stack of bare enum names introduced, for cleanup on scope exit.
    pub(crate) enum_scope_names: Vec<Vec<DeclaredEnumKey>>,
    /// Fully-qualified names of `my`-scoped types inside packages.
    /// These should NOT appear in the parent package's stash.
    pub(crate) my_scoped_package_items: std::sync::Arc<HashSet<String>>,
    /// The same for subs, which a type of the package may share its name with
    /// (`module M { sub O { }; class O { } }`).
    pub(crate) my_scoped_routines: std::sync::Arc<HashSet<String>>,
    /// Routines published by an explicit `our` declaration; wins over
    /// `my_scoped_routines` (see `mark_our_scoped_routine`).
    pub(crate) our_scoped_routines: std::sync::Arc<HashSet<String>>,
    /// Stack of lexically-scoped class names per block scope depth.
    /// When a block scope exits, classes registered in that scope get suppressed.
    pub(crate) lexical_class_scopes: Vec<Vec<String>>,
    /// Maps a lexical class's qualified name to the storage name a
    /// currently-open scope most recently registered it under, for stub ->
    /// full-definition continuation across two separate `decl_id`s (ADR-0047
    /// P1; see `lexical_class_pending_stub`'s doc comment).
    pub(crate) lexical_class_pending: std::collections::HashMap<String, String>,
    /// Per block-scope stack of the records added
    /// to `lexical_class_pending` while that scope was open. Released (not
    /// just popped) at `pop_lexical_class_scope` so the map can never answer a
    /// query with an entry from an already-exited scope.
    pub(crate) lexical_class_pending_scopes: Vec<Vec<PendingLexicalClass>>,
    /// Storage names of the `my class C { ... }` stubs an open scope executed
    /// whose full definition has not run yet. A re-executed scope (a role body
    /// run again for each composition, a loop body) finds its stub already
    /// completed in the registry, so `class_stubs` alone cannot say that the
    /// next same-named declaration completes it (see
    /// `lexical_class_pending_stub`).
    pub(crate) lexical_class_awaiting: HashSet<String>,
    /// Depth of the `CORE::`-pinned type checks in flight: while non-zero, a
    /// bare type name names the registered (outer) type and no `my` type, module
    /// alias or package-relative type of the same spelling may replace it.
    pub(crate) core_pin_depth: u32,
    /// Depth of the return-type checks in flight whose spec was resolved in
    /// the routine's own scope (ADR-21102): while non-zero, a bare type name
    /// is not re-aliased through a type capture or `my` type of the caller's
    /// env (#22631). Unlike [`Self::core_pin_depth`], a lexical type the
    /// routine's own scope declared (a module's `my class`) still matches.
    pub(crate) return_scope_pin_depth: u32,
    /// `role name -> (registry write generation, materialized value)` for
    /// [`Interpreter::materialize_default_parametric_role`]: a role whose type
    /// parameters all have defaults is bound to those defaults once per
    /// registry state, as rakudo puns it once, instead of on every `R.new` /
    /// `R.method` (Monad's `Monad::Maybe.some`, #17331).
    pub(crate) default_role_parametrizations: HashMap<crate::symbol::Symbol, (u64, Value)>,
    /// Metadata for custom types created by Metamodel::Primitives.create_type.
    pub(crate) custom_type_data: HashMap<u64, CustomTypeData>,
    /// Types whose finalization `Metamodel::Primitives.configure_destroy($type,
    /// 0)` turned off: their instances' `DESTROY` is not run.
    pub(crate) finalize_disabled: HashSet<crate::symbol::Symbol>,
    /// `configure_type_checking` on a declared class, keyed by class name.
    pub(crate) class_type_checks: HashMap<String, super::class_type_check::ClassTypeCheck>,
    /// Rebless mapping: instance_id -> new HOW value.
    /// Used by Metamodel::Primitives.rebless to track reblessed objects.
    pub(crate) rebless_map: HashMap<u64, Value>,
    /// Runtime-created mixin types (`C+{R}`), published process-wide so a
    /// thread that meets an object reblessed on another thread can compose
    /// the same type into its own registry (#11456). Shared by every fork, not
    /// snapshotted: see [`super::published_mixins`].
    pub(crate) published_mixins: Arc<super::published_mixins::PublishedMixins>,
    /// Types minted by `Metamodel::*HOW.new_type`, published process-wide
    /// once composed so a sibling thread that meets one can copy its registry
    /// entries in (#17697). Shared by every fork, not snapshotted: see
    /// [`super::published_minted_types`].
    pub(crate) published_minted_types: Arc<super::published_minted_types::PublishedMintedTypes>,
    /// This thread's names known not to be in `published_minted_types`.
    pub(crate) minted_type_misses: super::published_minted_types::MintedTypeMisses,
    /// Mixin types this thread is composing from a published recipe right
    /// now (`Interpreter::adopt_published_mixin`'s re-entry guard).
    pub(crate) adopting_mixins: Vec<String>,
    /// The serialization contexts the `nqp::` SC ops build (`nqp_ops_sc.rs`).
    pub(crate) sc: super::nqp_ops_sc::ScState,
    /// Names of classes the user declared with a `class`/`role`/`grammar`/`enum`
    /// statement (`register_class_decl`). For such a class the collected public-
    /// attribute list is authoritative: a `.name` accessor resolves ONLY for a
    /// declared public `has $.name`; an undeclared name (e.g. an unknown named arg
    /// `.new` accepted and stored) falls through to X::Method::NotFound (Rakudo:
    /// `class C {}; C.new(x=>3).x` dies). Native/built-in objects (Parameter,
    /// Signature, exception types, ...) are NOT here — their attributes live only
    /// in the stored map and are not collected — so the accessor fallback still
    /// reads them.
    pub(crate) user_declared_classes: super::user_declared_classes::UserDeclaredClasses,
    /// Whether the program declared a subset under a name the core scalar
    /// type check answers by itself (`subset Int of Any where ...`): that
    /// check then must not short-cut past the subset's `where` (#19013). Never
    /// reset; see [`Self::subsets_keep_core_names`].
    pub(crate) core_scalar_name_subset: bool,
    /// What a user `trait_mod:<is>` handler mixed in while it ran
    /// (ADR-21711 E4); see [`TraitWritebackCapture`](crate::runtime::trait_capture::TraitWritebackCapture).
    pub(crate) trait_capture: crate::runtime::trait_capture::TraitWritebackCapture,
    /// While `compose_role_on_value` mixes in a parametric role: the role
    /// candidates already resolved for its arguments. The mixin, its pun class
    /// and the pun's parent composition each resolve the same `R[args]`, and
    /// each resolution trial-binds every candidate's signature (`where`
    /// clauses included); one mixin resolves it once (#18003). `None` outside
    /// a mixin.
    pub(crate) role_mixin_resolutions: Option<RoleMixinResolutions>,
    /// Which methods a `.wrap` reaches, by receiver class and name.
    pub(crate) method_wrap_memo: std::cell::RefCell<super::method_wrap_reach::MethodWrapMemo>,
    /// Which receiver classes a user `^find_method` answers for.
    pub(crate) find_method_memo: std::cell::RefCell<super::find_method_intercept::FindMethodMemo>,
}

impl TypeState {
    /// Whether every subset declared so far leaves the core and native scalar
    /// type names (`Int`, `str`, `int32`, ...) meaning the core types, so a
    /// typed store may settle a constraint of such a name by the value's tag.
    // Cost: O(1).
    #[inline]
    pub(crate) fn subsets_keep_core_names(&self) -> bool {
        !self.core_scalar_name_subset
    }

    pub(crate) fn new() -> Self {
        Self {
            open_role_group: None,
            user_declared_classes: Default::default(),
            core_scalar_name_subset: false,
            trait_capture: Default::default(),
            role_mixin_resolutions: None,
            method_wrap_memo: Default::default(),
            find_method_memo: Default::default(),
            method_class_stack: Vec::new(),
            constructing_class: None,
            last_registered_class_key: None,
            deferred_trait_class_rollback: None,
            nested_role_defaults: None,
            last_registered_role_key: None,
            build_attr_writes: std::cell::RefCell::new(Vec::new()),
            prebuilt_cells: Vec::new(),
            defining_class: None,
            open_class_changes: HashMap::new(),
            type_metadata: Default::default(),
            registry: super::world_cell::WorldCell::from_arc(crate::runtime::runtime_init::shared_builtin_registry()),
            registry_world_seen: std::sync::atomic::AtomicU64::new(0),
            routines: Arc::new(RwLock::new(Arc::default())),
            registry_write_gen: Interpreter::fresh_registry_write_gen(),
            registry_decl_gen: Interpreter::fresh_registry_write_gen(),
            swap_generations: Default::default(),
            attr_store_admits: Default::default(),
            attr_type_constraint_cache: Default::default(),
            class_does_role_memo: Default::default(),
            nominal_bind_memo: Default::default(),
            package_stash_hidden: Default::default(),
            predictive_seq_iters: HashMap::new(),
            ctor_checks: None,
            subset_predicate_cache: HashMap::new(),
            inline_subset_constraints: HashMap::new(),
            package_type_aliases: std::sync::Arc::new(PackageKeyed::default()),
            attr_var_defaults: Default::default(),
            attr_var_defaults_epoch: 0,
            attr_var_defaults_current: Default::default(),
            instance_type_metadata: Arc::new(RwLock::new(Arc::new(HashMap::new()))),
            role_pun_construction: Vec::new(),
            pending_proxy_subclass_attr: None,
            pending_declare_new_type: None,
            classes_adding_declared_methods: Vec::new(),
            classes_composing_accessors: std::collections::HashSet::new(),
            attributes_to_compose: Vec::new(),
            class_headers: Vec::new(),
            attribute_containers: Default::default(),
            method_fallbacks: Default::default(),
            suppressed_names: Default::default(),
            class_scoped_short_names: Default::default(),
            package_block_types: Default::default(),
            lexical_package_members: Default::default(),
            imported_core_type_names: Default::default(),
            own_native_type_names: Default::default(),
            class_body_enum_keys: Default::default(),
            poisoned_enum_aliases: Default::default(),
            enum_shell_values: Default::default(),
            enum_scope_names: vec![Vec::new()],
            my_scoped_package_items: Default::default(),
            my_scoped_routines: Default::default(),
            our_scoped_routines: Default::default(),
            lexical_class_scopes: Vec::new(),
            lexical_class_pending: HashMap::new(),
            lexical_class_pending_scopes: Vec::new(),
            lexical_class_awaiting: HashSet::new(),
            core_pin_depth: 0,
            return_scope_pin_depth: 0,
            default_role_parametrizations: HashMap::new(),
            custom_type_data: HashMap::new(),
            finalize_disabled: HashSet::new(),
            class_type_checks: HashMap::new(),
            rebless_map: HashMap::new(),
            published_mixins: Default::default(),
            published_minted_types: Default::default(),
            minted_type_misses: Default::default(),
            adopting_mixins: Vec::new(),
            sc: super::nqp_ops_sc::ScState::new(),
        }
    }

    /// The spawned thread's copy: it sees the parent's declarations through
    /// copy-on-write snapshots of the registry and the type metadata, keeps
    /// the declared-name tables, and starts the in-flight declaration and
    /// construction state fresh.
    pub(crate) fn fork_for_thread(&self) -> Self {
        // Mid-materialization, the coherent tables from before it (#22503).
        // They are not the content the parent's generation names, so the
        // child starts at a fresh one.
        let (routines, mid_materialization) = {
            let guard = crate::runtime::routine_tables::RoutinesReadGuard::new(&self.routines);
            let published = guard.published_arc();
            let mid = !Arc::ptr_eq(&published, &guard.clone_arc());
            (published, mid)
        };
        Self {
            core_scalar_name_subset: self.core_scalar_name_subset,
            trait_capture: Default::default(),
            role_mixin_resolutions: None,
            method_wrap_memo: Default::default(),
            find_method_memo: Default::default(),
            open_role_group: None,
            method_class_stack: Vec::new(),
            constructing_class: None,
            last_registered_class_key: None,
            deferred_trait_class_rollback: None,
            nested_role_defaults: None,
            last_registered_role_key: None,
            build_attr_writes: std::cell::RefCell::new(Vec::new()),
            prebuilt_cells: Vec::new(),
            defining_class: None,
            open_class_changes: HashMap::new(),
            type_metadata: self.type_metadata.clone(),
            // The world registry is shared, never copied (ADR-17216 §2.1).
            registry: self.registry.share(),
            registry_world_seen: std::sync::atomic::AtomicU64::new(
                self.registry_world_seen
                    .load(std::sync::atomic::Ordering::Relaxed),
            ),
            routines: Arc::new(RwLock::new(routines)),
            // The snapshot is the parent's registry content, so the child
            // starts at the parent's generation: the memos the parent filled
            // in shared chunks are current for it (`registry_gen`).
            registry_write_gen: if mid_materialization {
                Interpreter::fresh_registry_write_gen()
            } else {
                std::sync::atomic::AtomicU64::new(
                    self.registry_write_gen
                        .load(std::sync::atomic::Ordering::Relaxed),
                )
            },
            registry_decl_gen: std::sync::atomic::AtomicU64::new(
                self.registry_decl_gen
                    .load(std::sync::atomic::Ordering::Relaxed),
            ),
            swap_generations: Default::default(),
            attr_store_admits: Default::default(),
            attr_type_constraint_cache: Default::default(),
            class_does_role_memo: Default::default(),
            nominal_bind_memo: Default::default(),
            package_stash_hidden: self.package_stash_hidden.clone(),
            predictive_seq_iters: self.predictive_seq_iters.clone(),
            ctor_checks: None,
            subset_predicate_cache: HashMap::new(),
            inline_subset_constraints: HashMap::new(),
            package_type_aliases: self.package_type_aliases.clone(),
            attr_var_defaults: self.attr_var_defaults.clone(),
            attr_var_defaults_epoch: self.attr_var_defaults_epoch,
            attr_var_defaults_current: Default::default(),
            // Per-thread snapshot (not a shared-handle clone), but an O(1) share
            // of the inner `Arc` (docs/per-task-clone-slimming.md slice 4): a
            // fresh outer `Arc<RwLock<...>>` keeps the child thread's instance
            // type metadata independent of the parent's (mirroring
            // `io_handles`/`current_package`), while the deep clone itself is
            // deferred until either side's first write (`Arc::make_mut` in
            // `register_container_type_metadata`).
            instance_type_metadata: Arc::new(RwLock::new(Arc::clone(
                &self.instance_type_metadata.read().unwrap(),
            ))),
            role_pun_construction: Vec::new(),
            pending_proxy_subclass_attr: None,
            pending_declare_new_type: None,
            classes_adding_declared_methods: Vec::new(),
            classes_composing_accessors: std::collections::HashSet::new(),
            attributes_to_compose: Vec::new(),
            class_headers: Vec::new(),
            attribute_containers: Default::default(),
            method_fallbacks: self.method_fallbacks.clone(),
            suppressed_names: self.suppressed_names.clone(),
            class_scoped_short_names: self.class_scoped_short_names.clone(),
            package_block_types: self.package_block_types.clone(),
            lexical_package_members: self.lexical_package_members.clone(),
            imported_core_type_names: self.imported_core_type_names.clone(),
            own_native_type_names: self.own_native_type_names.clone(),
            class_body_enum_keys: self.class_body_enum_keys.clone(),
            poisoned_enum_aliases: self.poisoned_enum_aliases.clone(),
            enum_shell_values: self.enum_shell_values.clone(),
            enum_scope_names: self.enum_scope_names.clone(),
            my_scoped_package_items: self.my_scoped_package_items.clone(),
            my_scoped_routines: self.my_scoped_routines.clone(),
            our_scoped_routines: self.our_scoped_routines.clone(),
            lexical_class_scopes: self.lexical_class_scopes.clone(),
            lexical_class_pending: self.lexical_class_pending.clone(),
            lexical_class_pending_scopes: self.lexical_class_pending_scopes.clone(),
            lexical_class_awaiting: self.lexical_class_awaiting.clone(),
            core_pin_depth: 0,
            return_scope_pin_depth: 0,
            default_role_parametrizations: HashMap::new(),
            custom_type_data: self.custom_type_data.clone(),
            finalize_disabled: self.finalize_disabled.clone(),
            class_type_checks: self.class_type_checks.clone(),
            rebless_map: self.rebless_map.clone(),
            published_mixins: Arc::clone(&self.published_mixins),
            published_minted_types: {
                self.published_minted_types.note_fork();
                Arc::clone(&self.published_minted_types)
            },
            minted_type_misses: Default::default(),
            adopting_mixins: Vec::new(),
            sc: self.sc.fork_for_thread(),
            user_declared_classes: self.user_declared_classes.share(),
        }
    }
}
