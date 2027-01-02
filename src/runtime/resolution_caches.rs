//! The `caches` subsystem of ADR-10779: resolution memos, method/multi
//! caches, call-lane tables and compile caches. Everything here is derived
//! state -- it can be dropped and rebuilt from the registry and the compiled
//! code at any time -- so a spawned thread starts with all of it empty.

use super::*;

/// `private_resolve_cache`'s key: (receiver class, `!name`, argument type keys).
pub(crate) type PrivateResolveKey = (Symbol, Symbol, Vec<Symbol>);
/// `private_resolve_cache`'s entry: the winning (owner, candidate), if any.
pub(crate) type PrivateResolved = Option<(Symbol, Arc<MethodDef>)>;

/// A `(class, method)` deferral expansion shared between callers.
pub(crate) type SharedDeferralExpansion =
    std::sync::Arc<Vec<(Symbol, std::sync::Arc<super::MethodDef>)>>;

/// `multi_light_cache`'s entry: a type-deterministic multi call's winning
/// candidate and the compiled body the positional light path runs for it
/// (its `compiled_fns` key, re-validated by fingerprint on every hit).
#[derive(Clone)]
pub(crate) struct MultiLightWinner {
    pub(crate) def: Arc<FunctionDef>,
    pub(crate) key: Symbol,
    pub(crate) fingerprint: u64,
    /// The winner's own compiled body, for a candidate the caller's
    /// `compiled_fns` does not hold (a mainline multi resolved through the
    /// registry, #22600). `None` = look `key` up in the caller's table.
    pub(crate) body: Option<Arc<CompiledFunction>>,
    /// The `{*}` proto the winner was resolved through, which a lexical scope
    /// can shadow without moving the family's generation: a hit is served
    /// only while the same proto is the visible one, and its value gate
    /// holds (#22600).
    pub(crate) proto: Option<Arc<ProtoGuard>>,
    /// The compilation unit of the call that recorded it. The key names a
    /// package, which several units can share, each with a family of its own
    /// under the name; an owned winner serves only calls from this one.
    pub(crate) caller_unit: Symbol,
}

/// A `{*}` proto a cached multi winner was resolved through: the proto that
/// must still be the visible one, and, when the proto's own parameters read a
/// value (`UInt:D $k`), the checks its signature gate runs per call.
pub(crate) struct ProtoGuard {
    pub(crate) proto: Arc<FunctionDef>,
    pub(crate) gate: Option<crate::runtime::multi_dispatch_program::ProtoGate>,
}

/// `multi_plan_light_cache`'s entry: a value-dependent multi family's keyed
/// dispatch plan, whose stage program picks the winner per call, and the
/// compiled body of each candidate it can pick (`vm_multi_plan_light_call.rs`).
pub(crate) struct MultiPlanLight {
    pub(crate) plan_key: crate::runtime::multi_dispatch_plan::BareMultiPlanKey,
    pub(crate) plan: Arc<crate::runtime::multi_dispatch_plan::BareMultiPlan>,
    /// One per candidate the stage program can pick, so a winner it picks
    /// always has its body here.
    pub(crate) winners: Vec<MultiLightWinner>,
    /// The proto the family's calls go through, as on [`MultiLightWinner`].
    pub(crate) proto: Option<Arc<ProtoGuard>>,
}

/// A candidate's shared parameter list (`MethodDef::param_defs`).
pub(crate) type SharedParams =std::sync::Arc<Vec<crate::ast::ParamDef>>;

/// How the registry and core tables classify a type name for the memo.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum NominalAdmission {
    /// The memo does not apply to the name.
    Refused,
    /// A class or role the registry holds under exactly this name, so
    /// `has_type_direct` is true for it.
    Registered,
    /// A core role, catalog class or metamodel name the registry does not
    /// hold.
    Core,
}

/// The memo's entry for one spelling: its admission and the symbol of the
/// name with any admitted `:D` removed.
pub(crate) type NominalAdmissionEntry = (NominalAdmission, Symbol);

/// Which check a memo entry answers: `~~` (`type_object_accepts_resolved`) or a
/// declared-type check (`type_matches_value`), which differ on the edges
/// (smileys, enums, `Any`).
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum MemoCheck {
    Accepts,
    Matches,
    /// `Accepts` for a built-in scalar receiver, keyed by its built-in type
    /// (#17876).
    ScalarAccepts,
    /// A `ScalarAccepts` answer the `~~` type lane may give before the
    /// smartmatch protocol runs: the type is not a class or role the program
    /// registered, so no user `ACCEPTS` answers first (#17876).
    ScalarSmartmatch,
    /// `Matches` (a parameter, return or assignment type check) for a plain
    /// built-in `List`, `Array` or `Hash`, keyed by its built-in kind
    /// (`builtin_container_kind`): an `@items` parameter asks `Positional`
    /// and `PositionalBindFailover` of every Array it binds.
    ContainerMatches,
    /// Whether an instance of a user class matches the core `Any` (its MRO
    /// reaches `Any`, i.e. it is not declared `is Mu`), keyed by its class
    /// (#12875).
    CoreAny,
    /// Whether a type object matches the core `Any`, keyed by the type's
    /// storage name (an untyped parameter handed `Any`, a class: #17376).
    CoreAnyTypeObject,
    /// `Matches` for the type object of a registered or core nominal type,
    /// keyed by the type's name (`my P @a = P xx 3` checks each element).
    TypeObjectMatches,
    /// An `Accepts` answer for an instance that the `~~` type lane may give
    /// before the smartmatch protocol runs (`instance_smartmatch_memo`).
    InstanceSmartmatch,
    /// `Accepts` for the type object of a registered or core nominal type
    /// (`$type ~~ Positional`, `nqp::istype_nd` of an unset attribute), keyed
    /// by the type's name (#15688).
    TypeObjectAccepts,
    /// A `TypeObjectAccepts` answer the `~~` type lane may give up front, as
    /// `InstanceSmartmatch`.
    TypeObjectSmartmatch,
}

/// `caches.class_straight_front`'s key: class, method, whether the receiver
/// is defined, and the arguments' type keys.
pub(crate) type ClassStraightKey = (Symbol, Symbol, bool, Vec<Symbol>);

/// `caches.class_straight_front`'s value: the registry write generation the
/// verdict was decided under, and the winner the lane runs (`None`: the
/// general funnel takes the call).
pub(crate) type ClassStraightVerdict = (u64, Option<std::sync::Arc<crate::runtime::MethodDef>>);

/// `caches.proto_method_lookup`'s value: the registry write generation, and
/// the owner and body of the proto found (`None`: no proto of the name).
pub(crate) type ProtoMethodFound = (
    u64,
    Option<(Symbol, std::sync::Arc<crate::runtime::FunctionDef>)>,
);

/// One `accessor_elem_constraint` entry: the registry write generation and
/// the package type-alias count it was resolved under, and the answer.
pub(crate) type AccessorElemEntry = (u64, usize, Option<Option<String>>);

/// The wrap probe memo's key: `plain_fn_resolve_memo`'s key plus the
/// innermost frame's package and the executing units, which the
/// compunit-private lookups also read (#22667).
pub(crate) type WrapProbeKey =
    (plain_fn_resolve_memo::PlainFnResolveKey, Option<Symbol>, (Symbol, Symbol));

#[derive(Default)]
pub(crate) struct ResolutionCaches {
    /// The compiled `Sub` of each setting routine a program took as `&NAME`
    /// (`setting_subs`, ADR-20164), by name.
    pub(super) setting_subs: HashMap<String, Value>,
    /// The setting routines whose row is being compiled right now. A row's
    /// own `&NAME` (a lexical proto's dispatcher) must resolve lexically, not
    /// compile the row again (#20221).
    pub(super) setting_subs_compiling: std::collections::HashSet<String>,
    /// The type object a `C[T]` type constraint stands for when `C` declares
    /// its own `method ^parameterize`, keyed by the constraint's spelling
    /// (`types::meta_parameterized`). Rakudo evaluates such a constraint once,
    /// at compile time; this keeps a parameter check from calling the
    /// meta-method on every call.
    pub(crate) meta_parameterized_types: HashMap<String, Value>,
    /// The same answers for a one-argument `C[T]` keyed by the two type
    /// names, so a run-time `CArray[num64]` builds no string key.
    pub(crate) meta_parameterized_by_sym:
        rustc_hash::FxHashMap<(crate::symbol::Symbol, crate::symbol::Symbol), Value>,
    /// `Interpreter::typed_carray_role`'s answers per (class, method), each
    /// with the registry write generation it was read under.
    pub(crate) typed_carray_roles: rustc_hash::FxHashMap<
        (crate::symbol::Symbol, crate::symbol::Symbol),
        (u64, Option<crate::runtime::nativecall_intrinsic::TypedCArrayRole>),
    >,
    /// The names `Interpreter::names_no_type` found no type of, each with the
    /// registry write generation and the packages it was asked under.
    pub(crate) names_of_no_type: rustc_hash::FxHashMap<
        crate::symbol::Symbol,
        (u64, crate::value::SiteContext),
    >,
    /// The `is native` routines call sites reached (`vm_native_routine_site`).
    pub(crate) native_routine_targets: crate::vm::vm_native_routine_site::NativeRoutineTargets,
    /// `Interpreter::carray_elems_is_pinned`'s answers per receiver class
    /// (ADR-22471 amendment 2, D7), each with its registry write generation.
    pub(crate) carray_elems_pinned:
        rustc_hash::FxHashMap<crate::symbol::Symbol, (u64, bool)>,
    /// See `CarrierCompileCache`: reuses `eval_block_value_inner`'s carrier
    /// compile across repeated calls to the same `SubData` id instead of
    /// recompiling its AST every time. Opt-in per call site via
    /// `eval_block_value_cached`/`eval_test_block_value`'s `cache_id`
    /// parameter — starts empty per thread (pure recomputable optimization).
    pub(super) carrier_compile_cache: CarrierCompileCache,
    /// Parsed `s///` / `S///` replacement plans, keyed by the replacement's
    /// source text (see `vm::vm_subst_repl`). The replacement is a `qq` quote,
    /// so it is parsed with the real interpolation grammar; caching keeps a
    /// `:g` substitution from re-parsing it per match and gives the dynamic
    /// plan a stable carrier-compile-cache id. (An assignment-form RHS is a
    /// compiled thunk closure and never reaches this cache.)
    pub(crate) subst_repl_plans: HashMap<String, crate::vm::vm_subst_repl::SubstReplPlan>,
    /// The map/grep/`.first` inline-loop fast paths (`resolution_map_grep.rs`)
    /// compile the callback block once per `.map()`/`.grep()`/`.first()` CALL
    /// and then run every item through the same compiled bytecode via
    /// `run_reuse` -- cheap when one call processes many items, but a block
    /// literal declared *inside* a loop (`for @blocks { @xs.map({ ... }) }`,
    /// the shape `Digest::RIPEMD` hits once per compression round) is a fresh
    /// `SubData` on every outer iteration, so the naive path recompiles its
    /// AST from scratch every time even though the block's own source never
    /// changes. `data.compiled_code` is already an `Arc<CompiledCode>` shared
    /// across every instantiation of the same source closure literal (see
    /// `vm_register_ops::resolve_closure_code` -- it is pulled from the
    /// enclosing scope's `closure_compiled_codes`, baked once at that
    /// enclosing scope's own compile time), so its pointer identity is a
    /// free cache key for this fast path's own (differently-shaped,
    /// tail-normalized) compile. `MapGrepCacheKey` HOLDS a clone of that
    /// `Arc` (not just its address) so the key stays alive for as long as the
    /// cache entry does — a bare `usize` pointer would go unsound the moment
    /// the *original* Arc (e.g. one built fresh per call by a dynamic
    /// `EVAL`/RakuAST closure, never otherwise retained) is dropped and its
    /// address reused by an unrelated later `CompiledCode` allocation, which
    /// would then collide with a stale cache entry
    /// (`t/rakuast-eval-block-arg.t`'s chained `.map().grep()` on one line
    /// caught this during development). Keyed additionally on
    /// `lexically_in_routine` since that is the only other compiler input
    /// drawn from ambient state here. Starts empty per thread (pure
    /// recomputable optimization).
    pub(super) map_grep_compile_cache:
        HashMap<MapGrepCacheKey, (std::sync::Arc<CompiledCode>, std::sync::Arc<CompiledFns>)>,
    pub(super) private_zeroarg_method_cache: HashMap<(String, String), Option<(String, MethodDef)>>,
    /// The routine name whose call the native arm of
    /// `dispatch_func_call_inner` answered last, read and cleared by the
    /// general `CallFunc` path to remember its site's route
    /// (`vm_native_call_site`, #18028). Only a hint: the remembered route is
    /// re-validated on every hit.
    pub(crate) native_arm_answered: Option<crate::symbol::Symbol>,
    /// The shapeless method-table lane's verdicts (`vm_shapeless_site_lane`):
    /// the row (or a remembered miss) answering a zero-argument built-in
    /// method on a receiver with no dispatch shape, keyed by the receiver's
    /// type, whether it is the type object, and the method, for one registry
    /// write generation. Starts empty per thread (a pure recomputable memo).
    pub(crate) shapeless_site_lane: rustc_hash::FxHashMap<
        (Symbol, bool, Symbol),
        (u64, Option<crate::builtins::method_table::RowId>),
    >,
    /// The cursor-Match lane's verdicts (`vm_cursor_match_lane`): whether a
    /// grammar cursor of the keyed grammar class may take the `Match` rows
    /// for the keyed method (no user method of that name in the grammar's
    /// MRO, no `augment`), for one registry write generation. Starts empty
    /// per thread (a pure recomputable memo).
    pub(crate) cursor_match_site_lane: rustc_hash::FxHashMap<(Symbol, Symbol), (u64, bool)>,
    /// Per-package memo of the table `establish_grammar_dynamic_vars` computes,
    /// keyed by the `TOKEN_DEFS_GEN` generation it was computed under. A grammar's
    /// `.parse`/subparse is re-entered many times against a stable token registry
    /// (e.g. once per backtrack attempt of an enclosing `<?{ }>` code assertion —
    /// see #8510), so recomputing the full MRO+registry scan on every call is pure
    /// waste once no new token has been registered since. Invalidated wholesale
    /// (by generation mismatch) rather than per-package, since a new token
    /// registration is rare and global.
    pub(super) grammar_dynvar_decls_cache: HashMap<String, (u64, crate::runtime::regex_grammar_state::RuleDynvarDecls)>,
    /// `(grammar, rule) -> the file the rule was declared in`
    /// (`Interpreter::rule_def_file_cached`), keyed by the `TOKEN_DEFS_GEN`
    /// generation it was computed under, like the table above.
    pub(crate) rule_def_file_cache: HashMap<(Symbol, Symbol), (u64, Option<Symbol>)>,
    pub(crate) otf_compile_cache: HashMap<u64, Arc<CompiledFunction>>,
    #[allow(clippy::type_complexity)]
    /// Keyed by `(callee name, callsite package, arity, argument type names)`.
    /// The package is part of the key because `resolve_function_with_types` is
    /// package-sensitive: `PkgA::which` and `PkgB::which` are different
    /// routines reached by the same bare name, and a package-blind key let
    /// whichever package called first answer for both.
    /// The type names are `&'static str` (that is what `value_type_name`
    /// returns), so building a probe key costs one `Vec` and no `String` — this
    /// key is rebuilt on every call that reaches `find_compiled_function`.
    pub(crate) fn_resolve_cache:
        GenCache<(Symbol, Symbol, usize, Vec<&'static str>), (Symbol, u64, String)>,
    /// Memo for the argument-independent plain-routine tail of
    /// `resolve_function_with_types` (#9081); see `plain_fn_resolve_memo.rs`.
    pub(crate) plain_fn_resolve_memo:
        GenCache<plain_fn_resolve_memo::PlainFnResolveKey, Arc<FunctionDef>>,
    /// The routine a bare-name call reaches, as `resolve_function` answered
    /// the wrap probe (`Interpreter::wrapped_sub_for_call_mut`), under
    /// [`WrapProbeKey`] and only when that key decides the answer (#22667).
    pub(crate) wrap_probe_def_memo: GenCache<WrapProbeKey, Arc<FunctionDef>>,
    /// The version stamp of the registry functions map every generation-tagged
    /// memo above is read and written under: a mirror of
    /// `Registry::functions_version()`, refreshed by
    /// [`Interpreter::invalidate_fn_resolution_for_keys`] and its wholesale
    /// sibling. It is a *name for the map's content*, not a step counter, so it
    /// goes back to its previous value when a scope restore puts a previous map
    /// back — which is what lets a memo outlive the excursion that a
    /// routine-local `my sub` makes of every call (#8314).
    pub(crate) fn_resolve_gen: u64,
    /// The generation of the shared `.wrap` tables (`DispatchState::wraps`)
    /// this thread's resolution memos were filled under. A wrap or unwrap on
    /// any thread moves it; a call op that sees it moved drops the memos
    /// (`Interpreter::sync_world_wraps`), so a warm call site cannot keep
    /// running a routine another thread wrapped (ADR-17216 §2.3).
    pub(crate) wraps_gen_seen: u64,
    /// Memo of the declared-type conformance relation multi ranking asks for
    /// (`Interpreter::nominal_type_conforms`); see `type_conformance`.
    pub(crate) type_conformance: crate::runtime::type_conformance::ConformanceCache,
    /// Memo for the compiled-key probe chain of a `multi` name
    /// (`find_compiled_function_inner`). `fn_resolve_cache` above deliberately
    /// withholds itself from a multi, because its key cannot tell two calls
    /// apart that share a type signature but pick different candidates — so
    /// every multi call re-ran ~15 `format!`ed key probes against
    /// `compiled_fns`, which for the common shape (the winning candidate is not
    /// in the caller's table) all fail. Keying on the *resolved winner's*
    /// fingerprint sidesteps that: the resolution itself is the sound part, and
    /// the probe outcome is a pure function of this key. Unlike
    /// `fn_resolve_cache` this memo also stores the NEGATIVE answer, which is
    /// the whole point (#7573). Retired with `fn_resolve_cache` by
    /// `fn_resolve_gen`, per entry.
    pub(crate) multi_compiled_key_cache: GenCache<MultiCompiledKey, Option<Symbol>>,
    /// Memo for [`Interpreter::has_multi_candidates`], same key shape as
    /// `has_proto_cache` — `(current_package, innermost lexical_package,
    /// name)` — guarded by `fn_resolve_gen`. Keying on the bare name alone
    /// let a query from one package's context answer for every other
    /// package's: `Config::TOML::Dumper`'s own `multi sub to-toml(Str:D $s)`
    /// registers under `Foo::Dumper::to-toml/…`, invisible from `GLOBAL`, so
    /// the first (correctly negative) `GLOBAL`-context probe cached "false"
    /// for the bare name `to-toml` — then every later probe from *inside*
    /// `Foo::Dumper` reused that stale "false" and let the VM's type-blind
    /// positional light-call cache treat a genuine multi as a monomorphic
    /// function, caching whichever candidate resolved first and reusing it
    /// for every argument type thereafter (#7539).
    pub(crate) multi_candidates_cache: FamilyGenCache<(Symbol, Option<Symbol>, Symbol), bool>,
    /// Memo for [`Interpreter::has_proto`], keyed by the full bare-name lookup
    /// context `(current_package, innermost lexical_package, name)` — the
    /// exact inputs `bare_name_packages()` derives the search list from — so
    /// a hit can never answer for the wrong package scope. Invalidated by
    /// `Registry::proto_generation()` (bumped on every `proto_subs`
    /// mutation; the field is private so a bump can't be missed). This probe
    /// used to run 3+ times per `CallFunc` dispatch, each walk paying a
    /// `Vec<String>` + two `format!`s per candidate package.
    pub(crate) has_proto_cache: rustc_hash::FxHashMap<(Symbol, Option<Symbol>, Symbol), bool>,
    pub(crate) has_proto_cache_gen: u64,
    /// Memo for [`Interpreter::has_declared_function`], same key shape as
    /// `has_proto_cache`; guarded by `fn_resolve_gen` like
    /// `multi_candidates_cache` (the `functions` map is what it reads).
    pub(crate) declared_fn_cache: GenCache<(Symbol, Option<Symbol>, Symbol), bool>,
    /// Memo for [`Interpreter::has_multi_function`], same key shape as
    /// `has_proto_cache`; guarded by `fn_resolve_gen`. The uncached probe
    /// scans EVERY registry function key with a `String` resolve per key,
    /// per call.
    pub(crate) multi_fn_cache: GenCache<(Symbol, Option<Symbol>, Symbol), bool>,
    /// Memo for [`Interpreter::bare_name_packages_syms`], keyed by the only two
    /// inputs that list is derived from: the current package and the innermost
    /// routine frame's lexical package.
    ///
    /// The derivation is a pure string walk (split the mangled sub/closure
    /// scope at `::&`, then peel `::` segments outwards), so the memo needs no
    /// invalidation at all — nothing but that pair can change the answer. It is
    /// worth memoizing because the walk allocates a `Vec<String>` plus a
    /// `String` per enclosing package and runs several times per dispatch:
    /// [`Interpreter::has_multi_candidates`], [`Interpreter::has_multi_function`],
    /// [`Interpreter::has_proto`], the candidate gather and
    /// `find_compiled_function_inner`'s probe chain each ask for it
    /// ([#8300](https://github.com/tokuhirom/mutsu/issues/8300)).
    ///
    /// Interior-mutable (and in its own `Box`ed allocation, for the same
    /// aliasing reason as [`LexicalState::readonly_vars`](crate::runtime::lexical_state::LexicalState::readonly_vars)) because the callers
    /// hold `&self`: the package itself lives behind an `RwLock` precisely so
    /// a temporary switch does not need `&mut self`.
    ///
    /// Having no invalidation, it is never pruned — which is fine because both
    /// key components are drawn from the program's *static* structure, not from
    /// its execution. A package name is a declared package, a `Pkg::&name/2`
    /// routine scope is a declared routine, and a `__state_<pkg>::<name>@<ip>`
    /// scope is a compiled instruction address. So the table is bounded by
    /// program size, like the registry itself, and cannot grow with iteration
    /// count.
    pub(crate) bare_name_packages_memo: BareNamePackagesMemo,
    /// Memo of `resolve_all_multi_candidates_indexed` -- the FULL candidate
    /// list a multi dispatch frame carries for `callsame`/`nextsame` -- keyed by
    /// `(name, current package, frame lexical package)`, the three inputs the
    /// gather reads besides the registry (`bare_name_packages`, the proto
    /// owner). Dropped wholesale when either registry generation it depends on
    /// moves: `fn_resolve_gen` (every function registration/removal) or the
    /// registry's `proto_gen`. Without it every call of a `multi` re-ran the
    /// gather -- package list, prefix strings, key filter, specificity sort --
    /// to rebuild a list that had not changed since the previous call.
    pub(crate) multi_dispatch_candidates_memo: MultiDispatchCandidatesMemo,
    /// `(fn_resolve_gen, proto_gen)` the memo above was filled under.
    pub(crate) multi_dispatch_candidates_memo_gen: (u64, u64),
    /// Memo of a trivial proto's winning candidate
    /// (`resolve_proto_candidate_with_types`), keyed like
    /// [`Self::multi_dispatch_candidates_memo`] plus the argument type keys.
    /// Dropped wholesale when `(fn_resolve_gen, proto_gen)` moves, never
    /// revived by a recurring generation: a block-scoped `proto` leaves the
    /// family generations as they were, so only an exact match is sound.
    pub(crate) proto_winner_memo: crate::runtime::ProtoWinnerMemo,
    /// `(fn_resolve_gen, proto_gen)` the memo above was filled under.
    pub(crate) proto_winner_memo_gen: (u64, u64),
    /// Memo of [`crate::runtime::Interpreter::scoped_family_visible`]: whether a
    /// compunit-scoped family has a candidate the running code can see, keyed
    /// by the bare-name context and the units that decide visibility, and
    /// dropped wholesale when `(fn_resolve_gen, proto_gen)` moves.
    pub(crate) scoped_visible_memo: crate::runtime::ScopedVisibleMemo,
    /// `(fn_resolve_gen, proto_gen)` the memo above was filled under.
    pub(crate) scoped_visible_memo_gen: (u64, u64),
    /// The bare-name `proto` lookups (`has_proto`, the trivial-proto
    /// resolution) per search context and deciding units, under the registry
    /// write generation (`runtime/proto_resolve_memo.rs`).
    pub(crate) proto_resolve_memo: crate::runtime::ProtoResolveMemo,
    /// Keyed by `(callee name, callsite package)` for the same reason as
    /// [`Self::pos_light_call_cache`] below.
    ///
    /// All three name-keyed call caches (this one, `pos_light_call_cache` and
    /// `otf_call_cache`) tag each entry with the `fn_resolve_gen` it was
    /// resolved under instead of being emptied whenever that generation
    /// moves. A routine that declares an inner `my sub` moves it on entry and
    /// moves it back on exit, so the table-wide clear discarded every cached
    /// call target in the program twice per call of that routine, and the next
    /// call of every routine paid the full resolve (#9073).
    pub(crate) light_call_cache: GenCache<(Symbol, Symbol), (Symbol, u64)>,
    /// Keyed by `(callee name, callsite package)`: the same bare name means
    /// different routines in two packages (`PkgA::which` vs `PkgB::which`), and
    /// a name-only key made whichever package called first answer for both.
    pub(crate) pos_light_call_cache: GenCache<(Symbol, Symbol), PosLightTarget>,
    /// Whether a built-in function's name is hidden by no routine for a call
    /// from this package (`vm_spec_sub_call`).
    pub(crate) spec_builtin_names: GenCache<(Symbol, Symbol), bool>,
    /// Whether a qualified name, asked about in this package, executing unit
    /// and current unit, is visible there whatever the variables in scope are
    /// (`qualified_visibility_memo`).
    pub(crate) visible_qualified_names: GenCache<(Symbol, Symbol, Symbol, Symbol), bool>,
    /// The specializing tier's entry of each settled sub, by the address of
    /// its code, under the registry write generation (`vm_spec_sub`).
    pub(crate) spec_subs: GenCache<usize, std::sync::Arc<crate::vm::SubSpec>>,
    /// The `fn_resolve_gen` the current [`Interpreter::pos_light_ic_epoch`] was
    /// issued under. The direct-mapped `call_ic` slots carry no generation of
    /// their own, so a generation change retires them all by bumping the epoch
    /// — cheap, and the name-keyed entries above survive it and refill them.
    pub(crate) pos_light_call_cache_gen: u64,
    pub(crate) method_resolve_cache:
        rustc_hash::FxHashMap<(Symbol, Symbol), crate::vm::MethodResolveEntry>,
    /// ADR-0019 E3: the generation-keyed resolved-sequence cache (design
    /// decision 5, adr0019-e2-e4-resolver-core (#7540)). Caches the
    /// ordered candidate universe for `(receiver TypeId, method, call shape)`
    /// — not a resolved winner, so unlike `multi_resolve_cache` an ambiguous
    /// per-call ranking never disqualifies an entry from being cached; ranking
    /// against fresh call args happens every time from the cached candidates.
    /// Cleared with the other method caches on any registry generation change
    /// ([`refresh_method_caches_for_generation`](crate::runtime::Interpreter::refresh_method_caches_for_generation)).
    pub(crate) resolved_seq_cache: rustc_hash::FxHashMap<
        (crate::type_id::TypeId, Symbol),
        Arc<resolution_sequence::ResolvedSequence>,
    >,
    /// Registry method generation observed when the method caches were last valid.
    pub(crate) method_cache_generation: u64,
    #[allow(clippy::type_complexity)]
    pub(crate) last_method_resolve: Option<(Symbol, Symbol, Symbol, Arc<MethodDef>)>,
    pub(crate) fast_method_cache:
        rustc_hash::FxHashMap<(Symbol, Symbol), crate::vm::FastMethodCacheEntry>,
    /// #8880: `(receiver class, method name, argument type keys)` triples
    /// whose `CallMethodMut` dispatch has been observed to walk the entire
    /// pre-dispatch probe chain without a single probe claiming the call, so
    /// the chain can be skipped. Written only from the dispatch tail that
    /// proves it, and cleared with the other method caches on a registry
    /// generation change. See `vm_call_method_plain_lane`.
    pub(crate) plain_method_lane: rustc_hash::FxHashSet<PlainMethodLaneKey>,
    /// The key the *current* `CallMethodMut` dispatch may install into
    /// [`Self::plain_method_lane`]. Set (or cleared) by that opcode's
    /// gate on every dispatch, so it always describes the innermost one.
    pub(crate) plain_method_lane_candidate: Option<PlainMethodLaneKey>,
    /// ADR-15737 D1: per lane key, the replayable outcome of its dispatch
    /// tail (`None`: found unplannable), valid for the registry write
    /// generation in [`Self::method_call_plans_generation`]. See
    /// `vm_method_call_plan`.
    pub(crate) method_call_plans: rustc_hash::FxHashMap<
        PlainMethodLaneKey,
        Option<Arc<crate::vm::vm_method_call_plan::MethodCallPlan>>,
    >,
    pub(crate) method_call_plans_generation: u64,
    /// What the Method objects called last stand for
    /// (`vm_method_object_lane`).
    pub(crate) method_object_targets: crate::vm::vm_method_object_lane::MethodObjectTargets,
    /// ADR-12875 D4: per deferred call into a candidate (`callsame` and
    /// friends), the plan of the candidate's frame (`None`: unplannable),
    /// valid for the registry write generation in
    /// [`Self::deferred_call_plans_generation`]. See `vm_deferred_call_plan`.
    pub(crate) deferred_call_plans: rustc_hash::FxHashMap<
        crate::vm::vm_deferred_call_plan::DeferredPlanKey,
        Option<Arc<crate::vm::vm_method_call_plan::MethodCallPlan>>,
    >,
    pub(crate) deferred_call_plans_generation: u64,
    /// `(user class, method)` pairs whose argument-less `.?method` on a plain
    /// instance was proven to miss (`vm_maybe_call_miss_lane`, #17987): the
    /// next such call answers `Nil` without the dispatch and its discarded
    /// `X::Method::NotFound`. Valid for the registry method generation in
    /// [`Self::maybe_call_misses_generation`].
    pub(crate) maybe_call_misses: rustc_hash::FxHashSet<(Symbol, Symbol)>,
    pub(crate) maybe_call_misses_generation: u64,
    /// The lane key whose dispatch tail, now running, should record its plan
    /// (`Interpreter::install_method_call_plan`).
    pub(crate) method_call_plan_candidate: Option<PlainMethodLaneKey>,
    /// The argument-type buffer of the last lane gate that hit, handed back so
    /// the next call builds its key without allocating (see
    /// `vm_call_method_plain_lane`).
    pub(crate) plain_method_lane_scratch: Vec<crate::symbol::Symbol>,
    /// The leaf callees of compiled bodies' call sites
    /// (`vm_spec_call_memo`), each valid for the registry write generation it
    /// holds.
    pub(crate) spec_call_memo: crate::vm::vm_spec_call_memo::SpecCallMemo,
    /// Resolved qualified method calls (`self.A::m`) by receiver class and
    /// qualified name, for `vm_qualified_method_lane`. Valid for the
    /// registry write generation in [`Self::qualified_method_memo_generation`].
    pub(crate) qualified_method_memo: rustc_hash::FxHashMap<
        (Symbol, Symbol),
        std::sync::Arc<crate::vm::QualifiedMethodMemo>,
    >,
    pub(crate) qualified_method_memo_generation: u64,
    /// One-shot flag handing a proven-inert dispatch straight to the
    /// user-method tail; consumed by
    /// `try_compiled_method_mut_or_interpret_sym`.
    pub(crate) plain_method_lane_active: bool,
    /// ADR-0121 D3: classes whose `.new(named...)` `CallMethodMut` dispatch was
    /// observed to walk the whole probe chain into the native default
    /// constructor, with the `NativeCtorPlan` that construction used. Written
    /// only from that outcome, and cleared with the other method caches on a
    /// registry generation change. See `vm_ctor_lane`.
    pub(crate) ctor_lane: rustc_hash::FxHashMap<Symbol, Arc<NativeCtorPlan>>,
    /// The class the *current* `CallMethodMut` dispatch may install into
    /// [`Self::ctor_lane`] (method `new`) or [`Self::bless_lane`] (method
    /// `bless`), with that method; set (or cleared) by that opcode's gate.
    pub(crate) ctor_lane_candidate: Option<(Symbol, Symbol)>,
    /// The native `Str` row prefix `~` last resolved for a shaped instance
    /// receiver, for one registry write generation (a remembered miss is
    /// `None`). See `Interpreter::str_coerce_row_lane` (#19520).
    pub(crate) str_coerce_row: Option<(
        crate::builtins::method_table::Receiver,
        u64,
        Option<crate::builtins::method_table::RowId>,
    )>,
    /// The `bless` twin of [`Self::ctor_lane`]: classes whose
    /// `self.bless(named...)` `CallMethodMut` dispatch was observed to walk
    /// the whole probe chain into the native `bless`, with the plan that
    /// construction used. See `vm_bless_lane`.
    pub(crate) bless_lane: rustc_hash::FxHashMap<Symbol, Arc<NativeCtorPlan>>,
    /// Classes whose `.new(named...)` dispatch was observed to reach the
    /// class's own `method new(*%_)`, with the replayable plan. See
    /// `vm_user_new_lane`.
    pub(crate) user_new_lane:
        rustc_hash::FxHashMap<Symbol, Arc<crate::vm::vm_user_new_lane::UserNewPlan>>,
    /// ADR-0121 D3: `(layout id, method name) -> slot` for a `CallMethodMut`
    /// whose whole dispatch was the generated accessor's plain slot read.
    /// Written only from that outcome, and cleared with the other method caches
    /// on a registry generation change. See `vm_accessor_lane`.
    pub(crate) accessor_lane: rustc_hash::FxHashMap<(u32, Symbol), u32>,
    /// #18267: per call site `(chunk address, ip)` and receiver class, the
    /// accessor-lane or method-call-plan answer it was given, replayed in
    /// front of every dispatch layer (`vm_method_site_ic`). Keyed by the class
    /// too, so a polymorphic site keeps one answer per receiver class. Valid
    /// for the registry method generation in
    /// [`Self::method_site_ic_generation`]; each entry also carries the
    /// registry write generation its plan was decided under.
    pub(crate) method_site_ic: rustc_hash::FxHashMap<
        (usize, u32, Symbol),
        crate::vm::vm_method_site_ic::MethodSiteIcEntry,
    >,
    pub(crate) method_site_ic_generation: u64,
    /// The site the current method dispatch may record its answer for.
    pub(crate) method_site_ic_site: Option<crate::vm::vm_method_site_ic::MethodSiteIcArm>,
    /// `(class, accessor) ->` [`Interpreter::rw_accessor_type_constraint`]'s
    /// answer (`None`: not a public `is rw` attribute; `Some(tc)`: its type
    /// constraint). Cleared with the other method caches on a method
    /// generation change, which every class declaration and attribute
    /// addition takes.
    pub(crate) rw_accessor_constraint:
        rustc_hash::FxHashMap<(Symbol, Symbol), Option<Option<String>>>,
    /// Memoized `class -> NativeCtorPlan` for the native default constructor.
    /// Cleared wherever `fast_method_cache` is cleared, plus the MOP class-shape
    /// mutators (`Attribute.set_build`, `^add_attribute`, `^add_method`,
    /// `^compose`). A class not yet registered is never cached (a role punned
    /// to a class on first use must not freeze a negative plan).
    pub(crate) native_ctor_plan_cache: NativeCtorPlanCache,
    /// The same plan for a built-in type with a native constructor that is
    /// not a registered class (`ValueObjAt`): read only while the name is
    /// still unregistered, and cleared with `native_ctor_plan_cache`.
    pub(crate) native_ctor_plan_builtin: rustc_hash::FxHashMap<Symbol, Arc<NativeCtorPlan>>,
    /// `grammar_has_user_method_sym` answers per `(class, method)`, valid for
    /// one registry write generation (see `user_method_probe_memo.rs`).
    pub(crate) user_method_probe_memo: user_method_probe_memo::UserMethodProbeMemo,
    /// `nqp::create` / `CREATE` answers per type, valid for one registry
    /// write generation (see `nqp_create.rs`).
    pub(crate) create_memo: nqp_create::CreateMemo,
    /// What `.^attributes` lists, valid for one registry write generation
    /// (see `attribute_list_memo.rs`).
    pub(crate) attribute_lists: attribute_list_memo::AttributeListMemo,
    /// A CStruct class's body layout, valid for one registry write generation
    /// (see `cstruct_body.rs`).
    pub(crate) cstruct_memo: cstruct_body::CstructMemo,
    /// Sound multi-method resolution cache (§B): for a multi whose dispatch is
    /// purely type+arity based (no `where` / literal / subset / `:D`/`:U` smiley /
    /// coercion candidate), the resolved candidate is a function of the receiver
    /// class + method + the runtime types of the positional args, so it is cached
    /// here keyed on `(class, method, arg-type-keys)`. Cleared with the other
    /// method caches when the registry changes.
    #[allow(clippy::type_complexity)]
    pub(crate) multi_resolve_cache:
        rustc_hash::FxHashMap<(Symbol, Symbol, Vec<Symbol>), Option<(Symbol, Arc<MethodDef>)>>,
    /// Memoized `(class, method) -> is this multi's dispatch type+arity deterministic`
    /// (i.e. cacheable in `multi_resolve_cache`). Computed once by scanning the MRO
    /// candidates for value-dependent constraints.
    pub(crate) multi_type_cacheable: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
    /// `(class, method, argument type keys) ->` the recorded `where` walks of
    /// a multi whose only value-dependent candidates are `where` clauses of
    /// `multi` candidates (`where_plan_cache`, #22467). Cleared with the
    /// other method caches.
    pub(crate) where_plan_cache: rustc_hash::FxHashMap<
        (Symbol, Symbol, Vec<Symbol>),
        Arc<crate::runtime::where_plan_cache::WherePlan>,
    >,
    /// Memoized `(class, method) ->` may it use `where_plan_cache`.
    pub(crate) where_plan_cacheable: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
    /// Memoized `(class, method) ->` the integer comparisons that, with the
    /// argument type keys, decide its winner (`method_int_checks`).
    pub(crate) method_int_checks: rustc_hash::FxHashMap<
        (Symbol, Symbol),
        Option<crate::runtime::method_int_checks::IntChecks>,
    >,
    /// The private-method twin of `multi_resolve_cache`: `$obj!name(args)`
    /// resolved against `(receiver class, "!name", arg-type-keys)`. Filled only
    /// when no candidate of that name is value-dependent
    /// (`private_type_cacheable`), so the winner is a function of the key.
    /// Cleared with the other method caches (generation bump) and by
    /// `clear_private_zeroarg_method_cache`.
    pub(crate) private_resolve_cache: rustc_hash::FxHashMap<PrivateResolveKey, PrivateResolved>,
    /// Memoized `(class, "!name") -> may private_resolve_cache serve it`.
    pub(crate) private_type_cacheable: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
    /// Memoized `(native type name, method) -> does a user `augment` declare this
    /// method on that type or an MRO ancestor` — the `native_lever_a_user_override`
    /// gate every native method call passes through. The answer is a pure function
    /// of the registry shape, so it is sound to key on the pair and clear it with
    /// the other method caches on a registry-generation bump. Without the memo the
    /// gate re-walked the receiver's whole MRO (`Int` -> `Cool` -> `Any` -> `Mu`),
    /// asking `user_method_overloads` at each level, on EVERY `$x.foo` — which
    /// showed up as ~7% of a native-method-dispatch loop's profile
    /// (`has_user_method` + `class_mro` + `user_method_overloads`) purely to
    /// re-derive "no, nobody augmented Int".
    /// Memo for [`Interpreter::native_lever_a_user_override_sym`], keyed by
    /// `(address of the receiver's `&'static str` type name, method symbol)`.
    /// See that function for why the type half is an address and not a
    /// `Symbol`.
    pub(crate) native_lever_a_override_cache: rustc_hash::FxHashMap<(usize, Symbol), bool>,
    /// `Interpreter::pair_accessor_overridden`'s memo: the registry method
    /// generation it was filled under and, for `.key` and `.value` on a plain
    /// Pair, the augment probe's answer.
    pub(crate) pair_accessor_override: (u64, [Option<bool>; 2]),
    /// Per enum type, whether the built-in rows of an enum member answer first
    /// (`Interpreter::enum_rows_are_its_own`), and the registry write
    /// generation the answers were given under.
    pub(crate) enum_rows_own: (u64, rustc_hash::FxHashMap<Symbol, bool>),
    /// Memoized `(class, method) -> does this name have >= 2 structural dispatch
    /// candidates across the MRO` (counting overloads BEFORE arg-matching).
    /// `false` means the name resolves to at most one candidate, so
    /// `push_method_dispatch_frame` can skip the per-call the former per-level MRO walk
    /// MRO walk + MethodDef clones entirely (a single/zero candidate never produces
    /// a deferral frame regardless of args — arg-matching only reduces the count).
    /// Structural (registry-shape) only, so it is sound to key on `(class, method)`
    /// and is cleared with the other method caches on any registry change.
    pub(crate) dispatch_multi_candidate: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
    /// `.^lookup` / `.^find_method` answers for a class receiver, keyed
    /// `(class, method, include_ancestor_submethods)`, so repeated lookups of
    /// one method return the same Method object (`===`) without rebuilding it
    /// (#14853). Cleared with the other method caches on a generation change.
    pub(crate) classhow_lookup_cache: rustc_hash::FxHashMap<(Symbol, Symbol, bool), Option<Value>>,
    /// `.^can` answers for a class receiver, keyed `(class, method)`, so
    /// repeated calls hand back the same Method objects (`.^lookup`'s twin;
    /// see `collect_can_methods_memo`). Cleared with `classhow_lookup_cache`.
    pub(crate) classhow_can_cache: rustc_hash::FxHashMap<(Symbol, Symbol), Vec<Value>>,
    /// `(class, method)` pairs whose calls on an instance go to the class's
    /// `FALLBACK` (`vm_fallback_lane`). Cleared with `classhow_can_cache`.
    pub(crate) fallback_sites: rustc_hash::FxHashSet<(Symbol, Symbol)>,
    /// Answers of `.isa` and `.does`, keyed `(method, receiver's class, is it
    /// an instance, type asked for)` (`vm_type_question_lane`). Cleared with
    /// `fallback_sites`.
    pub(crate) type_answers: rustc_hash::FxHashMap<(Symbol, Symbol, bool, Symbol), bool>,
    /// Memoized `(class, method) -> what the deferral frame of the name asks
    /// of the call site` (see `method_dispatch_lazy`). Structural, cleared
    /// with `dispatch_multi_candidate`.
    pub(crate) deferral_site_needs:
        rustc_hash::FxHashMap<(Symbol, Symbol), super::method_dispatch_lazy::DeferralSiteNeeds>,
    /// Memoized `class -> is a user HOW (a subclass of a builtin metamodel
    /// class)` (`Interpreter::is_metamodel_how_class_sym`). A function of the
    /// class's MRO and parents, cleared with the other method caches.
    pub(crate) metamodel_how_class: rustc_hash::FxHashMap<Symbol, bool>,
    /// A method candidate's parameter list with its `where` clauses dropped,
    /// keyed by the original list's address (`resolution_lazy_where`). The
    /// entry holds the original too, so the address cannot be reused while
    /// the entry lives. Cleared with the other method caches.
    pub(crate) nominal_param_defs: rustc_hash::FxHashMap<usize, (SharedParams, SharedParams)>,
    /// Memoized `(class, method) -> does the class's MRO reach a built-in
    /// method of this name` (`Interpreter::class_reaches_builtin_method`):
    /// a function of the MRO and the fixed method table, so cleared with
    /// `dispatch_multi_candidate` on a registry change.
    pub(crate) builtin_method_reached: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
    /// `(class, method) -> the most-derived built-in method of this name in
    /// the class's MRO is `Mu`'s` (`Interpreter::builtin_method_is_mus`): a
    /// function of the MRO and the fixed method table, cleared with
    /// `builtin_method_reached`.
    pub(crate) builtin_method_from_mu: rustc_hash::FxHashMap<(Symbol, Symbol), bool>,
    /// `Interpreter::class_attributes_shared`: the merged attribute list of a
    /// class, shared instead of cloned per call. A function of the registry
    /// alone, so it is exact while `class_attributes_stamp` equals the
    /// registry's `type_stamp` and is dropped when the stamp moves.
    pub(crate) class_attributes_shared:
        rustc_hash::FxHashMap<Symbol, std::sync::Arc<Vec<super::ClassAttributeDef>>>,
    pub(crate) class_attributes_stamp: u64,
    /// `Interpreter::deferral_expansion_shared`: the structural deferral
    /// expansion of `(class, method)`, valid while `deferral_expansion_stamp`
    /// equals the registry's `type_stamp`.
    pub(crate) deferral_expansion_shared:
        rustc_hash::FxHashMap<(Symbol, Symbol), SharedDeferralExpansion>,
    pub(crate) deferral_expansion_stamp: u64,
    /// Deferral chains no argument has a say in (`method_deferral_chain`),
    /// valid while `deferral_chains_stamp` equals the registry's `type_stamp`
    /// and cleared with the other method caches.
    pub(crate) deferral_chains: rustc_hash::FxHashMap<
        super::method_deferral_chain::DeferralChainKey,
        super::method_deferral_chain::DeferralChain,
    >,
    pub(crate) deferral_chains_stamp: u64,
    /// Memoized structural fingerprint of a method body, keyed by the *pointer*
    /// of its `Arc<Vec<Stmt>>` body. `function_body_fingerprint` traverses
    /// the whole body AST, which dominated the method-redispatch hot path
    /// (`build_remaining` / `prepare_method_dispatch_frame`, reached by every
    /// `nextsame`/`samewith` and multi-method call) — perf showed ~8% of a
    /// samewith-tight-loop in SipHash-over-Debug back when the traversal went
    /// through `core::fmt`. A `MethodDef` clone shares its
    /// body `Arc`, and two *distinct* methods always have distinct body `Arc`s
    /// (clones are the only way to share one, and clones carry identical
    /// params/param_defs), so the body-`Arc` pointer uniquely identifies the
    /// `(params, param_defs, body)` tuple the fingerprint covers. The cache holds
    /// a strong `Arc` clone of each body so the pointer can never be freed and
    /// reused under a stale entry — it needs no invalidation and is bounded by
    /// the number of distinct method bodies in the program.
    pub(crate) method_body_fp_cache: rustc_hash::FxHashMap<usize, (Arc<Vec<Stmt>>, u64)>,
    /// Sound multi-*function* resolution cache — the function-dispatch analogue of
    /// `multi_resolve_cache`. For a multi sub whose dispatch is purely type+arity
    /// based (no `where` / literal / subset / `:D`/`:U` smiley / coercion
    /// candidate), the winning candidate is a function of `(package, name,
    /// positional arg types)`, so it is cached here. Keyed on
    /// `(package_sym, name_sym, arg-type-keys)`. Each entry is tagged with the
    /// `fn_resolve_gen` it was computed under (like `fn_resolve_cache`), so it
    /// is retired by any registry change and live again when a scope restore
    /// puts that registry back — a routine declaring an inner `my sub` no
    /// longer empties it twice per call (#9073). The two verdict memos below
    /// are tagged the same way.
    #[allow(clippy::type_complexity)]
    pub(crate) func_multi_resolve_cache:
        FamilyGenCache<(Symbol, Symbol, Vec<Symbol>), Option<Arc<FunctionDef>>>,
    /// Memoized `(package, name) -> is this multi sub's dispatch type+arity
    /// deterministic` (i.e. cacheable in `func_multi_resolve_cache`). The
    /// function analogue of `multi_type_cacheable`.
    pub(crate) func_multi_type_cacheable: FamilyGenCache<(Symbol, Symbol), bool>,
    /// Memoized `(package, name, argument type keys) -> may this ONE argument
    /// type key use `func_multi_resolve_cache` even though `func_multi_type_cacheable`
    /// said the family as a whole is value-dependent`.
    ///
    /// The refinement [#8696](https://github.com/tokuhirom/mutsu/issues/8696)
    /// step 2 adds: a `subset S of Int` candidate cannot match a `Str`
    /// argument, which is decidable from the declared base type alone, so a
    /// family whose value-dependent candidates are ALL excluded that way is
    /// type-deterministic for those argument types after all. See
    /// `dispatch_narrow.rs` for the soundness rules.
    pub(crate) func_multi_argkey_cacheable: FamilyGenCache<FuncMultiResolveKey, bool>,
    /// A bare multi call's whole dispatch, keyed like `func_multi_resolve_cache`
    /// (package, name, argument type keys): the winner and its compiled body,
    /// filled when a call of a type-deterministic family took the positional
    /// light path, so a later call with the same argument types goes straight
    /// there (`try_multi_light_call`, #10109, ADR-12529 §2.4). `None` records
    /// a key whose winner has no body in the caller's compiled table.
    pub(crate) multi_light_cache: FamilyGenCache<FuncMultiResolveKey, Option<MultiLightWinner>>,
    /// The value-dependent twin of `multi_light_cache` (`where` families):
    /// same key, but the entry runs the family's stage program to pick the
    /// winner per call (ADR-12529 §2.4, `vm_multi_plan_light_call.rs`).
    pub(crate) multi_plan_light_cache: FamilyGenCache<FuncMultiResolveKey, Arc<MultiPlanLight>>,
    /// `(package, name)` of the value-dependent families the plan light path
    /// refused (no inline-checks program): their generic light calls skip
    /// the per-call plan-key derivation (`note_multi_plan_light_call`). The
    /// flag tells calls with a named argument from the others, whose program
    /// may exist where theirs does not.
    pub(crate) multi_plan_light_refused: FamilyGenCache<(Symbol, Symbol, bool), ()>,
    /// Type-keyed dispatch plans for bare-name multi calls: the gathered,
    /// ranked candidate passes, so a value-dependent family (`where`,
    /// `subset`) re-runs only its bind checks per call (#9967,
    /// `multi_dispatch_plan.rs`).
    pub(crate) bare_multi_plan_cache: FamilyGenCache<
        crate::runtime::multi_dispatch_plan::BareMultiPlanKey,
        Arc<crate::runtime::multi_dispatch_plan::BareMultiPlan>,
    >,
    /// The plans imported families' dispatcher calls settled on (ADR-18580
    /// Amendment 2).
    /// The winner of a `my multi` family's call by the types of its arguments
    /// (`vm/vm_lexical_multi.rs`).
    pub(crate) lexical_family_winners:
        FamilyGenCache<(crate::opcode::FrameLexicalRef, Vec<Symbol>), usize>,
    pub(crate) imported_multi: crate::runtime::imported_multi_cache::ImportedMultiCache,
    /// `(operator, candidate, argument type keys) -> does the core candidate
    /// set out-rank this user infix candidate` (#10111,
    /// `native_infix_dispatch.rs`). The candidate's `Arc` is held so a hit can
    /// be confirmed by identity.
    pub(crate) core_infix_wins_cache:
        GenCache<
            crate::runtime::native_infix_dispatch::CoreInfixWinsKey,
            (
                Arc<FunctionDef>,
                crate::runtime::native_infix_dispatch::CoreInfixVerdict,
            ),
        >,
    /// Name-keyed cache of OTF-compiled routine bodies. The cached entry records
    /// the package the resolution was made *under* (the callsite's
    /// `current_package`), because the same bare name resolves to different
    /// routines in different packages: a `unit module Foo`'s non-exported sub is
    /// visible as `foo` only while `current_package == Foo`, and reusing that
    /// entry at a GLOBAL callsite would leak it into the consumer's scope
    /// (PLAN 8.22). A package mismatch falls through to a fresh resolve.
    /// Entries are `(callsite package, defining package, body)`. The defining
    /// package is what the body must run under (it scopes `$?PACKAGE`, qualified
    /// name resolution and the `__mutsu_callable_id::PKG::NAME` lookup that keys
    /// `once`); reading `current_package()` at the callsite instead would give
    /// the caller's package, which only happened to agree while every module sub
    /// registered into GLOBAL.
    /// The body is `Arc`-shared, not owned by value: the hot dispatch path in
    /// `exec_call_func_op` used to `remove()` the entry, run the call, and
    /// `insert()` it back purely to avoid holding a borrow on `self`. A
    /// `CompiledFunction` embeds a whole `CompiledCode` (~1 kB of `Vec`/`HashMap`
    /// headers), so that round trip memcpy'd the struct out of and back into the
    /// table on EVERY call — it profiled as the single largest cost of calling a
    /// block-local sub (`memmove` alone was 15% of the run). Cloning the `Arc`
    /// is one refcount bump and leaves the table untouched.
    /// Tagged per entry with `fn_resolve_gen`, like `light_call_cache`.
    pub(crate) otf_call_cache: GenCache<crate::runtime::OtfCallKey, OtfCallEntry>,
    /// The pun class a method call on a parameterized role type object was
    /// re-dispatched to, per `(role, method)` and type arguments
    /// (`parametric_role_pun_memo.rs`).
    pub(crate) param_role_pun_memo:
        rustc_hash::FxHashMap<(Symbol, Symbol), crate::runtime::ParamRolePunEntries>,
    /// The winning candidate of a role method called on a mixin, by what the
    /// verdict reads (see `Interpreter::mixin_winner_key`).
    pub(crate) mixin_method_winner: rustc_hash::FxHashMap<
        crate::runtime::MixinWinnerKey,
        Option<(Symbol, crate::runtime::MethodDef)>,
    >,
    /// What a method call answers on a value with one plain role mixed in, by
    /// the composition's shape and the method, tagged with the registry write
    /// generation it was decided under (`Interpreter::try_value_mixin_site`).
    pub(crate) mixin_answers: rustc_hash::FxHashMap<
        (Symbol, Symbol),
        (u64, crate::vm::vm_method_site_ic_value_mixin::MixinAnswer),
    >,
    /// The straight-line role method a call on a mixin resolved to, by the
    /// composition node's identity, the method, the receiver's definedness
    /// and the arguments' type keys, valid while the registry has not been
    /// written (`Interpreter::mixin_straight_front_hit`). A hit skips the whole
    /// role walk of `dispatch_mixin_method_call`.
    /// `$obj ~~ T` and declared-type checks for an instance of a user class
    /// against a nominal user type, by `(class, type, check)`, valid for the registry write generation in
    /// the first field (`Interpreter::type_object_accepts_resolved`, #17331).
    pub(crate) instance_type_accepts: (
        u64,
        rustc_hash::FxHashMap<(Symbol, Symbol, MemoCheck), bool>,
    ),
    /// The type and answer the smartmatch protocol's nominal type arm last
    /// gave, cleared by the `~~` type lane before a full match
    /// (`instance_smartmatch_memo`).
    pub(crate) type_lane_witness: Option<(Symbol, bool)>,
    /// The type object `Interpreter::builtin_list_against_user_class` last
    /// judged, with the registry declaration generation and its verdict.
    pub(crate) list_vs_user_class: Option<(crate::value::Value, u64, Option<bool>)>,
    /// Answers of `$x ~~ C[T]` for a class with a role mixed in
    /// (`seq_helpers/mixin_type_answers.rs`).
    pub(crate) mixin_type_answers: crate::runtime::seq_helpers::mixin_type_answers::MixinTypeAnswers,
    /// What a method call on a class injects for the class-body statics it
    /// sees, by class (`Interpreter::inject_class_body_statics`, #17335).
    pub(crate) class_body_statics_plans: crate::runtime::class_body_statics_plan::Plans,
    /// Whether any registered candidate of a subscript operator takes the
    /// assigned value positionally, by operator name, tagged with the
    /// functions-map version it was computed under
    /// (`Interpreter::has_assign_form_postcircumfix`).
    pub(crate) assign_form_postcircumfix: rustc_hash::FxHashMap<Symbol, (u64, bool)>,
    /// The straight-line multi winner a user protocol method call on a
    /// class instance runs (`None`: the call takes the general funnel), by
    /// `(class, method, receiver is defined, argument type keys)`, tagged
    /// with the registry write generation it was decided under
    /// (`Interpreter::try_class_straight_line_method`).
    pub(crate) class_straight_front: rustc_hash::FxHashMap<ClassStraightKey, ClassStraightVerdict>,
    /// The nearest `proto method` of a name in a class's MRO, by `(class,
    /// method)`, tagged with the registry write generation it was found under
    /// (`Interpreter::lookup_proto_method`).
    pub(crate) proto_method_lookup: rustc_hash::FxHashMap<(Symbol, Symbol), ProtoMethodFound>,
    /// How a call of a method through the `proto` a class's MRO finds
    /// proceeds, by `(class, method)`, tagged
    /// with the registry write generation it was decided under
    /// (`Interpreter::proto_method_call`).
    pub(crate) proto_method_calls: rustc_hash::FxHashMap<
        (Symbol, Symbol),
        (u64, crate::runtime::proto_method_lookup::ProtoMethodCall),
    >,
    /// The registry-and-core-tables half of the instance type-check memo's
    /// admission, by `(type spelling, :D admitted)`, valid for the registry
    /// write generation in the first field
    /// (`Interpreter::nominal_type_admission`).
    /// The element type a `%`-sigiled public attribute's accessor exposes
    /// (`Some(None)` untyped, `None` not a plain public `%` attribute), by
    /// `(class, accessor)`, with the registry write generation and the
    /// package type-alias count it was resolved under
    /// (`Interpreter::accessor_hash_elements_constraint`).
    pub(crate) accessor_elem_constraint: rustc_hash::FxHashMap<(Symbol, Symbol), AccessorElemEntry>,
    /// The instance type-check memo's key for a typed `%`/`@` attribute's
    /// element type, from the type its declaring scope recorded
    /// (`Registry::attr_elem_type_storage`), by `(receiver class, bare
    /// attribute name)`, with the registry write generation it was computed
    /// under (`Interpreter::attr_elem_type_matches`, ADR-21102 Amendment 1).
    pub(crate) attr_elem_type_keys:
        rustc_hash::FxHashMap<(Symbol, Symbol), (u64, Option<crate::runtime::attr_elem_type_key::AttrElemKey>)>,
    pub(crate) nominal_type_admission: (
        u64,
        rustc_hash::FxHashMap<(Symbol, bool), NominalAdmissionEntry>,
    ),
    pub(crate) mixin_straight_front: rustc_hash::FxHashMap<
        crate::runtime::MixinFrontKey,
        crate::runtime::MixinFrontEntry,
    >,
    /// The dispatch-key symbol of a role mixin over a class instance or type
    /// object, by the identity of its shared `Gc<MixinOverrides>` node; the
    /// entry keeps the node alive so the address cannot be reused
    /// (`Interpreter::mixin_composition_key_sym`).
    pub(crate) mixin_key_sym_by_node: rustc_hash::FxHashMap<
        usize,
        (crate::gc::Gc<crate::value::MixinOverrides>, crate::symbol::Symbol),
    >,
    /// The `.WHAT` of a role-mixed class instance, by the identity of its
    /// shared `Gc<MixinOverrides>` node and the instance's class. The entry
    /// keeps the node alive so the address cannot be reused by another
    /// composition (`Interpreter::mixin_what_value`).
    pub(crate) mixin_what_by_node: rustc_hash::FxHashMap<
        (usize, crate::symbol::Symbol),
        (crate::gc::Gc<crate::value::MixinOverrides>, crate::value::Value),
    >,
    /// `has_class_scoped_subs` answers per class name, valid for the
    /// `class_subs` table state they were computed from (its
    /// `CowTable::state_id`): the answer scans every class that declares a
    /// sub, on every method call.
    pub(crate) class_scoped_subs:
        std::cell::RefCell<((usize, u64), rustc_hash::FxHashMap<String, bool>)>,
    /// Every proper `::`-suffix of a registered class, role, enum or subset
    /// name, valid for the four tables' key generations it was built from
    /// (`Interpreter::registered_type_suffix_possible`, #18274).
    pub(crate) compound_type_suffixes:
        std::cell::RefCell<Option<crate::runtime::types::compound_suffix_index::CompoundSuffixes>>,
    /// Subscript stores for which the user `postcircumfix` candidates in scope
    /// were run and none delegated to the CORE routine (see
    /// `remap_index_through_user_postcircumfix`); the values keep the
    /// addresses in the key alive.
    pub(crate) subscript_no_delegation:
        rustc_hash::FxHashMap<crate::vm::SubscriptCaptureKey, Vec<crate::value::Value>>,
    /// Whether the function table holds a user `postcircumfix:<[ ]>` /
    /// `<{ }>` routine, valid for the table version it was computed from:
    /// `(version, bit0 positional known, bit1 positional answer, bit2
    /// associative known, bit3 associative answer)`. Version 0 is "never
    /// computed" (table versions start at 1).
    pub(crate) user_subscript_routine_gate: std::cell::Cell<(u64, u8)>,
    /// The function table's version, valid for the registry write generation it
    /// was read under: `(generation, version)`, generation 0 for "never read"
    /// (generations start at 1). See `Interpreter::functions_version_lock_free`.
    pub(crate) functions_version_memo: std::cell::Cell<(u64, u64)>,
    /// Whether every user `postcircumfix:<[ ]>` routine in the function table
    /// rejects a plain built-in list by the nominal type of its first
    /// positional parameter, per list kind, valid for the table version it was
    /// computed from: `(version, known bits, reject bits)`, one bit per
    /// `plain_list_gate_bit` (`vm_user_subscript_lvalue.rs`) kind (#21074).
    pub(crate) user_subscript_list_gate: std::cell::Cell<(u64, u8, u8)>,
    /// The same answer for a lexically imported `postcircumfix:<[ ]>` family
    /// (`use NativeCall`'s): (dispatcher id, list-kind bit) -> (the
    /// dispatcher, kept alive so its id is not reused; whether every candidate
    /// rejects that list kind).
    pub(crate) lexical_subscript_list_gate:
        std::cell::RefCell<rustc_hash::FxHashMap<(u64, u8), (crate::value::Value, bool)>>,
    /// One-entry memo for a name symbol's `__mutsu_type::<name>` env key, the
    /// probe every typed store makes (`var_type_constraint_value_sym`). The
    /// mapping is a pure function of the name, so caching it is sound
    /// unconditionally; one entry suffices because a hot loop stores to the
    /// same variable every iteration.
    pub(crate) type_meta_key_cache: std::cell::Cell<Option<(Symbol, Symbol)>>,
    /// The module `any_module_merged_here` found merged last, asked first on
    /// the next call. A hint only: it is re-tested on every use.
    pub(crate) last_merged_granter: std::cell::Cell<Option<Symbol>>,
    /// Whether a smartmatch's type-object matcher is a native type or a user
    /// subset, by type symbol, valid for the registry decl generation in the
    /// first field (`Interpreter::smartmatch_type_probe`).
    pub(crate) smartmatch_type_probe:
        std::cell::RefCell<crate::runtime::smartmatch_type_probe::TypeProbeMemo>,
    /// One-entry memo of `Interpreter::is_opaque_iteration_buffer_class_sym`:
    /// `(registry decl generation, class, answer)`. Every positional `nqp::`
    /// op on an instance asks it (`nqp_repr_check`), and a hot loop asks it of
    /// one class; the answer reads only the registry (the class's MRO and the
    /// `VMArray` class set), so the decl generation keys it.
    pub(crate) opaque_iteration_buffer_memo: std::cell::Cell<Option<(u64, Symbol, bool)>>,
    /// The `-> \obj, \key { Proxy.new(...) }` closure that stands in for a
    /// container subclass's NATIVE `AT-KEY` when a user override asks for it
    /// with `nextcallee`. Built on first use; see `container_element_proxy`.
    pub(crate) container_element_proxy: Option<Value>,
    /// The `-> \tappable { -> $emitter { ... } }` adapter that turns a
    /// `Tappable` into an on-demand producer (`Supply.new($tappable)`). Built
    /// on first use; see `supply_tappable`.
    pub(crate) supply_tappable_adapter: Option<Value>,
    /// Compiles of AST-body code objects called as values, and the shared
    /// signatures of `nextcallee`'s method callables that let those compiles
    /// be reused; see `value_call_compile_cache`. Pure recomputable
    /// optimization; starts empty per thread.
    pub(crate) value_call_compile_cache: value_call_compile_cache::ValueCallCompileCache,
    /// The `nextcallee` callable at the end of a dispatcher wrap chain, per
    /// method name (`dispatcher_redispatch_callee`). Bounded by the number of
    /// wrapped proto method names in the program.
    pub(crate) dispatcher_redispatch_callees: HashMap<String, Value>,
    /// The compiled callable a method `nextcallee` hands out, before its
    /// deferral chain is attached (`nextcallee_chain`). Built once.
    pub(crate) nextcallee_chain_template: Option<Value>,
    /// The method candidate behind each callable `nextcallee` handed out,
    /// by (its compiled body's address, its owner), so calling the callable
    /// can enter the candidate's planned frame (ADR-12875 D4). Valid for
    /// the registry write generation in
    /// [`Self::nextcallee_candidates_generation`]; each entry holds the
    /// declaration, so the address is not reused while it lives.
    pub(crate) nextcallee_candidates:
        rustc_hash::FxHashMap<(usize, Symbol), Arc<super::MethodDef>>,
    pub(crate) nextcallee_candidates_generation: u64,
    /// The default-parameterization pun a method call on a role type object
    /// re-dispatches to, per `(role, method)`, with the registry write
    /// generation it was recorded under (`vm_role_default_pun.rs`).
    pub(crate) role_default_pun_memo: HashMap<(Symbol, Symbol), (Symbol, u64)>,
    /// The class-level role composition bindings a method call installs, per
    /// `(owner, receiver)`, with the `class_role_param_bindings` table state
    /// they were read from (`vm_method_role_bindings.rs`).
    pub(crate) method_role_bindings_memo:
        rustc_hash::FxHashMap<(Symbol, Symbol), crate::vm::MethodRoleBindingsMemo>,
    /// A method's resolved return spec, per `(owner, spec)`, with the registry
    /// and package-alias state it was resolved under (`vm_method_return_spec.rs`).
    pub(crate) method_return_spec_memo:
        rustc_hash::FxHashMap<(Symbol, Symbol), crate::vm::MethodReturnSpecMemo>,
    /// Whether `.new` on a role-mixed type object is the default
    /// constructor's, per `(base, mixin overrides address)`, with the type
    /// object (held, so the address stays its own) and the registry write
    /// generation the verdict was reached under, and the composed class the
    /// default constructor builds (`vm_mixin_type_new.rs`).
    pub(crate) mixin_default_new_memo:
        rustc_hash::FxHashMap<(Symbol, usize), crate::vm::MixinDefaultNewVerdict>,
    /// A captured multi candidate with its family's dispatcher bound as
    /// `&<family>` (`bind_family_dispatcher`), by the addresses of the
    /// candidate and the dispatcher, so every call of a block's own operator
    /// runs the same code object, whose per-object caches stay warm, instead
    /// of a fresh copy (ADR-18580 D3). The entry holds both inputs, so neither
    /// address can be reused while it lives.
    pub(crate) bound_family_dispatchers: rustc_hash::FxHashMap<
        (usize, usize),
        (crate::value::Value, crate::value::Value, crate::value::Value),
    >,
    /// The capture-free WhateverCode each reusing `.map` site built
    /// (ADR-22833 Amendment 2 B2, `vm_map_whatever_reuse.rs`).
    pub(crate) site_whatever_closures: crate::vm::SiteWhateverClosures,
    /// The code objects of routines that close over nothing, kept for later
    /// `&name` reads (`vm_routine_reference.rs`).
    pub(crate) routine_references: crate::vm::RoutineReferences,
}

impl ResolutionCaches {
    /// A spawned thread rebuilds its caches on demand.
    // Cost: O(1).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self::default()
    }
}
