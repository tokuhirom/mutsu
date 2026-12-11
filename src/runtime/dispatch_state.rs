//! The `dispatch` subsystem of ADR-10779: the state of sub/method dispatch
//! that is not a cache -- the multi/proto/method/metamodel/wrap/samewith
//! frame stacks, the `.wrap` chains and handles, the user-declared operator
//! tables, the function-key indexes the resolver walks, and the per-call
//! dispatch flags.

use super::*;

pub(crate) type RegisteredMultiTwins =
    rustc_hash::FxHashMap<(usize, u64, Symbol), Vec<(Symbol, std::sync::Arc<FunctionDef>)>>;

/// A built-in operator's user candidates in scope for one op
/// (`DispatchState::lexical_operator_scopes`): the operator name, the
/// dispatcher holding them, and the routine-stack depth the op runs at, so a
/// routine the op calls does not see them.
#[derive(Clone)]
pub(crate) struct LexicalOperatorScope {
    pub(crate) name: Symbol,
    pub(crate) dispatcher: Value,
    pub(crate) depth: usize,
}

/// The routine `.wrap` state of the program (ADR-17216: world, shared by
/// every thread through [`DispatchState::wraps`]). A routine's chain lives in
/// its own `RoutineCell` (ADR-20889 W1); these tables only index the cells.
#[derive(Clone, Default)]
pub(crate) struct WrapTables {
    /// Every routine cell a wrapper was ever stored on, by
    /// [`crate::value::RoutineCell::key`]: the chains' GC root (ADR-17216),
    /// and the cells a mixin replacement walks (`update_mixin_in_wraps`).
    pub(crate) wrapped_cells: HashMap<usize, crate::value::RoutineCell>,
    /// A routine reached by name only, which has no registration cell of its
    /// own: a native routine or a proto/token name handle, wrapped through a
    /// forwarding `Sub` (`routine_dispatch_sub`). The first such `Sub` is
    /// kept under the name it dispatches to; its cell is the routine's.
    pub(crate) handle_routines: HashMap<String, Value>,
    /// The handles of wraps made while a `BEGIN` ran: they belong to the
    /// routine's declaration, so every clone of it made later keeps them
    /// ([`Interpreter::fresh_clone_cell`]); a run-time wrap stays on the
    /// clone it was made on.
    pub(crate) static_handles: rustc_hash::FxHashSet<u64>,
    /// The static prototypes of scope routine declarations a parse-time
    /// `BEGIN` changed, by declaration site (ADR-20879 R1).
    pub(crate) site_prototypes:
        HashMap<u64, super::scope_routine_prototype::ScopeRoutinePrototype>,
    /// The dispatchees (by `Sub` id) a site prototype's `proto` registered
    /// ahead of their anchor, the scope candidate at the key site they
    /// follow in source: when it registers, they move behind it (#20934).
    pub(crate) anchored_dispatchees: HashMap<u64, Vec<u64>>,
}

/// The name a forwarding `Sub` dispatches to, when `data` is one: a code
/// value of a routine reached by name only (`routine_dispatch_sub`,
/// `core_routine_sub`, a multi family's dispatcher), which has no
/// registration cell of its own.
// TODO: a multi family keyed by name shares its chain with a same-named
// family of another scope; the proto's own registration cell is the right
// home (ADR-20889 W1 step 4).
// Cost: O(1), two env probes.
pub(crate) fn handle_routine_name(data: &crate::value::SubData) -> Option<String> {
    // An `.assuming` carrier is a code object of its own.
    if !data.body.is_empty()
        || !data.assumed_positional.is_empty()
        || !data.assumed_named.is_empty()
    {
        return None;
    }
    // A multi family's dispatcher is built afresh for each `&name` mention;
    // the family is one routine, as rakudo's proto is.
    let carrier = data
        .env
        .get("__mutsu_wrap_name")
        .or_else(|| data.env.get_sym(crate::symbol::wk::routine_name_marker()))
        .or_else(|| data.env.get("__mutsu_multi_dispatch_name"))?;
    match carrier.view() {
        ValueView::Str(name) if !name.is_empty() => Some(name.to_string()),
        _ => None,
    }
}

impl Interpreter {
    /// The cell routine `data`'s wrap chain lives in: its own registration
    /// cell, or, for a routine reached by name only, the cell of the
    /// forwarding `Sub` first wrapped under that name.
    // Cost: O(1).
    pub(crate) fn wrap_cell_of(&self, data: &crate::value::SubData) -> crate::value::RoutineCell {
        if let Some(name) = handle_routine_name(data)
            && let Some(kept) = self.dispatch.wraps.read().handle_routines.get(&name)
            && let ValueView::Sub(kept) = Self::unwrap_callable_mixin(kept.clone()).view()
        {
            return kept.routine_cell.clone();
        }
        data.routine_cell.clone()
    }

    /// Apply `f` to the wrap chain of routine `target` (its `data`), and
    /// record the cell as wrapped. A routine reached by name only keeps
    /// `target` as the forwarding `Sub` of its name on its first wrap.
    // Cost: O(1) plus `f`.
    pub(crate) fn edit_wrap_chain<R>(
        &mut self,
        target: &Value,
        data: &crate::value::SubData,
        f: impl FnOnce(&mut Vec<(u64, Value)>) -> R,
    ) -> R {
        let handle_name = handle_routine_name(data);
        let cell = self.dispatch.write_wraps(|wraps| {
            let cell = match &handle_name {
                Some(name) => {
                    let kept = wraps
                        .handle_routines
                        .entry(name.clone())
                        .or_insert_with(|| target.clone());
                    match Self::unwrap_callable_mixin(kept.clone()).view() {
                        ValueView::Sub(kept) => kept.routine_cell.clone(),
                        _ => data.routine_cell.clone(),
                    }
                }
                None => data.routine_cell.clone(),
            };
            wraps.wrapped_cells.insert(cell.key(), cell.clone());
            cell
        });
        let result = cell.edit_wrappers(f);
        // The name-keyed call caches bypass the chain: the next call
        // re-resolves.
        self.invalidate_fn_resolution();
        result
    }

    /// The cell of a new clone of the routine whose cell is `cell`, made when
    /// its declaration runs again (a new entry of its scope): it starts from
    /// `cell`'s composition and keeps only the wraps a `BEGIN` made.
    // Cost: O(c), c = entries of the chain.
    pub(crate) fn fresh_clone_cell(
        &self,
        cell: &crate::value::RoutineCell,
    ) -> crate::value::RoutineCell {
        let fresh = cell.forked();
        let wraps = self.dispatch.wraps.read();
        fresh.edit_wrappers(|chain| chain.retain(|(h, _)| wraps.static_handles.contains(h)));
        fresh
    }

    /// An owned copy of routine `data`'s wrap chain, if it has one: a caller
    /// runs the wrappers, which may wrap or unwrap in turn.
    // Cost: O(c), c = wrappers in the chain; O(1) when nothing was wrapped.
    pub(crate) fn wrap_chain_of(&self, data: &crate::value::SubData) -> Option<Vec<(u64, Value)>> {
        if !crate::value::RoutineCell::any_wrapped() {
            return None;
        }
        self.wrap_cell_of(data).wrappers()
    }
}

/// A wrap handle id no other wrap of this process has had, on any thread.
// Cost: O(1), one atomic increment.
pub(crate) fn next_wrap_handle_id() -> u64 {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
    NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

#[derive(Default)]
pub(crate) struct DispatchState {
    pub(crate) operator_assoc: std::sync::Arc<HashMap<String, String>>,
    /// Short-form infix operator sub names (`infix:<+>`, ...) that have ever
    /// been user-declared, regardless of package/associativity. Consulted as a
    /// cheap guard by the VM's native-arithmetic fast paths (`exec_add_op` and
    /// friends) so they only pay for a full multi-dispatch resolution lookup
    /// when a user override could plausibly exist, keeping the common
    /// no-override hot path (e.g. tight `Int + Int` loops) free of registry
    /// lookups.
    /// Each entry maps the operator name to the compilation units that declared
    /// it (`?FILE` at declaration time) or imported it with a `use`. An EMPTY
    /// file set means "provenance unknown, visible everywhere". An exported
    /// operator is lexically visible in the unit that imported it, and in no
    /// other unit (#9944), so an import records the importing unit here.
    ///
    /// The file set is what makes operator scoping lexical rather than dynamic:
    /// a `sub infix:<+>` declared in the main script must not override
    /// arithmetic inside an imported module (Test.rakumod's own counter
    /// arithmetic is the motivating case), and must still apply inside a
    /// main-script block even when a module routine is what invokes that block.
    /// See `Interpreter::user_infix_override`.
    pub(crate) user_declared_infix_ops: std::sync::Arc<HashMap<String, HashSet<Symbol>>>,
    /// The user candidates of built-in operators a block-scoped `use`
    /// imported, in scope for the op `OpCode::LexImportBuiltinOp` is running
    /// (ADR-8751 stage 2): `try_user_infix` answers from them first.
    pub(crate) lexical_operator_scopes: Vec<LexicalOperatorScope>,
    /// Set while a string interpolation folds its pieces through a user
    /// `infix:<~>` (`exec_string_concat_op`, #15932): an interpolation inside
    /// that candidate's own body stringifies plainly instead of re-entering it.
    pub(crate) string_concat_user_fold: bool,
    /// While a unit runs its CHECK-rewritten tree in place of its compiled
    /// program (#17501): the multi candidate keys the tree has (re)declared so
    /// far. The tree declares the program's own candidates again, each of which
    /// replaces the program's copy instead of joining it as a second, identical
    /// overload. `None` outside such a run.
    pub(crate) rewritten_unit_candidates: Option<HashSet<Symbol>>,
    /// Ids of the captured multi dispatchers currently being dispatched by
    /// name because their family only grew since the capture (#15925): a
    /// second entry for the same dispatcher (its by-name call resolving back
    /// to it) walks the captured candidates instead of recursing.
    pub(crate) grown_family_dispatch: Vec<u64>,
    /// Active proto bodies a `{*}` may dispatch from (#10746).
    pub(crate) proto_dispatch_stack: Vec<ProtoDispatchFrame>,
    /// How many method calls are in progress (the VM's method-call opcodes,
    /// and a proto's `{*}` running its winning candidate). A method has a
    /// dispatcher of its own, so a `{*}` reached through one does not reach an
    /// enclosing proto body: `ProtoDispatchFrame::method_depth` records the
    /// depth a proto body runs at.
    pub(crate) method_call_depth: u32,
    /// The dispatch token of the redispatch frame (a proto body's, a method
    /// wrapper chain's) whose own signature bind comes next. That bind takes
    /// it, and the containers its `|c` capture binds become the frame's
    /// arguments, so `{*}` / `callsame` redispatch with them (ADR-19693 D1;
    /// [`crate::runtime::Interpreter::hand_capture_containers`]).
    pub(crate) capture_handoff: Option<u64>,
    /// One-shot suppression of the user `postcircumfix:<[ ]>`/`<{ }>`
    /// multi-candidate probe in `exec_index_op_with_positional`. Set only
    /// while the *core* subscript routine (`builtin_postcircumfix_subscript`,
    /// what `&postcircumfix:<[ ]>` resolves to) drives that op: real Raku's
    /// CORE candidate performs native indexing and never re-enters the
    /// user's override, so a delegating candidate (`old-same SELF, $index`,
    /// the `Array::Rounded` idiom) must not recurse into itself. Consumed by
    /// the probe with `mem::take`, so it only ever masks the one immediately
    /// following dispatch, never a nested subscript evaluated underneath it.
    pub(crate) skip_postcircumfix_overload: bool,
    /// Armed (`Some(None)`) while a subscript ASSIGNMENT or binding runs a
    /// user `postcircumfix:<[ ]>`/`<{ }>` candidate to learn which element it
    /// addresses; the CORE subscript routine the candidate delegates to
    /// records the index it was handed (`Some(Some(index))`), and the store
    /// then goes to that index (`@a[1.5] = v` through Array::Rounded's
    /// rounding candidate, #16294).
    pub(crate) subscript_lvalue_capture: Option<Option<Value>>,
    /// When set, pseudo-method names (DEFINITE, WHAT, etc.) bypass native fast path.
    /// Used for quoted method calls like `."DEFINITE"()`.
    pub(crate) skip_pseudo_method_native: Option<String>,
    /// Set by multi-method resolution when two or more candidates are equally
    /// specific (an ambiguous dispatch). Consumed by the caller to raise an
    /// `X::Multi::Ambiguous` error instead of silently picking one.
    pub(crate) dispatch_ambiguous: bool,
    /// Set while a multi DISPATCHER wrap's terminal re-dispatch is running
    /// (`dispatcher_wrap::redispatch_after_dispatcher_wrap`): the method
    /// name plus the VM call-frame and routine-stack depths it was set at.
    /// The dispatcher-wrap check skips the chain only for a call of that
    /// name at exactly those depths, so the re-dispatch itself does not
    /// re-enter the wrapper while a nested call of the same method from
    /// inside the chosen candidate (deeper) is wrapped as usual.
    pub(crate) dispatcher_wrap_bypass: Option<(String, usize, usize)>,
    /// Stack of remaining multi dispatch candidates for callsame/nextsame/nextcallee.
    /// Each entry is (function_name, remaining_candidates, original_args,
    /// first_candidate_rw_params). The 4th element lists the FIRST (winning,
    /// compiled) candidate's scalar `is rw`/`is raw` positional params as
    /// (positional_arg_index, sigil-less_param_name); it stays fixed across the
    /// redispatch chain so a `nextsame`+rw redispatch can (a) pass the rw param's
    /// CURRENT value to the next candidate and (b) write the chain's final value
    /// back into the first candidate's VM local slot, instead of the first
    /// candidate's exit flush clobbering it with its own stale value (§D capstone).
    pub(crate) multi_dispatch_stack: Vec<MultiDispatchEntry>,
    pub(crate) method_dispatch_stack: Vec<MethodDispatchFrame>,
    /// Method calls whose deferral frame is not built yet, interleaved with
    /// `method_dispatch_stack` by `dispatch_token` (see `method_dispatch_lazy`).
    pub(crate) pending_method_dispatch: Vec<method_dispatch_lazy::PendingMethodDispatch>,
    /// Stack of samewith dispatch contexts, pushed whenever a multi sub,
    /// multi method, or proto is entered, popped on exit. ADR-0019 E9c-1:
    /// a single `Vec<SamewithContext>` — every push site funnels through
    /// `push_samewith_context`/`push_method_samewith_context`, so `args` can
    /// never desync from `name`/`invocant` the way the former separate
    /// `samewith_call_args_stack` could (see `SamewithContext`'s doc comment).
    pub(crate) samewith_context_stack: Vec<SamewithContext>,
    /// Metamodel-method dispatch contexts:
    /// (samewith_depth, receiver_class, method_name, args).
    /// Pushed alongside the samewith context when the receiver's MRO includes
    /// a builtin metamodel class (Metamodel::ClassHOW / Metamodel::GrammarHOW),
    /// so a `callsame` in a user HOW method that exhausts the user MRO can
    /// fall through to the NATIVE metamodel implementation (e.g. the default
    /// `find_method`), which is not represented as a `MethodDef` candidate.
    /// `samewith_depth` ties each entry to its samewith frame so the shared
    /// pop helper knows whether the top entry belongs to the frame being popped.
    pub(crate) metamodel_dispatch_stack: Vec<(usize, String, String, Vec<Value>)>,
    /// The routine `.wrap` tables: a world table shared live by every thread
    /// (ADR-17216 slice 3), so a wrap made on any thread is seen by a call on
    /// every other. Read with `wraps.read()`, write with
    /// [`DispatchState::write_wraps`] (which records the write in the
    /// specialization gate epoch, `crate::spec_gate`).
    pub(crate) wraps: super::world_cell::WorldCell<WrapTables>,
    /// Package-owned grammar rule declarations, published for every thread
    /// (`runtime::world_tokens`).
    pub(crate) world_tokens: std::sync::Arc<super::world_tokens::WorldTokenLog>,
    /// How many [`Self::world_tokens`] entries this thread has replayed.
    pub(crate) world_tokens_seen: usize,
    /// Stack of wrap dispatch frames for callsame/callwith inside wrappers.
    pub(crate) wrap_dispatch_stack: Vec<WrapDispatchFrame>,
    /// Monotonic counter stamped onto `wrap_dispatch_stack`/`method_dispatch_stack`/
    /// `multi_dispatch_stack` frames at push time (ADR-0019 E9b-0). callsame/nextsame/
    /// lastcall/nextcallee select the live frame with the HIGHEST token — the innermost
    /// dynamic dispatch context — instead of a fixed wrap-then-method-then-multi search
    /// order, so a method deferral nested inside a sub wrapper (or vice versa) resolves
    /// to its own chain instead of shadowing/being shadowed by the other stack.
    pub(crate) dispatch_token_counter: u64,
    /// One-shot chain-skip for callsame/callwith invoking the *original* sub
    /// (or an inner wrapper) of an active wrap dispatch: the very next
    /// `call_sub_value` on this sub id must run the sub directly instead of
    /// re-entering its wrap chain. Everything else — notably a *recursive*
    /// named call from inside the original body — re-enters the chain, the
    /// way Raku re-dispatches every fresh call of a wrapped sub.
    pub(crate) wrap_skip_once: Option<u64>,
    /// When set, a binding failure inside `call_compiled_closure` is returned
    /// raw instead of going through `enhance_binding_error`. The interpreter
    /// value-call carrier (`call_sub_value`) sets this around its
    /// compiled-routine fork (ADR-0019 C6d-4): a value call is never a
    /// compile-time-diagnosable call, so reclassifying its binding failure as
    /// a compile-flavored `X::TypeCheck::Argument` loses the runtime
    /// `X::TypeCheck::Binding` identity a sequence endpoint check relies on
    /// (roast S03-sequence/misc.t).
    pub(crate) suppress_binding_error_enhance: bool,
    /// The captured-dispatcher winner (`SubData::id`) whose nominal parameter
    /// types a keyed stage program already verified for exactly the arguments
    /// of the call about to run it (`call_captured_multi_winner`). The first
    /// `call_compiled_closure_in_unit` of that id takes it, so no nested call
    /// can ever see it; it is cleared again when the winner's call returns.
    pub(crate) nominal_verified_candidate: Option<u64>,
    /// One-shot, armed by `call_compiled_closure_in_unit` immediately before
    /// the winner's bind and taken at the bind's entry: this bind may skip the
    /// nominal `type_matches_value` of each plain parameter (the verdict was
    /// decided by the argument-type key). Never read by a nested call: it is
    /// back to `false` before any default expression or body runs.
    pub(crate) pending_nominal_verified: bool,
    pub(crate) method_dispatch_pure: bool,
    /// Registry function keys grouped by their BASE name — the index behind
    /// [`Interpreter::fn_keys_for_base`].
    ///
    /// Every candidate key a name-keyed dispatch can match (`Pkg::name`,
    /// `Pkg::name/<arity>`, `Pkg::name/<arity>:<types>`, `…__m<n>`) reduces to
    /// the same base name, so a candidate gather that used to iterate the whole
    /// functions map — several times per call, formatting a prefix `String` per
    /// package and resolving every key back to a `&str` — iterates a handful of
    /// keys instead. Filled on a miss — for every evicted base name at once
    /// when it can be (see `runtime::fn_keys_index`).
    ///
    /// Evicted per base name by `invalidate_fn_resolution_for_keys` (and
    /// wholesale by `invalidate_fn_resolution`), not polled against
    /// `fn_resolve_gen` like the other five dispatch caches — and audited
    /// against a fresh scan in debug builds, so a registry mutation that misses
    /// its invalidation fails CI rather than silently mis-dispatching.
    pub(crate) fn_keys_by_base: rustc_hash::FxHashMap<Symbol, std::sync::Arc<[Symbol]>>,
    /// Which base names `fn_keys_by_base` can answer without a scan: see
    /// `runtime::fn_keys_index`.
    pub(crate) fn_keys_index: fn_keys_index::FnKeysIndexState,
    /// Each base name's own generation, bumped with its `fn_keys_by_base`
    /// eviction: what the multi family memos are validated by when the whole
    /// map's generation moved (`runtime::family_gen_cache`, ADR-12529 §2.4).
    pub(crate) fn_family_gens: family_gen_cache::FamilyGens,
    /// Names declared with an empty-signature proto (`proto bar {*}`). Such a
    /// proto's signature gates the whole multi dispatch: any call with
    /// positional arguments "will never work with signature of the proto ()"
    /// (rakudo rejects it at compile time). Populated at proto registration;
    /// checked cheaply (guarded by `is_empty()`) on each call.
    pub(crate) empty_sig_proto_names: std::collections::HashSet<Symbol>,
    /// Fingerprint of the sub declaration this registrar last installed under
    /// each `package::name` (single, non-multi) routine key, together with the
    /// exact `FunctionDef` it installed. A re-executed `RegisterSub` whose
    /// compile-time fingerprint matches -- AND whose recorded definition is
    /// still the one the registry holds -- is an idempotent no-op (see
    /// [`crate::ast::sub_registration_fingerprint`]), so the registrar can
    /// return early without re-deriving the FunctionDef and without
    /// invalidating the resolution caches.
    ///
    /// The recorded `Arc` is what makes the identity check exact. This map is
    /// name-keyed and is NOT updated by `restore_routine_registry`, which puts
    /// a whole snapshot of `registry.functions` back when a routine scope ends
    /// -- so after an inner `sub r` of routine A returns, the key `Pkg::r` can
    /// again hold a DIFFERENT routine B's inner `sub r`, while this map still
    /// names A's. A presence-only check ("something is installed under this
    /// name") then wrongly reports A's declaration as already installed and
    /// leaves B's definition live inside A's body. `Digest::SHA2` is the real
    /// case: `sha256` and `sha512` each declare `rotr`/`Σ0`/`Σ1`/`σ0`/`σ1`, and
    /// `sha256` silently computed with `sha512`'s 64-bit rotations.
    pub(crate) registered_fn_fingerprints:
        rustc_hash::FxHashMap<Symbol, (u64, std::sync::Arc<FunctionDef>)>,
    /// A hoisted module-mainline multi and its source-order twin share a plan.
    /// The first pass records the exact candidate Arcs; the second may skip
    /// deriving the same candidate only while all those Arcs remain installed.
    /// Entries are scoped to the running compiled code and removed at its end.
    pub(crate) registered_multi_twins: RegisteredMultiTwins,
    /// The module mainline whose hoisted multi registrations may be paired
    /// with their source-order registrations. Nested loads restore the outer
    /// code identity when they return.
    pub(crate) registered_multi_twin_code: Option<usize>,
    /// The fully-qualified names of the `sub`s of the program the parse
    /// installed for parse-time code that needed them (ADR-19959 slice 1):
    /// the unit's own registration of such a declaration keeps the installed
    /// routine, once.
    pub(crate) parse_installed_subs: rustc_hash::FxHashSet<Symbol>,
    /// The qualified names (`Q::x`) of the `our sub`s a parse-time compose
    /// of a package installed in its stash (ADR-20414 B1): a parse-time
    /// `BEGIN` calls one by that name.
    pub(crate) parse_package_subs: rustc_hash::FxHashSet<Symbol>,
    /// The fully-qualified names of the program's packages the parse
    /// composed when it closed them (ADR-19959 slice 2): the unit's own
    /// `RegisterDecl` of such a declaration adopts the composed package.
    pub(crate) parse_composed_packages: rustc_hash::FxHashSet<Symbol>,
    /// Role declaration sites composed during parsing. A role group can
    /// declare several candidates under one package name, so name membership
    /// alone cannot identify which registration the unit must adopt.
    pub(crate) parse_composed_role_decls: rustc_hash::FxHashMap<u64, (u64, usize)>,
    /// The value names of the program's top-level enums the parse composed
    /// (ADR-20414): a parse-time `BEGIN` reaches each as a term, as it
    /// reaches the enum's type through `parse_composed_packages`.
    pub(crate) parse_composed_enum_values: rustc_hash::FxHashSet<Symbol>,
    /// The packages the parse of the `EVAL` being compiled composed: its
    /// redeclaration check takes each for the unit's own declaration.
    pub(crate) eval_unit_composed: Vec<Symbol>,
    /// Declaration sites (fully-qualified name, compile-time site fingerprint)
    /// that registered a yada-stub routine. A `RegisterSub` executes both
    /// hoisted at block top and in place, so a stub's in-place re-arrival can
    /// find its name already overwritten by the real definition (which the
    /// stub forward-declared); membership here identifies that re-arrival as
    /// an idempotent no-op, while a textually NEW stub after a definition (a
    /// different site, different fingerprint) still raises X::Redeclaration.
    pub(crate) registered_stub_decl_sites: std::sync::Arc<rustc_hash::FxHashSet<(Symbol, u64)>>,
    /// Derive-once cache: a declaration is parsed into a `FunctionDef` exactly
    /// once, then shared. Keyed by the routine's fully-qualified name
    /// (`package::name`), the value is `(declaration fingerprint, Arc<FunctionDef>)`.
    /// A `my sub` inside a routine is removed from the registry when the routine
    /// returns (lexical-scope snapshot/restore) and re-installed on the next call;
    /// without this cache that re-install would re-run the full AST→FunctionDef
    /// derivation (auto-signature scan, validation, body clone) every call. With
    /// it, the re-install is a cheap `Arc` clone of the already-derived definition.
    /// The key is the FQ name (not the fingerprint) so two distinct subs that share
    /// an identical body but differ in name never alias; the stored fingerprint is
    /// re-checked on lookup so a redefined body at the same name re-derives.
    pub(crate) prepared_fn_defs: HashMap<Symbol, (u64, Arc<FunctionDef>)>,
    /// The one `(type-name address, method, receiver NaN-box word)` whose user
    /// augmentation [`Interpreter::native_lever_a_user_override_sym`] must not
    /// report while a deferral out of that augmentation runs the builtin
    /// method as its final candidate (#10198); see
    /// `builtins_dispatch_next_core`. Keyed by receiver identity so a nested
    /// call on another receiver still reaches the user method.
    pub(crate) native_base_bypass: Option<(usize, Symbol, u64)>,
    /// The multi families whose dispatcher code value (`&trait_mod:<is>`
    /// exported by `sub EXPORT`) a by-name call is running right now. That
    /// call re-enters resolution of the family, so a nested by-name call of
    /// the same family that found no candidate must not retry through the
    /// dispatcher again: see `Interpreter::is_live_family_dispatcher`.
    pub(crate) family_dispatchers_in_flight: Vec<Symbol>,
}

impl DispatchState {
    /// Apply `f` to the `.wrap` tables and publish the result. Any write may
    /// install the first wrap, so it counts in the specialization gate epoch
    /// (`crate::spec_gate`), after the write.
    // Cost: as `WorldCell::write`.
    pub(crate) fn write_wraps<R>(&self, f: impl FnOnce(&mut WrapTables) -> R) -> R {
        let result = self.wraps.write(f);
        crate::spec_gate::note_change();
        result
    }

    /// The state a spawned thread starts with: no dispatch in progress, but
    /// the program's operator tables carried over and its `.wrap` tables
    /// shared (a wrap made on any thread is seen on every thread).
    // Cost: O(1) for the shared wrap tables; the `Arc`-held operator tables
    // are refcount bumps.
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self {
            operator_assoc: self.operator_assoc.clone(),
            user_declared_infix_ops: self.user_declared_infix_ops.clone(),
            wraps: self.wraps.share(),
            world_tokens: std::sync::Arc::clone(&self.world_tokens),
            // The parent's routine tables are the child's snapshot, so the
            // child has replayed what the parent had.
            world_tokens_seen: self.world_tokens_seen,
            // Stub-site knowledge is declaration-shape knowledge, not run
            // state: carry it into the thread so a routine registered on the
            // parent (stub hoisted, then defined) does not re-raise
            // X::Redeclaration when the thread re-executes the block.
            registered_stub_decl_sites: self.registered_stub_decl_sites.clone(),
            // `samewith` is lexical (it re-dispatches `&?ROUTINE`): a block
            // the routine hands to a worker (`.hyper.map`, `start`) still
            // re-dispatches that routine there (#20311).
            samewith_context_stack: self.samewith_context_stack.last().cloned().into_iter().collect(),
            ..Default::default()
        }
    }
}
