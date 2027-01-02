use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::symbol::Symbol;
use crate::value::FunctionDefHostExt;

/// Process-global L2 behind the per-interpreter `otf_compile_cache`, keyed by
/// the same `(body fingerprint ^ package)` key. See the L2 comment in
/// [`Interpreter::otf_compile_function_def`] for why it exists (spawn-heavy
/// loops re-OTF-compiling per task) and the `state` exclusion that keeps it
/// semantics-preserving. Guarded by a plain `Mutex`: it is touched only on the
/// per-interpreter cache's MISS path (once per body per interpreter), never per
/// call.
fn global_otf_cache() -> &'static std::sync::Mutex<rustc_hash::FxHashMap<u64, Arc<CompiledFunction>>>
{
    static CACHE: std::sync::OnceLock<
        std::sync::Mutex<rustc_hash::FxHashMap<u64, Arc<CompiledFunction>>>,
    > = std::sync::OnceLock::new();
    CACHE.get_or_init(|| std::sync::Mutex::new(rustc_hash::FxHashMap::default()))
}

impl Interpreter {
    /// Record a deprecation event for a compiled function if it has deprecation info.
    ///
    /// Every call on the hottest dispatch path runs this, and virtually no
    /// routine is deprecated -- so only the `is_some` test belongs at the call
    /// site. The body (an env lookup by name plus a `String` build) is outlined
    /// `#[cold]` so it neither costs a call nor reserves stack slots in
    /// `call_compiled_function_positional_light_at`'s frame.
    #[inline]
    pub(super) fn record_cf_deprecation(&self, cf: &CompiledFunction) {
        if cf.deprecated_info.is_some() {
            self.record_cf_deprecation_cold(cf);
        }
    }

    #[cold]
    #[inline(never)]
    fn record_cf_deprecation_cold(&self, cf: &CompiledFunction) {
        let Some((kind, name, package, msg)) = cf.deprecated_info.as_ref() else {
            return;
        };
        let cl = self.pending_callsite_line();
        let file = self
            .env()
            .get("*PROGRAM-NAME")
            .map(|v| v.deref_container().to_string_value())
            .unwrap_or_default();
        let line = cl.unwrap_or(self.cur_source_line);
        crate::runtime::deprecation::record_deprecation(kind, name, package, msg, &file, line);
    }

    /// Cached version of the Interpreter-native [`Self::has_multi_candidates`].
    /// Uses `fn_resolve_gen` for invalidation so it's O(1) on cache hit.
    pub(super) fn has_multi_candidates_cached(&mut self, name: &str) -> bool {
        self.has_multi_candidates_cached_sym(Symbol::intern(name))
    }

    /// `has_multi_candidates_cached` for a callsite that already holds the
    /// name's pre-interned `Symbol` (every `CallFunc` does, via
    /// `CompiledCode::const_sym`).
    ///
    /// Keyed by [`Self::bare_name_ctx_key`] — `(current_package, innermost
    /// lexical_package, name)` — the same shape `has_declared_function_cached`
    /// and `has_multi_function_cached` already use, not by the bare name
    /// alone: the underlying [`Self::has_multi_candidates`] answer depends on
    /// `bare_name_packages_syms()`, which is scope-sensitive, so a name-only
    /// key let one package's answer leak into every other package's (#7539) —
    /// see the doc comment on [`ResolutionCaches::multi_candidates_cache`](crate::runtime::resolution_caches::ResolutionCaches::multi_candidates_cache).
    pub(crate) fn has_multi_candidates_cached_sym(&mut self, sym: Symbol) -> bool {
        // A scoped family's answer depends on the executing compunit, which
        // the key does not carry (#11004, `runtime/unit_multi_scope.rs`).
        if self.module.operator_has_import_scope_sym(sym) {
            return self.has_multi_candidates(sym.as_str());
        }
        let generation = self.caches.fn_resolve_gen;
        let key = self.bare_name_ctx_key(sym);
        if let Some(cached) = self
            .caches
            .multi_candidates_cache
            .get(generation, &key, || {
                self.dispatch.fn_family_gens.of_name(sym)
            })
        {
            return cached;
        }
        let result = self.has_multi_candidates(sym.as_str());
        self.caches.multi_candidates_cache.insert(
            generation,
            self.caches.fn_resolve_gen,
            || self.dispatch.fn_family_gens.of_name(sym),
            key,
            result,
        );
        result
    }

    /// The bare-name lookup context a `has_proto` / `has_declared_function` /
    /// `has_multi_function` answer depends on: `bare_name_packages()` is fully
    /// determined by the current package and the innermost routine frame's
    /// lexical package, so `(those two, name)` is a sound memo key.
    #[inline]
    pub(crate) fn bare_name_ctx_key(&self, name_sym: Symbol) -> (Symbol, Option<Symbol>, Symbol) {
        (
            self.current_package_sym(),
            self.routine_stack_top().and_then(|f| f.lexical_package),
            name_sym,
        )
    }

    /// Cached [`Self::has_proto`]. The uncached probe runs 3+ times per
    /// `CallFunc` dispatch and pays a `Vec<String>` allocation plus two
    /// `format!`s per candidate package each time — it profiled as the
    /// `alloc::fmt::format` + `StrSearcher::new` + malloc cluster on the
    /// ripemd hot loop. Invalidated by `Registry::proto_generation()`;
    /// package-context sensitivity is carried in the key (see
    /// [`Self::bare_name_ctx_key`]), so this is strictly conservative.
    pub(crate) fn has_proto_cached(&mut self, name: &str) -> bool {
        self.has_proto_cached_sym(name, Symbol::intern(name))
    }

    /// [`Self::has_proto_cached`] for a caller that already holds the
    /// callsite name's `Symbol` (every `CallFunc`-shaped site does, via
    /// [`crate::opcode::CompiledCode::const_sym`]), so the cache key does not
    /// re-hash a string constant it already had ([#8690](https://github.com/tokuhirom/mutsu/issues/8690)).
    pub(crate) fn has_proto_cached_sym(&mut self, name: &str, name_sym: Symbol) -> bool {
        // A scoped family's answer depends on the executing compunit, which
        // this key does not carry (#11004, `runtime/unit_multi_scope.rs`);
        // the memo keyed by the deciding units answers it (#15786).
        if self.module.operator_has_import_scope_sym(name_sym) {
            return self.has_proto_memoized(name, name_sym);
        }
        let pgen = self.types.routines().proto_generation();
        if self.caches.has_proto_cache_gen != pgen {
            self.caches.has_proto_cache.clear();
            self.caches.has_proto_cache_gen = pgen;
        }
        let key = self.bare_name_ctx_key(name_sym);
        if let Some(&cached) = self.caches.has_proto_cache.get(&key) {
            return cached;
        }
        let result = self.has_proto(name);
        self.caches.has_proto_cache.insert(key, result);
        result
    }

    /// Cached [`Self::has_declared_function`]; guarded by `fn_resolve_gen`
    /// like `multi_candidates_cache`, with the package context in the key.
    pub(crate) fn has_declared_function_cached(&mut self, name: &str) -> bool {
        self.has_declared_function_cached_sym(name, Symbol::intern(name))
    }

    /// [`Self::has_declared_function_cached`] for a caller that already holds
    /// the callsite name's `Symbol` — see [`Self::has_proto_cached_sym`]
    /// ([#8690](https://github.com/tokuhirom/mutsu/issues/8690)).
    pub(crate) fn has_declared_function_cached_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
    ) -> bool {
        self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
            name_sym,
        ));
        // With a spliced prelude the answer also depends on which compunit is
        // executing (`prelude_visible_here`), which the key does not carry —
        // answer uncached then rather than leak one unit's answer into another.
        if self.module.has_prelude_functions() || self.module.is_unit_scoped_routine_sym(name_sym) {
            return self.has_declared_function(name);
        }
        let generation = self.caches.fn_resolve_gen;
        let key = self.bare_name_ctx_key(name_sym);
        if let Some(&cached) = self.caches.declared_fn_cache.get(generation, &key) {
            return cached;
        }
        let result = self.has_declared_function(name);
        self.caches
            .declared_fn_cache
            .insert(generation, key, result);
        result
    }

    /// Cached [`Self::has_multi_function`]; guarded by `fn_resolve_gen`, with
    /// the package context in the key. The uncached probe resolves EVERY
    /// registry function key to a `String` and prefix-compares it, per call.
    pub(crate) fn has_multi_function_cached(&mut self, name: &str) -> bool {
        self.has_multi_function_cached_sym(name, Symbol::intern(name))
    }

    /// [`Self::has_multi_function_cached`] for a caller that already holds
    /// the callsite name's `Symbol` — see [`Self::has_proto_cached_sym`]
    /// ([#8690](https://github.com/tokuhirom/mutsu/issues/8690)).
    pub(crate) fn has_multi_function_cached_sym(&mut self, name: &str, name_sym: Symbol) -> bool {
        // A scoped family's answer depends on the executing compunit, which
        // the key does not carry (#11004, `runtime/unit_multi_scope.rs`).
        if self.module.operator_has_import_scope_sym(name_sym) {
            return self.has_multi_function(name);
        }
        let generation = self.caches.fn_resolve_gen;
        let key = self.bare_name_ctx_key(name_sym);
        if let Some(&cached) = self.caches.multi_fn_cache.get(generation, &key) {
            return cached;
        }
        let result = self.has_multi_function(name);
        self.caches.multi_fn_cache.insert(generation, key, result);
        result
    }

    /// Try compiled function dispatch first, then native, then on-the-fly compile,
    /// then interpreter fallback. Returns the result of whichever path succeeds.
    pub(super) fn call_function_compiled_first(
        &mut self,
        name: &str,
        mut args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let name_sym = crate::symbol::Symbol::intern(name);
        // The base-name negative gate (#5574), asked once: when no registry key
        // carries this name no user routine can answer, so both resolutions
        // below -- `find_compiled_function` (which needs the registry's own
        // resolution to name a def) and `resolve_function_with_types` (which
        // starts with this very gate) -- would only report a miss. A builtin
        // operator called through a code value (`my $c = &[cmp]; $c(1, 2)`)
        // paid ~5k Ir for those two misses before reaching its native handler.
        // A `proto` with no candidates lives in its own map and is answered
        // by `resolve_function_with_types` ahead of that gate, so it counts.
        let user_routine_possible = self.fn_base_name_registered_sym(name, name_sym)
            || self.has_proto_cached_sym(name, name_sym);
        if user_routine_possible
            && let Some(cf) = self.find_compiled_function(compiled_fns, name, name_sym, &args)
        {
            let pkg_sym = self.current_package_sym();
            // Prefer the routine's own nested-sub table over the caller's
            // (ADR-0019 C6e-3c) — see `compile_and_call_function_def`.
            let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
            return self.call_compiled_function_named(
                cf,
                args,
                fns,
                pkg_sym,
                name_sym,
                &crate::runtime::call_site::CallSite::none(),
            );
        }
        if let Some(native_result) = self.try_native_function(name_sym, &mut args, 0) {
            return native_result;
        }
        // Try resolving the function definition and compiling on-the-fly.
        // Skip functions that need special interpreter handling.
        if user_routine_possible
            && !self.is_interpreter_handled_function(name)
            && let Some(def) = loan_env!(self, resolve_function_with_types(name, &args))
                .ok()
                .flatten()
        {
            // Prefer the cross-thread shared captured body for a `state`-bearing
            // module sub so its `state` cell stays shared across threads (the
            // per-call OTF recompile below gives each thread a distinct cell).
            if let Some(shared) = self.imported_state_body_for_def(&def) {
                return self.call_shared_state_body(
                    &shared,
                    args,
                    compiled_fns,
                    def.package,
                    def.name,
                    &crate::runtime::call_site::CallSite::none(),
                );
            }
            if crate::qualified::is_qualified(name_sym) {
                return self.compile_and_call_qualified_def(&def, args, compiled_fns);
            }
            return self.compile_and_call_function_def(&def, args, compiled_fns);
        }
        // Builtin operator-as-function `infix:<op>(...)` (e.g. `&infix:<+>`, the
        // routine `[+]`/hyper/`reduce` lower to). Any user-defined operator was
        // already resolved above (compiled_fns / OTF), so reaching here means the
        // builtin operator — dispatch it straight to the native `call_infix_routine`
        // handler instead of recording a tree-walk fallback. This mirrors
        // `call_function_fallback`'s infix arm exactly (the big `call_function` match
        // has no infix arm, so both reach the same `call_infix_routine` on the same
        // `self`); `sanitize_call_args` only strips the Test callsite marker, which
        // operator routines never carry, so the result is byte-identical. §D state
        // ownership: the operator handlers are native Rust on the VM's own state.
        if let Some(op) = name
            .strip_prefix("infix:<")
            .and_then(|s| s.strip_suffix('>'))
        {
            return self.call_infix_routine(Self::normalize_unicode_infix(op), &args);
        }
        // File/FS builtin function (`slurp`/`open`/…): user subs were resolved above
        // (compiled_fns / OTF), so dispatch the builtin natively on the VM-owned
        // io_handles + filesystem instead of recording a tree-walk fallback
        // (§D state ownership ③, function forms). Byte-identical to call_function's
        // IO arms (same `builtin_*` impls, same `self`).
        if let Some(result) = self.try_native_io_function(name, &args) {
            return result;
        }
        // Pure list/coercion builtin function (`val`/`list`/`slip`/`hash`): user subs
        // resolved above, so dispatch the builtin natively instead of a tree-walk
        // fallback (§D(b) dispatch chain). Byte-identical to call_function's arms.
        if let Some(result) = self.try_native_collection_function(name, &args) {
            return result;
        }
        // Code-variable calls (e.g. a callback invoking a proto passed as
        // `&name`) arrive here rather than through `exec_call_func_op`'s
        // bytecode-first proto dispatch. Keep non-trivial proto bodies on the
        // same compiled path for both call forms, before runtime name lookup.
        if let Some(result) = self.vm_try_run_nontrivial_proto_body(
            name,
            args.clone(),
            compiled_fns,
            &crate::runtime::call_site::CallSite::none(),
        ) {
            return result;
        }
        // CARRIER: the runtime entry answers native routines and resolves
        // dynamic names such as EVAL and pseudo-packages. Once it selects a
        // Raku routine, that routine runs through the compiled call entry.
        if is_interpreter_carrier_function(name) {
            crate::vm::vm_stats::record_function_carrier(name);
        } else {
            crate::vm::vm_stats::record_function_fallback(name);
        }
        self.vm_call_function(name, args)
    }

    /// Compile a FunctionDef on-the-fly to bytecode and execute via the Interpreter.
    /// This avoids the interpreter's tree-walking execution path.
    /// Compile a `FunctionDef` on-the-fly to a `CompiledFunction`, caching by the
    /// body fingerprint (+ package, which scopes compile-time pseudo-variables
    /// like `$?PACKAGE`). Caching is essential to preserve state-variable identity
    /// across calls. Shared by `compile_and_call_function_def` and the non-trivial
    /// proto-body runner (ledger §D, multi-dispatch VM-ization), so both go through
    /// the same compile/cache path.
    pub(crate) fn otf_compile_function_def(
        &mut self,
        def: &crate::ast::FunctionDef,
    ) -> Arc<CompiledFunction> {
        self.otf_compile_function_def_in_sets(def, &[])
    }

    /// [`Self::otf_compile_function_def`] for a routine of a unit whose
    /// top-level `use`s fill the import sets `import_sets` (innermost first):
    /// its calls to an imported routine resolve through them
    /// (`OpCode::LexImportCall`, ADR-8751), as they do in the body the unit's
    /// own compile makes.
    // Cost: as `otf_compile_function_def`.
    pub(crate) fn otf_compile_function_def_in_sets(
        &mut self,
        def: &crate::ast::FunctionDef,
        import_sets: &[Symbol],
    ) -> Arc<CompiledFunction> {
        let fingerprint = def.body_fingerprint();
        // The key discriminates (body, defining package), and both halves are
        // already integers: the fingerprint is memoized on the def, and the
        // package is an interned `Symbol`, so its id identifies its string
        // exactly. Mixing them is a couple of ALU ops.
        //
        // It used to SipHash the fingerprint plus a freshly allocated package
        // `String`. That is per *call* for a caller with no plan-attached
        // bytecode — a user `infix:` operator in a reduce recompiled nothing but
        // still paid the hash on every step, which profiled as 2.6% of a
        // `[mm] 1 .. 200` run (ADR-0019 C6d-1).
        let cache_key = fingerprint
            ^ (def.package.id() as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15)
            ^ if def.is_hidden_from_backtrace {
                0xD6E8_FEB8_6659_FD93
            } else {
                0
            }
            // A body compiled inside import sets differs from the same body
            // outside them.
            ^ import_sets.iter().fold(0u64, |acc, set| {
                (acc.rotate_left(7) ^ set.id() as u64).wrapping_mul(0xA24B_AED4_963E_E407)
            });
        if let Some(cached) = self.caches.otf_compile_cache.get(&cache_key) {
            return cached.clone();
        }
        // L2: process-global content-addressed cache. A spawned task starts with
        // an EMPTY per-interpreter cache, so a spawn-heavy loop (Digest::RIPEMD's
        // per-block `start`) re-OTF-compiled the same sub in every task — each
        // recompile is a fresh `CompiledCode` identity, which resets the chunk's
        // JIT hotness state (`JitCodeState` clones to default) and re-stamps
        // `BEGIN` site memos, so the hot body re-paid the interpreter warmup AND
        // a Cranelift compile per task while never accumulating heat. Body
        // identity is only semantically observable through `state` cells (a
        // per-thread body gives per-thread cells), so `state`-declaring defs
        // stay per-interpreter and everything else shares one body process-wide
        // — the same sharing `imported_compiled_fns` and plan-attached
        // `def.compiled` bodies already do.
        let shareable = !Self::routine_body_facts(def).declares_state && import_sets.is_empty();
        if shareable && let Some(cached) = global_otf_cache().lock().unwrap().get(&cache_key) {
            let cached = Arc::clone(cached);
            self.caches
                .otf_compile_cache
                .insert(cache_key, Arc::clone(&cached));
            return cached;
        }
        let pkg = def.package.resolve();
        // `compiler` compiles ONLY `def`'s own body, so anything it accumulates
        // in `compiled_functions` is exactly this routine's own nested-sub
        // subtree — attach it below so a later detached-value call of this
        // routine can resolve its nested `RegisterSub` keys (ADR-0019 C6e-3c).
        let (cc, own_compiled_fns) = {
            // The body belongs to the unit the routine was declared in, not to
            // whichever unit's code happens to call it first: stamp the chunks
            // (and the closures nested in them) with the def's file, or a
            // module routine first called from the script is attributed to the
            // script (and its `sub EXPORT` overrides then leak into it).
            let _unit_file = crate::unit_source_file::UnitSourceFileGuard::enter(
                def.source_file
                    .as_deref()
                    .map(crate::symbol::Symbol::intern)
                    .or_else(crate::unit_source_file::current),
            );
            let mut compiler = crate::compiler::Compiler::new();
            compiler.set_detached_from_scopes();
            if !crate::qualified::is_global_package(def.package) {
                compiler.set_current_package(pkg.to_string());
            }
            // Resolve $?DISTRIBUTION from the function's defining package (or an
            // enclosing module's distribution for a nested package / role method).
            compiler.current_distribution = self.module.resolve_package_distribution(&pkg);
            if !import_sets.is_empty() {
                compiler.seed_lexical_import_chain(import_sets.to_vec());
            }
            let cc = compiler.compile_routine_closure_body(
                &def.params,
                &def.param_defs,
                &def.body,
                def.is_rw || def.is_raw,
            );
            (cc, compiler.take_compiled_functions())
        };
        let mut own_compiled_fns = own_compiled_fns;
        own_compiled_fns.stamp_source_file(def.source_file.clone());
        let deprecated_info = def.deprecated_message.as_ref().map(|msg| {
            let kind = def.declarator.callable_type().unwrap_or("Sub");
            (
                kind.to_string(),
                def.name.resolve(),
                def.package.resolve(),
                msg.clone(),
            )
        });
        let mut cf = CompiledFunction {
            code: std::sync::Arc::new(cc),
            frame_needs_memo: Default::default(),
            positional_prologue_memo: Default::default(),
            source_file: def.source_file.clone(),
            params: def.params.clone(),
            param_defs: def.param_defs.clone(),
            return_type: def.return_type.clone(),
            // Compiled here without the declaration's scopes in view.
            return_spec_capture_free: false,
            return_spec_is_import: false,
            return_spec_cache: Default::default(),
            fingerprint,
            empty_sig: def.empty_sig,
            is_rw: def.is_rw,
            is_raw: def.is_raw,
            is_hidden_from_backtrace: def.is_hidden_from_backtrace,
            uses_return_rw: crate::opcode::body_uses_return_rw(&def.body),
            keeps_returned_proxy: false,
            has_rw_positional_param: false,
            has_raw_positional_param: false,
            has_copy_positional_param: false,
            aggregate_positional_params: 0,
            is_cached: def.is_cached,
            param_local_slots: None,
            params_fill_frame: false,
            has_inner_subs: false,
            inner_subs_are_closures: false,
            declares_inner_routines: false,
            captured_fatal_mode: false,
            named_call_plan: None,
            deprecated_info,
            trir: None,
            multi_trir: None,
            declared_locals: None,
            param_name_syms: Vec::new(),
            param_fast_types: Vec::new(),
            param_itemize_on_bind: Vec::new(),
            param_const_fills: Vec::new(),
            light_required_positionals: None,
            light_full_arity_only: false,
            return_fast_type: None,
            return_smiley: None,
            return_definite_const: None,
            block_phasers: None,
            package: pkg,
            compiled_fns: (!own_compiled_fns.is_empty())
                .then(|| std::sync::Arc::new(own_compiled_fns)),
            memo_cache: std::sync::Arc::new(std::sync::Mutex::new(Vec::new())),
            package_sym_cache: std::sync::OnceLock::new(),
            source_file_sym_cache: std::sync::OnceLock::new(),
            package_routine_scoped_cache: std::sync::OnceLock::new(),
            outer_var_reads_cache: std::sync::OnceLock::new(),
            names_self_or_closes_cache: std::sync::OnceLock::new(),
        };
        cf.precompute_param_local_slots();
        cf.precompute_named_call_plan(crate::runtime::named_fast_fill);
        cf.precompute_param_name_syms();
        cf.detect_inner_subs();
        cf.compute_declared_locals();
        let cf = Arc::new(cf);
        // Publish through the global cache first and keep its winner: two tasks
        // racing the same compile converge on ONE body identity, so later tasks
        // (and the JIT hotness counters on that body) all share it.
        let cf = if shareable {
            Arc::clone(
                global_otf_cache()
                    .lock()
                    .unwrap()
                    .entry(cache_key)
                    .or_insert(cf),
            )
        } else {
            cf
        };
        self.caches
            .otf_compile_cache
            .insert(cache_key, Arc::clone(&cf));
        cf
    }

    pub(crate) fn compile_and_call_function_def(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        self.compile_and_call_function_def_at(
            def,
            args,
            compiled_fns,
            None,
            &crate::runtime::call_site::CallSite::none(),
        )
    }

    /// [`Self::compile_and_call_function_def`] for a def resolved through a
    /// package-qualified name (`RA::pp`), which is never cached as what its
    /// bare name means at the callsite: nothing resolved the bare name here.
    /// A proto re-exported as a stash value (`use List::AllUtils :all` hands
    /// out `List::MoreUtils`' protos that way) is called through its
    /// qualified name from a scope where its candidates are not visible, so
    /// the name cache's own multi check passed, the first winning candidate
    /// was cached under `pp`, and every later `pp(...)` ran it whatever the
    /// argument types.
    pub(crate) fn compile_and_call_qualified_def(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        self.compile_and_call_function_def_inner::<true>(
            def,
            args,
            compiled_fns,
            None,
            None,
            &crate::runtime::call_site::CallSite::none(),
        )
    }

    /// [`Self::compile_and_call_qualified_def`] for a routine nothing matched
    /// against these arguments: a lexically imported plain routine is called
    /// as it stands, so its `where` clauses still have to run at the bind
    /// (they are not an earlier candidate match's verdict).
    // Cost: O(1) on top of the call.
    pub(crate) fn compile_and_call_unmatched_qualified_def(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        self.compile_and_call_function_def_inner::<false>(
            def,
            args,
            compiled_fns,
            None,
            None,
            &crate::runtime::call_site::CallSite::none(),
        )
    }

    /// [`Self::compile_and_call_function_def`] for a `CallFunc` whose
    /// positional-only arguments came straight off `caller`'s code stack, as
    /// they were before normalization (`VarRef`-tagged). That is what lets a
    /// TRIR routine run its chunk on this, its resolving call
    /// (`trir/entry_values.rs`): an `is rw` argument names a slot of that code.
    pub(crate) fn compile_and_call_function_def_at(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        caller: Option<(&CompiledCode, &[Value])>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        self.compile_and_call_function_def_inner::<true>(
            def,
            args,
            compiled_fns,
            caller,
            Some(def.name),
            site,
        )
    }

    /// Whether `def`'s own package registers multi candidates of its name:
    /// a qualified call (`Mod::f`) of one resolves per argument types, so it
    /// is never cached by name. The bare-name probe asks the calling scope's
    /// packages, which a qualified name may not be among.
    // Cost: O(k), k = registered keys sharing the name's base; once per
    // uncached qualified call.
    fn def_package_has_multi_candidates(&mut self, def: &crate::ast::FunctionDef) -> bool {
        let name = def.name.resolve();
        let keys = self.fn_keys_for_base(&name);
        self.types
            .routines()
            .has_multi_candidates(Some(&keys), &[def.package], &name)
    }

    /// [`Self::compile_and_call_function_def_at`] for a call site that names
    /// the routine `callsite_name`: a def it resolved through a
    /// package-qualified name (`RE::name`) is never cached as what its bare
    /// name means in the calling package (#13873); it is cached under the
    /// qualified name itself, which the call site looks up (#22850).
    ///
    /// `WHERE_VERDICT_KNOWN` says that resolving `def` checked its `where`
    /// clauses against `args`; an `only` sub is resolved by name alone, and
    /// its bind checks them.
    // Cost: O(1) on top of the call.
    pub(crate) fn compile_and_call_function_def_named<const WHERE_VERDICT_KNOWN: bool>(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        caller: Option<(&CompiledCode, &[Value])>,
        callsite_name: Symbol,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        self.compile_and_call_function_def_inner::<WHERE_VERDICT_KNOWN>(
            def,
            args,
            compiled_fns,
            caller,
            // A bare spelling caches under the def's own name, as before.
            Some(if crate::qualified::is_qualified(callsite_name) {
                callsite_name
            } else {
                def.name
            }),
            site,
        )
    }

    fn compile_and_call_function_def_inner<const WHERE_VERDICT_KNOWN: bool>(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        caller: Option<(&CompiledCode, &[Value])>,
        cache_name: Option<Symbol>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        if let Some(code) = def.dispatchee() {
            return self.call_value_dispatchee_def(def, code.clone(), args, compiled_fns);
        }
        // Use the pending callsite line for deprecation tracking,
        // since ?LINE in env may not reflect the call site yet.
        let callsite_line = crate::runtime::Interpreter::peek_callsite_line(&args)
            .or_else(|| self.pending_callsite_line());
        // The call site's argument-source names belong to this call's own
        // binder only. Held here and handed back right before it, so neither
        // a TRIR run nor a light call below (which never consume them) leaves
        // them for an unrelated nested call to bind against (mutsu#10520).
        let arg_sources = self.dispatch.take_pending_call_arg_sources();
        loan_env!(
            self,
            check_deprecation_for_def_with_line(def, callsite_line)
        );
        // `def.name` / `def.package` are already interned; only the probes
        // below that still take `&str` need the text form (#7766).
        let name = def.name.resolve();
        // A `state`-declaring module sub has one shared body: another compiled
        // copy would keep its `state` under keys of its own (#23548).
        let cf = match (self.imported_state_body_for_def(def), def.compiled_fn()) {
            (Some(shared), _) => shared,
            (None, Some(compiled)) => Arc::clone(compiled),
            (None, None) => self.otf_compile_function_def(def),
        };

        // Cache by name for fast lookup in exec_call_func_op — but never for a
        // multi name. The name-keyed cache is type-blind, so caching one multi
        // candidate under the bare name would make a later call with different
        // argument types wrongly reuse it. Multi candidates are still cached by
        // body fingerprint in `otf_compile_cache` above (safe, per-candidate).
        //
        // A *plan-compiled* def (`def.compiled` already set — the shape every
        // sub imported from a module takes) is cached on exactly the same
        // terms. Excluding it meant an imported module sub could never reach a
        // cached dispatch at all: every call re-ran the whole resolution chain
        // (`find_compiled_function` → `user_function_matches_call` →
        // `resolve_function_with_types`, three full registry walks per call, plus
        // the key `format!` probes that all miss because the sub is not in the
        // caller's `compiled_fns`). Measured at 14.7 us per call against 0.75 us
        // for an identical sub declared in the calling file, and it is the
        // dominant per-assertion cost of the vendored upstream `Test` module
        // (vendor-real-test-module-flip, #7554), whose `proclaim` alone paid
        // three of those walks on every assertion. The entry is guarded exactly
        // as the OTF one is — callsite package, `fn_resolve_gen`, and the multi
        // exclusion above — and a hit runs the body under the routine's own
        // nested-sub table, as this function does below.
        // The name the call site spelled: the def's bare name, or the
        // package-qualified name it was resolved through (`Mod::f`, #22850),
        // which means the same routine from this package for as long as the
        // generation holds. Either is refused for a multi.
        let name_sym = def.name;
        let cache_sym = cache_name.unwrap_or(name_sym);
        // A qualified name is cached only for a settled loaded module's
        // routine.
        let callee_in_loaded_module = self
            .module
            .unit_is_settled_loaded_module(self.io.unit_of_source_sym(cf.source_file_sym()));
        let cache_by_name = cache_name.is_some()
            && !self.has_multi_candidates_cached_sym(cache_sym)
            && (cache_sym == name_sym
                || (callee_in_loaded_module && !self.def_package_has_multi_candidates(def)));
        if cache_by_name && let Ok(unit) = self.otf_entry_unit_for(def) {
            // Keyed to the *callsite* package, not `def.package`: the cache
            // answers "what does this bare name mean here", and a module's
            // non-exported sub means nothing outside its own package. The
            // defining package rides along so a cache hit runs the body under
            // the same package this (uncached) call does. A compunit-private
            // routine is recorded under its unit (`otf_call_entry.rs`).
            let callsite_pkg = self.current_package_sym();
            let generation = self.caches.fn_resolve_gen;
            self.caches.otf_call_cache.insert(
                generation,
                (cache_sym, callsite_pkg, unit),
                crate::runtime::OtfCallEntry {
                    def_pkg: def.package,
                    cf: Arc::clone(&cf),
                },
            );
        }

        // The name cache above now serves the next call, whose resolution-
        // cache hit enters TRIR; this call enters it the same way. A loaded
        // module's routine is not: the hit serves it through the light
        // entries, which enter its compilation unit, and a TRIR frame does
        // not, so a bare constant of its body resolved to the importer's
        // same-named one under `EVAL(... .AST)` (#22856).
        if let Some((code, raw)) = caller
            && cf.trir.is_some()
            && cache_by_name
            && !callee_in_loaded_module
            && !self.nominal_params_unwarmed(&cf)
            && let Some(result) = self.try_call_trir_values(
                &cf,
                raw,
                Some(code),
                cf.compiled_fns.as_deref().unwrap_or(compiled_fns),
                false,
            )
        {
            let result = result?;
            self.drain_and_reconcile_after_cached_call(code);
            return Ok(result);
        }

        // Set up samewith and multi-dispatch context that call_compiled_function_named
        // expects the caller to manage (mirrors exec_call_fn_op).
        self.dispatch.push_samewith_context(&name, None, None);
        // The winner is already in hand — this function was *given* the
        // resolved candidate — so the frame takes it instead of resolving the
        // name all over again. For a value-dependent `multi` (a `where`
        // constraint, a subset, a literal) that second resolution was not
        // cacheable and re-ran user code (#7886).
        // A qualified call (`Inner::k(3)`) gathers the candidates by its whole
        // spelling: the short name finds none from the calling package, which
        // left `callsame` without a dispatcher.
        let frame_sym = cache_name
            .filter(|spelled| crate::qualified::is_qualified(*spelled))
            .unwrap_or(name_sym);
        let pushed_dispatch = loan_env!(
            self,
            push_multi_dispatch_frame_with_winner_sym(
                frame_sym.as_str(),
                frame_sym,
                &args,
                Some(def),
                site
            )
        );

        // Prefer the routine's own nested-sub table over the caller's: a
        // caller with no table of its own (e.g. `sub EXPORT` dispatch) must
        // still resolve `cf`'s own nested `RegisterSub` keys (ADR-0019
        // C6e-3c), and a plan-compiled/OTF-compiled `cf` always carries the
        // table it was compiled alongside.
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        // The winning candidate is already in hand, so a plain all-positional
        // signature can take the same positional-light entry an ordinary sub of
        // that shape takes (`dispatch_func_call_inner`), instead of the general
        // frame-pushing `call_compiled_function_named`. Every guard that path
        // applies is applied here too; the one it additionally carries — "never
        // for a multi" — guards its NAME-KEYED `pos_light_call_cache`, which
        // this site does not populate, so a later call with different argument
        // types still re-resolves through `resolve_function_multi_cached` above
        // and reaches its own candidate. `nextsame`/`callsame`/`samewith` from
        // the body keep working: the multi-dispatch and samewith frames are
        // pushed around this call, not inside the callee entry.
        //
        // Measured (release, callgrind, `multi sub m(Mu $c, $d = '')` against
        // the identically-shaped plain `sub`): the named entry is 18.6k retired
        // instructions of a multi call's 47.3k, against 5.75k for the plain
        // sub. #7573.
        //
        // A callee of another compilation unit (`Mod::f`, an imported sub,
        // #22850) is served too: both light entries enter the callee's unit
        // (`enter_compilation_unit`) and give a routine whose frame links to
        // its unit a frame of its own, marked foreign when the unit is
        // (`code_is_foreign_unit`), so a module's file-scope `my` stays off
        // the loading script's same-named lexical
        // (`t/modules/module-file-scope-lexical.t`). Only a settled loaded
        // module's unit, though: an `EVAL` unit's routines keep the general
        // binder, which links them to the code around the `EVAL`.
        let callee_unit = self.io.unit_of_source_sym(cf.source_file_sym());
        let unit_admits_light = callee_unit == self.current_unit
            || self.module.unit_is_settled_loaded_module(callee_unit);
        let light_trust = if WHERE_VERDICT_KNOWN || self.has_multi_candidates_cached_sym(def.name) {
            super::vm_call_eligibility::LightBindTrust::None
        } else {
            super::vm_call_eligibility::LightBindTrust::OnlyRoutine
        };
        let light_eligible = unit_admits_light
            && self.is_positional_light_call_eligible_where(
                &cf,
                &name,
                Self::positional_light_argc(&args),
                &args,
                // This entry has no caller `CompiledCode` in scope (it is
                // reached with already-evaluated `Vec<Value>` args, not from
                // the bytecode-native call opcode), so an `is rw` positional
                // parameter always declines here -- see
                // `is_positional_light_call_eligible`'s own doc comment.
                None,
                light_trust,
            )
            && !loan_env!(self, routine_is_test_assertion_by_name(&name, &args))
            && !self.routine_is_wrapped_mut(&name);
        // #8697: `def` is, by this function's own contract, an ALREADY
        // resolved winner -- every caller obtained it from a value-dependent
        // match (multi/proto candidate resolution, or a redispatch's own
        // next-candidate search) that had to evaluate its `where` clause(s)
        // and subset predicates (#10986) fresh to prove it the winner in the
        // first place (such a candidate
        // can never come from a cached, type-keyed answer -- see
        // `func_multi_argkeys_cacheable`/`def_has_value_dependent_param`).
        // So the bind below may trust that verdict instead of re-running the
        // predicate. Gating on `def` (not `cf`) carrying a `where` or a
        // subset-typed parameter also guarantees `light_eligible` is false
        // whenever this fires -- `is_positional_light_call_eligible` refuses
        // any `where_constraint` and any non-fast type -- so the verdict
        // always reaches the bind of `call_compiled_function_named` below.
        let trusted = WHERE_VERDICT_KNOWN
            && def
                .param_defs
                .iter()
                .any(|pd| self.types.param_runs_constraint_predicate(pd));
        let trusted_site;
        let site = if trusted {
            trusted_site = site.trusting_constraints(true);
            &trusted_site
        } else {
            site
        };
        // The named light entry, under the guards `dispatch_func_call_inner`
        // gives it; its name-keyed cache is not populated here.
        let named_light = unit_admits_light
            && !light_eligible
            && crate::vm::vm_call_eligibility::is_light_call_eligible(&cf, &name, light_trust)
            && !self.named_light_call_needs_binder(&cf, &args, arg_sources.as_deref(), None)
            && !loan_env!(self, routine_is_test_assertion_by_name(&name, &args))
            && !self.routine_is_wrapped_mut(&name);
        let result = if named_light {
            self.dispatch.discard_pending_call_arg_sources();
            self.call_compiled_function_light(&cf, &args, fns, &name, def.name, site)
        } else if light_eligible {
            // No caller `CompiledCode` in scope here (see the `None` passed
            // to `is_positional_light_call_eligible` above) -- eligibility
            // has therefore already refused any `has_rw_positional_param`
            // routine, so this is never asked to alias anything.
            self.call_compiled_function_positional_light(
                &cf,
                &args,
                fns,
                (&name, def.name),
                None,
                site,
            )
        } else {
            self.dispatch.discard_pending_call_arg_sources();
            let site =
                site.with_arg_sources(arg_sources.map(crate::opcode::ArgSourceNames::shared));
            self.call_compiled_function_named(&cf, args, fns, def.package, def.name, &site)
        };

        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }

        result
    }

    /// Run the resolved winner `def` that stands for the `add_dispatchee` code
    /// value `code` (#10929): the value runs as itself, with its captures,
    /// inside the same samewith and multi-dispatch frames a declared winner
    /// gets, so `callsame`/`nextsame` in it reach the remaining candidates.
    // Cost: O(c) plus the callee's body, c = candidates of the routine (the dispatch frame).
    fn call_value_dispatchee_def(
        &mut self,
        def: &crate::ast::FunctionDef,
        code: Value,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let name = def.name.resolve();
        self.dispatch.push_samewith_context(&name, None, None);
        let pushed_dispatch = loan_env!(
            self,
            push_multi_dispatch_frame_with_winner_sym(
                &name,
                def.name,
                &args,
                Some(def),
                &crate::runtime::call_site::CallSite::none(),
            )
        );
        // The call site's argument sources stay pending for the value's own
        // binder (an `is rw` parameter), as `call_lexical_callable_with_sources`
        // leaves them, and are cleared after it so no nested call binds
        // against them (mutsu#10520).
        let result = self.vm_call_on_value(code, args, Some(compiled_fns));
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }
        result
    }

    /// Call an *already resolved* routine definition as bytecode, from a runtime
    /// caller that owns no `CompiledFns` table of its own — a user-defined
    /// operator, a reduce or hyper step over one, or `MAIN`.
    ///
    /// This replaced the interpreter entry `call_function_def`, whose body run was
    /// `run_block(&def.body)`: not a tree walk, but a fresh compile of the
    /// routine's AST on *every* call (ADR-0019 C6d-1). It runs the bytecode the
    /// declaration plan already attached to the routine, falling back to one
    /// memoized on-the-fly compile when the plan attached none.
    ///
    /// Deliberately NOT `compile_and_call_function_def`, for a weaker version of
    /// the reason the multi-deferral caller avoids it: that entry pushes a samewith
    /// context and a fresh *multi-dispatch frame*, and building a candidate list per
    /// call is pure overhead here, because the caller has already resolved the
    /// candidate it wants. A/B'd on a reduce over a two-candidate user `infix:`, it
    /// cost measurably more than `call_compiled_function_named` — the entry just
    /// below that setup, which also matches the semantics of the interpreter entry
    /// this replaces exactly (`call_function_def` pushed neither stack).
    pub(crate) fn call_routine_def(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.call_routine_def_at(def, args, &crate::runtime::call_site::CallSite::none())
    }

    /// [`Self::call_routine_def`] for the call at `site` (ADR-21711 E1).
    pub(crate) fn call_routine_def_at(
        &mut self,
        def: &crate::ast::FunctionDef,
        args: Vec<Value>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        // An `add_dispatchee` code value runs as itself, with its captures.
        if let Some(code) = def.dispatchee() {
            return self.vm_call_on_value(code.clone(), args, None);
        }
        let cf = match def.compiled_fn() {
            Some(compiled) => Arc::clone(compiled),
            None => self.otf_compile_function_def(def),
        };
        // Prefer the routine's own nested-sub table (ADR-0019 C6e-3c) over an
        // empty one: this caller owns no `CompiledFns` of its own to offer.
        let empty_fns = CompiledFns::default();
        let fns = cf.compiled_fns.as_deref().unwrap_or(&empty_fns);
        // A plain positional signature takes the light entry, under the guards
        // `compile_and_call_function_def` gives it.
        if self.resolved_routine_call_is_light(def.name, &cf, &args) {
            return self.call_compiled_function_positional_light(
                &cf,
                &args,
                fns,
                (def.name.as_str(), def.name),
                None,
                site,
            );
        }
        // `def.package` / `def.name` are already interned: neither the `&str`
        // view nor a re-intern inside the callee is needed (#7766).
        self.call_compiled_function_named(&cf, args, fns, def.package, def.name, site)
    }

    /// Whether [`Self::call_routine_def_at`] may bind `args` on the
    /// positional light path. No caller code is at hand, so a call that would
    /// alias a caller's variable (`is rw`) is refused.
    // Cost: O(p + a), p = parameters, a = arguments.
    pub(crate) fn resolved_routine_call_is_light(
        &mut self,
        name: Symbol,
        cf: &CompiledFunction,
        args: &[Value],
    ) -> bool {
        let unit = self.io.unit_of_source_sym(cf.source_file_sym());
        let name = name.as_str();
        (unit == self.current_unit || self.module.unit_is_settled_loaded_module(unit))
            && self.is_positional_light_call_eligible_where(
                cf,
                name,
                Self::positional_light_argc(args),
                args,
                None,
                super::vm_call_eligibility::LightBindTrust::None,
            )
            && !loan_env!(self, routine_is_test_assertion_by_name(name, args))
            && !self.routine_is_wrapped_mut(name)
    }

    /// Check if a function name is handled by the interpreter's Rust code
    /// rather than by compiling its AST body: internal `__mutsu_*` functions and
    /// pseudo-package qualified names that need special resolution.
    ///
    /// `Test`'s routines used to be listed here too, back when they were Rust
    /// methods. They are ordinary imported Raku subs from the vendored
    /// `Test.rakumod` now (#7566), so they resolve through the normal
    /// compiled-function path like any other import.
    pub(crate) fn is_interpreter_handled_function(&self, name: &str) -> bool {
        // Internal functions are dispatched by the interpreter's call_function match
        if name.starts_with("__mutsu_") {
            return true;
        }
        // Pseudo-package qualified names need interpreter's special resolution
        // (SETTING::, OUTER::, CALLER::, etc.)
        if name.contains("SETTING::")
            || name.contains("OUTER::")
            || name.contains("CALLER::")
            || name.contains("DYNAMIC::")
        {
            return true;
        }
        false
    }
}

/// Whether a name that reaches the interpreter does so as a *carrier* rather
/// than as a tree-walk fallback. `EVAL`/`EVALFILE` compile their source to
/// bytecode and run it on a sub-Interpreter (`eval_block_value` -> `run_compiled_block`);
/// pseudo-package reads (`CALLER::`/`OUTER::`/`SETTING::`/`DYNAMIC::`) are
/// reflective env lookups. Neither tree-walks user code, so they are counted
/// in a separate stats bucket (lever A). The remaining coupling — that the
/// shared env/classes/roles registries are owned by the `Interpreter` struct
/// — is a lever B (state ownership) concern, not a dispatch fallback.
///
/// The re-dispatch primitives (`samewith`/`callsame`/`nextsame`/`callwith`/
/// `nextwith`/`nextcallee`/`lastcall`) are carriers too: each re-enters normal
/// dispatch (`call_function` / `call_sub_value` / `call_method_with_values`) to
/// run the *next / same* candidate, and that candidate body runs **compiled**
/// (function OTF and method-execution are both VM-native — ledger §D). So the
/// interpreter carries the re-dispatch primitive but does not tree-walk the
/// user code it redispatches to; counting them as tree-walk fallbacks overstated
/// the §2 function-fallback metric.
pub(super) fn is_interpreter_carrier_function(name: &str) -> bool {
    matches!(
        name,
        "EVAL"
            | "EVALFILE"
            | "samewith"
            | "callsame"
            | "nextsame"
            | "callwith"
            | "nextwith"
            | "nextcallee"
            | "lastcall"
    ) || name.contains("SETTING::")
        || name.contains("OUTER::")
        || name.contains("CALLER::")
        || name.contains("DYNAMIC::")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn carrier_functions_are_not_tree_walk_fallbacks() {
        // EVAL/EVALFILE compile to bytecode and run on a sub-Interpreter; pseudo-package
        // reads are reflective env lookups. Both enter the interpreter as a
        // carrier, so they are classified out of the tree-walk fallback metric.
        assert!(is_interpreter_carrier_function("EVAL"));
        assert!(is_interpreter_carrier_function("EVALFILE"));
        assert!(is_interpreter_carrier_function("Foo::CALLER::bar"));
        assert!(is_interpreter_carrier_function("OUTER::x"));
        assert!(is_interpreter_carrier_function("SETTING::y"));
        assert!(is_interpreter_carrier_function("DYNAMIC::z"));

        // Genuine user/builtin subs are real fallbacks when they reach the
        // interpreter, not carriers.
        assert!(!is_interpreter_carrier_function("say"));
        assert!(!is_interpreter_carrier_function("my-sub"));
        assert!(!is_interpreter_carrier_function("evaluate"));
    }
}
