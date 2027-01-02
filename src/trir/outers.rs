//! Resolving a TRIR routine's free variables — ADR-0110 §3.1.
//!
//! `nom-ws`'s `GetGlobal("ws")` runs per loop ITERATION today, and the lookup
//! it performs is three string-keyed hash probes plus two thread-local
//! interner hits. TRIR resolves the BINDING once per routine (memoized on the
//! interpreter, invalidated by `unit_lexical_gen`) and reads the binding's
//! value once per invocation.
//!
//! Reading once per invocation is exactly right only while nothing can write
//! the variable during the call. A body with no calls cannot — it has no way
//! to reach any other code — so Stage 1's snapshot was sound by construction.
//! A Stage 2 body can call out, so the snapshot is taken only for a free
//! variable that resolved to a shared CELL, whose reads follow the cell and
//! therefore see any write the call made. A free variable that resolves to a
//! plain environment value is re-resolved on each read instead, which needs
//! no per-chunk "does it call" flag: the distinction is a property of the
//! binding, not of the body.

use super::TrChunk;
use super::frame::TrFrame;
use crate::runtime::Interpreter;
use crate::value::Value;

impl Interpreter {
    /// Push this invocation's free variables onto the frame, answering
    /// whether all of them resolved.
    ///
    /// Most chunks have no free variable, and this runs on every TRIR call:
    /// the empty test is inlined into the caller, so such a call does not pay
    /// the out-of-line body's prologue and epilogue (#8673).
    // Cost: O(1) for a chunk with no free variable; else the slow body's.
    #[inline(always)]
    pub(crate) fn trir_seed_outers(&mut self, chunk: &TrChunk, frame: TrFrame) -> bool {
        chunk.outers.is_empty() || self.trir_seed_outers_slow(chunk, frame)
    }

    /// [`Self::trir_seed_outers`] for a chunk with free variables.
    // Cost: O(f) on a cache hit, f = free variables; a miss resolves each by
    // name.
    #[inline(never)]
    fn trir_seed_outers_slow(&mut self, chunk: &TrChunk, frame: TrFrame) -> bool {
        debug_assert_eq!(
            self.trir.outers.len(),
            frame.outer_base as usize,
            "a frame's free variables are seeded before anything else pushes any"
        );
        if chunk.outers.is_empty() {
            return true;
        }
        if frame.frame_lexical {
            return self.trir_seed_frame_lexical_outers(chunk, frame.activation);
        }
        let key = chunk.id;
        let cache_gen = self.lexicals.trir_outer_cache_gen();
        // A package lexical is found by the CURRENT package, which is the
        // routine's own only when it has one (`trir_body_package`); a
        // binding resolved under one package is not another's.
        let pkg = self.current_package_sym();
        // Running in a sub frame linked to its declaring activation (#12692):
        // its free variables are that activation's cells, so a binding
        // resolved here belongs to this activation only and is never cached.
        let activation = self.env().runs_in_activation_frame();
        // One probe on the hot path. A hit loads nothing: each slot stays
        // empty until the body reads it, from the bindings this seed found
        // (`TrStacks::ensure_outer`), so a routine whose free variables sit
        // on a branch it rarely takes (as JSON::Fast's `str-escape` does)
        // neither clones nor releases them (#19665).
        if !activation
            && let Some((g, p, bindings)) = self.trir_outer_cache.get(&key)
            && *g == cache_gen
            && *p == pkg
        {
            self.trir.seed_lazy(bindings);
            return true;
        }
        let mut bindings = Vec::with_capacity(chunk.outers.len());
        let mut all_stable = true;
        for o in &chunk.outers {
            match self.trir_outer_binding(chunk, o.name.as_str()) {
                // A written free variable must be a shared cell
                // (`TrOuter::written`); declining here is before any effect.
                Some((v, _)) if o.written && !v.is_container_ref() => return false,
                Some((v, stable)) => {
                    all_stable &= stable;
                    bindings.push(v);
                }
                None => return false,
            }
        }
        for v in &bindings {
            let mut v = super::entry::deref_cell(v);
            v.read_missing_element();
            self.trir.outers.push(Some(v));
        }
        // Only a binding `unit_lexical_gen` covers may be cached: a shared
        // CELL, or a value read out of `package_lexicals`, whose every
        // replacement bumps the generation. Caching a plain environment value
        // would freeze it. (The capture pass gives a mainline `my` a cell as
        // soon as a named sub reads it, so this is the uncommon shape.)
        // A routine-nested sub's aliases are per activation of its declaring
        // routine (mutsu#9111): a cell from one call is not the next call's.
        if all_stable && !activation && !self.lexicals.lexsub_free_aliases.contains_key(&chunk.name)
        {
            self.trir_outer_cache
                .insert(key, (cache_gen, pkg, bindings.into()));
        }
        true
    }

    /// Re-read this frame's free variables in place.
    ///
    /// Emitted after every call in a body that makes one: a callee may have
    /// written a free variable, and re-reading the bindings is the sound
    /// alternative to proving it did not. One cell read per CALL, where the
    /// untyped path pays a full by-name lookup per ACCESS.
    ///
    /// The empty test is inlined, as for [`Self::trir_seed_outers`]: this
    /// runs after every call, and most calling chunks have no free variable.
    // Cost: O(1) for a chunk with no free variable; else the slow body's.
    #[inline(always)]
    pub(crate) fn trir_reseed_outers(&mut self, chunk: &TrChunk, frame: TrFrame) -> bool {
        chunk.outers.is_empty() || self.trir_reseed_outers_slow(chunk, frame)
    }

    /// [`Self::trir_reseed_outers`] for a chunk with free variables.
    // Cost: O(f) on a cache hit, f = free variables; a miss resolves each by
    // name.
    #[inline(never)]
    fn trir_reseed_outers_slow(&mut self, chunk: &TrChunk, frame: TrFrame) -> bool {
        if chunk.outers.is_empty() {
            return true;
        }
        let base = frame.outer_base as usize;
        let key = chunk.id;
        if frame.frame_lexical {
            // The frame's own region holds its activation's cells: re-read
            // them, as the cached path below re-reads the memo's.
            if self.trir.refresh_own_region(base) {
                return true;
            }
        } else if !self.env().runs_in_activation_frame()
            && let Some((g, p, bindings)) = self.trir_outer_cache.get(&key)
            && *g == self.lexicals.trir_outer_cache_gen()
            && *p == self.current_package_sym()
        {
            // The call may have re-resolved the bindings (a recursive seed
            // after a rebind), so the region loads from the cache's current
            // ones.
            self.trir.refresh_outer_src(base, bindings);
            super::frame::refresh_outer_slots(&mut self.trir.outers, base, bindings);
            return true;
        }
        // The memo went stale (a compunit lexical was added somewhere), so
        // resolve again from scratch into the same region.
        let fresh = if frame.frame_lexical {
            match self.trir_frame_lexical_bindings(chunk) {
                Some((fresh, _)) => fresh,
                None => return false,
            }
        } else {
            let mut fresh = Vec::with_capacity(chunk.outers.len());
            for o in &chunk.outers {
                match self.trir_outer_binding(chunk, o.name.as_str()) {
                    Some((v, _)) if o.written && !v.is_container_ref() => return false,
                    Some((v, _)) => fresh.push(v),
                    None => return false,
                }
            }
            fresh
        };
        for (i, v) in fresh.iter().enumerate() {
            let mut v = super::entry::deref_cell(v);
            v.read_missing_element();
            self.trir.outers[base + i] = Some(v);
        }
        true
    }

    /// `StoreOuter`: assign `val` to free variable `n` through its shared
    /// cell, checked against the cell's constraint exactly as the untyped
    /// store checks it, and keep the frame's copy current.
    ///
    /// The seed admitted the call only if the binding is a cell
    /// (`TrOuter::written`). A lazily seeded frame holds the bindings in its
    /// region; an eagerly seeded one resolves the binding again, as its
    /// reseed would.
    // Cost: O(1) for a lazily seeded frame, else O(d) to resolve the
    // binding (see `trir_outer_binding`); plus the constraint check.
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
    pub(crate) fn trir_store_outer(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        n: u16,
        val: Value,
    ) -> Result<(), crate::value::RuntimeError> {
        let base = frame.outer_base as usize;
        let i = n as usize;
        let binding = match self.trir.outer_src_at(base) {
            Some(bindings) => bindings.get(i).cloned(),
            None if frame.frame_lexical => self
                .trir_frame_lexical_bindings(chunk)
                .and_then(|(b, _)| b.into_iter().nth(i)),
            None => self
                .trir_outer_binding(chunk, chunk.outers[i].name.as_str())
                .map(|(v, _)| v),
        };
        let Some(binding) = binding else {
            return Err(crate::value::RuntimeError::new(format!(
                "internal error: TRIR free variable {} lost its binding",
                chunk.outers[i].name.as_str()
            )));
        };
        // The seed admitted the call only for a cell: an internal invariant,
        // so reported rather than a panic (#8186).
        let crate::value::ValueView::ContainerRef(cell) = binding.view() else {
            return Err(crate::value::RuntimeError::new(format!(
                "internal error: a written TRIR free variable {} is not a cell",
                chunk.outers[i].name.as_str()
            )));
        };
        // A variable the program rebinds with `:=` is held behind a binding
        // cell: assign the container it is bound to now, not the binding,
        // which every holder of the variable shares (#23904).
        let cell = Self::value_cell_of(&cell);
        // (An element that is not there yet takes the `Nil` itself, below.)
        let val = if val.is_nil() {
            if cell.load().is_hash_entry_ref_value() {
                val
            } else {
                self.cell_nil_reset_value(&cell)
            }
        } else {
            Self::assigned_scalar_value(val)
        };
        // A variable bound to a Proxy runs its STORE, as the untyped store
        // does: user code, so the deferred routine-stack entries are pushed
        // first. (A container the cell holds is the value assigned to it --
        // `$alias = %state` holds the hash's container -- and is replaced,
        // not written through.)
        let current = cell.load();
        if current.is_proxy_value() {
            self.trir_observe();
            self.store_proxy_lvalue(&current, val)?;
            self.trir.outers[base + i] = Some(current);
            return Ok(());
        }
        // A variable bound to an element that is not there yet: the store
        // makes the element, whose container the variable becomes.
        if current.is_hash_entry_ref_value() {
            self.trir_observe();
            if let Some(terminal) = self.entry_terminal(&current)? {
                if !self.materialize_entry_in_cell(&cell, &terminal, val.clone())? {
                    let made = self.store_into_missing_element(&current, val)?;
                    cell.store(Value::container_ref(made));
                }
                let mut stored = binding.deref_clone();
                stored.read_missing_element();
                self.trir.outers[base + i] = Some(stored);
                return Ok(());
            }
        }
        drop(current);
        // A constraint check can run code (a `where`, a subset's predicate),
        // which may read the routine stack: push the deferred entries first
        // (ADR-8673 D1), as any observing op does.
        if crate::value::lookup_cell_constraint_unless_trivial(&cell).is_some() {
            self.trir_observe();
        }
        let stored = self.coerce_container_cell_store(&cell, val)?;
        // The frame's copy is what a seed would load: the cell's content.
        drop(cell.store(stored.clone()));
        self.trir.outers[base + i] = Some(stored);
        Ok(())
    }

    /// Seed a frame-lexical routine's free variables (a [`TrFrame`] entered
    /// through its lexical call, ADR-0113): each one its declaring
    /// activation binds is that activation's cell, found by the hidden alias
    /// the declaration bound (mutsu#9111). The caller is inside that
    /// activation's extent -- a frame-lexical routine is only ever called by
    /// bare name from the routine that declares it, its closures and its
    /// other nested routines -- so the alias answers there. A routine of the
    /// same name, package and file at program scope may share the body and
    /// its chunk; its bindings (the per-chunk cache, the mainline bucket)
    /// are never this activation's, so neither is consulted for an aliased
    /// name, and nothing is cached.
    // Cost: O(f * d), f = free variables, d = the env chain depth an alias
    // lookup walks.
    ///
    /// Within one declaring activation ([`TrFrame::activation`]) the answer
    /// does not change: the activation is suspended in the call that runs
    /// this frame, so nothing rebinds its aliases, and a rebind elsewhere
    /// stores the new cell through the old one. So bindings that are all
    /// the activation's own are memoized per activation, and a sibling called by bare name
    /// again (`jsonify` from each `pretty-*` helper, per element) seeds from
    /// the memo instead of walking the env once per free variable.
    // Cost: O(m) on a memo hit, m = memo entries of live activations;
    // otherwise as `trir_frame_lexical_bindings`.
    #[inline(never)]
    fn trir_seed_frame_lexical_outers(&mut self, chunk: &TrChunk, activation: u32) -> bool {
        let generation = self.lexicals.trir_outer_cache_gen();
        if let Some(bindings) = self.trir.lex_memo_get(activation, chunk.id, generation) {
            self.trir.seed_lazy(&bindings);
            return true;
        }
        let Some((bindings, activation_own)) = self.trir_frame_lexical_bindings(chunk) else {
            return false;
        };
        // The region keeps the bindings (`outer_src_at`), so a reseed after a
        // call re-reads a cell and keeps a bound value, without resolving
        // anything again -- what the per-chunk cache's reseed does for a
        // program-scope routine. A written free variable is always a cell
        // (`trir_frame_lexical_bindings` refuses one that is not).
        let bindings: std::sync::Arc<[Value]> = bindings.into();
        // A value the by-name fallback found may be another scope's binding,
        // which can change while this activation is suspended.
        if activation_own && activation != 0 {
            self.trir.lex_memo.push(super::frame::LexMemo {
                activation,
                chunk: chunk.id,
                generation,
                bindings: bindings.clone(),
            });
        }
        self.trir.seed_lazy(&bindings);
        true
    }

    /// The bindings of a frame-lexical routine's free variables (see
    /// [`Self::trir_seed_frame_lexical_outers`]), and whether every one of
    /// them is the declaring activation's own: a cell, or the value an alias
    /// of the activation holds (a read-only parameter of the declaring
    /// routine is bound by value). Neither changes while the activation is
    /// suspended in the call; a name the by-name fallback found may be some
    /// other scope's, which can.
    // Cost: O(f * d), as `trir_seed_frame_lexical_outers`.
    fn trir_frame_lexical_bindings(&self, chunk: &TrChunk) -> Option<(Vec<Value>, bool)> {
        let owner = (self.current_package_sym(), chunk.def_file.get().copied());
        let mut bindings = Vec::with_capacity(chunk.outers.len());
        let mut activation_own = true;
        for o in &chunk.outers {
            let name = o.name.as_str();
            // The bytecode path picks the declaration by the compiled body.
            if self.lexsub_alias_ambiguous(chunk.name, owner, name) {
                return None;
            }
            let (v, aliased) = match self.lexsub_alias_binding_for(chunk.name, owner, name) {
                Some(v) => (v, true),
                None => (self.trir_outer_binding(chunk, name)?.0, false),
            };
            if o.written && !v.is_container_ref() {
                return None;
            }
            activation_own &= aliased || v.is_container_ref();
            bindings.push(v);
        }
        Some((bindings, activation_own))
    }

    /// The BINDING (the `unit_lexicals` cell, or the environment entry) a
    /// TRIR chunk's free variable names.
    ///
    /// Resolved against the CALLEE's own captured-lexical bucket (ADR-0024's
    /// `mainline_lexical_subs`), not against the running frame:
    /// `Interpreter::unit_lexical_slot` asks the routine stack which bucket
    /// is active, and TRIR pushes no routine frame, so it would answer for
    /// the caller. Asking by the callee's name is what the frame would have
    /// said, without the frame.
    ///
    /// The flag says whether the binding may be cached under
    /// `unit_lexical_gen` (see `trir_seed_outers`).
    fn trir_outer_binding(&self, chunk: &TrChunk, name: &str) -> Option<(Value, bool)> {
        // A free variable the capture pass did not put in a bucket is an
        // ordinary environment name (a mainline `my` the sub reads while the
        // mainline frame is still live). It is never stable, not even as a
        // cell: a sub declared in a block (`-> $p { my $m = $p; my sub f {
        // $m } }`) finds the cell of the block's running activation here, and
        // the next call of the block has another one (#23606).
        self.trir_declared_binding(chunk, name)
            .or_else(|| self.env().get(name).cloned().map(|v| (v, false)))
    }

    /// [`Self::trir_outer_binding`] without its environment fallback: the
    /// binding one of the declaration-scoped stores holds for `name`.
    // Cost: O(d), d = package nesting depth walked.
    fn trir_declared_binding(&self, chunk: &TrChunk, name: &str) -> Option<(Value, bool)> {
        // The declaring activation's capture binds it (#12692); the env
        // resolves it there.
        if self.env().frame_capture_holds_name(name, None) {
            return None;
        }
        let callee = chunk.name;
        let celled = |v: Value| {
            let stable = v.is_container_ref();
            (v, stable)
        };
        // The program-scope routine this chunk is, if a mainline bucket runs
        // it: its captured cells are its own.
        let mainline_owner = self
            .lexicals
            .mainline_lexical_subs
            .get(callee.as_str())
            .and_then(|owners| owners.iter().find(|o| o.runs_trir_chunk(chunk.id)));
        if let Some(owner) = mainline_owner
            && let Some(v) = self
                .lexicals
                .unit_lexicals
                .read()
                .get(&owner.bucket)
                .and_then(|m| m.get(name))
                .cloned()
        {
            return Some(celled(v.clone()));
        }
        // mutsu#9111: a routine-nested sub's per-activation binding.
        // The owner is what `run_trir_routine` pushes as the chunk's frame.
        // A program-scope routine of the same name, package and file (a
        // `sub sv { $s }` beside a routine's nested `sub sv { $s }`) is not
        // that sub: the nested sub's latest activation is not its outer, as
        // the bytecode path's `lexsub_latest_cell` also knows (#13900, #19136).
        let owner = (self.current_package_sym(), chunk.def_file.get().copied());
        if mainline_owner.is_none()
            && let Some(v) = self.lexsub_alias_binding_for(callee, owner, name)
        {
            return Some(celled(v));
        }
        // A package's `our` scalar resolves to its one canonical cell before
        // the containing file's same-named lexical. A TRIR entry has no own
        // bytecode frame here, so use the callee's package explicitly rather
        // than the caller's local-name exclusions. Captured lexical bindings
        // above remain authoritative.
        if let Some(binding) = self.our_package_scalar_binding_in(
            crate::symbol::Symbol::intern(name),
            self.current_package_sym(),
        ) {
            // Rebinding the package store is not covered by unit_lexical_gen.
            // Keep the cell, but resolve its home again on the next entry.
            return Some((binding, false));
        }
        // A module routine's free `my` lives in a package-keyed store, not in
        // the environment: the compunit's own unit lexicals, the loaded
        // module's scope lexicals, or a package block's lexicals. The untyped
        // read finds it there by the running routine's package; both TRIR
        // doors enter the callee's own package before seeding its free
        // variables, so the current package IS the routine's. Before the
        // environment, as on the untyped path: a compunit's lexical must not be
        // read through the loading scope's same-named entry. Without this,
        // every `nom-ws` call from another module routine bailed (#9072).
        // A package-less module file's routine runs in GLOBAL, so no package
        // names its file-scope lexicals; its declaring file does
        // (`vm_compunit_lexicals`).
        if let Some(&file) = chunk.def_file.get()
            && let Some(v) = self.compunit_lexical_of_file(file, name)
        {
            return Some(celled(v.clone()));
        }
        // An `our` scalar of such a file is in the `our` store under its bare
        // name. An importer that is a routine holds it in a slot, and its env
        // has no value of it.
        if let Some(&file) = chunk.def_file.get()
            && !self.lexicals.our_vars_is_empty()
            && crate::qualified::is_global_package(self.current_package_sym())
            && self.io.unit_of_source_sym(Some(file)) != crate::runtime::main_unit()
            && let Some(v) = self.get_our_var_sym(crate::symbol::Symbol::intern(name))
            && v.is_container_ref()
        {
            return Some((v, false));
        }
        let pkg = self.current_package_sym();
        if !crate::qualified::is_global_package(pkg) {
            let unit_value = Self::lookup_in_package_chain(
                &self.lexicals.unit_lexicals.read(),
                pkg.as_str(),
                name,
            )
            .cloned();
            if let Some(v) = unit_value {
                return Some(celled(v.clone()));
            }
            if let Some(v) = self.module_scope_lexical_for_owner(pkg.as_str(), name) {
                return Some(celled(v.clone()));
            }
            // A `my` inside a `module P { ... }` / `package P { ... }` block,
            // which is where JSON::Fast declares `$ws`. `nom-ws` reads it on
            // every call, and it is `:=`-bound to a list rather than held in
            // a cell, so it is cacheable only because every replacement of a
            // `package_lexicals` entry bumps `unit_lexical_gen`.
            if let Some(v) = self.package_scope_lexical(name) {
                return Some((v, true));
            }
            // The package's `our @a` / `our %h`, ahead of the environment,
            // where a file without a package leaves its own of the name.
            if let Some(v) = self.our_package_container_binding_in(name, pkg) {
                return Some((v, false));
            }
        }
        None
    }

    /// The callable a TRIR generic call site `name(...)` reaches through a
    /// declaration-scoped `my &name` (a mainline/block capture, a module's
    /// or a class body's), which a caller's same-named `my &name` in the
    /// environment must not shadow -- the TRIR twin of the bytecode path's
    /// `lexical_amp_var_callable`.
    // Cost: O(d), as `trir_declared_binding`.
    pub(crate) fn trir_declared_amp_callable(
        &mut self,
        chunk: &TrChunk,
        sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        let name = sym.as_str();
        if crate::qualified::is_qualified(sym) || !self.lexical_amp_call_eligible(name) {
            return None;
        }
        let amp = format!("&{name}");
        let (binding, _) = self.trir_declared_binding(chunk, &amp)?;
        Some(binding.into_deref()).filter(Self::is_lexical_amp_call_target)
    }

    /// The cell an `is rw` parameter binds when a TRIR body passes its free
    /// variable `name` by variable (`TrArg::Outer`) — the TRIR twin of
    /// `WrapVarRef`'s `outer_store_lexical_cell`. A shared cell is the
    /// binding itself; a package-block lexical recorded as a plain value is
    /// promoted to one in place (`package_lexicals` replacements bump
    /// `unit_lexical_gen`, so no frame keeps the stale value). Anything else
    /// has no container to share and goes over as its value. (#10372)
    // Cost: O(d), d = package nesting depth walked by `trir_outer_binding`.
    pub(crate) fn trir_outer_rw_cell(
        &mut self,
        chunk: &TrChunk,
        sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        let name = sym.as_str();
        let (binding, _) = self.trir_outer_binding(chunk, name)?;
        if binding.is_container_ref() {
            return Some(binding);
        }
        if crate::qualified::is_global_package(self.current_package_sym()) {
            return None;
        }
        let stored = self.package_scope_lexical(name)?;
        self.promote_package_lexical_to_cell(sym, stored)
    }
}
