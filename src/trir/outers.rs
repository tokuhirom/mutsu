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
        let key = chunk.id;
        let cache_gen = self.trir_outer_cache_gen();
        // A package lexical is found by the CURRENT package, which is the
        // routine's own only when it has one (`trir_body_package`); a
        // binding resolved under one package is not another's.
        let pkg = self.current_package_sym();
        // Running in a sub frame linked to its declaring activation (#12692):
        // its free variables are that activation's cells, so a binding
        // resolved here belongs to this activation only and is never cached.
        let activation = self.env().runs_in_activation_frame();
        // One probe on the hot path. A hit loads nothing: each slot stays
        // empty until the body reads it (`trir_load_outer_slow`), and a
        // routine whose free variables sit on a branch it rarely takes (as
        // JSON::Fast's `str-escape` does) neither clones nor releases them
        // (#19665).
        if !activation
            && let Some((g, p, _)) = self.trir_outer_cache.get(&key)
            && *g == cache_gen
            && *p == pkg
        {
            let len = self.trir.outers.len() + chunk.outers.len();
            self.trir.outers.resize(len, None);
            return true;
        }
        let mut bindings = Vec::with_capacity(chunk.outers.len());
        let mut all_stable = true;
        for o in &chunk.outers {
            match self.trir_outer_binding(chunk, o.name.as_str()) {
                Some((v, stable)) => {
                    all_stable &= stable;
                    bindings.push(v);
                }
                None => return false,
            }
        }
        for v in &bindings {
            let v = super::entry::deref_cell(v);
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
                .insert(key, (cache_gen, pkg, bindings));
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
        if !self.env().runs_in_activation_frame()
            && let Some((g, p, bindings)) = self.trir_outer_cache.get(&key)
            && *g == self.trir_outer_cache_gen()
            && *p == self.current_package_sym()
        {
            // Most calls write none of the free variables, so a slot usually
            // still holds what its binding holds: leave it, rather than clone
            // the same word again and release the copy it replaces (#19537).
            // A slot not read yet stays empty: its first read loads the
            // binding as it is then.
            for (i, v) in bindings.iter().enumerate() {
                let Some(slot) = &mut self.trir.outers[base + i] else {
                    continue;
                };
                match v.as_container_ref() {
                    Some(cell) => {
                        if !cell.holds_binding(slot) {
                            *slot = cell.load();
                        }
                    }
                    None => {
                        if !v.same_binding(slot) {
                            *slot = v.clone();
                        }
                    }
                }
            }
            return true;
        }
        // The memo went stale (a compunit lexical was added somewhere), so
        // resolve again from scratch into the same region.
        let mut fresh = Vec::with_capacity(chunk.outers.len());
        for o in &chunk.outers {
            match self.trir_outer_binding(chunk, o.name.as_str()) {
                Some((v, _)) => fresh.push(v),
                None => return false,
            }
        }
        for (i, v) in fresh.iter().enumerate() {
            let v = super::entry::deref_cell(v);
            self.trir.outers[base + i] = Some(v);
        }
        true
    }

    /// Make sure absolute free-variable slot `abs` of `frame` (running
    /// `chunk`) is loaded; [`super::frame::TrStacks::outer`] then reads it.
    // Cost: O(1) when loaded; else `trir_load_outer_slow`'s.
    #[inline(always)]
    pub(super) fn trir_ensure_outer(&mut self, chunk: &TrChunk, frame: TrFrame, abs: usize) {
        if self.trir.outers[abs].is_none() {
            self.trir_load_outer_slow(chunk, frame, abs);
        }
    }

    /// Load an empty free-variable slot from its binding: the first read of
    /// it since the seed (or the reseed) that left it empty.
    ///
    /// Only a seed or reseed that found the binding cache current leaves a
    /// slot empty, so the cache usually still answers. When it does not (a
    /// lexical was added or rebound since, possibly by another thread), the
    /// binding is resolved by name as a cache miss would, and kept out of the
    /// cache: the next seed refreshes it.
    // Cost: O(1) on a cache hit; else O(d) as `trir_outer_binding`.
    #[inline(never)]
    fn trir_load_outer_slow(&mut self, chunk: &TrChunk, frame: TrFrame, abs: usize) {
        // The slot is the running chunk's own, or one of the inlined callee
        // whose region is active: regions never nest, and a region's free
        // variables follow its caller's (`inline_exec.rs`).
        let own_end = frame.outer_base as usize + chunk.outers.len();
        let region = (abs >= own_end)
            .then(|| self.trir.inline.last().copied())
            .flatten()
            .and_then(|a| {
                let r = chunk.inline_regions.get(a.region as usize)?;
                Some((r.link.chunk.clone(), a.outer_base as usize))
            });
        let (owner, base): (&TrChunk, usize) = match &region {
            Some((callee, base)) => (callee, *base),
            None => (chunk, frame.outer_base as usize),
        };
        let i = abs - base;
        let v = self.trir_outer_value_now(owner, i);
        self.trir.outers[abs] = Some(v);
    }

    /// The value free variable `i` of `chunk` has now.
    // Cost: O(1) on a cache hit; else O(d) as `trir_outer_binding`.
    fn trir_outer_value_now(&self, chunk: &TrChunk, i: usize) -> Value {
        let cached = self.trir_outer_cache.get(&chunk.id);
        if !self.env().runs_in_activation_frame()
            && let Some((g, p, bindings)) = cached
            && *g == self.trir_outer_cache_gen()
            && *p == self.current_package_sym()
            && let Some(b) = bindings.get(i)
        {
            return super::entry::deref_cell(b);
        }
        let name = chunk.outers.get(i).map(|o| o.name.as_str());
        if let Some((b, _)) = name.and_then(|n| self.trir_outer_binding(chunk, n)) {
            return super::entry::deref_cell(&b);
        }
        // The name no longer resolves, yet it did when the slot was left
        // empty: read the binding that seed found, as an eager seed would
        // have.
        cached
            .and_then(|(_, _, bindings)| bindings.get(i))
            .map(super::entry::deref_cell)
            .unwrap_or(Value::NIL)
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
        // mainline frame is still live). It may well be a plain value rather
        // than a cell, which is why the caller refuses to cache one that is
        // not celled.
        self.trir_declared_binding(chunk, name).or_else(|| {
            self.env()
                .get(name)
                .cloned()
                .map(|v| (v.clone(), v.is_container_ref()))
        })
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
