//! `OpCode::PackageScope`: a `package`/`module`/`class` block run inline.
//!
//! The body runs over a block tier of its own ([`Env::open_block_tier`],
//! #9170), so its exit reads back only the names the body wrote by name, not
//! the whole env it ran in (#9171). When no tier could be opened (the chain is
//! at its depth cap) or the body replaced the env wholesale, the exit sees the
//! whole current env instead, which is what it always walked before.

use super::*;
use crate::vm::vm_block_env::{BlockEnvSave, BlockWrites, ClosedBlockEnv};

impl Interpreter {
    // Cost: O(t + w * m + k + r) plus the body, r = names marked read-only -- see the `OpCode::PackageScope` arm.
    pub(super) fn exec_package_scope_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        body_end: u32,
        (lexicals_idx, decls_idx, slots_idx): (u32, u32, u32),
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let name_sym = code.const_sym(name_idx);
        let body_end = body_end as usize;
        let saved = self.current_package();
        let nested_from = self.lexicals.nested_package_bodies.len();
        let save = self.open_block_env_tier();
        // The slots the body can touch (`EnvConsumerSlots::package_scope_lists`),
        // or every slot for a chunk that was never finalized.
        let touched: Option<&[u32]> = code
            .env_consumer_slots
            .package_scope_lists
            .get(slots_idx as usize)
            .map(Vec::as_slice);
        let saved_locals: Vec<Value> = match touched {
            Some(slots) => slots
                .iter()
                .map(|&slot| self.locals[slot as usize].clone())
                .collect(),
            None => self.locals.to_vec(),
        };
        self.set_current_package(name.clone());
        if lexicals_idx == crate::opcode::NO_PACKAGE_LEXICALS {
            let site = (std::ptr::from_ref(code) as usize, *ip);
            self.lexicals.forget_previous_package_run(name_sym, site);
        }
        let lexicals = (lexicals_idx != crate::opcode::NO_PACKAGE_LEXICALS)
            .then(|| crate::vm::vm_value_helpers::const_str(code, lexicals_idx));
        let class_scope =
            lexicals.and_then(|lexicals| self.bind_package_body_lexicals(&name, lexicals));
        // The names the body's own scope declares are its bindings, never a
        // write to a same-named enclosing lexical (#13428).
        let decls = (decls_idx != u32::MAX)
            .then(|| code.constants.get(decls_idx as usize))
            .flatten()
            .and_then(Value::as_list_items);
        // Those it declares with `my` although the package has a variable of
        // the name too, which a nested scope declares (#23622).
        let my_beside_our: Vec<Symbol> = decls
            .iter()
            .flat_map(|items| items.iter())
            .filter_map(|item| match item.view() {
                ValueView::Pair(name, _) => Some(Symbol::intern(name)),
                _ => None,
            })
            .collect();
        let declared: Vec<Symbol> = decls
            .map(|items| {
                items
                    .iter()
                    .filter_map(Value::as_str)
                    .map(Symbol::intern)
                    .collect()
            })
            .unwrap_or_default();
        // The declared element types of the block's `@`/`%` lexicals live in
        // env lanes (`__mutsu_type::%seen`; a key type travels on the hash)
        // under names every package block shares. Hide the enclosing scope's for the body, so what is found
        // afterwards is what the body declared; the enclosing scope's are put
        // back below (#12907, PDF's `my %seen{Any}` next to `my %seen{Hash}`).
        let body_lanes: Vec<Symbol> = lexicals
            .into_iter()
            .flat_map(|lexicals| lexicals.split('\n').map(Symbol::intern))
            .chain(declared.iter().copied())
            .filter(|decl| decl.as_str().starts_with(['@', '%']))
            .map(crate::runtime::runtime_var_meta::type_meta_key_for_sym)
            .collect();
        let outer_lanes: Vec<(Symbol, Option<Value>)> = body_lanes
            .iter()
            .map(|lane| (*lane, self.env().get_sym(*lane).cloned()))
            .collect();
        for lane in &body_lanes {
            self.env_mut().remove_sym(*lane);
        }
        // A body split by the BEGIN prologue declared its typed `@`/`%`
        // lexicals ahead of this run-time part (`my %as{Any:U} = ...` is a
        // declaration there and an assignment here), which recorded their
        // lanes for the package. The assignment checks against that record,
        // so put the package's own lanes back for the body (#15247).
        for (key, value) in self.lexicals.class_body_static_meta_lanes(&name) {
            let lane = Symbol::intern(&key);
            if body_lanes.contains(&lane) {
                self.env_mut().insert_sym(lane, value);
            }
        }
        // A package block is not the top level of the EVAL unit it sits in:
        // its routines keep their lexicals in the package store, and two
        // blocks of one unit may each declare the same name (#17944).
        // The caller's variables still go to the unit's bucket.
        let unit_keys = self.module.enter_package_of_unit();
        // The read-only marks are by name: those of the body's constants end
        // with it.
        let readonly_scope = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        // An outer variable's mark is not that of the body's own of the name,
        // which the prologue's part of a split body declared.
        for name in lexicals.into_iter().flat_map(|names| names.split('\n')) {
            self.lexicals.unmark_readonly(name);
        }
        let result = self.run_range(code, *ip + 1, body_end, compiled_fns);
        let read_only = self.lexicals.readonly_vars.borrow().clone();
        drop(readonly_scope);
        self.module.leave_package_of_unit(unit_keys);
        // What the body declared, recorded per package: its routines read the
        // record whatever way they are entered (`declared_meta_lane` asks the
        // running package's record before the calling frames', as a unit's)
        // and the named-call entry re-injects it
        // (`inject_class_body_statics`). Then the enclosing scope's lanes
        // again.
        for lane in &body_lanes {
            if let Some(ValueView::Str(tc)) = self.env().get_sym(*lane).map(Value::view) {
                let tc = tc.as_str().to_owned();
                self.lexicals.unit_lexical_meta_lanes.write(|t| {
                    t.entry(name.clone())
                        .or_default()
                        .insert(lane.resolve(), Value::str(tc.clone()));
                });
                self.lexicals.class_body_static_types.write(|t| {
                    t.entry(name.clone())
                        .or_default()
                        .insert(lane.resolve(), tc);
                });
            }
        }
        for (lane, previous) in outer_lanes {
            match previous {
                Some(value) => {
                    self.env_mut().insert_sym(lane, value);
                }
                None => {
                    self.env_mut().remove_sym(lane);
                }
            }
        }
        if let Some(lexicals) = lexicals {
            let saved_env = match &save {
                BlockEnvSave::Tier(parent) => &**parent,
                BlockEnvSave::Whole(env) => env,
            };
            self.unbind_package_body_lexicals(&name, lexicals, saved_env);
        }
        if let Some(mark) = class_scope {
            self.end_scoped_fixtures(mark);
        }
        let ClosedBlockEnv {
            base: mut env,
            writes,
            removed,
        } = self.close_block_env_tier(save);
        let removed = removed.unwrap_or_default();
        if let Err(err) = result {
            // An error leaves the body's env in place, as it did when the body
            // wrote straight into it.
            for (k, v) in writes.iter() {
                env.insert_sym(*k, v.clone());
            }
            for k in removed {
                env.remove_sym(k);
            }
            *self.env_mut() = env;
            self.lexicals.nested_package_bodies.truncate(nested_from);
            return Err(err);
        }
        self.set_current_package(saved);
        // Whether `key` is visible in the env the body ended with: a write it
        // made, or (over an intact tier) an entry of the enclosing env it did
        // not remove. On the fallback path `writes` IS that whole env.
        let tier_intact = matches!(writes, BlockWrites::Tier(_));
        let in_body_env = |env: &Env, key: Symbol| {
            writes.contains_key(key)
                || (tier_intact && !removed.contains(&key) && env.contains_key_sym(key))
        };
        // The block's own `my` lexicals (new env keys, not package-qualified or
        // internal) are dropped from the outer scope below (lexical scoping), but
        // a named sub defined in this `package Foo {...}` block closes over them and
        // is called by-name AFTER the block exits. Record them keyed by the package
        // so a `GetGlobal` miss inside Foo's subs can fall back to them. Stored
        // post-body, so the values reflect the block's assignments (e.g. zef's
        // `package Zef::CLI { my $CONFIG = preprocess-args-config-mutate(...); ... }`).
        // So is what a `constant $z` (`our` by default) is bound to: a routine
        // reads it by the bare name, and it never has another value.
        let is_constant = |k: &Symbol| {
            read_only.contains_key(k) && !k.as_str().starts_with(crate::term_names::TERM_PREFIX)
        };
        let mut package_lexicals: Vec<(String, Value)> = Vec::new();
        let mut write_back: Vec<(Symbol, Value)> = Vec::new();
        for (k, v) in writes.iter() {
            let k = *k;
            // `$_`, `$/` and `$!` are the enclosing frame's, also when nothing
            // has written them yet.
            let frame_special = matches!(k.as_str(), "_" | "/" | "!");
            let in_outer = (frame_special || env.contains_key_sym(k)) && !declared.contains(&k);
            // The metadata record of a variable the body declares
            // (`__mutsu_type::p` of `my Int $p`) is the body's own, as the
            // variable is: it is not a package-qualified write, and copying it
            // out made a same-named variable of another scope check its stores
            // against this one's type (#22103).
            let own_meta = k
                .shadow_meta_subject()
                .is_some_and(|subject| declared.contains(&subject));
            if k.contains_str("::") {
                if !own_meta {
                    write_back.push((k, v.clone()));
                }
                // A new key that only contains `::` (it is not a qualified
                // name) is still considered as a package lexical below.
                if in_outer {
                    continue;
                }
            } else if in_outer {
                // A bare key the outer scope also had is normally a WRITE the
                // block made to an enclosing lexical (`my $x = 1; module M { $x
                // = 2 }`), and must propagate out. But an `our $x` DECLARATION
                // inside this block also leaves a bare key — its lexical alias —
                // and that is a NEW binding for the name, not a write to the
                // outer variable. Copying it back made `my $x = 'top'; module M
                // { our $x = 'our' }` leave the mainline `$x` reading 'our'.
                //
                // The two are told apart by the package-qualified twin: an `our`
                // declaration publishes `Pkg::x` alongside the bare alias, so a
                // qualified key this block introduced (absent from the outer
                // env) marks the bare key as this package's own `our` variable.
                // The twin must be NEW, so an outer `$M::x = ...` set before the
                // block does not suppress a genuine write-through.
                let twin = crate::qualified::qualified_var(name_sym, k);
                if !(in_body_env(&env, twin) && !env.contains_key_sym(twin)) {
                    write_back.push((k, v.clone()));
                }
                continue;
            }
            if crate::qualified::is_qualified(k) || k.starts_with("__") {
                continue;
            }
            let bare = k.resolve();
            // Per-frame special variables are never package-block lexicals a
            // named sub closes over: the topic `$_` (env "_"), `$/` ("/"),
            // `$!` ("!"), `?`-compile-time / `*`-dynamic names, `self`, and
            // digit capture keys ("0", "1", ...). A `use`/`for`/`given` in
            // the module body can leave a load-time topic in env; recording
            // it would make `package_scope_lexical` (consulted BEFORE env in
            // GetGlobal) permanently shadow every later per-call topic bind
            // inside this package's subs (Test::META's
            // `.map({ dist-dir.add($_) })` read the module-load leftover).
            // Mirrors the class-body static exclusion in
            // `register_class_decl`.
            if bare == "_"
                || bare == "/"
                || bare == "self"
                || bare.starts_with('?')
                || bare.starts_with('!')
                || bare.starts_with('*')
                || bare.chars().next().is_some_and(|c| c.is_ascii_digit())
            {
                continue;
            }
            // Record ONLY genuine `my` lexicals. An `our` package variable also
            // leaves a bare env key here, but it has a qualified twin in the
            // `our` store (`Pkg::name`) that is the authoritative value — and it
            // can be set from OUTSIDE the package (`$Pkg::msg = ...`), which this
            // bare snapshot would not see. Recording it would let the stale
            // declaration-time snapshot shadow the real `our` value on read
            // (`package_scope_lexical` is consulted before the `our` fallback).
            let qualified = crate::qualified::qualified(name_sym, k);
            if !my_beside_our.contains(&k)
                && !is_constant(&k)
                && (self.bare_name_is_our_var(qualified.as_str())
                    // A type of the name takes the qualified key too.
                    || in_body_env(&env, qualified)
                        && !writes.get(qualified).is_some_and(|v| {
                            crate::runtime::registration_class_body_exit::binds_own_type(qualified.as_str(), v)
                        }))
            {
                continue;
            }
            package_lexicals.push((bare, v.clone()));
        }
        // A closure that a routine makes shares the variable with it.
        for (bare, value) in &mut package_lexicals {
            let mut held = std::mem::replace(value, Value::NIL);
            // A method captured a constant in a plain cell. The record is what
            // says that it is one.
            let sym = Symbol::intern(bare);
            if held.is_container_ref()
                && is_constant(&sym)
                && self.has_our_var(crate::qualified::qualified(name_sym, sym).as_str())
            {
                held = held.deref_container();
            }
            *value = crate::runtime::registration_class_body_exit::share_body_static_scalar(
                bare,
                held,
                read_only.get(&Symbol::intern(bare)).copied(),
            );
        }
        // The declared element types of the block's `@`/`%` lexicals live in
        // env lanes (`__mutsu_type::%seen`; a key type travels on the hash)
        // under names every package block shares: left in the enclosing env, the next block declaring a
        // same-named typed hash overwrote them, and this block's routines then
        // checked their stores against the other's types (#12907, PDF's
        // `my %seen{Any}` next to `my %seen{Hash}`). Record them per package,
        // for the routines' entry to put back (`inject_class_body_statics`),
        // and keep them out of the enclosing env.
        let mut lane_keys: Vec<Symbol> = Vec::new();
        for (bare, _) in &package_lexicals {
            if bare.starts_with(['@', '%']) {
                // The block's subs enter with its `@`/`%` lexicals injected
                // (and the caller's same-named lanes cleared), as a class's
                // methods do with its statics.
                self.lexicals.class_body_static_names.write(|t| {
                    t.entry(name.clone()).or_default().insert(bare.clone());
                });
                let sym = Symbol::intern(bare);
                lane_keys.push(crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym));
            }
        }
        if !lane_keys.is_empty() {
            for (k, v) in writes.iter() {
                if lane_keys.contains(k)
                    && let ValueView::Str(tc) = v.view()
                {
                    self.lexicals.class_body_static_types.write(|t| {
                        t.entry(name.clone())
                            .or_default()
                            .insert(k.resolve(), tc.as_str().to_owned());
                    });
                }
            }
            write_back.retain(|(k, _)| !lane_keys.contains(k));
        }
        // The block's subs enter with its `@`/`%` lexicals injected (and the
        // caller's same-named lanes cleared), as a class's methods do with
        // its statics.
        for (bare, _) in &package_lexicals {
            if bare.starts_with(['@', '%']) {
                self.lexicals.class_body_static_names.write(|t| {
                    t.entry(name.clone()).or_default().insert(bare.clone());
                });
            }
        }
        drop(writes);
        let nested = self.lexicals.nested_package_bodies.split_off(nested_from);
        self.share_lexicals_with_nested_packages(&name, &package_lexicals, &nested);
        if !crate::qualified::is_global_package(self.current_package_sym()) {
            self.lexicals.nested_package_bodies.extend(nested);
            self.lexicals.nested_package_bodies.push(name_sym);
        }
        if !package_lexicals.is_empty() {
            self.lexicals.package_lexicals_write(|table| {
                let store = table.entry(name).or_default();
                for (bare, v) in package_lexicals {
                    store.insert(bare, v);
                }
            });
        }
        for (k, v) in write_back {
            env.insert_sym(k, v);
        }
        // Restore the locals the body touched, then pull back from `env` the
        // ones whose env mirror the compiler keeps live (`code.needs_env_sync`,
        // `compute_needs_env_sync` in `opcode.rs`), so a body's write to an
        // enclosing lexical (`my $x = 1; module M { $x = 2 }`) survives while a
        // body `my` that reuses an outer slot does not. A slot the body cannot
        // reach is left alone: restoring it would be a no-op.
        //
        // Only a slot whose mirror is live may be read from `env`: `env`'s bare
        // keys are pre-seeded with a decl-seed placeholder (`Any`) for every
        // mainline lexical, and a "slot-authoritative" local never overwrites
        // that placeholder on assignment, so reading it for any other slot
        // copied the placeholder over a live local
        // (`todo/tickets/package-block-resets-an-outer-lexical-declared-before-any-env-flush.md`).
        let sync = |idx: usize| code.needs_env_sync.get(idx).copied().unwrap_or(true);
        match touched {
            Some(slots) => {
                for (&slot, saved) in slots.iter().zip(saved_locals) {
                    let idx = slot as usize;
                    let synced = sync(idx)
                        .then(|| code.local_sym(idx))
                        .flatten()
                        .and_then(|sym| env.get_sym(sym).cloned());
                    self.locals[idx] = synced.unwrap_or(saved);
                }
            }
            None => {
                self.locals.refill_from(&saved_locals);
                for (idx, local_name) in code.locals.iter().enumerate() {
                    if !sync(idx) {
                        continue;
                    }
                    if let Some(val) = env.get(local_name).cloned() {
                        self.locals[idx] = val;
                    }
                }
            }
        }
        *self.env_mut() = env;
        *ip = body_end;
        Ok(())
    }
    /// Record the variables `own` of the body of `package` for the packages
    /// `nested` in it as well: their routines see one that no nearer body
    /// declares. The nested bodies have ended, so what they declare is there.
    // Cost: O(n * m), n = `nested`, m = `own`; O(1) when either is empty.
    fn share_lexicals_with_nested_packages(
        &mut self,
        package: &str,
        own: &[(String, Value)],
        nested: &[Symbol],
    ) {
        for &inner in nested {
            let missing: Vec<(String, Value)> = {
                let table = self.lexicals.package_lexicals.read();
                let known = table.get(inner.as_str());
                own.iter()
                    .filter(|(bare, _)| {
                        !known.is_some_and(|names| names.contains_key(bare))
                            && !self.has_our_var(
                                crate::qualified::qualified(inner, Symbol::intern(bare)).as_str(),
                            )
                    })
                    .cloned()
                    .collect()
            };
            if missing.is_empty() {
                continue;
            }
            for (bare, _) in missing.iter().filter(|(b, _)| b.starts_with(['@', '%'])) {
                let lane =
                    crate::runtime::runtime_var_meta::type_meta_key_for_sym(Symbol::intern(bare))
                        .resolve();
                let element_type = self
                    .lexicals
                    .class_body_static_types
                    .read()
                    .get(package)
                    .and_then(|types| types.get(&lane).cloned());
                self.lexicals.class_body_static_names.write(|t| {
                    t.entry(inner.resolve()).or_default().insert(bare.clone());
                });
                if let Some(tc) = element_type {
                    self.lexicals.class_body_static_types.write(|t| {
                        t.entry(inner.resolve()).or_default().insert(lane, tc);
                    });
                }
            }
            self.lexicals.package_lexicals_write(|table| {
                table.entry(inner.resolve()).or_default().extend(missing);
            });
        }
    }
}
