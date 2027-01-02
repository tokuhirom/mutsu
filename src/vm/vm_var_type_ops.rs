//! `SetVarType` / `SetVarTypeScoped` — declaration-time type-constraint
//! registration for `my TYPE $x` (and the typed `@`/`%` container forms).
use super::*;

impl Interpreter {
    /// Execute a `SetVarType` / `SetVarTypeScoped` / `SetVarTypeHoisted` op.
    /// `scoped` selects the env-only registration used for a scalar `my`/`state`
    /// lexically inside a routine (see `OpCode::SetVarTypeScoped`); the
    /// registration store is the ONLY difference between the first two ops — the
    /// Nil→type-object seeding and container tagging below are shared.
    ///
    /// `hoisted` marks the block-entry pre-registration emitted by
    /// `Compiler::hoist_typed_var_decls` (see `OpCode::SetVarTypeHoisted`): the
    /// declaration has not run yet, so anything currently bound to the name
    /// belongs to an enclosing scope and MUST NOT be written. It therefore only
    /// registers the constraint, and seeds the type object solely for a name
    /// that has no binding at all.
    // Cost: O(p), p = packages probed to qualify a user type name
    // (`resolve_type_in_current_package`, skipped for unshadowed core names); the type-object
    // seed path adds an O(L) by-name local update, L = locals of the chunk, only while the
    // variable is still unbound.
    pub(super) fn exec_set_var_type(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        name_idx: u32,
        tc_idx: u32,
        scoped: bool,
        hoisted: bool,
    ) -> Result<(), RuntimeError> {
        // The declaration reads back the record it writes: that is the slot's
        // own path, not an escape (ADR-21148 §2.0).
        #[cfg(debug_assertions)]
        let _decl = crate::vm::vm_slot_type_constraint::debug_type_decl_scope();
        // Both operands are constant-pool `&str`s owned by `code`, which is not
        // borrowed from `self` — so they need no copy. Taking one anyway cost
        // two heap allocations (and two frees) on EVERY execution of a typed
        // declaration; this op was the single largest identified allocation
        // site on a `JSON::Fast.from-json` parse at 172,747 allocations per 100
        // records (#8830).
        let name: &str = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // The name's symbol comes from the chunk's constant-pool table instead
        // of a `Symbol::intern` per use (this op interned it twice).
        let name_sym = code.const_sym(name_idx);
        let raw_constraint: &str = crate::vm::vm_value_helpers::const_str(code, tc_idx);
        // The compiler names a lexical type by its registered name; one this
        // run did not register under it is looked up by its spelling.
        let plain_spelling;
        let raw_constraint = if raw_constraint.contains('\u{0}')
            && !self.names_registered_lexical_types(raw_constraint)
        {
            plain_spelling = crate::value::user_facing_type_name(raw_constraint).into_owned();
            plain_spelling.as_str()
        } else {
            raw_constraint
        };
        if scoped
            && !hoisted
            && let Some((slot, seed)) =
                self.baked_native_decl_seed(code, *ip, name_idx, tc_idx, raw_constraint)
        {
            crate::runtime::runtime_var_meta::mark_env_type_constraint_seen_for(name_sym);
            self.locals[slot] = seed;
            *ip += 1;
            return Ok(());
        }
        let type_key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(name_sym);
        // A slot whose constraint is baked into the code writes no
        // name-keyed record: its readers answer from the bake, and every
        // escape point seeds the cell it makes from the slot (ADR-21148
        // stage 2).
        let baked_decl_slot = (scoped && !hoisted && !name.starts_with(['@', '%', '&']))
            .then(|| {
                let previous = (*ip).checked_sub(1)?;
                match code.ops.get(previous)? {
                    OpCode::SetVarDynamic {
                        name_idx: preceding_name,
                        local_slot: Some(slot),
                        ..
                    } if *preceding_name == name_idx => Some(*slot as usize),
                    _ => None,
                }
            })
            .flatten()
            .filter(|&slot| code.declares_slot(slot) && self.slot_type_record_retired(code, slot));
        if baked_decl_slot.is_none() {
            self.save_type_meta_for_scope_exit(type_key);
        }
        // Empty constraint = CLEAR: an untyped expression-position
        // declaration dropping a stale same-named constraint (the
        // compiler never emits an empty string for a real type).
        if raw_constraint.is_empty() {
            self.vm_set_var_type_constraint(name, None);
            *ip += 1;
            return Ok(());
        }
        // Resolve type capture variables (e.g., `T` → `Int` when `::T`
        // was captured earlier in the signature). Through the `try_` form
        // (#8815's split) so the overwhelmingly common case -- a plain
        // constraint like `int` or `Str` with no capture, generic or package
        // alias to resolve -- borrows the constant-pool string instead of
        // allocating a copy of it to immediately compare and drop.
        //
        // A plain builtin name nothing shadows resolves to itself through every
        // step below; the per-site memo answers that without asking them
        // (see `type_decl_constraint_is_plain_builtin`).
        let plain_builtin =
            self.type_decl_constraint_is_plain_builtin(code, tc_idx, raw_constraint);
        // A registered user class or role named as written resolves to itself
        // too, per site for one registry generation and package, with the env
        // bindings that could rename it asked again here
        // (`type_decl_constraint_is_plain_user_type`). Only the routine-scoped
        // declaration takes it: its registration is the env entry the seed
        // below reads back.
        let plain_user = !plain_builtin
            && scoped
            && !hoisted
            && self.type_decl_constraint_is_plain_user_type(code, tc_idx, raw_constraint);
        let constraint: std::borrow::Cow<'_, str> = if plain_builtin || plain_user {
            std::borrow::Cow::Borrowed(raw_constraint)
        } else {
            match loan_env!(self, try_resolved_type_capture_name(raw_constraint)) {
                Some(resolved) => std::borrow::Cow::Owned(resolved),
                None => std::borrow::Cow::Borrowed(raw_constraint),
            }
        };
        // Container metadata is later rendered as `Array[T]`/`Hash[T]`, so a
        // user type used unqualified inside a module must retain the same
        // package-qualified identity as the type checker.  Keeping the raw
        // spelling (`DataSlice`) made a typed array report `Array[DataSlice]`
        // even though its elements were instances of `Dan::DataSlice`.
        //
        // A core name that nothing shadows is skipped, and that is not merely
        // an optimization of a walk that would have returned `None`: this op
        // runs on EVERY execution of a typed declaration, and the walk it
        // guards ends in `resolve_lexical_type_key`, whose miss path is a
        // linear scan of every registry key. Without the guard, JSON::Fast's
        // 43 `my int`/`my str` declarations doubled bench-json-fast
        // (3.35G -> 6.91G simulated instructions, 22% of the run in `memcmp`
        // alone) — `news/2026-09/typed-decl-package-probe-regression.md`.
        //
        // Neither probe builds a searcher per execution: qualification is a
        // memoized flag of the constraint's symbol (`qualified::is_qualified`),
        // and the `[` probe is a byte scan (`str_scan.rs`).
        let constraint: std::borrow::Cow<'_, str> = if !plain_builtin
            && !plain_user
            && !crate::qualified::is_qualified(match &constraint {
                // The constant-pool spelling has its symbol in the chunk's table.
                std::borrow::Cow::Borrowed(_) => code.const_sym(tc_idx),
                std::borrow::Cow::Owned(resolved) => Symbol::intern(resolved),
            })
            && !crate::runtime::utils::has_bracket(constraint.as_ref())
            && !self.unshadowed_builtin_type_name(&constraint)
        {
            match self.resolve_type_in_current_package(&constraint) {
                Some(resolved) => std::borrow::Cow::Owned(resolved),
                None => constraint,
            }
        } else if !plain_builtin
            && !plain_user
            && let Some((base, _)) = constraint.split_once('[')
            && !base.is_empty()
            && !crate::qualified::is_qualified_str(base)
            && !self.unshadowed_builtin_type_name(base)
        {
            // A parameterized user role/class (`my LA[P] $x`) imported from a
            // module: its type object must carry the exporter's qualified
            // name (`LAM::LA[P]`), or `.=` and `.^name` look up the bare
            // spelling and miss the type's methods.
            let resolved = self.resolve_declared_type_name(&constraint);
            if resolved == *constraint {
                constraint
            } else {
                std::borrow::Cow::Owned(resolved)
            }
        } else {
            constraint
        };
        // A container's recorded element type names the package's type by its
        // plain spelling (`package_type_spelling` pins it where it is checked),
        // which is also what `.of` and `Array[T]` show.
        let constraint = if name.starts_with(['@', '%'])
            && let Some(own) = constraint.strip_prefix("CORE::")
            && !own.contains(['[', '{', '('])
            && self.has_type_direct(crate::runtime::types::strip_type_smiley(own).0)
        {
            std::borrow::Cow::Owned(own.to_string())
        } else {
            constraint
        };
        // Clear stale atomic CAS state when an @-variable is
        // (re-)declared with a type constraint like atomicint. Not on the
        // hoist: the state belongs to whatever container is bound right now,
        // which is the enclosing scope's, not this declaration's.
        if !hoisted && name.starts_with('@') && constraint == "atomicint" {
            self.threads.clear_atomic_array_state(name);
        }
        if baked_decl_slot.is_some() {
            // The latch the typed-store gates ask stays set for the name, as
            // a record write would have set it.
            crate::runtime::runtime_var_meta::mark_env_type_constraint_seen_for(name_sym);
        } else if scoped {
            let plain_meta =
                (plain_builtin || plain_user).then(|| code.constants[tc_idx as usize].clone());
            self.loan_env_for(|i| {
                i.set_var_type_constraint_routine_scoped(
                    name,
                    name_sym,
                    type_key,
                    &constraint,
                    plain_meta,
                )
            });
        } else {
            self.loan_env_for(|i| i.set_var_type_constraint_decl(name, name_sym, &constraint));
        }
        // An object hash's declaration tags its slot's hash last (below).
        let decl_hash_constraint = (!hoisted && name.starts_with('%') && constraint.contains('{'))
            .then(|| constraint.to_string());
        // For scalar variables, if the current value is Nil, set it to the type object.
        // Exception: if the constraint is "Nil", keep the value as Nil
        // (the Nil type object is Nil itself, not the Package "Nil").
        // A declaration whose slot is its variable's only home (`SetVarDynamic`
        // took the env-free lane for it) seeds the slot and nothing else: no env
        // entry exists to seed or to take back at scope exit.
        let env_free_slot = (!hoisted && !name.starts_with('@') && !name.starts_with('%'))
            .then(|| {
                let previous = (*ip).checked_sub(1)?;
                match code.ops.get(previous)? {
                    OpCode::SetVarDynamic {
                        name_idx: preceding_name,
                        dynamic,
                        local_slot: Some(slot),
                        type_follows: true,
                        bind_declaration,
                        ..
                    } if *preceding_name == name_idx => self.env_free_decl_slot(
                        code,
                        name,
                        *dynamic,
                        *bind_declaration,
                        Some(*slot),
                    ),
                    _ => None,
                }
            })
            .flatten();
        if let Some(slot) = env_free_slot
            && constraint != "Nil"
        {
            let init_val = self.decl_nil_seed(
                code,
                tc_idx,
                name_sym,
                &constraint,
                (plain_user, plain_builtin, scoped),
            );
            self.locals[slot] = init_val;
        } else if !name.starts_with('@')
            && !name.starts_with('%')
            && constraint != "Nil"
            // `my Any $x is default(Nil)` starts as its default, `Nil`.
            && !self.var_default(name).is_some_and(Value::is_nil)
        {
            // On the hoist an EXISTING binding is the enclosing scope's, and
            // seeding it would overwrite the outer variable's value for good
            // (the block-exit restore only puts the metadata back). Seed only a
            // name nothing has bound — the shape the hoist exists for.
            let current = self.env().get_sym(name_sym);
            // A declaration with an `is default` trait deferred this op past its
            // initializer and the trait: the variable's value then lives in the
            // slot the trait op names (an env-free slot has no env entry), and
            // a non-Nil value there is the initializer or the default -- not a
            // variable still waiting for its type-object seed.
            let trait_slot_holds_value = !hoisted
                && (*ip)
                    .checked_sub(1)
                    .and_then(|previous| match code.ops.get(previous) {
                        Some(OpCode::ApplyVarTrait {
                            name_idx: preceding_name,
                            slot: Some(slot),
                            ..
                        }) if *preceding_name == name_idx => self.locals.get(*slot as usize),
                        _ => None,
                    })
                    .is_some_and(|v| !matches!(v.deref_container().view(), ValueView::Nil));
            let is_nil = if hoisted {
                current.is_none()
            } else {
                !trait_slot_holds_value
                    && matches!(current.map(Value::view), Some(ValueView::Nil) | None)
                    // A declaration compiled in expression position stores its
                    // initializer first and registers the type after
                    // (`f(my Int $u = 5)`, bytecode `SetLocalDecl; GetLocal;
                    // SetVarType`): the variable's only home is the slot just
                    // read, which already holds the value, so seeding the env
                    // with the type object would be written back over it.
                    && !(*ip)
                        .checked_sub(1)
                        .and_then(|previous| match code.ops.get(previous) {
                            Some(OpCode::GetLocal(slot)) => Some(*slot as usize),
                            _ => None,
                        })
                        .is_some_and(|slot| {
                            code.locals.get(slot).is_some_and(|n| n == name)
                                && self.locals.get(slot).is_some_and(|v| {
                                    !matches!(v.view(), ValueView::Nil | ValueView::Package(_))
                                })
                        })
            };
            // ... or the variable still holds a DEAD seed: a type object for a
            // name nothing has registered. `hoist_typed_var_decls` emits a
            // block-entry `SetVarType` for every top-level `my TYPE $x`, which
            // runs BEFORE the `class`/`role` statements of the same block, so
            // for a type declared inside a package (`module M { class C {…} }`,
            // and anything an `EVAL` compiles while a module's sub is running)
            // the constraint was not yet resolvable and the hoist seeded a bare,
            // never-registered `C` with no methods. That value is not a
            // legitimate one — no assignment can produce a type object for an
            // unknown type — so the declaration itself re-seeds it now that the
            // type exists. Without this the dead seed lives in `env` under the
            // sigil-stripped key a bareword `C` also reads, so `my C $C .= new`
            // (the fused form calls `.new` on the *bareword*) died with
            // "Unknown method ... new on C". Re-seeding an already-correct value
            // is a no-op: the seed is a pure function of the constraint.
            // `Any` — the reset a fresh declaration's `SetVarDynamic` leaves in
            // a loop body — is known by construction, which settles that
            // steady state without the probe.
            let is_dead_seed = !is_nil
                && matches!(
                    current.map(Value::view),
                    Some(ValueView::Package(p))
                        if p != crate::symbol::wk::any() && !self.type_name_is_known(p.as_str())
                );
            // The type comes after the trait: the cell that the initializer
            // made, for a routine that writes the variable, has none yet. A
            // `:=` declaration names the container of another variable, whose
            // type is its own.
            if !hoisted
                && !matches!(constraint.as_ref(), "Any" | "Mu")
                && let Some(cell) = self.declared_slot_cell(code, *ip, name)
                && let cell = Self::value_cell_of(&cell)
                && crate::value::lookup_cell_constraint(&cell).is_none()
                && !Self::declares_by_binding(code, *ip, name_idx)
            {
                let display = format!("${name}");
                crate::value::register_container_constraint_named(&cell, &constraint, &display);
            }
            if is_nil || is_dead_seed {
                // The declaration's own symbol: the by-name forms re-interned
                // `name` three times per execution (#12151).
                let init_val = self.decl_nil_seed(
                    code,
                    tc_idx,
                    name_sym,
                    &constraint,
                    (plain_user, plain_builtin, scoped),
                );
                if hoisted {
                    // The seed creates a binding for a name nothing bound yet.
                    // Record that absence for the innermost branch/loop body
                    // scope, so its exit takes the seed away again: the
                    // declaration's own `SetVarDynamic` finds the seed and
                    // would otherwise see an existing binding to shadow, not a
                    // fresh one to remove (#13516).
                    self.save_lexical_type_binding_for_scope_exit(name);
                }
                // A declaration's SetVarDynamic directly precedes this op.
                // Its slot is authoritative when an inner `my` shadows an
                // outer variable with the same name: a by-name lookup would
                // seed the outer slot and leave the inner one at Nil.
                let declaration_slot =
                    (*ip)
                        .checked_sub(1)
                        .and_then(|previous| match code.ops.get(previous) {
                            Some(OpCode::SetVarDynamic {
                                name_idx: preceding_name,
                                local_slot: Some(slot),
                                type_follows: true,
                                ..
                            }) if *preceding_name == name_idx => Some(*slot as usize),
                            _ => None,
                        });
                if declaration_slot
                    .is_some_and(|slot| self.seed_pending_hoist_cell(slot, &init_val))
                {
                    // The cell a hoisted sub shares is the variable's home in
                    // the slot and the env alike.
                    *ip += 1;
                    return Ok(());
                }
                // A routine's own plain `my TYPE $x` is a fresh binding: no
                // alias, package or unit redirect applies to it, so it takes
                // the writer its own store takes (`exec_set_local_op`).
                if scoped
                    && !hoisted
                    && declaration_slot.is_some_and(|slot| code.is_plain_local(slot))
                {
                    self.set_env_plain_lexical(name, Some(name_sym), init_val.clone());
                } else {
                    self.set_env_with_main_alias_sym(name, Some(name_sym), init_val.clone());
                }
                if let Some(slot) = declaration_slot {
                    self.update_local_at_slot(code, slot, name, &init_val);
                } else {
                    self.update_local_if_exists(code, name, &init_val);
                }
            }
        } else if let Some(value) = (!hoisted && !Self::hiding_declaration_starts(code, *ip))
            .then(|| self.get_env_with_main_alias(name))
            .flatten()
        {
            // The declaration's own key part: the key type has no name-keyed
            // record to read back (#21148).
            let key_type = Interpreter::container_constraint_parts(name, &constraint)
                .key_type
                .map(str::to_string);
            let info = crate::runtime::ContainerTypeInfo {
                value_type: loan_env!(self, var_type_constraint(name))
                    .unwrap_or_else(|| constraint.into_owned()),
                key_type,
                declared_type: None,
            };
            // Hashes embed metadata in `HashData`; write the tagged value
            // back (no-op Arc for array/instance side-table containers).
            // Tagging an object hash also re-keys it by `.WHICH`
            // (see `tag_container_metadata`).
            // A variable that a closure captures lives in a shared cell, which
            // the declaration's own slot names: the by-name lookup may have
            // found the variable of an enclosing scope.
            if let Some(cell) = self.declared_slot_cell(code, *ip, name) {
                let tagged = self.tag_container_metadata(cell.load(), info);
                cell.lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .clone_from(&tagged);
            } else {
                let tagged = self.tag_container_metadata(value, info);
                self.set_env_with_main_alias(name, tagged.clone());
                self.update_local_if_exists(code, name, &tagged);
            }
        }
        // Last, after the container tagging above: that step can put the
        // binding a by-name lookup found (an outer scope's same-named hash)
        // into the slot, and the declaration's own hash replaces it here.
        if let Some(constraint) = decl_hash_constraint {
            self.seed_decl_hash_key_type(code, *ip, name_idx, name, &constraint);
        }
        *ip += 1;
        Ok(())
    }

    /// Whether the declaration whose `SetVarType` stands at `ip` binds its
    /// variable (`my Int $k is default(4) := $o`).
    // Cost: O(d), d the instructions of the initializer and the trait.
    fn declares_by_binding(code: &CompiledCode, ip: usize, declared: u32) -> bool {
        code.ops[..ip]
            .iter()
            .rev()
            .find_map(|op| match op {
                OpCode::SetVarDynamic {
                    name_idx,
                    bind_declaration,
                    ..
                } if *name_idx == declared => Some(*bind_declaration),
                _ => None,
            })
            .unwrap_or(false)
    }

    /// Whether the declaration at `ip` is one of a block written in a routine,
    /// or hides a variable of a scope around the code, and its initializer is
    /// still to run. Its name then answers an outer variable, if any, and so
    /// can its slot, which starts as what the name answers when the block's
    /// code runs in the frame around it.
    // Cost: O(1).
    fn hiding_declaration_starts(code: &CompiledCode, ip: usize) -> bool {
        matches!(
            ip.checked_sub(1).and_then(|at| code.ops.get(at)),
            Some(OpCode::SetVarDynamic { local_slot: Some(slot), shadows_by_name, .. })
                if *shadows_by_name
                    || !code.is_routine && code.binds_slot_in_routine(*slot as usize)
        )
    }

    /// The shared cell in the slot of the variable `name` that the declaration
    /// at `ip` has just initialized or given its `is default` trait.
    // Cost: O(|name|).
    fn declared_slot_cell(
        &self,
        code: &CompiledCode,
        ip: usize,
        name: &str,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        let slot = match code.ops.get(ip.checked_sub(1)?)? {
            OpCode::SetLocal(slot) => *slot,
            OpCode::ApplyVarTrait { slot, .. } => (*slot)?,
            _ => return None,
        } as usize;
        if code.locals.get(slot)? != name {
            return None;
        }
        match self.locals.get(slot)?.view() {
            ValueView::ContainerRef(cell) => Some(cell.clone()),
            _ => None,
        }
    }

    /// Whether the declaration constraint at constant `tc_idx` is a plain
    /// builtin type name that nothing shadows — one for which
    /// `exec_set_var_type`'s resolution steps (type-capture substitution,
    /// package and constant aliases, package qualification) all return the
    /// spelling unchanged.
    ///
    /// The steps that can say otherwise without a registry write are asked
    /// on every call, and are two loads in the common program: a `::T`
    /// capture bound under the constraint's own name (`has_type_capture_binding`:
    /// a per-name filter word, plus one env probe only when a capture of a
    /// name with that filter bit was ever bound) and a module package alias
    /// of this very spelling (`package_type_aliases`' alias-key union).
    /// A constant alias cannot rename a known type (`type_alias_target`
    /// answers `None` for every `is_known_type_constraint` name before it looks
    /// at any binding). What remains — a user `subset`/`enum`/`role` declared
    /// under the builtin name — lives in the registry, so the answer is
    /// memoized per site for one registry write generation
    /// ([`crate::value::TypeDeclSiteCaches`]).
    // Cost: O(|name|) on a memo hit (the capture filter hashes the name; an
    // env probe on a filter hit); a miss adds O(|name|) for the spelling
    // checks plus three registry probes.
    pub(super) fn type_decl_constraint_is_plain_builtin(
        &self,
        code: &CompiledCode,
        tc_idx: u32,
        constraint: &str,
    ) -> bool {
        // A bound `::T` capture under THIS constraint's name is what the
        // capture step would substitute, so that is what is asked -- through
        // the per-name filter, an env probe only when a capture of a name
        // hashing alike was ever bound. The process-global "any capture was
        // ever bound" latch alone turned the memo off for every declaration
        // of a program one of whose dependencies binds some `::T`.
        // Likewise a package alias renames a short spelling only when some
        // package aliases exactly this name: `package_type_alias` answers
        // `None` for a name outside the alias-key union, so that union is the
        // gate, not whether any module imported any alias at all.
        if self.has_type_capture_binding(constraint)
            || self.types.package_type_aliases.contains_name(constraint)
            || self.types.core_type_name_is_imported(constraint)
        {
            return false;
        }
        let generation = self.types.registry_write_generation();
        let sites = code.constants.len();
        let idx = tc_idx as usize;
        if code.type_decl_sites.cached(sites, idx, generation) {
            return true;
        }
        let plain = crate::runtime::utils::is_known_type_constraint(constraint)
            && !constraint
                .bytes()
                .any(|b| matches!(b, b':' | b'(' | b'[' | b'{' | b' '))
            && self.unshadowed_builtin_type_name(constraint);
        if plain && self.types.registry_write_generation() == generation {
            code.type_decl_sites.remember(sites, idx, generation);
        }
        plain
    }

    /// [`Self::type_decl_constraint_is_plain_builtin`] for a type name with no
    /// constant of its own (a loop parameter's), unmemoized.
    // Cost: O(|name|) plus three registry probes.
    #[cfg(feature = "jit")]
    pub(super) fn type_name_is_plain_builtin(&self, name: &str) -> bool {
        !self.has_type_capture_binding(name)
            && !self.types.package_type_aliases.contains_name(name)
            && self.unshadowed_builtin_type_name(name)
    }

    /// Record this name's PRE-declaration env-scoped constraint metadata
    /// (`__mutsu_type::<name>`) into the
    /// innermost branch/loop-body scope, so `pop_loop_local_scope` puts it back
    /// — or removes it — when that body exits.
    ///
    /// Without this, a typed declaration that SHADOWS an already-existing outer
    /// binding of the same name leaks its constraint onto the outer variable:
    /// `my $x; if True { my Str $x = "a" }; $x = 42` died with "expected Str".
    /// `exec_block_local_scope_op`'s exit cleanup (ADR-0042 slice 1 step 4)
    /// deliberately skips every name that already existed in `env` before the
    /// branch — those are `pop_loop_local_scope`'s job — so a shadowing
    /// declaration's metadata was never undone by anything; and loop bodies
    /// (`while`/`until`/C-style `loop`/`repeat`/`for`) have no branch-exit
    /// cleanup at all, so they leaked for fresh declarations too.
    ///
    /// The save must happen HERE, at the moment the constraint is about to be
    /// overwritten, and not where `exec_set_local_op` records a shadowed
    /// binding's value: the compiler emits the type-constraint op BEFORE the
    /// declaration's own `SetLocalDecl` store, so by the time the store runs the
    /// metadata has already been clobbered and there is nothing left to save.
    /// (ADR-0042 §10 records a prototype that hooked the store instead and was
    /// measured to have no effect — this ordering is why.)
    ///
    /// First write wins (`or_insert`), so a loop body that re-declares on every
    /// iteration still restores the value from before the loop, matching how the
    /// surrounding shadow-restore records a name once per scope.
    fn save_type_meta_for_scope_exit(&mut self, type_key: Symbol) {
        // First write wins, so once this scope has recorded the key there is
        // nothing left to do — and in particular no reason to clone the env
        // value that `or_insert` would drop again. A loop body that
        // re-declares on every iteration takes this exit on all but the
        // first, which is the shape the save exists for (#8898).
        let Some(scope) = self.topic_state.loop_local_saved_env.last() else {
            return;
        };
        if scope.contains_key(&type_key) {
            return;
        }
        let prev = self.env().get_sym(type_key).cloned();
        if let Some(scope) = self.topic_state.loop_local_saved_env.last_mut() {
            scope.insert(type_key, prev);
        }
    }

    /// The scalar type constraint a by-name (`SetGlobal`) store to `name` must
    /// satisfy, and whether it came from the target cell.
    ///
    /// A routine's write to one of its own free variables (a mainline lexical
    /// it captured, ADR-0024, or a file-scope lexical of its compunit,
    /// ADR-0039) lands in the shared cell `unit_lexical_slot` resolves, not in
    /// whatever `env` holds under that name — `env` is a child of the CALLER's
    /// env, so its `__mutsu_type::` entry can be a same-named typed `my` of the
    /// calling scope (#10049). The constraint belongs to the container
    /// (ADR-0042), so for such a store the cell's own `of` is authoritative,
    /// and an untyped cell means no constraint at all. A store to a class-body
    /// static checks the type its class recorded for it
    /// (`class_body_static_store_type`), and one to a package block's `my` the
    /// type its cell carries. Every other store keeps the
    /// name-keyed lane.
    // Cost: O(p + e), p = packages probed by `unit_lexical_slot`, e = env
    // chain depth for the name-keyed fallback.
    pub(crate) fn by_name_store_scalar_constraint(
        &self,
        name: &str,
        name_sym: Symbol,
        free_var_store: bool,
    ) -> (Option<String>, bool) {
        if free_var_store
            && let Some(slot) = self.unit_lexical_slot(name, None)
            && let ValueView::ContainerRef(cell) = slot.view()
        {
            let constraint = crate::value::lookup_cell_constraint(&cell)
                .filter(|c| c.element_of.is_none())
                .map(|c| c.ty);
            return (constraint, true);
        }
        // The same for a variable the running routine or closure closes over
        // through its frame's link to the declaring activation.
        if free_var_store
            && (self.env().frame_capture_holds(name_sym)
                || self.running_code_routine_scoped(name, Some(name_sym)))
            && let Some(ValueView::ContainerRef(cell)) =
                self.env().get_sym(name_sym).map(Value::view)
        {
            let constraint = crate::value::lookup_cell_constraint(&cell)
                .filter(|c| c.element_of.is_none())
                .map(|c| c.ty);
            return (constraint, true);
        }
        if free_var_store && let Some(constraint) = self.class_body_static_store_type(name) {
            return (constraint, true);
        }
        if free_var_store && let Some((_, cell)) = self.our_package_scalar_cell(name) {
            let constraint = crate::value::lookup_cell_constraint(&cell)
                .filter(|c| c.element_of.is_none())
                .map(|c| c.ty);
            return (constraint, true);
        }
        // A package block's own `my`: its routine's `env` may hold the type of
        // a caller's same-named parameter instead.
        if free_var_store && let Some(held) = self.package_scope_lexical(name) {
            let constraint = match held.view() {
                ValueView::ContainerRef(cell) => crate::value::lookup_cell_constraint(&cell)
                    .filter(|c| c.element_of.is_none())
                    .map(|c| c.ty),
                _ => None,
            };
            return (constraint, true);
        }
        (self.var_type_constraint_sym(name_sym), false)
    }
}
