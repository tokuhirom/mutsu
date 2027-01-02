//! Per-activation free variables of a sub declared inside a routine
//! (mutsu#9111; the compile-time half is `compiler/lexsub_aliases.rs`).
//!
//! `sub sh($p) { my sub t() { $p }; -> { my $p = 99; t() } }` — `t` reads the
//! `$p` of the `sh` call that declared it, whoever calls `t`. mutsu reads a
//! named sub's free variables by name in the env that is live at the call, so
//! any local of the caller named `$p` answered instead.
//!
//! Each execution of the declaration (hoisted and in-sequence) binds a hidden
//! local of the declaring frame to the free variable's cell, boxing the
//! variable in place when it is not one yet, exactly as ADR-0024's capture
//! does. A compiled `GetLexFree` read uses the cells selected at call entry
//! (`vm_lexsub_call_cells`); a remaining by-name access resolves its alias
//! from env. The alias is visible because the sub runs in an overlay of its
//! caller's env and lexical callers capture it.
//!
//! Frame discipline follows ADR-0024 §3: only the last routine frame counts,
//! and a block frame on top opts out, so a closure keeps its own captures.

use super::*;
use crate::opcode::{LexSubFreeAlias, LexsubOrigin};

/// `Interpreter::lexsub_free_aliases`: sub name -> (free variable env key,
/// alias local name). Several declarations may share a sub name; each adds
/// its own aliases, and the one bound in the live env chain answers.
pub(crate) type LexSubAliasTable = rustc_hash::FxHashMap<Symbol, Vec<(Symbol, Symbol)>>;

/// `Interpreter::lexsub_alias_owners`: alias local name (minted once per
/// declaration) -> the sub the alias was made for.
pub(crate) type LexSubAliasOwners = rustc_hash::FxHashMap<Symbol, LexSubOwner>;

/// `Interpreter::lexsub_latest_cells`: (sub name, free variable env key) ->
/// the cell the most recent activation of the declaring routine bound.
///
/// Rakudo's `capturelex`: each execution of the declaration re-points the
/// sub's static outer at the running activation, so a call from code that
/// holds none of the aliases — the sub escaped through `is export`, an `our`
/// alias or a trait registry — still sees the latest activation's lexicals
/// rather than whatever its caller has under the name. Before any activation
/// ran, an exported sub's entry is its static outer's fresh container
/// (mutsu#10114, seeded by `seed_lexsub_static_cells`).
#[derive(Clone, Default)]
pub(crate) struct LexSubLatestCells {
    /// Per key the entries of its owners, the one bound last at the end.
    entries: rustc_hash::FxHashMap<(Symbol, Symbol), Vec<LexSubLatestCell>>,
}

impl LexSubLatestCells {
    // Cost: O(1).
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// The entry of `owner`'s sub, or else the one bound last for another sub
    /// of the name, whose use the caller decides ([`LexSubOwner`]).
    // Cost: O(o), o = subs of the name with an entry for the variable.
    #[inline]
    pub(crate) fn get(
        &self,
        key: (Symbol, Symbol),
        owner: LexSubOwner,
    ) -> Option<&LexSubLatestCell> {
        let own = self.entries.get(&key)?;
        own.iter()
            .find(|entry| entry.owner == owner)
            .or_else(|| own.last())
    }

    /// Mutable counterpart of [`Self::get`].
    // Cost: as `get`.
    fn get_mut(
        &mut self,
        key: (Symbol, Symbol),
        owner: LexSubOwner,
    ) -> Option<&mut LexSubLatestCell> {
        let own = self.entries.get_mut(&key)?;
        let at = own
            .iter()
            .position(|entry| entry.owner == owner)
            .or_else(|| own.len().checked_sub(1))?;
        own.get_mut(at)
    }

    // Cost: O(o), as `get`.
    fn holds(&self, key: (Symbol, Symbol), owner: LexSubOwner) -> bool {
        self.entries
            .get(&key)
            .is_some_and(|own| own.iter().any(|entry| entry.owner == owner))
    }

    /// Bind `cell` as the latest one of `owner`'s sub.
    // Cost: O(o), as `get`.
    pub(crate) fn bind(&mut self, key: (Symbol, Symbol), owner: LexSubOwner, cell: Value) {
        let own = self.entries.entry(key).or_default();
        own.retain(|entry| entry.owner != owner);
        own.push(LexSubLatestCell { owner, cell });
    }

    /// Drop the entries `drops` picks by sub, variable and owner.
    // Cost: O(c), c = the table's entries.
    fn drop_where(&mut self, drops: impl Fn(Symbol, Symbol, LexSubOwner) -> bool) {
        self.entries.retain(|(sub, var), own| {
            own.retain(|entry| !drops(*sub, *var, entry.owner));
            !own.is_empty()
        });
    }
}

/// Which routine a [`LexSubLatestCells`] entry belongs to: the nested sub's
/// declaring package and the file its body lives in, i.e. what a
/// `RoutineFrame` of that sub records as `package` / `def_file`.
///
/// The table is keyed by the sub's bare name (ADR-0114 §4), with one entry per
/// owner: the `our sub f` of two classes keep a cell each. An entry whose
/// owner matches the running routine answers even where the caller's env
/// holds a same-named variable — the sub's free variable is never the
/// caller's (mutsu#10114). One whose owner does not match (an unrelated
/// routine of the same name) answers only where the env has no binding at all,
/// and never for a routine of another package and file ([`foreign_owner`]).
pub(crate) type LexSubOwner = (Symbol, Option<Symbol>);

/// `Interpreter::escaped_our_sub_names`: the bare name of each `our` sub
/// registered in a scope whose lexicals it keeps -> the subs of that name.
pub(crate) type EscapedOurSubs = rustc_hash::FxHashMap<String, Vec<LexSubOwner>>;

/// Whether a routine of `frame` is another sub that only shares its name with
/// the one of `owner`: an imported `bump` beside a block's
/// `module P { my $n; our sub bump { $n } }`. The file alone does not decide:
/// the program's own is recorded as `None` or by its path. Nor is a sub of one
/// named package ever that of another: `class A { … our sub f … }` beside
/// `class B { … our sub f … }`.
// Cost: O(1).
pub(crate) fn foreign_owner(owner: LexSubOwner, frame: LexSubOwner) -> bool {
    let named = |package: Symbol| {
        !crate::qualified::is_global_package(package)
            && !crate::qualified::is_routine_scoped_package(package)
    };
    owner.0 != frame.0 && (owner.1 != frame.1 || (named(owner.0) && named(frame.0)))
}

/// One [`LexSubLatestCells`] entry.
#[derive(Clone)]
pub(crate) struct LexSubLatestCell {
    pub(crate) owner: LexSubOwner,
    pub(crate) cell: Value,
}

impl Interpreter {
    /// `RegisterDecl` of a sub plan: bind this activation's aliases.
    pub(super) fn bind_lexsub_free_aliases(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        compiled_fns: &CompiledFns,
    ) {
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return;
        };
        let sub = plan.name;
        self.note_exported_sub_self(plan, compiled_fns);
        let owner = lexsub_plan_owner(plan, compiled_fns);
        if plan.lexsub_free_aliases.is_empty() {
            // A same-named sub with no routine-nested free variables (a
            // mainline block's `my sub reset`) now shadows any routine-nested
            // one of that name, whose latest-activation cells must not answer
            // for it: the owner key is only (package, file), so they would
            // (mutsu#10391).
            // Cost: O(1) unless a routine-nested sub of this name exists,
            // then O(c), c = latest-cell entries.
            // A `multi` candidate does not shadow its siblings: they share the
            // name and each keeps the cells it bound.
            if !plan.multi && self.lexicals.lexsub_free_aliases.contains_key(&sub) {
                crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells).drop_where(
                    |name, var, of| {
                        name == sub
                            && var != crate::symbol::wk::self_()
                            && owner.is_none_or(|owner| of == owner)
                    },
                );
            }
            return;
        }
        // A method runs in a package of its own, by which the registration does
        // not find the `our sub` of the class.
        if plan.scope == crate::ast::SubScope::Our
            && code.is_routine
            && let Some((package, _)) = owner
        {
            self.reach_block_variables_of((package, sub));
        }
        // Only the hoisted registration can run before a free variable's
        // declaration (see `lexsub_alias_cell`).
        let hoisted_pass = plan.pass.hoisted;
        for a in &plan.lexsub_free_aliases {
            // The hoisted pass runs before a declaration in the sub's own
            // scope has: whatever the slot holds is not that variable yet (a
            // caller's same-named binding may show through), so boxing it
            // would hand a closure made before the declaration a cell the
            // declaration then replaces. Seed the cell the declaration adopts
            // instead (#9911's mechanism, `vm_hoist_capture_cells.rs`).
            let seeded = match a.var_slot {
                Some(slot)
                    if plan.hoist_seed_slots.contains(&slot)
                        && !code.param_locals.contains(&a.var)
                        && !a.var.as_str().starts_with('&')
                        && (self.hoist_seeds_own_slot(code, slot as usize)
                            // A still-empty slot of another kind boxes
                            // nothing (the in-sequence pass binds it); only a
                            // value showing through before the declaration
                            // needs the seeded cell.
                            || (!a.var.as_str().starts_with(['@', '%'])
                                && self.locals.get(slot as usize).is_some_and(|v| !v.is_nil()))) =>
                {
                    let name = a.var.resolve();
                    self.pending_hoist_cell_at(slot as usize)
                        .or_else(|| self.seed_hoist_capture_cell(slot as usize, &name, ""))
                }
                _ => None,
            };
            let Some(cell) = seeded.or_else(|| self.lexsub_alias_cell(code, a, hoisted_pass))
            else {
                // This activation has no cell for the variable (the hoisted
                // pass before its `my` ran, or a variable that cannot be
                // boxed): a stale entry from an earlier activation or the
                // static seed must not answer for it instead of the env.
                if let Some(owner) = owner
                    && self.lexicals.lexsub_latest_cells.holds((sub, a.var), owner)
                {
                    crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells)
                        .drop_where(|name, var, of| (name, var, of) == (sub, a.var, owner));
                }
                // After the declaration ran and the variable still cannot be
                // boxed (a constrained scalar such as `my Bool $c = True`), the
                // alias the hoisted pass seeded still holds its `Nil` seed and
                // the sub would keep reading that instead of the variable.
                // Drop it so the read falls back to the by-name binding.
                if !hoisted_pass {
                    self.env_mut().remove_sym(a.alias);
                    if let Some(slot) = self.locals.get_mut(a.alias_slot as usize) {
                        *slot = Value::NIL;
                    }
                }
                continue;
            };
            // A rebind by the sub or its declaring frame needs a binding
            // cell shared with the slot, so the alias reads the new binding.
            let cell = if Self::binding_cell_of(&cell).is_none()
                && let Some(slot) = a.var_slot.map(|s| s as usize)
                && code.locals.get(slot).is_some_and(|n| *n == a.var.resolve())
                && (frame_sub_rebinds_var(code, compiled_fns, a.var)
                    || code.rebound_slots.contains(&(slot as u32)))
            {
                let wrapped = crate::vm::vm_register_ops::wrap_in_binding_cell(cell);
                self.locals[slot] = wrapped.clone();
                self.env_mut().insert_sym(a.var, wrapped.clone());
                wrapped
            } else {
                cell
            };
            if !hoisted_pass {
                a.var
                    .with_str(|name| self.decide_captured_local_writable(&cell, name));
            }
            if let Some(slot) = self.locals.get_mut(a.alias_slot as usize) {
                *slot = cell.clone();
            }
            self.env_mut().insert_sym(a.alias, cell.clone());
            if let Some(owner) = owner {
                if plan.scope == crate::ast::SubScope::Our {
                    self.share_our_sub_cell(sub, a, owner, &cell);
                }
                crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells).bind(
                    (sub, a.var),
                    owner,
                    cell,
                );
            }
            self.lexicals.note_lexsub_alias(sub, a, owner);
        }
        self.record_lexsub_activation(plan, compiled_fns);
    }

    /// An `is export` sub declared in a method body reads `self` (and so its
    /// attributes) from the latest activation of that method, as Rakudo's
    /// `capturelex` re-points the sub's static outer at the running frame
    /// (mutsu#14870: `submethod BUILD { multi sub log(...) is export { $!bar } }`).
    /// Filed under the sub's name and the key `self` in `lexsub_latest_cells`.
    // Cost: O(1).
    fn note_exported_sub_self(
        &mut self,
        plan: &crate::opcode::CompiledSubDeclPlan,
        compiled_fns: &CompiledFns,
    ) {
        if !plan.is_export || plan.name_chunk.is_some() {
            return;
        }
        let Some(frame) = self.routine_stack().last() else {
            return;
        };
        if !frame.is_method || frame.is_block {
            return;
        }
        let Some(owner) = lexsub_plan_owner(plan, compiled_fns) else {
            return;
        };
        let Some(self_val) = self.frame_invocant() else {
            return;
        };
        crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells).bind(
            (plan.name, crate::symbol::wk::self_()),
            owner,
            self_val,
        );
    }

    /// The `self` the latest activation of the running exported sub's declaring
    /// method recorded ([`Self::note_exported_sub_self`]).
    // Cost: O(1) expected.
    #[inline]
    pub(crate) fn exported_sub_latest_self(&self) -> Option<Value> {
        if self.lexicals.lexsub_latest_cells.is_empty() {
            return None;
        }
        let frame = self.routine_stack().last()?;
        if frame.is_block || frame.is_method {
            return None;
        }
        let owner = (frame.package, frame.def_file);
        let entry = self
            .lexicals
            .lexsub_latest_cells
            .get((frame.name, crate::symbol::wk::self_()), owner)?;
        (entry.owner == owner).then(|| entry.cell.clone())
    }

    /// The cell `a`'s free variable is bound to in the running (declaring)
    /// frame, boxing a local of that frame in place. `None` leaves the
    /// variable on the ordinary by-name resolution.
    fn lexsub_alias_cell(
        &mut self,
        code: &CompiledCode,
        a: &LexSubFreeAlias,
        hoisted_pass: bool,
    ) -> Option<Value> {
        let name = a.var.resolve();
        if let Some(slot) = a.var_slot.map(|s| s as usize)
            && code.locals.get(slot).is_some_and(|n| *n == name)
        {
            // `our` storage lives in its own store; a cell here would detach the
            // slot from it. So does that of a `state`, but a sub of a package
            // outlives the block and keeps the variable.
            if code.state_locals.iter().any(|(s, _)| *s == slot)
                && (hoisted_pass
                    || crate::qualified::is_global_package(self.current_package_sym())
                    || crate::qualified::is_routine_scoped_package(self.current_package_sym()))
            {
                return None;
            }
            // The value of a `constant` does not change.
            if code.our_locals.iter().any(|(s, _)| *s == slot) {
                if hoisted_pass || self.locals.get(slot).is_none_or(Value::is_nil) {
                    return None;
                }
                return self.constant_slot_cell(slot, &name);
            }
            let cur = self.locals.get(slot)?.clone();
            // A readonly signature parameter (no `is copy`/`rw`/`raw`) keeps
            // its binding for the whole invocation: nothing can assign or
            // rebind it, and rakudo binds it to the argument's VALUE. Alias
            // that value itself instead of boxing the slot: a cell here is a
            // shared container every thread the sub's closures run on must
            // lock to read (ParaSeq's `processor` sub cued per batch read the
            // method's `&by`/`$direction` through one contended cell, #17337).
            // `capture_upvalues` freezes a closure's capture of it on the same
            // terms (an alias that is not a cell is such a snapshot).
            if code.readonly_code_params.contains(&a.var) && !cur.is_nil() {
                return Some(cur.into_deref());
            }
            if cur.is_container_ref() {
                return Some(cur);
            }
            // Hoisted pass before the variable's own declaration ran: the
            // in-sequence pass binds it. On the in-sequence pass the
            // declaration has run, and a `Nil` there is its value (`my $t :=
            // %h<absent>`): without a cell of its own, this activation's
            // alias kept the cell an earlier iteration of an inline loop
            // body left bound (#12478).
            if cur.is_nil() && hoisted_pass {
                return None;
            }
            // A typed variable is boxed too: the cell carries its type
            // constraint, so a write through it is checked as the by-name
            // assignment was (ADR-19693 D1). Leaving it unboxed made the
            // sub's write reach the declaring frame only through the
            // call-exit replay of `free_var_writes` by name.
            let boxed =
                self.cell_of_captured_local(Some(code), slot, &name, cur.into_container_ref());
            self.register_container_cell_constraint_for_name(&boxed, &name);
            self.locals[slot] = boxed.clone();
            self.env_mut().insert(name, boxed.clone());
            return Some(boxed);
        }
        // A routine of the block: its code object closes over this activation.
        if a.var_slot.is_none()
            && let Some(routine) = name.strip_prefix('&').and_then(Symbol::lookup)
        {
            if a.origin == LexsubOrigin::Outer {
                // Of a scope around `code`.
            } else if code.sub_decl_plans_named(routine).next().is_some()
                || code.token_decl_plans.iter().any(|p| p.name == routine)
            {
                if hoisted_pass {
                    return None;
                }
                return self
                    .declared_lexsub_binding(code, routine, a.origin)
                    .map(Value::into_container_ref);
            }
            // The running sub holds it itself, for the subs in it.
            if code.is_routine
                && let Some(held) = self.enclosing_lexsub_binding(code, routine)
            {
                return Some(held.into_container_ref());
            }
        }
        // A loop parameter bound by name in this frame's env: that binding is
        // the original, so box it in place like a slot. The next iteration
        // binds a fresh value, leaving this one's cell with the sub.
        if a.env_param && self.lexsub_alias_sym(&name).is_none() {
            let cur = self.env().get_sym(a.var)?.clone();
            if cur.is_container_ref() {
                return Some(cur);
            }
            if cur.is_nil() {
                return None;
            }
            let boxed = cur.into_container_ref();
            if name.starts_with(crate::term_names::TERM_PREFIX)
                && let ValueView::ContainerRef(cell) = boxed.view()
            {
                super::vm_check_read_only_binding::mark_term_value_cell(&cell);
            }
            self.register_container_cell_constraint_for_name(&boxed, &name);
            self.env_mut().insert_sym(a.var, boxed.clone());
            return Some(boxed);
        }
        // A variable of the package bodies around this routine is in the
        // package's store; the env can show another one of the name.
        if let Some(cell) = self.enclosing_package_cell(code, a.var, &name) {
            return Some(cell);
        }
        // A closure captured the variable of a routine around it, unless the
        // block declares an `our` of the name itself.
        let captured_of_routine = !code.is_routine
            && code.is_routine_scoped_free(a.var)
            && !code.our_over_my.contains(&a.var)
            && !code
                .our_locals
                .iter()
                .any(|(slot, _)| code.locals.get(*slot).is_some_and(|n| *n == name));
        // A module's own file-scope scalar: the env may hold the same-named
        // variable of the program that called the module. One without a cell
        // yet stays on the by-name resolution.
        if a.var.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL != 0
            && self.lexsub_alias_slot(&name).is_none()
            && !captured_of_routine
            && let Some(own) = self.unit_scope_lexical(&name, Some(a.var))
        {
            return Some(own).filter(Value::is_container_ref);
        }
        // Likewise an `our @x`/`our %x` of the package, which the reads find
        // by its package-qualified name.
        if !code.is_routine_scoped_free(a.var)
            && self.lexsub_alias_slot(&name).is_none()
            && self.our_package_container_for(&name, Some(a.var)).is_some()
        {
            return None;
        }
        // A variable of an enclosing frame reaches this one as a captured
        // binding; only a shared cell tracks the original.
        let found = self
            .lexsub_alias_slot(&name)
            .or_else(|| self.env().get_sym(a.var))?;
        if found.is_container_ref() {
            return Some(found.clone());
        }
        // ... or this frame's own alias of it is the snapshot of a readonly
        // signature parameter of the routine that declared this frame's sub,
        // a binding that never changes: a nested sub's alias takes that value
        // too (`sub a($p) { my sub t() { my sub u() { $p }; ... } }`).
        // Without it the nested sub resolved `$p` by name, in whatever env
        // its caller had (#18248 shape D).
        // So does the value a closure captured: a variable that is assigned
        // after the capture is in a cell.
        (self.lexsub_alias_is_readonly_snapshot(a.var, found)
            || captured_of_routine && !found.is_nil())
        .then(|| found.clone())
    }

    /// What the running nested sub `code` holds for the variable `name` of a
    /// routine around it, for a closure the sub makes: the env can show the
    /// class's variable of the name (`class C { my $x; method m($x) { my sub h
    /// { { $x }() } } }`).
    // Cost: O(1) for other code; else O(f) + the alias lookup, f = the code's
    // `routine_scoped_free`.
    pub(super) fn nested_sub_binding(&self, code: &CompiledCode, name: Symbol) -> Option<Value> {
        if !code.declared_in_routine
            || !code.is_routine_scoped_free(name)
            || code.our_over_my.contains(&name)
            || !code.local_slots_of(name).is_empty()
            || !self.lexsub_alias_frame_active()
        {
            return None;
        }
        self.lexsub_alias_slot_sym(name.as_str(), Some(name))
            .cloned()
    }

    /// The cell of the free variable `var` (its text `name`) of the running
    /// routine `code` when a package body around the routine declares it.
    // Cost: O(1) without package variables; else as
    // `package_scope_lexical_in`.
    fn enclosing_package_cell(
        &self,
        code: &CompiledCode,
        var: Symbol,
        name: &str,
    ) -> Option<Value> {
        if !code.is_routine {
            return None;
        }
        self.package_routine_our(code, var)
            .or_else(|| self.package_scope_lexical_in(code, name))
            .filter(Value::is_container_ref)
    }

    /// Whether the running routine-nested sub reads its free variable `var`
    /// through an alias that holds a VALUE, not a cell, and `resolved` is that
    /// value: the alias of a readonly signature parameter of the declaring
    /// routine (see `lexsub_alias_cell`), whose binding never changes. Every
    /// other alias is a cell, so a non-cell alias is exactly such a snapshot.
    // Cost: O(a), a = aliases bound for the running sub (a handful).
    pub(crate) fn lexsub_alias_is_readonly_snapshot(&self, var: Symbol, resolved: &Value) -> bool {
        if !self.lexsub_alias_frame_active() {
            return false;
        }
        // `resolve`, not `with_str`: the alias lookup must not run under the
        // symbol table's read lock.
        let name = var.resolve();
        self.lexsub_alias_slot_sym(&name, Some(var))
            .is_some_and(|alias| !alias.is_container_ref() && alias.same_binding(resolved))
    }

    /// The hidden aliases in `list`, one sub name's, of the variable `is_var`
    /// picks that were made for a sub a routine of `owner` can be: its own
    /// where there are any, so that the `our sub f` of another class of the
    /// file does not answer, else those of a sub that is not
    /// [`foreign_owner`]'s.
    // Cost: O(a), a = the aliases of the name.
    pub(super) fn lexsub_aliases_of<'a>(
        &'a self,
        list: &'a [(Symbol, Symbol)],
        owner: LexSubOwner,
        is_var: impl Fn(Symbol) -> bool + Copy + 'a,
    ) -> impl Iterator<Item = Symbol> + 'a {
        let owners = &self.lexicals.lexsub_alias_owners;
        let own = list.len() > 1
            && list
                .iter()
                .any(|(var, alias)| is_var(*var) && owners.get(alias) == Some(&owner));
        list.iter()
            .filter(move |(var, alias)| {
                is_var(*var)
                    && match owners.get(alias) {
                        Some(made_for) if own => *made_for == owner,
                        Some(made_for) => !foreign_owner(*made_for, owner),
                        None => true,
                    }
            })
            .map(|(_, alias)| *alias)
    }

    /// The one of `aliases` (hidden aliases of one variable of a sub's name)
    /// that `env` has, with its cell. Two routines that both declare a
    /// `sub f { $k }` and call each other are both on the chain: the innermost
    /// declaration is the `f` the running code can name.
    // Cost: O(a * d), a = the aliases, d = env chain depth.
    pub(super) fn innermost_lexsub_alias(
        env: &crate::env::Env,
        mut aliases: impl Iterator<Item = Symbol>,
    ) -> Option<(Symbol, &Value)> {
        let (first, cell) = aliases
            .by_ref()
            .find_map(|alias| Some((alias, env.get_sym(alias)?)))?;
        let Some(second) = aliases.by_ref().find(|alias| env.get_sym(*alias).is_some()) else {
            return Some((first, cell));
        };
        let mut bound = vec![first, second];
        bound.extend(aliases);
        let chosen = env.innermost_bound_of(&bound).unwrap_or(first);
        Some((chosen, env.get_sym(chosen)?))
    }

    /// The env binding of the running routine-nested sub's alias for its free
    /// variable `name`: what [`Self::lexsub_alias_sym`] finds, read in the
    /// same env walk that found it rather than walked a second time. `name_sym`
    /// is `name` already interned (a read site's constant), compared instead
    /// of the alias table's names.
    // Cost: O(a + d), a = aliases of the running sub, d = env chain depth.
    #[inline]
    pub(super) fn lexsub_alias_binding(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<&Value> {
        if self.lexicals.lexsub_free_aliases.is_empty()
            || self.topic_state.active_loop_param_shadows(name)
        {
            return None;
        }
        let frame = self.lexsub_alias_frame()?;
        let list = self.lexicals.lexsub_free_aliases.get(&frame.name)?;
        if self.unit_hides_held(name) {
            return None;
        }
        let env = self.env();
        if let Some(cell) = self.lexsub_own_alias(name).and_then(|a| env.get_sym(a)) {
            return Some(cell);
        }
        let owner = (frame.package, frame.def_file);
        let aliases = self.lexsub_aliases_of(list, owner, |var| match name_sym {
            Some(sym) => var == sym,
            None => var.as_str() == name,
        });
        Self::innermost_lexsub_alias(env, aliases).map(|(_, cell)| cell)
    }

    #[inline]
    fn lexsub_alias_sym(&self, name: &str) -> Option<Symbol> {
        if self.lexicals.lexsub_free_aliases.is_empty() {
            return None;
        }
        // A pointy `for` parameter is an active lexical in the running
        // candidate, even though the VM binds it by name rather than into a
        // compiled local slot. Do not let a sibling multi candidate's
        // free-variable alias bypass that shadowing binding.
        if self.topic_state.active_loop_param_shadows(name) {
            return None;
        }
        let frame = self.lexsub_alias_frame()?;
        let list = self.lexicals.lexsub_free_aliases.get(&frame.name)?;
        if self.unit_hides_held(name) {
            return None;
        }
        if let Some(alias) = self.lexsub_own_alias(name)
            && self.env().get_sym(alias).is_some()
        {
            return Some(alias);
        }
        let owner = (frame.package, frame.def_file);
        let aliases = self.lexsub_aliases_of(list, owner, |var| var.as_str() == name);
        Self::innermost_lexsub_alias(self.env(), aliases).map(|(alias, _)| alias)
    }

    /// True while the running routine is a routine-nested sub with bound
    /// aliases, i.e. while [`Self::lexsub_alias_slot`] may answer.
    #[inline]
    pub(crate) fn lexsub_alias_frame_active(&self) -> bool {
        if self.lexicals.lexsub_free_aliases.is_empty() {
            return false;
        }
        self.lexsub_alias_frame()
            .is_some_and(|f| self.lexicals.lexsub_free_aliases.contains_key(&f.name))
    }

    /// Whether a block that is open in the sub declares `name` itself: the
    /// running code is that block's, or a unit in it
    /// (`CompiledCode::hides_held`), or a block or unit that runs in it and
    /// does not say.
    // Cost: O(h), h = the names that blocks of the sub hide, mostly none; for
    // one of them O(b), b = the open blocks.
    #[inline]
    pub(super) fn unit_hides_held(&self, name: &str) -> bool {
        self.running_code().is_some_and(|code| {
            let named = |sym: &&Symbol| sym.as_str() == name;
            if code.hides_held.iter().any(|sym| named(&sym)) {
                return true;
            }
            match code.hiding_locals.iter().find(named) {
                Some(sym) => self.local_in_scope(code, *sym),
                None => {
                    !self.lexicals.lexsub_hidden_inside.is_empty()
                        && self.hidden_in_open_block(name)
                }
            }
        })
    }

    /// [`Self::unit_hides_held`] for code other than the sub's own: of a name
    /// that a block of the sub declares too, whether such a block is open. A
    /// block of a caller that is open counts as well, and the look-up then goes
    /// through the env.
    // Cost: O(1) for any other name, else O(b), b = the open blocks.
    fn hidden_in_open_block(&self, name: &str) -> bool {
        // The sub's own code: no slot of the name hides one (`hiding_locals`).
        if self.routine_stack().last().is_some_and(|f| !f.is_block) {
            return false;
        }
        let Some((frame, sym)) = self.lexsub_alias_frame().zip(Symbol::lookup(name)) else {
            return false;
        };
        if !self
            .lexicals
            .lexsub_hidden_inside
            .contains(&(frame.name, sym))
        {
            return false;
        }
        let topic = &self.topic_state;
        let mut blocks = self.lexicals.block_declared_vars.all_frames().iter();
        let mut loops = topic.loop_local_vars.all_frames().iter();
        blocks.any(|names| names.contains(&sym))
            || loops.any(|names| names.contains(&sym))
            || topic.value_blocks.iter().any(|b| b.hiding.contains(&sym))
    }

    /// The frame of the running sub, also in a block of it that runs in place
    /// (`try { ... }`). `None` in a closure and in a method, which only shares
    /// its name with such a sub.
    // Cost: O(b), b = the blocks in place that are open in the sub.
    #[inline]
    pub(super) fn lexsub_alias_frame(&self) -> Option<&crate::runtime::RoutineFrame> {
        self.routine_stack()
            .iter()
            .rev()
            .find(|frame| !frame.runs_in_place())
            .filter(|frame| !frame.is_block && !frame.is_method)
    }

    /// The running routine-nested sub's own binding of its free variable
    /// `name` (the shared cell), or `None`.
    #[inline]
    pub(crate) fn lexsub_alias_slot(&self, name: &str) -> Option<&Value> {
        self.lexsub_alias_slot_sym(name, None)
    }

    /// [`Self::lexsub_alias_slot`] for a caller that holds `name` interned (a
    /// read path's constant-pool symbol): the latest-cell probe then does not
    /// intern the name again on every read.
    // Cost: as `lexsub_alias_slot`.
    #[inline]
    pub(crate) fn lexsub_alias_slot_sym(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<&Value> {
        if self.topic_state.active_loop_param_shadows(name) {
            return None;
        }
        match self.lexsub_alias_binding(name, name_sym) {
            Some(cell) => Some(cell),
            None => self.lexsub_latest_cell(name, name_sym),
        }
    }

    /// The cell the latest activation of the running routine-nested sub's
    /// declaring routine bound for `name`, for a call made from code that
    /// captured none of its aliases (see [`LexSubLatestCells`]).
    ///
    /// The running routine is identified by its frame's name, package and
    /// defining file (see [`LexSubOwner`]); only an entry of that same routine
    /// overrides a binding the ordinary by-name resolution finds in the env —
    /// the caller's own same-named variable (mutsu#10114). The table is keyed
    /// by the bare sub name, so an unrelated same-named routine falls back to
    /// answering only where the env has no binding of `name` at all.
    // Cost: O(1) expected; two hash probes.
    #[inline]
    fn lexsub_latest_cell(&self, name: &str, name_sym: Option<Symbol>) -> Option<&Value> {
        if self.lexicals.lexsub_latest_cells.is_empty() {
            return None;
        }
        let frame = self.lexsub_alias_frame()?;
        let running = (frame.package, frame.def_file);
        let var = name_sym.unwrap_or_else(|| Symbol::intern(name));
        let entry = self
            .lexicals
            .lexsub_latest_cells
            .get((frame.name, var), running)?;
        if self.unit_hides_held(name) {
            return None;
        }
        // A program-scope routine of the same name, package and file (a
        // `sub sv { $s }` beside a routine's nested `sub sv { $s }`) runs a
        // body of its own with its own captured cells: the nested sub's
        // latest activation is not its outer (#13900). A bucket holds no
        // routine: those of the block are here.
        if !name.starts_with('&') && self.active_unit_lexical_bucket().is_some() {
            return None;
        }
        (entry.owner == running
            || (!foreign_owner(entry.owner, running) && self.env().get(name).is_none()))
        .then_some(&entry.cell)
    }

    /// Mutable counterpart of [`Self::lexsub_alias_slot`].
    pub(crate) fn lexsub_alias_slot_mut(&mut self, name: &str) -> Option<&mut Value> {
        if self.topic_state.active_loop_param_shadows(name) {
            return None;
        }
        match self.lexsub_alias_sym(name) {
            Some(alias) => self.env_mut().get_mut_sym(alias),
            None => {
                self.lexsub_latest_cell(name, None)?;
                let frame = self.lexsub_alias_frame()?;
                let (sub, running) = (frame.name, (frame.package, frame.def_file));
                crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells)
                    .get_mut((sub, Symbol::intern(name)), running)
                    .map(|entry| &mut entry.cell)
            }
        }
    }

    /// Whether two declarations of a sub `callee` have a live alias for `name`:
    /// a TRIR chunk, which knows its routine by name only, cannot tell which
    /// one is its own.
    // Cost: O(a * d), a = aliases of the name, d = env chain depth.
    pub(crate) fn lexsub_alias_ambiguous(
        &self,
        callee: Symbol,
        owner: LexSubOwner,
        name: &str,
    ) -> bool {
        self.lexicals
            .lexsub_free_aliases
            .get(&callee)
            .is_some_and(|list| {
                list.len() > 1
                    && self
                        .lexsub_aliases_of(list, owner, |var| var.as_str() == name)
                        .filter(|alias| self.env().get_sym(*alias).is_some())
                        .nth(1)
                        .is_some()
            })
    }

    /// The binding a TRIR chunk of the routine-nested sub `callee` reads for
    /// its free variable `name`. Per activation, so never memoized. `owner`
    /// is the chunk's [`LexSubOwner`].
    pub(crate) fn lexsub_alias_binding_for(
        &self,
        callee: Symbol,
        owner: LexSubOwner,
        name: &str,
    ) -> Option<Value> {
        if self.lexicals.lexsub_free_aliases.is_empty() {
            return None;
        }
        let list = self.lexicals.lexsub_free_aliases.get(&callee)?;
        let aliases = self.lexsub_aliases_of(list, owner, |var| var.as_str() == name);
        Self::innermost_lexsub_alias(self.env(), aliases)
            .map(|(_, cell)| cell.clone())
            .or_else(|| {
                let entry = self
                    .lexicals
                    .lexsub_latest_cells
                    .get((callee, Symbol::intern(name)), owner)?;
                (entry.owner == owner
                    || (!foreign_owner(entry.owner, owner) && self.env().get(name).is_none()))
                .then(|| entry.cell.clone())
            })
    }

    /// mutsu#10114: give each free variable of the exported routine-nested
    /// sub `plan` declares its static outer's container, for a call made
    /// before any activation of the declaring routine ran.
    ///
    /// Rakudo compiles the `is export` routine against the declaring
    /// routine's *static* frame, whose lexicals were never initialized: an
    /// out-of-extent call reads an empty `@`/`%` or an `Any` scalar, and never
    /// the importer's same-named variable. An activation's binding replaces
    /// the entry (`bind_lexsub_free_aliases`), as `capturelex` would.
    ///
    /// `statics` is the declaring routine's static frame: every sub nested in
    /// the same routine shares one container per variable, as they share the
    /// one frame in Rakudo.
    ///
    /// Cost: O(v), v = the plan's aliased free variables.
    pub(super) fn seed_lexsub_static_cells(
        &mut self,
        plan: &crate::opcode::CompiledSubDeclPlan,
        compiled_fns: &CompiledFns,
        statics: &mut rustc_hash::FxHashMap<Symbol, Value>,
    ) {
        if plan.lexsub_free_aliases.is_empty() {
            return;
        }
        let Some(owner) = lexsub_plan_owner(plan, compiled_fns) else {
            return;
        };
        for a in &plan.lexsub_free_aliases {
            // The table is what marks a frame of the sub as one whose free
            // variables resolve here, on the write paths too.
            self.lexicals.note_lexsub_alias(plan.name, a, Some(owner));
            let key = (plan.name, a.var);
            if self.lexicals.lexsub_latest_cells.holds(key, owner) {
                continue;
            }
            let cell = statics
                .entry(a.var)
                .or_insert_with(|| {
                    match a.var.as_str().as_bytes().first() {
                        Some(b'@') => Value::real_array(Vec::new()),
                        Some(b'%') => Value::hash(crate::value::HashData::default()),
                        _ => Value::package(crate::symbol::wk::any()),
                    }
                    .into_container_ref()
                })
                .clone();
            crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells)
                .bind(key, owner, cell);
        }
    }

    /// ADR-0024 §4 for routine-nested subs: a closure created while such a
    /// sub runs captures the sub's own cells, not the caller's shadows.
    pub(super) fn inject_lexsub_alias_captures(&self, cc: &CompiledCode, env: &mut Env) {
        if !self.lexsub_alias_frame_active() {
            return;
        }
        for (i, sym) in cc.free_var_syms.iter().enumerate() {
            if self.env().frame_capture_holds(*sym) {
                continue;
            }
            // A variable that a block of the sub declares is nearer.
            if matches!(cc.free_var_parent_slots.get(i), Some(Some(_))) {
                continue;
            }
            if let Some(cell) = sym.with_str(|s| self.lexsub_alias_slot(s).cloned()) {
                env.insert_sym(*sym, cell);
            }
        }
        for sym in self.evalled_outer_names(cc) {
            if !self.env().frame_capture_holds(sym)
                && let Some(cell) = self.lexsub_alias_slot_sym(sym.as_str(), Some(sym))
            {
                env.insert_sym(sym, cell.clone());
            }
        }
    }

    /// The names that an `EVAL` in the block `cc` can read although `cc` does
    /// not, without those of variables of the running code.
    // Cost: O(1) for a block without an `EVAL`; else as `eval_reachable_syms`,
    // times O(f), f = `cc`'s free names.
    pub(super) fn evalled_outer_names(&self, cc: &CompiledCode) -> Vec<Symbol> {
        if !cc.static_name_lookup {
            return Vec::new();
        }
        let declared = |sym: &Symbol| {
            self.running_code()
                .is_some_and(|code| self.local_in_scope(code, *sym))
        };
        cc.eval_reachable_syms()
            .filter(|sym| !cc.free_var_syms.contains(sym) && !declared(sym))
            .collect()
    }
}

/// The [`LexSubOwner`] of the routine `plan` declares.
fn lexsub_plan_owner(
    plan: &crate::opcode::CompiledSubDeclPlan,
    compiled_fns: &CompiledFns,
) -> Option<LexSubOwner> {
    let cf = compiled_fns.get(plan.compiled_routine_keys.first()?)?;
    Some((cf.package_sym(), cf.source_file_sym()))
}

/// Whether a body of the sub `plan` declares rebinds its free variable
/// `var` (`$var := ...`).
// Cost: O(r), r = rebound free variables of the sub's bodies.
fn lexsub_rebinds_var(
    plan: &crate::opcode::CompiledSubDeclPlan,
    compiled_fns: &CompiledFns,
    var: Symbol,
) -> bool {
    plan.compiled_routine_keys.iter().any(|key| {
        compiled_fns
            .get(key)
            .is_some_and(|cf| cf.code.free_var_rebinds.contains(&var))
    })
}

/// Whether ANY sub declared in `code`'s frame rebinds `var`. A sibling that
/// only reads the variable captures its cell before the rebinding sub is
/// registered, so the cell must be a binding cell from the first capture.
// Cost: O(p * r), p = sub plans of the frame, r = rebound free variables.
pub(super) fn frame_sub_rebinds_var(
    code: &CompiledCode,
    compiled_fns: &CompiledFns,
    var: Symbol,
) -> bool {
    code.sub_decl_plans
        .iter()
        .any(|p| lexsub_rebinds_var(p, compiled_fns, var))
}

impl Interpreter {
    /// Whether the hoisted pass seeds the cell of `code`'s slot `slot`
    /// although it is still empty: the routine's own plain `my` variable
    /// (`CompiledCode::is_fresh_local`), which a call no longer fills by name.
    /// A nested sub called before the declaration ran then shares the
    /// container the declaration adopts, as in rakudo, instead of resolving
    /// its free variable through a same-bodied sub's captured cell (#13890,
    /// #13900). The adopting declaration gives the cell what its own
    /// container would carry (`adopt_hoist_pending_cell`).
    // Cost: O(1).
    fn hoist_seeds_own_slot(&self, code: &CompiledCode, slot: usize) -> bool {
        code.is_fresh_local(slot) && self.locals.get(slot).is_some_and(Value::is_nil)
    }
}

impl crate::runtime::topic_state::TopicState {
    /// The alias local `name` resolves through while the running routine is a
    /// routine-nested sub that declared one for it.
    #[inline]
    fn active_loop_param_shadows(&self, name: &str) -> bool {
        self.name_bound_by_loop_param(name)
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Record in `lexsub_free_aliases` that `sub` reads `a.var` through
    /// `a.alias`, once.
    pub(crate) fn note_lexsub_alias(
        &mut self,
        sub: Symbol,
        a: &LexSubFreeAlias,
        owner: Option<LexSubOwner>,
    ) {
        let known = self
            .lexsub_free_aliases
            .get(&sub)
            .is_some_and(|list| list.contains(&(a.var, a.alias)));
        if !known {
            crate::runtime::cow_table_mut(&mut self.lexsub_free_aliases)
                .entry(sub)
                .or_default()
                .push((a.var, a.alias));
            if let Some(owner) = owner {
                crate::runtime::cow_table_mut(&mut self.lexsub_alias_owners).insert(a.alias, owner);
            }
            if a.hidden_inside && !self.lexsub_hidden_inside.contains(&(sub, a.var)) {
                crate::runtime::cow_table_mut(&mut self.lexsub_hidden_inside).insert((sub, a.var));
            }
        }
    }
}
