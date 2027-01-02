//! The one closure-construction pipeline shared by the four closure opcodes
//! (`MakeAnonSub`, `MakeAnonSubParams`, `MakeLambda`, `MakeBlockClosure`).
//!
//! Each opcode used to carry its own copy of the capture pipeline and of the
//! `SubData` construction, and the copies drifted (#9454): only the AnonSub
//! pair froze read-only `:=` loop captures, only `MakeLambda` boxed Supply
//! container captures, and `MakeBlockClosure` never stripped an inherited
//! `__mutsu_return_type`. Only the first difference is intentional, and it is
//! now an explicit [`ClosureSpec`] field rather than an accident of which copy
//! ran:
//!
//! - **Read-only capture freeze** ([`ClosureSpec::freeze_readonly_captures`]).
//!   `freeze_readonly_owned_captures` snapshots a read-only `:=` loop alias so
//!   each iteration's closure keeps its own binding. It is a snapshot, correct
//!   only when `captured_mutated_locals` saw every write -- and that analysis
//!   misses writes made through a method call. A pointy callback such as
//!   `-> $v { @got.push($v) }` is exactly that shape: frozen, it pushed into a
//!   copy (t/concurrency/supply/supply-done-detection-is-per-supplier.t). So
//!   the freeze stays on the `{ ... }` / `sub { ... }` literals that have
//!   always run it and off pointy blocks.
//!
//! The other two were not intentional, so every kind now runs them:
//!
//! - **Supply container boxing.** Keyed on the body's `is_supply_block_body`
//!   flag, not on the opcode, so it is a no-op for every body that is not a
//!   supply block, whatever opcode built it.
//! - **Return type.** A return type belongs to the routine that declares it and
//!   is never inherited lexically, so every kind strips the enclosing
//!   routine's `__mutsu_return_type` and only a declared `--> T` sets it again.
//!
//! What genuinely differs per kind is data, carried by [`ClosureSpec`]; the
//! opcode handlers only decode their pool statement into one.

use super::*;
use crate::value::ValueMap;

/// The per-kind inputs of [`Interpreter::build_closure`].
pub(super) struct ClosureSpec<'a> {
    pub(super) routine_cell: Option<crate::value::RoutineCell>,
    /// `anon` for an anonymous literal, the declared name for `anon sub NAME`.
    pub(super) name: Symbol,
    pub(super) signature: crate::opcode::ClosureSignature,
    /// Whether an empty signature means "takes no arguments" (`-> {}`,
    /// `sub () {}`) rather than "no signature at all" (a bare block).
    pub(super) empty_sig: bool,
    pub(super) is_rw: bool,
    pub(super) is_raw: bool,
    /// `Block` rather than `Sub` (a bare block, a placeholder block or a
    /// pointy block).
    pub(super) is_bare_block: bool,
    /// The closure's own declared `--> T`, if any.
    pub(super) return_type: Option<&'a str>,
    /// Overrides the callable's type (`WhateverCode`, `Method`, `Submethod`).
    pub(super) callable_type: Option<&'static str>,
    /// A bare block is not a routine boundary: when it performs a regex match,
    /// its `$/` is the enclosing scope's, so the block captures that cell.
    pub(super) capture_match_var: bool,
    /// Snapshot read-only `:=` loop aliases (see the module doc for why this is
    /// not every kind).
    pub(super) freeze_readonly_captures: bool,
}

/// What [`Interpreter::capture_closure_parts`] takes from the creating scope:
/// owned, authoritative and own-cell captures, upvalues and the env.
type CapturedParts = (
    Vec<Symbol>,
    Vec<Symbol>,
    Vec<Symbol>,
    Vec<Option<Value>>,
    crate::env::Env,
);

impl Interpreter {
    /// Build the closure value for pool slot `idx` of `code`, compiled as
    /// `cc_idx`. Does not push it.
    pub(super) fn build_closure(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc_idx: Option<u32>,
        spec: ClosureSpec<'_>,
    ) -> Value {
        // See `closures_created` doc comment: a routine-registry restore gate
        // consults this to detect a closure literal escaping via a side
        // channel (not just the return value). A `multi` term instead creates
        // its registered candidate value; its dispatcher captures candidates
        // by value, so that value alone does not keep the family in scope.
        let is_multi_candidate_value =
            code.stmt_pool
                .get(idx as usize)
                .is_some_and(|stmt| match stmt {
                    crate::ast::Stmt::SubDecl { custom_traits, .. } => custom_traits
                        .iter()
                        .any(|(t, _)| t == crate::ast::MULTI_CANDIDATE_VALUE_MARKER),
                    _ => false,
                });
        if !is_multi_candidate_value {
            self.closures_created += 1;
        }
        let compiled_code = crate::vm::vm_register_ops::resolve_closure_code(code, cc_idx);
        self.lexicals
            .note_frame_lexical_closure_body(code, idx, &compiled_code);
        // A body that reads nothing through its captured env (#22833) gets
        // an empty one: the snapshot below would be unobservable.
        // Its parameters name nothing either: a type, a `where`, a default
        // or a sub-signature resolves in the creator's scope.
        let params_name_nothing = spec.signature.param_defs.iter().all(|pd| {
            pd.type_constraint.is_none()
                && pd.where_constraint.is_none()
                && pd.default.is_none()
                && pd.sub_signature.is_none()
                && pd.outer_sub_signature.is_none()
                && pd.code_signature.is_none()
        });
        let capture_free = params_name_nothing
            && compiled_code
                .as_ref()
                .is_some_and(|cc| cc.capture_free_closure());
        let (owned_captures, authoritative_captures, own_cell_captures, mut upvalues, mut env) =
            if capture_free {
                (
                    Vec::new(),
                    Vec::new(),
                    Vec::new(),
                    Vec::new(),
                    crate::env::Env::new(),
                )
            } else {
                self.capture_closure_parts(
                    code,
                    &compiled_code,
                    spec.capture_match_var,
                    params_name_nothing,
                )
            };
        if spec.freeze_readonly_captures {
            self.freeze_readonly_owned_captures(
                code,
                &compiled_code,
                &owned_captures,
                &mut env,
                &mut upvalues,
            );
        }
        if let Some(rt) = spec.return_type {
            env.insert_sym(
                crate::symbol::well_known::return_type(),
                Value::str_from(rt),
            );
        }
        if let Some(callable_type) = spec.callable_type {
            env.insert_sym(
                crate::symbol::well_known::callable_type(),
                callable_type_value(callable_type),
            );
        }
        // A WhateverCode's source text (`*.flat`) stays on its compiled body,
        // which the closure carries: `SubData::whatever_code_repr` reads it
        // there, so creating one copies no string into its env.
        let source_line = compiled_code
            .as_ref()
            .and_then(|cc| cc.source_line)
            .map(|l| l as u32)
            .or_else(|| self.current_source_line());
        let compiled_fns = compiled_code
            .as_ref()
            .and_then(|cc| cc.compiled_fns.clone());
        let id = crate::value::next_instance_id();
        // Which captured variables this closure writes are readonly HERE, so a
        // later call can restore exactly that (#10389).
        let captured_readonly = compiled_code
            .as_ref()
            .and_then(|cc| self.lexicals.capture_readonly_state(cc));
        // A body with `state` variables gets a guard that reaps this clone's
        // state entries once the clone is dead (#9504).
        let state_scope_guard = compiled_code
            .as_ref()
            .filter(|cc| !cc.state_locals.is_empty())
            .map(|_| crate::value::state_scope_reaper::StateScopeGuard::new(id));
        // The record of the method this closure is created in: its `self`,
        // `?CLASS` and `?ROLE` are the creator's whichever method runs it
        // later (ADR-14843).
        let fixtures = self.capture_fixtures();
        let slot_param_defs = std::sync::Arc::as_ptr(&spec.signature.param_defs);
        let mut param_defs = (!params_name_nothing)
            .then(|| self.canonical_closure_param_types(&spec.signature.param_defs))
            .flatten()
            .map(std::sync::Arc::new)
            .unwrap_or(spec.signature.param_defs);
        let typed_params = if params_name_nothing {
            0
        } else {
            param_defs.len()
        };
        for index in 0..typed_params {
            if let Some(value) = param_defs[index]
                .type_constraint
                .as_deref()
                .and_then(|name| self.param_value_constraint(name))
                && let ValueView::Instance { class_name, id, .. } = value.view()
            {
                let key = Self::captured_value_constraint_key(class_name, id);
                env.insert_sym(Symbol::intern(&key), value);
                std::sync::Arc::make_mut(&mut param_defs)[index].type_constraint = Some(key);
            }
        }
        // The slot's shared parameter-name memo applies while the closure
        // keeps the slot's own signature (a canonicalized or value-constrained
        // `param_defs` is a fresh `Arc` and builds its own, #11482).
        let shared_param_syms = std::ptr::eq(std::sync::Arc::as_ptr(&param_defs), slot_param_defs)
            .then_some(spec.signature.param_syms);
        let param_name_syms_cache = shared_param_syms
            .as_ref()
            .and_then(|shared| shared.get())
            .map_or_else(std::sync::OnceLock::new, |syms| {
                std::sync::OnceLock::from(syms.clone())
            });
        let sub = crate::gc::Gc::new(crate::value::SubData {
            fixtures,
            package: self.lexical_closure_package_sym(),
            name: spec.name,
            empty_sig: spec.empty_sig,
            params: spec.signature.params,
            param_defs,
            body: code.closure_body_arc(idx as usize),
            is_rw: spec.is_rw,
            is_raw: spec.is_raw,
            env,
            assumed_positional: Vec::new(),
            assumed_named: ValueMap::default(),
            id,
            is_direct_code: false,
            is_rebuilt: false,
            loop_label: None,
            is_bare_block: spec.is_bare_block,
            owned_captures,
            authoritative_captures,
            own_cell_captures,
            upvalues,
            compiled_code,
            compiled_fns,
            compiled_routine: None,
            is_decl_expr_thunk: false,
            source_line,
            // Not `current_source_file()`: that reads the dynamically-scoped
            // `?FILE` env var, which only tracks the unit currently being
            // *loaded* (see `run_modules.rs`) -- correct for a closure built
            // while its module loads, but wrong for one built later, each time
            // an already-loaded module's routine runs and constructs this
            // literal afresh (`?FILE` has reverted to the caller's own file by
            // then; a `-> $v {...}` handed to `.tap` from inside a module could
            // not reach its own compunit's private routines).
            // `executing_source_file_sym()` reads the file baked onto the innermost
            // enclosing routine frame's own `def_file` instead, which stays
            // correct regardless of who is calling.
            source_file: crate::unit_source_file::tree_closure_unit()
                .or_else(|| self.executing_source_file_sym()),
            captured_fatal_mode: self.module.lexical_fatal_mode,
            param_name_syms_cache,
            _state_scope_guard: state_scope_guard,
            captured_readonly,
            routine_cell: spec.routine_cell.unwrap_or_default(),
            routine_ctx: self.types.routine_context_handle(),
        });
        if let Some(shared) = shared_param_syms
            && shared.get().is_none()
        {
            let _ = shared.set(sub.param_name_syms().clone());
        }
        Value::sub_value(sub)
    }

    /// Put the creating frame's `$_` in a cell the closure shares. A frame that
    /// keeps `$_` in a slot (a `-> $_ {}` or `sub f($_)` parameter) gets the
    /// same cell there, so its own reads and writes go through it too.
    // Cost: O(l), l = locals of the creating chunk.
    fn share_topic_with_closure(&mut self, code: &CompiledCode) {
        let topic = crate::symbol::wk::topic();
        let slot = (!code.has_dup_named_locals)
            .then(|| code.locals_sym.iter().position(|sym| *sym == topic))
            .flatten()
            .filter(|slot| *slot < self.locals.len() && !code.slot_frame_body);
        let Some(slot) = slot else {
            self.topic_container_cell();
            return;
        };
        if self.locals[slot].is_proxy_value() {
            return;
        }
        let in_env = self.env().get_sym(topic).filter(|v| v.is_container_ref());
        let cell = match in_env {
            _ if self.locals[slot].is_container_ref() => self.locals[slot].clone(),
            Some(cell) => cell.clone(),
            None => self.locals[slot].clone().into_container_ref(),
        };
        self.locals[slot] = cell.clone();
        self.env_mut().insert_sym(topic, cell);
    }

    /// The creator-dependent parts of a closure: its owned and authoritative
    /// captures, its upvalues and its captured env. `params_name_nothing`: no
    /// parameter of the closure resolves a name in the creator's scope.
    // Cost: O(c + t), c = captured names, t = the creating frame's narrow tiers;
    // O(c) for a body that reads its captures only through its upvalues.
    fn capture_closure_parts(
        &mut self,
        code: &CompiledCode,
        compiled_code: &Option<std::sync::Arc<CompiledCode>>,
        capture_match_var: bool,
        params_name_nothing: bool,
    ) -> CapturedParts {
        // A block closes over its creator's topic binding. Share its container
        // so later assignments are visible in either direction. Blocks with
        // their own `$_` parameter (including WhateverCode) own that binding.
        if compiled_code.as_ref().is_some_and(|cc| {
            !cc.is_routine && cc.reads_topic && !cc.locals_sym.contains(&crate::symbol::wk::topic())
        }) {
            self.share_topic_with_closure(code);
        }
        if capture_match_var {
            self.capture_block_match_var(code, compiled_code);
        }
        self.box_captured_lexicals(code, compiled_code);
        if compiled_code
            .as_ref()
            .is_some_and(|cc| cc.is_supply_block_body)
        {
            self.box_supply_container_captures(code, compiled_code);
        }
        let owned_captures = self.compute_owned_captures(compiled_code);
        let (mut authoritative_captures, mut own_cell_captures) =
            self.compute_authoritative_captures(code, compiled_code);
        let mut upvalues = self.capture_upvalues(code, compiled_code);
        let lexsub_bindings = match &compiled_code {
            Some(cc) if !cc.lexsub_refs.is_empty() => {
                self.bind_lexsub_upvalues(code, cc, &mut upvalues)
            }
            _ => Vec::new(),
        };
        // Upvalue snapshot (single-store Slice E); see `capture_closure_env`.
        let mut env = params_name_nothing
            .then(|| self.capture_upvalue_only_env(code, compiled_code, &upvalues))
            .flatten()
            .unwrap_or_else(|| {
                let mut env = self.capture_closure_env(code, compiled_code);
                // A return type is never inherited lexically: the captured env may
                // carry the *enclosing* routine's `__mutsu_return_type`, which would
                // then be enforced on this closure's own return (`sub f(--> blob32) {
                // ({ $^a + $^b })[0](…) }` reported the inner block's Int as a bad
                // `blob32` return). Symbol-keyed: this runs on EVERY closure creation,
                // and the `String`-keyed forms would allocate and re-hash the literal
                // each time. See `symbol::well_known`.
                env.remove_sym(crate::symbol::well_known::return_type());
                env
            });
        // The variables of a block in a package body that the running `our sub`
        // reads: whatever runs the closure, also from a chunk compiled apart
        // from it (`.map`), finds the block's, not the body's.
        if let Some(cc) = &compiled_code {
            for &name in &cc.body_block_free {
                if let Some(cell) = self.body_block_cell(code, name) {
                    env.insert_sym(name, cell);
                    if !own_cell_captures.contains(&name) {
                        own_cell_captures.push(name);
                    }
                } else if let Some(held) = self.body_block_value(code, name) {
                    env.insert_sym(name, held);
                    if !authoritative_captures.contains(&name) {
                        authoritative_captures.push(name);
                    }
                }
            }
        }
        // The variables of the routine around the running nested sub.
        if let Some(cc) = &compiled_code
            && code.declared_in_routine
        {
            for &name in &cc.free_var_syms {
                let Some(held) = self.nested_sub_binding(code, name) else {
                    continue;
                };
                let vouched = if held.is_container_ref() {
                    &mut own_cell_captures
                } else {
                    &mut authoritative_captures
                };
                if !vouched.contains(&name) {
                    vouched.push(name);
                }
                env.insert_sym(name, held);
            }
        }
        // The code of an `EVAL` in a routine of a package means the package's
        // variables, as the routine does: by name it would find those of the
        // block that called the routine.
        if let Some(cc) = &compiled_code
            && self.in_eval_unit_code()
        {
            for &name in &cc.free_var_syms {
                if own_cell_captures.contains(&name)
                    || self.local_in_scope(code, name)
                    || self.unit_hides_held(name.as_str())
                {
                    continue;
                }
                let Some(held) = self.package_scope_lexical_in(code, name.as_str()) else {
                    continue;
                };
                let vouched = if held.is_container_ref() {
                    &mut own_cell_captures
                } else {
                    &mut authoritative_captures
                };
                if !vouched.contains(&name) {
                    vouched.push(name);
                }
                env.insert_sym(name, held);
            }
        }
        // An `EVAL` in the closure can name any variable that the running sub
        // holds: by name it would find one of the block that called the sub.
        if let Some(cc) = &compiled_code
            && cc.static_name_lookup
        {
            for name in cc.eval_reachable_syms() {
                if own_cell_captures.contains(&name) {
                    continue;
                }
                // The routine's own variable, in the cell that the capture of
                // its scope gave it.
                if self.local_in_scope(code, name) {
                    let shared = env.get_sym(name).is_some_and(|held| {
                        held.is_container_ref()
                            && code.local_slots_of(name).iter().any(|&slot| {
                                let local = self.locals.get(slot as usize);
                                local.is_some_and(|local| local.same_binding(held))
                            })
                    });
                    if shared && code.is_routine {
                        own_cell_captures.push(name);
                    }
                    continue;
                }
                let held = self
                    .unit_lexical_slot(name.as_str(), Some(name))
                    .filter(Value::is_container_ref);
                if let Some(cell) = held {
                    env.insert_sym(name, cell);
                    own_cell_captures.push(name);
                }
            }
        }
        // A variable of an inner block of this routine, whose name also means
        // one around the routine: a closure inside the new one finds it by
        // name.
        if let Some(cc) = &compiled_code
            && !code.needs_cell_unvouched_locals.is_empty()
        {
            for (i, &name) in cc.free_var_syms.iter().enumerate() {
                let Some(Some(slot)) = cc.free_var_parent_slots.get(i) else {
                    continue;
                };
                let Some(own) = self.inner_block_variable_cell(code, name, *slot) else {
                    continue;
                };
                env.insert_sym(name, own);
                if !own_cell_captures.contains(&name) {
                    own_cell_captures.push(name);
                }
            }
        }
        // The same in a module body, whose blocks record them per `our sub`.
        if let Some(cc) = &compiled_code
            && code.is_routine
            && !self.lexicals.escaping_our_lexical_names.is_empty()
        {
            // An `EVAL` in the closure can name any of them.
            for name in cc
                .free_var_syms
                .iter()
                .copied()
                .chain(cc.eval_reachable_syms())
            {
                if !code.local_slots_of(name).is_empty()
                    || code.is_routine_scoped_free(name)
                    || cc.body_block_free.contains(&name)
                    || code.our_over_my.contains(&name)
                {
                    continue;
                }
                let Some(held) = self
                    .escaping_our_read(name.as_str())
                    .filter(|held| !held.is_nil())
                else {
                    continue;
                };
                let vouched = if held.is_container_ref() {
                    &mut own_cell_captures
                } else {
                    &mut authoritative_captures
                };
                if !vouched.contains(&name) {
                    vouched.push(name);
                }
                env.insert_sym(name, held);
            }
        }
        for (sym, val) in lexsub_bindings {
            // The routine hides a `my &name` further out, which the frame
            // that calls the closure can show under the same name.
            if self.env().get_sym(sym).is_some_and(|outer| {
                let name = sym.as_str().trim_start_matches('&');
                Self::env_callable_is_lexical_override(outer, name)
            }) && !authoritative_captures.contains(&sym)
            {
                authoritative_captures.push(sym);
            }
            env.insert_sym(sym, val);
        }
        // `&?ROUTINE` is a lexical: the closure means the routine it is
        // written in, whenever and from wherever it runs.
        if compiled_code
            .as_ref()
            .is_some_and(|cc| cc.reads_routine_magical)
        {
            let routine = self.enclosing_routine_value();
            if !routine.is_nil() {
                env.insert(Self::CAPTURED_ROUTINE_KEY.to_string(), routine);
            }
        }
        // So is the routine its `samewith` calls again: `@a.map({ samewith $_
        // })` may run the block after that routine returned (#23373).
        if compiled_code
            .as_ref()
            .is_some_and(|cc| cc.uses_samewith && !cc.is_routine)
        {
            self.dispatch.capture_samewith_context_into(&mut env);
        }
        (
            owned_captures,
            authoritative_captures,
            own_cell_captures,
            upvalues,
            env,
        )
    }

    /// The captured env of a body that can observe nothing of it but its
    /// upvalues' bindings and the topic
    /// ([`CompiledCode::upvalue_only_closure`], #23858): those bindings alone,
    /// each variable as `upvalues` froze it, else from the creating frame's own
    /// slot. `None` when the body is not of that kind, or a captured variable
    /// is not frozen and has no slot in this frame: the
    /// ordinary capture then decides which enclosing scope binds it.
    // Cost: O(c), c = captured names.
    fn capture_upvalue_only_env(
        &self,
        code: &CompiledCode,
        compiled_code: &Option<std::sync::Arc<CompiledCode>>,
        upvalues: &[Option<Value>],
    ) -> Option<crate::env::Env> {
        let cc = compiled_code
            .as_ref()
            .filter(|cc| cc.upvalue_only_closure())?;
        let topic = crate::symbol::wk::topic();
        let mut bindings = crate::env::SymMap::with_capacity_and_hasher(
            cc.free_var_syms.len(),
            Default::default(),
        );
        if cc.reads_outer_topic() {
            // `share_topic_with_closure` has just put it in a cell.
            let cell = self.env().get_sym(topic).filter(|v| v.is_container_ref())?;
            bindings.insert(topic, cell.clone());
        }
        for (i, sym) in cc.free_var_syms.iter().enumerate() {
            if *sym == topic {
                continue;
            }
            // What the upvalue array froze is what the body reads.
            let frozen = cc
                .upvalue_syms
                .iter()
                .position(|s| s == sym)
                .and_then(|j| upvalues.get(j)?.as_ref());
            let value = match frozen {
                Some(value) => value,
                None => self.locals.get(self.resolve_capture_slot(
                    code,
                    &cc.free_var_parent_slots,
                    &cc.captures_own_declaration,
                    i,
                    *sym,
                )?)?,
            };
            bindings.insert(*sym, value.clone());
        }
        let mut env = crate::env::Env::capture_of(bindings);
        self.inject_mainline_lexical_captures(cc, &mut env);
        if self.env().runs_in_activation_frame() {
            env.mark_activation_capture();
        }
        env.record_as_capture();
        Some(env)
    }

    /// A bare block is not a routine boundary: its `$/` and `$!` belong to
    /// the lexical scope where it was written, even when another routine
    /// invokes the block. A block that touches them
    /// (`CompiledCode::uses_routine_state`: a match, `.match` / `.subst`, a
    /// `try`, a read of `$/`, a capture view or `$!`) shares that scope's
    /// through cells boxed here; the closure call installs the cells in its
    /// frame, and the block's frame root answers a lookup from its capture
    /// rather than from its caller (`env::routine_owned`). Only such blocks
    /// capture them: capturing `$/` for every callback lets an unrelated
    /// nested routine's match shadow grammar-action `$/` bindings (YAMLish is
    /// a representative failure).
    fn capture_block_match_var(
        &mut self,
        code: &CompiledCode,
        compiled_code: &Option<std::sync::Arc<CompiledCode>>,
    ) {
        let Some(cc) = compiled_code
            .as_ref()
            .filter(|cc| cc.uses_routine_state && !cc.is_routine)
        else {
            return;
        };
        for name in ["/", "!"] {
            // A block that binds its own (`-> $/ { }`, `my $/`) does not
            // share its scope's, and neither does one inside a routine whose
            // `$/` is a parameter: that binding is readonly, so a match inside
            // the block rebinds the block's own `$/` and leaves the routine's.
            if !cc.locals.iter().any(|n| n == name)
                && !code
                    .param_locals
                    .contains(&crate::symbol::Symbol::intern(name))
            {
                self.box_routine_owned_for_block(code, name);
            }
        }
    }

    /// Box the creating frame's `name` (`/` or `!`) into a shared cell, once.
    // Cost: O(d + L), d = env tiers to the owning frame, L = `code`'s locals.
    fn box_routine_owned_for_block(&mut self, code: &CompiledCode, name: &str) {
        if self.env().get(name).is_some_and(Value::is_container_ref) {
            return;
        }
        // The frame's own binding is its local slot when it has one (a
        // `method m($/)` parameter, `my $/`), as `frame_match_topic` reads
        // it: a nested `.subst` may have left another value in the env entry.
        let cell = self
            .locals_get_by_name(code, name)
            .or_else(|| self.env().get(name).cloned())
            .unwrap_or(Value::NIL)
            .into_container_ref();
        self.env_mut().insert(name.to_string(), cell.clone());
        // Keep a local slot of that name on the same cell; otherwise a later
        // caller-return reconciliation would restore its stale value over the
        // captured binding.
        for (slot, local) in code.locals.iter().enumerate() {
            if local == name && slot < self.locals.len() {
                self.locals[slot] = cell.clone();
            }
        }
    }
}

/// A return value that may *be* (or carry) a routine declared inside the
/// callee body — i.e. a `my sub` that escaped by being returned. When the
/// body declares an inner routine and returns one of these, its registry
/// entry must survive the call so it stays callable by name (e.g. `my &bar
/// := producer()` then `bar(...)`). A materialized multi dispatcher is the
/// exception: it owns its candidates by value and stays callable after the
/// family's lexical registry entries are restored.
///
/// A `Seq`/`LazyList` also counts: `gather r()` (`r` declared in the same
/// body) returns a lazy sequence whose generator has NOT run `r` yet at
/// return time — the actual call happens later, whenever the caller
/// iterates it (`.List`, `.first`, …), which is after this body's own
/// registry snapshot would otherwise already have been restored. Treating
/// every `Seq`/`LazyList` as escaping is conservative (it also covers one
/// that captures no declared routine at all, e.g. a `map` result), but
/// correctness comes first: restoring too early breaks the call outright
/// (`Unknown function`), while never restoring for a Seq-returning body
/// only re-leaks the same declaration the un-scoped method-dispatch path
/// leaked unconditionally before this check existed at all.
fn return_value_escapes_routine(v: &Value) -> bool {
    match v.view() {
        ValueView::Sub(data)
            if data
                .env
                .get_sym(crate::symbol::well_known::multi_dispatch_candidates())
                .is_some() =>
        {
            false
        }
        ValueView::Sub(_)
        | ValueView::WeakSub(_)
        | ValueView::Routine { .. }
        | ValueView::Mixin(..)
        | ValueView::Seq(_)
        | ValueView::LazyList(_) => true,
        _ => false,
    }
}

impl Interpreter {
    /// Whether the routines the body `code` declared stay registered after a
    /// call of it that answered `result`: something that outlives the call
    /// still resolves them by name. `created_before` is `closures_created` as
    /// the call began.
    // Cost: O(1).
    pub(super) fn inner_routines_escaped(
        &self,
        code: &CompiledCode,
        created_before: u64,
        result: &Result<Value, RuntimeError>,
    ) -> bool {
        use crate::opcode::InnerRoutineEscape;
        match code.inner_routine_escape {
            InnerRoutineEscape::Bound => return false,
            InnerRoutineEscape::Returned => {}
            InnerRoutineEscape::Captured => {
                if self.closures_created != created_before {
                    return true;
                }
            }
        }
        // An `our sub` is the package's, which keeps it.
        let of_package = |v: &Value| match v.view() {
            ValueView::Sub(data) => {
                let key = crate::qualified::qualified(data.package, data.name);
                self.our_routine_behind_lexical(key).is_some()
            }
            _ => false,
        };
        matches!(result, Ok(v) if return_value_escapes_routine(v) && !of_package(v))
    }
}

/// The `Str` value of a closure's callable type (`WhateverCode`,
/// `Method`, `Submethod`), built once per thread: every closure of that
/// kind shares it instead of allocating its own copy of the name.
// Cost: O(k), k = callable type names seen by this thread (at most three).
fn callable_type_value(name: &'static str) -> Value {
    thread_local! {
        static VALUES: std::cell::RefCell<Vec<(&'static str, Value)>> =
            const { std::cell::RefCell::new(Vec::new()) };
    }
    VALUES.with(|values| {
        let mut values = values.borrow_mut();
        if let Some((_, val)) = values.iter().find(|(n, _)| *n == name) {
            return val.clone();
        }
        let val = Value::str_from(name);
        values.push((name, val.clone()));
        val
    })
}
