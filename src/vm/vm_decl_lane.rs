//! The env-free declaration lane (#12151): a plain `my $x = <scalar>` /
//! `my int $x = <int>` whose slot is the variable's ONLY home.
//!
//! A declaration runs four to five ops (`SetVarDynamic`, `SetVarType*`,
//! `TypeCheck`, `SetLocalDecl`), and each of them used to maintain the
//! name-keyed half of the dual store (env default, type seed, per-scope saved
//! env, `loop_local_vars`, `block_declared_vars`) and then run the generic
//! `exec_set_local_op_inner` cascade, ~10k instructions per declaration on
//! the 12x-rakudo typed-loop benchmark. For a slot the compiler proved
//! `!needs_env_sync` nothing reads that half: no closure captures the name, no
//! `GetGlobal`/`SetGlobal`, no reflective lookup. The slot is authoritative, so
//! the declaration reduces to writing it.
//!
//! [`Interpreter::env_free_decl_slot`] is the one predicate; every op that takes
//! the lane asks it with its own operands, so the ops cannot disagree about
//! which declarations are lean.
use super::*;

impl Interpreter {
    /// `OpCode::SetLocalRaw`: store the popped value into a compiler
    /// temporary's slot as is (see the opcode's doc).
    // Cost: O(1).
    pub(crate) fn exec_set_local_raw_op(&mut self, idx: u32) {
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let idx = idx as usize;
        if idx < self.locals.len() {
            self.locals[idx] = value;
        }
    }

    /// `OpCode::SetLocalDecl`, shared by the interpreter arm and the JIT shim:
    /// the fused `MarkExplicitInitializerContext; MarkVarDeclContext;
    /// SetLocal` (ADR-0006 §2.3). It sets the very marks those markers set,
    /// then stores.
    ///
    /// A slot that is not an attribute's (`$!x`, `@!x`) asks the env-free
    /// declaration lane ([`Self::exec_set_local_decl_fast`]) first. The
    /// general store would reach the same lane through `exec_set_local_op`,
    /// and every step it takes before that lane is inert for such a slot:
    /// - the plain-store lane declines, because a declaration mark is pending;
    /// - a mainline capture needs the slot to hold a cell, and the lane needs
    ///   a plain slot;
    /// - a hoisted sub's pending cell makes the lane decline
    ///   (`env_free_decl_slot`);
    /// - the two attribute lanes need an attribute slot.
    ///
    /// A decline consumes nothing, so the general store then runs as if the
    /// lane had not been asked.
    // Cost: O(1) for a scalar store; O(e) for an `@`/`%` list assignment.
    pub(super) fn exec_set_local_decl_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        explicit_init: bool,
        typechecked: bool,
    ) -> Result<(), RuntimeError> {
        self.explicit_initializer_context().set(explicit_init);
        self.vardecl_context().set(true);
        // Only the declaration's own adjacent `TypeCheck` vouches for the
        // value (it sets the mark when it fully matched it).
        if !typechecked {
            self.decl_typechecked_context().set(false);
        }
        if self.is_staging_slot(code, slot as usize)
            && self.exec_set_local_staging(code, slot as usize)
        {
            return Ok(());
        }
        if !(code.local_attr_key(slot as usize).is_none()
            && self.exec_set_local_decl_fast(code, slot))
        {
            self.exec_set_local_op(code, slot)?;
        }
        self.publish_state_local(code, slot);
        Ok(())
    }

    /// The slot a plain scalar `my` declaration owns outright, or `None` when
    /// the declaration must keep its name-keyed bookkeeping.
    ///
    /// Everything here is either a per-slot compile-time fact of the chunk
    /// (`needs_env_sync`, `dup_named_locals`, the `needs_cell_*` lists) or a
    /// monotonic "has this program ever done X" latch, so a program that does
    /// none of X answers it with a handful of loads.
    // Cost: O(1), c = entries of the chunk's few per-slot capture lists (each
    // empty in a program with no closure over that name).
    #[inline]
    pub(super) fn env_free_decl_slot(
        &self,
        code: &CompiledCode,
        name: &str,
        dynamic: bool,
        bind_declaration: bool,
        local_slot: Option<u32>,
    ) -> Option<usize> {
        self.env_free_slot(
            code,
            name,
            (dynamic, bind_declaration, false),
            crate::opcode::ENV_FREE_DECL_OK,
            local_slot,
        )
    }

    /// [`Self::env_free_decl_slot`] for a plain `@` lexical's `my @x = ...`
    /// declaration, whose store `exec_set_local_decl_array_fast` serves.
    // Cost: O(1), as `env_free_decl_slot`.
    #[inline]
    pub(super) fn env_free_array_decl_slot(
        &self,
        code: &CompiledCode,
        name: &str,
        idx: usize,
    ) -> Option<usize> {
        self.env_free_slot(
            code,
            name,
            (false, false, false),
            crate::opcode::ENV_FREE_DECL_ARRAY,
            Some(idx as u32),
        )
    }

    /// [`Self::env_free_decl_slot`] for a `$` scalar's `:=` declaration
    /// (`my $x := EXPR`), whose store [`Self::exec_set_local_bind_decl_fast`]
    /// serves.
    // Cost: O(1), as `env_free_decl_slot`.
    #[inline]
    pub(super) fn env_free_bind_decl_slot(
        &self,
        code: &CompiledCode,
        name: &str,
        idx: usize,
    ) -> Option<usize> {
        self.env_free_slot(
            code,
            name,
            (false, true, true),
            crate::opcode::ENV_FREE_DECL_OK,
            Some(idx as u32),
        )
    }

    // Cost: O(1), as `env_free_decl_slot`.
    #[inline]
    pub(super) fn env_free_slot(
        &self,
        code: &CompiledCode,
        name: &str,
        (dynamic, bind_declaration, scalar_bind_ok): (bool, bool, bool),
        static_bit: u16,
        local_slot: Option<u32>,
    ) -> Option<usize> {
        let idx = local_slot? as usize;
        if dynamic || idx >= self.locals.len() {
            return None;
        }
        // The chunk-static checks, memoized per slot (`env_free_decl_slots`)
        // for every declaration but a `$` scalar's own `:=` (`scalar_bind_ok`),
        // which keeps asking them here.
        let (lean_term, lean_bound) = if scalar_bind_ok {
            self.env_free_scalar_bind_static(code, idx)?
        } else {
            let bits = code.env_free_decl_static(idx);
            if bits & static_bit == 0 {
                return None;
            }
            (
                bits & crate::opcode::ENV_FREE_DECL_LEAN_TERM != 0,
                bits & crate::opcode::ENV_FREE_DECL_LEAN_BOUND != 0,
            )
        };
        // A sigilless term bound to a subscript's or a call's result is a
        // bind declaration; its slot is as much its only home as a readonly
        // term's (ADR-17376, "bound terms"). So is a `$` scalar's own `:=`
        // declaration (`scalar_bind_ok`), whose store decides its binding
        // from the value alone.
        if bind_declaration && !lean_bound && !scalar_bind_ok {
            return None;
        }
        // A lean term has no env presence at all, so no thread-shared cell
        // can name it either, and its own predicate already refused every
        // by-name reader `mirrors_all_params` stands for. (The chunk-static
        // half of `mirrors_all_params` is in the static checks.)
        if self.slot_holds_hoist_pending_cell(idx) {
            return None;
        }
        self.env_free_name_checks(code, name, idx, (lean_term, scalar_bind_ok))
            .then_some(idx)
    }

    /// The process- and name-keyed half of [`Self::env_free_slot`]'s dynamic
    /// checks, which ask nothing of the running frame: a compiled method
    /// body (ADR-22739) asks them for a declaration it makes without one.
    // Cost: O(1) expected (latch loads and hash-set probes).
    pub(super) fn env_free_name_checks(
        &self,
        code: &CompiledCode,
        name: &str,
        idx: usize,
        (lean_term, scalar_bind_ok): (bool, bool),
    ) -> bool {
        if (crate::opcode::non_eval_reflective_possible() && !lean_term)
            || (!lean_term
                && self.threads.shared_vars_active
                && !crate::runtime::shared_store::is_user_lexical_key_with(name, None))
            || crate::runtime::atomic_names::atomic_name_possible(name)
        {
            return false;
        }
        // Name-keyed metadata a declaration clears when it exists at all: THIS
        // slot's sigilless-readonly marker and alias key. They were asked as
        // two program-wide latches, so a program that had bound any sigilless
        // name (`my \z = 1` somewhere, as EC's `secp256k1` does) took the
        // full cascade for every declaration in it (~1.2K instructions each);
        // the per-name "ever an env key" bit answers the question this lane
        // actually has (#15981).
        // A lean term's readonly marker is nobody's to read: a lean readonly
        // term is readonly by its slot's flags and keeps no marker, and a lean
        // bound term's marker is settled by its own `MarkSigillessBind` on
        // every declaration (written for a value, cleared for a container).
        // So a marker of the same name left in the visible env -- typically by
        // a routine's sigilless parameter of that name (`sub publish(Str
        // \key, ...)` next to `my \key = ...`), which latches the name as an
        // env key for the whole program -- is not one the declaration has to
        // clear, and must not push every later declaration onto the general
        // store (#17331).
        // A `$` scalar's bind declaration (`scalar_bind_ok`) clears both
        // keys itself, exactly as the general declaration store does
        // (`clear_bind_decl_name_keys`), so it does not decline either.
        // The name's own "some such key ever existed" bit settles the common
        // name for both keys in one load (#18020); only a name some binding
        // did mark asks which key it was. (Both key families raise the latch, so
        // a program without either stops at it.)
        let named_meta = crate::env::closure_meta_keys_possible()
            && code
                .local_sym(idx)
                .is_none_or(crate::symbol::maybe_decl_cleared_meta);
        !((named_meta
            && !lean_term
            && !scalar_bind_ok
            && code
                .readonly_sym(idx)
                .is_none_or(crate::symbol::maybe_env_key))
            || (named_meta
                && code
                    .alias_sym(idx)
                    .is_none_or(crate::symbol::maybe_env_key)
                // A lean term's alias key is latched program-wide as soon as
                // any binding of the name was ever aliased (the general bind of
                // `my \h = $c{k}` records one for its bind temp, and a light
                // call's frame merges it into its caller). The term's own
                // store clears a visible one exactly as the general store does
                // (`clear_lean_term_alias`), so it does not decline here.
                && (!lean_term || code.alias_sym(idx).is_none())
                && !scalar_bind_ok)
            || !self.local_bind_pairs.is_empty()
            || !self.coherence.pending_alias_bind_names.is_empty())
    }

    /// The chunk-static checks of [`Self::env_free_slot`] for a `$` scalar's
    /// own `:=` declaration, asked per execution (the memo covers the other
    /// declarations). `None` = declined; else `(lean_term, lean_bound)`.
    // Cost: O(1) expected (hash-set probes).
    pub(super) fn env_free_scalar_bind_static(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> Option<(bool, bool)> {
        let lean_bound = code.lean_bound_term_slot(idx);
        code.simple_scalar_local_desc(idx)?;
        if code.needs_env_sync.get(idx).copied().unwrap_or(true)
            || code.dup_named_locals.get(idx).copied().unwrap_or(true)
            || code.needs_reflective_capture
            || code.stmt_pool_runs_by_name()
            || !code.our_locals.is_empty()
            || !code.state_locals.is_empty()
        {
            return None;
        }
        let sym = code.locals_sym.get(idx).copied()?;
        if code.needs_cell_named_sub.contains(&sym)
            || code.needs_cell_ref_capture_slots.contains(&(idx as u32))
            || code.needs_cell_captured_containers.contains(&sym)
            || code.needs_cell_escaping_our_sub.contains(&sym)
            || code.self_capture_decl_locals.contains(&sym)
        {
            return None;
        }
        Some((false, lean_bound))
    }

    /// The `SetLocalDecl` store of an env-free declaration whose value is an
    /// ordinary scalar, Array, Hash or object: write the slot and nothing else.
    ///
    /// Everything the generic path would do for this store is inert under the
    /// conditions below, in the order that path reaches it: the marks are only
    /// the declaration's own (no bind, rebind, `constant`, shaped or raw-param
    /// flavour); the value is a tag-probed plain payload (so no Proxy fetch,
    /// Seq reification or `Nil`-to-type-object reset), and an aggregate gets
    /// the `$` container's itemization exactly as the plain `$x = v` store
    /// (`exec_set_local_scalar_fast`) gives it; the slot
    /// holds no write-through cell; a declared constraint is the identity for
    /// the value ([`Interpreter::native_typed_store_is_identity`]); the env
    /// mirror is skipped exactly as the generic store skips it for a
    /// `!needs_env_sync` slot; and every name-keyed lane the cascade consults
    /// (`set_local_scalar_metadata_lanes_clear`, the latches in
    /// [`Self::env_free_decl_slot`]) is clear.
    ///
    /// Declines (`false`, nothing consumed) for anything else, and the caller
    /// falls through to the full path.
    // Cost: O(1).
    /// The name-keyed steps the general store runs for every `my` of `name`
    /// (`name_sym` its slot symbol): drop an inherited `is default(...)`, the
    /// readonly mark and a `constant` marker an earlier same-named
    /// declaration left in scope.
    // Cost: O(1) when the program has none of that metadata for the name.
    #[inline]
    pub(super) fn clear_decl_name_markers(&mut self, name: &str, name_sym: Option<Symbol>) {
        self.clear_var_default_for(name, name_sym);
        if !self.lexicals.no_readonly_vars()
            && let Some(sym) = name_sym
        {
            self.lexicals.unmark_readonly_sym(sym);
        }
        if self.lexicals.constant_name_seen(name, name_sym) {
            self.clear_constant_marker(name);
        }
    }

    pub(super) fn exec_set_local_decl_fast(&mut self, code: &CompiledCode, idx: u32) -> bool {
        let idx = idx as usize;
        if code.lean_readonly_term_slot(idx) {
            return self.exec_set_local_term_decl_fast(code, idx);
        }
        if code.lean_bound_term_slot(idx) && self.exec_set_local_bound_term_decl_fast(code, idx) {
            return true;
        }
        if code.locals.get(idx).is_some_and(|n| n.starts_with('\\')) {
            return self.exec_set_local_term_alias_decl_fast(code, idx);
        }
        if !self.mark_ctx.only_declaration_marks() {
            return false;
        }
        let Some(name) = code.locals.get(idx) else {
            return false;
        };
        let Some(desc) = code.simple_scalar_local_desc(idx) else {
            return false;
        };
        if self
            .env_free_decl_slot(code, name, false, false, Some(idx as u32))
            .is_none()
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
        {
            return false;
        }
        let Some(v) = self.stack.last() else {
            return false;
        };
        // Any value the plain `$x = v` lane stores (`exec_set_local_scalar_fast`)
        // -- an Array, Hash or object as well as an inert scalar -- with the
        // same value shaping below. The payload probe excludes every value
        // that unwraps, reifies or writes through (a container, Proxy, Seq,
        // lazy list, Slip) and `Nil`, which resets to the type object.
        if !v.is_plain_scalar_store_payload() || !self.locals[idx].is_plain_scalar_store_slot() {
            return false;
        }
        if crate::vm::vm_var_assign_set_local::slot_type_constraint_possible(code, idx)
            && !self.native_typed_store_is_identity(code, idx, v)
            // A non-native typed declaration whose own adjacent `TypeCheck`
            // fully matched (and, for a coercion type, coerced) this very
            // value: the generic store would only check it again. Its
            // constraint is registered for later stores by the declaration's
            // `SetVarType`, not by this store (ADR-22584 slice 2).
            && !(self.decl_typechecked_context().get()
                && code.declared_constraint(idx) == crate::binding_desc::DeclaredConstraint::NonNative)
        {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        // The `$` container's itemization, as the plain store lane applies
        // it (an inert scalar is its own itemization). The
        // subscript temporary of a compound assignment (`@a[0, 1] += 1`) is
        // no `$` variable to the program: the name half keeps its list a slice.
        let v = if v.is_inert_scalar_store_payload() {
            v
        } else {
            Self::itemize_scalar_store(name, v)
        };
        self.mark_ctx.consume_for_store();
        // The declaration steps the generic store runs unconditionally.
        self.clear_decl_name_markers(name, code.locals_sym.get(idx).copied());
        self.locals[idx] = v;
        true
    }

    /// The `SetLocalDecl` store of a lean bound sigilless term
    /// ([`CompiledCode::lean_bound_term_slot`]: `my \h = $cache{k}`,
    /// `my \m = f(...)`) whose bind source `MarkSigillessBindSource` judged a
    /// plain value: the term is bound to that value, so the store writes the
    /// slot and nothing else. The term's readonly marker is still written by
    /// the `MarkSigillessBind` that follows (ADR-17376, "bound terms").
    ///
    /// The bind source is the value itself or the `WrapVarRef` the subscript
    /// compile puts over its synthetic bind temp (`__mutsu_bind_index_ref_N`),
    /// whose wrapped element reference IS the source. Anything else -- a
    /// container to alias, a `VarRef` over a real variable, a non-inert
    /// payload -- declines (`false`, nothing consumed) to the general bind.
    // Cost: O(1).
    fn exec_set_local_bound_term_decl_fast(&mut self, code: &CompiledCode, idx: usize) -> bool {
        if !self.mark_ctx.only_bound_term_declaration_marks() {
            return false;
        }
        let Some(term_sym) = code.locals_sym.get(idx).copied() else {
            return false;
        };
        if !self.bound_value_context().get() {
            return false;
        }
        let Some(name) = code.locals.get(idx) else {
            return false;
        };
        if self
            .env_free_decl_slot(code, name, false, true, Some(idx as u32))
            .is_none()
        {
            return false;
        }
        let Some(top) = self.stack.last() else {
            return false;
        };
        let source = match top.as_varref() {
            Some((name, inner, _)) if name.with_str(|s| s.starts_with("__mutsu_")) => inner,
            Some(_) => return false,
            None => top,
        };
        // A role-mixin value (`$P.^pun but Some`, Monad's cached types) is a
        // value like any other here: a bind stores it as is.
        if !(source.is_inert_scalar_store_payload() || source.is_mixin_value())
            || !self.locals[idx].is_plain_scalar_store_slot()
        {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = source.clone();
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        self.clear_lean_term_alias(code, idx);
        self.clear_decl_name_markers(name, Some(term_sym));
        self.locals[idx] = v;
        true
    }

    /// The `SetLocalDecl` store of a lean readonly sigilless term
    /// (`my \k = EXPR`, [`CompiledCode::lean_readonly_term_slot`]): the slot
    /// is the term's only home and its readonly state is the slot's own
    /// compile-time fact (ADR-17376), so an inert value is just written.
    ///
    /// The declaration's marks are the plain ones plus `constant` (a term is
    /// declared in constant context); the value is a tag-probed inert payload
    /// (no container to bind, no Proxy, Seq or aggregate); the slot holds no
    /// write-through cell; and [`Self::env_free_decl_slot`]'s latches are
    /// clear. Declines (`false`, nothing consumed) otherwise.
    // Cost: O(1).
    fn exec_set_local_term_decl_fast(&mut self, code: &CompiledCode, idx: usize) -> bool {
        if !self.mark_ctx.only_term_declaration_marks() {
            return false;
        }
        let Some(name) = code.locals.get(idx) else {
            return false;
        };
        if self
            .env_free_decl_slot(code, name, false, false, Some(idx as u32))
            .is_none()
        {
            return false;
        }
        let Some(v) = self.stack.last() else {
            return false;
        };
        if !v.is_inert_scalar_store_payload() || !self.locals[idx].is_plain_scalar_store_slot() {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        self.clear_lean_term_alias(code, idx);
        self.clear_decl_name_markers(name, code.locals_sym.get(idx).copied());
        self.locals[idx] = v;
        true
    }

    /// Clear a stale `__mutsu_sigilless_alias::` key of lean term slot `idx`
    /// that is visible from this frame, as the general declaration store does
    /// for every `my`: the term is bound afresh, so an alias a former binding
    /// of the name recorded no longer describes it.
    // Cost: O(d) env probe, d = env chain depth; O(1) when no alias key of the
    // name ever existed.
    pub(super) fn clear_lean_term_alias(&mut self, code: &CompiledCode, idx: usize) {
        if crate::env::closure_meta_keys_possible()
            && let Some(sym) = code.alias_sym(idx)
            && crate::symbol::maybe_env_key(sym)
            && self.env().contains_key_sym(sym)
        {
            self.env_mut().remove_sym(sym);
        }
    }
}
