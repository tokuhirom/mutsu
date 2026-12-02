//! `++$x`, `$x++`, `--$x`, `$x--` on a named scalar: one body for all four.
//!
//! The four `PreIncrement`/`PostIncrement`/`PreDecrement`/`PostDecrement`
//! opcodes used to carry four separate bodies in two files, and they drifted:
//! only `$x++` handled `$CALLER::x` and pending alias binds, only `$x++`
//! FETCHed and STOREd through a `Proxy`, `$x--` reported a readonly operand as
//! `postfix:<++>`, and the pre/post pair walked two different sigilless-alias
//! helpers (#9450). They differ in exactly two things -- which way the value
//! steps, and whether the old or the new value is the expression's result --
//! so that is all [`IncDec`] carries.
//!
//! The indexed forms (`@a[$i]++` and friends) already share one body,
//! `exec_inc_dec_index_op`.

use super::*;

/// Which of the four operators: the step direction and the result.
#[derive(Clone, Copy, Debug)]
pub(crate) struct IncDec {
    /// `++` (true) or `--` (false).
    pub(crate) increment: bool,
    /// Prefix (the result is the NEW value) or postfix (the OLD value).
    pub(crate) prefix: bool,
}

impl IncDec {
    /// The operator's routine name, as a readonly-operand error reports it.
    fn routine_name(self) -> &'static str {
        match (self.prefix, self.increment) {
            (true, true) => "prefix:<++>",
            (true, false) => "prefix:<-->",
            (false, true) => "postfix:<++>",
            (false, false) => "postfix:<-->",
        }
    }

    /// The expression's value: the new value for prefix, the old for postfix.
    fn result(self, old: Value, new: Value) -> Value {
        if self.prefix { new } else { old }
    }
}

impl Interpreter {
    /// One step of `++`/`--` on a value, with the smart string/Int rules.
    fn incdec_step(&mut self, k: IncDec, val: &Value) -> Result<Value, RuntimeError> {
        if k.increment {
            self.increment_value_smart(val)
        } else {
            self.decrement_value_smart(val)
        }
    }

    /// A scalar `++`/`--` opcode's whole arm: the narrow int step
    /// ([`Self::exec_native_int_step`]) inline, so a proven slot pays no call
    /// into the generic op, then the generic op and its `state` publish.
    // Cost: O(1) on the narrow step; as `exec_scalar_incdec_op` otherwise.
    #[inline(always)]
    pub(super) fn exec_scalar_incdec_arm(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        k: IncDec,
    ) -> Result<(), RuntimeError> {
        // A proven slot is never `state`, so it has nothing to publish.
        if let Some(slot) = slot
            && self.exec_native_int_step(code, slot as usize, k)
        {
            return Ok(());
        }
        self.exec_scalar_incdec_op(code, name_idx, slot, k)?;
        if let Some(slot) = slot {
            self.publish_state_local(code, slot);
        }
        Ok(())
    }

    /// The four scalar `++`/`--` opcodes. A scalar attribute is read-modify-
    /// written through its cell (Phase 3 Stage 2).
    // Cost: O(1) for a local or an env scalar; O(d) for `$CALLER::x`, d = frames
    // walked; plus the sigilless alias chain when one was ever registered.
    pub(super) fn exec_scalar_incdec_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        k: IncDec,
    ) -> Result<(), RuntimeError> {
        if let Some(slot) = slot {
            if self.exec_native_int_step(code, slot as usize, k) {
                return Ok(());
            }
            if self.exec_scalar_incdec_slot_fast(code, name_idx, slot as usize, k)? {
                return Ok(());
            }
        }
        let attr_name = Self::const_str(code, name_idx).to_string();
        self.sync_attr_local_from_cell_by_name(code, &attr_name);
        let r = self.exec_scalar_incdec_inner(code, name_idx, slot, k);
        if r.is_ok() {
            self.mirror_attr_local_to_cell_by_name(code, &attr_name);
        }
        r
    }

    /// `++`/`--` of a `my int` or untyped `my` local whose every static
    /// question the compiler settled ([`CompiledCode::native_int_step_slot`],
    /// ADR-18357 stage 1): step the slot word and push the result. Declines
    /// (`false`, nothing consumed) when the slot does not hold an `Int`, when
    /// the step leaves the `i64` range (the generic op wraps a native `int`
    /// and promotes an untyped one), or when a process-wide store spoiler is
    /// raised; the generic body then runs as before.
    // Cost: O(1).
    #[inline(always)]
    pub(super) fn exec_native_int_step(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        k: IncDec,
    ) -> bool {
        if !code.native_int_step_slot(slot) {
            return false;
        }
        let Some(ValueView::Int(old)) = self.locals.get(slot).map(Value::view) else {
            return false;
        };
        let Some(new) = (if k.increment {
            old.checked_add(1)
        } else {
            old.checked_sub(1)
        }) else {
            return false;
        };
        if !self.narrow_step_metadata_clear(code, slot) {
            return false;
        }
        let new = Value::int(new);
        self.stack.push(if k.prefix {
            new.clone()
        } else {
            Value::int(old)
        });
        self.locals[slot] = new;
        true
    }

    /// `++`/`--` of a plain, untyped, slot-held `Int` scalar: step the slot in
    /// place, exactly as the store half of the full path would, without the
    /// by-name cascade (attribute sync, alias-chain, `our`/package lookups and
    /// the `Symbol::intern` they imply), which cost ~3k instructions against
    /// ~0.9k for `$n += 1` (#14370). Declines (`Ok(false)`, nothing consumed)
    /// for every shape the full path treats specially: a non-`Int` slot or an
    /// `i64` overflow, a typed lexical whose store is not the identity, and every metadata lane the plain
    /// scalar store consults (`set_local_scalar_fast_metadata_clear_except_type`).
    /// A readonly operand still raises the full path's error.
    // Cost: O(1).
    fn exec_scalar_incdec_slot_fast(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: usize,
        k: IncDec,
    ) -> Result<bool, RuntimeError> {
        let Some(ValueView::Int(old)) = self.locals.get(slot).map(Value::view) else {
            return Ok(false);
        };
        let Some(new) = (if k.increment {
            old.checked_add(1)
        } else {
            old.checked_sub(1)
        }) else {
            return Ok(false);
        };
        let name = Self::const_str(code, name_idx);
        if code.locals.get(slot).is_none_or(|local| local != name)
            || !self.locals[slot].is_plain_scalar_store_slot()
            || !self.set_local_scalar_fast_metadata_clear_except_type(code, slot)
        {
            return Ok(false);
        }
        // A typed lexical qualifies when the typed store would be the identity
        // for the stepped value: `my int $i` keeps an in-range `Int` as it is
        // (a step that leaves the i64 range was declined above, since a native
        // `int` wraps where an untyped scalar promotes).
        // The slot's own declaration (`DeclaredConstraint`, baked at compile
        // time) answers for `int`/`int64` without the program-wide subset gate
        // of `native_typed_store_is_identity`: a `subset` cannot redirect the
        // native name `int`, and any subset at all (JSON::Fast has some) would
        // otherwise send every `++$i` of a `my int $i` down the full path.
        // `my uint $i` likewise keeps a non-negative `Int` (a step below zero
        // wraps, so it takes the full path).
        if Self::slot_type_constraint_possible(code, slot)
            && !match code.declared_constraint(slot) {
                crate::binding_desc::DeclaredConstraint::NativeInt => true,
                crate::binding_desc::DeclaredConstraint::NativeUint => new >= 0,
                _ => false,
            }
            && !self.native_typed_store_is_identity(code, slot, &Value::int(new))
        {
            return Ok(false);
        }
        let name_sym = code.const_sym(name_idx);
        // A shared cell or Proxy parked in env under this name is what the
        // slot would adopt and step through.
        if self
            .env()
            .get_for(name, Some(name_sym))
            .is_some_and(|v| v.is_container_ref() || v.is_proxy_value())
        {
            return Ok(false);
        }
        self.check_named_incdec_readonly(code, name, name_sym, k.routine_name())?;
        let new_value = Value::int(new);
        self.locals[slot] = new_value.clone();
        if code.needs_env_sync.get(slot).copied().unwrap_or(true) || code.mirrors_all_params() {
            self.set_env_plain_lexical(&code.locals[slot], Some(name_sym), new_value.clone());
        }
        self.stack
            .push(if k.prefix { new_value } else { Value::int(old) });
        Ok(true)
    }

    fn exec_scalar_incdec_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        k: IncDec,
    ) -> Result<(), RuntimeError> {
        // Lazily convert pending alias bind names into local_bind_pairs.
        self.resolve_pending_alias_binds(code);
        let name = Self::const_str(code, name_idx);
        // The name's interned form, memoized per chunk: the readonly registry,
        // the env, and the type-constraint lane are all Symbol-keyed, and this
        // op probes each of them once per step.
        let name_sym = code.const_sym(name_idx);
        // `$CALLER::x++` and friends step the caller's variable.
        if let Some((bare_name, depth)) = crate::compiler::Compiler::parse_caller_prefix(name) {
            let raw_val = loan_env!(self, get_caller_var(&bare_name, depth))?;
            let old = Self::normalize_incdec_source(raw_val.into_deref());
            let new = self.incdec_step(k, &old)?;
            loan_env!(self, set_caller_var(&bare_name, depth, new.clone()))?;
            self.stack.push(k.result(old, new));
            return Ok(());
        }
        // `++$n` on a read-only parameter (non-`is rw`/`is copy`) is an
        // X::Multi::NoMatch in Raku: the operator requires a mutable argument.
        self.check_named_incdec_readonly(code, name, name_sym, k.routine_name())?;
        if let Some(r) = self.try_slotless_attr_incdec(code, name, k.increment, k.prefix) {
            return r;
        }
        if name.starts_with('!')
            && let Some(slot) = self.find_local_slot(code, name)
            && !matches!(self.locals[slot].view(), ValueView::Proxy { .. })
        {
            // ContainerRef: step through the shared cell (e.g. `$!attr := outer_var`).
            let local_val = self.locals[slot].clone();
            if let ValueView::ContainerRef(arc) = local_val.view() {
                return self.incdec_through_cell(&arc, name, name_sym, k);
            }
            let raw_val = self.locals[slot].clone();
            let old = self.normalize_incdec_source_with_type_for(name, Some(name_sym), raw_val);
            let new = self.incdec_step(k, &old)?;
            let new = self.wrap_native_int_arithmetic_result_for(name, Some(name_sym), new);
            self.locals[slot] = new.clone();
            self.flush_local_to_env(code, slot);
            // Propagate the new value along the sigilless alias chain and into
            // self's shared cell for an attribute-twigil alias.
            self.propagate_sigilless_alias_chain(code, name, Some(slot), &new, false);
            self.stack.push(k.result(old, new));
            return Ok(());
        }
        // The variable's own slot holds its value, read where the env entry
        // was (after the state / `our` / package-lexical stores, which answer
        // for names whose slot is only a mirror): a slotted `++`/`--` does not
        // keep the env mirror current (`compute_needs_env_sync`), so reading
        // the name from env could see a stale copy. A shared cell or Proxy
        // parked in env under the name is still what the variable is, as the
        // slot fast path also decides.
        let slot_val = slot
            .map(|s| s as usize)
            .filter(|&s| code.locals.get(s).is_some_and(|local| local == name))
            .filter(|_| {
                !self
                    .env()
                    .get_for(name, Some(name_sym))
                    .is_some_and(|v| v.is_container_ref() || v.is_proxy_value())
            })
            .and_then(|s| self.locals.get(s).cloned());
        let raw_val = self
            // A per-call anonymous state reads from the state store, never from
            // the stale env copy -- see `anon_state_key`.
            .per_call_anon_state_read(name, Value::int(0))
            .or_else(|| self.escaping_our_write_cell(code, name))
            .or_else(|| self.package_scope_lexical(name))
            .or(slot_val)
            .or_else(|| self.get_env_with_main_alias_sym(name, name_sym))
            .or_else(|| self.read_package_scope_var(name_sym))
            .or_else(|| self.qualified_our_var_read(name_sym))
            .or_else(|| self.anon_state_value(name))
            .or_else(|| self.package_alias_var_read(name))
            .unwrap_or(Value::int(0));
        // ContainerRef (box-on-capture / `:=`): mutate the shared cell in place,
        // atomically under its lock so concurrent `start { $shared++ }` blocks
        // don't lose updates (Track C), and so closures over this lexical
        // observe the change.
        if let ValueView::ContainerRef(arc) = raw_val.view() {
            self.incdec_through_cell(&arc, name, name_sym, k)?;
            if name == "_" {
                let updated = arc.load().into_deref();
                self.note_rw_map_topic(&updated);
                self.write_topic_to_source_var(code, &updated);
            }
            return Ok(());
        }
        // A Proxy: FETCH, step, STORE.
        if let ValueView::Proxy { storer, .. } = raw_val.view()
            && !storer.is_nil()
        {
            let fetched = loan_env!(self, auto_fetch_proxy(&raw_val))?;
            let old = Self::normalize_incdec_source(fetched);
            let new = self.incdec_step(k, &old)?;
            let new = self.wrap_native_int_arithmetic_result_for(name, Some(name_sym), new);
            loan_env!(self, store_proxy_lvalue(&raw_val, new.clone()))?;
            self.stack.push(k.result(old, new));
            return Ok(());
        }
        let old = self.normalize_incdec_source_with_type_for(name, Some(name_sym), raw_val);
        let new = self.incdec_step(k, &old)?;
        let new =
            self.wrap_native_int_arithmetic_result_for_slot(code, slot, name, Some(name_sym), new);
        let stored = self.store_named_scalar_rmw_result(code, name, Some(name_sym), slot, new)?;
        self.stack.push(k.result(old, stored));
        Ok(())
    }

    /// Step a value held in a shared `ContainerCell`: atomically under the
    /// cell lock when the cell allows it, otherwise read, step and write back.
    fn incdec_through_cell(
        &mut self,
        arc: &crate::gc::Gc<crate::value::ContainerCell>,
        name: &str,
        name_sym: Symbol,
        k: IncDec,
    ) -> Result<(), RuntimeError> {
        // A binding cell (ADR-0097 §14) holds the variable's container, not its
        // value: step the container at the end of the chain, or the step would
        // replace the binding with a bare value (#10826).
        let arc = &Self::value_cell_of(arc);
        if self.atomic_container_incdec(arc, name, name_sym, k.increment, !k.prefix)? {
            return Ok(());
        }
        let inner = arc.load().deref_container();
        let old = self.normalize_incdec_source_with_type_for(name, Some(name_sym), inner);
        let new = self.incdec_step(k, &old)?;
        let new = self.wrap_native_int_arithmetic_result_for(name, Some(name_sym), new);
        arc.lock().unwrap().clone_from(&new);
        self.stack.push(k.result(old, new));
        Ok(())
    }
}
