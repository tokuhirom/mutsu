use super::*;
use crate::opcode::compound_store_sites::CompoundStore;
use crate::runtime::builtins_atomic::finish_update;
use crate::value::ValueMap;
use crate::vm::vm_arith_ops::seed_meta_assign_identity;

/// Whether a type name is one of the QuantHashes, parameterized or not.
// Cost: O(length of the name).
fn is_quanthash_name(name: &str) -> bool {
    let base = name.split('[').next().unwrap_or(name);
    matches!(
        base,
        "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
    )
}

/// The operator of a fused `$x OP= rhs` ([`OpCode::AtomicCompoundVar`]).
#[derive(Clone, Copy)]
pub(super) struct CompoundUpdate {
    pub(super) op: crate::opcode::CompoundBaseOp,
    pub(super) fatal: bool,
    /// The machine operation, which wraps; `Some(true)` for the unsigned one.
    pub(super) native: Option<bool>,
}

impl Interpreter {
    /// Apply a fused compound-assignment base operator to `left OP right` by
    /// reusing the exact `exec_*_op` the plain `Binary` path runs (so operator
    /// semantics, coercions, and user-`infix` overloads are identical). The
    /// operands are pushed left-then-right (matching the stack order each
    /// `exec_*_op` pops) and the result is popped back off.
    pub(crate) fn apply_compound_base_op(
        &mut self,
        op: crate::opcode::CompoundBaseOp,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        use crate::opcode::CompoundBaseOp as B;
        // A user-declared `infix:<OP=>` sub overrides the compound-assignment
        // operator directly (checked before the fused native op below, mirroring
        // the `infix:<OP>` override check each `exec_*_op` performs on its own
        // slow path). `user_declared_infix_ops` keeps this a cheap no-op HashSet
        // lookup on the (overwhelmingly common) no-override path.
        let op_eq_name = op.user_infix_name();
        if self
            .dispatch
            .user_declared_infix_ops
            .contains_key(op_eq_name)
            && let Some(def) = self
                .resolve_function_with_types(op_eq_name, &[left.clone(), right.clone()])
                .ok()
                .flatten()
        {
            let empty_fns = CompiledFns::default();
            return self.compile_and_call_function_def(&def, vec![left, right], &empty_fns);
        }
        self.stack.push(left);
        self.stack.push(right);
        match op {
            B::Add => self.exec_add_op()?,
            B::Sub => self.exec_sub_op()?,
            B::Mul => self.exec_mul_op()?,
            B::Div => self.exec_div_op()?,
            B::Mod => self.exec_mod_op()?,
            B::Pow => self.exec_pow_op()?,
            B::Concat => self.exec_concat_op()?,
            B::BitAnd => self.exec_bit_and_op()?,
            B::BitOr => self.exec_bit_or_op()?,
            B::BitXor => self.exec_bit_xor_op()?,
            B::BitShiftLeft => self.exec_bit_shift_left_op()?,
            B::BitShiftRight => self.exec_bit_shift_right_op()?,
            B::IntDiv => self.exec_int_div_op()?,
            B::IntMod => self.exec_int_mod_op()?,
            B::Gcd => self.exec_gcd_op()?,
            B::Lcm => self.exec_lcm_op()?,
            B::InfixMin => self.exec_min_max_op(true, false)?,
            B::InfixMax => self.exec_min_max_op(false, false)?,
            B::StringRepeat => self.exec_string_repeat_op()?,
        }
        Ok(self.stack.pop().unwrap())
    }

    /// [`Self::apply_compound_base_op`]; in a fatal scope a Failure that the
    /// operator answers is thrown, so that the variable keeps its value.
    // Cost: O(1) plus the operator.
    fn compound_result(
        &mut self,
        update: CompoundUpdate,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(unsigned) = update.native {
            self.stack.push(left);
            self.stack.push(right);
            self.exec_native_int_arithmetic_op(update.op, unsigned)?;
            return Ok(self.stack.pop().unwrap_or(Value::NIL));
        }
        let result = self.apply_compound_base_op(update.op, left, right)?;
        if update.fatal
            && let Some(mut err) = self.failure_to_runtime_error(&result, true)
        {
            self.attach_backtrace_to_error(&mut err);
            return Err(err);
        }
        Ok(result)
    }

    /// Whether `$cell ~= rhs` may append to the cell's string in place: both
    /// sides plain `Str`, no user `infix:<~>` / `infix:<~=>` candidate that
    /// would have to see the operands, and no cell constraint a `Str` result
    /// could fail (a `subset` would run user code on the result, and a failed
    /// check must leave the old value in the cell, which an in-place append
    /// has already consumed).
    // Cost: O(1).
    fn concat_in_place_allowed(
        &self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        current: &Value,
        rhs: &Value,
    ) -> bool {
        matches!(current.view(), ValueView::Str(_))
            && matches!(rhs.view(), ValueView::Str(_))
            && !self.user_infix_override("infix:<~>")
            && !self
                .dispatch
                .user_declared_infix_ops
                .contains_key("infix:<~=>")
            && crate::value::lookup_cell_constraint(cell)
                .is_none_or(|c| matches!(c.ty.as_str(), "Any" | "Mu" | "Str" | "Stringy" | "Cool"))
    }

    /// Execute a fused compound assignment to a NAMED (env) scalar: `$x OP= rhs`.
    /// The rhs is already on the stack. Structurally mirrors
    /// `exec_scalar_incdec_op`: a `ContainerRef` cell gets an atomic
    /// locked read-modify-write (Track C cross-thread atomicity), a `Proxy` is
    /// fetched/op'd/stored, and a plain env scalar is written through the shared
    /// `store_named_scalar_rmw_result` tail so propagation is identical to `++`.
    /// Leaves the new value on the stack.
    pub(super) fn exec_atomic_compound_var_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        update: CompoundUpdate,
        identity: Option<crate::token_kind::MetaAssignIdentity>,
    ) -> Result<(), RuntimeError> {
        let op = update.op;
        let rhs = self.stack.pop().unwrap();
        self.resolve_pending_alias_binds(code);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // The name's interned form, memoized per chunk: this op's tail probes it
        // against four Symbol-keyed stores (readonly registry, env, type
        // constraint, native-int constraint), each of which re-hashed the string.
        let name_sym = code.const_sym(name_idx);
        let own_cell = self.frame_store_cell(code, name_idx);
        match &own_cell {
            Some(cell) => self.check_store_cell_writable(cell, name, name_sym)?,
            None => self.check_named_compound_readonly(code, name, name_sym)?,
        }
        // Default to Nil (NOT Int(0) like `++`) so `my $w; $w ~= "z"` yields "z",
        // not "0z"; the binary op descalarizes/numifies/stringifies Nil itself.
        let raw_val = own_cell
            // A PER-CALL anonymous state (`$` inside a block inside a routine)
            // is authoritative in the state store: its `env` entry is written by
            // `SetGlobal` and outlives the block clone, so the env copy is
            // always the previous call's. See `anon_state_key`.
            .or_else(|| self.per_call_anon_state_read(name, Value::NIL))
            // A block lexical captured by an escaped `our` sub resolves through
            // its persisted shared cell FIRST, mirroring the read side — see
            // `escaping_our_write_cell`.
            .or_else(|| self.escaping_our_write_cell(code, name))
            // A package-scope free variable (`our $X` / `package { my $X }`)
            // reached by bare name from inside a named sub is not in the local
            // env; read it from the canonical package store so the fused RMW
            // operates on the current value, not Nil (mirrors `GetGlobal`). A
            // boxed lexical's cell is authoritative and must win over a stale
            // plain `env` copy left by a prior call's return-merge.
            .or_else(|| self.package_scope_lexical_in(code, name))
            .or_else(|| self.get_env_with_main_alias_sym(name, name_sym))
            .or_else(|| self.read_package_scope_var(name_sym))
            .or_else(|| self.anon_state_value(name))
            .unwrap_or(Value::NIL);
        // ContainerRef cell: atomic RMW under the cell lock so concurrent
        // `start { $shared += n }` blocks don't lose updates (Track C).
        if let ValueView::ContainerRef(arc) = raw_val.view() {
            // A binding cell (a lexical rebound after a closure captured it,
            // #9237) holds the variable's container: operate on that (#10826).
            let arc = Self::value_cell_of(&arc);
            let held = arc.load();
            // `$_ := $proxy` shares the cell that holds the Proxy.
            if held.is_proxy_value() {
                return self.compound_proxy(held, op, identity, rhs);
            }
            // A cell around the token of a missing element (`for %h<b>`).
            if held.is_hash_entry_ref_value() {
                let old = seed_meta_assign_identity(held.hash_entry_read(), identity)?;
                let new_val = self.compound_result(update, old, rhs)?;
                let new_val = self.write_missing_element(&held, new_val)?;
                self.stack.push(new_val);
                return Ok(());
            }
            // A name bound to a value (`given (1, 2)[0]`): refused before the
            // lock, which the error reads the value under.
            if let Some(kind) = arc.readonly_kind() {
                return Err(crate::vm::vm_check_read_only::readonly_binding_error(
                    kind, &held,
                ));
            }
            let mut guard = arc.lock().unwrap();
            // `$captured ~= "str"`: append in place. Cloning the old value out
            // of the cell (below) leaves the string held twice, so the
            // concatenation had to copy all of it on every append -- O(n^2)
            // for a closure accumulating into a captured variable (#9209).
            // Moving it out under the same lock makes the buffer unique, and
            // nothing between the take and the store can fail or run user
            // code, so the cell is never observed holding the placeholder.
            if matches!(op, crate::opcode::CompoundBaseOp::Concat)
                && self.concat_in_place_allowed(&arc, &guard, &rhs)
                && let ValueView::Str(suffix) = rhs.view()
            {
                let plan = crate::value::StrAppendPlan::for_suffix(suffix.as_str());
                let old = std::mem::replace(&mut *guard, Value::NIL);
                let new_val = old.str_appended_nfc(&plan);
                *guard = new_val.clone();
                drop(guard);
                if name == "_" {
                    self.note_rw_map_topic(&new_val);
                    self.write_topic_to_source_var(code, &new_val);
                }
                self.stack.push(new_val);
                return Ok(());
            }
            let mut current = guard.clone();
            drop(guard);
            // The operator and the `where` of the declared type can be the
            // program's own and read this variable, so both run outside the
            // cell's lock. The store starts over when another thread changed
            // the value in between, so that no update is lost.
            let mut attempt = 0;
            let new_val = loop {
                let old = seed_meta_assign_identity(current.clone(), identity)?;
                let new_val = self.compound_result(update, old, rhs.clone())?;
                // An `Int` that a native variable has no room for is refused;
                // only the native operation wraps.
                let new_val = if new_val.is_big_int()
                    && update.native.is_none()
                    && let Some(declared) = crate::value::lookup_cell_constraint(&arc)
                    && let Some(stored) = self.types.native_store_value(&declared.ty, &new_val)
                {
                    stored?
                } else {
                    new_val
                };
                // The compound result is still a write through the declared
                // variable's cell.  User infix dispatch can take this fused path
                // instead of the ordinary typed assignment path, so enforce the
                // cell-carried constraint before publishing the new value.
                let new_val = self.coerce_container_cell_store(&arc, new_val)?;
                match finish_update(&self.threads, &arc, (&current, &new_val), attempt) {
                    Ok(()) => break new_val,
                    Err(seen) => {
                        current = seen;
                        attempt += 1;
                    }
                }
            };
            if name == "_" {
                self.note_rw_map_topic(&new_val);
                self.write_topic_to_source_var(code, &new_val);
            }
            self.stack.push(new_val);
            return Ok(());
        }
        // A deferred element the topic is bound to (`$_ ~= "z" for %h<b>`): the
        // store creates the element.
        if matches!(raw_val.view(), ValueView::HashEntryRef { .. })
            && let Some(terminal) = self.entry_terminal(&raw_val)?
        {
            let old = seed_meta_assign_identity(raw_val.hash_entry_read(), identity)?;
            let new_val = self.compound_result(update, old, rhs)?;
            if !self.materialize_entry_in_captured_cell(
                name,
                name_sym,
                &terminal,
                new_val.clone(),
            )? {
                let cell = self.materialize_entry_cell(&terminal, new_val.clone())?;
                self.set_env_with_main_alias_sym(name, Some(name_sym), Value::container_ref(cell));
            }
            self.stack.push(new_val);
            return Ok(());
        }
        // Proxy: FETCH -> op -> STORE.
        if let ValueView::Proxy { storer, .. } = raw_val.view()
            && !storer.is_nil()
        {
            return self.compound_proxy(raw_val, op, identity, rhs);
        }
        // Plain env scalar: compute old OP rhs, store via the shared `++` tail so
        // METHOD captured-outer propagation is identical to `++` by construction.
        let raw_val = seed_meta_assign_identity(raw_val, identity)?;
        let mut new_val = self.compound_result(update, raw_val, rhs)?;
        // `$v ~= "1"` of a `my Int() $v` stores a number.
        if let (Some(constraint), _) = self.by_name_store_scalar_constraint(name, name_sym, true)
            && constraint.ends_with(')')
            && self.declared_type_accepts(&constraint, &new_val)?
        {
            new_val = self.coerced_item(&constraint, new_val)?;
        }
        if new_val.is_big_int()
            && update.native.is_none()
            && let (Some(constraint), _) =
                self.by_name_store_scalar_constraint(name, name_sym, true)
            && let Some(stored) = self.types.native_store_value(&constraint, &new_val)
        {
            new_val = stored?;
        }
        // `AtomicCompoundVar` is only emitted for a NON-local target (the compiler
        // skips it when `local_map` has the name), so there is no baked slot here.
        let stored =
            self.store_named_scalar_rmw_result(code, name, Some(name_sym), None, new_val)?;
        self.stack.push(stored);
        Ok(())
    }

    /// Read-modify-write a scalar attribute that has NO local slot — the public
    /// accessor twigil form `$.count++` / `--$.count`. The private `$!count` form
    /// binds a local slot and is handled by the slot + cell-mirror path; the public
    /// form compiles to a raw name op (`.count`) with no slot, so without this the
    /// increment lands only in `env` and never reaches `self`'s shared attribute
    /// cell — losing the rw-attribute update under compiled dispatch (the hyper-rw
    /// `@objs».inc` of `method inc { $.count++ }`, #3658). Returns `Some(result)`
    /// when it handled a slotless scalar attribute, `None` otherwise (the caller
    /// continues its normal env path). `is_pre` selects whether the NEW (pre) or
    /// OLD (post) value is pushed onto the stack.
    pub(super) fn try_slotless_attr_incdec(
        &mut self,
        code: &CompiledCode,
        name: &str,
        is_increment: bool,
        is_pre: bool,
    ) -> Option<Result<(), RuntimeError>> {
        if Self::attr_twigil_base(name).is_none() || self.find_local_slot(code, name).is_some() {
            return None;
        }
        let cur = self.read_self_attr_cell(name)?;
        let result = (|| {
            self.check_readonly_for_increment(name)?;
            let val = self.normalize_incdec_source_with_type(name, cur);
            let new_val = if is_increment {
                self.increment_value_smart(&val)?
            } else {
                self.decrement_value_smart(&val)?
            };
            let mut new_val = self.wrap_native_int_arithmetic_result(name, new_val);
            self.check_incdec_type_constraint(name, &new_val)?;
            // `$.x++` is a read-modify-write through the PUBLIC accessor, and
            // `$.` is `self.x` itemized: for a non-`rw` scalar accessor the
            // itemization is a throwaway `Scalar`, so the increment lands there
            // and the attribute keeps its value. The expression still yields the
            // pre/post value, so only the two stores are skipped. Measured
            // against raku v2026.07 (`$.x++; $.x++` leaves a `has $.x = 5` at 5).
            // The private `$!x++` form never reaches this branch with a `.` name.
            if !self.check_dot_twigil_accessor_writable(name, true, None)? {
                new_val = self.checked_attr_step(name, None, new_val)?;
                self.write_self_attr_cell(name, new_val.clone());
                // Keep env coherent for a later same-frame read of the accessor name.
                self.set_env_with_main_alias(name, new_val.clone());
            }
            self.stack.push(if is_pre { new_val } else { val });
            Ok(())
        })();
        Some(result)
    }

    /// Type-check the incremented value against the element constraint of a
    /// typed array/hash, e.g. `subset Y of Int where 1..10; my Y @x; @x[0]=10;
    /// @x[0]++` must throw when the new value (11) falls outside the subset.
    /// Native arrays wrap instead of erroring, so skip them. Skip container-type
    /// constraints (e.g. `%h is SetHash`), where the constraint names the whole
    /// container rather than its element/value type, unless the container
    /// itself names them its element type (`carried`: `my Array %h`, and a
    /// parameter `%q` bound to it). Answers the value to
    /// store, which a coercion type converts (`my Str() %h; %h<c>++`).
    // Cost: O(t), t = cost of one type match against `constraint`, plus the
    // coercion.
    fn checked_incdec_element(
        &mut self,
        name: &str,
        declared_constraint: Option<&str>,
        carried: Option<&str>,
        held: Option<&Value>,
        new_val: Value,
    ) -> Result<Value, RuntimeError> {
        // A `$` variable's container carries its own element type
        // (`my Array[Str] $s; $s[0]++`).
        if !name.starts_with(['@', '%']) {
            let held = held.map(Value::deref_container);
            let held = held.as_ref().map(Value::descalarize);
            if let Some(ty) = self.bound_container_element_constraint(held)
                && !crate::runtime::native_types::is_native_array_element_type(&ty)
                && !new_val.is_nil()
            {
                if !self.declared_type_accepts(&ty, &new_val)? {
                    return Err(self.element_refusal(held, None, &ty, &new_val, false, None));
                }
                return self.coerced_element(&ty, new_val);
            }
        }
        if (name.starts_with('@') || name.starts_with('%'))
            && let Some(constraint) = carried.or(declared_constraint)
            && !crate::runtime::native_types::is_native_array_element_type(constraint)
            && !matches!(constraint, "num" | "num32" | "num64" | "str")
            && (carried.is_some()
                || !matches!(
                    constraint,
                    "Hash"
                        | "Array"
                        | "Map"
                        | "List"
                        | "Bag"
                        | "Set"
                        | "Mix"
                        | "BagHash"
                        | "SetHash"
                        | "MixHash"
                        | "Seq"
                ) && !(constraint.contains('[') && is_quanthash_name(constraint))
                    && !self.is_container_subclass(constraint))
            && !new_val.is_nil()
        {
            if !self.declared_type_accepts(constraint, &new_val)? {
                return Err(self.type_check_element_failure(name, constraint, &new_val));
            }
            return self.coerced_element(constraint, new_val);
        }
        Ok(new_val)
    }

    /// `$p OP= rhs` of a variable bound to the Proxy `proxy`: FETCH, `OP`,
    /// STORE. The answer is the Proxy, FETCHed when something reads it.
    // Cost: O(1), plus the operator, the FETCH and the STORE body.
    fn compound_proxy(
        &mut self,
        proxy: Value,
        op: crate::opcode::CompoundBaseOp,
        identity: Option<crate::token_kind::MetaAssignIdentity>,
        rhs: Value,
    ) -> Result<(), RuntimeError> {
        let fetched = loan_env!(self, auto_fetch_proxy(&proxy))?;
        let fetched = seed_meta_assign_identity(fetched, identity)?;
        let new_val = self.apply_compound_base_op(op, fetched, rhs)?;
        loan_env!(self, store_proxy_lvalue(&proxy, new_val.clone()))?;
        self.stack.push(Self::stored_proxy_answer(&proxy, new_val));
        Ok(())
    }

    /// `@a[0] := Proxy.new(...); @a[0]++`: the element is the Proxy itself,
    /// which the step FETCHes and STOREs. Leaves the old value on the stack,
    /// or the new one under `return_new`.
    // Cost: O(1) plus the user's FETCH and STORE.
    fn step_proxy_element(
        &mut self,
        proxy: &Value,
        increment: bool,
        return_new: bool,
    ) -> Result<(), RuntimeError> {
        let held = loan_env!(self, auto_fetch_proxy(proxy))?;
        let old = Self::normalize_incdec_source(held);
        let new = if increment {
            self.increment_value_smart(&old)?
        } else {
            self.decrement_value_smart(&old)?
        };
        loan_env!(self, store_proxy_lvalue(proxy, new.clone()))?;
        self.stack.push(if return_new { new } else { old });
        Ok(())
    }

    /// `slot` is the compile-time-resolved local slot of the *base container*
    /// (§1.5). It disambiguates a name that occupies several `code.locals`
    /// entries — a bare block shares its enclosing frame's locals, so an inner
    /// `my $b` shadowing an outer one gets a second slot under the same name and
    /// the by-name search would find the outer.
    // Cost: O(c + n), c = nested cells of the indexed container, n = elements copied or grown by the store.
    pub(crate) fn exec_inc_dec_index_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        increment: bool,
        return_new: bool,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        // The variable's name as a `Symbol`, taken once from the chunk's
        // constant-symbol table rather than re-interned by each of the probes
        // below. `%h{$k}++` ran three separate `Symbol::intern`s of the same
        // name per increment -- the element-container read, the object-hash
        // key-type probe and the write-back's `get_mut` -- and a `Symbol::intern`
        // is a thread-local string-keyed hash lookup, so on
        // `benchmarks/word-count.raku` (whose inner loop is `%counts{$w}++`)
        // those three were 4.1% of the whole run. `const_sym` interns once per
        // constant slot for the life of the chunk.
        let name_sym = code.const_sym(name_idx);
        // Element type constraint of the variable, used to fill array holes with
        // the proper type object (`(Int)`) instead of Nil when autovivifying.
        let declared_constraint_incdec = match slot {
            Some(slot) => self.slot_type_constraint(code, slot as usize, &name, Some(name_sym)),
            None => loan_env!(self, var_type_constraint_sym(name_sym)),
        };
        let declared_type_incdec = self
            .env()
            .get_sym(name_sym)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v))
            .and_then(|info| info.declared_type);
        let _target_is_mixhash_incdec = declared_type_incdec
            .as_deref()
            .is_some_and(|t| t == "MixHash");
        let _target_is_baghash_incdec = declared_type_incdec
            .as_deref()
            .is_some_and(|t| t == "BagHash");
        let _target_is_sethash_incdec = declared_type_incdec
            .as_deref()
            .is_some_and(|t| t == "SetHash");
        if is_positional {
            self.positional_store_index_on_top(Some(&name))?;
        }
        let idx_val = self.stack.pop().unwrap_or(Value::NIL);
        // Read the base container for the `$c[i]++` / `$h<k>++` mutation. Prefer
        // this frame's live local slot under the (B) per-store env-write gate:
        // `my $bh = BagHash(...)` writes the slot but skips the env mirror, so an
        // env-first read would snapshot the `my` decl seed (Any/absent) and the
        // increment would operate on an empty base and be lost (`$bh<a>++` read
        // back as its old weight). The writeback below already refreshes the slot
        // (`update_local_if_exists`), so the slot is the authoritative half here.
        // Gate OFF (default) is byte-identical: the slot equals the env mirror, so
        // the env read is used exactly as before.
        let container = self
            .gate_local_slot_value_at(code, slot, &name)
            .or_else(|| self.get_env_with_main_alias_sym(&name, name_sym));
        // `$array<z>++`, `@a<z>++`: an Array or a List has no keys.
        if !is_positional
            && !name.starts_with('%')
            && let Some(held) = container.as_ref().map(Value::deref_container)
            && matches!(held.descalarize().view(), ValueView::Array(..))
            && let Some(refusal) = self.scalar_subscript_protocol_error(held.descalarize(), false)
        {
            return Err(refusal);
        }
        // A user QuantHash subclass instance steps the weight in its backing
        // storage (#21569).
        if !is_positional
            && let Some(inst) = container.as_ref().map(Value::deref_container)
            && matches!(inst.view(), ValueView::Instance { .. })
            && let Some(stepped) = self.try_baggy_subclass_incdec(&name, &inst, &idx_val, increment)
        {
            let (old, new_val) = stepped?;
            self.stack.push(if return_new { new_val } else { old });
            return Ok(());
        }
        if let Some(target) = &container
            && crate::vm::vm_var_deferred_token::element_wants_container(
                target,
                &idx_val,
                is_positional,
            )
        {
            self.settle_deferred_element(target, &idx_val, is_positional)?;
        }
        // A `%h`/`@a` an escaping closure captured is held in a shared
        // `ContainerCell` (ADR-0055's container lane), so every classification
        // and read below has to look THROUGH the cell -- a celled `BagHash`
        // that reads as a bare `ContainerRef` matches none of the QuantHash
        // arms, and `%h<k>++` silently did nothing. The write side is handled
        // separately, at the in-place writeback below.
        // An undefined base autovivifies into the container the subscript asks
        // for, as an element assignment already does: a `:=`-bound missing
        // element or an `is rw` routine's absent entry (`my $t := %h<a>;
        // $t[0]++`) vivifies IN that entry, and an untyped undefined scalar
        // (`my $x; $x<a>++`) takes the fresh container itself.
        // A base reached through such a location is stepped in place: the
        // variable holds the location, not the container, so the by-name
        // write-back below would have nowhere to store the element.
        if let Some(raw) = &container
            && (matches!(raw.view(), ValueView::HashEntryRef { .. })
                || matches!(raw.view(), ValueView::ContainerRef(cell)
                    if crate::value::is_container_hole(
                        &cell.lock().unwrap_or_else(|e| e.into_inner()))))
            && let vivifies = !crate::runtime::types::value_is_defined(&raw.deref_container())
            && let Some(base) = crate::vm::vm_lvalue_object_subscript::lvalue_object_step_container(
                raw,
                is_positional,
            )
        {
            // The variable is now bound to the container it vivified, as in
            // rakudo (`my $t := %h<a>; $t[0]++; $t` is `[1]`).
            if vivifies {
                let held = base.clone().itemize_for_element_store();
                self.set_env_with_main_alias(&name, held.clone());
                self.update_resolved_local(code, slot, &name, &held);
            }
            let old = match base.view() {
                ValueView::Hash(map) => map.get(&idx_val.to_string_value()).cloned(),
                ValueView::Array(items, ..) => {
                    crate::vm::vm_var_multidim_helpers::index_to_usize(&idx_val)
                        .and_then(|i| items.get(i).cloned())
                }
                _ => None,
            }
            .map(|v| v.deref_container())
            .unwrap_or(Value::NIL);
            let effective =
                Self::normalize_incdec_source(if old.is_nil() { Value::int(0) } else { old });
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            self.assign_into_computed_target(&base, &idx_val, new_val.clone())?;
            self.stack
                .push(if return_new { new_val } else { effective });
            return Ok(());
        }
        // A package stash publishes an `our` scalar as the variable's own
        // cell: `$stash<$v>++` steps the variable itself (#16920).
        if !is_positional
            && let Some(raw) = &container
            && let Some(mut cell) =
                crate::vm::vm_index_var_ref::stash_element_cell(&raw.deref_container(), &idx_val)
        {
            let old = cell.deref_container();
            let effective =
                Self::normalize_incdec_source(if old.is_nil() { Value::int(0) } else { old });
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            Value::assign_element_slot(&mut cell, new_val.clone());
            self.stack
                .push(if return_new { new_val } else { effective });
            return Ok(());
        }
        let container = match container {
            Some(raw)
                if !name.starts_with(['@', '%', '&'])
                    && declared_constraint_incdec.is_none()
                    && match raw.descalarize().view() {
                        ValueView::Nil => true,
                        ValueView::Package(p) => p == crate::sym!("Any"),
                        _ => false,
                    } =>
            {
                let fresh = Self::fresh_autoviv_container(is_positional);
                self.set_env_with_main_alias(&name, fresh.clone());
                self.update_resolved_local(code, slot, &name, &fresh);
                Some(fresh)
            }
            other => other,
        };
        let container_raw = container.clone();
        let container = container.map(|c| {
            // A scalar assignment from an aggregate preserves the shared
            // `ContainerRef` inside the Scalar wrapper.  The element logic
            // below needs the aggregate for classification and reading, so
            // unwrap that one additional Scalar layer before dereferencing the
            // shared cell.
            if let ValueView::Scalar(inner) = c.view()
                && inner.is_container_ref()
            {
                inner.deref_container()
            } else {
                c.deref_container()
            }
        });
        // A value that is one item: `$x[0]++` steps the variable, and any other
        // position is out of range.
        if is_positional
            && let Some(held) = container.as_ref().map(|c| c.descalarize().clone())
            && let step = CompoundStore::step(!return_new, increment)
            && let Some((old, new_val)) =
                self.step_one_item(code, (name_idx, slot), &held, &idx_val, step)?
        {
            self.stack.push(if return_new { new_val } else { old });
            return Ok(());
        }
        let idx_val = if is_positional {
            idx_val
        } else {
            match container.as_ref() {
                Some(target) => self.hash_key_through_str(target, idx_val)?,
                None => idx_val,
            }
        };
        // Resolve a WhateverCode / Whatever index (`@a[*-1]++`, `@a[*-2]--`)
        // against the container's length before using it as the key — otherwise
        // the raw closure stringifies to a bogus key and the increment is lost.
        let idx_val = if matches!(idx_val.view(), ValueView::Sub(_) | ValueView::Whatever) {
            self.resolve_store_index(idx_val, container.as_ref(), is_positional)
        } else {
            idx_val
        };
        // An ITEMIZED aggregate used as a HASH subscript is ONE key, not a
        // slice, and the read / assign / `:exists` / `:delete` paths all
        // normalize it to the same `Scalar` wrapper before keying
        // (`vm_var_assign_index_named.rs`, "An ITEMIZED aggregate used as a
        // HASH subscript"). The read-modify-write path skipped that
        // normalization, so an object hash keyed the entry by the raw list
        // node's per-node `.WHICH` identity while `=` keyed it by the wrapper's
        // -- `%h{$k}++` landed in a second bucket and never accumulated.
        // Positional subscripts keep their own rule (an itemized list is a
        // single NUMERIC index there), so this is gated on a hash target.
        let idx_val = if matches!(
            idx_val.view(),
            ValueView::Array(
                _,
                crate::value::ArrayKind::ItemList
                    | crate::value::ArrayKind::ItemArray
                    | crate::value::ArrayKind::ItemShaped
            )
        ) && matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Hash(_))
        ) {
            Value::scalar(idx_val)
        } else {
            idx_val
        };
        // A bare value of a List, a Map or a Range has no container to step
        // (#23183).
        if let Some(held) = container
            .as_ref()
            .and_then(|c| self.immutable_container_element(c, &idx_val, is_positional))
        {
            if held.is_proxy_value() {
                return self.step_proxy_element(&held, increment, return_new);
            }
            let op = CompoundStore::step(!return_new, increment).step_routine();
            return Err(
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                    op.unwrap_or_default(),
                    Some(&held),
                ),
            );
        }
        // An element `:=`-bound to a bare value has no container for `++` to
        // write: Raku's rw-only `postfix:<++>` candidates all reject it (#10984).
        if crate::vm::vm_var_index_tracking::element_has_no_container(container.as_ref(), &idx_val)
        {
            let is_positional = matches!(
                container.as_ref().map(Value::view),
                Some(ValueView::Array(..))
            );
            let current = container
                .as_ref()
                .and_then(|c| Self::existing_element_container(c, &idx_val, is_positional))
                .unwrap_or(Value::NIL)
                .deref_container();
            if current.is_proxy_value() {
                return self.step_proxy_element(&current, increment, return_new);
            }
            let op = CompoundStore::step(!return_new, increment).step_routine();
            return Err(
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                    op.unwrap_or_default(),
                    Some(&current),
                ),
            );
        }
        // An object that serves the subscript with its own `AT-KEY`/`AT-POS`:
        // the step is on what the accessor returned (#23408).
        if let Some(target) = container.as_ref()
            && let Some(stepped) =
                self.step_through_accessor(target, &idx_val, is_positional, increment, return_new)
        {
            let stepped = stepped?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(stepped);
            return Ok(());
        }
        // A defined value that is no aggregate: index 0 is the variable.
        if let Some(raw) = container.as_ref()
            && let step = CompoundStore::step(!return_new, increment)
            && let Some(stepped) =
                self.step_plain_value(code, (name_idx, slot), raw, &idx_val, is_positional, step)
        {
            let (old, new_val) = stepped?;
            self.stack.push(if return_new { new_val } else { old });
            return Ok(());
        }
        // A QuantHash `.values` weight cell held in a list: the step is a
        // weight change of its QuantHash (#20890).
        if let Some(cell) = crate::vm::vm_quanthash_weight_source::quanthash_weight_element(
            container.as_ref(),
            &idx_val,
        ) {
            let effective = Self::normalize_incdec_source(cell.load().deref_container());
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            let new_val = self.coerce_container_cell_store(&cell, new_val)?;
            Value::store_through_cell(&cell, &new_val);
            self.stack
                .push(if return_new { new_val } else { effective });
            return Ok(());
        }
        // QuantHash element stores are `.WHICH`-keyed (a plain hash/array keeps
        // the display-string key); the element object goes into `original_keys`
        // on the write side below.
        // `my SetHash %h` declares the elements of a plain hash.
        let plain_container = matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Hash(..) | ValueView::Array(..))
        );
        let quanthash_target = matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..))
        ) || matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Package(sym))
                if matches!(
                    sym.as_str(),
                    "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
                )
        ) || matches!(
            declared_type_incdec.as_deref(),
            Some("SetHash" | "BagHash" | "MixHash")
        ) || !plain_container
            && matches!(
                declared_constraint_incdec.as_deref(),
                Some("SetHash" | "BagHash" | "MixHash")
            );
        // An object hash (`my %h{Array:D}`, `has Bool:D %!seen{Array:D}`) is
        // `.WHICH`-keyed exactly like a QuantHash: an element `++` has to select
        // the same slot an `=` store does, and has to record the key *object* in
        // `original_keys` so `.keys`/`.kv`/`.raku` report the object rather than
        // its stringification. Keying it by the display string made `%h{$@p}++`
        // and `%h{$@p} = 1` land in two different buckets and made every
        // `.keys` read hand back a `Str`.
        // The predicate is deliberately the SAME one the element-assign path
        // uses (`vm_var_assign_index_named.rs`'s `is_object_hash`): the
        // declared key constraint of this NAME. Deriving it from the
        // container's own `key_type` instead would make `++` key by `.WHICH`
        // in contexts where `=` still keys by the display string (a hash
        // destructured into an anonymous `%a is raw` parameter, say), and the
        // two would land in different buckets.
        // A `$` alias of an object hash (`my $t := $obj.attr`) has no declared
        // constraint of its own, so there the hash's embedded key type decides
        // (the element-assign path does the same).
        let object_hash_key_type =
            self.object_hash_key_type_for_place(&name, name_sym, container.as_ref());
        let idx_val = if let Some(constraint) = object_hash_key_type.as_deref() {
            loan_env!(self, prepare_object_hash_key(constraint, idx_val))?
        } else if !is_positional
            && !quanthash_target
            && let Some(held) = container.as_ref().map(Value::deref_container)
        {
            self.hash_key_through_user_str(&held, idx_val)?
        } else {
            idx_val
        };
        // Declared *element* type of the container being subscripted, used to
        // seed an absent element for `++`/`--` (see below). The value carried by
        // the container wins over the name-keyed declaration so it also works
        // for an attribute or a parameter.
        let carried_element_type: Option<String> = container
            .as_ref()
            .filter(|c| !quanthash_target && !c.is_nil())
            .and_then(|c| self.types.container_type_metadata(c))
            .map(|info| info.value_type)
            .filter(|t| !t.is_empty() && t != "Any" && t != "Mu");
        let element_constraint_incdec: Option<String> =
            carried_element_type.clone().or_else(|| {
                if name.starts_with('@') || name.starts_with('%') {
                    declared_constraint_incdec.clone()
                } else {
                    None
                }
            });
        let wrap_element_result = |value: Value| {
            element_constraint_incdec
                .as_deref()
                .map_or(value.clone(), |constraint| {
                    crate::vm::vm_value_helpers::wrap_native_int_arithmetic_for_constraint(
                        constraint, value,
                    )
                })
        };
        let idx_val = match container.as_ref() {
            Some(quanthash) if quanthash_target => self.quanthash_subscript(quanthash, idx_val)?,
            _ => idx_val,
        };
        let (key, quanthash_elem) = if quanthash_target {
            let (k, e) = crate::runtime::utils::quanthash_elem_entry(&idx_val);
            (k, Some(e))
        } else if object_hash_key_type.is_some() {
            (self.which_key(&idx_val), None)
        } else if is_positional {
            // `@a[1.5]++` steps `@a[1]`, as `@a[1.5] += 1` does.
            let index =
                crate::vm::vm_positional_index_key::positional_index_as_int(idx_val.clone());
            // `@a[*-9]++` of a shorter array names no element.
            if let ValueView::Int(at) = index.view()
                && at < 0
                && container.as_ref().is_some_and(|held| {
                    matches!(
                        held.deref_container().descalarize().view(),
                        ValueView::Array(..)
                    )
                })
            {
                return Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(at));
            }
            (index.to_string_value(), None)
        } else {
            (idx_val.to_string_value(), None)
        };
        // `$vec[1]++` / `$vec[1]--` on an `is Array` subclass instance held in a
        // scalar: inc/dec the element inside the backing `__mutsu_array_storage`
        // in place, so the write is visible through the shared instance cell.
        // (The generic Array/Hash paths below only match plain containers, so an
        // instance would otherwise read Nil and lose the write.)
        if let Some(cont) = container.clone()
            && let ValueView::Instance { attributes, .. } = cont.view()
            && attributes.contains_key(crate::symbol::wk::array_storage())
            && let Ok(i) = key.parse::<usize>()
        {
            let storage = attributes
                .as_map()
                .get(crate::symbol::wk::array_storage())
                .cloned()
                .unwrap_or_else(|| Value::real_array(Vec::new()));
            let old = match storage.view() {
                ValueView::Array(items, ..) => items
                    .get(i)
                    .map(Value::deref_container)
                    .unwrap_or(Value::NIL),
                _ => Value::NIL,
            };
            let effective = Self::normalize_incdec_source(if old.is_nil() {
                self.var_default(&name)
                    .cloned()
                    .filter(|d| !d.is_nil())
                    .unwrap_or(Value::int(0))
            } else {
                old
            });
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            let new_val = wrap_element_result(new_val);
            attributes.with_attr_mut("__mutsu_array_storage", |st| {
                let (mut items, kind) = match st.view() {
                    ValueView::Array(items, kind) => ((**items).clone(), kind),
                    _ => (
                        crate::value::ArrayData::new(Vec::new()),
                        crate::value::ArrayKind::Array,
                    ),
                };
                let old_len = items.items().len();
                if i >= old_len {
                    // ADR-0049 slice 5: fill skipped slots with the standard
                    // `Package("Any")` gap marker instead of a raw
                    // `Value::NIL` -- `Nil` is no longer a hole sentinel,
                    // only `ArrayData::initialized` is.
                    items.resize(i + 1, Self::native_fill_for_constraint(None));
                }
                items.assign_elem_through_raw(i, new_val.clone());
                // Materialize the "all present" range before recording `i`
                // as present, so a skipped intermediate slot from the resize
                // above is correctly left OUT and reads as a gap via
                // `hole_at`.
                items
                    .initialized
                    .get_or_insert_with(|| (0..old_len).collect())
                    .insert(i);
                *st = Value::array_with_kind(crate::gc::Gc::new(items), kind);
            });
            self.stack
                .push(if return_new { new_val } else { effective });
            return Ok(());
        }
        // `$buf[i]++` / `$buf[i]--` on a Buf/Blob-shaped instance (native
        // element storage, ADR-0015 P2): inc/dec the element in place through
        // the shared storage node, mirroring the plain-assignment path in
        // `vm_var_assign_index_named.rs`. The generic Array/Hash paths below
        // only match plain containers, so a Buf instance would otherwise read
        // Nil and silently lose the write (Acme::Anguish's `$stack[$ptr]++`).
        if let Some(cont) = container.clone()
            && let ValueView::Instance {
                attributes,
                class_name,
                ..
            } = cont.view()
        {
            let cn = class_name.resolve();
            if crate::runtime::utils::is_native_elems_class(&cn)
                && crate::value::value_buf::has_buf_elems(&attributes)
            {
                let i = key
                    .parse::<usize>()
                    .map_err(|_| RuntimeError::new("Index out of range"))?;
                if crate::runtime::utils::is_blob_like_class(&cn) {
                    let Some(held) = crate::value::value_buf::buf_elem_at(&attributes, i) else {
                        return Err(crate::runtime::buf_elements::blob_out_of_range(
                            &attributes,
                            i as i64,
                        ));
                    };
                    let op = match (return_new, increment) {
                        (true, true) => "prefix:<++>",
                        (true, false) => "prefix:<-->",
                        (false, true) => "postfix:<++>",
                        (false, false) => "postfix:<-->",
                    };
                    return Err(
                        crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                            op,
                            Some(&held),
                        ),
                    );
                }
                let old =
                    crate::value::value_buf::buf_elem_at(&attributes, i).unwrap_or(Value::int(0));
                let effective = Self::normalize_incdec_source(old);
                let new_val = if increment {
                    self.increment_value_smart(&effective)?
                } else {
                    self.decrement_value_smart(&effective)?
                };
                let new_val = wrap_element_result(new_val);
                crate::vm::vm_plain_value_element_store::store_buf_elem(&attributes, i, &new_val)?;
                self.stack
                    .push(if return_new { new_val } else { effective });
                return Ok(());
            }
        }
        // `%h<a>++` where the class declares its own `AT-KEY`: Raku's postfix
        // `++` operates on the CONTAINER that `AT-KEY` hands back, so an
        // override that returns a `Proxy` (the documented QuantHash-subclass
        // idiom — see `runtime::container_element_proxy`) must have its FETCH
        // and STORE run, not be treated as an opaque value. Without this the
        // Proxy object itself was stored as the element's new weight.
        if let Some(cont) = container.clone()
            && let ValueView::Instance { class_name, .. } = cont.view()
            && self.has_user_method_including_role(class_name.as_str(), "AT-KEY")
        {
            let key_arg = Value::str(key.clone());
            let element = self.try_compiled_method_or_interpret(cont, "AT-KEY", vec![key_arg])?;
            if element.is_proxy_value() {
                let old = self.auto_fetch_proxy(&element)?;
                let effective = Self::normalize_incdec_source(old);
                let new_val = if increment {
                    self.increment_value_smart(&effective)?
                } else {
                    self.decrement_value_smart(&effective)?
                };
                self.assign_proxy_lvalue(element, new_val.clone())?;
                self.apply_pending_rw_writeback(code);
                self.stack
                    .push(if return_new { new_val } else { effective });
                return Ok(());
            }
        }
        // `$h<a>++` / `$h<a>--` on an `is Hash`/`is Map` subclass instance held
        // in a scalar: inc/dec the value at the backing `__mutsu_hash_storage`
        // key in place, mirroring the Array-storage block above.
        if let Some(cont) = container.clone()
            && let ValueView::Instance { attributes, .. } = cont.view()
            && attributes.contains_key(crate::symbol::wk::hash_storage())
        {
            let storage = attributes
                .as_map()
                .get(crate::symbol::wk::hash_storage())
                .cloned()
                .unwrap_or_else(|| Value::hash(ValueMap::default()));
            // An `is Hash[V, K]` instance files its entries by key object.
            let key_type = match storage.view() {
                ValueView::Hash(map) => map.key_type.clone(),
                _ => None,
            };
            let object_key = match key_type {
                Some(key_type) => {
                    let key = idx_val.deref_container();
                    Some(loan_env!(self, prepare_object_hash_key(&key_type, key))?)
                }
                None => None,
            };
            let key = object_key
                .as_ref()
                .map_or(key, crate::runtime::utils::value_which_key);
            let old = match storage.view() {
                ValueView::Hash(map) => map
                    .get(&key)
                    .cloned()
                    .map(hash_element_value_for_incdec)
                    .unwrap_or(Value::NIL),
                _ => Value::NIL,
            };
            let effective = Self::normalize_incdec_source(if old.is_nil() {
                self.var_default(&name)
                    .cloned()
                    .filter(|d| !d.is_nil())
                    .unwrap_or(Value::int(0))
            } else {
                old
            });
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            let new_val = wrap_element_result(new_val);
            if let Some(object_key) = object_key {
                let args = [object_key, new_val.clone()];
                if let Some(stored) =
                    self.try_hash_storage_delegate_mut(&name, &cont, "ASSIGN-KEY", &args)
                {
                    stored?;
                }
            } else {
                attributes.with_attr_mut("__mutsu_hash_storage", |st| {
                    st.with_hash_mut(|gc| {
                        crate::value::gc_data_mut(gc).insert(key.clone(), new_val.clone());
                    });
                });
            }
            self.stack
                .push(if return_new { new_val } else { effective });
            return Ok(());
        }
        // `$c[0]++` / `$c<a>++` on a Capture: when the element is a shared
        // `ContainerRef` cell (built from `\($a)` / `\(:$a)`), increment *through*
        // the cell so the original variable observes the change. The generic
        // Hash/Array path below does not understand Captures.
        if let Some(ValueView::Capture { positional, named }) = container.as_ref().map(Value::view)
        {
            let elem = if let Ok(i) = key.parse::<usize>() {
                positional.get(i).cloned()
            } else {
                named.get(&key).cloned()
            };
            if let Some(elem_val) = elem
                && let ValueView::ContainerRef(arc) = elem_val.view()
            {
                let inner = arc.load();
                let effective = Self::normalize_incdec_source(inner);
                let new_val = if increment {
                    self.increment_value_smart(&effective)?
                } else {
                    self.decrement_value_smart(&effective)?
                };
                let new_val =
                    if let Some(constraint) = crate::value::lookup_container_constraint(&arc) {
                        crate::vm::vm_value_helpers::wrap_native_int_arithmetic_for_constraint(
                            &constraint,
                            new_val,
                        )
                    } else {
                        wrap_element_result(new_val)
                    };
                let new_val = self.coerce_container_cell_store(&arc, new_val)?;
                arc.lock().unwrap().clone_from(&new_val);
                self.stack
                    .push(if return_new { new_val } else { effective });
                return Ok(());
            }
        }
        // `$n[0]++` / `$h<k>++` where `$n`/`$h` is itself a shared `ContainerRef`
        // cell (a scalar-bound container param, `my $s = @a`, etc.): increment the
        // element *through* the cell so the caller's container observes it. The
        // generic Array/Hash read/writeback paths below only match plain
        // containers, so a `ContainerRef` would otherwise read `Nil` and discard
        // the write (unlike `$n[0] = …` / `$n[0] += …`, which descend the cell).
        // `$n[0]++` / `$h<k>++` where the variable resolves to a raw `ContainerRef`
        // cell (a positional scalar-bound container param, `my $s := @a`, etc.):
        // increment the element *through* the cell so the caller observes it. The
        // generic Array/Hash read/writeback paths below match plain containers
        // only, so a raw cell would read `Nil` and discard the write. (Named
        // params resolve to a deref'd-but-Arc-shared plain container instead, which
        // the strong_count>1 in-place writeback below handles.)
        if let Some(ValueView::ContainerRef(arc)) = container_raw.as_ref().map(Value::view)
            // A celled QuantHash falls through to the generic path instead: its
            // RO check, `original_keys` bookkeeping and SetHash Bool result all
            // live there, and the writeback below reaches into the cell.
            && matches!(
                container.as_ref().map(Value::view),
                Some(ValueView::Hash(..) | ValueView::Array(..))
            )
        {
            // A scalar `=` share has its own cell around an itemized word for
            // the aggregate cell. Element mutation targets the aggregate,
            // unlike whole-scalar RMW, which targets the outer cell.
            // ADR-0068: the read below walks, and the write further down
            // restructures, a container every thread sharing this cell reaches.
            // Keyed on the outermost cell like every other store route, taken
            // before any cell's own `Mutex<Value>`, and held around the read and
            // the write separately -- never across the `++` itself, which can
            // run user code (#11701).
            let root_cell_addr = crate::gc::Gc::as_ptr(&*arc) as usize;
            let read_guard =
                crate::value::container_lock::ContainerStructGuard::acquire(root_cell_addr);
            let mut arc = arc.clone();
            loop {
                let held = arc.load();
                match held.view() {
                    ValueView::ContainerRef(next) => arc = next.clone(),
                    _ => break,
                }
            }
            let inner = arc.load();
            let current = match inner.view() {
                ValueView::Hash(h) => h
                    .get(&key)
                    .cloned()
                    .map(hash_element_value_for_incdec)
                    .unwrap_or(Value::NIL),
                ValueView::Array(arr, ..) => key
                    .parse::<usize>()
                    .ok()
                    .and_then(|i| arr.get(i).cloned().map(|value| value.deref_container()))
                    .unwrap_or(Value::NIL),
                _ => Value::NIL,
            };
            drop(read_guard);
            if current.is_proxy_value() {
                return self.step_proxy_element(&current, increment, return_new);
            }
            let effective = Self::normalize_incdec_source(if current.is_nil() {
                Self::value_carried_default(&inner)
                    .or_else(|| self.var_default(&name).cloned())
                    .filter(|d| !d.is_nil())
                    .unwrap_or(Value::int(0))
            } else {
                current
            });
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            let new_val = wrap_element_result(new_val);
            // The celled container is the variable's own, so its element
            // constraint holds here exactly as on the uncelled path below
            // (#9488: `my Y @x` captured by `throws-like { @x[0]++ }`).
            let new_val = self.checked_incdec_element(
                &name,
                declared_constraint_incdec.as_deref(),
                carried_element_type.as_deref(),
                container.as_ref(),
                new_val,
            )?;
            let mut updated = inner;
            let _write_guard =
                crate::value::container_lock::ContainerStructGuard::acquire(root_cell_addr);
            // Container identity (§3): write through the shared backing node.
            if updated
                .with_hash_mut(|h| {
                    let data = crate::value::gc_data_mut(h);
                    // Object hash: remember the key object under its `.WHICH`
                    // store key, as the uncelled writeback does, so a celled
                    // `%h{1}++` still reports an `Int` key from `.keys`.
                    if object_hash_key_type.is_some() {
                        data.original_keys
                            .get_or_insert_with(ValueMap::default)
                            .insert(
                                key.clone(),
                                crate::vm::vm_var_assign_index_named::object_hash_key_value(
                                    &idx_val,
                                ),
                            );
                    }
                    Value::hash_insert_through(&mut data.map, key.clone(), new_val.clone());
                })
                .is_none()
                && let Some(arr_result) =
                    updated.with_array_mut(|arr, _kind| -> Result<(), RuntimeError> {
                        if let Ok(i) = key.parse::<usize>() {
                            let data = crate::value::gc_data_mut(arr);
                            let old_len = data.items().len();
                            // ADR-0049 slice 5: fill skipped slots with the
                            // element type's gap marker (`(Int)` for a
                            // `my Int @a` an escaping closure captured, the
                            // same fill the uncelled path uses -- #9488)
                            // instead of a raw `Value::NIL` -- `Nil` is no
                            // longer a hole sentinel, only
                            // `ArrayData::initialized` is.
                            let fill = data.gap_fill(Self::native_fill_for_constraint(
                                element_constraint_incdec.as_deref(),
                            ));
                            Self::autoviv_grow(data, i + 1, fill)?;
                            data.assign_elem_through_raw(i, new_val.clone());
                            // Materialize the "all present" range before
                            // recording `i` as present, so a skipped
                            // intermediate slot from the resize above is
                            // correctly left OUT and reads as a gap via
                            // `hole_at`.
                            data.initialized
                                .get_or_insert_with(|| (0..old_len).collect())
                                .insert(i);
                        }
                        Ok(())
                    })
            {
                arr_result?;
            }
            arc.store(updated);
            self.stack
                .push(if return_new { new_val } else { effective });
            return Ok(());
        }
        // ADR-0068: the read walks the same aliased node the write below
        // restructures (an attribute `%!h{$k}++` in a method another thread runs
        // too), so it holds the same stripe the write takes -- else a concurrent
        // rehash frees the table under `get` (#18667). Released before the `++`,
        // which can run user code. A no-op until a mutator thread exists.
        let read_struct_guard = if crate::value::container_lock::multi_mutator_threads_live() {
            let (_, _, read_key_cell) = self.incdec_index_cells(code, slot, &name, name_sym);
            match (&read_key_cell, container.as_ref()) {
                (Some(c), _) => crate::value::container_lock::ContainerStructGuard::acquire(
                    crate::gc::Gc::as_ptr(c) as usize,
                ),
                (None, Some(v)) => {
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, v)
                }
                (None, None) => None,
            }
        } else {
            None
        };
        let current = if let Some(container_value) = container.as_ref() {
            match container_value.view() {
                ValueView::Hash(h) => h
                    .get(&key)
                    .cloned()
                    .map(hash_element_value_for_incdec)
                    .unwrap_or(Value::NIL),
                ValueView::Array(arr, ..) => {
                    if let Ok(i) = key.parse::<usize>() {
                        arr.get(i)
                            .cloned()
                            .map(|value| value.deref_container())
                            .unwrap_or(Value::NIL)
                    } else {
                        Value::NIL
                    }
                }
                ValueView::Mix(mix, _) => mix.get(&key).map_or(Value::int(0), |w| {
                    crate::vm::vm_var_delete_ops::mix_weight_as_value(w.clone())
                }),
                ValueView::Set(set, _) => {
                    if set.contains(&key) {
                        Value::TRUE
                    } else {
                        Value::FALSE
                    }
                }
                ValueView::Bag(bag, _) => {
                    Value::from_bigint(bag.get(&key).cloned().unwrap_or_default())
                }
                _ => Value::NIL,
            }
        } else {
            Value::NIL
        };
        drop(read_struct_guard);
        if current.is_proxy_value() {
            return self.step_proxy_element(&current, increment, return_new);
        }
        // A SetHash element is Bool-valued: `$sh<k>++` sets the key present and
        // `$sh<k>--` removes it, and the op evaluates to a Bool (the OLD value for
        // postfix, the NEW value for prefix) — not the numeric 0/1 the generic
        // increment would produce.
        let target_is_set = matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Set(..))
        ) || matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Package(sym)) if sym.as_str() == "SetHash"
        ) || declared_type_incdec.as_deref() == Some("SetHash")
            || !plain_container && declared_constraint_incdec.as_deref() == Some("SetHash");
        let (effective, new_val) = if target_is_set {
            let old_present = matches!(current.view(), ValueView::Bool(true));
            (Value::truth(old_present), Value::truth(increment))
        } else {
            let effective = if current.is_nil() {
                // Check if the container has an `is default(...)` value;
                // e.g. `my @a is default(42); @a[0]++` should increment 42.
                // Prefer the value-carried default (HashData/ArrayData) so it
                // works when the container arrived via a parameter (whose name
                // does not resolve through the by-name `var_default`).
                let def = container
                    .as_ref()
                    .and_then(Self::value_carried_default)
                    .or_else(|| self.var_default(&name).cloned());
                match def {
                    Some(d) if !d.is_nil() => d,
                    // No `is default`: an absent element starts from its
                    // container's declared *element* type's zero, the same way
                    // `normalize_incdec_source_with_type` seeds a scalar. A
                    // `Bool`-valued hash/array increments to `True`, so seeding
                    // it with `Int` 0 both produced the wrong value and failed
                    // the element type check (`my Bool:D %h; %h<a>++`).
                    _ => match element_constraint_incdec.as_deref() {
                        Some(c) => crate::vm::vm_value_helpers::incdec_seed_for_constraint(c),
                        None => Value::int(0),
                    },
                }
            } else {
                current
            };
            let effective = Self::normalize_incdec_source(effective);
            let new_val = if increment {
                self.increment_value_smart(&effective)?
            } else {
                self.decrement_value_smart(&effective)?
            };
            (effective, wrap_element_result(new_val))
        };
        // A Bag/BagHash holds non-negative integer counts: decrementing a weight
        // below 0 clamps the *returned* (and stored) value to 0 (the element is
        // then removed), so `--$bh<k>` on an absent key returns 0, not -1. Mix
        // weights are unbounded and keep their negative value.
        let target_is_bag = matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Bag(..))
        ) || matches!(
            container.as_ref().map(Value::view),
            Some(ValueView::Package(sym)) if sym.as_str() == "BagHash"
        ) || declared_type_incdec.as_deref() == Some("BagHash")
            || !plain_container && declared_constraint_incdec.as_deref() == Some("BagHash");
        let new_val = if target_is_bag {
            match new_val.view() {
                ValueView::Int(n) if n < 0 => Value::int(0),
                _ => new_val,
            }
        } else {
            new_val
        };
        let new_val = self.checked_incdec_element(
            &name,
            declared_constraint_incdec.as_deref(),
            carried_element_type.as_deref(),
            container.as_ref(),
            new_val,
        )?;
        // Modify the container in-place in the env to preserve Arc sharing
        // (e.g. when two variables reference the same array via Arc).
        // First try to modify via env_mut().get_mut() to avoid clone.
        //
        // (B) per-store env-write gate: `my $bh = BagHash(...)` writes this frame's
        // local slot but skips the env mirror, so `env.get_mut(name)` would be a
        // stale `Any`/absent — the in-place `$bh<a>++` would land in env (or not at
        // all) and the slot's live container would never see the bump. Mutate the
        // slot's container directly under the gate; the slot is the authoritative
        // half (and its backing node is shared, so this is still in-place). Gate
        // OFF (default) uses `env.get_mut` exactly as before (byte-identical).
        let (gate_slot, cell, key_cell) = self.incdec_index_cells(code, slot, &name, name_sym);
        let _cell_struct_guard = key_cell.as_ref().and_then(|c| {
            crate::value::container_lock::ContainerStructGuard::acquire(
                crate::gc::Gc::as_ptr(c) as usize
            )
        });
        let mut cell_guard = cell
            .as_ref()
            .map(|c| c.lock().unwrap_or_else(|e| e.into_inner()));
        let modified_in_place = if let Some(container_value) = match &mut cell_guard {
            Some(guard) => Some(&mut **guard),
            None => match gate_slot {
                Some(s) => self.locals.get_mut(s),
                // A module routine's own `our %h` is the package mirror the
                // read above resolved (`get_env_with_main_alias_sym`), not the
                // env key, which belongs to the loading scope.
                None if self.our_package_container_key(&name).is_some() => {
                    self.our_package_container_mut(&name)
                }
                None => self.env_mut().get_mut_sym(name_sym),
            },
        } {
            // ADR-0068, uncelled root: see `_cell_struct_guard`.
            let _node_struct_guard = if key_cell.is_none() {
                crate::value::container_lock::ContainerStructGuard::acquire_for(
                    None,
                    container_value,
                )
            } else {
                None
            };
            if let Some(done) = container_value.with_hash_mut(|h| {
                // Mirror the array arm below: when the hash Arc is shared
                // (strong_count > 1) via a scalar-bound `ContainerRef` cell
                // (`sub f($h){ $h<k>++ }` / `my $s = %h; $s<k>++`), mutate it
                // in place so the caller observes the change. `Arc::make_mut`
                // would COW-detach and silently drop the write (the array
                // path already special-cased this; the hash path did not).
                // Container identity (§3): no sigil carve-out — a shared hash
                // mutates through the backing node for every holder.
                let use_inplace = crate::gc::Gc::strong_count_of(h) > 1;
                let data: &mut crate::value::HashData = if use_inplace {
                    // SAFETY: aliased in-place mutation of a shared hash
                    // (strong_count > 1, the shared-cell case); mirrors the
                    // array arm's `gc_contents_mut` usage.
                    unsafe { crate::value::gc_contents_mut(h) }
                } else {
                    crate::gc::Gc::make_mut(h)
                };
                // Object hash: remember the key object under its `.WHICH` store
                // key so `.keys`/`.kv`/`.raku` recover it (`typed_key`).
                if object_hash_key_type.is_some() {
                    // Record the key DE-ITEMIZED, exactly as the element-assign
                    // path does (`Self::object_hash_key_value`): the `Scalar`
                    // wrapper above is transport for the subscript, not part of
                    // the key rakudo hands back from `.keys` / `.kv` / `.raku`.
                    data.original_keys
                        .get_or_insert_with(ValueMap::default)
                        .insert(
                            key.clone(),
                            crate::vm::vm_var_assign_index_named::object_hash_key_value(&idx_val),
                        );
                }
                Value::hash_insert_through(&mut data.map, key.clone(), new_val.clone());
                true
            }) {
                done
            } else if let Some(res) =
                container_value.with_array_mut(|arr, _| -> Result<bool, RuntimeError> {
                    if let Ok(i) = key.parse::<usize>() {
                        // Container identity (§3): no sigil carve-out — a
                        // shared array mutates through the backing node for
                        // every holder, matching index assignment.
                        let use_inplace = crate::gc::Gc::strong_count(arr) > 1;
                        let a: &mut crate::value::ArrayData = if use_inplace {
                            // SAFETY: aliased in-place mutation of a shared array
                            // (strong_count > 1, the case that needs the shared
                            // write); see `gc_contents_mut`.
                            unsafe { crate::value::gc_contents_mut(arr) }
                        } else {
                            crate::gc::Gc::make_mut(arr)
                        };
                        // Fill holes with the element type's type object for a
                        // typed array (e.g. `my Int @a; @a[4]++` leaves `(Int)`
                        // placeholders), or 0/0.0/"" for native arrays.
                        let fill = a.gap_fill(Self::native_fill_for_constraint(
                            element_constraint_incdec.as_deref(),
                        ));
                        // Record the write before growing, so only the grown
                        // gaps read as holes (`store_element`'s rule).
                        a.mark_initialized(i);
                        Self::autoviv_grow(a, i + 1, fill)?;
                        a.assign_elem_through_raw(i, new_val.clone());
                        Ok(true)
                    } else {
                        Ok(false)
                    }
                })
            {
                res?
            } else if let Some(res) =
                container_value.with_mix_mut(|mix, is_mutable| -> Result<bool, RuntimeError> {
                    if !*is_mutable {
                        return Err(RuntimeError::assignment_ro(Some("Mix")));
                    }
                    let weight = Self::mix_assignment_weight(&new_val)?;
                    // Container identity (§3): write through a shared node.
                    let m = crate::value::gc_data_mut(mix);
                    if new_val.truthy() {
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                m.original_keys.get_or_insert_with(Default::default),
                                &key,
                                el,
                            );
                        }
                        m.insert(key.clone(), weight);
                    } else {
                        m.remove(&key);
                        if let Some(ok) = m.original_keys.as_mut() {
                            ok.remove(&key);
                        }
                    }
                    Ok(true)
                })
            {
                res?
            } else if let Some(res) =
                container_value.with_set_mut(|set, is_mutable| -> Result<bool, RuntimeError> {
                    if !*is_mutable {
                        return Err(RuntimeError::assignment_ro(Some("Set")));
                    }
                    // Container identity (§3): write through a shared node.
                    let s = crate::value::gc_data_mut(set);
                    if new_val.truthy() {
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                s.original_keys.get_or_insert_with(Default::default),
                                &key,
                                el,
                            );
                        }
                        s.insert(key.clone());
                    } else {
                        s.remove(&key);
                        if let Some(ok) = s.original_keys.as_mut() {
                            ok.remove(&key);
                        }
                    }
                    Ok(true)
                })
            {
                res?
            } else if let Some(res) =
                container_value.with_bag_mut(|bag, is_mutable| -> Result<bool, RuntimeError> {
                    if !*is_mutable {
                        return Err(RuntimeError::assignment_ro(Some("Bag")));
                    }
                    // Container identity (§3): write through a shared node.
                    let b = crate::value::gc_data_mut(bag);
                    let n = match new_val.view() {
                        ValueView::Int(i) => num_bigint::BigInt::from(i),
                        ValueView::BigInt(big) => (**big).clone(),
                        _ => num_bigint::BigInt::from(0),
                    };
                    if num_traits::Signed::is_positive(&n) {
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                b.original_keys.get_or_insert_with(Default::default),
                                &key,
                                el,
                            );
                        }
                        b.insert(key.clone(), n);
                    } else {
                        b.remove(&key);
                        if let Some(ok) = b.original_keys.as_mut() {
                            ok.remove(&key);
                        }
                    }
                    Ok(true)
                })
            {
                res?
            } else if let ValueView::Package(sym) = container_value.view() {
                // Autovivify typed variables: `my MixHash $mh; $mh<key>++`
                let type_name = sym.resolve();
                match type_name.as_str() {
                    "MixHash" => {
                        let mut weights = std::collections::HashMap::new();
                        let mut originals = ValueMap::default();
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                &key,
                                el,
                            );
                        }
                        let weight = Self::mix_assignment_weight(&new_val)?;
                        if new_val.truthy() {
                            weights.insert(key.clone(), weight);
                        }
                        *container_value = Value::mix_hash_with_original_keys(weights, originals);
                        true
                    }
                    "BagHash" => {
                        let mut counts = std::collections::HashMap::new();
                        let mut originals = ValueMap::default();
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                &key,
                                el,
                            );
                        }
                        if let ValueView::Int(n) = new_val.view()
                            && n > 0
                        {
                            counts.insert(key.clone(), n);
                        }
                        *container_value = Value::bag_hash_typed(counts, originals);
                        true
                    }
                    "SetHash" => {
                        let mut items = std::collections::HashSet::new();
                        let mut originals = ValueMap::default();
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                &key,
                                el,
                            );
                        }
                        if new_val.truthy() {
                            items.insert(key.clone());
                        }
                        *container_value = Value::set_hash_typed(items, originals);
                        true
                    }
                    _ => false,
                }
            } else {
                false
            }
        } else {
            false
        };
        if modified_in_place {
            // Update local slot to match the modified env value. Under the gate the
            // mutation already landed in the slot (above), and `env` is the stale
            // half, so pulling env->slot here would clobber the live slot — skip it.
            if gate_slot.is_none()
                && let Some(val) = self.env().get_sym(name_sym).cloned()
            {
                self.update_resolved_local(code, slot, &name, &val);
            }
            // Inside a critical section, propagate the whole mutated aggregate to
            // the shared store: the COW element write above landed only in this
            // thread's local env (an `@`/`%` name COW-detaches, dropping the
            // shared Arc link), so the next lock holder must re-read it on entry.
            self.writeback_critical_var(&name);
        } else {
            // Autovivify typed containers for inc/dec on undefined variables
            let constraint = declared_constraint_incdec.clone();
            let effective_type = declared_type_incdec.as_deref().or(constraint.as_deref());
            if let Some(type_name) = effective_type
                && matches!(type_name, "MixHash" | "BagHash" | "SetHash")
            {
                let new_container = match type_name {
                    "MixHash" => {
                        let mut weights = std::collections::HashMap::new();
                        let mut originals = ValueMap::default();
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                &key,
                                el,
                            );
                        }
                        let weight = Self::mix_assignment_weight(&new_val)?;
                        if new_val.truthy() {
                            weights.insert(key.clone(), weight);
                        }
                        Value::mix_hash_with_original_keys(weights, originals)
                    }
                    "BagHash" => {
                        let mut counts = std::collections::HashMap::new();
                        let mut originals = ValueMap::default();
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                &key,
                                el,
                            );
                        }
                        if let ValueView::Int(n) = new_val.view()
                            && n > 0
                        {
                            counts.insert(key.clone(), n);
                        }
                        Value::bag_hash_typed(counts, originals)
                    }
                    "SetHash" => {
                        let mut items = std::collections::HashSet::new();
                        let mut originals = ValueMap::default();
                        if let Some(el) = &quanthash_elem {
                            crate::runtime::utils::record_quanthash_original(
                                &mut originals,
                                &key,
                                el,
                            );
                        }
                        if new_val.truthy() {
                            items.insert(key.clone());
                        }
                        Value::set_hash_typed(items, originals)
                    }
                    _ => unreachable!(),
                };
                // Under the gate, write the autovivified container straight to the
                // slot (the authoritative half); env stays suppressed. Otherwise
                // insert into env and mirror to the slot as before.
                if let Some(s) = gate_slot {
                    self.locals[s] = new_container;
                } else {
                    self.env_mut().insert(name.clone(), new_container);
                    if let Some(val) = self.env().get(&name).cloned() {
                        self.update_resolved_local(code, slot, &name, &val);
                    }
                }
            }
        }
        if return_new {
            self.stack.push(new_val);
        } else {
            self.stack.push(effective);
        }
        Ok(())
    }
}

/// Read a Hash element as a value for an increment/decrement operation.
/// Boolean values in ordinary Hash storage carry a Scalar marker for
/// `.raku`, but the RMW operation must dispatch on the contained Bool.
fn hash_element_value_for_incdec(value: Value) -> Value {
    let value = value.deref_container();
    if matches!(value.view(), ValueView::Scalar(_)) {
        value.deitemize_element()
    } else {
        value
    }
}
