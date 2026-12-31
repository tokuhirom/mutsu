//! Atomic scalar-variable operations for the `⚛`-operators (`⚛=`/`⚛+=`/`⚛++`/
//! `--⚛`): name canonicalization, the shared-store value-key machinery, and the
//! fetch/store/add/inc/dec primitives. Compare-and-swap lives in
//! `builtins_atomic_cas` (vars/array elements) and `builtins_atomic_shared`
//! (shared-container helpers + multidim/hash CAS).

use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueView;
use std::sync::atomic::{AtomicU64, Ordering};

pub(super) static ATOMIC_VAR_KEY_COUNTER: AtomicU64 = AtomicU64::new(1);

fn is_user_visible_atomic_name(name: &str) -> bool {
    name != "_"
        && name != "@_"
        && name != "?LINE"
        && !name.starts_with("__mutsu_")
        && !name.starts_with('&')
}

/// Whether an atomic target name spells an attribute (`!head`, `.count`): the
/// twigil, then an identifier start. The same shape `self_attr_cell_target`
/// accepts.
// Cost: O(1).
fn is_attribute_spelling(name: &str) -> bool {
    name.strip_prefix('!')
        .or_else(|| name.strip_prefix('.'))
        .and_then(|bare| bare.chars().next())
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

impl Interpreter {
    /// VM-native dispatch for the atomic var/element RMW markers (`__mutsu_atomic_*`
    /// / `__mutsu_cas_*`) the parser emits for the `⚛`-operators (`⚛=`/`⚛+=`/`⚛++`/
    /// `--⚛`/`cas`). These reached the interpreter only through the generic
    /// `call_function` name-match fallback; the `builtin_atomic_*` / `builtin_cas_*`
    /// impls already own the VM-shared `shared_vars` store and the per-attribute
    /// cell-CAS state, so the VM dispatches them directly here without the
    /// `call_function` round-trip (§D state ownership — byte-identical, the
    /// `call_function` arms call these exact impls on the same `self`). Returns
    /// `None` for every other name so the caller falls through to the rest of native
    /// dispatch.
    pub(crate) fn try_native_atomic_function(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let r = match name {
            "__mutsu_atomic_fetch_var" => self.builtin_atomic_fetch_var(args),
            "__mutsu_atomic_store_var" => self.builtin_atomic_store_var(args),
            "__mutsu_atomic_int_target" => self.builtin_atomic_int_target(args),
            "__mutsu_atomic_narrow_target" => self.builtin_atomic_narrow_target(args),
            "__mutsu_atomic_add_var" => self.builtin_atomic_sum_var(args, atomic_sum),
            // `cas($x, * + n)`: an add that, unlike `⚛+=`, takes any scalar.
            "__mutsu_cas_add_var" => self.builtin_atomic_add_var(args),
            "__mutsu_atomic_fetch_add_var" => self.builtin_atomic_fetch_add_var(args),
            "__mutsu_atomic_post_inc_var" => self.builtin_atomic_post_inc_var(args),
            "__mutsu_atomic_pre_inc_var" => self.builtin_atomic_pre_inc_var(args),
            "__mutsu_atomic_post_dec_var" => self.builtin_atomic_post_dec_var(args),
            "__mutsu_atomic_pre_dec_var" => self.builtin_atomic_pre_dec_var(args),
            "__mutsu_cas_var" => self.builtin_cas_var(args),
            "__mutsu_atomic_elem" => self.builtin_atomic_elem(args),
            "__mutsu_cas_array_elem" => self.builtin_cas_array_elem(args.to_vec()),
            "__mutsu_cas_attr" => self.builtin_cas_attr(args.to_vec()),
            "__mutsu_cas_array_elem_code" => self.builtin_cas_array_elem_code(args.to_vec()),
            "__mutsu_cas_array_multidim_code" => {
                self.builtin_cas_array_multidim_code(args.to_vec())
            }
            "__mutsu_cas_array_multidim" => self.builtin_cas_array_multidim(args.to_vec()),
            "__mutsu_cas_hash_elem" => self.builtin_cas_hash_elem(args.to_vec()),
            _ => return None,
        };
        Some(r)
    }

    /// The name an atomic helper's target is known by: `raw_name` itself when
    /// it is bound in the frame env or spells an attribute, else the user
    /// variable whose value is identical to `target_value` (an alias).
    ///
    /// An attribute spelling (`!head`, `.count`) names the invocant's
    /// attribute cell (`self_attr_cell_target`), never a lexical, so it skips
    /// the alias search: the search walked the whole env on every `cas
    /// $!attr` / `$!n⚛++` (#11482), and could have answered with an unrelated
    /// lexical that happened to hold the same object.
    // Cost: O(1) for a bound name or an attribute spelling; O(e) otherwise,
    // e = entries in the frame env.
    pub(super) fn canonical_atomic_var_name(
        &self,
        raw_name: &str,
        target_value: Option<&Value>,
    ) -> String {
        if is_attribute_spelling(raw_name) {
            return raw_name.to_string();
        }
        if is_user_visible_atomic_name(raw_name) && self.env.contains_key(raw_name) {
            return raw_name.to_string();
        }

        let current = target_value
            .cloned()
            .or_else(|| self.env.get(raw_name).cloned());
        if let Some(current) = current {
            for (key, value) in &self.env {
                let key_s = key.resolve();
                if !is_user_visible_atomic_name(&key_s) {
                    continue;
                }
                if crate::runtime::values_identical(value, &current) {
                    return key_s;
                }
            }
        }
        raw_name.to_string()
    }

    /// The variable an atomic scalar helper targets: its canonical name and, when
    /// the compiler resolved the call site to one of the running frame's own
    /// slots (`Compiler::emit_atomic_target`), that slot (#12006).
    ///
    /// A name alone cannot tell an inner `my atomicint $y` from the outer `$y`
    /// it shadows; the slot can, so it travels with the name as a `VarRef` tag.
    /// A plain string argument (a helper called from anywhere else) has no slot
    /// and keeps the by-name lookup.
    // Cost: O(e), e = the size of the frame env when the name is not in it
    // (`canonical_atomic_var_name`'s alias search), O(1) otherwise.
    pub(super) fn atomic_target_arg(&self, arg: &Value) -> (String, Option<u32>) {
        match arg.as_varref() {
            Some((name, inner, _)) => {
                let slot = arg.varref_slot().filter(|slot| *slot != u32::MAX);
                (
                    self.canonical_atomic_var_name(name.as_str(), Some(inner)),
                    slot,
                )
            }
            None => (
                self.canonical_atomic_var_name(&arg.to_string_value(), Some(arg)),
                None,
            ),
        }
    }

    /// [`Self::atomic_target_arg`] of a helper's first argument.
    pub(super) fn atomic_var_name_arg(
        &self,
        args: &[Value],
    ) -> Result<(String, Option<u32>), RuntimeError> {
        let Some(target) = args.first() else {
            return Err(RuntimeError::new(
                "atomic variable operation requires variable name",
            ));
        };
        Ok(self.atomic_target_arg(target))
    }



    pub(super) fn atomic_assign_coerced_value(
        &mut self,
        name: &str,
        mut value: Value,
    ) -> Result<Value, RuntimeError> {
        let name_sym = Symbol::intern(name);
        self.check_readonly_for_modify_sym(name, name_sym)?;
        self.refuse_narrow_attribute(name)?;
        if let Some(stored) = self.atomic_attr_store_value(name, &value) {
            return stored;
        }
        if let Some(constraint_value) = self
            .running_baked_scalar_type(name)
            .map(Value::str)
            .or_else(|| self.var_type_constraint_value_sym(name_sym))
            && !name.starts_with('%')
            && !name.starts_with('@')
            && let Some(constraint) = constraint_value.as_str()
        {
            // An `atomicint` / `int` / `Int` target given an Int is the
            // common case of every `cas` / `⚛=` loop: nothing to check or
            // coerce (a boxed Int is a native-range i64), so the general
            // type check is skipped (#12120).
            let plain_int_store = matches!(value.view(), ValueView::Int(_))
                && matches!(constraint, "atomicint" | "int" | "Int");
            if !plain_int_store {
                if value.is_nil() {
                    value = self.atomic_nil_store_value(name, constraint)?;
                } else if !self.declared_type_accepts(constraint, &value)? {
                    return Err(self.type_check_assignment_failure(name, constraint, &value));
                }
                // A coercion type checks the value; the store keeps it as it is.
                if !matches!(value.view(), ValueView::Nil | ValueView::Package(_))
                    && self.types.coercion_of(constraint).is_none()
                {
                    value = self.try_coerce_value_for_constraint(constraint, value)?;
                }
            }
        }
        if value.is_nil() && !name.starts_with(['@', '%', '&']) {
            value = self.atomic_nil_store_value(name, "Any")?;
        }
        // The target is a `$` scalar container, so an aggregate is itemized
        // on the way in, as a plain `=` store does (`atomic-assign($x, %h);
        // $x.raku` is `${...}`).
        if !name.starts_with(['@', '%']) {
            value = Self::itemize_scalar_store(name, value);
        }
        Ok(value)
    }



    /// Resolve (creating if needed) the `__mutsu_atomic_value::N` slot that backs
    /// the legacy name-keyed atomic lane for `name`.
    ///
    /// ADR-0062. Two properties are load-bearing and were both absent before:
    ///
    /// 1. **The root store is the sole authority for the mapping.** The frame's
    ///    `env` copy is a mirror, never consulted first: `reset_atomic_var_key`
    ///    retires a mapping in the store but can only reach the `env` of the
    ///    thread that ran the assignment, so trusting the mirror hands another
    ///    thread a retired slot that nothing writes any more.
    /// 2. **A new generation is anchored to the published value, not to `env`.**
    ///    See [`published_atomic_seed`](crate::runtime::thread_sharing::ThreadSharing::published_atomic_seed).
    pub(super) fn atomic_value_key_for_name(&mut self, name: &str) -> String {
        self.mark_atomic_var_seen(name);
        let name_key = atomic_shared_name_key(name);
        // ADR-0010: atomics are process-wide shared state -> the root lineage.
        let atomic_root = self.threads.shared_vars.root_store();
        // Fast path: the mapping already exists. A read lock keeps a plain read
        // of an atomic-touched variable (`exec_get_local_op_inner` ->
        // `builtin_atomic_fetch_var`) off the writer lock.
        let existing = atomic_root
            .own_map()
            .read()
            .unwrap()
            .get(&name_key)
            .and_then(|v| match v.view() {
                ValueView::Str(vk) => Some(vk.to_string()),
                _ => None,
            });
        if let Some(existing) = existing {
            self.env.insert(name_key, Value::str(existing.clone()));
            return existing;
        }
        // Creating a new generation of the lane: take the anchor value before
        // locking (see `published_atomic_seed`).
        let seed = self.threads.published_atomic_seed(name);
        let value_key = {
            let mut shared = atomic_root.own_map().write().unwrap();
            if let Some(existing) = shared.get(&name_key).and_then(|v| v.as_str()) {
                existing.to_string()
            } else {
                let id = ATOMIC_VAR_KEY_COUNTER.fetch_add(1, Ordering::Relaxed);
                let value_key = atomic_shared_value_key(id);
                shared.insert(name_key.clone(), Value::str(value_key.clone()));
                if let Some(seed) = seed {
                    shared.insert(value_key.clone(), seed);
                }
                value_key
            }
        };
        self.env.insert(name_key, Value::str(value_key.clone()));
        value_key
    }

    pub(super) fn atomic_current_value(
        &self,
        shared: &rustc_hash::FxHashMap<String, Value>,
        name: &str,
        value_key: &str,
    ) -> Value {
        let current = shared
            .get(value_key)
            .cloned()
            .or_else(|| self.env.get(name).cloned())
            .unwrap_or(Value::NIL);
        if let Some(constraint) = self.var_type_constraint(name) {
            let is_untyped_placeholder = matches!(current.view(), ValueView::Nil)
                || matches!(current.view(), ValueView::Package(sym) if sym.as_str() == "Any");
            if is_untyped_placeholder {
                return Value::package(Symbol::intern(&constraint));
            }
        }
        current
    }


    pub(crate) fn builtin_atomic_fetch_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (name, slot) = self.atomic_var_name_arg(args)?;
        self.atomic_fetch_named(&name, slot)
    }

    /// `__mutsu_atomic_fetch_var` for a plain read of the local at `slot`
    /// (`GetLocal`): the read knows its binding, so a same-named shadow elsewhere
    /// in the frame cannot answer for it (#12006).
    // Cost: as `builtin_atomic_fetch_var`.
    pub(crate) fn atomic_fetch_local(
        &mut self,
        name: &str,
        slot: u32,
    ) -> Result<Value, RuntimeError> {
        if is_user_visible_atomic_name(name) && self.env.contains_key(name) {
            return self.atomic_fetch_named(name, Some(slot));
        }
        let target = Value::str(name.to_string());
        let name = self.canonical_atomic_var_name(name, Some(&target));
        self.atomic_fetch_named(&name, Some(slot))
    }

    // Cost: as `builtin_atomic_fetch_var`.
    fn atomic_fetch_named(&mut self, name: &str, slot: Option<u32>) -> Result<Value, RuntimeError> {
        // Phase 3 cell-CAS: attribute targets read the receiver's shared cell.
        if let Some((attrs, key)) = self.self_attr_cell_target(name) {
            self.refuse_narrow_attribute(name)?;
            let val = attrs.as_map().get(key).cloned().unwrap_or(Value::NIL);
            return Ok(val);
        }
        // A binding that already lives in a shared cell reads through it — see
        // `atomic_cell_update`.
        self.refuse_native_element(name, slot, "an atomic load")?;
        if let Some(cell) = self.atomic_value_cell(name, slot) {
            let guard = cell.lock().unwrap_or_else(|e| e.into_inner());
            return Ok(guard.clone());
        }
        let value_key = self.atomic_value_key_for_name(name);
        // ADR-0010: atomics are process-wide shared state -> the root lineage.
        let atomic_root = self.threads.shared_vars.root_store();
        let shared = atomic_root.own_map().read().unwrap();
        Ok(self.atomic_current_value(&shared, name, &value_key))
    }

    pub(super) fn builtin_atomic_store_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new(
                "atomic store requires variable name and value",
            ));
        }
        let (name, slot) = self.atomic_target_arg(&args[0]);
        self.refuse_native_element(&name, slot, "an atomic store")?;
        let is_attribute = self.self_attr_cell_target(&name).is_some();
        let cell = if is_attribute {
            None
        } else {
            self.atomic_value_cell(&name, slot)
        };
        let value = match &cell {
            Some(cell) => {
                self.check_readonly_for_modify(&name)?;
                self.atomic_target_store_value(&name, slot, cell, args[1].clone())?
            }
            None => self.atomic_assign_coerced_value(&name, args[1].clone())?,
        };
        // Phase 3 cell-CAS: attribute targets store into the receiver's cell.
        if let Some((attrs, key)) = self.self_attr_cell_target(&name) {
            attrs.insert(key, value.clone());
            self.env.insert(name, value.clone());
            return Ok(value);
        }
        // Store through the cell, never over it: `env` holds the `ContainerRef`
        // itself, so writing the plain value under `name` would replace the
        // binding's container and disconnect every other alias.
        if let Some(cell) = cell {
            let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
            *guard = value.clone();
            return Ok(value);
        }
        let value_key = self.atomic_value_key_for_name(&name);
        self.env.insert(name.clone(), value.clone());
        self.threads
            .shared_vars
            .root_store()
            .own_map()
            .write()
            .unwrap()
            .insert(value_key.clone(), value.clone());
        if let Ok(mut dirty) = self.threads.shared_vars_dirty.write() {
            dirty.insert(value_key);
            dirty.insert(name);
        }
        Ok(value)
    }

    /// `cas $x, * + n`, which takes any scalar and widens as an addition does.
    // Cost: as `builtin_atomic_sum_var`.
    pub(super) fn builtin_atomic_add_var(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_atomic_sum_var(args, crate::builtins::arith_add)
    }

    /// `⚛+=`, with `sum` adding the operand to what the variable holds.
    // Cost: as `atomic_scalar_cell`, plus `sum`.
    pub(super) fn builtin_atomic_sum_var(
        &mut self,
        args: &[Value],
        sum: fn(Value, Value) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new(
                "atomic add requires variable name and increment value",
            ));
        }
        let (name, slot) = self.atomic_target_arg(&args[0]);
        let delta = args[1].clone();
        self.check_readonly_for_modify(&name)?;
        // Phase 3 cell-CAS: attribute targets RMW the receiver's shared cell.
        if let Some((attrs, key)) = self.self_attr_cell_target(&name) {
            let (_, next) = attrs.fetch_update(key, |cur| {
                let base = match cur.view() {
                    ValueView::Nil | ValueView::Package(_) => Value::int(0),
                    _ => cur.clone(),
                };
                sum(base, delta.clone())
            })?;
            self.env.insert(name, next.clone());
            return Ok(next);
        }
        if let Some(cell) = self.atomic_value_cell(&name, slot) {
            if cell.load().is_proxy_value() {
                return Err(super::builtins_atomic_cas::proxy_load_refusal());
            }
            let (_, next) = atomic_cell_update(&cell, |cur| {
                sum(cur, delta.clone())
            })?;
            return Ok(next);
        }
        let value_key = self.atomic_value_key_for_name(&name);
        // ADR-0010: atomics are process-wide shared state -> the root lineage.
        let atomic_root = self.threads.shared_vars.root_store();
        let mut shared = atomic_root.own_map().write().unwrap();
        let current = self.atomic_current_value(&shared, &name, &value_key);
        if current.is_proxy_value() {
            return Err(super::builtins_atomic_cas::proxy_load_refusal());
        }
        let next = sum(current, delta)?;
        self.env.insert(name.clone(), next.clone());
        shared.insert(value_key.clone(), next.clone());
        drop(shared);
        if let Ok(mut dirty) = self.threads.shared_vars_dirty.write() {
            dirty.insert(value_key);
            dirty.insert(name);
        }
        Ok(next)
    }

    /// Like `builtin_atomic_add_var` but returns the OLD value (before adding).
    pub(super) fn builtin_atomic_fetch_add_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new(
                "atomic-fetch-add requires variable name and increment value",
            ));
        }
        let (name, slot) = self.atomic_target_arg(&args[0]);
        let delta = args[1].clone();
        self.check_readonly_for_modify(&name)?;
        // Phase 3 cell-CAS: attribute targets RMW the receiver's shared cell.
        if let Some((attrs, key)) = self.self_attr_cell_target(&name) {
            let (old, next) = attrs.fetch_update(key, |cur| {
                let base = match cur.view() {
                    ValueView::Nil | ValueView::Package(_) => Value::int(0),
                    _ => cur.clone(),
                };
                atomic_sum(base, delta.clone())
            })?;
            self.env.insert(name, next);
            return Ok(old);
        }
        if let Some(cell) = self.atomic_value_cell(&name, slot) {
            let (old, _) = atomic_cell_update(&cell, |cur| {
                atomic_sum(cur, delta.clone())
            })?;
            return Ok(old);
        }
        let value_key = self.atomic_value_key_for_name(&name);
        // ADR-0010: atomics are process-wide shared state -> the root lineage.
        let atomic_root = self.threads.shared_vars.root_store();
        let mut shared = atomic_root.own_map().write().unwrap();
        let current = self.atomic_current_value(&shared, &name, &value_key);
        let next = atomic_sum(current.clone(), delta)?;
        self.env.insert(name.clone(), next.clone());
        shared.insert(value_key.clone(), next);
        drop(shared);
        if let Ok(mut dirty) = self.threads.shared_vars_dirty.write() {
            dirty.insert(value_key);
            dirty.insert(name);
        }
        Ok(current)
    }

    pub(super) fn builtin_atomic_update_unit(
        &mut self,
        args: &[Value],
        delta: i64,
        return_old: bool,
    ) -> Result<Value, RuntimeError> {
        let (name, slot) = self.atomic_var_name_arg(args)?;
        self.check_readonly_for_modify(&name)?;
        // Phase 3 cell-CAS: instance attribute variables (private `!attr` or
        // public `.attr`) read-modify-write the receiver's shared attribute
        // cell under its write lock — atomic across every alias and thread.
        if name.starts_with('!') || name.starts_with('.') {
            if let Some((attrs, key)) = self.self_attr_cell_target(&name) {
                let (old, next) = attrs.fetch_update(key, |cur| {
                    let base = match cur.view() {
                        ValueView::Nil | ValueView::Package(_) => Value::int(0),
                        _ => cur.clone(),
                    };
                    atomic_sum(base, Value::int(delta))
                })?;
                let old = if matches!(old.view(), ValueView::Nil | ValueView::Package(_)) {
                    Value::int(0)
                } else {
                    old
                };
                self.env.insert(name, next.clone());
                return if return_old { Ok(old) } else { Ok(next) };
            }
            // Fallback for non-instance context: use env directly
            let current = self.env.get(&name).cloned().unwrap_or(Value::int(0));
            let next = atomic_sum(current.clone(), Value::int(delta))?;
            self.env.insert(name, next.clone());
            return if return_old { Ok(current) } else { Ok(next) };
        }
        if let Some(cell) = self.atomic_value_cell(&name, slot) {
            let (current, next) = atomic_cell_update(&cell, |cur| {
                atomic_sum(cur, Value::int(delta))
            })?;
            return if return_old { Ok(current) } else { Ok(next) };
        }
        let value_key = self.atomic_value_key_for_name(&name);
        // ADR-0010: atomics are process-wide shared state -> the root lineage.
        let atomic_root = self.threads.shared_vars.root_store();
        let mut shared = atomic_root.own_map().write().unwrap();
        let current = self.atomic_current_value(&shared, &name, &value_key);
        let next = atomic_sum(current.clone(), Value::int(delta))?;
        self.env.insert(name.clone(), next.clone());
        shared.insert(value_key.clone(), next.clone());
        drop(shared);
        if let Ok(mut dirty) = self.threads.shared_vars_dirty.write() {
            dirty.insert(value_key);
            dirty.insert(name);
        }
        if return_old { Ok(current) } else { Ok(next) }
    }

    pub(super) fn builtin_atomic_post_inc_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.builtin_atomic_update_unit(args, 1, true)
    }

    pub(super) fn builtin_atomic_pre_inc_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.builtin_atomic_update_unit(args, 1, false)
    }

    pub(super) fn builtin_atomic_post_dec_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.builtin_atomic_update_unit(args, -1, true)
    }

    pub(super) fn builtin_atomic_pre_dec_var(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.builtin_atomic_update_unit(args, -1, false)
    }
}

pub(super) fn atomic_shared_value_key(id: u64) -> String {
    MetaNs::AtomicValue.key_for_id(id)
}

pub(super) fn atomic_shared_name_key(name: &str) -> String {
    MetaNs::AtomicName.owned_key_for_str(name)
}

/// Read-modify-write an atomic scalar that lives in a shared `ContainerRef`
/// cell, returning `(old, new)`.
///
/// The cell IS the atomic primitive: its mutex serializes the RMW, and every
/// alias of the binding — a sibling closure, a spawned thread's clone — holds
/// the same cell, so no `shared_vars` side channel is involved. Crucially,
/// the cell also gives the atomic **binding identity**: the legacy lane is
/// keyed by the variable's bare NAME in a process-global store, so an
/// unrelated `my $i` anywhere else in the program reset the counter (see
/// `reset_atomic_var_key_decl`). A cell cannot collide.
fn atomic_cell_update(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    f: impl FnOnce(Value) -> Result<Value, RuntimeError>,
) -> Result<(Value, Value), RuntimeError> {
    let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
    let current = match guard.view() {
        ValueView::Nil | ValueView::Package(_) => Value::int(0),
        _ => guard.clone(),
    };
    let next = f(current.clone())?;
    *guard = next.clone();
    Ok((current, next))
}

/// How often an update starts over because the variable changed meanwhile.
const UPDATE_ATTEMPTS: u32 = 1000;

/// The end of attempt `attempt` (from 0) at an update of `cell` that ran the
/// program's code outside the lock: store `new`, or answer what the cell holds
/// now when another thread changed it since `current` was read.
///
/// That code can also write the variable itself. Rakudo stores the result over
/// such a write, so a program without threads never starts over, and one with
/// threads, where the writer is not known, does so a limited number of times.
// Cost: O(1), plus the comparison of two strings or big numbers.
pub(crate) fn finish_update(
    sharing: &crate::runtime::thread_sharing::ThreadSharing,
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    (current, new): (&Value, &Value),
    attempt: u32,
) -> Result<(), Value> {
    let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
    // `current` is alive, so equal words are the same value.
    if !sharing.shared_vars_active
        || attempt >= UPDATE_ATTEMPTS
        || guard.nanbox_bits() == current.nanbox_bits()
        || cas_retry_matches(current, &guard)
    {
        *guard = new.clone();
        return Ok(());
    }
    Err(guard.clone())
}

/// The sum an integer atomic stores: its targets are native integers, which
/// wrap around.
// Cost: O(1) for two machine integers, else as an addition.
pub(super) fn atomic_sum(current: Value, delta: Value) -> Result<Value, RuntimeError> {
    match (current.as_int(), delta.as_int()) {
        (Some(current), Some(delta)) => Ok(Value::int(current.wrapping_add(delta))),
        _ => crate::builtins::arith_add(current, delta),
    }
}

/// Whether a container that holds `held` still holds what the caller of a `cas`
/// saw there: the same object, or an equal value. Either may come wrapped in a
/// container of its own (a variable bound to an element, a value taken from
/// another variable); the values decide.
// Cost: O(1), plus the comparison of two strings or big numbers.
pub(crate) fn cas_retry_matches(held: &Value, seen: &Value) -> bool {
    if held.nanbox_bits() == seen.nanbox_bits() {
        return true;
    }
    let (held, seen) = (held.descalarize(), seen.descalarize());
    match (held.view(), seen.view()) {
        (ValueView::Instance { id: a, .. }, ValueView::Instance { id: b, .. }) => a == b,
        (ValueView::Array(a, ..), ValueView::Array(b, ..)) => crate::gc::Gc::ptr_eq(&a, &b),
        (ValueView::Hash(a), ValueView::Hash(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        (ValueView::Seq(a), ValueView::Seq(b)) => a.is_same_object(&b),
        (ValueView::Slip(a), ValueView::Slip(b)) => a.same_storage(&b),
        // `5e0 == 5`, but a variable that holds the one does not hold the
        // other. The reverse matches: a native variable takes what was seen as
        // its integer, and nothing here tells whether the container is native.
        _ if seen.as_int().is_some() && held.as_int().is_none() => false,
        _ => held == seen,
    }
}

impl crate::runtime::thread_sharing::ThreadSharing {
    /// The process-global *published* value of `name`, if there is one — the
    /// value [`sync_shared_vars_to_env`](Interpreter::sync_shared_vars_to_env)
    /// would itself hand a thread reconciling this name.
    ///
    /// ADR-0062: this, not the calling frame's `env`, is what a **newly created**
    /// generation of the legacy atomic lane anchors to. `env` is a private
    /// snapshot taken when the thread was cloned; the store's entry is the last
    /// value any thread explicitly published. Seeding a process-wide atomic from
    /// a private snapshot is what let a stale-spawned thread publish an
    /// arbitrarily old value as authoritative.
    ///
    /// The gate is the one `set_shared_var_sym` and the blanket reconcile
    /// already use to decide whether the store speaks for a name: **dirty** —
    /// `spawn_clone`'s spawn-time seeding deliberately does *not* mark a
    /// key dirty, so an entry that is merely seeded carries no more
    /// information than the thread's own `env` and must not displace it. Only
    /// an explicit `set_shared_var` write marks the name dirty, and that is
    /// precisely "some thread published a value here".
    ///
    /// Read with no `shared_vars` lock held: `SharedStore::get` walks the
    /// lineage chain and would re-enter the root lock the caller is about to
    /// take.
    fn published_atomic_seed(&self, name: &str) -> Option<Value> {
        if !self.shared_vars_active {
            return None;
        }
        if !self.is_shared_var_dirty(name) {
            return None;
        }
        self.shared_vars.get(name)
    }
}
