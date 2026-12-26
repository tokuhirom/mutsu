//! Storing into a scalar of a caller's frame: `$CALLER::x = v`,
//! `CALLERS::<$x> = v` (#23397).

use super::*;
use crate::symbol::Symbol;

/// A variable of a caller's frame or of a scope around one, named by a stash
/// and a key: `CALLER::OUTER::` and `@x`.
struct CallerScopeKey {
    /// `CALLER::`/`CALLERS::` parts the stash starts with.
    depth: usize,
    /// It starts with `CALLERS::`.
    any_caller: bool,
    /// What follows them: nothing, or `OUTER::`, `UNIT::`, ...
    scope: String,
    /// `@`, `%`, or nothing for a scalar.
    sigil: &'static str,
    bare: String,
}

impl CallerScopeKey {
    // Cost: O(l), l = the length of the names.
    fn parse(stash: &str, key: &str) -> Option<Self> {
        let mut scope = stash;
        let mut depth = 0;
        while let Some(inner) = scope
            .strip_prefix("CALLER::")
            .or_else(|| scope.strip_prefix("CALLERS::"))
        {
            scope = inner;
            depth += 1;
        }
        let sigil = match key.as_bytes().first()? {
            b'$' => "",
            b'@' => "@",
            b'%' => "%",
            _ => return None,
        };
        let known = matches!(scope, "" | "MY::" | "LEXICAL::" | "OUTERS::" | "UNIT::")
            || scope.replace("OUTER::", "").is_empty();
        (depth > 0 && known && key.len() > 1).then(|| Self {
            depth,
            any_caller: stash.starts_with("CALLERS::"),
            scope: scope.to_string(),
            sigil,
            bare: key[1..].to_string(),
        })
    }
}

fn nil_store_error() -> RuntimeError {
    RuntimeError::new("Cannot modify an immutable Nil value")
}

impl Interpreter {
    /// `CALLER::OUTER::<$x> = v`, `CALLERS::{$k} = v` (#23434): `args` are the
    /// pseudo-package as written, the key, the value, and whether the store
    /// was a `:=`. The value of the store is the variable's.
    // Cost: O(d + t), d = scopes around the caller's frame, t = the frame's
    // tiers, plus the store.
    pub(super) fn builtin_caller_stash_store(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let [stash, key, value, binds] = args else {
            return Err(RuntimeError::new(
                "__mutsu_caller_stash_store expects a stash, a key, a value and a flag",
            ));
        };
        if binds.truthy() {
            return Err(RuntimeError::new(
                "This case of binding is not yet implemented",
            ));
        }
        let stash = stash.to_string_value();
        let Some(target) = CallerScopeKey::parse(&stash, &key.to_string_value()) else {
            return Err(nil_store_error());
        };
        let CallerScopeKey {
            depth,
            any_caller,
            sigil,
            bare,
            ..
        } = &target;
        if sigil.is_empty() && target.scope.is_empty() {
            if *any_caller {
                self.set_callers_var(bare, *depth, value.clone())?;
            } else {
                self.set_caller_var(bare, *depth, value.clone())?;
            }
            return Ok(value.clone());
        }
        let Some(frame) = self.callframe_stack.len().checked_sub(*depth) else {
            return Err(nil_store_error());
        };
        if sigil.is_empty()
            && matches!(target.scope.as_str(), "MY::" | "LEXICAL::")
            && self.frame_declares(frame, bare)
        {
            self.store_caller_frame_var(frame, bare, value.clone())?;
            return Ok(value.clone());
        }
        let container = self.caller_scope_container(&target)?;
        if container.is_nil() {
            return Err(nil_store_error());
        }
        if !sigil.is_empty() {
            let aggregate = container.into_deref();
            return Ok(self
                .store_into_aggregate_lvalue(&aggregate, value.clone())?
                .unwrap_or(aggregate));
        }
        if let Some(stored) = self.assign_lvalue_container(&container, value.clone()) {
            stored?;
            return Ok(value.clone());
        }
        self.set_caller_lexical_var(bare, *depth, value.clone())?;
        Ok(value.clone())
    }

    /// What the scope `target` names holds under its key: the variable's
    /// container where the scope keeps one, `Nil` when it has no such variable.
    // Cost: O(d + t), d = scopes around the caller's frame, t = its tiers.
    fn caller_scope_container(&self, target: &CallerScopeKey) -> Result<Value, RuntimeError> {
        let CallerScopeKey {
            depth,
            any_caller,
            scope,
            sigil,
            bare,
        } = target;
        let name = format!("{sigil}{bare}");
        if scope.is_empty() {
            return if *any_caller {
                self.get_callers_var(&name, *depth, false)
            } else {
                self.get_caller_var(&name, *depth)
            };
        }
        let chain = match scope.as_str() {
            "MY::" | "LEXICAL::" => {
                let own = self
                    .callframe_stack
                    .len()
                    .checked_sub(*depth)
                    .and_then(|frame| {
                        self.callframe_stack[frame]
                            .env
                            .get_sym_in_frame(Symbol::intern(&name))
                    });
                if let Some(own) = own {
                    return Ok(own.clone());
                }
                if scope == "MY::" {
                    return Ok(Value::NIL);
                }
                "OUTERS::"
            }
            chain => chain,
        };
        Ok(self
            .caller_lexical_chain_var(&format!("{sigil}{chain}{bare}"), *depth)
            .unwrap_or(Value::NIL))
    }

    /// The variable `CALLER::{$k}` and the like read when the key, known only
    /// now, spells one. `None` for another key, another stash, and the stashes
    /// that hold a frame's whole pad.
    // Cost: as `caller_scope_container`.
    pub(crate) fn caller_stash_entry(
        &self,
        stash: &str,
        key: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        let target = CallerScopeKey::parse(stash, key)?;
        if matches!(target.scope.as_str(), "LEXICAL::" | "UNIT::") {
            return None;
        }
        Some(self.caller_scope_container(&target))
    }

    /// `__mutsu_caller_entry(stash, key)`: what `CALLER::{key}` names, as the
    /// container it is where the key spells a scalar of that frame (#23955).
    // Cost: as `caller_scope_container`, plus `caller_var_cell`.
    pub(super) fn builtin_caller_entry(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [stash, key] = args else {
            return Ok(Value::NIL);
        };
        let Some(target) = CallerScopeKey::parse(&stash.to_string_value(), &key.to_string_value())
        else {
            return Ok(Value::NIL);
        };
        let found = self.caller_scope_container(&target)?;
        if !target.scope.is_empty()
            || !target.sigil.is_empty()
            || found.is_nil()
            || crate::value::failure_class::is_failure_value(&found)
        {
            return Ok(found);
        }
        let outward = target.any_caller
            && (target.bare.starts_with('*')
                || crate::parser::current_language_version_starts_with("6.e"));
        Ok(self
            .caller_var_cell(&target.bare, target.depth, outward)
            .unwrap_or_else(|| found.into_deref()))
    }

    /// `MY::{$k} := v` for a key the scope does not declare.
    // Cost: O(l), l = the length of the key.
    pub(super) fn builtin_no_such_lexical(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let key = args.first().map(Value::to_string_value).unwrap_or_default();
        Err(RuntimeError::new(format!(
            "Lexical with name '{key}' does not exist in this frame"
        )))
    }

    /// `CALLERS::<$x> = v`: the variable [`Self::get_callers_var`] reads. A `*`
    /// name is searched in every caller from `depth` out; any other is one the
    /// frame at `depth` sees, its own or one of the scopes around it. A name
    /// none of them has reads `Nil`, which holds no container.
    // Cost: O(c * t), c = caller frames walked, t = each frame's tiers.
    pub(crate) fn set_callers_var(
        &mut self,
        name: &str,
        depth: usize,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let missing = nil_store_error;
        let frames = self.callframe_stack.len();
        if depth == 0 || depth > frames {
            return Err(missing());
        }
        if name == "_" && depth == 1 {
            self.write_caller_topic(value);
            return Ok(());
        }
        let outward =
            name.starts_with('*') || crate::parser::current_language_version_starts_with("6.e");
        let last = if outward { frames } else { depth };
        for depth in depth..=last {
            let index = frames - depth;
            if self.frame_declares(index, name) {
                if outward && !self.is_var_dynamic_in(&self.callframe_stack[index].env, name) {
                    return Err(crate::runtime::utils::caller_not_dynamic_error(name));
                }
                return self.store_caller_frame_var(index, name, value);
            }
        }
        // A lexical of a scope around the frame.
        if !outward && let Some(held) = self.callframe_stack[frames - depth].env.get(name).cloned() {
            if let Some(stored) = held
                .is_container_ref()
                .then(|| self.assign_lvalue_container(&held, value.clone()))
                .flatten()
            {
                return stored.map(|_| ());
            }
            let value = self.checked_for_frame_type(frames - depth, name, value)?;
            return self.set_caller_lexical_var(name, depth, value);
        }
        Err(missing())
    }

    /// Whether the frame `depth` callers up has a variable `name` in sight. A
    /// frame that left no caller entry (an inlined call) is taken to have it.
    // Cost: O(t + l), t = the frame's tiers, l = its locals.
    pub(super) fn caller_frame_sees(&self, depth: usize, name: &str) -> bool {
        self.env.contains_key(name)
            || self
                .callframe_stack
                .len()
                .checked_sub(depth)
                .is_none_or(|index| {
                    self.callframe_stack[index].env.contains_key(name)
                        || self.frame_declares(index, name)
                })
    }

    /// Whether the frame the caller entry at `index` stands for has `name` as a
    /// variable of its own.
    // Cost: O(t + l), t = the frame's tiers, l = its locals.
    fn frame_declares(&self, index: usize, name: &str) -> bool {
        let entry = &self.callframe_stack[index];
        entry.env.get_sym_in_frame(Symbol::intern(name)).is_some()
            || self
                .calling_frame_local_names(entry)
                .is_some_and(|locals| locals.iter().any(|sym| sym.with_str(|s| s == name)))
    }

    /// Store `value` into the scalar `name` of the frame the caller entry at
    /// `index` stands for, checked against the type it was declared with.
    ///
    /// The frame's slot is written here and now, so a same-named variable of
    /// the running routine neither receives the value nor hides it.
    // Cost: O(t), t = the frame's tiers, plus the type check.
    pub(super) fn store_caller_frame_var(
        &mut self,
        index: usize,
        name: &str,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let sym = Symbol::intern(name);
        let value = self.checked_for_frame_type(index, name, value)?;
        let own_name = self.running_frame_declares(sym);
        let stored_in_slot = self.store_calling_slot(index, sym, &value);
        self.callframe_stack[index].env.insert_sym(sym, value.clone());
        // The running routine sees the caller's variable by name unless it has
        // one of its own.
        if !own_name && self.env.contains_key(name) {
            self.env.insert(name.to_string(), value);
        }
        if !stored_in_slot {
            // The owning slot is refreshed from `env` when control returns to
            // the frame that holds it (`apply_pending_caller_var_writeback`).
            self.record_caller_var_writeback(name);
        }
        Ok(())
    }

    /// `value` as the scalar `name` seen from the frame at `index` holds it:
    /// coerced to the type it was declared with, or refused.
    // Cost: O(t), t = the frame's tiers, plus the type check.
    fn checked_for_frame_type(
        &mut self,
        index: usize,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(constraint) = self.frame_type_constraint(index, Symbol::intern(name)) else {
            return Ok(value);
        };
        let value = self.try_coerce_value_for_constraint(&constraint, value)?;
        if value.is_nil() || self.declared_type_accepts(&constraint, &value)? {
            return Ok(value);
        }
        let symbol = format!("${name}");
        Err(self.typecheck_assignment_failure(&constraint, &value, Some(&symbol)))
    }

    /// The type the frame at `index` declared `name` with.
    // Cost: O(1) when no variable of that name is typed; else O(d), d = the
    // frame's env tiers.
    fn frame_type_constraint(&self, index: usize, name: Symbol) -> Option<String> {
        if !runtime_var_meta::env_type_constraint_seen_for(name) {
            return None;
        }
        let record = self.callframe_stack[index]
            .env
            .get_through_callers(runtime_var_meta::type_meta_key_for_sym(name).as_str())?;
        match runtime_var_meta::type_record_constraint(record)?.view() {
            ValueView::Str(constraint) => Some(constraint.as_str().to_owned()),
            _ => None,
        }
    }

    /// Whether the running code has a slot of its own for `name`.
    // Cost: O(1).
    pub(crate) fn running_frame_declares(&self, name: Symbol) -> bool {
        if self.current_code == 0 {
            return false;
        }
        // SAFETY: `current_code` is the address of the `CompiledCode` being
        // executed, which is alive while one of its ops runs.
        let code = unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) };
        !code.local_slots_of(name).is_empty()
    }

    /// The one slot the calling frame of the entry at `index` keeps `name` in,
    /// from the start of the slot stack. `None` when the frame's code was not
    /// recorded or the name does not settle one slot.
    // Cost: O(1).
    fn calling_slot(&self, index: usize, name: Symbol) -> Option<usize> {
        let (code_addr, base) = self.callframe_stack[index].flushed_frame?;
        if code_addr == 0 {
            return None;
        }
        // SAFETY: as in `calling_frame_local_names`: the frame waits for the
        // call the entry records, so its code is alive.
        let code = unsafe { &*(code_addr as *const crate::opcode::CompiledCode) };
        let &[slot] = code.local_slots_of(name) else {
            return None;
        };
        let slot = base + slot as usize;
        self.locals.absolute_slot(slot).is_some().then_some(slot)
    }

    /// Give the env the calling frame of the entry at `index` gets back on
    /// return `value` for `name`, where it has a plain value for it.
    // Cost: O(c), c = live call frames.
    fn refresh_calling_env(&mut self, index: usize, name: Symbol, value: &Value) {
        let Some((code_addr, base)) = self.callframe_stack[index].flushed_frame else {
            return;
        };
        let saved = self.call_frames.iter_mut().rev().find(|frame| {
            frame.caller_code == code_addr
                && frame
                    .saved_locals_base
                    .as_ref()
                    .is_some_and(|saved| saved.base() == base)
        });
        if let Some(frame) = saved
            && let Some(held) = frame.saved_env.get_sym(name)
            && !matches!(held.view(), ValueView::ContainerRef(_))
        {
            frame.saved_env.insert_sym(name, value.clone());
        }
    }

    /// Write `value` into the slot the calling frame of the entry at `index`
    /// keeps `name` in, and into the env that frame gets back on return.
    /// `false` when it has no such slot ([`Self::calling_slot`]).
    // Cost: O(c), c = live call frames.
    fn store_calling_slot(&mut self, index: usize, name: Symbol, value: &Value) -> bool {
        let Some(slot) = self.calling_slot(index, name) else {
            return false;
        };
        let Some(current) = self.locals.absolute_slot(slot) else {
            return false;
        };
        match current.view() {
            ValueView::ContainerRef(cell) => {
                cell.store(value.clone());
            }
            ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => return false,
            _ => *self.locals.absolute_slot_mut(slot) = value.clone(),
        }
        self.refresh_calling_env(index, name, value);
        true
    }

    /// The caller's frame that has the scalar `name`: the entry of the frame
    /// at `depth`, or with `outward` of the nearest one from there.
    // Cost: O(s), s = caller frames searched.
    fn frame_with_var(&self, name: Symbol, depth: usize, outward: bool) -> Option<usize> {
        let nearest = self.callframe_stack.len().checked_sub(depth)?;
        let has = |index: &usize| {
            self.callframe_stack
                .get(*index)
                .is_some_and(|entry| entry.env.get_sym_in_frame(name).is_some())
                && !name.with_str(|name| self.eval_unit_lacks_name(*index, name))
        };
        if outward {
            (0..=nearest).rev().find(has)
        } else {
            Some(nearest).filter(has)
        }
    }

    /// The container of the scalar `name` of a caller's frame, shared from now
    /// on by that frame and whoever binds it: `my $q := CALLER::<$x>`. `None`
    /// when no such frame has the variable, or it holds no plain value.
    // Cost: O(s + c), s = caller frames searched, c = live call frames.
    pub(crate) fn caller_var_cell(
        &mut self,
        name: &str,
        depth: usize,
        outward: bool,
    ) -> Option<Value> {
        if depth == 0
            || matches!(name, "_" | "/" | "!")
            || name.starts_with(['@', '%', '&'])
            || crate::qualified::is_qualified_str(name)
        {
            return None;
        }
        let sym = Symbol::intern(name);
        let index = self.frame_with_var(sym, depth, outward)?;
        let slot = self.calling_slot(index, sym);
        let held = slot
            .and_then(|slot| self.locals.absolute_slot(slot))
            .or_else(|| self.callframe_stack[index].env.get_sym_in_frame(sym))?
            .clone();
        match held.view() {
            // A variable that was rebound names its container through a cell
            // of its own; a bind takes the container.
            ValueView::ContainerRef(outer) => {
                return Some(match Self::binding_cell_of(&held) {
                    Some(_) => outer
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .clone(),
                    None => held.clone(),
                });
            }
            ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => return Some(held),
            _ => {}
        }
        let constraint = self.frame_type_constraint(index, sym);
        let cell = held.into_container_ref();
        if let ValueView::ContainerRef(inner) = cell.view() {
            self.seed_container_cell_constraint(&inner, name, constraint);
        }
        self.rebind_frame_var(index, slot, name, &cell);
        Some(cell)
    }

    /// Make `binding` what the scalar `name` of the frame of the entry at
    /// `index` is bound to; `slot` is its [`Self::calling_slot`].
    // Cost: O(c), c = live call frames.
    fn rebind_frame_var(&mut self, index: usize, slot: Option<usize>, name: &str, binding: &Value) {
        let sym = Symbol::intern(name);
        self.callframe_stack[index]
            .env
            .insert_sym(sym, binding.clone());
        self.refresh_calling_env(index, sym, binding);
        if let Some(slot) = slot {
            *self.locals.absolute_slot_mut(slot) = binding.clone();
        } else if !self.running_frame_declares(sym) {
            self.env.insert_sym(sym, binding.clone());
            self.record_caller_var_writeback(name);
        }
    }

    /// Bind the scalar `name` of the nearest caller's frame that has it to
    /// `binding`. `false` when none has.
    // Cost: O(s + c), s = caller frames searched, c = live call frames.
    pub(crate) fn bind_nearest_caller_var(&mut self, name: &str, binding: &Value) -> bool {
        let sym = Symbol::intern(name);
        let Some(index) = self.frame_with_var(sym, 1, true) else {
            return false;
        };
        let slot = self.calling_slot(index, sym);
        self.rebind_frame_var(index, slot, name, binding);
        true
    }
}
