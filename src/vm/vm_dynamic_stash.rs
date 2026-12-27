//! `DYNAMIC::<key>`: a name looked up through the dynamic scope (#13590,
//! ADR-12529 §2.1).
//!
//! Rakudo resolves a `DYNAMIC::` key by walking the dynamic scope frame by
//! frame, the running frame first, and looking the key up exactly as spelled
//! in each frame's own lexical pad. That holds for a name with a `*` and, from
//! 6.e on, for any name; up to 6.d a plain `$x` is looked up in the scopes
//! around the code and never gets here (`ast::plain_dynamic_names`,
//! `compiler/dynamic_key_choice.rs`, #24404). A frame's own `my $*d` shadows a caller's from the
//! frame's entry on (its pad entry exists before the declaration runs), and a
//! process-level dynamic such as `$*OUT`, which lives in no pad, is not found.
//!
//! A mutsu frame keeps its lexicals in two places: the slots its code
//! declares (`CompiledCode::locals`) and its env tiers. Each `VmCallFrame`
//! records its caller's code (`caller_code`) next to the caller's slot region
//! and env, so the walk reads every frame the same way the running one is
//! read. A call path that pushes no `VmCallFrame` (a light call) leaves its
//! frame out of the walk; its names are still in the env tiers of the frame
//! the walk reaches next.

use super::*;
use crate::value::ValueMap;

/// `CompiledCode` methods kept beside their callers: `CompiledCode` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait CompiledCodeVmDynamicStashExt: Sized {
    fn slot_declared_only_in_nested_block(&self, slot: usize) -> bool;
}

impl CompiledCodeVmDynamicStashExt for CompiledCode {
    /// Whether every `my` declaration of `slot` sits inside a nested
    /// `BlockScope` of this code, so the slot belongs to a block that is not
    /// the frame's own scope. Such a slot holds `Nil` unless that block is
    /// running (block entry resets it, exit restores the outer binding), which
    /// is how `DYNAMIC::<$y>` tells a dormant block's `my $y` from the
    /// frame's own (#19182). A slot with no recorded declaration is not nested.
    // Cost: O(n), n = ops of this code (a lookup is rare; nothing is cached).
    fn slot_declared_only_in_nested_block(&self, slot: usize) -> bool {
        let mut ends: Vec<usize> = Vec::new();
        let mut declared = false;
        for (idx, op) in self.ops.iter().enumerate() {
            while ends.last().is_some_and(|&end| idx >= end) {
                ends.pop();
            }
            match op {
                OpCode::BlockScope { end, .. } => ends.push(*end as usize),
                OpCode::SetVarDynamic {
                    local_slot: Some(s),
                    ..
                }
                | OpCode::SetLocalDecl { slot: s, .. }
                    if *s as usize == slot =>
                {
                    if ends.is_empty() {
                        return false;
                    }
                    declared = true;
                }
                _ => {}
            }
        }
        declared
    }
}

impl Interpreter {
    /// The value `DYNAMIC::<key>` names, or `None` when no frame of the
    /// dynamic scope binds `key`.
    // Cost: O(f * (l + d)), f = frames on the call stack, l = slots each
    // frame's code declares, d = each frame's env tiers. Rakudo: O(f * p),
    // p = pad lookup.
    pub(super) fn dynamic_stash_keyed_value(
        &self,
        code: &CompiledCode,
        key: &str,
    ) -> Option<Value> {
        // A sigil-less key names a term: a constant's binding is its term key
        // (#9962, #17846); any other sigil-less binding (a lexical type) is
        // under the key itself.
        if !key.starts_with(['$', '@', '%', '&'])
            && let Some(value) =
                self.dynamic_stash_lookup(code, &crate::runtime::term_names::term_key(key), false)
        {
            return Some(value);
        }
        let env_key = key.strip_prefix('$').unwrap_or(key);
        self.dynamic_stash_lookup(code, env_key, key.starts_with('$'))
    }

    /// [`Self::dynamic_stash_keyed_value`] for the env key `env_key`; `scalar`
    /// when the key was spelled with `$`.
    // Cost: as `dynamic_stash_keyed_value`.
    fn dynamic_stash_lookup(
        &self,
        code: &CompiledCode,
        env_key: &str,
        scalar: bool,
    ) -> Option<Value> {
        if env_key.is_empty() {
            return None;
        }
        let sym = Symbol::intern(env_key);
        // A dynamic resolves as a `$*d` read does: through the env chain, the
        // running frame's tiers over its callers'. A scope binds its `my $*d`
        // from its entry (`Compiler::hoist_pending_dynamic_decls`), so the
        // chain already holds a pending declaration and never a dormant
        // nested block's. A nested run (the closure `map` calls) starts a
        // `call_frames` of its own; the frames it hides are still on the
        // caller env stack. The base tier (the process-level dynamics) is in
        // no frame.
        if env_key.trim_start_matches(['@', '%', '&']).starts_with('*') {
            return self
                .env()
                .get_sym_in_tiers(sym)
                .or_else(|| self.caller_frame_binding(sym))
                .cloned();
        }
        let any = || Value::package(crate::sym!("Any"));
        let from_slot = |value: &Value| {
            // A declared scalar no store reached yet is `Any`, as an unset
            // `Scalar` reads.
            if scalar && value.is_nil() {
                any()
            } else {
                value.clone()
            }
        };
        // A slot of a nested block that is not running reads `Nil` and names
        // no binding of this frame's dynamic scope (#19182).
        let dormant = |code: &CompiledCode, i: usize, value: &Value| {
            value.is_nil() && code.slot_declared_only_in_nested_block(i)
        };
        if let Some(i) = code.locals.iter().position(|name| name == env_key)
            && let Some(value) = self.locals.get(i)
            && !dormant(code, i, value)
        {
            return Some(from_slot(value));
        }
        if let Some(value) = self.env().get_sym_in_frame(sym) {
            return Some(value.clone());
        }
        // Every call records the frame it is made from while some code names
        // `DYNAMIC::` (`deep_caller_read_possible`), the light ones too, which
        // are on no `call_frames`.
        if let Some(value) = self.caller_frame_value(sym) {
            return Some(value.clone());
        }
        // The frames that were running when that code was first compiled (an
        // `EVAL`) have no such record.
        let slots = self.locals.all_slots();
        let mut region_end = self.locals.base();
        for frame in self.call_frames.iter().rev() {
            // A frame that saved no slot region (a call that kept the
            // caller's slots) still names its caller's code and env.
            let region = match frame.saved_locals_base.as_ref().map(|b| b.base()) {
                Some(base) => {
                    let region = slots.get(base..region_end).unwrap_or(&[]);
                    region_end = base;
                    region
                }
                None => &[],
            };
            if frame.caller_code != 0 {
                // SAFETY: `caller_code` is the address of the `CompiledCode`
                // the caller was running when it pushed this frame; that
                // caller is suspended until the frame pops, so its code is
                // alive while the frame is on `call_frames`.
                let caller = unsafe { &*(frame.caller_code as *const CompiledCode) };
                if let Some(i) = caller.locals.iter().position(|name| name == env_key)
                    && let Some(value) = region.get(i)
                    // The caller has not reached this declaration.
                    && !value.is_nil()
                {
                    return Some(value.clone());
                }
            }
            if let Some(value) = frame.saved_env.get_sym_in_frame(sym) {
                return Some(value.clone());
            }
        }
        None
    }

    /// Push the stash `DYNAMIC::<key>` indexes: the one entry the dynamic
    /// scope binds under `key`, or none.
    // Cost: as `dynamic_stash_keyed_value`.
    pub(super) fn push_dynamic_stash_for_key(&mut self, code: &CompiledCode, key: &str) {
        let mut entries = ValueMap::default();
        let found = self.dynamic_stash_entry(code, key);
        if let Some(value) = found {
            entries.insert(key.to_string(), value);
        }
        let stash = self.pseudo_stash_hash_without_topic(entries);
        self.stack.push(stash);
    }

    /// [`Self::dynamic_stash_keyed_value`] as the language version of the
    /// program reads it.
    // Cost: as `dynamic_stash_keyed_value`.
    fn dynamic_stash_entry(&mut self, code: &CompiledCode, key: &str) -> Option<Value> {
        let found = self.dynamic_stash_keyed_value(code, key);
        if crate::parser::current_language_version_starts_with("6.e") {
            self.dynamic_stash_6e_value(key, found)
        } else {
            found
        }
    }

    /// `__mutsu_dynamic_entry(key)`: the variable `DYNAMIC::{key}` names, as
    /// the container it is where the key spells a scalar (#23955).
    // Cost: as `dynamic_stash_keyed_value`.
    pub(crate) fn builtin_dynamic_entry(&mut self, args: &[Value]) -> Value {
        let Some(key) = args.first().map(Value::to_string_value) else {
            return Value::NIL;
        };
        if self.current_code == 0 {
            return Value::NIL;
        }
        // SAFETY: `current_code` is the address of the `CompiledCode` being
        // executed, which is alive while one of its ops runs.
        let code = unsafe { &*(self.current_code as *const CompiledCode) };
        self.dynamic_stash_container(code, &key)
            .unwrap_or(Value::NIL)
    }

    /// The variable `DYNAMIC::{key}` names: its container for a scalar, what
    /// it holds for any other. `None` when no frame binds the key.
    // Cost: as `dynamic_stash_keyed_value`.
    pub(super) fn dynamic_stash_container(
        &mut self,
        code: &CompiledCode,
        key: &str,
    ) -> Option<Value> {
        let found = self.dynamic_stash_entry(code, key)?;
        let Some(name) = key.strip_prefix('$') else {
            return Some(found);
        };
        if crate::builtins::method_table::failure::is_failure(&found) || found.is_container_ref() {
            return Some(found);
        }
        let Some(slot) = self.find_local_slot(code, name) else {
            // `my $*x` of this frame that lives in its env alone.
            if name.starts_with('*')
                && let Some(held) = self.env().get_sym_in_frame(Symbol::intern(name)).cloned()
            {
                let cell = held.into_container_ref();
                self.env_mut().insert(name.to_string(), cell.clone());
                return Some(cell);
            }
            let cell = loan_env!(self, caller_var_cell(name, 1, true));
            // From 6.e on a `$*x` may be `GLOBAL::<$x>`, which is in no frame.
            return cell
                .filter(|cell| {
                    !name.starts_with('*')
                        || crate::value::identity::values_identical(&cell.deref_container(), &found)
                })
                .or(Some(found));
        };
        let cell = found.into_container_ref();
        self.register_held_slot_cell_constraint(code, slot, &cell, name);
        self.locals[slot] = cell.clone();
        self.env_mut().insert(name.to_string(), cell.clone());
        Some(cell)
    }

    /// `DYNAMIC::{key} = value` for a key without the `*` of a dynamic: a
    /// store into the `is dynamic` variable the dynamic scope finds.
    // Cost: as `dynamic_stash_keyed_value`, plus the store.
    pub(super) fn store_dynamic_stash_entry(
        &mut self,
        code: &CompiledCode,
        key: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(container) = self.dynamic_stash_container(code, key) else {
            if crate::parser::current_language_version_starts_with("6.e") {
                crate::vm::vm_var_ops::throw_if_failure(&Self::no_such_symbol_failure(&format!(
                    "DYNAMIC::<{key}>"
                )))?;
            }
            return Err(RuntimeError::new("Cannot modify an immutable Nil value"));
        };
        crate::vm::vm_var_ops::throw_if_failure(&container)?;
        if key.starts_with(['@', '%']) {
            let aggregate = container.into_deref();
            return Ok(self
                .store_into_aggregate_lvalue(&aggregate, value)?
                .unwrap_or(aggregate));
        }
        match self.assign_lvalue_container(&container, value.clone()) {
            Some(stored) => stored.map(|_| value),
            None => Err(RuntimeError::assignment_ro(None)),
        }
    }

    /// `__mutsu_dynamic_bind(key, binding)`: `DYNAMIC::{key} := binding`. From
    /// 6.e on, the variable the dynamic scope finds is bound; before, any
    /// binding is refused, as in Rakudo.
    // Cost: as `dynamic_stash_keyed_value`.
    pub(crate) fn builtin_dynamic_bind(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [key, binding] = args else {
            return Err(RuntimeError::new(
                "__mutsu_dynamic_bind expects a key and a value",
            ));
        };
        let key = key.to_string_value();
        let is_dynamic_name = key.starts_with(['$', '@', '%', '&'])
            && key.as_bytes().get(1) == Some(&b'*')
            && key.len() > 2;
        let unsupported = || {
            RuntimeError::new(if is_dynamic_name {
                "Binding to dynamic variables not yet implemented"
            } else {
                "This case of binding is not yet implemented"
            })
        };
        if !crate::parser::current_language_version_starts_with("6.e") || self.current_code == 0 {
            return Err(unsupported());
        }
        // SAFETY: as in `builtin_dynamic_entry`.
        let code = unsafe { &*(self.current_code as *const CompiledCode) };
        if is_dynamic_name {
            return self.bind_dynamic_symbol(code, &key, binding.clone());
        }
        let Some(found) = self.dynamic_stash_entry(code, &key) else {
            crate::vm::vm_var_ops::throw_if_failure(&Self::no_such_symbol_failure(&format!(
                "DYNAMIC::<{key}>"
            )))?;
            return Err(unsupported());
        };
        crate::vm::vm_var_ops::throw_if_failure(&found)?;
        let Some(name) = key.strip_prefix('$') else {
            return Err(unsupported());
        };
        if let Some(slot) = self.find_local_slot(code, name) {
            self.locals[slot] = binding.clone();
            self.env_mut().insert(name.to_string(), binding.clone());
        } else if !loan_env!(self, bind_nearest_caller_var(name, binding)) {
            return Err(unsupported());
        }
        Ok(binding.clone())
    }

    /// `DYNAMIC::<$*x> := v`: `raw_key` is `$*x` and `val` the value, which may
    /// carry the mark of a bind. A frame's own `$*x` comes first, then
    /// `GLOBAL::<$x>`, then the process's.
    // Cost: O(f), f = frames searched for the variable.
    pub(super) fn bind_dynamic_symbol(
        &mut self,
        code: &CompiledCode,
        raw_key: &str,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let (sigil, bare) = (&raw_key[..1], &raw_key[2..]);
        // The env key of the dynamic: `*x`, `@*x`, `%*x`, `&*x`.
        let env_key = if sigil == "$" {
            format!("*{bare}")
        } else {
            format!("{sigil}*{bare}")
        };
        let plain = |val: Value| match crate::vm::vm_var_assign_ops::split_bind_index_marker(val) {
            Ok((bound, _)) => bound,
            Err(plain) => plain,
        };
        if self.dynamic_declared_lexically(&env_key) {
            let plain = plain(val);
            // The binding is the declaring frame's: a by-name store
            // reaches it, and is carried back across every return as a
            // `$*x := v` the code does not declare is.
            self.set_env_with_main_alias(&env_key, plain.clone());
            self.record_foreign_dynamic_write(code, Symbol::intern(&env_key));
            return Ok(plain);
        }
        let global = if sigil == "$" {
            format!("GLOBAL::{bare}")
        } else {
            format!("{sigil}GLOBAL::{bare}")
        };
        if self
            .get_env_with_main_alias(&global)
            .is_some_and(|v| !v.is_nil())
        {
            let plain = plain(val);
            // The store keeps it both in the `our` store and in the env of
            // the frame that ran it; the stash and `$GLOBAL::x` read both.
            let in_our = self.get_our_var(&global).is_some();
            if in_our {
                self.set_our_var(global.clone(), plain.clone());
            }
            if !loan_env!(self, set_in_holding_frame(&global, plain.clone())) && !in_our {
                self.set_env_with_main_alias(&global, plain.clone());
            }
            return Ok(plain);
        }
        self.store_process_dynamic(&format!("{sigil}{bare}"), val, Some(code))
    }

    /// `GLOBAL::<$bare>` (or `@`/`%`), read the way `$GLOBAL::bare` is.
    // Cost: O(|bare|), one qualified-name read.
    fn global_variable(&mut self, sigil: char, bare: &str) -> Option<Value> {
        let name = if sigil == '$' {
            format!("GLOBAL::{bare}")
        } else {
            format!("{sigil}GLOBAL::{bare}")
        };
        self.get_env_with_main_alias(&name)
            .filter(|value| !value.is_nil())
    }

    /// `GLOBAL`'s variables as the dynamic chain sees them from 6.e on: each
    /// `$x` / `@x` / `%x` of the stash is a fallback for `$*x` / `@*x` /
    /// `%*x`, keyed by that twigilled spelling.
    // Cost: O(g), g = GLOBAL's stash entries (the stash is built whole).
    pub(super) fn global_scalar_dynamics(&mut self) -> Vec<(String, Value)> {
        let stash = loan_env!(self, package_stash_value("GLOBAL"));
        let ValueView::Instance { attributes, .. } = stash.view() else {
            return Vec::new();
        };
        let Some(symbols) = attributes.as_map().get(crate::sym!("symbols")).cloned() else {
            return Vec::new();
        };
        let ValueView::Hash(map) = symbols.view() else {
            return Vec::new();
        };
        let mut found: Vec<(String, Value)> = map
            .iter()
            .filter_map(|(key, value)| {
                let sigil = key
                    .chars()
                    .next()
                    .filter(|c| matches!(c, '$' | '@' | '%'))?;
                let bare = &key[1..];
                bare.starts_with(|c: char| c.is_alphabetic() || c == '_')
                    .then(|| (format!("{sigil}*{bare}"), value.clone()))
            })
            .collect();
        // The file-scope `our` variables (`GLOBAL::<$x> = ...` among them),
        // which the `our` store keys by their bare spelling (`x`, `@a`).
        let globals: Vec<Symbol> = self
            .lexicals
            .our_table()
            .global_names()
            .iter()
            .copied()
            .collect();
        for name in globals {
            let key = name.resolve();
            let (sigil, bare) = match key.chars().next() {
                Some(c @ ('@' | '%')) => (c, &key[1..]),
                _ => ('$', key.as_str()),
            };
            if !bare.starts_with(|c: char| c.is_alphabetic() || c == '_') {
                continue;
            }
            if let Some(value) = self.get_our_var_sym(name) {
                found.push((format!("{sigil}*{bare}"), value));
            }
        }
        found.extend(self.global_qualified_dynamics());
        found
    }

    /// 6.e's reading of what the dynamic scope binds under `key` (`found`):
    /// only a dynamic symbol is visible, so a found plain lexical is an
    /// `X::Symbol::NotDynamic` Failure; and a `$*x` no frame declares is
    /// `GLOBAL::<$x>` before `PROCESS::<$x>`, as a `$*x` read falls back.
    // Cost: O(1) for a plain key; a `$*x` key adds one GLOBAL stash probe and
    // one process-dynamic probe.
    fn dynamic_stash_6e_value(&mut self, key: &str, found: Option<Value>) -> Option<Value> {
        let Some(sigil) = key.chars().next().filter(|c| matches!(c, '$' | '@' | '%')) else {
            return found;
        };
        let rest = &key[1..];
        let Some(bare) = rest.strip_prefix('*') else {
            // `$_` is no longer dynamic in 6.e; `$/` and `$!` are.
            let dynamic = rest != "_" && self.is_var_dynamic(if sigil == '$' { rest } else { key });
            return match found {
                Some(_) if !dynamic => Some(Self::symbol_not_dynamic_failure("DYNAMIC", key)),
                other => other,
            };
        };
        let env_key = if sigil == '$' {
            format!("*{bare}")
        } else {
            format!("{sigil}*{bare}")
        };
        let process = self.lexicals.get_process_dynamic(&env_key);
        // A frame's own `my $*x` wins; the env's mirror of the process value
        // is not a frame's.
        let from_process = match (&found, &process) {
            (None, _) => true,
            (Some(value), Some(process)) => {
                crate::value::identity::values_identical(value, process)
            }
            (Some(_), None) => false,
        };
        if !from_process {
            return found;
        }
        if let Some(global) = self.global_variable(sigil, bare) {
            return Some(global);
        }
        process.or(found)
    }
}
