//! `OpCode::CaptureRwArgCell`: the container an lvalue call relays to an
//! `is rw` parameter (#11077).
//!
//! `f($h) = 1` is rewritten by the parser into
//! `__mutsu_assign_named_sub_lvalue("f", [$h], 1)`, so `f`'s arguments travel inside a
//! list literal. `MakeArray` boxes a `$`-scalar element into its shared cell
//! only when the variable holds a plain value; a Hash/Array/object reaches the
//! routine bare, and an `is rw` parameter rejects it as "a value without a
//! container". This op boxes the variable the way the direct call's binder
//! does, so both spellings bind the same Scalar.

use super::*;

impl Interpreter {
    // Cost: O(1) with the compiler's slot hint; O(l) by-name locals fallback, l = frame locals.
    pub(super) fn exec_capture_rw_arg_cell_op(&mut self, code: &CompiledCode) {
        let val = self.stack.pop().unwrap_or(Value::NIL);
        let ValueView::VarRef {
            name, value: inner, ..
        } = val.view()
        else {
            self.stack.push(val);
            return;
        };
        let source_name = name.resolve();
        // A readonly binding (`my $b := 42`, a non-rw parameter) has no
        // container to alias: hand the binder the VarRef unchanged so it
        // reports the binding the way a direct call does.
        if self.name_is_readonly_binding(&source_name) {
            self.stack.push(val);
            return;
        }
        let slot_hint = val.varref_slot();
        let cell = self.capture_rw_arg_cell(code, &source_name, inner.clone(), slot_hint);
        self.register_slot_cell_constraint(code, slot_hint, &cell, &source_name);
        self.stack.push(cell);
    }

    /// The `$` variables among the top `n` operands of a list whose items a
    /// loop writes (`for $s, 4 -> \e { e = 3 }`): each is its Scalar whatever
    /// it holds, where a list literal keeps a held List or object itself.
    // Cost: O(n) plus a cell per boxed variable.
    pub(super) fn box_scalar_list_operands(&mut self, code: &CompiledCode, n: u32) {
        let start = self.stack.len().saturating_sub(n as usize);
        for at in start..self.stack.len() {
            let ValueView::VarRef { name, value, .. } = self.stack[at].view() else {
                continue;
            };
            let name = name.resolve();
            let is_scalar = name
                .chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_');
            if !is_scalar || name == "_" || self.name_is_readonly_binding(&name) {
                continue;
            }
            let value = value.clone();
            let slot_hint = self.stack[at].varref_slot();
            let cell = self.capture_rw_arg_cell(code, &name, value, slot_hint);
            self.register_slot_cell_constraint(code, slot_hint, &cell, &name);
            self.stack[at] = cell;
        }
    }

    /// See [`OpCode::MarkReadonlyRwTail`].
    // Cost: O(1).
    pub(super) fn exec_mark_readonly_rw_tail_op(&mut self) {
        if let Some(top) = self.stack.last()
            && matches!(top.view(), ValueView::Hash(..) | ValueView::Array(..))
        {
            self.lexicals.readonly_rw_tail = Some(top.clone());
        }
    }

    /// Box each `is rw` positional `VarRef` argument of `callable` into the
    /// caller's shared cell, the way the direct-call binder does. A wrapper's
    /// `|c` capture, or a native body's out-parameter write-back, can only
    /// reach the caller's variable through its container (#12521). The
    /// signature is the routine's own, not a registry lookup by call name: an
    /// imported routine (`EXPORT` returning `&sub`) is not registered under
    /// the name it is called by.
    // Cost: O(p + l), p = parameters of the callable, l = frame locals (the by-name slot fallback).
    pub(super) fn box_rw_args_for_callable(
        &mut self,
        code: &CompiledCode,
        callable: &Value,
        args: &mut [Value],
        arg_sources: &Option<Vec<Option<String>>>,
    ) {
        let callable = Self::unwrap_callable_mixin(callable.clone());
        let ValueView::Sub(sub) = callable.view() else {
            return;
        };
        for (idx, pd) in sub.param_defs.iter().enumerate() {
            if pd.named || !pd.traits.iter().any(|t| t == "rw") {
                continue;
            }
            let Some(arg) = args.get(idx) else { break };
            let slot_hint = arg.varref_slot();
            let (var, inner) = if let ValueView::VarRef { name, value, .. } = arg.view() {
                (name.resolve().to_string(), value.clone())
            } else if !arg.is_container_ref()
                && let Some(Some(source)) = arg_sources
                    .as_ref()
                    .filter(|s| s.len() == args.len())
                    .and_then(|s| s.get(idx))
                && source
                    .as_bytes()
                    .first()
                    .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            {
                // A call site that hands over plain values and names the
                // caller's variable separately (an `EXPORT`-installed `&sub`).
                (source.clone(), arg.clone())
            } else {
                continue;
            };
            if self.name_is_readonly_binding(&var) {
                continue;
            }
            let cell = self.capture_rw_arg_cell(code, &var, inner, slot_hint);
            self.register_slot_cell_constraint(code, slot_hint, &cell, &var);
            args[idx] = cell;
        }
    }

    /// Put the container `cell` of the variable in slot `idx` in the env. A
    /// variable that the running routine declares is never the one of the
    /// same name around it, whose container stays its own.
    // Cost: as `set_env_with_main_alias_sym`.
    pub(super) fn publish_slot_cell(&mut self, code: &CompiledCode, idx: usize, cell: Value) {
        let (Some(name), sym) = (code.locals.get(idx), code.locals_sym.get(idx).copied()) else {
            return;
        };
        if code.hiding_block_slots.contains(&(idx as u32)) || code.binds_slot_in_routine(idx) {
            self.set_env_routine_own_for(name, sym, cell);
        } else {
            self.set_env_with_main_alias_sym(name, sym, cell);
        }
    }
}
