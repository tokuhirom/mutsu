//! `@a[*-k]` / `@a[^(*-k)]`: a from-end subscript whose WhateverCode is
//! only `* - k` (or `^(* - k)`).
//!
//! The ordinary route builds a closure for `*-k` (`MakeLambda`, which
//! captures the creating scope) and the subscript op then calls it with the
//! array's element count. For a plain, eager, unshaped array that count is
//! `items.len()`, so the closure's answer is known without building or
//! calling it: the `Int` `len - k` (or the Range `^(len - k)`, built by the
//! same `UptoRange` handler the closure runs). This file pushes that value in
//! the closure's place; the subscript op that follows reads exactly as it
//! would with the WhateverCode resolved to that value. The array is the
//! stack value under the closure, which is what that subscript op indexes.
//!
//! Anything else -- another closure body, a negative effective index (its
//! error names the WhateverCode), a lazy or shaped array, a container
//! reference, a lexically redefined infix operator -- takes the ordinary
//! route unchanged.

use super::*;

impl Interpreter {
    /// Run `MakeLambda` at `ip` as the value its WhateverCode answers, when
    /// the op after it subscripts a plain array with it (`@a[*-k]`).
    /// `Ok(true)`: that value is pushed in place of the closure (one op, as
    /// every runner of a single op expects); `Ok(false)`: nothing changed.
    // Kept out of line: the dispatch arm that asks it sits in the hot loop
    // every op runs through (ADR-22730's footprint ratchet).
    // Cost: O(1) (O(1) Range build for `^(*-k)`).
    #[inline(never)]
    pub(super) fn try_index_from_end(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        (idx, cc_idx): (u32, Option<u32>),
    ) -> Result<bool, RuntimeError> {
        // Only the subscript ops that read the element as a value: the
        // location-producing forms (`IndexAutovivifyLazyTerminal`, a cell- or
        // vivify-wanting `IndexInvocantRef`) resolve an `Int` index to a
        // container where they resolve a WhateverCode to a plain read.
        match code.ops.get(ip + 1) {
            Some(OpCode::Index {
                is_positional: true,
            }) => {}
            Some(OpCode::IndexInvocantRef {
                is_positional: true,
                vivify: false,
                slice_cells: false,
                cell: false,
            }) if !crate::runtime::raw_invocant::any_raw_invocant_method_possible() => {}
            _ => return Ok(false),
        }
        let Some((k, upto)) = whatever_minus_const(code, idx, cc_idx) else {
            return Ok(false);
        };
        if !self.dispatch.lexical_operator_scopes.is_empty()
            || !self.dispatch.user_declared_infix_ops.is_empty()
        {
            return Ok(false);
        }
        let Some(target) = self.stack.last() else {
            return Ok(false);
        };
        if target.is_lazy_match_value() || crate::value::shaped_array::is_shaped_array(target) {
            return Ok(false);
        }
        let ValueView::Array(items, kind) = target.view() else {
            return Ok(false);
        };
        if kind.is_lazy() || items.is_lazy() {
            return Ok(false);
        }
        // Another thread's `push`/`shift` can be restructuring the node; read
        // its length under its stripe, as the element read does (ADR-0068).
        let len = {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
            items.len()
        };
        let Some(i) = (len as i64).checked_sub(k).filter(|i| *i >= 0) else {
            return Ok(false);
        };
        self.stack.push(Value::int(i));
        if upto {
            self.exec_upto_range_op()?;
        }
        Ok(true)
    }

    /// Replace the `*-k` subscripts of a store `@a[*-k][...] = v`, whose
    /// subscripts are on the stack (the first one on top), by the index each
    /// names, when the variable and the element it leads to are plain arrays:
    /// what the store would get by calling the code with their element count.
    /// Whatever else a subscript is, or indexes, stays as it is.
    // Cost: O(1).
    pub(super) fn from_end_keys_of_nested_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        (first_positional, second_positional): (bool, bool),
    ) {
        let Some(second_at) = self.stack.len().checked_sub(2) else {
            return;
        };
        let offset = |key: &Value, positional: bool| {
            if positional {
                minus_const_code(key)
            } else {
                None
            }
        };
        let first = offset(&self.stack[second_at + 1], first_positional);
        let second = offset(&self.stack[second_at], second_positional);
        if (first.is_none() && second.is_none())
            || !first_positional
            || !self.dispatch.lexical_operator_scopes.is_empty()
            || !self.dispatch.user_declared_infix_ops.is_empty()
        {
            return;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if self.unit_lexical_container_cell(name).is_some() {
            return;
        }
        let place = self.store_place(code, target_slot, false, name);
        let Some(root) = self.place_env_get_sym(place, code.const_sym(name_idx)) else {
            return;
        };
        let index = match first {
            Some(k) => plain_index_from_end(root, k),
            None => match self.stack[second_at + 1].view() {
                ValueView::Int(i) => usize::try_from(i).ok(),
                _ => None,
            },
        };
        let Some(index) = index else {
            return;
        };
        let second = second.and_then(|k| {
            let row = {
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, root);
                match root.view() {
                    ValueView::Array(items, _) if !items.is_lazy() => {
                        items.items().get(index).cloned()
                    }
                    _ => None,
                }
            }?;
            plain_index_from_end(&row, k)
        });
        if first.is_some() {
            self.stack[second_at + 1] = Value::int(index as i64);
        }
        if let Some(second) = second {
            self.stack[second_at] = Value::int(second as i64);
        }
    }
}

/// `len - k` for a plain eager array of `len` elements, if it has that many.
// Cost: O(1).
fn plain_index_from_end(target: &Value, k: i64) -> Option<usize> {
    if target.is_lazy_match_value() || crate::value::shaped_array::is_shaped_array(target) {
        return None;
    }
    let ValueView::Array(items, kind) = target.view() else {
        return None;
    };
    if !matches!(
        kind,
        crate::value::ArrayKind::Array | crate::value::ArrayKind::ItemArray
    ) || items.is_lazy()
    {
        return None;
    }
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
    items.len().checked_sub(usize::try_from(k).ok()?)
}

/// `k` when `key` is the WhateverCode `*-k`.
// Cost: O(1).
fn minus_const_code(key: &Value) -> Option<i64> {
    let ValueView::Sub(data) = key.view() else {
        return None;
    };
    let body = data.compiled_code.as_ref()?;
    body.whatever_source.as_ref()?;
    let [param] = data.params.as_slice() else {
        return None;
    };
    param_minus_const(body, &body.ops, param)
}

/// `(k, upto)` when closure `cc_idx` (declared by `SubDecl` `idx`) is a
/// one-parameter WhateverCode whose whole body is `param - k` for an `Int`
/// literal `k`, or `^(param - k)` (`upto`).
// Cost: O(1).
pub(super) fn whatever_minus_const(
    code: &CompiledCode,
    idx: u32,
    cc_idx: Option<u32>,
) -> Option<(i64, bool)> {
    let Some(crate::ast::Stmt::SubDecl { params, .. }) = code.stmt_pool.get(idx as usize) else {
        return None;
    };
    let cc = code.closure_compiled_codes.get(cc_idx? as usize)?;
    let [param] = params.as_slice() else {
        return None;
    };
    let (upto, ops) = match cc.ops.as_slice() {
        [ops @ .., OpCode::UptoRange] => (true, ops),
        ops => (false, ops),
    };
    Some((param_minus_const(cc, ops, param)?, upto))
}

/// `k` when `ops` of `body` compute `param - k` for an `Int` literal `k`.
// Cost: O(1).
fn param_minus_const(body: &CompiledCode, ops: &[OpCode], param: &str) -> Option<i64> {
    let [OpCode::GetLocal(slot), OpCode::LoadConst(c), OpCode::Sub] = ops else {
        return None;
    };
    if body.locals.get(*slot as usize).map(String::as_str) != Some(param) {
        return None;
    }
    match body.constants.get(*c as usize)?.view() {
        ValueView::Int(k) => Some(k),
        _ => None,
    }
}
