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
    let [OpCode::GetLocal(slot), OpCode::LoadConst(c), OpCode::Sub] = ops else {
        return None;
    };
    if cc.locals.get(*slot as usize) != Some(param) {
        return None;
    }
    match cc.constants.get(*c as usize)?.view() {
        ValueView::Int(k) => Some((k, upto)),
        _ => None,
    }
}
