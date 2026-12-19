//! The direct form of `nqp::atkey`, `nqp::existskey` and `nqp::bindkey`
//! (ADR-9291 D4, stage N4): a `Hash` storage and an exact `Str` key, the
//! shape `::Fast`-style module code uses (`nqp::atkey($h, 'k')` on an
//! `nqp::hash()`).
//!
//! The generic path drains the operands into a vector, normalizes them,
//! walks the name-keyed op table and copies the key into a `String` before
//! it probes the hash: about 1,500 instructions around a probe of a few
//! dozen. Here the operands are read where they lie on the stack and the
//! body is the op table's own (`runtime::nqp_hash_key`), with the key text
//! borrowed. Any other operand shape (a `VarRef`, a `Proxy`, a container
//! around the key or the value, a non-`Hash` target, a non-`Str` key)
//! declines, and the generic path runs. As every direct nqp form does, the
//! one-shot callsite-line clear and the dispatch tally are kept.

use super::*;

/// Which hash op an `NqpOp` id names, if any.
#[derive(Clone, Copy, PartialEq, Eq)]
enum KeyOp {
    At,
    Exists,
    Bind,
}

/// The op `id` names among `atkey` / `existskey` / `bindkey`, with its
/// operand count.
// Cost: O(1).
fn key_op(id: u16) -> Option<(KeyOp, usize)> {
    static IDS: std::sync::OnceLock<[Option<u16>; 3]> = std::sync::OnceLock::new();
    let ids = IDS.get_or_init(|| {
        ["atkey", "existskey", "bindkey"].map(crate::runtime::nqp_op_ids::nqp_op_id)
    });
    match ids.iter().position(|i| *i == Some(id))? {
        0 => Some((KeyOp::At, 2)),
        1 => Some((KeyOp::Exists, 2)),
        _ => Some((KeyOp::Bind, 3)),
    }
}

/// Whether `v` reaches the op table unchanged: no `VarRef` to unwrap, no
/// `Proxy` to FETCH and no container for the table's boundary to strip.
// Cost: O(1).
fn plain_operand(v: &Value) -> bool {
    v.as_varref().is_none()
        && !v.is_proxy_value()
        && !v.is_container_ref()
        && !v.is_hash_entry_ref_value()
}

impl Interpreter {
    /// `nqp::atkey` / `existskey` / `bindkey` on a `Hash` storage with an
    /// exact `Str` key: see the module docs. `true` means the op ran and its
    /// result is on the stack.
    // Cost: O(m) expected, m = chars of the key (one probe; a new `bindkey`
    // key copies its text).
    pub(super) fn exec_nqp_hash_key_op(&mut self, id: u16, arity: usize) -> bool {
        let Some((op, want)) = key_op(id) else {
            return false;
        };
        if arity != want {
            return false;
        }
        let at = self.stack.len() - arity;
        let operands = &self.stack[at..];
        // The target's own container is stripped at the table's boundary
        // like any operand's; the other operands must need nothing.
        let target = &operands[0];
        if target.as_varref().is_some() || target.is_proxy_value() {
            return false;
        }
        let target = if target.is_container_ref() || target.is_hash_entry_ref_value() {
            target.deref_container()
        } else {
            target.clone()
        };
        if !matches!(target.view(), ValueView::Hash(_)) || !operands[1..].iter().all(plain_operand)
        {
            return false;
        }
        let Some(key) = operands[1].as_str() else {
            return false;
        };
        let result = match op {
            KeyOp::At => crate::runtime::nqp_hash_key::atkey_in_hash(&target, key),
            KeyOp::Exists => Some(Value::int(i64::from(
                crate::runtime::nqp_hash_key::existskey_in_hash(&target, key),
            ))),
            KeyOp::Bind => crate::runtime::nqp_hash_key::bindkey_in_hash(
                &target,
                key,
                Some(operands[2].clone()),
            ),
        };
        let Some(result) = result else {
            return false;
        };
        loan_env!(self, set_pending_callsite_line(None));
        crate::vm::vm_stats::record_function_dispatch();
        self.stack.truncate(at);
        self.stack.push(result);
        true
    }
}
