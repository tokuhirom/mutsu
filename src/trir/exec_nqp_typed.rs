//! The generic `nqp::` op of a TRIR body (`TrOp::NqpOpGen`), and the typed
//! forms of the ops a type-dispatching encoder runs per value (ADR-20992
//! Part A): `istype` against a bareword type, `isconcrete`, `decont`, `atpos`
//! and `push_s`.
//!
//! Each typed form runs the op's one implementation directly on the operand
//! banks: the site cache the bytecode `NqpIsTypeC` site uses,
//! `value_is_concrete`, `nqp_decont`, `Interpreter::nqp_atpos` and
//! `push_s_onto_str_array`. An operand those do not cover (a `VarRef`, a
//! `Proxy`, a high-level collection, a type the site does not name) takes
//! [`Interpreter::trir_nqp_generic`] with the same operands, so a typed form
//! answers exactly what `NqpOpGen` answered, without the by-id dispatch's
//! argument vector, name lookup and table walk.

use super::TrOp;
use crate::nqp_istype_site::NqpIsTypeSite;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// The registry ids of the ops whose typed forms fall back to the generic op.
#[derive(Clone, Copy)]
struct TypedIds {
    istype: u16,
    atpos: u16,
    push_s: u16,
}

// Cost: O(1) after the first call.
fn typed_ids() -> Result<TypedIds, RuntimeError> {
    static IDS: std::sync::OnceLock<Option<TypedIds>> = std::sync::OnceLock::new();
    let ids = *IDS.get_or_init(|| {
        let id = crate::runtime::nqp_op_ids::nqp_op_id;
        Some(TypedIds {
            istype: id("istype")?,
            atpos: id("atpos")?,
            push_s: id("push_s")?,
        })
    });
    ids.ok_or_else(|| RuntimeError::new("internal: a typed TRIR nqp op is not registered"))
}

impl Interpreter {
    /// `TrOp::NqpOpGen`: pop `arity` boxed operands, run the op through the
    /// dispatch table, push the boxed result.
    // Cost: O(a) plus the op's own cost, a = operands.
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
    pub(super) fn trir_nqp_generic(&mut self, id: u16, arity: usize) -> Result<(), RuntimeError> {
        let base = self.trir.os.len().saturating_sub(arity);
        // The pure native ops (`crate::runtime::nqp_pure`) run straight off
        // the boxed bank: no argument vector, no name, no table walk. TRIR has
        // typed forms for most of these already, so what reaches here is the
        // residue a chunk could not type — an `nqp::iseq_i` whose operand
        // came back boxed from a `CallGen`, say (#8900).
        let direct = crate::runtime::nqp_pure::pure_op(id)
            .and_then(|op| crate::runtime::nqp_pure::try_eval_native(op, &self.trir.os[base..]));
        if let Some(v) = direct {
            self.trir.os.truncate(base);
            self.trir.os.push(v);
            return Ok(());
        }
        // A generic `nqp::` op can read the routine stack (`die`/`throw` take
        // a backtrace, `iscont*` reads the top frame's invocant): push the
        // deferred entries first (ADR-8673 D1), unless it is a data op on
        // plain data.
        if self.trir.lazy.pending()
            && !super::lazy_frames::nqp_op_never_observes(id, &self.trir.os[base..])
        {
            self.trir_observe();
        }
        // The argument vector is the bank's own spare, taken out for the call
        // and put back empty, so a generic op allocates nothing. An op that
        // re-enters TRIR finds it taken and uses a fresh one.
        let mut args = std::mem::take(&mut self.trir.nqp_args);
        args.extend(self.trir.os.drain(base..));
        let v = self.dispatch_nqp_op_by_id(id, &args);
        args.clear();
        self.trir.nqp_args = args;
        self.trir.os.push(v?);
        Ok(())
    }

    /// Run one of the typed `nqp::` forms of ADR-20992 Part A.
    // Cost: O(1) for the operands each form serves (`IsTypeO`: on a site
    // hit); otherwise the generic op's cost.
    pub(super) fn trir_nqp_typed_op(&mut self, op: &TrOp) -> Result<(), RuntimeError> {
        match op {
            TrOp::IsTypeO(site) => {
                let ty = self.opop();
                let v = self.opop();
                if let Some(answer) = self.trir_istype_site(&v, &ty, site) {
                    self.trir.ns.push(i64::from(answer));
                    return Ok(());
                }
                self.trir.os.push(v);
                self.trir.os.push(ty);
                self.trir_nqp_generic(typed_ids()?.istype, 2)?;
                let r = self.opop();
                let i = r.as_int().unwrap_or_else(|| crate::runtime::to_int(&r));
                self.trir.ns.push(i);
            }
            // The table's arm is `value_is_concrete` of the operand as given,
            // which reads nothing and runs nothing.
            TrOp::IsConcreteO => {
                let v = self.opop();
                let answer = crate::runtime::types::value_is_concrete(&v);
                self.trir.ns.push(i64::from(answer));
            }
            // The table's arm, which runs nothing either: a `Proxy` is
            // returned as it is, not FETCHed.
            TrOp::DecontO => {
                let v = self.opop();
                let r = crate::runtime::nqp_positional_read::nqp_decont(v);
                self.trir.os.push(r);
            }
            // A raw VM array or a `$!reified` view: the REPR check passes and
            // no queue or C array claims it, so the table runs exactly
            // `nqp_atpos`, which reads a slot and runs nothing.
            TrOp::AtPosO => {
                let i = self.ipop();
                let list = self.opop();
                if list.is_iteration_buffer_view() || list.is_vm_array() {
                    let r = self.nqp_atpos(&list, i)?;
                    self.trir.os.push(r);
                } else {
                    self.trir.os.push(list);
                    self.trir.os.push(Value::int(i));
                    self.trir_nqp_generic(typed_ids()?.atpos, 2)?;
                }
            }
            TrOp::PushSO => {
                let val = self.opop();
                let target = self.opop();
                if crate::runtime::nqp_ops_text::push_s_onto_str_array(&target, &val) {
                    self.trir.os.push(val);
                } else {
                    self.trir.os.push(target);
                    self.trir.os.push(val);
                    self.trir_nqp_generic(typed_ids()?.push_s, 2)?;
                }
            }
            _ => {
                return Err(RuntimeError::new(format!(
                    "internal: trir_nqp_typed_op handed {op:?}, which is not a typed nqp op"
                )));
            }
        }
        Ok(())
    }

    /// `nqp::istype(v, ty)` through `site`, the way the bytecode `NqpIsTypeC`
    /// site answers it: `None` when `ty` is not the site's type object or `v`
    /// is a `VarRef`, a `Proxy` or of no built-in kind (the caller then runs
    /// the generic op on the same operands).
    // Cost: O(1) on a site hit; a miss is `nqp_istype_answer`'s cost.
    fn trir_istype_site(&mut self, v: &Value, ty: &Value, site: &NqpIsTypeSite) -> Option<bool> {
        if !matches!(ty.view(), ValueView::Package(p) if p == site.type_name)
            || v.as_varref().is_some()
            || v.is_proxy_value()
        {
            return None;
        }
        // The generic op decontainerizes its operands at the table's
        // boundary; so does this.
        let held;
        let v = if v.is_container_ref() || v.is_hash_entry_ref_value() {
            held = v.deref_container();
            &held
        } else {
            v
        };
        if let Some(answer) = self.nqp_istype_site_hit(v, site) {
            return Some(answer);
        }
        // A miss runs the type check itself, which can run code (a subset's
        // `where`): the deferred routine-stack entries go first, as the
        // generic op pushes them for `istype`.
        if self.trir.lazy.pending() {
            self.trir_observe();
        }
        self.nqp_istype_site_answer(v, site)
    }
}
