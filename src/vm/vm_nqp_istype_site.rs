//! `OpCode::NqpIsTypeC`: `nqp::istype(EXPR, Type)` whose type operand the
//! compiler folded to a constant type object
//! (`crate::nqp_istype_site`).

use super::*;

impl Interpreter {
    /// Run an `NqpIsTypeC` site: the tested value is on the stack, the type
    /// is the site's. A built-in scalar or plain container is answered by
    /// the site's inline cache (or, on a miss, by the one implementation,
    /// `nqp_istype_answer`); every other operand pushes the type object and
    /// runs exactly what the `NqpOp` arm runs for `nqp::istype`.
    // Cost: O(1) on a site hit; otherwise the general op's cost (O(1)
    // expected on a type-check memo hit, O(d) on a miss, d = depth of the
    // value's MRO/role closure).
    #[inline(never)]
    pub(super) fn exec_nqp_istype_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        site: &crate::nqp_istype_site::NqpIsTypeSite,
    ) -> Result<(), RuntimeError> {
        let Some(top) = self.stack.last() else {
            return Err(RuntimeError::new("Interpreter stack underflow in NqpOp"));
        };
        // A site hit is a copy of a memo answer: it runs and reports nothing,
        // so it skips the line sync and the call bookkeeping below.
        if top.as_varref().is_none() && !top.is_proxy_value() {
            let hit = if top.is_container_ref() || top.is_hash_entry_ref_value() {
                self.nqp_istype_site_hit(&top.deref_container(), site)
            } else {
                self.nqp_istype_site_hit(top, site)
            };
            if let Some(answer) = hit {
                loan_env!(self, set_pending_callsite_line(None));
                crate::vm::vm_stats::record_function_dispatch();
                if let Some(slot) = self.stack.last_mut() {
                    *slot = Value::int(i64::from(answer));
                }
                return Ok(());
            }
        }
        self.sync_source_line(code, ip);
        let Some(top) = self.stack.last() else {
            return Err(RuntimeError::new("Interpreter stack underflow in NqpOp"));
        };
        // The general op unwraps a `VarRef` and FETCHes a `Proxy`; a
        // container is only dereferenced, as `exec_nqp_istype_op` does. A
        // value with a built-in kind is never a Failure, so `use fatal` has
        // nothing to explode on the fast path.
        if top.as_varref().is_none() && !top.is_proxy_value() {
            let answer = if top.is_container_ref() || top.is_hash_entry_ref_value() {
                let v = top.deref_container();
                self.nqp_istype_site_answer(&v, site)
            } else {
                // Moved off the stack rather than cloned: the answer replaces
                // it anyway, so a heap operand costs no refcount bump and drop.
                match self.stack.pop() {
                    Some(v) => {
                        let answer = self.nqp_istype_site_answer(&v, site);
                        self.stack.push(v);
                        answer
                    }
                    None => None,
                }
            };
            if let Some(answer) = answer {
                loan_env!(self, set_pending_callsite_line(None));
                crate::vm::vm_stats::record_function_dispatch();
                if let Some(slot) = self.stack.last_mut() {
                    *slot = Value::int(i64::from(answer));
                }
                return Ok(());
            }
        }
        static ISTYPE: std::sync::OnceLock<Option<u16>> = std::sync::OnceLock::new();
        let Some(id) = *ISTYPE.get_or_init(|| crate::runtime::nqp_op_ids::nqp_op_id("istype"))
        else {
            return Err(RuntimeError::new("nqp::istype is not registered"));
        };
        self.stack.push(site.ty.clone());
        self.explode_if_fatal_failure_in_call_args("istype", 2)?;
        if let Err(e) = self.exec_nqp_op(id, 2) {
            // As for `NqpOp`: record where a resumable control signal resumes.
            if !e.is_resume() && self.resume_ip.is_none() {
                self.resume_ip = Some((Self::resume_code_fp(code), ip + 1));
            }
            return Err(e);
        }
        Ok(())
    }
}
