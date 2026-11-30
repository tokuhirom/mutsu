//! The `$str ~~ /literal/` lane of `SmartMatchExpr` (#19683).
//!
//! The general op serves every RHS shape: type objects, `s///` and `tr///`,
//! a bare `$_`, a Proxy, a junction, a computed regex. A plain regex literal
//! (the compiler's `rhs_pure_regex`) matched against a `Str` needs none of
//! that machinery, which cost more instructions per match than the matcher on
//! the short-subject bench rows:
//!
//! * the RHS is one `LoadRegexClosure`, built here directly instead of through
//!   a nested `run_range`;
//! * nothing destructive runs, so the readonly override of `$_` (which exists
//!   for `s///` against an aliased variable) is not installed;
//! * the value cannot be a Proxy, a lazy thunk, an IO::Path or a junction, and
//!   a regex is never a native type object, so those probes and the three
//!   dispatch layers between the op and the matcher are skipped;
//! * `$_` is topicalized once, to the LHS itself, for the whole match, as
//!   rakudo does (`~~` binds the topic; the matcher used to re-install the
//!   stringified subject over it and restore it again).
//!
//! What stays is what is observable: `$_` is the LHS during the match (and a
//! regex code block that assigns it writes back to the LHS variable, as the
//! general op does for `s///`), the defining scope's captured lexicals are
//! installed, `$/` and the capture variables are bound, and the caller's
//! slots are written through when the match ran code that wrote them.

use super::*;

impl Interpreter {
    /// Run `SmartMatchExpr` through the pure-regex lane when it applies.
    /// Returns `Ok(false)`, having changed nothing, when it does not.
    // Cost: O(c) + the match, c = names the literal captures from its scope.
    pub(super) fn try_smart_match_pure_regex_lane(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        rhs_end: u32,
        negate: bool,
        lhs: Option<&crate::opcode::SmartMatchLhs>,
        rhs_is_match_regex: bool,
    ) -> Result<bool, RuntimeError> {
        use crate::opcode::SmartMatchLhs;
        let rhs_start = *ip + 1;
        let rhs_end = rhs_end as usize;
        if rhs_end != rhs_start + 1 {
            return Ok(false);
        }
        let Some(OpCode::LoadRegexClosure {
            const_idx,
            topic: None,
            captures,
        }) = code.ops.get(rhs_start)
        else {
            return Ok(false);
        };
        let (lhs_var, lhs_slot) = match lhs {
            None => (None, None),
            Some(SmartMatchLhs::Var { name, slot, .. }) => (Some(name), *slot),
            Some(_) => return Ok(false),
        };
        // A `Str` subject only: anything else may need coercion, element-wise
        // matching (lists, hashes), autothreading or a FETCH.
        if !self
            .stack
            .last()
            .is_some_and(|v| matches!(v.view(), ValueView::Str(_)))
        {
            return Ok(false);
        }
        // Names the pattern interpolates must reach the engine; the literal's
        // closure carries them only when each is captured from a set slot.
        // Otherwise the general op publishes them.
        let rhs_names = Self::smartmatch_rhs_names(code, rhs_start, rhs_end);
        if !rhs_names.adverb.is_empty()
            || (!rhs_names.sync.is_empty()
                && !self.lone_regex_closure_covers(code, rhs_start, rhs_end, &rhs_names.sync))
        {
            return Ok(false);
        }
        let left = self.stack.pop().unwrap();
        self.pending_local_updates.clear();
        let facts = Self::regex_literal_facts(code, *const_idx);
        let right = self.capture_regex_closure(
            code,
            &code.constants[*const_idx as usize],
            None,
            captures,
            facts,
        );
        // `$_ ~~ /…/` (and a bare `/…/`) already has its subject as the topic,
        // possibly through an aliasing cell that must stay bound.
        let lhs_is_topic = lhs_var.is_some_and(|v| v == "_");
        let topic = crate::symbol::wk::topic();
        let saved_topic = if lhs_is_topic {
            None
        } else {
            let saved = self.env().get_sym(topic).cloned();
            self.env_mut().insert_sym(topic, left.clone());
            Some(saved)
        };
        let closure_scope = self.install_regex_closure_scope(&right);
        let matched = self.regex_single_match(&left, &right, false);
        self.uninstall_regex_closure_scope(closure_scope);
        let regex_err = crate::runtime::Interpreter::take_pending_regex_error();
        if let Some(saved) = saved_topic {
            // A regex code block that assigned `$_` assigned the LHS.
            let topic_after = self
                .env()
                .get_sym(topic)
                .cloned()
                .unwrap_or(Value::NIL)
                .deref_container();
            if regex_err.is_none()
                && let Some(var_name) = lhs_var
                && !(topic_after.same_binding(&left)
                    || crate::runtime::utils::values_identical(&topic_after, &left))
            {
                self.smartmatch_lhs_writeback(code, var_name, lhs_slot, None, topic_after, false);
            }
            match saved {
                Some(v) => self.env_mut().insert_sym(topic, v),
                None => self.env_mut().remove_sym(topic),
            };
        }
        if let Some(err) = regex_err {
            return Err(err);
        }
        // `~~` against a regex answers the Match (`$/`), Nil on failure, or
        // False for a failed `m//`; `!~~` answers the negated truth.
        let slash = self
            .env()
            .get_sym(crate::symbol::wk::match_var())
            .cloned()
            .unwrap_or(Value::NIL);
        let slash = if slash.is_container_ref() {
            slash.into_deref()
        } else {
            slash
        };
        let out = if negate {
            Value::truth(!matched)
        } else if matched || !(rhs_is_match_regex && slash.is_nil()) {
            slash
        } else {
            Value::FALSE
        };
        self.stack.push(out);
        self.finish_smartmatch(code, true);
        *ip = rhs_end;
        Ok(true)
    }
}
