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

/// A captured local the lane installs: its name and value.
type CapturedLocal = (Symbol, Value);
/// An installed captured local: its name, the binding it shadowed, and the
/// value installed (to tell an untouched install from a rebinding).
type DirectInstall = (Symbol, Option<Value>, Value);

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
            ..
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
        let rhs_names =
            crate::vm::vm_smartmatch_sync::smartmatch_rhs_names(code, rhs_start, rhs_end);
        if !rhs_names.adverb.is_empty()
            || (!rhs_names.sync.is_empty()
                && !self.lone_regex_closure_covers(code, rhs_start, rhs_end, &rhs_names.sync))
        {
            return Ok(false);
        }
        let left = self.stack.pop().unwrap();
        self.coherence.pending_local_updates.clear();
        let facts = crate::vm::vm_regex_literal_facts::regex_literal_facts(code, *const_idx);
        let literal = &code.constants[*const_idx as usize];
        // A literal that captures nothing evaluates to a fresh copy of the
        // constant (`capture_regex_closure`), whose only distinguishing mark
        // is its identity. The match consumes the value and never exposes it
        // (the Match does not hold its regex), so match the constant itself.
        // One that captures only set locals has them installed straight from
        // their slots (`pure_regex_direct_captures`).
        let direct = if facts.has_code {
            None
        } else if captures.is_empty() {
            Some((None, None))
        } else {
            self.pure_regex_direct_captures(code, literal, captures, facts)
                .map(|(v, installs)| (Some(v), Some(installs)))
        };
        let captured;
        let (right, direct_saved): (&Value, Option<Option<Vec<DirectInstall>>>) = match direct {
            Some((value, installs)) => {
                let right = match value {
                    Some(v) => {
                        captured = v;
                        &captured
                    }
                    None => literal,
                };
                let saved = installs.map(|installs| {
                    installs
                        .into_iter()
                        .map(|(sym, v)| {
                            let shadowed = self.env().get_sym(sym).cloned();
                            self.env_mut().insert_sym(sym, v.clone());
                            (sym, shadowed, v)
                        })
                        .collect()
                });
                (right, Some(saved))
            }
            None => {
                captured = self.capture_regex_closure(code, literal, None, captures, facts);
                (&captured, None)
            }
        };
        // `$_ ~~ /…/` (and a bare `/…/`) already has its subject as the topic,
        // possibly through an aliasing cell that must stay bound.
        let lhs_is_topic = lhs_var.is_some_and(|v| v == "_");
        // A literal that names nothing and runs no user code (no code block,
        // subrule or interpolation) cannot observe the topic: leave it be.
        let unobservable_topic = captures.is_empty() && facts.runs_no_user_code;
        let topic = crate::symbol::wk::topic();
        let saved_topic = if lhs_is_topic || unobservable_topic {
            None
        } else {
            let saved = self.env().get_sym(topic).cloned();
            self.env_mut().insert_sym(topic, left.clone());
            Some(saved)
        };
        let matched = match direct_saved {
            Some(saved) => {
                let matched = self.regex_single_match(&left, right, false);
                // Put back what the installs shadowed, unless something
                // rebound the name meanwhile (a closure write; see
                // `uninstall_regex_closure_scope`).
                for (sym, shadowed, installed) in saved.into_iter().flatten() {
                    if self
                        .env()
                        .get_sym(sym)
                        .is_none_or(|now| !now.same_binding(&installed))
                    {
                        continue;
                    }
                    match shadowed {
                        Some(v) => self.env_mut().insert_sym(sym, v),
                        None => self.env_mut().remove_sym(sym),
                    };
                }
                matched
            }
            None => {
                let closure_scope = self.install_regex_closure_scope(right);
                let matched = self.regex_single_match(&left, right, false);
                self.uninstall_regex_closure_scope(closure_scope);
                matched
            }
        };
        let regex_err = crate::runtime::runtime_init::take_pending_regex_error();
        if let Some(saved) = saved_topic {
            // A regex code block that assigned `$_` assigned the LHS. Only
            // the literal's own code can: a subrule's code has its own `$_`.
            if facts.has_code
                && regex_err.is_none()
                && let Some(var_name) = lhs_var
            {
                let topic_after = self
                    .env()
                    .get_sym(topic)
                    .cloned()
                    .unwrap_or(Value::NIL)
                    .deref_container();
                if !(topic_after.same_binding(&left)
                    || crate::runtime::utils::values_identical(&topic_after, &left))
                {
                    self.smartmatch_lhs_writeback(
                        code,
                        var_name,
                        lhs_slot,
                        None,
                        topic_after,
                        false,
                    )?;
                }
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
        let slash = crate::vm::vm_helpers_junction::match_result_value(slash);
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

    /// The bindings a capturing literal's closure would carry, read straight
    /// from their slots, plus the value to match: the literal as
    /// `capture_regex_closure` would build it, minus the scope map. `None`
    /// when the closure would carry anything else (a slot-less or unset
    /// name, a cell-shared local, the defining unit for embedded code, the
    /// `MONKEY-SEE-NO-EVAL` pragma for an `<{ }>` block) or the pattern
    /// interpolates an array (whose expansion merges the literal's scope);
    /// the general capture then runs.
    ///
    /// The scope map is what made a capturing literal cost a `ValueMap`, a
    /// `String` key per name and an intern per name to install and again to
    /// restore, on every match (#19683). The pragma a non-empty scope also
    /// records is not needed here: the match runs in the frame that
    /// evaluated the literal, which answers `monkey_see_no_eval` the same way.
    // Cost: O(c), c = captured names.
    fn pure_regex_direct_captures(
        &self,
        code: &CompiledCode,
        literal: &Value,
        captures: &[(Symbol, u32)],
        facts: crate::opcode::RegexLiteralFacts,
    ) -> Option<(Value, Vec<CapturedLocal>)> {
        if facts.has_code || facts.has_eval_block {
            return None;
        }
        let ValueView::Regex(pattern) = literal.view() else {
            return None;
        };
        let mut installs = Vec::with_capacity(captures.len());
        for (sym, slot) in captures {
            if *slot == crate::opcode::NOT_A_LOCAL
                || *slot == crate::opcode::OUTER_STORE_ONLY
                || code.needs_cell_regex.contains(sym)
            {
                return None;
            }
            let v = self.locals.get(*slot as usize).filter(|v| !v.is_nil())?;
            installs.push((*sym, v.clone()));
        }
        // The source tree, kept exactly when `capture_regex_closure` keeps
        // it: for a pattern that interpolates no name, or a Regex value.
        let tree = literal.regex_source_tree_arc()?;
        let tree_facts =
            crate::runtime::regex::regex_value_memo::regex_value_facts(literal, &tree, &pattern);
        if tree_facts.contains_array_interpolation {
            return None;
        }
        let keep_tree = tree_facts.contains_regex_value_interpolation
            || tree_facts.interpolation_names.is_empty();
        let value = Value::regex_closure(
            std::sync::Arc::clone(&pattern),
            None,
            literal.regex_signature(),
            keep_tree.then_some(tree),
            None,
            literal.regex_declared_source_arc(),
        );
        if let Some(name) = literal.regex_name() {
            value.set_regex_name(name);
        }
        Some((value, installs))
    }
}
