//! The type-object lane of `SmartMatchExpr`: `$x ~~ Foo` whose right side is
//! a bare type name that its site has already resolved to a type object.
//!
//! The general op topicalizes the left side, syncs the locals a regex on the
//! right might read, runs the right side as a nested range and then works out
//! whether that range modified the topic. None of it is observable when the
//! right side is a bare word that resolves to a type without running any
//! code: no routine is called, so nothing can read the topic or write a
//! caller variable while it is evaluated. Such a match is a type test, and
//! it was ~13K instructions for `$obj ~~ SomeRole` (#17331: Monad's
//! `self ~~ Monad::Maybe::Some` on every `is-some`).
//!
//! The lane answers only when the bare word's site memo
//! (`CompiledCode::bareword_sites`) holds a type for it under the same
//! conditions `GetBareWord` itself serves that memo, and no block-scoped `use`
//! binds the name as a term or routine. The match itself, and everything
//! after it, is the general op's own code.

use super::*;
use crate::value::JunctionKind;

impl Interpreter {
    /// The type object the right side of the `SmartMatchExpr` whose range is
    /// `[rhs_start, rhs_end)` evaluates to, when it is a bare word that
    /// resolves to that type without running code; `None` otherwise.
    // Cost: O(c) on a candidate site, c = the import sets of its chain (each
    // one hash probe), plus the bare-word memo's two `env` probes; O(1) for
    // any other right side.
    pub(super) fn smartmatch_rhs_type(
        &self,
        code: &CompiledCode,
        rhs_start: usize,
        rhs_end: usize,
    ) -> Option<Value> {
        match code.ops.get(rhs_start..rhs_end)? {
            [OpCode::GetBareWord(name_idx, _)] => {
                self.smartmatch_rhs_word_type(code, *name_idx, None)
            }
            // The word of a type that hides a term of the name.
            [op @ OpCode::GetGlobal(..)] if let Some(name_idx) = op.type_name_const() => {
                let sym = code.const_sym(name_idx);
                let bound = self.env().get_sym(sym)?.deref_container();
                matches!(bound.view(), ValueView::Package(_)).then_some(bound)
            }
            // A type name the compiler resolved to a lexical term (an
            // imported `CArray`): reading it runs no code.
            [OpCode::GetGlobal(name_idx, _)]
                if code.const_sym(*name_idx).with_str(is_term_name) =>
            {
                global_type_term(self, code, *name_idx)
            }
            // The same term the compiler gave a local slot.
            [OpCode::GetLocal(slot)] => self.local_type_term(code, *slot),
            // The same term a closure took along.
            [OpCode::GetUpvalue { index, name_idx }] => {
                self.upvalue_type_term(code, *index, *name_idx)
            }
            [
                OpCode::LexImportCall { chain_idx },
                OpCode::GetBareWord(name_idx, _),
            ] => self.smartmatch_rhs_word_type(code, *name_idx, Some(*chain_idx)),
            ops => {
                let (base, (arg, arg_chain)) = type_subscript(code, ops)?;
                let base = match base {
                    SubscriptBase::Term(name) => global_type_term(self, code, name)?,
                    SubscriptBase::Local(slot) => self.local_type_term(code, slot)?,
                    SubscriptBase::Upvalue { index, name_idx } => {
                        self.upvalue_type_term(code, index, name_idx)?
                    }
                    SubscriptBase::Word((name, chain)) => {
                        self.smartmatch_rhs_word_type(code, name, chain)?
                    }
                };
                let arg = self.smartmatch_rhs_word_type(code, arg, arg_chain)?;
                self.smartmatch_rhs_parameterized_type(&base, &arg)
            }
        }
    }

    /// The type object a sigilless term's local slot `slot` holds, when
    /// `GetLocal` would push exactly that word (no cell, no Proxy to FETCH).
    // Cost: O(1).
    fn local_type_term(&self, code: &CompiledCode, slot: u32) -> Option<Value> {
        let idx = slot as usize;
        if !code.locals.get(idx).is_some_and(|name| is_term_name(name)) {
            return None;
        }
        let value = self.get_local_fast_slot(code, idx)?;
        (value.is_plain_local_read() && matches!(value.view(), ValueView::Package(_)))
            .then(|| value.clone())
    }

    /// The type object of the sigilless term `name_idx` that the running
    /// closure took along as upvalue `index`, when `GetUpvalue` would push it
    /// without running code.
    // Cost: O(1); as `global_type_term` without an upvalue of its own.
    fn upvalue_type_term(&self, code: &CompiledCode, index: u32, name_idx: u32) -> Option<Value> {
        if !code.const_sym(name_idx).with_str(is_term_name)
            || !self.lexicals.escaping_our_lexical_names.is_empty()
        {
            return None;
        }
        let Some(Some(held)) = self.upvalues.get(index as usize) else {
            return global_type_term(self, code, name_idx);
        };
        let value = held.deref_container();
        matches!(value.view(), ValueView::Package(_)).then_some(value)
    }

    /// `C[T]` on the right of a match, both bare type names: the type an
    /// earlier evaluation of the same parameterization built through `C`'s
    /// own `^parameterize` (`CArray[num64]`, #21074 Find-clusters). Rakudo
    /// resolves such a typename once, at compile time, and never dispatches
    /// it to a `postcircumfix:<[ ]>` candidate in scope, so a remembered
    /// type is the answer; a parameterization not seen yet takes the general
    /// op, which remembers it.
    // Cost: O(1) expected, one hash probe.
    pub(super) fn smartmatch_rhs_parameterized_type(
        &self,
        base: &Value,
        arg: &Value,
    ) -> Option<Value> {
        let key = (base.package_symbol()?, arg.package_symbol()?);
        self.caches.meta_parameterized_by_sym.get(&key).cloned()
    }

    /// The type object the bare word constant `name_idx` (behind lexical
    /// import chain `chain_idx`, if any) evaluates to at this site, when it
    /// is a type name that resolves without running code.
    // Cost: as `smartmatch_rhs_type`.
    pub(super) fn smartmatch_rhs_word_type(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        chain_idx: Option<u32>,
    ) -> Option<Value> {
        let name = code.const_sym(name_idx);
        // `LexImportCall` runs a routine (a bare word with no arguments) or
        // pushes a hook-bound term when one of the chain's import sets binds
        // the name; either may observe the topic. Only a chain that binds
        // neither falls through to the `GetBareWord`.
        if let Some(chain_idx) = chain_idx
            && !self.imports_leave_bare_word(code, name_idx, chain_idx)
        {
            // A term a `sub EXPORT` hook bound to a type object
            // (NativeCall's `CArray`) is pushed as it is: no code runs.
            let chain = code.lexical_import_chains.get(chain_idx as usize)?;
            let term = self.lexical_import_hook_term(chain, name)?;
            return matches!(term.view(), ValueView::Package(_)).then_some(term);
        }
        // What `exec_get_bare_word_op` serves from its memo, under its own
        // conditions (a block's lexical type is no answer once the block has
        // exited, #18217). Only a type object: a memoized constant term (a
        // `Regex`, say) takes the general op, whose match may bind `$/`.
        let value = self.bare_word_memo_answer(code, name_idx)?;
        matches!(value.view(), ValueView::Package(_)).then_some(value)
    }

    /// Run the `SmartMatchExpr` at `*ip` through the type lane (see the module
    /// docs). `Ok(false)`, having done nothing, when its right side does not
    /// qualify.
    // Cost: the bare-word probe above plus the type test itself (see
    // `eval_smartmatch_with_junctions_ex`).
    pub(super) fn try_smart_match_type_lane(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        rhs_end: u32,
        lhs: Option<&crate::opcode::SmartMatchLhs>,
        (negate, rhs_is_match_regex): (bool, bool),
    ) -> Result<bool, RuntimeError> {
        let rhs_start = *ip + 1;
        let rhs_end = rhs_end as usize;
        let Some(right) = self.smartmatch_rhs_type(code, rhs_start, rhs_end) else {
            return self.try_smart_match_type_junction_lane(
                code,
                ip,
                rhs_end,
                (negate, rhs_is_match_regex),
            );
        };
        let (lhs_var, boxed_native, native_declared) = match lhs {
            Some(crate::opcode::SmartMatchLhs::Var {
                name,
                boxed_native,
                native_declared,
                ..
            }) => (Some(name), *boxed_native, native_declared.as_deref()),
            _ => (None, false, None),
        };
        // As the general op: the left side is read, so a `Proxy` FETCHes.
        let left = self.stack.pop().unwrap_or(Value::NIL);
        // A FETCH runs code, which may leave caller state to write back.
        let may_fetch = left.is_proxy_value()
            || (left.is_container_ref() && left.deref_container().is_proxy_value());
        // A Proxy's `.VAR` object is matched as the Proxy itself (#17459).
        let left = if left.is_proxy_var_object() {
            left
        } else {
            self.auto_fetch_proxy(&left)?
        };
        self.coherence.pending_local_updates.clear();
        let lhs = (lhs_var, boxed_native, native_declared);
        let (out, ran_no_code) =
            self.type_lane_answer(left, right, lhs, (negate, rhs_is_match_regex))?;
        self.stack.push(out);
        *ip = rhs_end;
        if !ran_no_code || may_fetch {
            self.type_lane_write_back(code);
        }
        Ok(true)
    }

    /// `$x ~~ (A | B | C)` whose alternatives are all bare type names: the
    /// type tests in order, up to the one that decides, with no junction
    /// built. Reading the names runs no code, and neither does joining them
    /// while no routine of the operator's name is declared.
    // Cost: O(k) expected, k = alternatives tested, plus each full match.
    fn try_smart_match_type_junction_lane(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        rhs_end: usize,
        (negate, rhs_is_match_regex): (bool, bool),
    ) -> Result<bool, RuntimeError> {
        let Some((op, mut words)) = code
            .ops
            .get(*ip + 1..rhs_end)
            .and_then(|ops| ops.split_last())
        else {
            return Ok(false);
        };
        let Some((kind, count, operator)) = type_junction(op) else {
            return Ok(false);
        };
        // A junction on the left may thread first; a container is read by the
        // general op.
        if self.stack.last().is_none_or(|left| {
            left.is_proxy_value()
                || left.is_container_ref()
                || matches!(left.view(), ValueView::Junction { .. })
        }) || self.has_declared_function_cached_sym(operator.as_str(), operator)
            || self.has_multi_candidates_cached_sym(operator)
        {
            return Ok(false);
        }
        let mut types = Vec::with_capacity(count);
        while !words.is_empty() {
            let Some(((name, chain), rest)) = bare_word_prefix(words) else {
                return Ok(false);
            };
            let Some(ty) = self.smartmatch_rhs_word_type(code, name, chain) else {
                return Ok(false);
            };
            types.push(ty);
            words = rest;
        }
        if types.len() != count {
            return Ok(false);
        }
        let left = self.stack.pop().unwrap_or(Value::NIL);
        self.coherence.pending_local_updates.clear();
        let decides = matches!(kind, JunctionKind::Any);
        let mut matched = !decides;
        let mut ran_no_code = true;
        for ty in types {
            let (answer, quiet) = self.type_lane_answer(
                left.clone(),
                ty,
                (None, false, None),
                (false, rhs_is_match_regex),
            )?;
            ran_no_code &= quiet;
            if answer.truthy() == decides {
                matched = decides;
                break;
            }
        }
        self.stack.push(Value::truth(matched != negate));
        *ip = rhs_end;
        if !ran_no_code {
            self.type_lane_write_back(code);
        }
        Ok(true)
    }

    /// The smartmatch of `left` against the type object `right`, and whether
    /// it was answered without running code. A native type or a remembered
    /// answer runs none, so it leaves no caller state to write back.
    // Cost: O(1) expected for a remembered answer, times the eigenstates of a
    // junction `left`; otherwise `eval_smartmatch_with_junctions_ex`'s.
    pub(super) fn type_lane_answer(
        &mut self,
        left: Value,
        right: Value,
        (lhs_var, boxed_native, native_declared): (Option<&String>, bool, Option<&str>),
        (negate, rhs_is_match_regex): (bool, bool),
    ) -> Result<(Value, bool), RuntimeError> {
        // The match threads over a junction, unless the type takes one.
        if let ValueView::Junction { kind, values } = left.view() {
            if let Some(matched) = self.junction_topic_match(&left, &right)? {
                return Ok((Value::truth(matched != negate), false));
            }
            let (mut held, mut ran_no_code) = (0, true);
            for eigenstate in values.iter() {
                let (answer, quiet) = self.type_lane_answer(
                    eigenstate.clone(),
                    right.clone(),
                    (None, false, None),
                    (false, rhs_is_match_regex),
                )?;
                held += usize::from(answer.truthy());
                ran_no_code &= quiet;
            }
            let matched = match kind {
                JunctionKind::Any => held > 0,
                JunctionKind::All => held == values.len(),
                JunctionKind::One => held == 1,
                JunctionKind::None => held == 0,
            };
            return Ok((Value::truth(matched != negate), ran_no_code));
        }
        // A captured variable answers with its container: what is remembered
        // is keyed by the value in it.
        let seen = left.deref_container();
        let answered = self
            .direct_native_lhs_match(lhs_var, boxed_native, native_declared, &left, &right)
            .or_else(|| self.remembered_mixin_type_match(&seen, &right))
            .or_else(|| {
                let ty = right.package_symbol()?;
                self.remembered_scalar_type_match(&seen, ty)
                    .or_else(|| self.remembered_instance_type_match(&seen, ty))
            });
        let answered = match answered {
            Some(answer) => Some(answer),
            None => self.builtin_list_against_user_class(&seen, &right),
        };
        if let Some(matched) = answered {
            return Ok((Value::truth(matched != negate), true));
        }
        let type_name = right.package_symbol();
        let right_for_memo = right.clone();
        self.arm_type_lane_witness();
        let out =
            self.eval_smartmatch_with_junctions_ex(left, right, negate, rhs_is_match_regex)?;
        if type_name.is_some() || right_for_memo.is_mixin_value() {
            let left = seen;
            // `!~~` negated the protocol's answer.
            let matched = out.truthy() != negate;
            let Some(type_name) = type_name else {
                self.remember_mixin_type_match(&left, &right_for_memo, matched);
                return Ok((out, false));
            };
            if left.is_builtin_scalar()
                || left.is_array_view_value()
                || left.is_hash_view_value()
                || left.is_seq_value()
            {
                self.remember_scalar_type_match(&left, type_name, matched);
            } else {
                self.remember_instance_type_match(&left, &right_for_memo, type_name, matched);
            }
        }
        Ok((out, false))
    }

    /// The general op's epilogue for a match that is not a pure regex: a
    /// custom `ACCEPTS` / HOW `type_check` may have written caller state.
    // Cost: O(w + m), w = written names, m = the frame's match-name slots.
    fn type_lane_write_back(&mut self, code: &CompiledCode) {
        if !code.match_name_local_slots().is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            let written: std::collections::HashSet<String> = self
                .coherence
                .pending_local_updates
                .iter()
                .map(|(n, _)| n.clone())
                .collect();
            self.writeback_match_locals(code, &written);
            for name in &written {
                let is_match_name =
                    name == "/" || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()));
                if is_match_name || self.find_local_slot(code, name).is_some() {
                    continue;
                }
                self.record_caller_var_writeback(name);
            }
        }
        self.coherence.pending_local_updates.clear();
        self.apply_pending_caller_var_writeback(code);
    }
}

/// Whether `left ~~ RHS` is a junction in a scalar variable against the type
/// `Mu` under its own name. rakudo's optimizer answers `$x ~~ Mu` with a plain
/// type check, so the junction is not threaded over: it is `True` for
/// `none(42)` too. An alias of `Mu` and any other left side thread as usual
/// (`none(42) ~~ Mu` is `False`). `rhs` is the right side's code.
// Cost: O(1), plus O(n) for a junction, n = length of the variable's name.
pub(super) fn is_junction_var_against_mu(
    code: &CompiledCode,
    left: &Value,
    lhs: Option<&crate::opcode::SmartMatchLhs>,
    rhs: &[OpCode],
) -> bool {
    let is_junction = |v: &Value| matches!(v.view(), ValueView::Junction { .. });
    (is_junction(left) || (left.is_container_ref() && is_junction(&left.deref_container())))
        && matches!(lhs, Some(crate::opcode::SmartMatchLhs::Var { name, .. })
            if is_plain_scalar_name(name))
        && matches!(bare_word_prefix(rhs), Some(((name, _), []))
            if code.const_sym(name) == crate::sym!("Mu"))
}

/// Whether the variable `name` (without its `$`) has no twigil and no package.
// Cost: O(n), n = length of the name.
fn is_plain_scalar_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !crate::qualified::is_qualified_str(name)
}

/// A bare word's name constant and the import chain it is probed through.
type BareWordSite = (u32, Option<u32>);

/// The kind, the number of operands and the operator of an op that joins type
/// words on the right of a match.
// Cost: O(1).
pub(super) fn type_junction(op: &OpCode) -> Option<(JunctionKind, usize, Symbol)> {
    match op {
        OpCode::JunctionAny => Some((JunctionKind::Any, 2, crate::sym!("infix:<|>"))),
        OpCode::JunctionAnyN(n) => Some((JunctionKind::Any, *n as usize, crate::sym!("infix:<|>"))),
        OpCode::JunctionAll => Some((JunctionKind::All, 2, crate::sym!("infix:<&>"))),
        OpCode::JunctionAllN(n) => Some((JunctionKind::All, *n as usize, crate::sym!("infix:<&>"))),
        _ => None,
    }
}

/// A bare word at the head of `ops`, with the import chain it is probed
/// through: `(name constant, chain)` and the ops after it.
// Cost: O(1).
pub(super) fn bare_word_prefix(ops: &[OpCode]) -> Option<(BareWordSite, &[OpCode])> {
    match ops {
        [
            OpCode::LexImportCall { chain_idx },
            OpCode::GetBareWord(name, _),
            rest @ ..,
        ] => Some(((*name, Some(*chain_idx)), rest)),
        [OpCode::GetBareWord(name, _), rest @ ..] => Some(((*name, None), rest)),
        _ => None,
    }
}

/// What names the base type `C` of a `C[T]`.
pub(super) enum SubscriptBase {
    /// A lexical term, by its name constant (`GetGlobal`).
    Term(u32),
    /// The same term in a local slot.
    Local(u32),
    /// The same term a closure took along.
    Upvalue {
        index: u32,
        name_idx: u32,
    },
    Word(BareWordSite),
}

/// The base and the argument of `ops` when they are a whole `C[T]` of two
/// type names: each name a bare word (behind its import chain) or a term,
/// then the subscript (behind the operator's import probe and the op that
/// makes a type name's subscript parameterize: both words are type objects
/// here), as a value or as the receiver of a call.
// Cost: O(1).
pub(super) fn type_subscript(
    code: &CompiledCode,
    ops: &[OpCode],
) -> Option<(SubscriptBase, BareWordSite)> {
    let (
        OpCode::Index {
            is_positional: true,
        }
        | OpCode::IndexInvocantRef {
            is_positional: true,
            ..
        },
        rest,
    ) = ops.split_last()?
    else {
        return None;
    };
    let rest = match rest {
        [words @ .., OpCode::LexImportBuiltinOp { name_idx, .. }]
            if code.const_sym(*name_idx).as_str() == "postcircumfix:<[ ]>" =>
        {
            words
        }
        words => words,
    };
    let rest = match rest {
        [words @ .., OpCode::TypeNameSubscript { .. }] => words,
        words => words,
    };
    let (base, rest) = match rest {
        [OpCode::GetGlobal(name, _), rest @ ..] if code.const_sym(*name).with_str(is_term_name) => {
            (SubscriptBase::Term(*name), rest)
        }
        [OpCode::GetLocal(slot), rest @ ..] => (SubscriptBase::Local(*slot), rest),
        [OpCode::GetUpvalue { index, name_idx }, rest @ ..]
            if code.const_sym(*name_idx).with_str(is_term_name) =>
        {
            (
                SubscriptBase::Upvalue {
                    index: *index,
                    name_idx: *name_idx,
                },
                rest,
            )
        }
        _ => {
            let (word, rest) = bare_word_prefix(rest)?;
            (SubscriptBase::Word(word), rest)
        }
    };
    match bare_word_prefix(rest)? {
        (arg, []) => Some((base, arg)),
        _ => None,
    }
}

/// Whether `ops` are a whole `C[T]` of two type names (`type_subscript`).
// Cost: O(1).
pub(super) fn is_type_subscript(code: &CompiledCode, ops: &[OpCode]) -> bool {
    type_subscript(code, ops).is_some()
}

/// The type a parameterization's base names when the compiler resolved it
/// to a lexical term (`my constant CArray = NativeCall::Types::CArray`,
/// compiled to `GetGlobal`): the term's value, when it is a type object
/// held directly (no container, no Proxy that would run code).
// Cost: O(1) expected: a term-table and an `env` probe, then on a miss the
// chain's package, unit-lexical and `env` probes.
pub(super) fn global_type_term(
    interp: &Interpreter,
    code: &CompiledCode,
    name_idx: u32,
) -> Option<Value> {
    let sym = code.const_sym(name_idx);
    // Read through the shared cell a captured term is boxed into, as
    // `constraint_type_value` does. A term a module routine reads from its
    // own compunit (the module's `use NativeCall` imports `CArray` there) is
    // in none of those stores while an importer runs the routine: `GetGlobal`
    // finds it further down its chain (`get_global_chain_value`), whose
    // read-only stores are asked here in the same order.
    let value = interp
        .type_name_binding_sym(sym.as_str(), sym)
        .or_else(|| {
            let name = sym.as_str();
            interp
                .escaping_our_read(name)
                .or_else(|| interp.eval_unit_package_capture(name))
                .or_else(|| interp.package_scope_lexical_in(code, name))
                .or_else(|| interp.get_env_with_main_alias_sym(name, sym))
        })?;
    let value = if value.is_container_ref() {
        value.deref_container()
    } else {
        value
    };
    matches!(value.view(), ValueView::Package(_)).then_some(value)
}

/// Whether `name` spells a sigilless term (`CArray`, `Foo::Bar`; a local
/// slot names one `\CArray`), not a variable.
// Cost: O(1).
pub(super) fn is_term_name(name: &str) -> bool {
    let name = name.strip_prefix('\\').unwrap_or(name);
    name.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}
