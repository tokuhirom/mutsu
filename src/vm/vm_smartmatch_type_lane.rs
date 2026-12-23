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
            [OpCode::GetBareWord(name_idx)] => self.smartmatch_rhs_word_type(code, *name_idx, None),
            // A type name the compiler resolved to a lexical term (an
            // imported `CArray`): reading it runs no code.
            [OpCode::GetGlobal(name_idx)] if code.const_sym(*name_idx).with_str(is_term_name) => {
                global_type_term(self, code, *name_idx)
            }
            // The same term the compiler gave a local slot.
            [OpCode::GetLocal(slot)] => self.local_type_term(code, *slot),
            [
                OpCode::LexImportCall { chain_idx },
                OpCode::GetBareWord(name_idx),
            ] => self.smartmatch_rhs_word_type(code, *name_idx, Some(*chain_idx)),
            [
                rest @ ..,
                OpCode::Index {
                    is_positional: true,
                },
            ] => {
                // `C[T]`: each name a bare word (behind its import chain),
                // then the subscript (behind the operator's import probe).
                let rest = match rest {
                    [words @ .., OpCode::LexImportBuiltinOp { name_idx, .. }]
                        if code.const_sym(*name_idx).as_str() == "postcircumfix:<[ ]>" =>
                    {
                        words
                    }
                    words => words,
                };
                let (base, rest) = match rest {
                    [OpCode::GetGlobal(name), rest @ ..] => {
                        (global_type_term(self, code, *name)?, rest)
                    }
                    [OpCode::GetLocal(slot), rest @ ..] => {
                        (self.local_type_term(code, *slot)?, rest)
                    }
                    _ => {
                        let ((name, chain), rest) = bare_word_prefix(rest)?;
                        (self.smartmatch_rhs_word_type(code, name, chain)?, rest)
                    }
                };
                let ((arg, arg_chain), rest) = bare_word_prefix(rest)?;
                if !rest.is_empty() {
                    return None;
                }
                let arg = self.smartmatch_rhs_word_type(code, arg, arg_chain)?;
                self.smartmatch_rhs_parameterized_type(&base, &arg)
            }
            _ => None,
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

    /// `C[T]` on the right of a match, both bare type names: the type an
    /// earlier evaluation of the same parameterization built through `C`'s
    /// own `^parameterize` (`CArray[num64]`, #21074 Find-clusters). Rakudo
    /// resolves such a typename once, at compile time, and never dispatches
    /// it to a `postcircumfix:<[ ]>` candidate in scope, so a remembered
    /// type is the answer; a parameterization not seen yet takes the general
    /// op, which remembers it.
    // Cost: O(1) expected, one hash probe.
    fn smartmatch_rhs_parameterized_type(&self, base: &Value, arg: &Value) -> Option<Value> {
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
        // neither falls through to the `GetBareWord`. A miss that reads
        // nothing but the import tables is remembered at the site for the
        // tables' generation (#17876).
        if let Some(chain_idx) = chain_idx {
            let generation = self.module.lexical_imports.generation();
            if !code
                .bareword_sites
                .lexical_import_miss(name_idx as usize, chain_idx, generation)
            {
                let chain = code.lexical_import_chains.get(chain_idx as usize)?;
                let (bound, tables_only) = self.lexical_import_binds_bare_word(chain, name);
                if bound {
                    // A term a `sub EXPORT` hook bound to a type object
                    // (NativeCall's `CArray`) is pushed as it is: no code runs.
                    let term = self.lexical_import_hook_term(chain, name)?;
                    return matches!(term.view(), ValueView::Package(_)).then_some(term);
                }
                if tables_only {
                    code.bareword_sites.remember_lexical_import_miss(
                        code.constants.len(),
                        name_idx as usize,
                        chain_idx,
                        generation,
                    );
                }
            }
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
            return Ok(false);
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
        let may_fetch = left.is_proxy_value() || left.is_container_ref();
        // A Proxy's `.VAR` object is matched as the Proxy itself (#17459).
        let left = if left.is_proxy_var_object() {
            left
        } else {
            self.auto_fetch_proxy(&left)?
        };
        self.coherence.pending_local_updates.clear();
        // A native type or a remembered built-in scalar answer runs no code,
        // so, unless a FETCH ran, it leaves no caller state for the epilogue
        // below to write back.
        let answered = self
            .direct_native_lhs_match(lhs_var, boxed_native, native_declared, &left, &right)
            .or_else(|| self.instance_of_own_mixin_type(&left, &right))
            .or_else(|| {
                let ty = right.package_symbol()?;
                self.remembered_scalar_type_match(&left, ty)
                    .or_else(|| self.remembered_instance_type_match(&left, ty))
            });
        let answered = match answered {
            Some(answer) => Some(answer),
            None => self.builtin_list_against_user_class(&left, &right),
        };
        let out = match answered {
            Some(matched) if !may_fetch => {
                self.stack.push(Value::truth(matched != negate));
                *ip = rhs_end;
                return Ok(true);
            }
            Some(matched) => Value::truth(matched != negate),
            None => {
                let type_name = right.package_symbol();
                let left_for_memo = type_name.is_some().then(|| left.clone());
                let right_for_memo = right.clone();
                self.arm_type_lane_witness();
                let out = self.eval_smartmatch_with_junctions_ex(
                    left,
                    right,
                    negate,
                    rhs_is_match_regex,
                )?;
                if let (Some(type_name), Some(left)) = (type_name, left_for_memo) {
                    if left.is_builtin_scalar() {
                        self.remember_scalar_type_match(&left, type_name);
                    } else {
                        // `!~~` negated the protocol's answer.
                        let matched = out.truthy() != negate;
                        self.remember_instance_type_match(
                            &left,
                            &right_for_memo,
                            type_name,
                            matched,
                        );
                    }
                }
                out
            }
        };
        self.stack.push(out);
        // The general op's epilogue for a match that is not a pure regex: a
        // custom `ACCEPTS` / HOW `type_check` may have written caller state.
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
        *ip = rhs_end;
        Ok(true)
    }
}

/// A bare word's name constant and the import chain it is probed through.
type BareWordSite = (u32, Option<u32>);

/// A bare word at the head of `ops`, with the import chain it is probed
/// through: `(name constant, chain)` and the ops after it.
// Cost: O(1).
fn bare_word_prefix(ops: &[OpCode]) -> Option<(BareWordSite, &[OpCode])> {
    match ops {
        [
            OpCode::LexImportCall { chain_idx },
            OpCode::GetBareWord(name),
            rest @ ..,
        ] => Some(((*name, Some(*chain_idx)), rest)),
        [OpCode::GetBareWord(name), rest @ ..] => Some(((*name, None), rest)),
        _ => None,
    }
}

/// The type a parameterization's base names when the compiler resolved it
/// to a lexical term (`my constant CArray = NativeCall::Types::CArray`,
/// compiled to `GetGlobal`): the term's value, when it is a type object
/// held directly (no container, no Proxy that would run code).
// Cost: O(1) expected: a term-table and an `env` probe, then on a miss the
// chain's package, unit-lexical and `env` probes.
fn global_type_term(interp: &Interpreter, code: &CompiledCode, name_idx: u32) -> Option<Value> {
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
fn is_term_name(name: &str) -> bool {
    let name = name.strip_prefix('\\').unwrap_or(name);
    name.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}
