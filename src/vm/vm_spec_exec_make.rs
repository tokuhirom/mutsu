//! The ops of a constructor-building method body in a compiled body
//! (ADR-22739 S3), as ML::TriesWithFrequencies' `make` spells them: named
//! Pairs, `@chars[*-1]` and `@chars[^(*-1)]`, `my %h = k => $v` and the
//! import checks of a scope with `use`s (`vm_spec_body_make`).

use super::vm_spec_exec::{SpecRun, SpecStack};
use super::*;

impl Interpreter {
    /// `key => v` as `MakeNamedArg` builds it for a value that is no
    /// variable reference (`exec_make_named_arg_op`). `None` for a
    /// `VarRef`, whose cell only the frame captures.
    // Cost: O(1).
    pub(super) fn spec_named_pair(stack: &mut SpecStack) -> Option<()> {
        if stack.peek(0)?.is_varref() {
            return None;
        }
        let right = stack.pop()?;
        let left = stack.pop()?.deitemize_element();
        let pair = match left.view() {
            ValueView::Str(_) => Value::pair_str_key(&left, right),
            _ => Value::value_pair(left, right),
        };
        stack.push(pair)
    }

    /// `%(k => v, ...)` of `n` keys as `MakeHash` builds it. `None`, with
    /// the stack as found, for a type-object key (its `.Str` warns or runs
    /// user code) or a Proxy value (its FETCH runs user code).
    // Cost: O(n).
    pub(super) fn spec_make_hash(&mut self, stack: &mut SpecStack, n: u16) -> Option<()> {
        let k = 2 * usize::from(n);
        let items = stack.top(k)?;
        if items
            .chunks(2)
            .any(|kv| matches!(kv[0].view(), ValueView::Package(_)) || kv[1].is_proxy_value())
        {
            return None;
        }
        let items = items.to_vec();
        let hash = self.make_hash_of_kv(&items).ok()?;
        stack.truncate(stack.len.checked_sub(k)?);
        stack.push(hash)
    }

    /// `@a[*-k]` / `@a[^(*-k)]` of the plain eager Array on top of the stack:
    /// the element at `len - k`, or the List of the elements before it, as
    /// the subscript reads the WhateverCode's answer
    /// (`try_index_from_end`). `None` for anything else.
    // Cost: O(1) for the element; O(len) for the List.
    pub(super) fn spec_from_end(
        &self,
        body: &CompiledCode,
        stack: &mut SpecStack,
        (k, upto, at): (u16, bool, u16),
    ) -> Option<()> {
        let at = usize::from(at);
        let mut index_at = at + 1;
        if let Some(&OpCode::LexImportBuiltinOp {
            chain_idx,
            name_idx,
        }) = body.ops.get(index_at)
        {
            if !self.spec_no_op_import(body, (chain_idx, name_idx)) {
                return None;
            }
            index_at += 1;
        }
        if (matches!(
            body.ops.get(index_at),
            Some(OpCode::IndexInvocantRef { .. })
        ) && crate::runtime::raw_invocant::any_raw_invocant_method_possible())
            || !self.dispatch.lexical_operator_scopes.is_empty()
            || !self.dispatch.user_declared_infix_ops.is_empty()
            || self.dispatch.skip_postcircumfix_overload
        {
            return None;
        }
        let target = stack.peek(0)?;
        if target.is_lazy_match_value() || crate::value::shaped_array::is_shaped_array(target) {
            return None;
        }
        let ValueView::Array(items, kind) = target.view() else {
            return None;
        };
        if kind.is_lazy() || items.is_lazy() {
            return None;
        }
        if self.user_subscript_routine_may_answer(true)
            && self.plain_list_skips_user_subscript(target) != Some(true)
        {
            return None;
        }
        let value = {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
            let i = items.len().checked_sub(usize::from(k))?;
            if upto {
                let plain = |e: &Value| e.is_inert_scalar_store_payload() && !e.is_nil();
                let head = items.get(..i)?;
                if !head.iter().all(plain) {
                    return None;
                }
                Value::array(head.to_vec())
            } else {
                items.plain_positional_read(kind, i64::try_from(i).ok()?)?
            }
        };
        stack.set_top(value)
    }

    /// `LexImportBuiltinOp` of constant `name` under import chain `chain`
    /// finds no operator: no import set binds one, or the site's memo knows
    /// this chain binds none (`exec_lex_import_builtin_op_site`). Or only
    /// NativeCall's `[ ]` over a `CArray`, which no subscript of a compiled
    /// body reads: each takes an Array or a List, or stops.
    // Cost: O(1).
    pub(super) fn spec_no_op_import(&self, body: &CompiledCode, (chain, name): (u32, u32)) -> bool {
        !crate::runtime::lexical_operator_import_flag::operator_import_possible()
            || self.module.lex_import_site_known_absent(body, chain, name)
            || self
                .module
                .lex_import_site_takes_carrays_only(body, chain, name)
    }

    /// `$o.x` of a plain object, or `T.x`, whose class (or an ancestor) declares
    /// `my $.x` / `our $.x` and no method or public attribute `x`: the
    /// class-scoped attribute's value, as the instance fallback reads it
    /// (`dispatch_instance_and_fallback`). `None` otherwise.
    // Cost: O(d), d = MRO depth.
    pub(super) fn spec_class_scoped_read(&mut self, target: &Value, name: Symbol) -> Option<Value> {
        let class = target
            .plain_instance_class()
            .or_else(|| target.package_symbol())?;
        if self.types.find_method_on(class)
            || self.types.method_wrapped_on(class, name)
            || self.has_user_method_memo(class, name)
            || self.has_public_accessor_memo(class, name)
        {
            return None;
        }
        let v = self
            .types
            .get_class_level_attr(class.as_str(), name.as_str())?;
        (v.is_inert_scalar_store_payload() && !v.is_nil()).then_some(v)
    }

    /// `Some` while import chain `chain` binds no operator named by constant
    /// `name` (`u32::MAX`: the site has no chain to ask).
    // Cost: O(c), c = the chain's import sets.
    pub(super) fn spec_no_infix_import(
        &self,
        body: &CompiledCode,
        (chain, name): (u32, u32),
    ) -> Option<()> {
        if chain == u32::MAX {
            return Some(());
        }
        let chain = body.lexical_import_chains.get(chain as usize)?;
        self.module
            .lexical_import_binding(chain, body.const_sym(name))
            .is_none()
            .then_some(())
    }

    /// `k => $v` that a hash declaration or a `push` copies: the Pair of the
    /// key and the value, while the import chain binds no `infix:<=>>`
    /// (`chain` is `u32::MAX` without the check).
    // Cost: O(c), c = the chain's import sets.
    pub(super) fn spec_pair_of(
        &self,
        body: &CompiledCode,
        stack: &mut SpecStack,
        (chain, name): (u32, u32),
    ) -> Option<()> {
        self.spec_no_infix_import(body, (chain, name))?;
        let [left, right] = stack.top(2)? else {
            return None;
        };
        if !matches!(left.view(), ValueView::Str(_))
            || !(right.is_container_ref() || plain_value(right))
        {
            return None;
        }
        let right = stack.pop()?;
        let left = stack.pop()?;
        stack.push(Value::value_pair(left, right))
    }

    /// The name of the body's `my %h` `k`, when the frame's declaration lane
    /// would take its store (`exec_set_local_decl_hash_fast`).
    // Cost: O(1).
    pub(super) fn spec_hash_decl_name<'a>(&self, run: &SpecRun<'a>, k: u8) -> Option<&'a str> {
        let slot = *run.spec.local_slots.get(usize::from(k))? as usize;
        let name = run.body.locals.get(slot)?;
        let sym = run.body.locals_sym.get(slot).copied()?;
        let bits = run.body.env_free_decl_static(slot);
        let refused =
            bits & (crate::opcode::ENV_FREE_DECL_HASH | crate::opcode::ENV_FREE_DECL_CELLED) == 0
                || !self.env_free_name_checks(
                    run.body,
                    name,
                    slot,
                    (bits & crate::opcode::ENV_FREE_DECL_LEAN_TERM != 0, false),
                )
                || (crate::symbol::maybe_env_key(sym)
                    && if bits & crate::opcode::ENV_FREE_DECL_HASH_SYNCED != 0 {
                        self.env()
                            .get_for(name, Some(sym))
                            .is_some_and(Value::is_container_ref)
                    } else {
                        self.env().contains_key_sym(sym)
                    });
        (!refused).then_some(name.as_str())
    }

    /// `my %h = e` into the body's `my` `k`: a fresh Hash of `v`, a Pair with
    /// a `Str` key and a plain value or a plain hash, as the frame's
    /// declaration lane stores it (`exec_set_local_decl_hash_fast`).
    // Cost: O(1) for a Pair; O(n) for a hash of n entries.
    pub(super) fn spec_hash_decl(&self, run: &SpecRun<'_>, k: u8, v: &Value) -> Option<Value> {
        let name = self.spec_hash_decl_name(run, k)?;
        if matches!(v.view(), ValueView::Hash(_)) {
            // `my %h = <hash>`: the entries copied, read from the snapshot
            // the frame's lane takes of a hash another thread shares.
            let snapshot = crate::value::container_read::shared_snapshot(v);
            let mut hash = crate::vm::vm_decl_hash_lane::plain_hash_copy(
                snapshot.as_ref().unwrap_or(v),
                None,
            )?;
            hash.stamp_descriptor_name(name);
            return Some(hash);
        }
        let (ValueView::Pair(_, value) | ValueView::ValuePair(_, value)) = v.view() else {
            return None;
        };
        if !plain_value(value) {
            return None;
        }
        let mut hash = crate::runtime::utils::coerce_to_hash(v.clone());
        hash.stamp_descriptor_name(name);
        Some(hash)
    }
}

/// A value a `$` scalar or a Hash entry store keeps exactly as it is: a
/// plain value or a plain object, not `Nil`.
// Cost: O(1).
fn plain_value(v: &Value) -> bool {
    (v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload()) && !v.is_nil()
}
