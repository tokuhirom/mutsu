//! `OpCode::BindLocalAggregate` (ADR-9291 K0): `$t := @a` / `$t := %h`
//! between a plain, untyped scalar local and a plain `@`/`%` local of the
//! routine.
//!
//! The general bind store (`exec_set_local_op_store`, the named-source arm)
//! makes the two names share one `ContainerRef` cell around the aggregate:
//! it seats the cell in both slots and both env entries, records `$t` as
//! immutable in the readonly registry (a `$` bound to a non-Scalar
//! container), and points `$t`'s sigilless alias key at the source's name.
//! Run again with nothing changed in between, it writes every one of those
//! homes with what it already holds: a rebind inside a loop
//! (`nqp::while(..., ($last := @values))`) pays about 11k instructions per
//! iteration for no change.
//!
//! So the op first checks whether the bind is *settled*: both slots hold the
//! same writable cell around an `Array` / `Hash`, both env entries hold that
//! cell, the registry already says `$t` is immutable and says nothing about
//! the source, `$t`'s alias key names the source and the source has none of
//! its own, and no sigilless readonly key is set for `$t`. Then the general
//! store would change nothing, and the op returns. Anything else (the first
//! run, a slot with a name-based reader, `state` / `our`, a source that was
//! rebound or marked readonly, a target bound elsewhere since) runs the
//! seven ops the compiler fused.
//!
//! Debug builds run the general store on a settled bind too and assert that
//! it left every checked home as it was.

use super::*;
use crate::ast::ReadonlyKind;

impl Interpreter {
    /// Run `BindLocalAggregate { target, source, name_idx }`.
    // Cost: O(s + o) when settled, s = the chunk's `state` locals, o = its
    // `our` locals (both almost always empty), plus five env probes;
    // otherwise the general bind store's cost.
    pub(super) fn exec_bind_local_aggregate_op(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: (u32, bool),
    ) -> Result<(), RuntimeError> {
        if !self.aggregate_bind_settled(code, target as usize, source as usize) {
            return self.run_general_aggregate_bind(code, target, source, name_idx);
        }
        #[cfg(debug_assertions)]
        self.debug_settled_bind_unchanged(code, target, source, name_idx)?;
        Ok(())
    }

    /// Whether the general store would leave every home of both names as it
    /// is: see the module docs.
    // Cost: O(s + o) plus five env probes (see `exec_bind_local_aggregate_op`).
    fn aggregate_bind_settled(&self, code: &CompiledCode, target: usize, source: usize) -> bool {
        let synced = |i: usize| code.needs_env_sync.get(i).copied().unwrap_or(true);
        let hit = |s: usize| s == target || s == source;
        if synced(target)
            || synced(source)
            || code.state_locals.iter().any(|(s, _)| hit(*s))
            || code.our_locals.iter().any(|(s, _)| hit(*s))
        {
            return false;
        }
        let (Some(held), Some(bound)) = (self.locals.get(source), self.locals.get(target)) else {
            return false;
        };
        let (ValueView::ContainerRef(cell), ValueView::ContainerRef(bound_cell)) =
            (held.view(), bound.view())
        else {
            return false;
        };
        if !crate::gc::Gc::ptr_eq(&cell, &bound_cell) || cell.readonly_kind().is_some() {
            return false;
        }
        let holds_aggregate = matches!(
            cell.lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .view(),
            ValueView::Array(..) | ValueView::Hash(_)
        );
        if !holds_aggregate {
            return false;
        }
        let (Some(&target_sym), Some(&source_sym), Some(source_name)) = (
            code.locals_sym.get(target),
            code.locals_sym.get(source),
            code.locals.get(source),
        ) else {
            return false;
        };
        if self.lexicals.readonly_kind_sym(target_sym) != Some(ReadonlyKind::Immutable)
            || self.lexicals.readonly_kind_sym(source_sym).is_some()
        {
            return false;
        }
        let env = self.env();
        let holds_cell = |sym| {
            matches!(
                env.get_sym(sym).map(Value::view),
                Some(ValueView::ContainerRef(c)) if crate::gc::Gc::ptr_eq(&c, &cell)
            )
        };
        if !holds_cell(target_sym) || !holds_cell(source_sym) {
            return false;
        }
        let alias = |sym| {
            env.get_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(sym))
                .and_then(Value::as_str)
        };
        alias(target_sym) == Some(source_name.as_str())
            && alias(source_sym).is_none()
            && !(crate::env::sigilless_readonly_keys_possible()
                && env.contains_key_sym(
                    crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(target_sym),
                ))
    }

    /// The ops `BindLocalAggregate` fused, run in order.
    // Cost: the general bind store's.
    fn run_general_aggregate_bind(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        (name_idx, decont): (u32, bool),
    ) -> Result<(), RuntimeError> {
        self.scalar_bind_context().set(true);
        self.rebind_context().set(true);
        self.exec_get_local_op(code, source)?;
        if decont {
            self.exec_decont_op();
        }
        // `ContainerizePair`: a Pair value binds a Pair with a container
        // value, as the unfused sequence does.
        if let Some(val) = self.stack.pop() {
            let val = if val.is_any_pair_value()
                && let ValueView::Pair(k, v) = val.view()
            {
                Value::value_pair(Value::str(k.clone()), v.clone())
            } else {
                val
            };
            self.stack.push(val);
        }
        self.exec_wrap_var_ref_op_fetching(
            code,
            (name_idx, source, u32::MAX),
            false,
            false,
            false,
        )?;
        self.exec_set_local_op(code, target)?;
        self.publish_state_local(code, target);
        Ok(())
    }

    /// Debug builds: run the general store on a settled bind and assert that
    /// it left both slots, both env entries, both alias keys and both
    /// registry verdicts as they were.
    // Cost: the general bind store's (debug builds only).
    #[cfg(debug_assertions)]
    fn debug_settled_bind_unchanged(
        &mut self,
        code: &CompiledCode,
        target: u32,
        source: u32,
        name_idx: (u32, bool),
    ) -> Result<(), RuntimeError> {
        let before = self.settled_bind_homes(code, target as usize, source as usize);
        self.run_general_aggregate_bind(code, target, source, name_idx)?;
        let after = self.settled_bind_homes(code, target as usize, source as usize);
        debug_assert!(
            before == after,
            "BindLocalAggregate: the general store changed a settled bind: {before:?} -> {after:?}"
        );
        Ok(())
    }

    /// Debug builds: every home of the two names a settled bind checks, by
    /// identity.
    // Cost: O(1) env probes (debug builds only).
    #[cfg(debug_assertions)]
    fn settled_bind_homes(&self, code: &CompiledCode, target: usize, source: usize) -> BindHomes {
        let addr = |v: Option<&Value>| match v.map(Value::view) {
            Some(ValueView::ContainerRef(c)) => crate::gc::Gc::as_ptr(&c) as usize,
            Some(_) => 1,
            None => 0,
        };
        let sym = |i: usize| code.locals_sym.get(i).copied();
        let env = self.env();
        let env_at = |i: usize| sym(i).and_then(|s| env.get_sym(s));
        let alias = |i: usize| {
            sym(i).and_then(|s| {
                env.get_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(s))
                    .and_then(Value::as_str)
                    .map(str::to_string)
            })
        };
        BindHomes {
            slots: [addr(self.locals.get(target)), addr(self.locals.get(source))],
            env: [addr(env_at(target)), addr(env_at(source))],
            alias: [alias(target), alias(source)],
            registry: [
                sym(target).and_then(|s| self.lexicals.readonly_kind_sym(s)),
                sym(source).and_then(|s| self.lexicals.readonly_kind_sym(s)),
            ],
        }
    }
}

/// What a settled bind's check covers, for the debug cross-check.
#[cfg(debug_assertions)]
#[derive(PartialEq, Eq, Debug)]
struct BindHomes {
    slots: [usize; 2],
    env: [usize; 2],
    alias: [Option<String>; 2],
    registry: [Option<ReadonlyKind>; 2],
}
