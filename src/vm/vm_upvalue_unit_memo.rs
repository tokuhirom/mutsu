//! A per-activation memo for `GetUpvalue`'s by-name fallback when it reads a
//! compunit's file-scope lexical (ADR-18244 stage B, #18274).
//!
//! A method body has no upvalue array: its free read of a file-scope `my` or
//! `my constant` (`$opt_v > 8 and progress(...)` in Text::CSV's `getline`)
//! compiles to `GetUpvalue`, falls back to the by-name chain, and walks
//! `get_env_with_main_alias_sym` -> `unit_lexical_slot` on every read: the
//! loop-parameter, alias, routine-scope and frame guards, then the compunit
//! bucket's two string-keyed probes. That is 1.6k-2.8k instructions per
//! read, where a local read is a slot load.
//!
//! The binding such a read resolves to is a cell of the `unit_lexicals`
//! store, and within one activation of the running routine it changes only
//! when the store does: every replacement of a binding goes through
//! `unit_lexicals_write` (or the world tables' write funnels), which bumps
//! [`Interpreter::trir_outer_cache_gen`]. The frame-dependent probes of the
//! chain (a capture linked to a code object, a routine-nested sub's alias,
//! the frame's own same-named binding) are fixed when the call is entered.
//! So the first read of an activation resolves the cell, and later reads of
//! the same site in the same activation read through it while the
//! generation holds and the guards that can change mid-call
//! (`lexsub_free_cache_guards_hold`: an rw-return context, an atomic
//! variable, a sigilless attribute alias, an escaping `our`, a running `for`
//! parameter of the name) still decline.
//!
//! Only a cell the chain provably answers from is kept: the read is of a
//! plain, unqualified scalar name, the running code does not scope it to an
//! enclosing routine, no alias of a routine-nested sub binds it, and the
//! store holds a `ContainerRef` cell for it. Every probe of
//! `get_env_with_main_alias_sym` ahead of `unit_scope_lexical` is then
//! excluded by the name's shape (`self`, a dynamic, an `@`/`%` name, a
//! qualified one) or by these tests. A debug build checks each fill against
//! the by-name read.
//!
//! The memo is a small direct-mapped table keyed by (invocation id, code
//! address, name constant). An invocation id is unique among live frames,
//! so a hit always belongs to the running activation; a stale entry of a
//! returned call is simply overwritten.

use super::*;

/// Entries in the memo; a collision only costs the by-name read.
const UNIT_READ_MEMO_SIZE: usize = 8;

/// One memo entry. `inv == 0` is an empty entry.
#[derive(Clone, Default)]
pub(crate) struct UnitReadMemoEntry {
    inv: u64,
    code: usize,
    name_idx: u32,
    generation: u64,
    /// The cell, or `None` when the read does not resolve to one this memo
    /// may keep: every read of the activation then takes the chain.
    cell: Option<Value>,
}

/// The table, boxed so the state struct does not carry it inline.
#[derive(Clone)]
pub(crate) struct UnitReadMemo(Box<[UnitReadMemoEntry; UNIT_READ_MEMO_SIZE]>);

impl Default for UnitReadMemo {
    fn default() -> Self {
        Self(Box::new(std::array::from_fn(|_| {
            UnitReadMemoEntry::default()
        })))
    }
}

/// What [`Interpreter::unit_read_memo_probe`] found for a read site.
pub(super) enum UnitReadProbe {
    /// The memo answers: the cell's current value.
    Hit(Value),
    /// No usable entry; resolve and record it in entry `usize`.
    Fill(usize),
    /// Not memoizable here (no routine frame, a block frame, or the site
    /// is known not to resolve to a cell): take the chain.
    Chain,
}

impl Interpreter {
    /// Look the read of `name_idx` at `code` up in the memo.
    // Cost: O(l), l = names of the running `for` parameters (the guards);
    // O(1) when none runs.
    #[inline]
    pub(super) fn unit_read_memo_probe(&self, code: &CompiledCode, name_idx: u32) -> UnitReadProbe {
        let Some(frame) = self.routine_stack().last() else {
            return UnitReadProbe::Chain;
        };
        if frame.is_block || frame.invocation_id == 0 {
            return UnitReadProbe::Chain;
        }
        let addr = std::ptr::from_ref(code) as usize;
        let i = Self::unit_read_memo_index(addr, name_idx);
        let e = &self.lexicals.unit_read_memo.0[i];
        if e.inv != frame.invocation_id || e.code != addr || e.name_idx != name_idx {
            return UnitReadProbe::Fill(i);
        }
        let Some(cell) = &e.cell else {
            return UnitReadProbe::Chain;
        };
        if e.generation != self.trir_outer_cache_gen()
            || !self.lexsub_free_cache_guards_hold(Self::const_str(code, name_idx))
        {
            return UnitReadProbe::Fill(i);
        }
        let val = cell.deref_clone();
        if Self::lex_free_servable(&val, crate::opcode::LexFreeKind::Scalar) {
            UnitReadProbe::Hit(val)
        } else {
            UnitReadProbe::Chain
        }
    }

    /// Resolve the read of `name_idx` at `code` for entry `i`: the file-scope
    /// lexical's cell and its current value when the chain provably answers
    /// from that cell; otherwise record that the site takes the chain and
    /// answer `None`.
    // Cost: as `unit_lexical_slot`.
    pub(super) fn unit_read_memo_fill(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        i: usize,
    ) -> Option<Value> {
        let frame = self.routine_stack().last()?;
        let inv = frame.invocation_id;
        let name = Self::const_str(code, name_idx);
        let sym = code.const_sym(name_idx);
        let cell = self
            .unit_read_cell(name, sym)
            .filter(|_| self.lexsub_free_cache_guards_hold(name));
        let val = cell
            .as_ref()
            .map(Value::deref_clone)
            .filter(|v| Self::lex_free_servable(v, crate::opcode::LexFreeKind::Scalar));
        let generation = self.trir_outer_cache_gen();
        self.lexicals.unit_read_memo.0[i] = UnitReadMemoEntry {
            inv,
            code: std::ptr::from_ref(code) as usize,
            name_idx,
            generation,
            cell: if val.is_some() { cell } else { None },
        };
        #[cfg(debug_assertions)]
        if let Some(v) = &val
            && !self.is_thread_clone()
            && !crate::value::container_lock::multi_mutator_threads_live()
            && !self.threads.shared_vars_active
        {
            let by_name = self
                .get_env_with_main_alias_sym(name, sym)
                .unwrap_or(Value::NIL);
            debug_assert!(
                by_name.same_binding(v),
                "GetUpvalue memo: the unit-lexical cell of `{name}` is not what the by-name read answers"
            );
        }
        val
    }

    /// The `unit_lexicals` cell a by-name read of the plain scalar `name`
    /// answers from, when it provably does (see the module docs).
    // Cost: as `unit_lexical_slot`.
    fn unit_read_cell(&self, name: &str, sym: crate::symbol::Symbol) -> Option<Value> {
        if name.is_empty()
            || name.starts_with(['@', '%', '&', '*', '?', '!', '.', '^', '=', '~'])
            || sym == crate::symbol::wk::self_()
            || sym == crate::symbol::wk::class_decl()
            || sym == crate::symbol::wk::role_decl()
            || crate::qualified::is_qualified(sym)
            || !self.lexicals.unit_lexicals.read().contains_name(name)
            || self.running_code_routine_scoped(name, Some(sym))
            || self.lexsub_alias_slot_sym(name, Some(sym)).is_some()
        {
            return None;
        }
        self.unit_lexical_slot(name, Some(sym))
            .filter(Value::is_container_ref)
    }

    /// The memo entry a read site maps to.
    // Cost: O(1).
    #[inline]
    fn unit_read_memo_index(addr: usize, name_idx: u32) -> usize {
        ((addr >> 4) ^ (name_idx as usize).wrapping_mul(0x9E37)) & (UNIT_READ_MEMO_SIZE - 1)
    }
}
