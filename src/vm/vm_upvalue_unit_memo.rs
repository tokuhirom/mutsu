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
//! [`crate::runtime::lexical_state::LexicalState::trir_outer_cache_gen`]. The frame-dependent probes of the
//! chain (a capture linked to a code object, a routine-nested sub's alias,
//! the frame's own same-named binding) are fixed when the call is entered.
//! So the first read of an activation resolves the cell, and later reads of
//! the same site in the same activation read through it while the
//! generation holds and the guards that can change mid-call
//! (`lexsub_free_cache_guards_hold`: an atomic
//! variable, an escaping `our`, a running `for`
//! parameter of the name) still decline.
//!
//! Only a cell the chain provably answers from is kept: the read is of a
//! plain, unqualified scalar name, the running code does not scope it to an
//! enclosing routine, no alias of a routine-nested sub binds it, and the
//! store holds a `ContainerRef` cell for it. Every probe of
//! `get_env_with_main_alias_sym` ahead of `unit_scope_lexical` is then
//! excluded by the name's shape (a dynamic, an `@`/`%` name, a qualified
//! one), by these tests, or by the store itself (the frame's fixed names,
//! answered from the frame record first, are never file-scope lexicals). A
//! debug build checks each fill against the by-name read.
//!
//! A class-body `my` static read from a method (`class C { my $base;
//! method m { $base } }`) takes the same chain, past every module store, to
//! the method frame's env, where the call entry injected the class's statics.
//! The memo records that the site answers from the env and reads the binding
//! there directly, skipping the stores ahead of it (#18274). A method that
//! closes over its declaring scope (a script's mainline `my` read from a
//! class's method) reads the binding its capture installed in the same env,
//! and takes the same entry. Which store
//! answers depends on the site and the module stores, not on the
//! activation, so such an entry serves every later call of the method; the
//! frame-dependent probes (a nested sub's alias, an import, an `our`) are
//! asked again on each read, and the binding itself is read live.
//!
//! The memo is a small direct-mapped table keyed by (invocation id, code
//! address, name constant). An invocation id is unique among live frames,
//! so a hit always belongs to the running activation; a stale entry of a
//! returned call is simply overwritten.

use super::*;

/// Entries in the memo; a collision only costs the by-name read.
const UNIT_READ_MEMO_SIZE: usize = 8;

/// The owner of an entry that holds for every activation of its site.
const SITE_WIDE: u64 = u64::MAX;

/// One memo entry. `inv == 0` is an empty entry; `inv == SITE_WIDE` is an
/// [`MemoSource::Env`] entry, which no activation owns.
#[derive(Clone, Default)]
pub(crate) struct UnitReadMemoEntry {
    inv: u64,
    code: usize,
    name_idx: u32,
    generation: u64,
    /// Where the read resolves; [`MemoSource::Chain`] when it does not
    /// resolve to anything this memo may keep: every read of the activation
    /// then takes the chain.
    source: MemoSource,
}

/// What a memo entry serves a read from.
#[derive(Clone, Default)]
enum MemoSource {
    /// Take the by-name chain.
    #[default]
    Chain,
    /// A file-scope lexical's `unit_lexicals` cell.
    Cell(Value),
    /// The running frame's own env binding: a class-body `my` static the
    /// method entry injected (`inject_class_body_statics_sym`), or a free
    /// variable the method's capture installed. Read live, so a rebinding of
    /// the name in this activation is seen.
    Env,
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
        let i = unit_read_memo_index(addr, name_idx);
        let e = &self.lexicals.unit_read_memo.0[i];
        if (e.inv != frame.invocation_id && e.inv != SITE_WIDE)
            || e.code != addr
            || e.name_idx != name_idx
        {
            return UnitReadProbe::Fill(i);
        }
        if matches!(e.source, MemoSource::Chain) {
            return UnitReadProbe::Chain;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if e.generation != self.lexicals.trir_outer_cache_gen()
            || !self.lexsub_free_cache_guards_hold(name)
        {
            return UnitReadProbe::Fill(i);
        }
        let val = match &e.source {
            MemoSource::Cell(cell) => cell.deref_clone(),
            MemoSource::Env => {
                let sym = code.const_sym(name_idx);
                if !self.env_read_frame_probes_miss(name, sym) {
                    return UnitReadProbe::Fill(i);
                }
                let Some(v) = self.env().get_sym(sym) else {
                    return UnitReadProbe::Fill(i);
                };
                #[cfg(debug_assertions)]
                self.debug_check_env_answer(name, sym, v);
                v.deref_clone()
            }
            MemoSource::Chain => return UnitReadProbe::Chain,
        };
        if crate::vm::vm_lexsub_free_slot::lex_free_servable(
            &val,
            crate::opcode::LexFreeKind::Scalar,
        ) {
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
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let sym = code.const_sym(name_idx);
        if !self.lexsub_free_cache_guards_hold(name) {
            self.lexicals
                .unit_read_memo_record(code, name_idx, i, inv, MemoSource::Chain);
            return None;
        }
        if let Some(stored) = self.package_body_routine_read(code, name) {
            let source = if stored.is_container_ref() {
                MemoSource::Cell(stored)
            } else {
                MemoSource::Chain
            };
            // The chain reads the store's current value on this first read.
            self.lexicals
                .unit_read_memo_record(code, name_idx, i, inv, source);
            return None;
        }
        if let Some(env_val) = self.env_answered_read(name, sym) {
            let val = env_val.deref_clone();
            let servable = crate::vm::vm_lexsub_free_slot::lex_free_servable(
                &val,
                crate::opcode::LexFreeKind::Scalar,
            );
            let source = if servable {
                MemoSource::Env
            } else {
                MemoSource::Chain
            };
            // The answer depends on the site, not the activation: keep it
            // for every later call of the method.
            let owner = if servable { SITE_WIDE } else { inv };
            self.lexicals
                .unit_read_memo_record(code, name_idx, i, owner, source);
            return servable.then_some(val);
        }
        let cell = self.unit_read_cell(name, sym);
        let val = cell.as_ref().map(Value::deref_clone).filter(|v| {
            crate::vm::vm_lexsub_free_slot::lex_free_servable(v, crate::opcode::LexFreeKind::Scalar)
        });
        let source = match cell {
            Some(cell) if val.is_some() => MemoSource::Cell(cell),
            _ => MemoSource::Chain,
        };
        self.lexicals
            .unit_read_memo_record(code, name_idx, i, inv, source);
        #[cfg(debug_assertions)]
        if let Some(v) = &val
            && !self.io.is_thread_clone()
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

    /// What the package store holds for the free variable `name` of the
    /// running sub: the variable of the package body the sub is declared in.
    /// It is asked ahead of the env, as `GetGlobal` does, because the env may
    /// show the calling block's own variable of the name (#23667). A method
    /// has its class's variables injected into its frame, so it is not asked.
    // Cost: O(l), l = names of the running `for` parameters, plus the store's
    // probe; one `is_empty` test while no package body declares a variable.
    pub(super) fn package_body_routine_read(
        &self,
        code: &CompiledCode,
        name: &str,
    ) -> Option<Value> {
        if !code.is_routine
            || self.lexicals.package_lexicals.read().is_empty()
            || self
                .routine_stack()
                .last()
                .is_none_or(|frame| frame.is_method || frame.is_block)
            || self.topic_state.name_bound_by_loop_param(name)
            || self.eval_unit_package_capture(name).is_some()
        {
            return None;
        }
        self.package_scope_lexical_in(code, name)
    }

    /// The container of the variable `name` of a block standing in a class
    /// body, for a closure that an `our sub` of the block makes.
    // Cost: O(f), f = the code's `body_block_free` (usually 0), plus the
    // alias probe.
    pub(super) fn body_block_cell(
        &self,
        code: &CompiledCode,
        name: crate::symbol::Symbol,
    ) -> Option<Value> {
        self.body_block_binding(code, name)
            .filter(|cell| cell.is_container_ref())
    }

    /// The value of such a variable that is held without a container: nothing
    /// assigns to it after its declaration.
    // Cost: as `body_block_cell`.
    pub(super) fn body_block_value(
        &self,
        code: &CompiledCode,
        name: crate::symbol::Symbol,
    ) -> Option<Value> {
        self.body_block_binding(code, name)
            .filter(|held| !held.is_container_ref())
    }

    /// What such a variable is bound to in the running call. A routine value
    /// that a loop made keeps the variable of its own turn: what the call was
    /// entered with comes before the alias of the last declaration that ran.
    // Cost: O(f), f = the code's `body_block_free` (usually 0), plus O(v),
    // v = the cells selected at call entry, plus the env and alias probes.
    pub(super) fn body_block_binding(
        &self,
        code: &CompiledCode,
        name: crate::symbol::Symbol,
    ) -> Option<Value> {
        if code.body_block_free.is_empty() || !code.body_block_free.contains(&name) {
            return None;
        }
        if self
            .env()
            .frame_capture_holds_name(name.as_str(), Some(name))
            && let Some(held) = self.env().get_sym(name)
        {
            return Some(held.clone());
        }
        self.lexsub_call_cell(name)
            .or_else(|| self.lexsub_alias_slot_sym(name.as_str(), Some(name)))
            .cloned()
            // The declaration in a block that was compiled again when it ran
            // (`.map`) makes no alias, and leaves the variables with the sub.
            .or_else(|| {
                let reached = || self.escaping_our_read(name.as_str());
                code.is_routine.then(reached)?.filter(|held| !held.is_nil())
            })
    }

    /// The container of the package variable (`our $z`) that the running sub
    /// means by `name`, for a closure it makes: one of the sub's own package,
    /// or of a package around it. In a module also for a closure that makes
    /// one: its env shows the program's variable of the name.
    // Cost: O(1) in a program without such a variable; else as
    // `our_package_scalar_cell`.
    pub(super) fn our_scalar_of_routine(
        &self,
        code: &CompiledCode,
        name: crate::symbol::Symbol,
    ) -> Option<Value> {
        if self.lexicals.our_scalar_cell_names.is_empty()
            || !(code.is_routine || self.module.code_is_loaded_module_code(code))
            || code.is_routine_scoped_free(name)
            || code.my_over_our.contains(&name)
            || code.body_block_free.contains(&name)
            || self.topic_state.name_bound_by_loop_param(name.as_str())
        {
            return None;
        }
        let (_, cell) = self.our_package_scalar_cell(name.as_str())?;
        Some(Value::container_ref(cell))
    }

    /// The running frame's env binding of the plain scalar `name` when the
    /// by-name chain provably answers from the env: no store the chain asks
    /// ahead of the env knows the name. Those stores are the compunit's
    /// file-scope lexicals (generation-guarded), and the frame-dependent
    /// probes of [`Self::env_read_frame_probes_miss`], asked again on
    /// every hit. The frame's fixed names (`self`, `?CLASS`) are never env
    /// keys, so the env cannot answer them. Such a binding is a class-body
    /// `my` static the call entry injected, or a free variable of the
    /// declaring scope a method's capture installed (a script's mainline
    /// `my` read from a method). A debug build checks every answer against
    /// the chain.
    // Cost: O(1) hash probes, plus the `our` probe of the running package.
    fn env_answered_read(&self, name: &str, sym: crate::symbol::Symbol) -> Option<Value> {
        if name.is_empty()
            || name.starts_with(['@', '%', '&', '*', '?', '!', '.', '^', '=', '~'])
            || crate::qualified::is_qualified(sym)
            || self.lexicals.unit_lexicals.read().contains_name(name)
            || self.running_code_routine_scoped(name, Some(sym))
            || !self.env_read_frame_probes_miss(name, sym)
        {
            return None;
        }
        let val = self.env().get_sym(sym)?.clone();
        #[cfg(debug_assertions)]
        self.debug_check_env_answer(name, sym, &val);
        Some(val)
    }

    /// Debug builds: the env binding `val` is what the by-name chain answers
    /// for `name`.
    #[cfg(debug_assertions)]
    fn debug_check_env_answer(&self, name: &str, sym: crate::symbol::Symbol, val: &Value) {
        if self.io.is_thread_clone()
            || crate::value::container_lock::multi_mutator_threads_live()
            || self.threads.shared_vars_active
        {
            return;
        }
        let by_name = self
            .get_env_with_main_alias_sym(name, sym)
            .unwrap_or(Value::NIL);
        debug_assert!(
            by_name.same_binding(val),
            "GetUpvalue memo: the env binding of `{name}` is not what the by-name read answers"
        );
    }

    /// Whether the probes of the by-name chain that a site-wide
    /// [`MemoSource::Env`] entry does not cover miss `name`: a routine-nested
    /// sub's alias of the running frame, a unit module's imported lexical,
    /// and the running package's `our` scalar. Asked on every hit, so an
    /// import or an alias that appears later is seen; the stores the
    /// generation covers (`unit_lexicals`, `package_lexicals`) and the
    /// running code's own scoping are not asked again.
    // Cost: three hash probes.
    pub(super) fn env_read_frame_probes_miss(
        &self,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> bool {
        !self
            .module
            .module_imported_lexical_names
            .contains_name(name)
            && self.lexsub_alias_slot_sym(name, Some(sym)).is_none()
            && self.our_package_scalar_cell(name).is_none()
    }

    /// The `unit_lexicals` cell a by-name read of the plain scalar `name`
    /// answers from, when it provably does (see the module docs).
    // Cost: as `unit_lexical_slot`.
    pub(super) fn unit_read_cell(&self, name: &str, sym: crate::symbol::Symbol) -> Option<Value> {
        if name.is_empty()
            || name.starts_with(['@', '%', '&', '*', '?', '!', '.', '^', '=', '~'])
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
}

/// The memo entry a read site maps to.
// Cost: O(1).
#[inline]
fn unit_read_memo_index(addr: usize, name_idx: u32) -> usize {
    ((addr >> 4) ^ (name_idx as usize).wrapping_mul(0x9E37)) & (UNIT_READ_MEMO_SIZE - 1)
}

impl crate::runtime::lexical_state::LexicalState {
    /// Store entry `i` for the read of `name_idx` at `code` in activation
    /// `inv`, stamped with the current outer-store generation.
    // Cost: O(1).
    fn unit_read_memo_record(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        i: usize,
        inv: u64,
        source: MemoSource,
    ) {
        let generation = self.trir_outer_cache_gen();
        self.unit_read_memo.0[i] = UnitReadMemoEntry {
            inv,
            code: std::ptr::from_ref(code) as usize,
            name_idx,
            generation,
            source,
        };
    }
}
