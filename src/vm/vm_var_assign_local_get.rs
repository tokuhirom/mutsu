use super::vm_type_object_attributes::{attribute_refusal, is_mixed_in_type_object};
use super::*;
use crate::meta_ns::MetaNs;
use crate::runtime::shared_store::atomic_lane_str_key;

impl Interpreter {
    /// Load the live scalar container denoted by `take-rw $var`.
    ///
    /// Normal `GetLocal`/`GetGlobal` reads decontainerize cells, which is right
    /// for value context but loses the alias a gather must retain.  When the
    /// scalar has not yet been boxed, promote its authoritative store and make
    /// env agree so closure and dynamic reads see the same cell.
    pub(super) fn exec_get_scalar_container_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        local_idx: Option<u32>,
    ) {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let sym = local_idx.and_then(|idx| code.locals_sym.get(idx as usize).copied());
        self.exec_get_scalar_container_named(code, name, local_idx, sym);
    }

    fn exec_get_scalar_container_named(
        &mut self,
        code: &CompiledCode,
        name: &str,
        local_idx: Option<u32>,
        sym: Option<Symbol>,
    ) {
        // An `our $x` of the package has its cell in the `our` store; the env
        // may show the caller's variable of the name.
        if local_idx.is_none()
            && self.unit_lexical_slot(name, sym).is_none()
            && self.our_package_scalar_for(name, sym).is_some()
            && let Some((_, cell)) = self.our_package_scalar_cell(name)
        {
            self.stack.push(Value::container_ref(cell));
            return;
        }
        // The loop topic is refreshed in env for every iteration.  Its compiled
        // local slot belongs to the enclosing gather body and can therefore be
        // a stale prior item; prefer the live topic binding.
        let current = if name == "_" {
            self.env()
                .get(name)
                .cloned()
                .or_else(|| local_idx.and_then(|idx| self.locals.get(idx as usize).cloned()))
        } else {
            local_idx
                .and_then(|idx| self.locals.get(idx as usize).cloned())
                .or_else(|| self.captured_scalar_container(name))
                .or_else(|| self.get_env_with_main_alias(name))
        }
        .unwrap_or(Value::NIL);
        let fresh = !current.is_container_ref();
        let cell = if !fresh {
            current
        } else if name != "_" && self.name_is_readonly_binding_for(name, sym) {
            // A read-only parameter's container refuses a store through it.
            Self::readonly_param_cell(current)
        } else {
            current.into_container_ref()
        };

        if let Some(idx) = local_idx {
            self.locals[idx as usize] = cell.clone();
            self.set_env_with_main_alias_sym(name, sym, cell.clone());
        } else {
            self.set_env_with_main_alias(name, cell.clone());
        }
        // A store through the container obeys the variable's declared type
        // (`my Int $s; $s[0].push(1)`, #23276).
        if fresh && name != "_" {
            self.register_slot_cell_constraint(code, local_idx, &cell, name);
        }
        self.stack.push(cell);
    }

    /// Like `exec_get_local_op` but does NOT resolve HashEntryRef.
    /// Pushes the raw local value, preserving container references for `=:=` checks.
    pub(super) fn exec_get_local_raw_op(&mut self, idx: u32) {
        let idx = idx as usize;
        let val = self.locals[idx].clone();
        self.stack.push(val);
    }

    /// `OpCode::KeepLocalCell`: the cell slot `idx` holds, if it holds one, in
    /// place of its value on the stack top.
    // Cost: O(1).
    pub(super) fn exec_keep_local_cell_op(&mut self, idx: u32) {
        let held = &self.locals[idx as usize];
        if held.is_container_ref()
            && let Some(top) = self.stack.last_mut()
        {
            *top = held.clone();
        }
    }

    /// Read a read-only scalar upvalue (see `OpCode::GetUpvalue`). The fast path
    /// reads this frame's installed upvalue array by index, dereferencing a
    /// shared `ContainerRef` cell so the value tracks the creator's container.
    /// When `index` is out of range — a non-standard path (control handler /
    /// phaser / register-reuse run) executed this closure's ops without installing
    /// its upvalue array — it falls back to a by-name env read; env is retained as
    /// the capture source, so the fallback is always correct for the plain scalar
    /// lexicals that are ever upvalue-promoted.
    pub(super) fn exec_get_upvalue_op(
        &mut self,
        code: &CompiledCode,
        index: u32,
        name_idx: u32,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        // An `our sub` declared in a bare block reads its captured block lexical
        // by-name with no upvalue array of its own; `self.upvalues` may still hold a
        // STALE entry from an unrelated prior closure call, so resolve such a capture
        // through its persisted shared cell FIRST (see `escaping_our_read`), ignoring
        // the upvalue slot entirely. Gated on a non-empty name set so ordinary
        // closures pay only an `is_empty` check on this hot path.
        // A captured container's cell is read through (one `deref_clone`),
        // not cloned and then consumed.
        if self.lexicals.escaping_our_lexical_names.is_empty()
            && let Some(Some(v)) = self.upvalues.get(index as usize)
            && v.is_container_ref()
        {
            let val = v.deref_clone();
            self.stack.push(val);
            *ip += 1;
            return Ok(());
        }
        let val = if !self.lexicals.escaping_our_lexical_names.is_empty()
            && let Some(v) =
                self.escaping_our_read(crate::vm::vm_value_helpers::const_str(code, name_idx))
        {
            v
        } else {
            match self.upvalues.get(index as usize) {
                Some(Some(v)) => v.clone(),
                // `None` entry (non-cell capture) or out-of-range (non-standard
                // path): read the captured scalar live from env by name. A
                // method body has no upvalue array installed, so a free read of
                // an enclosing module's `our`/block lexical lands here — resolve
                // an env miss through the enclosing package chain
                // (`package_chain_var_fallback`), mirroring GetGlobal.
                _ => {
                    // A read of a file-scope lexical resolves to the same
                    // cell for the rest of the activation: memoized
                    // (`vm_upvalue_unit_memo.rs`, #18274).
                    let memo = match self.unit_read_memo_probe(code, name_idx) {
                        super::vm_upvalue_unit_memo::UnitReadProbe::Hit(v) => Some(v),
                        super::vm_upvalue_unit_memo::UnitReadProbe::Fill(i) => {
                            self.unit_read_memo_fill(code, name_idx, i)
                        }
                        super::vm_upvalue_unit_memo::UnitReadProbe::Chain => None,
                    };
                    match memo {
                        Some(v) => v,
                        None => {
                            let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
                            // NB: a module sub's free read of its own compunit's
                            // file-scope `my` resolves inside `get_env_with_main_alias`,
                            // which does not consult `env` for such a name (`unit_lexicals`).
                            // A routine of a package body reads the body's variable
                            // from the package store first, as `GetGlobal` does: the
                            // env may show the calling block's own of the name.
                            self.package_body_routine_read(code, name)
                                .or_else(|| {
                                    self.get_env_with_main_alias_sym(name, code.const_sym(name_idx))
                                })
                                .or_else(|| {
                                    self.package_chain_var_fallback(code.const_sym(name_idx))
                                })
                                .unwrap_or_else(|| {
                                    // The routine that declares it has not run
                                    // yet: an uninitialized scalar.
                                    if crate::env::is_plain_user_lexical(name) {
                                        Value::package(crate::symbol::wk::any())
                                    } else {
                                        Value::NIL
                                    }
                                })
                        }
                    }
                }
            }
        };
        // Tag-probed first: a `view()` would materialize a lazy Match (see
        // `exec_get_local_op` below).
        let val = if val.is_lazy_thunk_value()
            && let ValueView::LazyThunk(thunk_data) = val.view()
        {
            let thunk_data = thunk_data.clone();
            self.force_lazy_thunk(&thunk_data)?
        } else {
            val
        };
        self.stack.push(val.into_deref());
        *ip += 1;
        Ok(())
    }

    /// Push what a `GetLocal` of a slot holding a `ContainerRef` cell reads:
    /// the cell's value (the `ContainerRef` axis of the decont family), a
    /// deferred hash entry's current value, or -- in container mode -- an
    /// empty cell itself.
    // Cost: O(1).
    fn push_container_ref_read(&mut self, val: Value, keep_deferred_entry: bool) {
        // A deferred array entry carried by a bound slice lives inside a
        // temporary cell until its first write. In value context unwrap it
        // one more step so callers see the array hole, while lvalue context
        // keeps the cell for `store_through_cell` to materialize.
        if !keep_deferred_entry {
            // One read of the cell: the clone this read needs anyway, then a
            // tag probe of it. A deferred HashEntryRef token (rare) is read
            // through after the cell lock is released. Probing first and
            // cloning second took the cell (and, once threads exist, its
            // stripe lock) twice on every read of a captured variable.
            let inner = val.into_deref();
            if matches!(inner.view(), ValueView::HashEntryRef { .. }) {
                self.stack.push(inner.hash_entry_read());
            } else {
                self.stack.push(inner);
            }
            return;
        }
        // In container mode, an EMPTY cell is a live link of the lvalue
        // chain, not a value: `my @a; my $x := @a[0]; my $y := $x<k>`
        // promoted the array hole to a cell holding `Any`, and dereferencing
        // it here hands the subscript a bare `Any` with no way back to the
        // storage — the eventual write went nowhere. Hand the cell itself to
        // the subscript so it can anchor a deferred path (`EntryRoot::Cell`).
        // A cell holding a real container still derefs: the container shares
        // its `Gc`, so the chain continues through it unchanged.
        if keep_deferred_entry && !crate::runtime::types::value_is_defined(&val) {
            self.stack.push(val);
            return;
        }
        self.stack.push(val.into_deref());
    }

    /// [`Self::push_container_ref_read`] for the cell slot `idx` holds, read
    /// through the slot's own handle: a value read (`keep_deferred_entry`
    /// false) clones only the cell's value, not the `ContainerRef` word, so
    /// it pays no handle refcount round trip and no cycle-collector check on
    /// the handle's drop (#19291). Container mode keeps the owned path.
    // Cost: O(1) (one cell read; O(c) for a chain of c cells).
    fn push_slot_cell_read(&mut self, idx: usize, keep_deferred_entry: bool) {
        if keep_deferred_entry {
            let val = self.locals[idx].clone();
            self.push_container_ref_read(val, true);
            return;
        }
        // The same value `push_container_ref_read` derives with
        // `val.into_deref()` from an owned clone of the word.
        let inner = self.locals[idx].deref_clone();
        if matches!(inner.view(), ValueView::HashEntryRef { .. }) {
            self.stack.push(inner.hash_entry_read());
        } else {
            self.stack.push(inner);
        }
    }

    pub(super) fn exec_get_local_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        self.exec_get_local_op_inner(code, idx, false)
    }

    /// Whether an element of a `$` variable holding `held` can be created
    /// later: `held` is a type object whose subscripts are `Any`'s own.
    // Cost: O(1) amortized (memoized method lookups).
    fn roots_deferred_element(&mut self, held: &Value) -> bool {
        let ValueView::Package(name) = held.view() else {
            return false;
        };
        held.is_any_type_object()
            || (name != crate::sym!("Mu")
                && !["AT-KEY", "AT-POS"]
                    .iter()
                    .any(|at| self.has_user_method(name.as_str(), at)))
    }

    /// The rest of `OpCode::GetGlobalDeferred`, once the variable's value is
    /// on the stack top: a captured scalar that holds nothing yet is replaced
    /// by its container, at which the subscript roots its deferred element
    /// (what [`Self::exec_get_local_deferred_op`] does for a local). `upvalue`
    /// is the variable's index in this frame's upvalue array, when it has one.
    // Cost: O(1) for a variable that holds a value; else O(d) lookups, d = env
    // tiers walked.
    pub(super) fn root_deferred_element_at_top(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        upvalue: Option<u32>,
        ip: usize,
    ) {
        let Some(held) = self.stack.last().cloned() else {
            return;
        };
        // A variable bound to an element that does not exist yet.
        if held.is_missing_element() {
            let at = self.stack.len() - 1;
            self.stack[at] = held.into_container_ref();
            return;
        }
        // One that was made since: the subscript goes on from what it holds.
        if held.is_hash_entry_ref_value() {
            let at = self.stack.len() - 1;
            self.stack[at] = held.hash_entry_read();
            return;
        }
        let undefined = self.roots_deferred_element(&held);
        if !undefined && !self.variable_is_its_element(code, ip, &held.deref_container()) {
            return;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if name == "_" {
            self.exec_wrap_var_ref_op(code, (name_idx, u32::MAX, u32::MAX), false, true, false);
            self.exec_capture_var_cell_op(code);
            return;
        }
        if undefined
            && let Some(attr) = name.strip_prefix('!')
            && let Some(cell) = self.try_promote_attr_container_named(code, attr)
        {
            let at = self.stack.len() - 1;
            self.stack[at] = cell;
            return;
        }
        let typed = undefined
            .then(|| loan_env!(self, var_type_constraint(name)))
            .flatten();
        if !crate::env::is_user_variable_key(name)
            || name.starts_with(['@', '%', '&', '\\', '*'])
            || undefined && !holds_its_undefined_value(typed.as_deref(), &held)
        {
            return;
        }
        let sym = code.const_sym(name_idx);
        let captured = upvalue
            .and_then(|index| self.upvalues.get(index as usize)?.clone())
            .filter(Value::is_container_ref);
        let cell = captured
            .or_else(|| self.outer_store_lexical_cell(code, sym))
            .or_else(|| self.env().get_sym(sym).cloned());
        if let Some(cell) = cell
            && let ValueView::ContainerRef(container) = cell.view()
            && container.readonly_kind().is_none()
            && (!undefined || self.roots_deferred_element(&container.load()))
        {
            let at = self.stack.len() - 1;
            self.stack[at] = cell;
        }
    }

    /// `OpCode::GetLocalDeferred`: `GetLocal` that keeps a deferred
    /// `HashEntryRef` bind token unresolved (see the opcode's doc).
    pub(super) fn exec_get_local_deferred_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        // An untyped `$` variable still holding `Any` is the receiver of a
        // subscript in container mode (`my $c := $x<a>`): Rakudo's
        // `Any.AT-KEY` hands back a container that vivifies the variable
        // itself on the first write. Box the slot into its shared cell, which
        // the deferred subscript then roots its path at (#17953).
        // So is one holding a value that is one item: `$x[0]` is `$x` itself.
        let slot = idx as usize;
        let held = self.locals.get(slot).map(Value::deref_container);
        // A list is neither undefined nor one item, so the subscript reads it
        // and has no use for the variable's container.
        if held
            .as_ref()
            .is_some_and(|held| matches!(held.view(), ValueView::Array(..)))
        {
            return self.exec_get_local_op_inner(code, idx, false);
        }
        let undefined = self
            .locals
            .get(slot)
            .cloned()
            .is_some_and(|held| self.roots_deferred_element(&held));
        if (undefined || held.is_some_and(|held| self.variable_is_its_element(code, ip, &held)))
            && let Some(name) = code.locals.get(slot)
            && crate::env::is_user_variable_key(name)
            && !name.starts_with(['@', '%', '&', '\\'])
            && !code.state_locals.iter().any(|(s, _)| *s == slot)
            && !code.our_locals.iter().any(|(s, _)| *s == slot)
            // The container carries the variable's type, which the later store
            // makes the Array or Hash of.
            && (!undefined
                || holds_its_undefined_value(
                    self.held_slot_scalar_type(code, slot, name).as_deref(),
                    &self.locals[slot],
                ))
        {
            let sym = code.locals_sym.get(slot).copied();
            self.exec_get_scalar_container_named(code, name, Some(idx), sym);
            return Ok(());
        }
        // `$!x<a>` of an attribute that holds nothing yet: the attribute's own
        // container.
        if undefined
            && let Some(attr) = code
                .locals
                .get(slot)
                .and_then(|name| name.strip_prefix('!'))
            && let Some(cell) = self.try_promote_attr_container_named(code, attr)
        {
            self.stack.push(cell);
            return Ok(());
        }
        // A sigilless parameter (`\r`) is a container when its slot holds one.
        if !undefined
            && code
                .locals
                .get(slot)
                .is_some_and(|name| name.starts_with('\\'))
            && let Some(cell) = self.locals.get(slot).cloned()
            && let ValueView::ContainerRef(container) = cell.view()
            && container.readonly_kind().is_none()
            && self.variable_is_its_element(code, ip, &cell.deref_container())
        {
            self.stack.push(cell);
            return Ok(());
        }
        // A variable bound to a value (`my $b := Int`) has no container for a
        // later store to fill.
        let bound_to_value = self.locals.get(slot).is_some_and(|held| {
            matches!(held.view(), ValueView::ContainerRef(cell) if cell.readonly_kind().is_some())
        });
        self.exec_get_local_op_inner(code, idx, !bound_to_value)?;
        // The variable is bound to an element that does not exist yet: what the
        // subscript creates below it belongs to the variable's container.
        if self.stack.last().is_some_and(Value::is_missing_element) {
            let token = self.stack.pop().unwrap_or(Value::NIL);
            self.stack.push(token.into_container_ref());
        }
        Ok(())
    }

    /// The contract of `GetLocal`'s scalar fast path, restated as debug-build
    /// assertions for every site that takes it (the op's arm and the front
    /// read in `exec_get_local_at`).
    // Cost: O(1) in release (empty); debug only.
    #[inline(always)]
    pub(super) fn debug_assert_get_local_fast_path(&self, code: &CompiledCode, idx: usize) {
        let _ = (code, idx);
        // A new kind of name-keyed storage that does not mark its names
        // (`crate::local_read_names`) would silently break this path instead
        // of failing. These restate the contract for the known kinds, and the env/slot invariant that replaced the cell/`Proxy` sources
        // (ADR-0097 §15), so a missing bump or a new divergence surfaces as
        // a debug-build assertion in the `debug-tap` suite run rather than
        // as a wrong answer in release.
        debug_assert!(
            code.locals
                .get(idx)
                .is_none_or(|name| !crate::runtime::atomic_names::atomic_name_possible(name)),
            "GetLocal fast path taken for a name registered as atomic"
        );
        // ADR-0097 §15: a cell or `Proxy` no longer spoils the latch, so
        // the fast path relies on the env/slot invariant instead — no
        // overlay container this slot does not already hold.
        debug_assert!(
            self.local_cell_adoption_target(code, idx).is_none(),
            "GetLocal fast path taken while the env overlay holds a container \
             slot {idx} ({:?}) does not (ADR-0097 §15 env/slot invariant)",
            code.locals.get(idx)
        );
    }

    fn exec_get_local_op_inner(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        keep_deferred_entry: bool,
    ) -> Result<(), RuntimeError> {
        let idx = idx as usize;
        // A slot frame reads a scalar attribute from the receiver's cell; no
        // name-keyed step of the arm below may run in it (ADR-18393 D1).
        if code.slot_frame_body && super::vm_method_slot_frame::slot_attr_read(code, idx) {
            self.slot_frame_attr_read(code, idx);
            return Ok(());
        }
        // A sigilless parameter can share its canonical name with an enclosing
        // scalar lexical. Its slot is the parameter namespace; do not let the
        // captured scalar's env aliases redirect this `GetLocal` read.
        if code.local_sym(idx).is_some_and(|sym| {
            code.forced_free_var_syms.contains(&sym) && code.param_locals.contains(&sym)
        }) {
            self.stack.push(self.locals[idx].clone().into_deref());
            return Ok(());
        }
        // Fast path (#8332): the whole guard chain below reduces to
        // `stack.push(locals[idx].clone())` when three independent conditions
        // hold, and it costs ~230 instructions per read when it does not —
        // `GetLocal` being the most frequent opcode in the VM, that was a flat
        // tax on every program (6.8% of `benchmarks/int-arith.raku`).
        //
        // 1. `local_read_plain` — every guard the arm decides from the slot's
        //    NAME (the `!` twigil probes, the `@`/`%` atomic-lane and
        //    thread-clone probes, the attribute-cell and CStruct-field reads,
        //    the type-object-invocant error) is decided against, statically and
        //    once per chunk.
        // 2. `local_read_names::possible` — nothing the arm looks for *at
        //    runtime* was ever created under this slot's name: no atomic
        //    variable. A name is never unmarked, so
        //    it can only ever turn pessimistic. A cell or `Proxy` is not on
        //    this list (ADR-0097 §15): the env cell-adoption probe only finds a
        //    container the slot does not hold, and the env/slot invariant rules
        //    that out.
        // 3. `is_plain_local_read` — the slot's own word is none of the kinds
        //    the arm's TAIL still inspects after cloning (`ContainerRef`,
        //    `Proxy`, `HashEntryRef`, `LazyThunk`, `Nil`). A pure tag probe, so
        //    it cannot force a lazy `Match`. A `ContainerRef` slot (a bound or
        //    captured scalar) is also taken, and read by the tail's own
        //    `push_container_ref_read`: no probe in between looks at it.
        //
        // `keep_deferred_entry` needs no part in this: it only ever changes
        // what happens to a `HashEntryRef` or an empty `ContainerRef`, both of
        // which condition 3 excludes.
        //
        // This is the interpreter twin of the JIT's Tier B inline read
        // (ADR-0004 J4d, `vm_jit_tier_b.rs`), and shares both of its halves —
        // the JIT was the only consumer of that analysis until now.
        //
        // While no name is marked, condition 2 is one relaxed load. After that
        // it hashes the slot's own name: a loop around one `my atomicint`
        // reads every OTHER local at full speed (#12120).
        if self.local_fast_read_name_ok(code, idx)
            && let Some(val) = self.locals.get(idx)
            && (val.is_plain_local_read() || val.is_container_ref())
        {
            self.debug_assert_get_local_fast_path(code, idx);
            // A bound or captured scalar's cell: every probe between here and
            // the tail is decided against by the same three conditions (none
            // looks at a plain-named local's cell), so read it the way the
            // tail does -- through the slot's own cell handle (#19291).
            if val.is_container_ref() {
                self.push_slot_cell_read(idx, keep_deferred_entry);
                return Ok(());
            }
            let val = val.clone();
            self.stack.push(val);
            return Ok(());
        }
        // #19286: the same fast path for a plain `@`/`%` local. Its name
        // decides every guard of the chain below as it does a scalar's (an
        // atomic-lane entry under the name included, `local_read_names`),
        // except one runtime fact asked here instead: this interpreter being a
        // thread clone (whose `@`/`%` reads prefer the shared snapshot). With
        // both false, the lane block is skipped, the
        // attribute and CStruct reads need an attribute key the slot does not
        // have, and `adopt_overlay_container` declines a slot holding an
        // `Array`/`Hash` node or a cell -- so the chain reduces to the tail's
        // clone-and-push, which is what this does.
        if code.local_read_plain_aggregate(idx)
            && !self.io.is_thread_clone()
            && let Some(val) = self.locals.get(idx)
            && (val.is_container_ref() || val.is_array_view_value() || val.is_hash_view_value())
            && crate::local_read_names::slot_is_whole(&code.locals, idx)
        {
            debug_assert!(
                self.local_cell_adoption_target(code, idx).is_none(),
                "aggregate GetLocal fast path taken while the env overlay holds a \
                 container slot {idx} ({:?}) does not",
                code.locals.get(idx)
            );
            if val.is_container_ref() {
                self.push_slot_cell_read(idx, keep_deferred_entry);
                return Ok(());
            }
            let val = val.clone();
            self.stack.push(val);
            return Ok(());
        }
        // Borrow the name from the compiled code (it is independent of `self`),
        // avoiding a String clone on every GetLocal.
        let name: &str = code.locals.get(idx).map(|s| s.as_str()).unwrap_or("");
        // Attribute locals (!attr) modified by CAS: env holds the authoritative
        // value since sync_locals_from_env skips !-prefixed names for performance.
        if name.starts_with('!')
            && self.threads.is_shared_var_dirty(name)
            && let Some(val) = self.env().get(name).cloned()
        {
            self.locals[idx] = val.clone();
            self.stack.push(val);
            return Ok(());
        }
        // Atomic-variable read: skip entirely (a `format!` plus two
        // `var_type_constraint` lookups) when no atomic storage has ever been
        // registered under this name — the common case on this hot local-read
        // path, whatever other variables of the program are atomic. The
        // interpreter's own flag stays the first half: a thread cloned before the
        // atomic was registered reads its own same-spelled variable directly.
        if self.lexicals.atomic_var_seen()
            && crate::runtime::atomic_names::atomic_name_possible(name)
        {
            if let Some(held) = code
                .local_sym(idx)
                .and_then(|name| self.atomic_slot_int(name, idx))
            {
                self.stack.push(held);
                return Ok(());
            }
            let atomic_name = name.strip_prefix('$').unwrap_or(name);
            // Only use the scalar atomic fast path for scalar ($) variables.
            // Array (@) variables with `atomicint` constraint are element-wise
            // atomic and should go through the normal array read path.
            let is_atomic_int = !name.starts_with('@')
                && (self
                    .slot_type_constraint_value(code, idx, name, code.local_sym(idx))
                    .is_some_and(|constraint| constraint.as_str() == Some("atomicint"))
                    || (atomic_name != name
                        && self
                            .var_type_constraint_value_sym(Symbol::intern(atomic_name))
                            .is_some_and(|constraint| constraint.as_str() == Some("atomicint")))
                    || self
                        .threads
                        .get_shared_var(&MetaNs::AtomicName.owned_key_for_str(atomic_name))
                        .is_some());
            if is_atomic_int {
                // The read is of THIS slot: a same-named shadow elsewhere in the
                // frame is another variable (#12006).
                let fetched = loan_env!(self, atomic_fetch_local(atomic_name, idx as u32))?;
                // A slot that holds the binding's shared cell keeps it: the fetch
                // answers the cell's value, and overwriting the slot with that
                // plain value would drop the cell, so the next read would box a
                // fresh one the other threads' stores never reach.
                if !self.locals[idx].is_container_ref() {
                    self.locals[idx] = fetched.clone();
                }
                self.stack.push(fetched);
                return Ok(());
            }
        }
        // Atomic array/hash CAS stores the authoritative container under an
        // internal shared key. Check it first so reads pick up the latest
        // CAS'd value (for `%`: a thread's own `%h{$k} = $v` lands in the
        // atomic entry, and the base-key snapshot below is stale).
        //
        // None of that applies to a name this lineage RE-DECLARED: the store's
        // entries under it describe the shadowed outer binding, so preferring
        // them would resurrect a foreign container over this frame's own `my
        // @a` (the write side is masked in `set_shared_var_sym`; this is its
        // read twin, mirroring the scalar gate further down).
        //
        // Nor does any of it apply while THIS FRAME'S SLOT holds the very
        // `ContainerRef` cell that `env` names under this key (ADR-0039 slice
        // 2). `get_env_with_main_alias` has always preferred that cell — its
        // first act is `unit_scope_lexical`, before its `_inner`'s lane probe —
        // so once an `@`/`%` read resolves through its slot, consulting the
        // name-keyed lanes FIRST is backwards: the lane entry is keyed by bare
        // name across the whole process, and it wins over the binding this
        // frame actually holds.
        //
        // Both neighbouring conditions were measured and are wrong. "the slot
        // holds any cell" breaks `roast/S32-io/IO-Socket-Async.t` 37 — a
        // `supply`/tap body's shared block lexical is cell-boxed too, but the
        // lane does not write through that cell, so a tap callback's
        // `@got.append` lands in the lane and in `env` while the cell stays
        // empty. "the slot holds the *unit-lexical* cell" excludes the
        // `my %h; await (^3).map: -> $i { start { %h{$i} = $i } }` case the
        // gate exists for. The condition that holds is the identity one below:
        // the slot's cell is still what this frame's `env` names.
        // The answer is read by exactly two things below: the atomic-lane probe
        // (only when a lane entry exists anywhere in the process) and the
        // thread-clone branch. In every other program it decides nothing, and
        // computing it walks the env chain for a celled `@`/`%` local -- more
        // the more names a loaded module has put in scope (#7817) -- so it is
        // asked only when one of the two can use it.
        let aggregate_name = name.starts_with('@') || name.starts_with('%');
        let lane_probe = crate::runtime::shared_store::atomic_lane_entries_exist();
        let clone_probe = aggregate_name && self.io.is_thread_clone();
        let skip_name_keyed_store = (lane_probe || clone_probe) && {
            let slot_cell_is_env_binding = aggregate_name
                && match self.locals[idx].view() {
                    ValueView::ContainerRef(slot_cell) => {
                        // Probe via the pre-interned Symbol when this chunk has
                        // one (see `code.locals_sym.get(idx)` ~40 lines below)
                        // -- a by-name `Env::get` would re-intern `name` on
                        // every single one.
                        let key_sym = code.locals_sym.get(idx).copied();
                        matches!(
                            self.env().get_for(name, key_sym).map(Value::view),
                            Some(ValueView::ContainerRef(env_cell))
                                if crate::gc::Gc::ptr_eq(&slot_cell, &env_cell)
                        )
                    }
                    _ => false,
                };
            slot_cell_is_env_binding || !self.container_lane_applies(name)
        };
        if skip_name_keyed_store || !lane_probe {
            // fall through to the local/env read
        } else if name.starts_with('@') {
            let atomic_key = atomic_lane_str_key(name, false);
            if let Some(shared_val) = self.threads.get_shared_var(atomic_key) {
                self.locals[idx] = shared_val.clone();
                self.stack.push(shared_val);
                return Ok(());
            }
        } else if name.starts_with('%') {
            let atomic_key = atomic_lane_str_key(name, true);
            if let Some(shared_val) = self.threads.get_shared_var(atomic_key) {
                self.locals[idx] = shared_val.clone();
                self.stack.push(shared_val);
                return Ok(());
            }
        }
        // A THREAD CLONE's `@`/`%` may have been mutated by a sibling thread
        // while this Interpreter still holds an old local snapshot, so prefer
        // the shared copy there — reads observe the latest value without
        // forcing array COW on every push.
        //
        // ADR-0039 slice 2: only there. On the main thread the bare-name store
        // is a FALLBACK, not a preference — that is exactly how the by-name
        // read this op replaces treats it (`get_env_with_main_alias_inner`
        // gates its own base-name probe on `is_thread_clone` and otherwise
        // reads `env` first), and the Nil arm at the bottom of this function
        // already supplies the fallback. Preferring it here made a read of a
        // frame's OWN binding answer an unrelated frame's: `shared_vars` is
        // keyed by bare name process-wide, and a plain non-slurpy `@`/`%`
        // parameter is deliberately left unmasked by
        // `mask_thread_redeclared_params` precisely because that entry is
        // meant to serve as a fallback for a nested spawn. Cro::HTTP's
        // `method !append-middleware(Supply $pipeline, @middleware, ...)` read
        // a *different* handler's `@middleware` in 17 of 36 calls, so the
        // before-matched auth middleware never ran and every request 401'd
        // (`Cro::HTTP/router-auth.rakutest`).
        // An attribute slot (`@!x`, ADR-18356 D2) reads `self`'s cell below:
        // the shared store holds at most a spawn-time snapshot of it (#8380).
        if !skip_name_keyed_store
            && self.io.is_thread_clone()
            && (name.starts_with('@') || name.starts_with('%'))
            && code.local_attr_key(idx).is_none()
            && let Some(shared_val) = self.threads.get_shared_var(name)
        {
            self.stack.push(shared_val);
            return Ok(());
        }
        // Lazy sync: if the local is not a ContainerRef but env has one
        // (e.g., a cross-scope `:=` binding was established during a function/method
        // call and propagated back to env but not to locals), adopt the ContainerRef.
        // See `local_cell_adoption_target` for why the probe is overlay-only.
        self.adopt_overlay_container(code, idx);
        // Phase 3 Stage 2 (scalar slice): scalar instance attributes read straight
        // from `self`'s shared cell, so a mutation made in a nested method frame
        // is visible here. Gated on a non-container slot so `$!x := outer`
        // bindings keep their ContainerRef handling. The cell lookup returns None
        // for non-attribute names and when `self` is not an instance.
        // Array/hash attributes can arrive in this frame as a stale
        // ContainerRef inherited from a caller that was dispatching on a
        // different invocant (for example a `Series` topic inside a
        // DataFrame's `given`/`when`).  The attribute cell on the current
        // invocant is authoritative, so refresh those slots even when the
        // old env value is itself a ContainerRef.  Scalar bound attributes
        // retain the old guard because their ContainerRef is an explicit
        // lvalue binding that must survive a local read.
        let attr_slot_is_container = code
            .local_attr_key(idx)
            .is_some_and(|(_, _, sigil)| matches!(sigil, '@' | '%'));
        // A `:=`-bound scalar attribute keeps its binding in the slot, but a
        // nested frame may have REBOUND the attribute since this frame seeded
        // it (`method n($v) { $!c := $v }` called from here): every bind
        // writes the instance at once, so the instance's word is the current
        // binding, and the slot's cell is a stale one when the two differ.
        if !attr_slot_is_container
            && let Some(slot_cell) = self.locals[idx].as_container_ref()
            && let Some(raw) = self.read_self_attr_raw_slot(code, idx)
            && !raw
                .as_container_ref()
                .is_some_and(|cell| crate::gc::Gc::ptr_eq(&cell, &slot_cell))
        {
            self.locals[idx] = raw;
        }
        if (!self.locals[idx].is_container_ref() || attr_slot_is_container)
            // Slot form: the attribute `Symbol` is pre-resolved per chunk, so
            // this read parses no twigil and interns no string (ADR-0006 §2.4).
            && let Some(cell_val) = self.read_self_attr_cell_slot(code, idx)
        {
            self.locals[idx] = cell_val.clone();
            self.stack.push(cell_val);
            return Ok(());
        }
        // A CStruct handle keeps no Raku attributes at all -- the C struct its
        // `address` points at is the only storage there is -- so the cell
        // lookup above (which only ever finds something in an *instance's*
        // attribute map) cannot see a private field. Read it the same way the
        // public accessor already does (`vm_call_method_ops.rs`'s
        // `cstruct_field_value` call for `$obj.field`): a `$.field` read
        // compiles to a method call and already goes through that path, but
        // `$!field` (this op) does not, so it stayed stuck reading `Nil` (#8030).
        if !self.locals[idx].is_container_ref()
            && let Some((bare, true, _)) = code.local_attr_key(idx)
            && let Some(self_val) = self.get_env_self()
            && let Some(field_val) =
                self.cstruct_field_value(&self_val.deref_container(), bare.as_str())
        {
            self.locals[idx] = field_val.clone();
            self.stack.push(field_val);
            return Ok(());
        }
        // A built-in Pair keeps its `$!key` / `$!value` in the value itself,
        // not in an attribute map: a method an `augment class Pair` adds reads
        // them from there (Duo's `Duo.new($!key, $!value)`).
        if matches!(name, "!key" | "!value")
            && let Some(self_val) = self.get_env_self()
            && let Some(part) = self_val.with_deref(|value| match value.view() {
                ValueView::Pair(k, v) => Some(if name == "!key" {
                    Value::str(k.clone())
                } else {
                    v.clone()
                }),
                ValueView::ValuePair(k, v) => {
                    Some(if name == "!key" { k.clone() } else { v.clone() })
                }
                _ => None,
            })
        {
            self.stack.push(part);
            return Ok(());
        }
        if matches!(name.as_bytes(), [b'@' | b'%', b'!', _, ..]) {
            self.refuse_private_attr_of_type_object(name, false)?;
        }
        // Method frames seed attribute locals from their declarations. On a
        // type-object invocant those defaults are metadata, not instance
        // storage: reading `$!attr` must fail before the seeded local can make
        // the type object look like a constructed instance.
        if name.starts_with('!')
            && name.len() > 1
            && !name.starts_with("__")
            && let Some(self_val) = self.get_env_self()
            && !self_val.with_deref(|value| {
                matches!(
                    value.view(),
                    ValueView::Instance { .. }
                        | ValueView::Mixin(..)
                        | ValueView::Proxy {
                            subclass: Some(_),
                            ..
                        }
                ) && !is_mixed_in_type_object(value)
            })
        {
            if let Some(refusal) = attribute_refusal(&self_val, false) {
                return Err(refusal);
            }
            let class_name = match self_val.view() {
                ValueView::Package(name) => name.resolve(),
                _ => crate::value::what_type_name(&self_val),
            };
            return Err(RuntimeError::attributes_of_type_object(&class_name));
        }
        let val = self.locals[idx].clone();
        // Resolve a deferred bind token to its current value (Any if the path
        // doesn't exist). The raw local slot is unchanged, so a later write still
        // materializes it; `=:=` reads the raw slot via GetLocalRaw.
        if val.is_hash_entry_ref_value() {
            if keep_deferred_entry {
                self.stack.push(val);
            } else {
                self.stack.push(val.hash_entry_read());
            }
            return Ok(());
        }
        // Force lazy thunks transparently on access. Both this and the
        // HashEntryRef resolve above are tag-probed: they run on every
        // GetLocal, and a `view()` would materialize a lazy Match.
        if val.is_lazy_thunk_value()
            && let ValueView::LazyThunk(thunk_data) = val.view()
        {
            let thunk_data = thunk_data.clone();
            let forced = self.force_lazy_thunk(&thunk_data)?;
            self.stack.push(forced);
            return Ok(());
        }
        // Auto-deref ContainerRef: read the inner value for stack use (ContainerRef
        // axis of the decont family). Gate on is_container_ref() to preserve the
        // early return AND keep the non-container hot path move-only (into_deref is
        // never reached for non-ContainerRef values).
        if val.is_container_ref() {
            self.push_container_ref_read(val, keep_deferred_entry);
            return Ok(());
        }
        // Fast path: non-Nil values are always valid — skip env lookup
        if val.is_nil() {
            // The cross-thread shared store is keyed by BARE NAME and (within a
            // spawn lineage, ADR-0010) chains to ancestors, so its `depends`
            // entry may belong to an ancestor scope's lexical that some earlier
            // `start`/Proc::Async spawn migrated in (`spawn_clone` seeds
            // every env var it can see). A
            // name this frame re-declared is a fresh binding that shadows it, and
            // its Nil is a real Nil — not a stale snapshot to refresh from the
            // shared store. `set_shared_var_sym` already masks the WRITE side on
            // exactly this set; without the same gate here the read resurrects the
            // foreign value (`my $x := f()` yielding Nil would see the other
            // scope's `$x`).
            //
            // A PARAMETER slot is bound by this call: its Nil is the argument
            // (`sub f(Mu $value)` called with `Nil`), and no other frame can
            // have written it. The store is keyed by bare name process-wide, so
            // once any thread exists a previous call's `$value` (every `snap`
            // frame mirrors its params into it) would be read back as this
            // frame's `Nil` argument.
            let is_param_slot = code
                .local_sym(idx)
                .is_some_and(|sym| code.param_locals.contains(&sym));
            if !is_param_slot && let Some(shared_val) = self.threads.get_shared_var(name) {
                self.stack.push(shared_val);
                return Ok(());
            }
            // Private attribute locals (!attr) are populated directly from
            // instance attributes in fast-path method calls; they may not be
            // in the env (when skip_env_setup is active) but are still valid.
            let is_private_attr =
                name.starts_with('!') && name.len() > 1 && !name.starts_with("__");
            // Rakudo parity: a private-attribute read on a concrete invocant
            // whose class does not carry the attribute throws (P6opaque
            // no-such-attribute) instead of yielding Nil.
            if is_private_attr && let Some(err) = self.missing_private_attr_read_error(name) {
                return Err(err);
            }
            // A Nil slot of a declared local is a declared variable: an
            // unreached `my` (a CATCH after a `die` before the `my`) reads as
            // the slot's Nil, never as an undeclared name -- the compiler
            // resolved the name to this slot, so there is nothing to probe
            // (#14325). An unbound required sub-signature leaf fails its bind
            // instead (`bind_sub_signature_from_value`).
            // An unreached `my @a` / `my %h` is the empty aggregate.
            if name.starts_with('@') && Interpreter::is_plain_lexical_name(name) {
                self.stack.push(Value::real_array(Vec::new()));
                return Ok(());
            }
            if name.starts_with('%') && Interpreter::is_plain_lexical_name(name) {
                self.stack
                    .push(Value::hash(crate::value::ValueMap::default()));
                return Ok(());
            }
            // `is default(...)`: return the default value instead of Nil.
            if let Some(def) = self.var_default(name) {
                self.stack.push(def.clone());
                return Ok(());
            }
            // No constraint probe here on purpose (ADR-0042 slice 3). A typed
            // scalar lexical never reaches this branch: its declaration seeds
            // the type object and a Nil assignment resets to it in the SetLocal
            // store path (`typed_scalar_nil_seed_value`), and since the cell
            // carries the constraint the boxed form returns above. What DOES
            // read Nil here is a `Mu $b = Nil` parameter default, whose Nil is
            // genuine — the process-global map this used to consult existed
            // only to tell those two apart by scope-blind luck.
        }
        self.stack.push(val);
        Ok(())
    }

    /// Box the just-declared scalar local at `idx` into a shared `ContainerRef`
    /// cell placed in BOTH the slot and the env entry, so a directly-nested named
    /// sub that writes the lexical by name (via `SetGlobal` through env) and the
    /// owner that reads it by slot observe one cell — enabling cross-call
    /// accumulation without the `env_dirty` blanket reconcile. A `&` code
    /// variable is boxed too: a module's file-scope `my &f` that a routine
    /// fills at load time has no mainline bucket to share through (#16824).
    /// The other skips mirror `box_captured_lexicals`: never an already-shared cell, never a reference/identity-bearing value,
    /// and never a name the legacy atomic lane currently owns. (The
    /// type/`where`-constraint refusal that used to be listed here was retired
    /// with ADR-0055 slice 1 — the constraint belongs to the container now, so
    /// a write reaching the scalar through its cell re-checks it.)
    pub(crate) fn box_decl_local_cell(&mut self, code: &CompiledCode, idx: usize) {
        self.box_decl_local_cell_any_sigil(code, idx);
    }

    /// Record on the declared scalar local `idx`'s shared cell that it is a
    /// fresh, writable binding, decided by this frame. A nested routine writing
    /// the variable by name then asks the cell instead of the name-keyed
    /// registry, which may hold a caller's same-named readonly parameter
    /// (ADR-11142 §2.3, #11165). Only a declaration store calls this: the other
    /// boxing sites may box a parameter or a loop alias, whose writability this
    /// does not know. A later readonly mark of the same binding (`constant`, a
    /// trait, an immutable `:=`) re-decides it
    /// ([`Self::record_readonly_on_own_binding`]). A cell that already carries
    /// a decision (an immutable `:=` binding cell) keeps it. The cell of a
    /// sigilless term is no container of its own: it stays undecided.
    // Cost: O(1).
    pub(crate) fn decide_declared_binding_writable(&self, code: &CompiledCode, idx: usize) {
        if code.locals[idx].starts_with(['&', '@', '%', '\\']) {
            return;
        }
        if let Some(ValueView::ContainerRef(cell)) = self.locals.get(idx).map(Value::view)
            && cell.binding_decision().is_none()
        {
            cell.set_binding_decision(None);
        }
    }

    /// Whether the sigilless term `sym` (in local `slot`, or a term of an
    /// enclosing scope for `u32::MAX`) is bound to a bare value its frame boxed
    /// so that a nested routine can read it: the cell is no container of the
    /// program's.
    // Cost: O(1): one slot read or one env probe.
    pub(crate) fn boxed_term_holds_value(&self, slot: u32, sym: crate::symbol::Symbol) -> bool {
        if crate::runtime::term_names::term_spelling(sym.as_str()).is_none() {
            return false;
        }
        if slot == u32::MAX {
            // Of an enclosing scope: what that scope bound answers, not a
            // same-named term of the calling frame.
            return match self.free_term_is_value(sym.as_str()) {
                Some(true) => true,
                Some(false) => self
                    .free_scalar_binding(sym.as_str(), sym)
                    .is_some_and(|v| Self::bound_value_of_element(&v).is_some()),
                None => false,
            };
        }
        self.locals.get(slot as usize).is_some_and(|v| {
            v.is_container_ref()
                && (Self::bound_value_of_element(v).is_some()
                    || (crate::env::sigilless_readonly_keys_possible()
                        && self
                            .env()
                            .get_sym(crate::meta_ns::MetaNs::SigillessReadonly.key(sym))
                            .is_some_and(Value::truthy)))
        })
    }

    /// Re-decide the frame's own binding of `name` as readonly for `kind`, when
    /// a declaration-time mark (`constant`, `is readonly`-style traits, an
    /// immutable `:=` that kept a bare value) lands on a variable whose shared
    /// cell this frame already decided (see
    /// [`Self::decide_declared_binding_writable`]). The registry mark the
    /// caller also makes stays the source of truth for the frame's own writes;
    /// this keeps the cell, which writers in other frames ask, in agreement.
    // Cost: O(s), s = slots of `name` in `code` (almost always 1).
    pub(crate) fn record_readonly_on_own_binding(
        &self,
        code: &CompiledCode,
        name: &str,
        kind: crate::ast::ReadonlyKind,
    ) {
        if !crate::value::readonly_binding_cells_possible() {
            return;
        }
        let bare = name.trim_start_matches('$');
        let sym = crate::symbol::Symbol::intern(bare);
        for &slot in code.local_slots_of(sym) {
            if let Some(v) = self.locals.get(slot as usize) {
                redecide_readonly(v, kind);
            }
        }
        if let Some(v) = self.env().get_sym(sym) {
            redecide_readonly(v, kind);
        }
    }

    /// [`Self::record_readonly_on_own_binding`] for the variable in `slot`
    /// alone: another block's variable of that name can be in another slot of
    /// the frame, and in the env.
    // Cost: O(1).
    pub(crate) fn record_readonly_on_slot(&self, slot: usize, kind: crate::ast::ReadonlyKind) {
        if crate::value::readonly_binding_cells_possible()
            && let Some(v) = self.locals.get(slot)
        {
            redecide_readonly(v, kind);
        }
    }

    /// [`Self::box_decl_local_cell`] admitting a `&` code variable too. Used
    /// for a local an escaping `our sub` captures (#11051): a module-level
    /// `my &backend` that an exported sub reassigns must alias one cell with
    /// the closures the module mainline created over it.
    pub(crate) fn box_decl_local_cell_any_sigil(&mut self, code: &CompiledCode, idx: usize) {
        let name = &code.locals[idx];
        // `@`/`%` containers captured-and-mutated in place by a nested named sub
        // (e.g. a user `trait_mod:<is>` pushing to an outer `@names`) are boxed as
        // a whole-container cell so the sub's by-name mutation and the owner's
        // by-name read alias one cell (docs/captured-outer-cell-sharing.md §7.2).
        if name.starts_with('@') || name.starts_with('%') {
            self.box_decl_local_container_cell(code, idx, false);
            return;
        }
        let rebound = code.rebound_slots.contains(&(idx as u32));
        self.box_scalar_local_cell(Some(code), idx, name, rebound);
    }

    /// Box the plain scalar local `idx`, named `name`, into a shared cell
    /// placed in the slot and the env alike ([`Self::box_decl_local_cell`]'s
    /// scalar leg); `rebound` when the frame rebinds it (`$a := ...`), which
    /// needs a binding cell.
    // Cost: O(1).
    pub(crate) fn box_scalar_local_cell(
        &mut self,
        code: Option<&CompiledCode>,
        idx: usize,
        name: &str,
        rebound: bool,
    ) {
        if self.locals[idx].is_container_ref() {
            crate::value::name_container_cell(&self.locals[idx], name);
            // An `our` variable has its cell from the declaration on.
            if rebound && Self::binding_cell_of(&self.locals[idx]).is_none() {
                let binding =
                    crate::vm::vm_register_ops::wrap_in_binding_cell(self.locals[idx].clone());
                self.locals[idx] = binding.clone();
                self.env_mut().insert(name.to_string(), binding);
            }
            return;
        }
        // Mirrors `box_captured_lexicals`: decline while the name-keyed legacy
        // atomic lane owns this binding's value (see `legacy_atomic_lane_owns`).
        if self.legacy_atomic_lane_owns(name.trim_start_matches('$')) {
            return;
        }
        let cur = self.locals[idx].clone();
        // The Any type object (uninitialized-scalar seed, PLAN 8.5 step 3) is
        // boxed like the old Nil seed; other reference/identity-bearing values
        // are skipped (mirrors `box_captured_lexicals`, including its
        // Seq/HyperSeq/RaceSeq/Slip exclusion --
        // `news/2026-08/atomic-cell-shape-refusal-asymmetry-resolved.md`).
        // ADR-0055 slice 1 (2026-08-28): `Package`, `Array` and `Hash` left this
        // list, and the type-constraint refusal below it went entirely -- an
        // unboxed captured-and-mutated lexical is precisely the residue the
        // vouch/cell dichotomy has to cover.
        // A code value is boxed like any scalar value: a `&` code variable
        // holds a `Sub` by nature, and a `$` scalar holding one (`my $err =
        // sub {...}` that a module sub reassigns) must alias one cell with the
        // closures built over it, or a worker thread reads a stale snapshot.
        if !cur.is_any_type_object()
            && matches!(
                cur.view(),
                ValueView::Proxy { .. }
                    | ValueView::Seq(..)
                    | ValueView::HyperSeq(..)
                    | ValueView::RaceSeq(..)
                    | ValueView::Slip(..)
            )
        {
            return;
        }
        let mut container = self.cell_of_captured_local(code, idx, name, cur.into_container_ref());
        if let Some(code) = code {
            self.register_held_slot_cell_constraint(code, idx, &container, name);
            self.mark_fresh_held_slot_cell_declared_untyped(code, idx, &container, name);
        } else {
            self.register_container_cell_constraint_for_name(&container, name);
            self.mark_fresh_cell_declared_untyped(&container, name);
        }
        // The declaration's own container: its descriptor names the variable
        // (`.VAR.name` through any parameter aliasing it, `f(my $*OUT)`).
        crate::value::name_container_cell(&container, name);
        // A lexical this frame later rebinds (`$a := ...`) needs a binding
        // cell so the rebind reaches every sharer of the cell.
        if rebound {
            container = crate::vm::vm_register_ops::wrap_in_binding_cell(container);
        }
        self.locals[idx] = container.clone();
        // The slot's own symbol, when it is spelled as `name` is.
        let sym = code
            .and_then(|code| code.locals_sym.get(idx).copied())
            .filter(|sym| sym.as_str() == name)
            .unwrap_or_else(|| Symbol::intern(name));
        crate::env::note_env_key(name);
        self.env_mut().insert_sym(sym, container.clone());
        // Track C: keep a running thread's shared snapshot pointing at the cell
        // (mirrors box_captured_lexicals).
        if self.threads.shared_vars_active {
            loan_env!(self, set_shared_var(name, container.clone()));
        }
    }

    /// Box a just-declared `@`/`%` container local into a shared `ContainerRef`
    /// cell placed in BOTH the slot and the env entry (the array/hash `:=` cell
    /// shape), so a nested named sub that mutates the container by name and the
    /// owner that reads it by name observe one cell. The mutating-method and
    /// element-assign write-back paths already descend through the cell
    /// (the `Array`/`Hash` mutator rows through `ReceiverPlace::slot`, which is `env_root_descended_mut`),
    /// and `GetArrayVar`/`GetHashVar` `into_deref()` the cell on read.
    ///
    /// `unvouched_capture` marks the ADR-0055 unvouched-escaping-capture trigger
    /// (`CompiledCode::needs_cell_captured_containers`). There the cell is not
    /// an optimisation but the only thing that distinguishes the closure's
    /// binding from a same-named container in whatever frame happens to be
    /// calling it, so an already-celled slot is REBOUND to a fresh cell instead
    /// of being left alone. Same-named `my` locals share one slot, so a second
    /// block's declaration finds the first block's cell sitting there; keeping
    /// it would both hand two `my` bindings one container and leave `env` naming
    /// the first block's leftover plain array, which the escaping closure then
    /// captured instead of the cell — the owner saw an empty container and the
    /// writes surfaced one block late (`t/container-capture-cell-dichotomy.t`
    /// 21-22). A `my` is a fresh binding; a fresh cell is what that means here.
    ///
    /// A TYPED container used to be refused the cell here, so it stayed
    /// hijackable — `my Int @a` lost to a same-named caller array where the
    /// untyped `my @a` did not. The refusal was written for the CONTAINER type
    /// traits (`my %h is BagHash = a => 1, b => 0, c => 2`), whose declaration
    /// store really does have to keep flowing through the assignment chokepoint
    /// that coerces the QuantHash: celling them dropped the initialiser and
    /// `%h` came out with one key instead of two (`roast/S02-types/baghash.t`,
    /// `mixhash.t`).
    ///
    /// But those traits never reached this check at all. `is BagHash` is
    /// invisible to `var_type_constraint` — which is exactly why
    /// `CompiledCode::compute_free_vars` carries its own `ApplyVarTrait` name
    /// scan, subtracting those names from `needs_cell_captured_containers`
    /// before this function is ever called. The check therefore only ever
    /// caught the ELEMENT-constraint case (`my Int @a`, `my Str %h`), which
    /// ADR-0042 made a property of the container: a write reaching the array
    /// through its cell still re-checks it, so it survives the cell intact.
    /// Narrowing the check to the NATIVE element types is therefore what it
    /// should always have been. Those genuinely do not survive the cell: a
    /// `my atomicint @values` element lives in the native/atomic lane, and
    /// celling the container puts a `ContainerRef` where `cas(@values[0], ...)`
    /// expects a native slot, so the read fails with "Cannot convert value to
    /// native integer type 'int'" (`roast/S17-lowlevel/cas-int.t`) -- the same
    /// lane `box_decl_local_cell` already declines via `legacy_atomic_lane_owns`
    /// for scalars. Ordinary object element types (`Int`, `Str`) take the cell
    /// and keep their check; all six QuantHash roast files stay green. Pinned by
    /// `t/typed-container-capture-cell.t`.
    /// The declared ELEMENT type of an `@`/`%` container lexical, looked up
    /// under both the sigilled and the bare spelling (the metadata is
    /// registered under whichever the declaration used).
    pub(super) fn container_element_type_constraint(&self, name: &str) -> Option<String> {
        loan_env!(self, var_type_constraint(name)).or_else(|| {
            loan_env!(
                self,
                var_type_constraint(name.trim_start_matches(['@', '%']))
            )
        })
    }

    pub(crate) fn box_decl_local_container_cell(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        unvouched_capture: bool,
    ) {
        let cur = if self.locals[idx].is_container_ref() {
            if !unvouched_capture {
                return;
            }
            self.locals[idx].deref_container()
        } else {
            self.locals[idx].clone()
        };
        // A slot something rebinds (`%qh := Set.new(...)` in a closure) takes
        // its binding cell whatever it holds now: an immutable Set, Bag or
        // Map is a binding to replace, not a container to write through
        // (ADR-12529 §3, slice 29).
        // A mutable QuantHash is left out: its `.values`/`.kv` write-back
        // (`vm_for_loop_body`) stores the updated weights by name and does not
        // see through a binding cell yet.
        let rebound = code.rebound_slots.contains(&(idx as u32))
            && !matches!(
                cur.view(),
                ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
            );
        if !rebound && !matches!(cur.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            return;
        }
        let name = code.locals[idx].clone();
        // A NATIVE element type keeps flowing through the assignment
        // chokepoint: its elements are native slots, not Values, so a
        // `ContainerRef` in the way breaks `cas`/atomic access (see the doc
        // comment above).
        if self
            .container_element_type_constraint(&name)
            .is_some_and(|t| is_native_element_type(&t))
        {
            return;
        }
        let mut container = cur.into_container_ref();
        // A container a closure (or this frame) rebinds with `:=` takes a
        // binding cell from the start, so every closure that captures it,
        // before or after the rebind, shares the binding the rebind reseats
        // (ADR-12529 §3, slice 25; scalars: #9307).
        if rebound {
            container = crate::vm::vm_register_ops::wrap_in_binding_cell(container);
        }
        self.locals[idx] = container.clone();
        self.env_mut().insert(name.clone(), container.clone());
        if self.threads.shared_vars_active {
            loan_env!(self, set_shared_var(&name, container));
        }
    }
}

/// Whether an element type names a NATIVE representation — one whose
/// elements are raw machine slots rather than `Value`s, so a `ContainerRef`
/// in front of the container breaks native/atomic element access.
pub(super) fn is_native_element_type(constraint: &str) -> bool {
    let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
    crate::runtime::native_types::is_native_int_type(base)
        || matches!(base, "num" | "num32" | "num64" | "str")
}

/// Turn the decision a binding cell already carries into readonly for `kind`.
// Cost: O(1).
fn redecide_readonly(binding: &Value, kind: crate::ast::ReadonlyKind) {
    if let ValueView::ContainerRef(cell) = binding.view()
        && cell.binding_decision().is_some()
    {
        cell.set_binding_decision(Some(kind));
    }
}

/// Whether the type object `held` is what a variable declared with the type
/// `declared` holds before its first assignment, and not a value it was bound
/// to (`my $b := Int`).
// Cost: O(1).
fn holds_its_undefined_value(declared: Option<&str>, held: &Value) -> bool {
    match declared {
        Some(ty) => !held.is_any_type_object() || ty == "Any",
        None => held.is_any_type_object(),
    }
}
