//! A subscript assignment or binding through a user `postcircumfix:<[ ]>` /
//! `<{ }>` candidate (#16294).
//!
//! `@a[1.5] = v` with Array::Rounded's `multi sub postcircumfix:<[ ]>(R:D \SELF,
//! Any:D \index) { old-same SELF, index.round }` stores into the element the
//! candidate addresses: rakudo assigns to the container the delegating CORE
//! call returns. The store here is native, so the candidate is run first, in a
//! capture mode, only to learn the index its delegation to the CORE routine
//! used; the native store then goes to that index.

use super::*;

/// What a remembered "no candidate delegated" answer of
/// `remap_index_through_user_postcircumfix` is keyed by.
#[derive(Clone, PartialEq, Eq, Hash)]
pub(crate) struct SubscriptCaptureKey {
    dispatcher_id: usize,
    kind: u8,
    target_id: (usize, usize),
    index_keys: Vec<Symbol>,
}

impl Interpreter {
    /// Replace the index on top of the stack (`[value, index]`) with the index
    /// a matching user `postcircumfix` candidate hands the CORE subscript
    /// routine, when the target is an object such a candidate is written for.
    /// Leaves the stack alone when no candidate of the name takes the assigned
    /// value, no user candidate accepts `(target, index)`, or none delegates
    /// to the CORE routine.
    // Cost: O(1) when no candidate takes the assigned value or the target is
    // not an object; otherwise one candidate resolution and one call of it.
    pub(super) fn remap_index_through_user_postcircumfix(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        if self.stack.len() < 2 {
            return Ok(());
        }
        // No candidate can apply without a routine of that name in scope:
        // skip the probing (and its argument clones) for every plain store.
        if !self.user_subscript_candidate_possible(
            crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional),
            is_positional,
        ) {
            return Ok(());
        }
        // No candidate takes a plain list by the type of its first parameter
        // (`Math::SparseMatrix:D $mat`): CORE stores (#21074). The answer is
        // memoized here for the lean store (`user_subscripts_reject_slot`).
        if is_positional && let Some(slot) = target_slot {
            let held = self.locals.get(slot as usize).map(Value::deref_container);
            if held.is_some_and(|held| self.plain_list_skips_user_subscript_filled(&held)) {
                return Ok(());
            }
        }
        let op_name = crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional);
        // rakudo dispatches the store as the assignment form, the
        // three-argument call `postcircumfix:<[ ]>(target, index, value)` (a
        // bind passes `:BIND(value)` instead): a candidate that only reads --
        // two arguments, or a slurpy slice reader such as upstream
        // NativeCall's `(CArray:D \array, *@pos)` -- is never called for it,
        // and CORE's candidate assigns through `ASSIGN-POS`/`ASSIGN-KEY`.
        // Without a candidate that takes the assigned value no user routine
        // can decide the element, so the probe below (which runs a read
        // candidate) must not run: it called NativeCall's `AT-POS` reader on
        // every `CArray` store before the store itself.
        // Without a user `proto`, CORE's assignment candidates win over any
        // user candidate that would delegate this way (#21815): the store is
        // CORE's, or a plain assignment form's.
        if !self.user_operator_takes_stores(op_name) {
            return Ok(());
        }
        let Some(target) = target_slot
            .and_then(|slot| self.locals.get(slot as usize).cloned())
            .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
            .map(|value| value.deref_container())
        else {
            return Ok(());
        };
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..) | ValueView::Array(..)
        ) {
            return Ok(());
        }
        let index = self.stack[self.stack.len() - 1].clone();
        // The same rule per store: the assignment form for this target and
        // index must reach a candidate that takes the assigned value, not
        // only some candidate of the name (a read-only candidate for another
        // class is not called because an unrelated class has an assignment
        // form). The function-table resolution cannot see a candidate set a
        // block's `use` imported or a `sub EXPORT` hook handed the unit, so
        // with either in scope a miss proves nothing and the probe runs.
        let (assigned, _) = Self::unwrap_bind_index_value(self.stack[self.stack.len() - 2].clone());
        let assign_form_args = vec![target.clone(), index.clone(), assigned];
        let table_assign_form = self
            .resolve_function_with_types(op_name, &assign_form_args)?
            .is_some_and(|def| {
                crate::runtime::postcircumfix_assign_form::is_assign_form_candidate(&def)
            });
        if !table_assign_form
            && !self.lexical_operator_in_scope(op_name)
            && self
                .unit_visible_captured_family(Symbol::intern(op_name))
                .is_none()
        {
            return Ok(());
        }
        // Whether a candidate delegates to the CORE routine is a property of
        // the candidate set and of the kinds of the target and the index, so
        // once a run for those found no delegation, the same kinds skip the
        // resolution and the run (a CArray store paid ~1M Ir for NativeCall's
        // `postcircumfix:<[ ]>(CArray:D \array, $pos)`, which only reads
        // `array.AT-POS`, #16319).
        let memo_key = self.subscript_capture_memo_key(op_name, &target, &index);
        if let Some((key, _)) = &memo_key
            && self.caches.subscript_no_delegation.contains_key(key)
        {
            return Ok(());
        }
        let args = vec![target, index];
        let outer = self.dispatch.subscript_lvalue_capture.replace(None);
        let result = self.call_user_postcircumfix(op_name, args);
        let captured = std::mem::replace(&mut self.dispatch.subscript_lvalue_capture, outer);
        result?;
        match captured {
            Some(Some(index)) => {
                // The CORE routine got a `Seq` (`index.map(*.round)`) as its
                // positional slice; the native store takes a slice as a List.
                let index = if matches!(index.view(), ValueView::Seq(_)) {
                    Value::array(crate::runtime::utils::value_to_list(&index))
                } else {
                    index
                };
                let top = self.stack.len() - 1;
                self.stack[top] = index;
            }
            _ => {
                if let Some((key, keepalive)) = memo_key {
                    let memo = &mut self.caches.subscript_no_delegation;
                    if memo.len() >= 1024 {
                        memo.clear();
                    }
                    memo.insert(key, keepalive);
                }
            }
        }
        Ok(())
    }

    /// Whether a user `postcircumfix` family of the name `op_name` stands in
    /// CORE's place for a store: it has a `proto` of its own and a candidate
    /// that takes the assigned value.
    // Cost: O(1) with an unchanged function table without such a candidate;
    // else one proto lookup, and O(f) once per table version, f = routines.
    fn user_operator_takes_stores(&mut self, op_name: &str) -> bool {
        self.has_assign_form_postcircumfix(op_name)
            && !self.core_subscript_candidates_compete(op_name)
    }

    /// Whether a user `postcircumfix:<[ ]>` may decide which elements a store
    /// into a slice addresses.
    // Cost: as `user_operator_takes_stores`.
    pub(super) fn user_operator_decides_slices(&mut self) -> bool {
        let op_name = crate::lexical_builtin_op::postcircumfix_of_subscript(true);
        self.user_subscript_candidate_possible(op_name, true)
            && self.user_operator_takes_stores(op_name)
    }

    /// Whether any user `postcircumfix` routine named `op_name` could answer a
    /// subscript store: a candidate set a block's `use` imported, a family a
    /// `sub EXPORT` hook handed the unit, or a routine of that name in the
    /// function table (the three places [`Self::call_user_postcircumfix`]
    /// looks). `false` proves that call would find nothing.
    // Cost: O(1) with no operator scope open and an unchanged function table;
    // O(f) once per function-table version, f = registered routines.
    pub(crate) fn user_subscript_candidate_possible(
        &self,
        op_name: &str,
        is_positional: bool,
    ) -> bool {
        if self.lexical_operator_in_scope(op_name) {
            return true;
        }
        // The two operator symbols are interned once: a store pays no string
        // hash for the family probe.
        static OP_SYMS: std::sync::OnceLock<[Symbol; 2]> = std::sync::OnceLock::new();
        let syms = OP_SYMS.get_or_init(|| {
            [
                Symbol::intern(crate::lexical_builtin_op::postcircumfix_of_subscript(false)),
                Symbol::intern(crate::lexical_builtin_op::postcircumfix_of_subscript(true)),
            ]
        });
        let op_sym = syms[usize::from(is_positional)];
        debug_assert_eq!(op_sym.as_str(), op_name);
        if self.unit_visible_captured_family(op_sym).is_some() {
            return true;
        }
        self.function_table_has_user_subscript(op_name, is_positional)
    }

    /// Whether a user `postcircumfix` routine could answer an ordinary
    /// element read that the read fast path (`index_fast_path_element`) would
    /// otherwise serve: an operator scope is open, a `sub EXPORT` hook handed
    /// out a `postcircumfix` operator, or the function table holds a routine of that
    /// name. Conservative (an open scope or any exported family declines the
    /// fast path, and the general path makes the precise check) and cheaper
    /// than [`Self::user_subscript_candidate_possible`]: no env probe.
    // Cost: O(1) with an unchanged function table; O(f) once per
    // function-table version, f = registered routines.
    #[inline]
    pub(super) fn user_subscript_routine_may_answer(&self, is_positional: bool) -> bool {
        !self.dispatch.lexical_operator_scopes.is_empty()
            || self.module.export_amp_overrides_subscript
            || self.function_table_has_user_subscript(
                crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional),
                is_positional,
            )
    }

    /// Whether the positional subscript of `target` skips the user
    /// `postcircumfix:<[ ]>` resolution, `None` until the memo that answers
    /// it is computed ([`Self::plain_list_skips_user_subscript_filled`]).
    /// With a lexically imported family in scope (`use NativeCall`), that
    /// family alone is consulted, so it skips when none of its candidates
    /// takes `target` ([`Self::lexical_family_rejects_list_cached`]).
    /// Otherwise no `sub EXPORT` hook or unit-visible captured family may hand
    /// out the operator, so the function table is the only place a candidate
    /// could come from, and [`Self::user_subscript_list_rejected`] must say
    /// none there takes it.
    // Cost: O(s) with s = open operator scopes, once the memo is filled.
    #[inline]
    pub(super) fn plain_list_skips_user_subscript(&self, target: &Value) -> Option<bool> {
        self.list_kind_skips_user_subscript(plain_list_gate_bit(target)?)
    }

    /// [`Self::plain_list_skips_user_subscript`] for the list kind `bit`.
    // Cost: O(s) with s = open operator scopes, once the memo is filled.
    #[inline]
    fn list_kind_skips_user_subscript(&self, bit: u8) -> Option<bool> {
        if let Some(dispatcher) =
            self.lexical_operator_dispatcher(positional_subscript_sym().as_str())
        {
            return self.lexical_family_rejects_list_cached(dispatcher, bit);
        }
        if self.module.export_amp_overrides_subscript {
            return Some(false);
        }
        let answer = self.list_kind_rejected_cached(bit)?;
        Some(
            answer
                && self
                    .unit_visible_captured_family(positional_subscript_sym())
                    .is_none(),
        )
    }

    /// [`Self::plain_list_skips_user_subscript`], computing the memo entry
    /// when it is missing.
    // Cost: O(1) once the memo is filled.
    pub(super) fn plain_list_skips_user_subscript_filled(&mut self, target: &Value) -> bool {
        if let Some(answer) = self.plain_list_skips_user_subscript(target) {
            return answer;
        }
        let Some(bit) = plain_list_gate_bit(target) else {
            return false;
        };
        if let Some(dispatcher) = self
            .lexical_operator_dispatcher(positional_subscript_sym().as_str())
            .cloned()
        {
            return self.lexical_family_rejects_list(&dispatcher, target, bit);
        }
        self.unit_visible_captured_family(positional_subscript_sym())
            .is_none()
            && self.user_subscript_list_rejected(target)
    }

    /// Whether CORE answers the `[ ]` of every untyped `Array` with no role
    /// composed onto it: no user `postcircumfix:<[ ]>` is in reach, or none
    /// takes such an array. `false` while the memo is not computed
    /// ([`Self::settle_plain_array_subscript`]).
    // Cost: O(1) with an unchanged function table, plus O(s) with s = open
    // operator scopes when a candidate is in reach.
    #[cfg(feature = "jit")]
    #[inline]
    pub(super) fn core_subscripts_plain_arrays(&self) -> bool {
        !self.user_subscript_routine_may_answer(true)
            || self.list_kind_skips_user_subscript(PLAIN_ARRAY_GATE_BIT) == Some(true)
    }

    /// Compute the memo [`Self::core_subscripts_plain_arrays`] reads, when a
    /// user `postcircumfix:<[ ]>` is in reach.
    // Cost: as `core_subscripts_plain_arrays` once the memo is filled.
    #[cfg(feature = "jit")]
    pub(super) fn settle_plain_array_subscript(&mut self) {
        if self.user_subscript_routine_may_answer(true)
            && self
                .list_kind_skips_user_subscript(PLAIN_ARRAY_GATE_BIT)
                .is_none()
        {
            self.plain_list_skips_user_subscript_filled(&Value::real_array(Vec::new()));
        }
    }

    /// Whether the plain array in local `slot` (in its own word, or inside its
    /// binding cell) is one that no user `postcircumfix:<[ ]>` in reach takes,
    /// so CORE stores into it. `false` while the memo is not computed: the
    /// general store computes it (`remap_index_through_user_postcircumfix`).
    // Cost: O(s) with s = open operator scopes, plus one cell lock for a cell.
    #[inline(never)]
    pub(super) fn user_subscripts_reject_slot(&self, slot: usize) -> bool {
        self.locals[slot]
            .with_deref(|held| self.plain_list_skips_user_subscript(held) == Some(true))
    }

    /// Read-only half of [`Self::lexical_family_rejects_list`].
    // Cost: O(1).
    fn lexical_family_rejects_list_cached(&self, dispatcher: &Value, bit: u8) -> Option<bool> {
        let id = lexical_family_memo_id(dispatcher)?;
        self.caches
            .lexical_subscript_list_gate
            .borrow()
            .get(&(id, bit))
            .map(|(_, rejects)| *rejects)
    }

    /// Whether every candidate of the lexically bound `postcircumfix:<[ ]>`
    /// family `dispatcher` rejects `target`, a plain list of kind `bit`, by
    /// the nominal type of its first positional parameter (as
    /// [`Self::user_subscript_list_rejected`] decides for the function
    /// table). Memoized per (family, list kind); the entry keeps the
    /// dispatcher alive so its id is not reused.
    // Cost: O(1) once known; O(c * t) once per family and list kind.
    fn lexical_family_rejects_list(&mut self, dispatcher: &Value, target: &Value, bit: u8) -> bool {
        let Some(id) = lexical_family_memo_id(dispatcher) else {
            return false;
        };
        if let Some(answer) = self.lexical_family_rejects_list_cached(dispatcher, bit) {
            return answer;
        }
        let candidates = match dispatcher.view() {
            ValueView::Sub(data) => Self::captured_dispatch_candidates(&data),
            _ => None,
        };
        let rejects = match candidates {
            Some(candidates) if !candidates.is_empty() => candidates.iter().all(|candidate| {
                let ValueView::Sub(data) = candidate.view() else {
                    return false;
                };
                let params = data.param_defs.clone();
                self.first_param_rejects_list(&params, target)
            }),
            _ => false,
        };
        self.caches
            .lexical_subscript_list_gate
            .borrow_mut()
            .insert((id, bit), (dispatcher.clone(), rejects));
        rejects
    }

    /// Whether the positional subscript of `target`, a plain built-in list,
    /// is known to be answered by CORE although the function table holds user
    /// `postcircumfix:<[ ]>` routines: the first positional parameter of every
    /// one of them is typed with a nominal type that a plain list of that kind
    /// does not match (`Math::SparseMatrix:D $mat`, `Pretty::Table $n`), so
    /// none can accept it and the multi resolution would only rediscover that
    /// (#21074). A `where` clause or sub-signature only narrows a candidate,
    /// so it does not change the answer; an untyped, slurpy, capture,
    /// parameterized, coercion or subset-typed first parameter answers "may
    /// accept". Read-only: `None` until [`Self::user_subscript_list_rejected`]
    /// computed it for this table version.
    // Cost: O(1).
    #[inline]
    pub(super) fn user_subscript_list_rejected_cached(&self, target: &Value) -> Option<bool> {
        self.list_kind_rejected_cached(plain_list_gate_bit(target)?)
    }

    /// [`Self::user_subscript_list_rejected_cached`] for the list kind `bit`.
    // Cost: O(1).
    #[inline]
    fn list_kind_rejected_cached(&self, bit: u8) -> Option<bool> {
        let (version, known, reject) = self.caches.user_subscript_list_gate.get();
        (version == self.functions_version_lock_free() && known & bit != 0)
            .then_some(reject & bit != 0)
    }

    /// [`Self::user_subscript_list_rejected_cached`], computing the answer
    /// for this table version when it is not known yet. `false` for a target
    /// that is not a plain built-in list.
    // Cost: O(1) once known; O(f + c * t) once per table version and list
    // kind, f = registered routines, c = candidates of the family, t = a type
    // check.
    pub(super) fn user_subscript_list_rejected(&mut self, target: &Value) -> bool {
        let Some(bit) = plain_list_gate_bit(target) else {
            return false;
        };
        if let Some(answer) = self.user_subscript_list_rejected_cached(target) {
            return answer;
        }
        let version = self.functions_version_lock_free();
        let op_name = crate::lexical_builtin_op::postcircumfix_of_subscript(true);
        let mut defs = Vec::new();
        let mut unknown = false;
        {
            let functions = &self.types.routines().functions;
            for key in functions.keys_including_pending() {
                if !key.as_str().contains(op_name) {
                    continue;
                }
                match functions.get_materialized(*key) {
                    Some(def) => defs.push(def.clone()),
                    None => unknown = true,
                }
            }
        }
        let representative = target.clone();
        let rejected = !unknown
            && !defs.is_empty()
            && defs
                .iter()
                .all(|def| self.first_param_rejects_list(&def.param_defs, &representative));
        let (cached_version, known, reject) = self.caches.user_subscript_list_gate.get();
        let (known, reject) = if cached_version == version {
            (known, reject)
        } else {
            (0, 0)
        };
        self.caches.user_subscript_list_gate.set((
            version,
            known | bit,
            if rejected {
                reject | bit
            } else {
                reject & !bit
            },
        ));
        rejected
    }

    /// Whether the first positional parameter of `params` rejects `list` by
    /// nominal type alone (see [`Self::user_subscript_list_rejected`]).
    // Cost: O(p + t), p = parameters, t = one type check.
    fn first_param_rejects_list(&mut self, params: &[crate::ast::ParamDef], list: &Value) -> bool {
        let Some(param) = params.iter().find(|p| !p.named && !p.is_invocant) else {
            return false;
        };
        if param.slurpy
            || param.double_slurpy
            || param.literal_value.is_some()
            || param.type_capture.is_some()
            || param.name.starts_with('|')
        {
            return false;
        }
        let Some(constraint) = param.type_constraint.as_deref() else {
            return false;
        };
        let (base, _smiley) = crate::runtime::types::strip_type_smiley(constraint);
        if base.is_empty()
            || base.contains(['[', '(', '|', '&'])
            || matches!(base, "Mu" | "Any")
            || self.types.is_subset_type_name(base)
        {
            return false;
        }
        !self.type_matches_value(base, list)
    }

    /// The version of the function table installed in this context, without
    /// taking the routine tables' lock while nothing was written since the last
    /// call (#23198). The registry write generation names one content of the
    /// routine tables: `routines_mut` and the swap to another context's tables
    /// both move it, and a swap back restores it together with the tables.
    // Cost: O(1): one or two atomic loads, plus a read lock once per generation.
    #[inline]
    fn functions_version_lock_free(&self) -> u64 {
        let generation = self.types.registry_write_generation();
        let (memo_generation, version) = self.caches.functions_version_memo.get();
        if memo_generation == generation {
            debug_assert_eq!(
                version,
                self.types.routines().functions.version(),
                "the function table changed without moving the registry write generation"
            );
            return version;
        }
        let version = self.types.routines().functions.version();
        self.caches
            .functions_version_memo
            .set((generation, version));
        version
    }

    /// Whether the function table holds a routine named `op_name` (the
    /// `postcircumfix` of the subscript kind), memoized per table version.
    // Cost: O(1) with an unchanged function table; O(f) once per
    // function-table version, f = registered routines.
    fn function_table_has_user_subscript(&self, op_name: &str, is_positional: bool) -> bool {
        let version = self.functions_version_lock_free();
        let (known_bit, answer_bit) = if is_positional {
            (1u8, 2u8)
        } else {
            (4u8, 8u8)
        };
        let (cached_version, bits) = self.caches.user_subscript_routine_gate.get();
        if cached_version == version && bits & known_bit != 0 {
            return bits & answer_bit != 0;
        }
        let present = self
            .types
            .routines()
            .functions
            .keys_materialized()
            .any(|key| key.as_str().contains(op_name));
        let mut bits = if cached_version == version { bits } else { 0 };
        bits |= known_bit | if present { answer_bit } else { 0 };
        self.caches.user_subscript_routine_gate.set((version, bits));
        present
    }

    /// The key a "no candidate delegated" answer is remembered under, with the
    /// values whose addresses it contains (kept alive by the entry): the
    /// lexical dispatcher in scope, the target's class (or its composition
    /// node) and the index's type key. `None` for a shape that is not
    /// remembered: no lexical dispatcher in scope, an `Array` target, or an
    /// index without a type key.
    // Cost: O(s + 1), s = nested operator scopes.
    fn subscript_capture_memo_key(
        &mut self,
        op_name: &str,
        target: &Value,
        index: &Value,
    ) -> Option<(SubscriptCaptureKey, Vec<Value>)> {
        let dispatcher = self.lexical_operator_dispatcher(op_name)?.clone();
        let ValueView::Sub(data) = dispatcher.view() else {
            return None;
        };
        let dispatcher_id = &*data as *const _ as usize;
        let (kind, target_id) = match target.view() {
            ValueView::Instance { class_name, .. } => (1u8, (class_name.id() as usize, 0)),
            ValueView::Mixin(inner, mixins) => match inner.view() {
                ValueView::Instance { class_name, .. } => (
                    2u8,
                    (
                        &**mixins as *const crate::value::MixinOverrides as usize,
                        class_name.id() as usize,
                    ),
                ),
                _ => return None,
            },
            _ => return None,
        };
        let index_keys = self.multi_arg_type_keys_with_named(std::slice::from_ref(index))?;
        Some((
            SubscriptCaptureKey {
                dispatcher_id,
                kind,
                target_id,
                index_keys,
            },
            vec![dispatcher, target.clone()],
        ))
    }

    /// Call the user `postcircumfix` candidate that accepts `args`, the way
    /// the read side finds it: the candidates a block's `use` imported, a
    /// family a `sub EXPORT` hook handed out, or a registered one whose
    /// invocant is typed with a user class (the CORE candidates take an
    /// untyped invocant, so only such a candidate outranks them).
    // Cost: one candidate resolution and one call of it.
    fn call_user_postcircumfix(
        &mut self,
        op_name: &str,
        args: Vec<Value>,
    ) -> Result<(), RuntimeError> {
        if let Some(result) = self.try_lexical_operator_candidates(op_name, args.clone()) {
            result?;
            return Ok(());
        }
        if self
            .try_exported_captured_family(op_name, args.clone())?
            .is_some()
        {
            return Ok(());
        }
        if let Some(def) = self.resolve_function_with_types(op_name, &args)?
            && def.param_defs.first().is_some_and(|p| {
                p.type_constraint.as_deref().is_some_and(|t| {
                    let t = t.trim_end_matches([':', 'D', 'U', '?']);
                    !t.is_empty() && !Self::is_builtin_type(t)
                })
            })
        {
            self.call_user_subscript(&def, args)?;
        }
        Ok(())
    }

    /// What a user-declared `postcircumfix:<[ ]>` / `postcircumfix:<{ }>`
    /// answers for `target[index]`, `None` when no candidate takes the two.
    // Cost: O(1) in a program without one; else a dispatch and the call.
    pub(super) fn user_subscript_answer(
        &mut self,
        target: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        if matches!(
            target.view(),
            ValueView::Instance { .. }
                | ValueView::Mixin(..)
                | ValueView::Array(..)
                | ValueView::Hash(_)
        )
            // A typed array can carry a user-defined postcircumfix overload
            // (`DataSlice @rows, Whatever`) that turns `rows[*]` into a new
            // object.  The Whatever-specific mixin path below must retain its
            // own handling, but ordinary arrays and instances (`DataFrame:D $df,
            // Whatever`) need overload resolution here.
            && (!matches!(index.view(), ValueView::Whatever)
                || matches!(target.view(), ValueView::Array(..) | ValueView::Instance { .. })
                // A punned role instance is a mixin over an `Instance`.
                || matches!(target.view(), ValueView::Mixin(inner, _)
                    if matches!(inner.view(), ValueView::Instance { .. })))
            // No user routine named so in scope (the three places below look):
            // skip the argument vectors and the resolution of every plain
            // `@a[$i]` read (#15394).
            && self.user_subscript_candidate_possible(
                crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional),
                is_positional,
            )
            // A plain list that no user candidate in the table can take by
            // type (#21074).
            && !(is_positional && self.plain_list_skips_user_subscript_filled(target))
        {
            // A typed `CArray` element read through NativeCall's imported
            // family, answered by the VM (ADR-22471 D2).
            if is_positional && let Some(elem) = self.try_carray_read_intrinsic(target, index) {
                return elem.map(Some);
            }
            let op_name = crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional);
            let args = vec![target.clone(), index.clone()];
            // The candidates a block-scoped `use` imported come first; none
            // accepting the operands leaves the subscript to the built-in
            // (ADR-8751 stage 2).
            if let Some(result) = self.try_lexical_operator_candidates(op_name, args.clone()) {
                if let Some(value) = result? {
                    return Ok(Some(value));
                }
            } else if let Some(value) = self.try_exported_captured_family(op_name, args.clone())? {
                // A `sub EXPORT` hook handed the family out as `&postcircumfix:<[ ]>`:
                // its candidates are private to the exporter, so the registry
                // below never holds them (Red's JSON-column subscripts).
                return Ok(Some(value));
            } else if let Some(def) = self
                .resolve_function_with_types(op_name, &args)
                .ok()
                .flatten()
                // Without a user `proto`, CORE's read candidates join the
                // family and outrank a user candidate with a capture or a
                // slurpy unless it is narrower than them (#21928).
                .filter(|def| {
                    !self.core_subscript_candidates_compete(op_name)
                        || !self.core_read_candidate_outranks(def, index)
                })
            {
                return self.call_user_subscript(&def, args).map(Some);
            }
        }
        Ok(None)
    }

    /// [`Self::user_subscript_answer`] for the subscript whose aggregate and
    /// index are on top of the stack, in their place. `false` leaves them: no
    /// candidate takes them, or what it answered is no container although the
    /// reader `wants_container`.
    // Cost: as `user_subscript_answer`.
    pub(super) fn answer_user_subscript_on_top(
        &mut self,
        is_positional: bool,
        wants_container: bool,
    ) -> Result<bool, RuntimeError> {
        if !self.user_subscript_candidate_possible(
            crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional),
            is_positional,
        ) {
            return Ok(false);
        }
        let [.., target, index] = self.stack.as_slice() else {
            return Ok(false);
        };
        let (target, index) = (target.deref_container(), index.deref_container());
        let Some(answer) = self.user_subscript_answer(&target, &index, is_positional)? else {
            return Ok(false);
        };
        if wants_container && !answer.is_container_ref() && !answer.is_proxy_value() {
            return Ok(false);
        }
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(answer);
        Ok(true)
    }
}

/// The memo key of a lexically bound operator family: its dispatcher's
/// identity, `None` for one that cannot be remembered (not a captured
/// family, one grown by `add_dispatchee`, or one whose `proto` shadows
/// CORE, where a declined call is an error rather than the CORE answer).
// Cost: O(1).
fn lexical_family_memo_id(dispatcher: &Value) -> Option<u64> {
    let ValueView::Sub(data) = dispatcher.view() else {
        return None;
    };
    if data
        .env
        .contains_key_sym(crate::symbol::wk::multi_dispatch_proto_shadows_core())
        || !data.routine_cell.added_dispatchees().is_empty()
    {
        return None;
    }
    Some(data.id)
}

/// The bit of [`plain_list_gate_bit`] for an untyped `Array`.
const PLAIN_ARRAY_GATE_BIT: u8 = 2;

/// The bit of [`crate::runtime::resolution_caches`]'s
/// `user_subscript_list_gate` for `target`'s list kind, when `target` is a
/// plain built-in list: an untyped, unshaped, eager `List`/`Array` (or its
/// itemized form) with no declared container type and no native storage.
// Cost: O(1).
#[inline]
pub(super) fn plain_list_gate_bit(target: &Value) -> Option<u8> {
    let ValueView::Array(data, kind) = target.view() else {
        return None;
    };
    if data.value_type.is_some()
        || data.declared_type.is_some()
        || data.has_native_backing()
        // A role composed onto the node is a type a candidate may name.
        || data.composition.is_composed()
    {
        return None;
    }
    match kind {
        crate::value::ArrayKind::List => Some(1),
        // An itemized Array has the nominal type of the Array.
        crate::value::ArrayKind::Array | crate::value::ArrayKind::ItemArray => {
            Some(PLAIN_ARRAY_GATE_BIT)
        }
        crate::value::ArrayKind::ItemList => Some(4),
        _ => None,
    }
}

/// The interned `postcircumfix:<[ ]>`.
// Cost: O(1).
fn positional_subscript_sym() -> Symbol {
    static OP_SYM: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
    *OP_SYM
        .get_or_init(|| Symbol::intern(crate::lexical_builtin_op::postcircumfix_of_subscript(true)))
}
