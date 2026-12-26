//! Method `.wrap` chains (ADR-0019 E10, ADR-21055 M1). Every chain lives in a
//! `RoutineCell`: a user method candidate's on its declaration's cell, a
//! multi dispatcher's and a declaration-less method's (a built-in class's) on
//! a cell of their `(owner, name)` method entry. The registry keeps only the
//! names ever wrapped, as fast-path guards.

use super::registry::{DISPATCHER_WRAP_IDX, MethodEntryKey, Registry};
use crate::symbol::Symbol;
use crate::value::{RoutineCell, Value};

/// Core types with a `Str` that a wrapper of `Mu.Str` does not reach.
const STR_OF_THEIR_OWN: [&str; 14] = [
    "Int", "Num", "Rat", "FatRat", "Complex", "Str", "Bool", "List", "Array", "Hash", "Map",
    "Pair", "Date", "DateTime",
];

/// Whether the core type `class_name` answers `method` itself where the wrapped
/// method is the one of its ancestor `owner`: in Rakudo each has its own `gist`
/// (many a `Str` too), so a wrapped `Mu.gist` reaches `Any` and the classes of the program only.
// Cost: O(1), one catalog lookup.
pub(crate) fn has_own_gist(class_name: &str, owner: &str, method: &str) -> bool {
    let is_core_type = || crate::builtin_types::catalog::builtin_type_info(class_name).is_some();
    matches!(owner, "Any" | "Mu")
        && !matches!(class_name, "Any" | "Mu")
        && match method {
            "gist" => is_core_type(),
            "Str" => STR_OF_THEIR_OWN.contains(&class_name),
            _ => false,
        }
}

impl Registry {
    /// Whether ANY method wrap chain was ever made in the program — a cheap
    /// short-circuit for the per-candidate scans in
    /// `class_dispatch.rs`/`ctor_phase_plan.rs`/`builtins_dispatch_next.rs`/
    /// `vm_call_method_compiled.rs`'s `check_method_wrap_chain` (ADR-0019
    /// E10). Never cleared, so a stale `true` only costs the general path.
    // Cost: O(1).
    pub(crate) fn has_any_method_wrap_chains(&self) -> bool {
        !self.candidate_wrapped_methods.is_empty() || !self.dispatcher_wrapped_methods.is_empty()
    }

    /// [`Self::method_name_ever_wrapped`] for an interned name, which is
    /// resolved to text only once some method has been wrapped.
    // Cost: O(1) while no method is wrapped; otherwise O(|name|) (a symbol
    // read and two set probes).
    #[inline]
    pub(crate) fn method_sym_ever_wrapped(&self, name: Symbol) -> bool {
        self.has_any_method_wrap_chains() && self.method_name_ever_wrapped(name.as_str())
    }

    /// Whether a method named `name` ever had a chain on any class, on a
    /// candidate slot or its multi dispatcher (`push_method_wrap` and
    /// `bind_method_do_body` record every name). Never cleared, so a stale
    /// `true` only costs the caller its general path.
    // Cost: O(1) while nothing is wrapped; otherwise O(len(name)), two hash
    // probes.
    pub(crate) fn method_name_ever_wrapped(&self, name: &str) -> bool {
        self.has_any_method_wrap_chains()
            && (self.candidate_wrapped_methods.contains(name)
                || self.dispatcher_wrapped_methods.contains(name))
    }

    /// The wrap chain of `method` on the built-in class `class_name` or, when it
    /// has none, on the first class of the catalog MRO that does (`NFD.list` is
    /// wrapped by a `.wrap` of `Uni.list`).
    // Cost: O(1) while no method of this name is wrapped; otherwise O(c + d),
    // c = catalog rows (the MRO scan), d = MRO depth.
    pub(crate) fn builtin_method_wrap_chain_along_mro(
        &self,
        class_name: &str,
        method: &str,
    ) -> Option<Vec<(u64, Value)>> {
        if !self.method_name_ever_wrapped(method) {
            return None;
        }
        self.method_wrap_chain(class_name, method, 0).or_else(|| {
            crate::builtin_types::catalog::builtin_type_mro_strs(class_name)?
                .iter()
                .filter(|class| !has_own_gist(class_name, class, method))
                .find_map(|class| self.method_wrap_chain(class, method, 0))
        })
    }

    /// The cell of user candidate `candidate_idx` of `method_name` in the
    /// method table of `class_name` (a class's, else a role's), when it is a
    /// method declaration's cell (ADR-21055 M1). `None` for a multi
    /// dispatcher's slot and for a method with no declaration (a built-in
    /// class's), whose chains live on their method entry
    /// ([`Self::method_entry_wrap_cell`]).
    // Cost: O(1) expected; two hash probes.
    pub(crate) fn method_candidate_cell(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<RoutineCell> {
        if candidate_idx == DISPATCHER_WRAP_IDX {
            return None;
        }
        let cell = match self.user_method_overloads(class_name, method_name) {
            Some(defs) => defs.get(candidate_idx)?.routine_cell.clone(),
            None => self
                .roles
                .get(class_name)?
                .methods
                .get(method_name)?
                .get(candidate_idx)?
                .routine_cell
                .clone(),
        };
        cell.method_owner().is_some().then_some(cell)
    }

    /// The cell of a chain with no declaration to hold it: the multi
    /// dispatcher's of `(class_name, method_name)` for
    /// [`DISPATCHER_WRAP_IDX`], else its declaration-less method's. `None`
    /// until the first wrap makes it ([`Self::method_entry_wrap_cell_mut`]).
    // Cost: O(1) expected, one hash probe.
    pub(crate) fn method_entry_wrap_cell(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<RoutineCell> {
        let entry = self.method_entries.get(&MethodEntryKey {
            owner: Symbol::intern(class_name),
            name: Symbol::intern(method_name),
        })?;
        if candidate_idx == DISPATCHER_WRAP_IDX {
            entry.dispatcher_wraps.clone()
        } else {
            entry.builtin_wraps.clone()
        }
    }

    /// [`Self::method_entry_wrap_cell`], made if it is not yet.
    // Cost: O(1) expected, one hash probe.
    pub(crate) fn method_entry_wrap_cell_mut(
        &mut self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> RoutineCell {
        let entry = self
            .method_entries
            .entry(MethodEntryKey {
                owner: Symbol::intern(class_name),
                name: Symbol::intern(method_name),
            })
            .or_default();
        let slot = if candidate_idx == DISPATCHER_WRAP_IDX {
            &mut entry.dispatcher_wraps
        } else {
            &mut entry.builtin_wraps
        };
        slot.get_or_insert_with(RoutineCell::default).clone()
    }

    /// The cell a `.wrap`/`.unwrap` of a method object reads: the object's
    /// own cell `own` when it is a method declaration's (a looked-up method,
    /// or its `.clone`), else the declaration's cell found by the object's
    /// `(class, method, candidate)` triple, else the cell its method entry
    /// keeps (a multi dispatcher, a built-in method). `None` when there is
    /// none yet.
    // Cost: O(1) expected.
    fn method_wrap_cell(
        &self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<RoutineCell> {
        if candidate_idx != DISPATCHER_WRAP_IDX
            && let Some(cell) = own.filter(|cell| cell.method_owner().is_some())
        {
            return Some(cell.clone());
        }
        self.method_candidate_cell(class_name, method_name, candidate_idx)
            .or_else(|| self.method_entry_wrap_cell(class_name, method_name, candidate_idx))
    }

    /// [`Self::method_wrap_cell`] for a write: the method entry's cell is
    /// made when the chain has nowhere else to live.
    // Cost: O(1) expected.
    fn method_wrap_cell_mut(
        &mut self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> RoutineCell {
        if candidate_idx != DISPATCHER_WRAP_IDX
            && let Some(cell) = own.filter(|cell| cell.method_owner().is_some())
        {
            return cell.clone();
        }
        match self.method_candidate_cell(class_name, method_name, candidate_idx) {
            Some(cell) => cell,
            None => self.method_entry_wrap_cell_mut(class_name, method_name, candidate_idx),
        }
    }

    /// The wrap chain for one method candidate, if non-empty: the one on its
    /// declaration's cell (ADR-21055 M1), or on its method entry's for a
    /// dispatcher or a built-in method.
    // Cost: O(1) while no method of this name is wrapped; otherwise O(c),
    // c = entries of the chain (the copy).
    pub(crate) fn method_wrap_chain(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<Vec<(u64, Value)>> {
        // Skip the lookups when no method of this name was ever wrapped (the
        // common case -- this runs on every method call, and a program that
        // wraps one method must not pay for every other name).
        if !self.method_name_ever_wrapped(method_name) {
            return None;
        }
        self.method_wrap_cell(None, class_name, method_name, candidate_idx)?
            .wrappers()
    }

    /// The chain a method object addresses: its own cell's when it has one
    /// (see [`Self::method_wrap_cell`]), else [`Self::method_wrap_chain`]'s.
    // Cost: as [`Self::method_wrap_chain`].
    pub(crate) fn method_object_wrap_chain(
        &self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<Vec<(u64, Value)>> {
        self.method_wrap_cell(own, class_name, method_name, candidate_idx)?
            .wrappers()
    }

    /// Record that `method_name` has a candidate or dispatcher chain, for the
    /// fast-path guards ([`Self::method_name_ever_wrapped`]), and that
    /// `class_name` owns one ([`Self::method_wrap_owners`]).
    // Cost: O(|method_name| + |class_name|) expected.
    fn note_method_wrapped(&mut self, class_name: &str, method_name: &str, candidate_idx: usize) {
        if candidate_idx == DISPATCHER_WRAP_IDX {
            crate::runtime::builtin_method_wrap::note_wrapped_method(method_name);
            if !self.dispatcher_wrapped_methods.contains(method_name) {
                self.dispatcher_wrapped_methods.insert(method_name.to_string());
            }
        } else if !self.candidate_wrapped_methods.contains(method_name) {
            crate::runtime::builtin_method_wrap::note_wrapped_method(method_name);
            self.candidate_wrapped_methods.insert(method_name.to_string());
        }
        if !self.method_wrap_owners.contains(class_name) {
            self.method_wrap_owners.insert(class_name.to_string());
        }
    }

    /// Push a new wrapper onto a method candidate's chain (ADR-0019 E10), on
    /// the cell [`Self::method_wrap_cell_mut`] names.
    // Cost: O(1) amortized.
    pub(crate) fn push_method_wrap(
        &mut self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        handle_id: u64,
        wrapper: Value,
    ) {
        self.note_method_wrapped(class_name, method_name, candidate_idx);
        self.method_wrap_cell_mut(own, class_name, method_name, candidate_idx)
            .edit_wrappers(|chain| chain.push((handle_id, wrapper)));
        self.bump_method_generation();
    }

    /// Make `body` the innermost entry of a method candidate's chain, under
    /// the reserved `$!do` handle, replacing a body bound earlier
    /// (`crate::runtime::code_do_attr`).
    // Cost: O(c), c = wrappers on the candidate.
    pub(crate) fn bind_method_do_body(
        &mut self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        body: Value,
    ) {
        let handle = crate::runtime::code_do_attr::DO_BODY_HANDLE;
        self.note_method_wrapped(class_name, method_name, candidate_idx);
        self.method_wrap_cell_mut(own, class_name, method_name, candidate_idx)
            .edit_wrappers(|chain| {
                chain.retain(|(h, _)| *h != handle);
                chain.insert(0, (handle, body));
            });
        self.bump_method_generation();
    }

    /// Empty the chain of the method `name` of `class_name`.
    // Cost: O(c), c = entries of the chain.
    pub(crate) fn take_method_wrappers(&mut self, class_name: &str, name: &str) {
        if let Some(cell) = self.method_wrap_cell(None, class_name, name, 0) {
            cell.edit_wrappers(|chain| chain.clear());
            self.bump_method_generation();
        }
    }

    /// Pop the outermost wrapper off a method candidate's chain, returning it
    /// if the chain was non-empty (ADR-0019 E10's `.unwrap()`-with-no-args
    /// leg).
    // Cost: O(1) expected.
    pub(crate) fn pop_method_wrap(
        &mut self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<(u64, Value)> {
        let cell = self.method_wrap_cell(own, class_name, method_name, candidate_idx)?;
        // A bound `$!do` body is the method's body, not a wrapper.
        let popped = cell.edit_wrappers(|chain| {
            if chain
                .last()
                .is_some_and(|(h, _)| *h != crate::runtime::code_do_attr::DO_BODY_HANDLE)
            {
                chain.pop()
            } else {
                None
            }
        });
        if popped.is_some() {
            self.bump_method_generation();
        }
        popped
    }

    /// Remove one wrapper by handle id from a method candidate's chain
    /// (ADR-0019 E10's `.unwrap(handle)`/`.restore()` leg). Returns whether an
    /// entry was actually removed.
    // Cost: O(c), c = entries of the chain.
    pub(crate) fn remove_method_wrap(
        &mut self,
        own: Option<&RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        handle_id: u64,
    ) -> bool {
        let Some(cell) = self.method_wrap_cell(own, class_name, method_name, candidate_idx) else {
            return false;
        };
        let removed = cell.edit_wrappers(|chain| {
            let before = chain.len();
            chain.retain(|(hid, _)| *hid != handle_id);
            chain.len() != before
        });
        if removed {
            self.bump_method_generation();
        }
        removed
    }

    /// Drop the dispatcher and declaration-less chains of a class being
    /// redeclared (its declarations' cells go with its method table). Bumps
    /// the generation only when something was actually removed.
    // Cost: O(e), e = method entries of the program.
    pub(crate) fn clear_method_wrap_chains_for_class(&mut self, class_name: &str) {
        if !self.method_wrap_owners.contains(class_name) {
            return;
        }
        let owner = Symbol::intern(class_name);
        let mut removed = false;
        self.method_entries.retain(|key, entry| {
            if key.owner == owner && (entry.dispatcher_wraps.is_some() || entry.builtin_wraps.is_some())
            {
                entry.dispatcher_wraps = None;
                entry.builtin_wraps = None;
                removed = true;
                return !entry.user_candidates.is_empty()
                    || entry.accessor.is_some()
                    || entry.proto.is_some();
            }
            true
        });
        if removed {
            self.bump_method_generation();
        }
    }

    /// `Method.set_name`: make candidate `candidate_idx` of `class_name::method_name`
    /// report `new_name` from `.name`, for every later read of the method table.
    // Cost: O(1) expected plus the key's string clones.
    pub(crate) fn rename_method_candidate(
        &mut self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        new_name: &str,
    ) {
        self.method_renames.insert(
            (class_name.to_string(), method_name.to_string(), candidate_idx),
            new_name.to_string(),
        );
        self.bump_method_generation();
    }

    /// The `Method.set_name` rename of a candidate, if any.
    // Cost: O(1) expected plus the key's string clones.
    pub(crate) fn method_candidate_rename(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<String> {
        if self.method_renames.is_empty() {
            return None;
        }
        self.method_renames
            .get(&(
                class_name.to_string(),
                method_name.to_string(),
                candidate_idx,
            ))
            .cloned()
    }
}
