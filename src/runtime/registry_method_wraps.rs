//! Method `.wrap` chains (ADR-0019 E10, ADR-21055 M1): a user method
//! candidate's chain lives on its declaration's `RoutineCell`; a multi
//! dispatcher's and a built-in class's method's still live in
//! `Registry::method_wrap_chains`.

use super::registry::{Registry, DISPATCHER_WRAP_IDX};
use crate::value::Value;

impl Registry {
    /// Whether ANY method-candidate wrap chain exists anywhere in the
    /// program — a cheap live short-circuit for the per-candidate scans in
    /// `class_dispatch.rs`/`ctor_phase_plan.rs`/`builtins_dispatch_next.rs`/
    /// `vm_call_method_compiled.rs`'s `check_method_wrap_chain` (ADR-0019
    /// E10). Unlike the deleted `fast_method_cache` gate, these sites guard a
    /// live `find_method_candidate_index` scan rather than a cache, so the
    /// prefilter is still a correct, cheap win and stays.
    pub(crate) fn has_any_method_wrap_chains(&self) -> bool {
        !self.method_wrap_chains.is_empty() || !self.candidate_wrapped_methods.is_empty()
    }

    /// [`Self::method_name_ever_wrapped`] for an interned name, which is
    /// resolved to text only once some method has been wrapped.
    // Cost: O(1) while no method is wrapped; otherwise O(|name|) (a symbol
    // read and two set probes).
    #[inline]
    pub(crate) fn method_sym_ever_wrapped(&self, name: crate::symbol::Symbol) -> bool {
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
                .find_map(|class| self.method_wrap_chain(class, method, 0))
        })
    }

    /// The cell of user candidate `candidate_idx` of `method_name` in the
    /// method table of `class_name` (a class's, else a role's), when it is a
    /// method declaration's cell (ADR-21055 M1). `None` for a multi
    /// dispatcher's slot and for a method with no declaration (a built-in
    /// class's), whose chains still live in [`Self::method_wrap_chains`].
    // Cost: O(1) expected; two hash probes.
    pub(crate) fn method_candidate_cell(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<crate::value::RoutineCell> {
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

    /// The cell a `.wrap`/`.unwrap` of a method object edits: the object's
    /// own cell `own` when it is a method declaration's (a looked-up method,
    /// or its `.clone`), else the declaration's cell found by the object's
    /// `(class, method, candidate)` triple. `None` when the chain lives in
    /// [`Self::method_wrap_chains`] (a multi dispatcher, a built-in method).
    // Cost: O(1) expected.
    pub(crate) fn method_wrap_target(
        &self,
        own: Option<&crate::value::RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<crate::value::RoutineCell> {
        if candidate_idx == DISPATCHER_WRAP_IDX {
            return None;
        }
        match own {
            Some(cell) if cell.method_owner().is_some() => Some(cell.clone()),
            _ => self.method_candidate_cell(class_name, method_name, candidate_idx),
        }
    }

    /// The wrap chain for one method candidate, if non-empty: the one on its
    /// declaration's cell (ADR-21055 M1), or a dispatcher's or built-in
    /// method's in [`Self::method_wrap_chains`].
    // Cost: O(1) while no method of this name is wrapped; otherwise O(c),
    // c = entries of the chain (the copy).
    pub(crate) fn method_wrap_chain(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<Vec<(u64, Value)>> {
        // Keyed by owned strings: skip building a key to miss when no method
        // of this name was ever wrapped (the common case -- this runs on every
        // method call, and a program that wraps one method must not pay for
        // every other name).
        if !self.method_name_ever_wrapped(method_name) {
            return None;
        }
        if let Some(cell) = self.method_candidate_cell(class_name, method_name, candidate_idx) {
            return cell.wrappers();
        }
        self.method_object_table_chain(class_name, method_name, candidate_idx)
    }

    /// The chain a method object addresses: its own cell's when it has one
    /// (see [`Self::method_wrap_target`]), else [`Self::method_wrap_chain`].
    // Cost: as [`Self::method_wrap_chain`].
    pub(crate) fn method_object_wrap_chain(
        &self,
        own: Option<&crate::value::RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<Vec<(u64, Value)>> {
        match self.method_wrap_target(own, class_name, method_name, candidate_idx) {
            Some(cell) => cell.wrappers(),
            None => self.method_object_table_chain(class_name, method_name, candidate_idx),
        }
    }

    // Cost: O(1) expected plus the key's string clones and the chain copy.
    fn method_object_table_chain(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<Vec<(u64, Value)>> {
        if !self.method_wrap_owners.contains(class_name) {
            return None;
        }
        self.method_wrap_chains
            .get(&(
                class_name.to_string(),
                method_name.to_string(),
                candidate_idx,
            ))
            .filter(|c| !c.is_empty())
            .cloned()
    }

    /// Record that `method_name` has a candidate or dispatcher chain, for the
    /// fast-path guards ([`Self::method_name_ever_wrapped`]).
    // Cost: O(|method_name|) expected.
    fn note_method_name_wrapped(&mut self, method_name: &str, candidate_idx: usize) {
        if candidate_idx == DISPATCHER_WRAP_IDX {
            if !self.dispatcher_wrapped_methods.contains(method_name) {
                self.dispatcher_wrapped_methods.insert(method_name.to_string());
            }
        } else if !self.candidate_wrapped_methods.contains(method_name) {
            self.candidate_wrapped_methods.insert(method_name.to_string());
        }
    }

    /// Record `class_name` in [`Self::method_wrap_owners`] before a chain
    /// entry of it is created.
    // Cost: O(|class_name|) expected; one allocation the first time.
    fn note_method_wrap_owner(&mut self, class_name: &str) {
        if !self.method_wrap_owners.contains(class_name) {
            self.method_wrap_owners.insert(class_name.to_string());
        }
    }

    /// Push a new wrapper onto a method candidate's chain (ADR-0019 E10):
    /// onto the cell [`Self::method_wrap_target`] names, else into
    /// [`Self::method_wrap_chains`].
    // Cost: O(1) amortized plus the key's string clones.
    pub(crate) fn push_method_wrap(
        &mut self,
        own: Option<&crate::value::RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        handle_id: u64,
        wrapper: Value,
    ) {
        self.note_method_name_wrapped(method_name, candidate_idx);
        if let Some(cell) = self.method_wrap_target(own, class_name, method_name, candidate_idx) {
            cell.edit_wrappers(|chain| chain.push((handle_id, wrapper)));
            self.bump_method_generation();
            return;
        }
        self.note_method_wrap_owner(class_name);
        self.method_wrap_chains
            .entry((
                class_name.to_string(),
                method_name.to_string(),
                candidate_idx,
            ))
            .or_default()
            .push((handle_id, wrapper));
        self.bump_method_generation();
    }

    /// Make `body` the innermost entry of a method candidate's chain, under
    /// the reserved `$!do` handle, replacing a body bound earlier
    /// (`crate::runtime::code_do_attr`).
    // Cost: O(c), c = wrappers on the candidate.
    pub(crate) fn bind_method_do_body(
        &mut self,
        own: Option<&crate::value::RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        body: Value,
    ) {
        let handle = crate::runtime::code_do_attr::DO_BODY_HANDLE;
        if candidate_idx != DISPATCHER_WRAP_IDX {
            self.note_method_name_wrapped(method_name, candidate_idx);
        }
        if let Some(cell) = self.method_wrap_target(own, class_name, method_name, candidate_idx) {
            cell.edit_wrappers(|chain| {
                chain.retain(|(h, _)| *h != handle);
                chain.insert(0, (handle, body));
            });
            self.bump_method_generation();
            return;
        }
        self.note_method_wrap_owner(class_name);
        let chain = self
            .method_wrap_chains
            .entry((
                class_name.to_string(),
                method_name.to_string(),
                candidate_idx,
            ))
            .or_default();
        chain.retain(|(h, _)| *h != handle);
        chain.insert(0, (handle, body));
        self.bump_method_generation();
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

    /// Pop the outermost wrapper off a method candidate's chain, returning it
    /// if the chain was non-empty (ADR-0019 E10's `.unwrap()`-with-no-args
    /// leg).
    pub(crate) fn pop_method_wrap(
        &mut self,
        own: Option<&crate::value::RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<(u64, Value)> {
        if let Some(cell) = self.method_wrap_target(own, class_name, method_name, candidate_idx) {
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
            return popped;
        }
        let key = (
            class_name.to_string(),
            method_name.to_string(),
            candidate_idx,
        );
        // A bound `$!do` body is the method's body, not a wrapper.
        let popped = self
            .method_wrap_chains
            .get_mut(&key)
            .filter(|chain| {
                chain
                    .last()
                    .is_some_and(|(h, _)| *h != crate::runtime::code_do_attr::DO_BODY_HANDLE)
            })
            .and_then(Vec::pop);
        if popped.is_some() {
            self.bump_method_generation();
        }
        popped
    }

    /// Remove one wrapper by handle id from a method candidate's chain
    /// (ADR-0019 E10's `.unwrap(handle)`/`.restore()` leg — fixes the
    /// "unwrap method-wrap leak": previously nothing ever removed a
    /// `method_wrap_chains` entry at all, so a restored/unwrapped
    /// method-candidate handle silently kept the wrapper active forever).
    /// Returns whether an entry was actually removed.
    pub(crate) fn remove_method_wrap(
        &mut self,
        own: Option<&crate::value::RoutineCell>,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        handle_id: u64,
    ) -> bool {
        if let Some(cell) = self.method_wrap_target(own, class_name, method_name, candidate_idx) {
            let removed = cell.edit_wrappers(|chain| {
                let before = chain.len();
                chain.retain(|(hid, _)| *hid != handle_id);
                chain.len() != before
            });
            if removed {
                self.bump_method_generation();
            }
            return removed;
        }
        let key = (
            class_name.to_string(),
            method_name.to_string(),
            candidate_idx,
        );
        let Some(chain) = self.method_wrap_chains.get_mut(&key) else {
            return false;
        };
        let before = chain.len();
        chain.retain(|(hid, _)| *hid != handle_id);
        let removed = chain.len() != before;
        if removed {
            self.bump_method_generation();
        }
        removed
    }

    /// Drop every wrap chain owned by a class being redeclared (mirrors
    /// `sync_user_method_entries`'s per-class reset). Bumps the generation
    /// only when something was actually removed.
    pub(crate) fn clear_method_wrap_chains_for_class(&mut self, class_name: &str) {
        let before = self.method_wrap_chains.len();
        self.method_wrap_chains
            .retain(|(cls, _, _), _| cls != class_name);
        if self.method_wrap_chains.len() != before {
            self.bump_method_generation();
        }
    }
}
