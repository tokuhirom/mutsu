//! The per-name gate in front of the name-keyed atomic-variable machinery.
//!
//! Atomic scalars have a legacy lane keyed by the variable's bare NAME
//! (`__mutsu_atomic_name::<name>` in the process-global shared store), and a
//! typed `atomicint` declaration is recorded under the name too
//! (`__mutsu_type::<name>`). Every read and every plain store of a variable has
//! to ask "is this one atomic?", and the answer is only ever "maybe" for a name
//! something registered atomic.
//!
//! The question used to be asked through a process-wide latch
//! (`atomic_var_seen_anywhere`): one `my atomicint $x` anywhere in the program
//! sent EVERY `GetLocal`, every typed declaration and every plain store, of
//! every variable, through the name-keyed cascade: a `format!` of the lane key,
//! an intern of it, two type-constraint probes, a shared-store read. In
//! `roast/S17-lowlevel/cas-int.t` that was most of the ~28k instructions per
//! `cas` loop iteration that a non-atomic loop of the same shape does not pay
//! ([#12120](https://github.com/tokuhirom/mutsu/issues/12120)).
//!
//! The question is asked of THIS name instead, through the set of the names
//! whose reads look past their slot ([`crate::local_read_names`]). That set
//! also holds the bare names of twigil-less attributes, so "maybe" is all it
//! says of an atomic.
//!
//! Soundness is one-directional. A name is marked wherever
//! atomic storage can be registered for it (an `atomicint` constraint, or a
//! lane mapping created by `atomic_value_key_for_name`), and nothing else ever
//! writes either, so a clear bit proves neither exists.

use super::*;

impl Interpreter {
    /// Record that atomic storage may exist under `name`: a typed `atomicint`
    /// declaration, or a legacy-lane mapping. Latches this interpreter's own
    /// flag (the half of the read gates that a thread cloned earlier does not
    /// share), the process-wide "any atomic" flag and the name's bit.
    // Cost: O(m), m = name bytes; O(1) after the first call for a name.
    pub(crate) fn mark_atomic_var_seen(&mut self, name: &str) {
        self.lexicals.atomic_var_seen = true;
        mark_atomic_name_process_wide(name);
    }
}

/// The process-wide half of [`crate::runtime::Interpreter::mark_atomic_var_seen`].
///
/// A name already recorded returns at once: the 4 threads of a `cas` loop
/// all land here per call, and a write to the shared words each time would
/// bounce their cache line for nothing.
// Cost: O(m), m = name bytes; O(1) after the first call for a name.
fn mark_atomic_name_process_wide(name: &str) {
    if atomic_name_possible(name) {
        return;
    }
    crate::runtime::runtime_var_meta::note_atomic_var_seen_anywhere();
    crate::local_read_names::mark(name);
}

/// Whether `name` could be an atomic variable. `false` proves no
/// `atomicint` constraint and no legacy-lane mapping exists under it, so
/// the read and reset paths skip the name-keyed cascade for it; `true`
/// means "maybe", and the caller does what it did before this gate existed.
///
/// A READ gate also asks [`crate::runtime::lexical_state::LexicalState::atomic_var_seen`], which a thread cloned
/// before the atomic was registered does not have; this set is
/// process-wide, and on its own would make that thread read its own
/// same-spelled variable from the atomic's lane.
///
/// The process-wide flag goes first: a program with no atomic at all pays
/// one relaxed load, as it did.
// Cost: O(1) when no atomic exists anywhere; O(m) otherwise, m = name bytes.
#[inline(always)]
pub(crate) fn atomic_name_possible(name: &str) -> bool {
    if !crate::runtime::runtime_var_meta::atomic_var_seen_anywhere() {
        return false;
    }
    crate::local_read_names::possible(name)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A name is possible only after something registered it, spelled with or
    /// without the scalar sigil, and a name that was never registered stays
    /// clear, so an unrelated variable skips the cascade in a program that has
    /// atomics.
    #[test]
    fn a_name_is_possible_only_once_it_is_registered() {
        let mut interp = Interpreter::new();
        interp.mark_atomic_var_seen("atomic-names-test-marked");
        assert!(interp.lexicals.atomic_var_seen());
        assert!(crate::runtime::runtime_var_meta::atomic_var_seen_anywhere());
        assert!(atomic_name_possible(
            "atomic-names-test-marked"
        ));
        assert!(atomic_name_possible(
            "$atomic-names-test-marked"
        ));
        // 1024 bits and a handful of names in this process: pick a spelling
        // whose bit is clear rather than assume the hash never collides.
        let clear = (0..64)
            .map(|n| format!("atomic-names-test-clear-{n}"))
            .find(|name| !atomic_name_possible(name));
        assert!(
            clear.is_some(),
            "some unrelated name must keep its bit clear"
        );
    }
}
