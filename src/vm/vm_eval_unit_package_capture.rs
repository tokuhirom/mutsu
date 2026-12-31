//! The captured file-scope lexicals of a package routine an EVAL unit
//! declared (#17944).
//!
//! An EVAL run inside a package (`module QQ { EVAL q[my $x; our sub f { $x }] }`)
//! or one that opens its own (`EVAL q[unit module QQ; ...]`) gives its routines
//! the unit's capture bucket, as an EVAL at `GLOBAL` does. Such a routine runs
//! in its package, whose own block lexicals live in the package store
//! (`package_scope_lexical`); a same-named `my` of the package must not answer
//! for the unit's, so the bucket is read ahead of that store.

use super::*;

impl Interpreter {
    /// The cell the running package routine captured for `name` from the
    /// EVAL unit or the scope around the class that declared it, or `None` when the running routine is not
    /// such a routine or captured no `name`.
    // Cost: O(1) expected: the `active_unit_lexical_entry` probes plus one
    // bucket lookup, and on a hit O(v), v = the call's cells; a program with no captured unit lexicals pays one
    // `is_empty` test.
    pub(super) fn eval_unit_package_capture(&self, name: &str) -> Option<Value> {
        if self.lexicals.mainline_lexical_subs.is_empty() {
            return None;
        }
        let frame = self.routine_stack().last()?;
        if frame.package == crate::symbol::wk::global_package() {
            return None;
        }
        let (key, cells) = self.active_unit_lexical_entry()?;
        if !crate::runtime::is_package_capture_key(key) {
            return None;
        }
        // A block that ran several times left the variable of its last turn in
        // the bucket; the running call was entered with that of its own.
        cells.get(name).map(|cell| {
            self.lexsub_call_cell(crate::qualified::known_symbol(name))
                .unwrap_or(cell)
                .clone()
        })
    }
}
