//! A lexical type's identity against a constraint spelled by its short name.
//!
//! A `my class K` is stored under `K\u{0}<decl-id>` (ADR-0047 P1), and a type
//! check that only has the source spelling `K` matches its instance through
//! the demangled name. That bridge must not reach a *different* registered
//! type of the same spelling: a block's `my class K` is not the unit's package
//! `class K` (#21834).

use super::*;

impl Interpreter {
    /// Whether `constraint` (smiley allowed) names a registered type other
    /// than the lexical type stored as `lexical_key`.
    // Cost: O(1), four registry hash probes.
    pub(super) fn names_other_registered_type(&self, constraint: &str, lexical_key: &str) -> bool {
        let (base, _) = strip_type_smiley(constraint);
        base != lexical_key && lexical_key.contains('\u{0}') && self.has_type_direct(base)
    }
}
