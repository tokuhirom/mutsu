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

    /// Whether the plain type name `base` spells more than one registered
    /// type: a lexical one next to a package one or to another lexical one.
    // Cost: O(1) when no lexical type of the spelling exists; else the
    // registry probes, O(k) in the lexical types of the spelling.
    pub(crate) fn type_spelling_is_ambiguous(&self, base: &str) -> bool {
        crate::symbol::may_have_lexical_storage(crate::qualified::known_symbol(base))
            && self.types.registry().has_lexical_type_key_for(base)
            && (self.has_type_direct(base) || self.types.unique_lexical_type_key(base).is_none())
    }
}
