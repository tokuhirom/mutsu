//! The values of an `enum` declared inside code (#25190).
//!
//! Rakudo computes them once, while it compiles the declaration: `sub f($v) {
//! my enum E (a => $v) }` sees a `$v` that has no value yet. The declaration
//! is lifted like a `BEGIN`, marked as an early one, and leaves its values for
//! the declaration in place, which runs with its scope as before.
//!
//! A nameless enum of the unit's own level is lifted too: it may stand inside
//! an expression (`my $e = enum (@n)`), where the prologue does not place it.

use super::Walker;
use crate::ast::{DECLARED_EARLY_MARKER, Expr, PhaserKind, Stmt};

impl Walker<'_> {
    /// Compute the values of the enum `stmt` in the prologue. `false` when
    /// they are all written out, or when what they read cannot be given to the
    /// prologue: they are then computed in place.
    // Cost: O(n * b), n = size of `stmt`, b = bindings in scope.
    pub(super) fn lift_enum_values(&mut self, stmt: &Stmt) -> bool {
        let Stmt::EnumDecl { name, decl_id, .. } = stmt else {
            return false;
        };
        if *decl_id == 0
            || !super::super::has_computed_values(stmt)
            || self.directly_in_package()
            || (self.frames.is_empty() && !name.as_str().is_empty())
        {
            return false;
        }
        let mut early = stmt.clone();
        if let Stmt::EnumDecl {
            is_my,
            is_export,
            export_tags,
            roles,
            custom_traits,
            complaint,
            ..
        } = &mut early
        {
            *is_my = true;
            *is_export = false;
            export_tags.clear();
            roles.clear();
            *custom_traits = vec![(DECLARED_EARLY_MARKER.to_string(), None)];
            *complaint = None;
        }
        // Like the initializer of a constant, one that stays in place holds
        // back no other effect.
        let halted = self.lifted.halted;
        self.lifting_constant = true;
        self.lifting_declaration = true;
        let lifted = self.lift(&[early], None, &PhaserKind::Begin);
        self.lifting_declaration = false;
        self.lifting_constant = false;
        if !lifted {
            self.lifted.halted = halted;
        }
        lifted
    }
}

/// The enum `decl`, whose values the prologue computed, for a later `BEGIN`
/// that names it: registering it once more takes the known values.
// Cost: O(n), n = size of `decl`.
pub(super) fn without_values(decl: &Stmt) -> Stmt {
    let mut plain = decl.clone();
    if let Stmt::EnumDecl { variants, .. } = &mut plain {
        for (_, value) in variants {
            if value.is_some() {
                *value = Some(Expr::Literal(crate::value::Value::NIL.into()));
            }
        }
    }
    plain
}
