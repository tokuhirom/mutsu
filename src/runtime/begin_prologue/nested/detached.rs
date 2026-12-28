//! Preserve the source position of a type header while lifting its body.

use super::Walker;
use crate::ast::Stmt;

impl Walker<'_> {
    /// We need the rewritten body to decide whether the declaration can
    /// run early. Its header still precedes every effect lifted from it,
    /// including another type's header at the same statement position.
    // Cost: O(b + t) over the walk, b = body effects, t = nested traited types.
    pub(super) fn walk_type_in_code(&mut self, stmt: &mut Stmt) {
        let first = self.lifted.effects.len();
        let types = self.lifted.traited_types.len();
        self.walk_detached(stmt);
        let end = self.lifted.effects.len();
        let nested = self.lifted.traited_types.len();
        self.declare_type_or_import(stmt);
        let lifted = &mut self.lifted;
        let header = lifted.effects.len() - end;
        if header != 0 {
            lifted.effects[first..].rotate_right(header);
            for inner in &mut lifted.traited_types[types..nested] {
                inner.effects_ahead += header;
            }
        }
        if let Some(outer) = lifted.traited_types.get_mut(nested) {
            outer.effects_ahead = first;
            lifted.traited_types[types..].rotate_right(1);
        }
    }
}
