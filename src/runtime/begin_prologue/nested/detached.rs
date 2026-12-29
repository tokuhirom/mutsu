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
        let mut positions = Vec::new();
        self.walk_detached(stmt, &mut positions);
        self.note_role_composition(stmt);
        let end = self.lifted.effects.len();
        let nested = self.lifted.traited_types.len();
        if nested != types {
            // Nested shells have their own indices in the effect sequence.
            positions.clear();
        }
        let mut moved = 0;
        self.declare_with_positions(stmt, |early, effects| {
            interleave(early, effects, first, &positions);
            moved = end - effects.len();
        });
        let end = end - moved;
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

/// Interleave the lifted effects with the body traits in the compile-time
/// copy. The last group can stay after the declaration in the prologue.
// Cost: O(m + e), m = members, e = effects moved.
fn interleave(
    early: &mut Stmt,
    effects: &mut Vec<Stmt>,
    first: usize,
    positions: &[usize],
) {
    let Some(&end) = positions.last() else { return };
    let Stmt::ClassDecl { body, .. } = early else { return };
    if first == end {
        return;
    }
    let mut lifted = effects.drain(first..end);
    let mut marks = positions.iter();
    let mut start = first;
    let mut out = Vec::with_capacity(body.len() + end - first);
    for member in std::mem::take(body) {
        if crate::ast::routine_trait::type_also_at(&member).is_some()
            && let Some(&at) = marks.next()
        {
            out.extend(lifted.by_ref().take(at - start));
            start = at;
        }
        out.push(member);
    }
    *body = out;
}
