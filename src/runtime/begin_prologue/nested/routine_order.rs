//! A routine applies its body traits while compiling the body, then its
//! header traits. Its registration runs the handlers on one routine object.

use crate::ast::routine_trait::{BEGIN_EFFECT, ParentKind, RoutineTrait, also_at};
use crate::ast::{DoBlockOrigin, Expr, Stmt};
use crate::runtime::unknown_traits::is_user_routine_trait;

#[derive(Default)]
pub(super) struct RoutineOrder {
    body: Vec<(String, usize)>,
}

impl RoutineOrder {
    // Cost: O(t), t = traits in this statement.
    pub(super) fn note(&mut self, stmt: &Stmt, at: usize) {
        if let Some(traits) = also_at(stmt) {
            for item in traits {
                if let RoutineTrait::Is { name, .. }
                | RoutineTrait::Parent {
                    kind: ParentKind::Is,
                    name,
                    ..
                } = item
                    && is_user_routine_trait(name)
                {
                    self.body.push((name.clone(), at));
                }
            }
        }
    }

    /// The parser appends body traits to the header. Match them from the
    /// end, retaining each argument even when a name occurs several times.
    /// Leave effects before the first trait in the unit prologue.
    // Cost: O(t + e), t = traits, e = lifted effects after the first trait.
    pub(super) fn apply(self, traits: &mut Vec<(String, Option<Expr>)>, effects: &mut Vec<Stmt>) {
        let Some(&(_, first)) = self.body.first() else {
            return;
        };
        let mut entries = traits
            .iter()
            .enumerate()
            .rev()
            .filter(|(_, (name, _))| is_user_routine_trait(name));
        let mut indices = Vec::with_capacity(self.body.len());
        for (name, at) in self.body.iter().rev() {
            let Some((idx, (recorded, _))) = entries.next() else {
                return;
            };
            if name != recorded {
                return;
            }
            indices.push((idx, *at));
        }
        let end = effects.len();
        let mut pending = effects.drain(first..);
        let mut header = Vec::new();
        let mut ordered = Vec::new();
        for (i, entry) in std::mem::take(traits).into_iter().enumerate() {
            if indices.last().is_none_or(|&(idx, _)| idx != i) {
                header.push(entry);
                continue;
            }
            ordered.push(entry);
            let (_, at) = indices.pop().unwrap();
            let next = indices.last().map_or(end, |&(_, next)| next);
            if next > at {
                let body = pending.by_ref().take(next - at).collect();
                ordered.push((
                    BEGIN_EFFECT.to_string(),
                    Some(Expr::DoBlock {
                        body,
                        label: None,
                        origin: DoBlockOrigin::Desugar,
                    }),
                ));
            }
        }
        ordered.append(&mut header);
        *traits = ordered;
    }
}
