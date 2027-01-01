//! What the scopes around a routine say of the value a call of a sub answers:
//! a value, or possibly a container the sub was handed.
//!
//! A TRIR body that binds such an answer (`my $x := f($s)`) holds a copy of
//! `$s`, so it declines when `f` may answer `$s` itself. A sub that is neither
//! `is rw` nor `is raw` and holds no `return-rw` answers a value.

use std::collections::HashMap;
use std::rc::Rc;

use super::Compiler;
use crate::ast::Stmt;
use crate::symbol::Symbol;

/// The routines declared in the scopes seen so far, by name: whether every
/// declaration of the name is a plain sub that answers a value.
///
/// A scope's declarations are noted at its entry, so a sub declared further
/// down is known too. A name stays noted once its scope ends, and two
/// declarations of one name merge: both only ever decline more routines.
#[derive(Debug, Default, Clone)]
pub struct RoutineAnswers(Rc<HashMap<Symbol, bool>>);

impl RoutineAnswers {
    /// Whether a call of `name` is known to answer a value.
    // Cost: O(1).
    pub fn answers_value(&self, name: Symbol) -> bool {
        self.0.get(&name).is_some_and(|value| *value)
    }

    // Cost: O(1), plus one copy of the table when a nested compiler shares it.
    fn note(&mut self, name: Symbol, value: bool) {
        if self.0.get(&name).is_some_and(|known| !*known || value) {
            return;
        }
        Rc::make_mut(&mut self.0).insert(name, value);
    }
}

impl Compiler {
    /// Note the routines `stmts` declares, at the entry of their scope.
    // Cost: O(n), n = size of the declared routines' bodies.
    pub(super) fn note_routine_answers(&mut self, stmts: &[Stmt]) {
        for stmt in stmts {
            match stmt {
                Stmt::SubDecl {
                    name,
                    name_expr: None,
                    body,
                    multi,
                    is_rw,
                    is_raw,
                    ..
                } => {
                    // A `multi` may have candidates no scope here declares.
                    let value =
                        !(*multi || *is_rw || *is_raw || crate::opcode::body_uses_return_rw(body));
                    self.routine_answers.note(*name, value);
                }
                Stmt::ProtoDecl { name, .. } => self.routine_answers.note(*name, false),
                _ => {}
            }
        }
    }
}
