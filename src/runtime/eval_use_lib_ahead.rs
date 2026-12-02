//! A top-level `use lib` of an `EVAL`'d unit whose argument is not a literal
//! (`use lib $dir`, `use lib $?FILE.IO.parent.add('lib')`), #13441.
//!
//! Rakudo evaluates a `use lib` argument at BEGIN time, before the unit's
//! CHECK-time validation, so the modules the `use`s after it load are known
//! to that validation. The EVAL pre-run
//! ([`Interpreter::run_eval_hook_uses`](super::Interpreter)) does the same for
//! an argument that reads nothing the unit itself provides: then the only
//! scope it can read is the one the `EVAL` runs in, which is the scope rakudo
//! evaluates it in too.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr};
use crate::symbol::Symbol;
use std::collections::HashSet;

/// Whether `arg`, the argument of a top-level `use lib`, can be evaluated
/// ahead of the unit: it reads no variable or constant and names no routine that one of
/// `before` (the unit's statements ahead of the `use lib`) declares. A unit
/// variable holds no value at BEGIN time on rakudo, and a unit routine is not
/// callable then; either way, evaluating the argument in the `EVAL`'s calling
/// scope would read a different binding of that name, so such a `use lib`
/// keeps its position.
// Cost: O(b + a), b = `before`, a = size of `arg`.
pub(super) fn evaluates_ahead(arg: &Expr, before: &[Stmt]) -> bool {
    let mut unit = UnitNames::default();
    for stmt in before {
        match stmt {
            Stmt::VarDecl { name, .. } => {
                unit.vars.insert(name.as_str());
            }
            Stmt::SubDecl { name, .. } => {
                unit.routines.insert(*name);
            }
            _ => {}
        }
    }
    let mut reads = Reads {
        unit: &unit,
        found: false,
    };
    reads.visit_expr(arg);
    !reads.found
}

#[derive(Default)]
struct UnitNames<'a> {
    /// Declared variable names as `VarDecl` spells them: `d` for `$d`,
    /// `@e` and `%h` with their sigil.
    vars: HashSet<&'a str>,
    routines: HashSet<Symbol>,
}

struct Reads<'u, 'a> {
    unit: &'u UnitNames<'a>,
    found: bool,
}

impl<'ast> Visit<'ast> for Reads<'_, '_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        let var = |sigil: &str, name: &str| {
            if sigil.is_empty() {
                self.unit.vars.contains(name)
            } else {
                self.unit
                    .vars
                    .iter()
                    .any(|var| var.strip_prefix(sigil) == Some(name))
            }
        };
        self.found = match expr {
            Expr::Var(name) => var("", name),
            Expr::ArrayVar(name) => var("@", name),
            Expr::HashVar(name) => var("%", name),
            Expr::CodeVar(name) => self.unit.routines.contains(&Symbol::intern(name)),
            // A sigilless name: a routine, or a `constant` / `\x` the unit
            // declares (`constant DIR = ...; use lib DIR`).
            Expr::BareWord(name) => {
                self.unit.vars.contains(name.as_str())
                    || self.unit.routines.contains(&Symbol::intern(name))
            }
            Expr::Call { name, .. } | Expr::UserRoutineCall { name, .. } => {
                self.unit.routines.contains(name)
            }
            _ => false,
        };
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn unit(src: &str) -> Vec<Stmt> {
        crate::parser::parse_program(src).expect("parses").0
    }

    fn use_lib_arg(stmts: &[Stmt]) -> (usize, Expr) {
        stmts
            .iter()
            .enumerate()
            .find_map(|(idx, stmt)| match stmt {
                Stmt::Use { module, arg: Some(arg), .. } if module == "lib" => {
                    Some((idx, arg.clone()))
                }
                _ => None,
            })
            .expect("a use lib")
    }

    fn ahead(src: &str) -> bool {
        let stmts = unit(src);
        let (idx, arg) = use_lib_arg(&stmts);
        evaluates_ahead(&arg, &stmts[..idx])
    }

    #[test]
    fn an_outer_variable_is_evaluated_ahead() {
        assert!(ahead("use lib $dir; use M;"));
        assert!(ahead("use lib $?FILE.IO.parent.add('lib');"));
        assert!(ahead("my $later; use lib @dirs;"));
    }

    #[test]
    fn a_unit_variable_or_routine_keeps_its_position() {
        assert!(!ahead("my $dir = 'x'; use lib $dir;"));
        assert!(!ahead("my @dirs; use lib @dirs;"));
        assert!(!ahead("sub d { 'x' }; use lib d();"));
        assert!(!ahead("constant DIR = 'x'; use lib DIR;"));
    }
}
