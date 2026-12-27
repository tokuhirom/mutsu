//! The statement labels of a scope as names of the run time (#25161).
//!
//! A label (`L: for ...`) is a lexical of the scope its statement stands in,
//! and its name is a term for its `Label` object. The parser knows every label
//! in sight, so the code of the unit reads the object as a constant. An `EVAL`
//! is a unit of its own and finds the names around it at run time, and so does
//! a symbolic lookup (`::("L")`): for these the scope declares the name.

use super::parsed::ParsedStmt;
use super::routine_trait::RoutineTrait;
use super::var_marks::{TermMark, VarMarks};
use super::{Expr, HostValue, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr};

/// The record of the label `name` that goes ahead of the statements of its
/// scope. No RakuAST node stands for it.
// Cost: O(1).
pub fn record(name: String, label: HostValue) -> Stmt {
    let record = vec![RoutineTrait::Label(name, label)];
    Stmt::Ast(Box::new(ParsedStmt::RoutineTraits(record)))
}

/// The declaration the record `stmt` stands for; `None` for another statement.
// Cost: O(k), k = length of the name.
pub fn declaration(stmt: &Stmt) -> Option<Stmt> {
    let Stmt::Ast(node) = stmt else { return None };
    let ParsedStmt::RoutineTraits(record) = node.as_ref() else {
        return None;
    };
    let [RoutineTrait::Label(name, label)] = record.as_slice() else {
        return None;
    };
    Some(super::sigilless_decl::term_decl_group(Stmt::VarDecl {
        marks: VarMarks {
            sigilless_decl: true,
            term: TermMark::Readonly,
            ..Default::default()
        },
        anonymous: false,
        name: name.clone(),
        expr: Expr::Host(label.clone()),
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: true,
        constant: None,
        bind: None,
        where_constraint: None,
    }))
}

/// Whether code in `stmts` looks up names at run time: it calls `EVAL`, a
/// `Test` routine that evaluates a text in its caller, or reads `::(...)`.
// Cost: O(n), n = size of `stmts`.
pub fn looks_names_up(stmts: &[Stmt]) -> bool {
    let mut lookup = Lookup(false);
    lookup.visit_stmts(stmts);
    lookup.0
}

struct Lookup(bool);

impl<'ast> Visit<'ast> for Lookup {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.0 |= match expr {
            Expr::MethodCall { name, .. } => name.as_str() == "EVAL",
            Expr::IndirectTypeLookup(_) => true,
            _ => false,
        };
        if !self.0 {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.0 |= matches!(kind, NameKind::Call | NameKind::UserRoutineCall)
            && matches!(
                name,
                "EVAL" | "throws-like" | "eval-lives-ok" | "eval-dies-ok"
            );
    }
}
