//! `$*t = 5; my $*t = 7`: a dynamic variable declared in a scope that already
//! used the name (#23397).
//!
//! The earlier use can only be a lookup through the callers, and the later
//! declaration would make the same spelling mean something else, so rakudo
//! refuses the pair while it compiles the declaration. The rule is about one
//! lexical scope: a use inside a nested block or routine, or a declaration
//! inside one, is no conflict. A statement modifier and its statement are part
//! of the scope they are written in.

use super::*;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};

/// The dynamic names of one lexical scope, spelled with their sigil.
#[derive(Default)]
struct Scope {
    used: HashSet<String>,
    declared: HashSet<String>,
}

struct Postdeclarations {
    scopes: Vec<Scope>,
    line: i64,
    found: Option<(String, i64)>,
}

impl Postdeclarations {
    /// Walk statements that belong to the current scope.
    // Cost: O(n), n = size of the statements.
    fn walk_in_scope(&mut self, body: &[Stmt]) {
        for stmt in body {
            self.visit_stmt(stmt);
        }
    }

    // Cost: O(1).
    fn note_use(&mut self, sigil: &str, name: &str) {
        if !name.trim_start_matches(['@', '%', '&']).starts_with('*') {
            return;
        }
        let Some(scope) = self.scopes.last_mut() else {
            return;
        };
        let symbol = spelled(sigil, name);
        if !scope.declared.contains(&symbol) {
            scope.used.insert(symbol);
        }
    }

    // Cost: O(1).
    fn note_declaration(&mut self, name: &str) {
        if !name.trim_start_matches(['@', '%', '&']).starts_with('*') {
            return;
        }
        let Some(scope) = self.scopes.last_mut() else {
            return;
        };
        let symbol = spelled("$", name);
        if scope.used.contains(&symbol) && self.found.is_none() {
            self.found = Some((symbol.clone(), self.line));
        }
        scope.declared.insert(symbol);
    }
}

/// `name` with its sigil: a compiled name keeps `@`, `%` and `&` but not `$`.
// Cost: O(l), l = the length of the name.
fn spelled(sigil: &str, name: &str) -> String {
    if name.starts_with(['@', '%', '&']) {
        name.to_string()
    } else {
        format!("{sigil}{name}")
    }
}

impl<'ast> Visit<'ast> for Postdeclarations {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        self.scopes.push(Scope::default());
        walk_stmts(self, body);
        self.scopes.pop();
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SetLine(line, ..) => self.line = *line,
            crate::ast::sequence!(body) => self.walk_in_scope(body),
            Stmt::If {
                cond,
                then_branch,
                is_statement_modifier: true,
                ..
            } => {
                self.visit_expr(cond);
                self.walk_in_scope(then_branch);
            }
            Stmt::While {
                cond,
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::For {
                iterable: cond,
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::Given {
                topic: cond,
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::When {
                cond,
                body,
                is_statement_modifier: true,
            } => {
                self.visit_expr(cond);
                self.walk_in_scope(body);
            }
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_none() {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::Var | NameKind::AssignTarget | NameKind::TempTarget => {
                self.note_use("$", name)
            }
            NameKind::ArrayVar => self.note_use("@", name),
            NameKind::HashVar => self.note_use("%", name),
            NameKind::CodeVar => self.note_use("&", name),
            NameKind::VarDecl => self.note_declaration(name),
            _ => {}
        }
    }
}

/// Refuse the first dynamic variable the unit declares in a scope that used it
/// before (`X::Dynamic::Postdeclaration`).
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn check_dynamic_postdeclaration(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    let mut scan = Postdeclarations {
        scopes: Vec::new(),
        line: 1,
        found: None,
    };
    scan.visit_stmts(stmts);
    let Some((symbol, line)) = scan.found else {
        return Ok(());
    };
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "Illegal post-declaration of dynamic variable '{symbol}'. Earlier access must be written as 'CALLERS::<{symbol}>' if that's what you meant."
        )),
    );
    attrs.insert("symbol".to_string(), Value::str(symbol));
    attrs.insert("line".to_string(), Value::int(line));
    Err(RuntimeError::typed("X::Dynamic::Postdeclaration", attrs))
}
