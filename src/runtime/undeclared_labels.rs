//! The compile-time refusal of a `next B` where no label `B` is in sight
//! (#24575). A label is a term of the scope its statement stands in, from
//! there on, so rakudo reads any other `B` as a call of a routine that is not
//! declared.

use super::*;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};

struct Labels {
    /// The labels of the scopes the walk is in, innermost last.
    scopes: Vec<Vec<String>>,
    line: i64,
    /// The next label is that of a `next`, `last` or `redo`.
    jumps: bool,
    /// The labels used out of sight, with their lines.
    unknown: Vec<(String, i64)>,
    /// What else the unit declares, by name.
    declared: HashSet<String>,
}

impl Labels {
    // Cost: O(l), l = labels in sight.
    fn check(&mut self, label: &str) {
        let seen = self.scopes.iter().flatten().any(|known| known == label);
        // A label the parser made is not spelled in the source.
        if !seen && !label.starts_with("__") {
            self.unknown.push((label.to_string(), self.line));
        }
    }
}

impl<'ast> Visit<'ast> for Labels {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        self.scopes.push(Vec::new());
        walk_stmts(self, body);
        self.scopes.pop();
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SetLine(line, _) => self.line = *line,
            Stmt::Last(Some(_)) | Stmt::Next(Some(_)) | Stmt::Redo(Some(_)) => self.jumps = true,
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.jumps = matches!(expr, Expr::ControlFlow { label: Some(_), .. });
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::Label if std::mem::take(&mut self.jumps) => self.check(name),
            NameKind::Label => {
                if let Some(scope) = self.scopes.last_mut() {
                    scope.push(name.to_string());
                }
            }
            NameKind::VarDecl
            | NameKind::SubDecl
            | NameKind::Decl
            | NameKind::Param
            | NameKind::BlockParam => {
                self.declared.insert(name.trim_start_matches('\\').to_string());
            }
            _ => {}
        }
    }
}

/// Refuses a unit whose `next`, `last` or `redo` names a label that is not in
/// sight. A name the unit declares otherwise is left to run time.
// Cost: O(n·l), n = size of the unit's AST, l = labels in sight.
pub(crate) fn check_undeclared_labels(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    let mut labels = Labels {
        scopes: Vec::new(),
        line: 0,
        jumps: false,
        unknown: Vec::new(),
        declared: HashSet::new(),
    };
    labels.visit_stmts(stmts);
    let undeclared: Vec<_> = labels
        .unknown
        .into_iter()
        .filter(|(name, _)| !labels.declared.contains(name))
        .map(|(name, line)| (name, line, Vec::new()))
        .collect();
    if undeclared.is_empty() {
        return Ok(());
    }
    Err(super::undeclared_routines::undeclared_routines_report(undeclared))
}
