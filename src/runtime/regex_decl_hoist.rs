//! `say &foo; my regex foo { b }`: a named regex is declared where its scope
//! begins, as a routine is, so `&foo` answers it ahead of its declaration
//! (#24290). `<foo>` needs none of this: a call looks its rule up by name.

use std::collections::HashMap;

use crate::ast::Stmt;
use crate::ast_visit::{NameKind, Visit, walk_stmt};

/// The code variables (`&foo`) read so far, each with the first statement that
/// reads it.
#[derive(Default)]
struct CodeReads {
    first: HashMap<String, usize>,
    at: usize,
}

impl Visit<'_> for CodeReads {
    // Cost: O(n), n = length of the name.
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::CodeVar) && !self.first.contains_key(name) {
            self.first.insert(name.to_string(), self.at);
        }
    }
}

/// Declare each named regex of the scope `stmts` once more ahead of the first
/// statement above it that reads it as `&name`. The declaration stays where it
/// is: from there on the regex closes over the variables declared above it.
// Cost: O(1) per statement for a scope with no regex; else O(n), n = the size
// of the statements above its last regex and of the copied declarations.
pub(super) fn hoist_read_regexes(stmts: &mut Vec<Stmt>) {
    let is_regex = |stmt: &Stmt| matches!(stmt, Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. });
    let Some(last) = stmts.iter().rposition(is_regex) else {
        return;
    };
    let mut reads = CodeReads::default();
    let mut early: Vec<(usize, Stmt)> = Vec::new();
    for (at, stmt) in stmts[..=last].iter().enumerate() {
        match stmt {
            Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } => {
                if let Some(&place) = reads.first.get(name.as_str()) {
                    early.push((place, stmt.clone()));
                }
            }
            Stmt::SetLine(..) => {}
            _ => {
                reads.at = at;
                walk_stmt(&mut reads, stmt);
            }
        }
    }
    early.sort_by_key(|&(place, _)| place);
    for (place, decl) in early.into_iter().rev() {
        stmts.insert(place, decl);
    }
}
