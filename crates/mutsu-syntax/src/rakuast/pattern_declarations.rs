//! The variables a regex declares belong to the block around it.
//!
//! ```raku
//! sub f { "ab" ~~ / a :my $x = 1; b /; $x }
//! # becomes
//! sub f { my $x; "ab" ~~ / a :my $x = 1; b /; $x }
//! ```
//!
//! The clause is part of the pattern, where the compiler sees no declaration:
//! `$x` was a free name, which any scope around the block could answer. The
//! match stores the value (`Interpreter::persist_embedded_my_decls`).
//!
//! The regex of a `token`, `rule` or `regex` declares in a scope of its own.

use crate::ast::{Expr, ParamDef, Stmt};
use crate::ast_visit::{
    NameKind, Visit, VisitMut, walk_expr, walk_regex_node, walk_stmt, walk_stmts_mut,
};
use crate::regex_tree::{RegexExtension, RegexNode, RegexTree};
use std::cell::Cell;

thread_local! {
    /// Whether a tree made on this thread has a regex with a `:my` clause.
    static MENTIONED: Cell<bool> = const { Cell::new(false) };
}

/// Note that the tree being built has a regex with a declaration.
// Cost: O(1).
pub(crate) fn note_clause() {
    MENTIONED.with(|m| m.set(true));
}

/// Declare the variables of the regexes in `stmts` in the blocks they are
/// written in.
// Cost: O(1) while no regex of this thread declared a variable, else
// O(n * d), n = AST nodes, d = depth of the nested blocks.
pub(crate) fn lower_program(stmts: &mut Vec<Stmt>) {
    if MENTIONED.with(Cell::get) {
        Lower.visit_stmts_mut(stmts);
    }
}

struct Lower;

impl VisitMut for Lower {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let mut found = Declared::default();
        let mut at = 0;
        while let Some(stmt) = body.get(at) {
            found.visit_stmt(stmt);
            let ahead = std::mem::take(&mut found.ahead);
            at += ahead.len() + 1;
            let place = at - ahead.len() - 1;
            body.splice(place..place, ahead);
        }
        walk_stmts_mut(self, body);
    }
}

/// What the statements of one block declare.
#[derive(Default)]
struct Declared {
    /// The names, each under the key it is stored by.
    names: Vec<String>,
    /// The declarations to put ahead of the statement being visited.
    ahead: Vec<Stmt>,
}

impl Declared {
    /// The variables of one `:my` clause.
    // Cost: O(d), d = declarations of the clause.
    // ast-walkers: allow -- descends into the parts of one declaration only
    fn clause(&mut self, stmt: &Stmt) {
        if let crate::ast::sequence!(parts) = stmt {
            parts.iter().for_each(|part| self.clause(part));
            return;
        }
        let Stmt::VarDecl {
            name,
            type_constraint,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            constant: None,
            bind: None,
            marks,
            ..
        } = stmt
        else {
            return;
        };
        let key = crate::term_names::stmt_decl_storage_name(stmt).unwrap_or_default();
        if name.starts_with('&') || self.names.contains(&key) {
            return;
        }
        self.names.push(key);
        // A term has no container for the type: the match checks its value.
        let own_type = (!marks.sigilless_decl)
            .then(|| type_constraint.clone())
            .flatten();
        let mut ahead = declaration(name.clone(), own_type);
        if marks.sigilless_decl
            && let Stmt::VarDecl { marks: own, .. } = &mut ahead
        {
            own.sigilless_decl = true;
            // The match stores the value.
            own.term = crate::ast::var_marks::TermMark::Slot;
        }
        self.ahead.push(ahead);
    }
}

/// The statement that a modifier stands after.
// Cost: O(1).
fn modifier_body(stmt: &Stmt) -> Option<&[Stmt]> {
    match stmt {
        Stmt::If {
            then_branch: body,
            is_statement_modifier: true,
            ..
        }
        | Stmt::For {
            body,
            is_statement_modifier: true,
            ..
        }
        | Stmt::While {
            body,
            is_statement_modifier: true,
            ..
        }
        | Stmt::Given {
            body,
            is_statement_modifier: true,
            ..
        }
        | Stmt::When {
            body,
            is_statement_modifier: true,
            ..
        } => Some(body),
        _ => None,
    }
}

/// The variables a piece of code names, spelled as a declaration keeps them.
#[derive(Default)]
struct Names(std::collections::HashSet<String>);

impl<'ast> Visit<'ast> for Names {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        let sigil = match kind {
            NameKind::Var | NameKind::AssignTarget => "",
            NameKind::ArrayVar => "@",
            NameKind::HashVar => "%",
            _ => return,
        };
        self.0.insert(format!("{sigil}{name}"));
    }
}

/// `my NAME`, which the program did not write.
fn declaration(name: String, type_constraint: Option<String>) -> Stmt {
    let empty = Expr::uninitialized(&name);
    Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name,
        expr: empty,
        type_constraint,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    }
}

impl<'ast> Visit<'ast> for Declared {
    // ast-walkers: allow -- a `Visit` method: the parts of a desugared statement, else `walk_stmt`
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            // Desugared statements are no block.
            crate::ast::sequence!(parts) => parts.iter().for_each(|part| self.visit_stmt(part)),
            Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } | Stmt::HasDecl { .. } => {}
            Stmt::VarDecl { .. } => {
                walk_stmt(self, stmt);
                self.names
                    .extend(crate::term_names::stmt_decl_storage_name(stmt));
            }
            _ => {
                let before = self.ahead.len();
                walk_stmt(self, stmt);
                // `say $x if / :my $x = 1; a /`: the body stands before the
                // declaration and reads another `$x`, or none.
                if let Some(body) = modifier_body(stmt)
                    && self.ahead.len() > before
                {
                    let mut read = Names::default();
                    read.visit_stmts(body);
                    let own = self.ahead.split_off(before);
                    self.ahead.extend(own.into_iter().filter(
                        |stmt| !matches!(stmt, Stmt::VarDecl { name, .. } if read.0.contains(name)),
                    ));
                }
            }
        }
    }

    /// A block has a scope of its own.
    fn visit_stmts(&mut self, _body: &'ast [Stmt]) {}

    fn visit_param(&mut self, _param: &'ast ParamDef) {}

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let anonymous_routine = matches!(
            expr,
            Expr::RegexLiteral {
                tree: RegexTree {
                    declaration_kind: Some(_),
                    ..
                },
                ..
            }
        );
        // The trees `walk_expr` passes over.
        let tree = match expr {
            Expr::MatchRegexDynamicAdverbs { value, .. } => value.source_tree(),
            Expr::Subst { tree, .. } | Expr::NonDestructiveSubst { tree, .. } => tree.as_deref(),
            _ => None,
        };
        if let Some(tree) = tree {
            self.visit_regex_node(&tree.body);
        }
        if !anonymous_routine {
            walk_expr(self, expr);
        }
    }

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        if let RegexNode::Extension(RegexExtension::Statement(code)) = node {
            code.body.iter().for_each(|stmt| self.clause(stmt));
            return;
        }
        walk_regex_node(self, node);
    }
}
