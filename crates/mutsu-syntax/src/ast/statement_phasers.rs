//! What a phaser written as a statement declares (`POST my $a = 5`, #24959).
//!
//! Without a block of its own such a phaser declares in the block around it:
//! the variable exists, unset, from the start of that block, and the phaser
//! assigns it when it runs.

use super::prefix_phaser_decls::{fresh_name, var_decl};
use super::sigilless_decl::term_decl_group;
use super::var_marks::{TermMark, VarMarks};
use super::{AssignOp, Expr, HashSpelling, Literal, PhaserKind, Stmt};

/// `stmt`, a `my` declaration, without its initializer.
// Cost: O(n), n = size of the declaration.
pub(super) fn uninitialized_decl(stmt: &Stmt) -> Option<Stmt> {
    let mut decl = stmt.clone();
    let Stmt::VarDecl {
        name,
        expr,
        is_state: false,
        is_our: false,
        has_initializer,
        constant: None,
        bind: None,
        where_constraint: None,
        ..
    } = &mut decl
    else {
        return None;
    };
    *has_initializer = false;
    *expr = if name.starts_with('%') {
        Expr::Hash(Vec::new(), HashSpelling::Composer)
    } else if name.starts_with('@') {
        Expr::Literal(Literal::empty_array())
    } else {
        Expr::Literal(Literal::NIL)
    };
    Some(decl)
}

/// Whether a phaser of this kind runs apart from the place it is written at.
// Cost: O(1).
fn runs_elsewhere(kind: &PhaserKind) -> bool {
    matches!(
        kind,
        PhaserKind::First
            | PhaserKind::Next
            | PhaserKind::Last
            | PhaserKind::Leave
            | PhaserKind::Keep
            | PhaserKind::Undo
            | PhaserKind::Post
            | PhaserKind::End
    )
}

/// The declarations taken out of the phasers of one block.
struct Lift {
    /// The variables the block declares itself.
    own: Vec<String>,
    declarations: Vec<Stmt>,
    /// The terms of the phaser at hand, declared behind it.
    terms: Vec<Stmt>,
}

impl Lift {
    /// Whether the block declares `name` itself, or a phaser before this did.
    // Cost: O(n), n = the statements of the block.
    fn has(&self, name: &str) -> bool {
        self.own.iter().any(|own| own == name)
            || self
                .declarations
                .iter()
                .any(|stmt| matches!(stmt, Stmt::VarDecl { name: own, .. } if own == name))
    }

    // Cost: O(n), n = the statements of the block.
    fn add(&mut self, name: &str, declaration: Stmt) {
        if !self.has(name) {
            self.declarations.push(declaration);
        }
    }

    /// The statement `stmt` of a phaser with its declarations taken out, or
    /// `None` when nothing else is left. `valued`: its value is looked at.
    // Cost: O(n * m), n = the statements of the block, m = size of `stmt`.
    fn statement(&mut self, stmt: Stmt, valued: bool) -> Option<Stmt> {
        match stmt {
            Stmt::VarDecl {
                ref name,
                ref marks,
                ..
            } if name.starts_with("@__") || marks.bound => Some(stmt),
            Stmt::TermDeclGroup(mut group) if !valued && group.len() == 1 => {
                self.term(group.remove(0), Some("Mu"))
            }
            Stmt::VarDecl { ref marks, .. } if marks.term == TermMark::Readonly && !valued => {
                self.term(stmt, None)
            }
            Stmt::VarDecl { ref marks, .. } if marks.sigilless_decl => Some(stmt),
            Stmt::VarDecl { .. } => {
                let Some(unset) = uninitialized_decl(&stmt) else {
                    return Some(stmt);
                };
                let Stmt::VarDecl {
                    name,
                    expr,
                    has_initializer,
                    ..
                } = stmt
                else {
                    return None;
                };
                self.add(&name, unset);
                has_initializer.then(|| {
                    if valued {
                        Stmt::Expr(Expr::AssignExpr {
                            name,
                            expr: Box::new(expr),
                            is_bind: false,
                        })
                    } else {
                        Stmt::Assign {
                            name,
                            expr,
                            op: AssignOp::Assign,
                            target_is_sigilless: false,
                        }
                    }
                })
            }
            Stmt::SubDecl { .. } => {
                self.declarations.push(stmt);
                None
            }
            Stmt::DestructureGroup(mut group) | Stmt::SyntheticBlock(mut group) => {
                let terms = self.terms.len();
                let answer = group.pop_if(|last| matches!(last, Stmt::Expr(_)));
                let mut group = self.statements(group, false);
                // The answer of a group names its terms, which are declared
                // behind the phaser.
                group.extend(answer.filter(|_| self.terms.len() == terms));
                Some(Stmt::SyntheticBlock(group))
            }
            Stmt::Phaser {
                kind: PhaserKind::First,
                bare: true,
                body,
                ..
            } => Some(Stmt::SyntheticBlock(self.statements(body, false))),
            other => Some(other),
        }
    }

    /// The declaration `decl` of a term, which cannot be assigned when the
    /// phaser runs: a variable takes the value there, `unset` or `Any` until
    /// then, and the term is declared behind the phaser as what it holds.
    // Cost: O(n), n = size of `decl`.
    fn term(&mut self, mut decl: Stmt, unset: Option<&str>) -> Option<Stmt> {
        // The value a typed term takes is checked where it is declared.
        let Stmt::VarDecl {
            expr,
            type_constraint: None,
            ..
        } = &mut decl
        else {
            return Some(match unset {
                Some(_) => term_decl_group(decl),
                None => decl,
            });
        };
        let holder = fresh_name("term");
        let value = std::mem::replace(expr, Expr::Var(holder.clone()));
        let mut variable = var_decl(
            holder.clone(),
            Expr::Literal(Literal::NIL),
            VarMarks::default(),
            None,
        );
        if let Stmt::VarDecl {
            has_initializer,
            type_constraint,
            ..
        } = &mut variable
        {
            *has_initializer = false;
            *type_constraint = unset.map(str::to_string);
        }
        self.declarations.push(variable);
        self.terms.push(term_decl_group(decl));
        Some(Stmt::Assign {
            name: holder,
            expr: value,
            op: AssignOp::Assign,
            target_is_sigilless: false,
        })
    }

    // Cost: O(n * m), n = the statements of the block, m = size of `stmts`.
    fn statements(&mut self, stmts: Vec<Stmt>, valued: bool) -> Vec<Stmt> {
        let last = stmts.len().saturating_sub(1);
        stmts
            .into_iter()
            .enumerate()
            .filter_map(|(at, stmt)| self.statement(stmt, valued && at == last))
            .collect()
    }
}

/// Put the declarations of the statement phasers of `block` at its head.
// ast-walkers: allow -- rewrites the statement of one phaser through the groups
// a declaration is parsed into, not into nested code
// Cost: O(n), n = the statements of the block; O(n * m) more with such a
// phaser, m = size of the phasers.
pub fn lift(block: &mut Vec<Stmt>) {
    let is_candidate = |stmt: &Stmt| {
        matches!(stmt, Stmt::Phaser { kind, bare: true, body, .. }
        if runs_elsewhere(kind) && matches!(
            body.first(),
            Some(
                Stmt::VarDecl { .. }
                    | Stmt::SubDecl { .. }
                    | Stmt::TermDeclGroup(_)
                    | Stmt::DestructureGroup(_)
                    | Stmt::SyntheticBlock(_)
                    | Stmt::Phaser { kind: PhaserKind::First, bare: true, .. }
            )
        ))
    };
    if !block.iter().any(is_candidate) {
        return;
    }
    let stmts = std::mem::take(block);
    let own = stmts.iter().filter_map(|stmt| match stmt {
        Stmt::VarDecl { name, .. } => Some(name.clone()),
        _ => None,
    });
    let mut lift = Lift {
        own: own.collect(),
        declarations: Vec::new(),
        terms: Vec::new(),
    };
    let mut lifted = Vec::with_capacity(stmts.len());
    for mut stmt in stmts {
        if is_candidate(&stmt)
            && let Stmt::Phaser { kind, body, .. } = &mut stmt
        {
            let valued = *kind == PhaserKind::Post;
            let phased = std::mem::take(body);
            *body = lift.statements(phased, valued);
            if body.is_empty() && valued {
                body.push(Stmt::Expr(Expr::Literal(Literal::TRUE)));
            }
        }
        lifted.push(stmt);
        lifted.append(&mut lift.terms);
    }
    let mut stmts = lifted;
    // What a `BEGIN` left stands ahead of every other statement.
    let head = stmts
        .iter()
        .position(|stmt| matches!(stmt, Stmt::BeginPrologueEnd))
        .map_or(0, |end| end + 1);
    stmts.splice(head..head, lift.declarations);
    *block = stmts;
}
