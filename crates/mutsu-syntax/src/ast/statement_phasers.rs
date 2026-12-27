//! What a phaser written as a statement declares (`POST my $a = 5`, #24959).
//!
//! Without a block of its own such a phaser declares in the block around it:
//! the variable exists, unset, from the start of that block, and the phaser
//! assigns it when it runs.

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
            } if name.starts_with("@__") || marks.bound || marks.sigilless_decl => Some(stmt),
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
            Stmt::DestructureGroup(group) | Stmt::SyntheticBlock(group) => {
                Some(Stmt::SyntheticBlock(self.statements(group, false)))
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
                    | Stmt::DestructureGroup(_)
                    | Stmt::SyntheticBlock(_)
                    | Stmt::Phaser { kind: PhaserKind::First, bare: true, .. }
            )
        ))
    };
    if !block.iter().any(is_candidate) {
        return;
    }
    let mut stmts = std::mem::take(block);
    let own = stmts.iter().filter_map(|stmt| match stmt {
        Stmt::VarDecl { name, .. } => Some(name.clone()),
        _ => None,
    });
    let mut lift = Lift {
        own: own.collect(),
        declarations: Vec::new(),
    };
    for stmt in stmts.iter_mut().filter(|stmt| is_candidate(stmt)) {
        if let Stmt::Phaser { kind, body, .. } = stmt {
            let valued = *kind == PhaserKind::Post;
            let phased = std::mem::take(body);
            *body = lift.statements(phased, valued);
            if body.is_empty() && valued {
                body.push(Stmt::Expr(Expr::Literal(Literal::TRUE)));
            }
        }
    }
    // What a `BEGIN` left stands ahead of every other statement.
    let head = stmts
        .iter()
        .position(|stmt| matches!(stmt, Stmt::BeginPrologueEnd))
        .map_or(0, |end| end + 1);
    stmts.splice(head..head, lift.declarations);
    *block = stmts;
}
