//! `$OUTER::_` of a block: the topic of the block around it (#23684).
//!
//! Every block has a `$_` of its own, so `$OUTER::_` in the body of a `for`, a
//! `given`, a closure or a routine is the `$_` of the block that body stands
//! in. At run time the topic has one name, which the body's own topic takes
//! over. The rewrite gives the outer block's topic a name of its own at the
//! head of that block, and reads and writes through `OUTER::` use it:
//!
//! ```raku
//! my $topic := $_;
//! for 3 { say $topic }        # for 3 { say $OUTER::_ }
//! ```

use super::bind_decl::{self, BindKind};
use super::prefix_phaser_decls::var_decl;
use super::var_marks::VarMarks;
use super::{AssignOp, Expr, GivenWithKind, Literal, RoutineDeclarator, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};
use crate::token_kind::TokenKind;

/// Name the topics the blocks of a unit's top-level `stmts` reach through
/// `OUTER::`.
// Cost: O(n), n = size of the tree.
pub(super) fn name_topics(stmts: &mut Vec<Stmt>) {
    Topics::default().visit_block(stmts, true);
}

/// One source block around the place being walked.
#[derive(Default)]
struct Scope {
    /// The name its topic got, once something reads the topic by it.
    name: Option<String>,
    /// Whether it has a topic of its own, not that of the block around it.
    own_topic: bool,
    /// Whether nothing can be declared for it (a `*` expression).
    closed: bool,
    /// How many statement modifiers that set its topic the walk is inside.
    retopicalized: usize,
}

#[derive(Default)]
struct Topics {
    scopes: Vec<Scope>,
    /// Whether the next statement list is part of the scope around it.
    no_scope: bool,
    /// Whether the next statement list has a topic of its own.
    own_topic: bool,
}

/// How many blocks out the topic is that the qualified name `name` (without
/// its sigil) reaches: `OUTER::_` is 1. `None` for another variable.
// Cost: O(n), n = length of `name`.
fn blocks_out(name: &str) -> Option<usize> {
    let mut rest = name;
    let mut out = 0;
    let mut settled = false;
    while let Some((scope, inner)) = rest.split_once("::") {
        match scope {
            "OUTER" if !settled => out += 1,
            "OUTERS" if !settled => {
                out += 1;
                settled = true;
            }
            "MY" | "LEXICAL" if out > 0 => settled = true,
            _ => return None,
        }
        rest = inner;
    }
    (rest == "_" && out > 0).then_some(out)
}

/// Whether `name` can be a topic reached through `OUTER::`.
// Cost: O(1).
pub(super) fn is_outer_topic(name: &str) -> bool {
    name.starts_with("OUTER") && blocks_out(name).is_some()
}

/// The text of a string literal, or of literals joined with `~`.
// Cost: O(n), n = length of the text.
fn literal_text(mut expr: &Expr) -> Option<String> {
    // `~` groups to the left: collect the operands from the right.
    let mut parts = Vec::new();
    while let Expr::Binary {
        left,
        op: TokenKind::Tilde,
        right,
        ..
    } = expr
    {
        parts.push(right.as_ref());
        expr = left;
    }
    parts.push(expr);
    let texts = parts.iter().rev().map(|part| match part {
        Expr::Literal(literal) => literal.as_str(),
        _ => None,
    });
    texts.collect()
}

/// The qualified name (without its sigil) of the topic `expr` reads:
/// `$OUTER::_`, `OUTER::<$_>`, `OUTER::('$_')` or `$::('OUTER::_')`.
// Cost: O(n), n = length of the name.
pub(super) fn outer_topic_name(expr: &Expr) -> Option<String> {
    let name = match expr {
        Expr::Var(name) => return is_outer_topic(name).then(|| name.clone()),
        Expr::Index {
            target,
            index,
            is_positional: false,
            ..
        }
        | Expr::IndexAssign {
            target,
            index,
            is_positional: false,
            ..
        } if !matches!(expr, Expr::IndexAssign { value, .. }
            if matches!(value.as_ref(), Expr::IndexBindValue(_))) =>
        {
            let Expr::PseudoStash(stash) = target.as_ref() else {
                return None;
            };
            if literal_text(index)? != "$_" {
                return None;
            }
            format!("{stash}_")
        }
        Expr::SymbolicDeref { sigil, expr } | Expr::SymbolicDerefAssign { sigil, expr, .. } => {
            let text = literal_text(expr)?;
            match sigil.as_str() {
                "$" => text,
                "" => text.strip_suffix("$_").map(|stash| format!("{stash}_"))?,
                _ => return None,
            }
        }
        _ => return None,
    };
    is_outer_topic(&name).then_some(name)
}

impl Topics {
    /// The name of the topic `name` reaches from here; `None` when that is not
    /// a block of this unit, or its topic is another one right now.
    // Cost: O(s), s = scopes around.
    fn named(&mut self, name: &str) -> Option<String> {
        let mut at = self.scopes.len().checked_sub(1 + blocks_out(name)?)?;
        loop {
            let scope = &self.scopes[at];
            if scope.closed || scope.retopicalized > 0 {
                return None;
            }
            if scope.own_topic {
                break;
            }
            at = at.checked_sub(1)?;
        }
        let scope = &mut self.scopes[at];
        Some(scope.name.get_or_insert_with(topic_name).clone())
    }

    /// Walk what `walk` walks inside `scope`.
    // Cost: O(1) plus `walk`.
    fn within(&mut self, scope: Scope, walk: impl FnOnce(&mut Self)) -> Option<Scope> {
        self.scopes.push(scope);
        walk(self);
        self.scopes.pop()
    }

    /// Walk a list of statements that has no scope of its own.
    // Cost: O(n), n = size of `stmts`.
    fn visit_part(&mut self, stmts: &mut Vec<Stmt>) {
        self.no_scope = true;
        self.visit_stmts_mut(stmts);
    }

    /// Walk the block `stmts`; `own_topic`: it has a topic of its own.
    // Cost: O(n), n = size of `stmts`.
    fn visit_block(&mut self, stmts: &mut Vec<Stmt>, own_topic: bool) {
        self.own_topic = own_topic;
        self.visit_stmts_mut(stmts);
    }
}

/// A name for a topic. It holds a space, so no program can spell it, and does
/// not start as a compiler temporary's: those are no containers.
// Cost: O(1).
fn topic_name() -> String {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let id = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("{TOPIC_NAME}{id}")
}

/// What the names [`topic_name`] makes start with.
const TOPIC_NAME: &str = "outer topic ";

/// Whether `name` stands for the topic of a block, so a message says `$_`.
// Cost: O(1).
pub fn names_topic(name: &str) -> bool {
    name.starts_with(TOPIC_NAME)
}

/// `my $name := $_`.
// Cost: O(1).
fn name_topic(name: String) -> Stmt {
    let marks = VarMarks {
        bound: true,
        ..Default::default()
    };
    bind_decl::expand(var_decl(
        name,
        Expr::Var("_".to_string()),
        marks,
        Some(BindKind::Scalar),
    ))
}

/// Whether one of the parameters `params` is `$_`.
// Cost: O(p), p = parameters.
fn takes_topic(params: &[String]) -> bool {
    params
        .iter()
        .any(|name| name.trim_start_matches('$') == "_")
}

/// Where the declarations of a block go: behind the modules it loads first.
// Cost: O(s), s = statements in front.
fn head_of(stmts: &[Stmt]) -> usize {
    stmts
        .iter()
        .position(|stmt| {
            !stmt.is_marker()
                && !matches!(stmt, Stmt::Use { .. } | Stmt::Package { is_unit: true, .. })
        })
        .unwrap_or(stmts.len())
}

/// Whether `branch` is the block of a `with`, or of an `if` that names its
/// condition's value: the `Given` in it is that block.
// Cost: O(s), s = statements of `branch`.
fn wraps_topic_block(branch: &[Stmt], binding_var: Option<&str>) -> bool {
    let mut written = branch.iter().filter(|stmt| !stmt.is_marker());
    let Some(Stmt::Given {
        is_statement_modifier: false,
        with_kind,
        ..
    }) = written.next()
    else {
        return false;
    };
    written.next().is_none()
        && (matches!(with_kind, Some(GivenWithKind::BlockTopic))
            || binding_var.is_some_and(|name| name.contains("__mutsu_if_bind")))
}

impl VisitMut for Topics {
    fn visit_stmts_mut(&mut self, stmts: &mut Vec<Stmt>) {
        let own_topic = std::mem::take(&mut self.own_topic);
        if std::mem::take(&mut self.no_scope) {
            for stmt in stmts {
                self.visit_stmt_mut(stmt);
            }
            return;
        }
        let scope = Scope {
            own_topic,
            ..Default::default()
        };
        let left = self.within(scope, |this| {
            for stmt in stmts.iter_mut() {
                this.visit_stmt_mut(stmt);
            }
        });
        if let Some(name) = left.and_then(|scope| scope.name) {
            let head = head_of(stmts);
            stmts.insert(head, name_topic(name));
        }
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::Assign { name, op, .. }
                if !matches!(op, AssignOp::Bind) && is_outer_topic(name) =>
            {
                if let Some(topic) = self.named(name) {
                    *name = topic;
                }
                walk_stmt_mut(self, stmt);
            }
            crate::ast::sequence!(_) => {
                self.no_scope = true;
                walk_stmt_mut(self, stmt);
            }
            Stmt::Phaser {
                body, bare: true, ..
            } => self.visit_part(body),
            Stmt::Given {
                topic,
                body,
                is_statement_modifier: true,
                ..
            } => {
                self.visit_expr_mut(topic);
                if let Some(scope) = self.scopes.last_mut() {
                    scope.retopicalized += 1;
                }
                self.visit_part(body);
                if let Some(scope) = self.scopes.last_mut() {
                    scope.retopicalized -= 1;
                }
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                is_statement_modifier: true,
                ..
            } => {
                self.visit_expr_mut(cond);
                self.visit_part(then_branch);
                self.visit_part(else_branch);
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                ..
            } => {
                self.visit_expr_mut(cond);
                self.no_scope = wraps_topic_block(then_branch, binding_var.as_deref());
                self.visit_stmts_mut(then_branch);
                // An `elsif` is an `If` in the `else` list.
                let chained = matches!(
                    else_branch.iter().find(|stmt| !stmt.is_marker()),
                    Some(Stmt::If { .. })
                );
                self.no_scope = chained || wraps_topic_block(else_branch, None);
                self.visit_stmts_mut(else_branch);
            }
            Stmt::When {
                cond,
                body,
                is_statement_modifier: true,
            } => {
                self.visit_expr_mut(cond);
                self.visit_part(body);
            }
            Stmt::For { body, .. }
            | Stmt::Given { body, .. }
            | Stmt::Catch(body)
            | Stmt::Control(body) => {
                let mut block = std::mem::take(body);
                self.visit_block(&mut block, true);
                walk_stmt_mut(self, stmt);
                if let Stmt::For { body, .. }
                | Stmt::Given { body, .. }
                | Stmt::Catch(body)
                | Stmt::Control(body) = stmt
                {
                    *body = block;
                }
            }
            Stmt::SubDecl { body, .. } | Stmt::MethodDecl { body, .. } => {
                let mut block = std::mem::take(body);
                self.visit_block(&mut block, true);
                walk_stmt_mut(self, stmt);
                if let Stmt::SubDecl { body, .. } | Stmt::MethodDecl { body, .. } = stmt {
                    *body = block;
                }
            }
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Some(name) = outer_topic_name(expr) {
            let topic = self.named(&name);
            if let Some(topic) = topic {
                *expr = match std::mem::replace(expr, Expr::Literal(Literal::NIL)) {
                    Expr::IndexAssign { value, .. } | Expr::SymbolicDerefAssign { value, .. } => {
                        Expr::AssignExpr {
                            name: topic,
                            expr: value,
                            is_bind: false,
                        }
                    }
                    _ => Expr::Var(topic),
                };
            }
            return walk_expr_mut(self, expr);
        }
        match expr {
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } if is_outer_topic(name) => {
                if let Some(topic) = self.named(name) {
                    *name = topic;
                }
                walk_expr_mut(self, expr);
            }
            Expr::WhateverCurry(..) => {
                let scope = Scope {
                    closed: true,
                    ..Default::default()
                };
                self.within(scope, |this| walk_expr_mut(this, expr));
            }
            Expr::AnonSub { body, .. } => self.visit_block(body, true),
            Expr::Lambda { param, body, .. } => {
                let own_topic = takes_topic(std::slice::from_ref(param));
                self.visit_block(body, own_topic);
            }
            Expr::AnonSubParams {
                params,
                body,
                declarator,
                ..
            } => {
                let routine = !matches!(
                    declarator,
                    RoutineDeclarator::Block | RoutineDeclarator::PointyBlock
                );
                let own_topic = routine || takes_topic(params);
                let mut block = std::mem::take(body);
                self.visit_block(&mut block, own_topic);
                walk_expr_mut(self, expr);
                if let Expr::AnonSubParams { body, .. } = expr {
                    *body = block;
                }
            }
            Expr::DoBlock {
                origin: super::DoBlockOrigin::Desugar,
                ..
            } => {
                self.no_scope = true;
                walk_expr_mut(self, expr);
            }
            _ => walk_expr_mut(self, expr),
        }
    }
}
