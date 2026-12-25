//! Placeholder parameters in the undeclared-variable scan: `$^a` declares `$a`
//! in its block from where it is written, so an `$a` before it means a
//! variable around the block, or none.

use super::*;
use crate::ast::{PlaceholderBodyKind, placeholder_body_kind_expr};
use crate::ast_visit::walk_regex_node;
use crate::regex_tree::RegexExtension;

/// What the blocks being scanned know about their placeholders.
#[derive(Default)]
pub(super) struct PlaceholderScopes {
    /// The plain names, with sigils, of the snippet's placeholders. A snippet
    /// without any pays for nothing else here.
    names: HashSet<String>,
    /// One entry per lexical scope inside the unit's, innermost last.
    blocks: Vec<Block>,
}

#[derive(Default)]
struct Block {
    /// No block of the source but a WhateverCode or a desugaring: its
    /// placeholders are those of the block around it.
    transparent: bool,
    /// The body of a routine.
    routine: bool,
    /// Uses of a placeholder's plain name that this scope does not declare.
    outer_uses: HashSet<String>,
}

impl PlaceholderScopes {
    // Cost: O(n), n = size of `stmts`.
    pub(super) fn of(stmts: &[Stmt]) -> Self {
        let mut found = Mentions::default();
        walk_stmts(&mut found, stmts);
        PlaceholderScopes {
            names: found.0,
            blocks: Vec::new(),
        }
    }

    // Cost: O(1).
    pub(super) fn open(&mut self) {
        self.blocks.push(Block::default());
    }

    // Cost: O(u), u = the uses the scope noted.
    pub(super) fn close(&mut self) {
        self.blocks.pop();
    }

    /// The innermost scope is that of `expr`.
    // Cost: O(1).
    pub(super) fn enter(&mut self, expr: &Expr) {
        if let Some(block) = self.blocks.last_mut() {
            block.transparent =
                placeholder_body_kind_expr(expr) == PlaceholderBodyKind::Transparent;
            block.routine = matches!(expr, Expr::AnonSub { is_block: false, .. })
                || matches!(expr, Expr::AnonSubParams { declarator, .. } if declarator.is_routine());
        }
    }

    /// The innermost scope is the body of a routine.
    // Cost: O(1).
    pub(super) fn enter_routine(&mut self) {
        if let Some(block) = self.blocks.last_mut() {
            block.routine = true;
        }
    }
}

/// The variable `expr` is, as its sigil and its name.
fn variable(expr: &Expr) -> Option<(&'static str, &str)> {
    match expr {
        Expr::Var(name) => Some(("$", name)),
        Expr::ArrayVar(name) => Some(("@", name)),
        Expr::HashVar(name) => Some(("%", name)),
        _ => None,
    }
}

/// The plain name, with its sigil, of the placeholder `expr` is.
fn plain_name(expr: &Expr) -> Option<String> {
    let (sigil, name) = variable(expr)?;
    let plain = name.strip_prefix(['^', ':'])?;
    plain
        .starts_with(|c: char| c.is_alphabetic() || c == '_')
        .then(|| format!("{sigil}{plain}"))
}

/// The plain names of all placeholders of a tree.
#[derive(Default)]
struct Mentions(HashSet<String>);

impl<'ast> Visit<'ast> for Mentions {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.0.extend(plain_name(expr));
        walk_expr(self, expr);
    }

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        self.0
            .extend(interpolated(node).as_ref().and_then(plain_name));
        walk_regex_node(self, node);
    }
}

/// The variable the regex `node` itself interpolates.
// Cost: O(|name|).
pub(super) fn interpolated(node: &RegexNode) -> Option<Expr> {
    Some(match node {
        RegexNode::Interpolation { name, .. } => Expr::Var(name.clone()),
        RegexNode::Extension(RegexExtension::Placeholder { name, .. }) => {
            Expr::Var(format!("^{name}"))
        }
        RegexNode::ArrayInterpolation { name, .. } | RegexNode::ArrayLookaround { name, .. } => {
            Expr::ArrayVar(name.clone())
        }
        RegexNode::RegexValueInterpolation { name, sigil, .. } => match sigil {
            '@' => Expr::ArrayVar(name.clone()),
            '%' => Expr::HashVar(name.clone()),
            _ => Expr::Var(name.clone()),
        },
        _ => return None,
    })
}

impl UndeclaredVars<'_> {
    /// Notes the use of a variable that the innermost scope does not declare
    /// and that is no error so far.
    // Cost: O(d) hash probes, d = depth of the scope stack.
    pub(super) fn note_outer_use(&mut self, expr: &Expr) {
        if self.placeholders.names.is_empty() {
            return;
        }
        let Some((sigil, name)) = variable(expr) else {
            return;
        };
        let symbol = format!("{sigil}{name}");
        if !self.placeholders.names.contains(&symbol) || self.declared_symbol(&symbol) {
            return;
        }
        if let Some(block) = self.placeholders.blocks.last_mut() {
            block.outer_uses.insert(symbol);
        }
    }

    /// Whether the snippet declares `symbol`, a name with its sigil.
    // Cost: O(d) hash probes, d = depth of the scope stack.
    fn declared_symbol(&self, symbol: &str) -> bool {
        self.is_declared(symbol) || symbol.strip_prefix('$').is_some_and(|name| self.is_declared(name))
    }

    /// If `expr` is a placeholder, declares its plain name in its block, which
    /// must not have used an outer variable of that name before.
    // Cost: O(d + |name|), d = the desugared scopes around it.
    pub(super) fn declare_placeholder(&mut self, expr: &Expr) {
        let Some(symbol) = plain_name(expr) else {
            return;
        };
        let blocks = &self.placeholders.blocks;
        let owner = blocks.iter().rposition(|block| !block.transparent);
        if let Some(owner) = owner
            && blocks[owner].outer_uses.contains(&symbol)
            && self.found.is_none()
            && self.strict
            && let Some((sigil, name)) = variable(expr)
        {
            let decl = if blocks[owner].routine { "sub" } else { "block" };
            self.found = Some((sigil, name.to_string(), vec![decl.to_string()]));
            return;
        }
        // The unit's own scope is the first one.
        let scope = &mut self.scopes[owner.map_or(0, |owner| owner + 1)];
        scope.insert(symbol.strip_prefix('$').unwrap_or(&symbol).to_string());
    }

    /// Scans a statement with a modifier: the statement is written first.
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn modified(&mut self, stmt: &Stmt) {
        match stmt {
            // `-> $a { } for 1`: the loop has the parameters of the block.
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                body,
                ..
            } if param.is_some() || !params.is_empty() => {
                self.in_scope(|v| {
                    for name in param.iter().chain(params) {
                        v.visit_name(name, NameKind::BlockParam);
                    }
                    for p in param_def.iter().chain(params_def) {
                        v.visit_param(p);
                    }
                    walk_stmts(v, body);
                });
                self.visit_expr(iterable);
            }
            Stmt::If {
                cond: header,
                then_branch: body,
                ..
            }
            | Stmt::While {
                cond: header, body, ..
            }
            | Stmt::For {
                iterable: header,
                body,
                ..
            }
            | Stmt::Given {
                topic: header,
                body,
                ..
            } if !self.placeholders.names.is_empty() => {
                walk_stmts(self, body);
                if let Stmt::If { else_branch, .. } = stmt {
                    walk_stmts(self, else_branch);
                }
                self.visit_expr(header);
            }
            _ => walk_stmt(self, stmt),
        }
    }
}
