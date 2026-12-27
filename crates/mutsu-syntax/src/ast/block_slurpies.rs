//! The implicit `@_` / `%_` of the block of a control statement.
//!
//! Rakudo gives the innermost block that can take a signature the `*@_` its
//! body reads, unless the code around has read `@_` already:
//! `sub f { for 1, 2 { say @_ } }` prints `[1]` and `[2]`, and `f` itself takes
//! no argument. [`declare`] writes that parameter into the tree, so such a block
//! runs exactly as `for 1, 2 -> *@_ { say @_ }` does.
//!
//! A tree lowered from a RakuAST node does not come through here: there the
//! compiler binds the block's `@_` (`Compiler::branch_takes_own_args`).

use std::collections::HashMap;

use super::parsed::{BlockParams, ModifierKind, OuterArgs, ParsedBlock, ParsedStmt};
use super::{Expr, ParamDef, SrcSpan, Stmt};
use crate::ast_visit::VisitMut;

/// Per block, statement or closure, by its address, the slurpies it takes itself.
pub(super) type BlockSlurpies = HashMap<usize, OuterArgs>;

/// The key of `node` in [`BlockSlurpies`]. The tree does not move between the
/// scan and the rewrite, which changes a list only after its elements.
// Cost: O(1).
pub(super) fn key<T>(node: &T) -> usize {
    std::ptr::from_ref(node) as usize
}

/// Declare on every block of a control statement in the parsed unit `stmts` the
/// `*@_` / `%_` its body reads and no code around it has declared.
// Cost: that of `stray_placeholders::block_slurpies`.
pub fn declare(stmts: &mut [Stmt]) {
    let slurpies = super::stray_placeholders::block_slurpies(stmts);
    if !slurpies.is_empty() {
        crate::ast_visit::walk_stmts_mut(&mut Declare(slurpies), stmts);
    }
}

struct Declare(BlockSlurpies);

impl VisitMut for Declare {
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        crate::ast_visit::walk_expr_mut(self, expr);
        if let Some(&own) = self.0.get(&key(expr)) {
            declare_on_closure(expr, own);
        }
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        crate::ast_visit::walk_stmt_mut(self, stmt);
        if let Some(&own) = self.0.get(&key(stmt)) {
            declare_on_statement(stmt, own);
        }
        let Stmt::Ast(node) = stmt else { return };
        if let ParsedStmt::For { stmt, .. } = node.as_mut() {
            if let Some(&own) = self.0.get(&key(&**stmt)) {
                declare_on_statement(stmt, own);
            }
            return;
        }
        if let ParsedStmt::Modified(modified) = node.as_ref() {
            if let Some(&own) = self.0.get(&key(&*modified.stmt)) {
                declare_on_modified(node, own);
            }
            return;
        }
        let topic = matches!(node.as_ref(), ParsedStmt::Given { .. });
        // `when` and a bare block are called without an argument.
        let called_bare = matches!(
            node.as_ref(),
            ParsedStmt::When { .. } | ParsedStmt::BareBlock(_)
        );
        // `repeat` keeps its one parameter as a topic.
        let repeat = matches!(node.as_ref(), ParsedStmt::Loop(_));
        for block in node.blocks_mut() {
            let Some(&own) = self.0.get(&key(block)) else {
                continue;
            };
            declare_on_block(block, own, topic, called_bare, topic || repeat);
        }
    }
}

/// Write out the slurpies of a closure: they are its own whatever the code
/// around declares.
// Cost: O(p), p = parameters; O(n), n = size of the body, for a `sub`.
fn declare_on_closure(expr: &mut Expr, own: OuterArgs) {
    if let Expr::AnonSub {
        body,
        is_rw,
        is_raw,
        is_block: false,
        ..
    } = expr
    {
        let (rw, raw) = (*is_rw, *is_raw);
        *expr = super::make_anon_sub(std::mem::take(body));
        if let Expr::AnonSubParams {
            is_rw,
            is_raw,
            declarator,
            ..
        } = expr
        {
            (*is_rw, *is_raw) = (rw, raw);
            *declarator = super::RoutineDeclarator::Sub;
        }
    }
    if let Expr::AnonSubParams { param_defs, .. } = expr {
        for def in param_defs {
            if def.name == "@_" && own.array || def.name == "%_" && own.hash {
                def.block_param = false;
            }
        }
    }
}

// Cost: O(b), b = statements of the block.
fn declare_on_block(
    block: &mut ParsedBlock,
    own: OuterArgs,
    given: bool,
    called_bare: bool,
    as_topic: bool,
) {
    // `$^a` takes the one argument the statement passes.
    let takes_argument = !called_bare && !has_named_placeholder(&block.body);
    // `given` passes its topic whatever the block takes.
    let only_named = given && own.hash && !own.array;
    if own.hash && !(only_named && takes_argument) {
        block.body.insert(0, empty_slurpy("%_"));
    }
    let param = if own.array {
        "@_"
    } else if only_named {
        "%_"
    } else {
        return;
    };
    if !takes_argument {
        if own.array {
            block.body.insert(0, empty_slurpy("@_"));
        }
        return;
    }
    let def = slurpy(param, false);
    block.params = if as_topic {
        BlockParams::Topic {
            name: Some(def.name.clone()),
            def: Some(Box::new(def)),
        }
    } else {
        BlockParams::List(vec![def])
    };
}

/// `{ say %_ } given 5`: the block takes `*%_` and no value, which a `for` or
/// a `given` passes all the same. A block that takes a value gets its
/// parameters from the modifier.
// Cost: O(n log n), n = size of the block's own placeholder scope.
pub fn declare_on_modified(node: &mut ParsedStmt, own: OuterArgs) {
    let ParsedStmt::Modified(modified) = node else {
        return;
    };
    let (Stmt::Block(body), Some(modifier)) = (&mut *modified.stmt, &mut modified.loop_) else {
        return;
    };
    if own.array || has_named_placeholder(body) {
        return;
    }
    let body = std::mem::take(body);
    match modifier.kind {
        ModifierKind::Given => {
            *node = ParsedStmt::Given {
                topic: std::mem::replace(&mut modifier.expr, Expr::Literal(super::Literal::NIL)),
                block: ParsedBlock {
                    params: BlockParams::Topic {
                        name: Some("%_".to_string()),
                        def: Some(Box::new(slurpy("%_", false))),
                    },
                    body,
                    span: SrcSpan::NONE,
                    blockoid: SrcSpan::NONE,
                    list: SrcSpan::NONE,
                },
            };
        }
        ModifierKind::For => {
            let def = slurpy("%_", false);
            *modified.stmt = Stmt::Expr(Expr::AnonSubParams {
                params: vec![def.name.clone()],
                param_defs: vec![def],
                return_type: None,
                body,
                is_rw: false,
                is_raw: false,
                custom_traits: Default::default(),
                is_whatever_code: false,
                declarator: super::RoutineDeclarator::PointyBlock,
            });
        }
        _ => {
            *modified.stmt = Stmt::Expr(Expr::CallOn {
                target: Box::new(super::make_anon_sub(body)),
                args: Vec::new(),
            });
        }
    }
}

/// [`declare_on_block`] for `for` and `whenever`, which hold their parameters
/// themselves.
// Cost: O(b), b = statements of the block.
fn declare_on_statement(stmt: &mut Stmt, own: OuterArgs) {
    let (params, defs, body) = match stmt {
        Stmt::For {
            params,
            params_def,
            body,
            ..
        } => (params, params_def, body),
        Stmt::Whenever {
            params,
            param_defs,
            body,
            ..
        } => (params, param_defs, body),
        _ => return,
    };
    if has_named_placeholder(body) {
        for (name, _) in [("%_", own.hash), ("@_", own.array)]
            .into_iter()
            .filter(|(_, takes)| *takes)
        {
            body.insert(0, empty_slurpy(name));
        }
        return;
    }
    let param = if own.array {
        if own.hash {
            body.insert(0, empty_slurpy("%_"));
        }
        "@_"
    } else {
        "%_"
    };
    let def = slurpy(param, true);
    params.push(def.name.clone());
    defs.push(def);
}

/// Whether the block with `body` takes `$^a` or `$:a` parameters.
// Cost: O(n log n), n = size of the block's own placeholder scope.
fn has_named_placeholder(body: &[Stmt]) -> bool {
    !super::placeholders::collect_placeholders_shallow(body).is_empty()
}

// Cost: O(1).
fn slurpy(name: &str, block_param: bool) -> ParamDef {
    ParamDef {
        slurpy: true,
        block_param,
        ..ParamDef::blank(name.to_string())
    }
}

/// `my @_` / `my %_`: a slurpy that no argument reaches.
// Cost: O(1).
fn empty_slurpy(name: &str) -> Stmt {
    Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name: name.to_string(),
        expr: if name.starts_with('%') {
            Expr::Hash(Vec::new(), super::HashSpelling::Composer)
        } else {
            Expr::Literal(super::Literal::empty_array())
        },
        type_constraint: None,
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
