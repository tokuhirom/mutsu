//! The code object a `where` clause is in `Parameter.constraint_list`.
//!
//! Rakudo keeps a clause that is a closure already (`where { ... }`,
//! `where -> $x { ... }`, `where * > 1`) as that closure, and makes of any
//! other expression the block that smartmatches its topic against it.

use super::Value;
use super::signature::{is_whatever_curry, synthesized_closure, synthesized_thunk};
use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;

/// The name of the block made of a clause that is no closure itself. Its topic
/// parameter shows its type (`;; Mu $_?`), unlike a written block's.
pub const CONSTRAINT_BLOCK: &str = "<constraints>";

/// The code object of the `where` clause `expr`.
// Cost: O(e), e = size of the expression; it is compiled once per distinct text.
pub(super) fn where_expr_to_value(expr: &Expr) -> Value {
    match expr {
        Expr::AnonSub { body, is_rw, .. } => synthesized_thunk("<anon>", body.clone(), *is_rw),
        Expr::Lambda { .. } | Expr::AnonSubParams { .. } => {
            synthesized_closure(expr, None).unwrap_or_else(|| topic_match(expr))
        }
        Expr::WhateverCurry(curried, source) => {
            let closure = mutsu_syntax::whatever_curry::build_closure(curried);
            is_whatever_curry(&closure)
                .then(|| synthesized_closure(&closure, source.as_deref()))
                .flatten()
                .unwrap_or_else(|| topic_match(expr))
        }
        _ => topic_match(expr),
    }
}

/// `{ ($_ ~~ expr).Bool }`: the clause answers a `Bool` whatever the match gives.
// Cost: O(e), as `where_expr_to_value`.
fn topic_match(expr: &Expr) -> Value {
    let matched = Expr::Binary {
        left: Box::new(Expr::Var("_".to_string())),
        op: TokenKind::SmartMatch,
        right: Box::new(expr.clone()),
        form: Default::default(),
    };
    let body = vec![Stmt::Expr(Expr::MethodCall {
        target: Box::new(matched),
        name: crate::symbol::Symbol::intern("Bool"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    })];
    synthesized_thunk(CONSTRAINT_BLOCK, body, false)
}

/// Marks `env` as that of a WhateverCode.
// Cost: O(1).
pub(super) fn whatever_code_env() -> crate::env::Env {
    let mut env = crate::env::Env::new();
    env.insert_sym(
        crate::symbol::well_known::callable_type(),
        Value::str_from("WhateverCode"),
    );
    env
}
