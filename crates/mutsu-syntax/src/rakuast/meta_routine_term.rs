//! A metaoperator over a routine that is a term, not a name: `1 R[&($code)] 2`.
//!
//! [`function_meta::named_routine`] declares the term under a name of its own
//! in front of the right operand, and the [`Expr::MetaOp`] uses that name.
//! Rakudo's `FunctionInfix` holds the term itself, so the view puts it back in
//! place of the name and lowering names it again.

use super::function_meta::{declared_routine, named_routine};
use super::view::{node_field, var_lexical, view_expr};
use super::{RakuAstClass, RakuAstNode, meta_infix};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::scope::NameScope;

/// The node of `left META[&(TERM)] right`, or `None` when the routine of
/// `op` is a plain name.
// Cost: O(n), n = nodes of the operands and the term.
pub(super) fn view_node(
    names: &NameScope,
    meta: &str,
    op: &str,
    left: &Expr,
    right: &Expr,
    whole: &Expr,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    let (term, right) = declared_routine(op, right)?;
    Some((|| {
        let node = meta_infix::view_node(names, meta, op, left, right, whole)?;
        with_routine(&node, &view_expr(names, term)?)
            .ok_or_else(|| super::view::unsupported("a metaoperator over a routine term"))
    })())
}

/// `node`, a metaoperator application over a routine term, as the parser's
/// [`Expr::MetaOp`]; `None` for any other node.
// Cost: O(n), n = nodes of the operands and the term.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Option<Result<Expr, ParseFailure>> {
    let infix = super::lower::named_child(node, "infix").ok()?;
    let term = routine_of(infix)?;
    if matches!(
        term.class,
        RakuAstClass::VarLexical | RakuAstClass::VarDynamic | RakuAstClass::VarCompilerRoutine
    ) {
        return None;
    }
    Some((|| {
        let term = super::lower::lower_expr(names, term)?;
        // The name is made with a right operand to declare it in front of: the
        // real one is known once the renamed node is lowered.
        let (name, declaring) = named_routine(term, Expr::Whatever);
        let renamed = with_routine(node, &var_lexical("&", &name))
            .ok_or_else(|| super::lower::unsupported(node))?;
        match super::lower::lower_expr(names, &renamed)? {
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } if !matches!(left.as_ref(), Expr::MetaOp { op: inner, .. } if *inner == op) => {
                Ok(Expr::MetaOp {
                    meta,
                    op,
                    left,
                    right: Box::new(super::function_meta::declare_before(declaring, *right)),
                })
            }
            _ => Err(super::lower::unsupported(node)),
        }
    })())
}

/// The routine under the metaoperators of an infix node: the child of its
/// `FunctionInfix`. `None` when there is no metaoperator, or no routine.
// Cost: O(d), d = depth of the metaoperators.
fn routine_of(infix: &RakuAstNode) -> Option<&RakuAstNode> {
    if infix.class == RakuAstClass::FunctionInfix {
        return None;
    }
    let mut infix = infix;
    while infix.class != RakuAstClass::FunctionInfix {
        infix = super::lower::named_child_or_positional(infix).ok()?;
    }
    super::lower::named_child_or_positional(infix).ok()
}

/// `node` with `routine` in the `FunctionInfix` of its `infix`.
// Cost: O(f + d), f = fields of `node`, d = depth of the metaoperators.
fn with_routine(node: &RakuAstNode, routine: &RakuAstNode) -> Option<RakuAstNode> {
    let at = node.fields.iter().position(|f| f.name == Some("infix"))?;
    let mut classes = Vec::new();
    let mut infix = super::lower::named_child(node, "infix").ok()?;
    loop {
        classes.push(infix.class);
        if infix.class == RakuAstClass::FunctionInfix {
            break;
        }
        infix = super::lower::named_child_or_positional(infix).ok()?;
    }
    let infix = classes
        .into_iter()
        .rev()
        .fold(routine.clone(), |inner, class| RakuAstNode {
            origin: Default::default(),
            class,
            fields: vec![node_field(None, inner)],
        });
    let mut node = node.clone();
    node.fields[at] = node_field(Some("infix"), infix);
    Some(node)
}
