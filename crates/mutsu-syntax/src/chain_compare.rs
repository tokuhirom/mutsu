//! Chained-comparison expansion, deferred out of the parser
//! (`todo/tickets/chained-compare-ast-node.md`, ADR-0033's "Phase-4
//! prerequisite" section).
//!
//! The parser only builds `Expr::ChainedCompare { operands, ops }` for a real
//! chain (`a < m < b`, `a !before b before c`, ...); this module expands that
//! marker into the runtime `&&`-conjunction shape, invoked from the
//! compiler's `Expr::ChainedCompare` arm. This mirrors ADR-0033 Phase 1's
//! `whatever_curry::build_closure` deferral: the algorithm that builds the
//! expansion (`build_chain_cmp_expr`, formerly in
//! `src/parser/expr/precedence/chain_cmp.rs`) is unchanged, only *when* it
//! runs moved from parse time to compile time.
//!
//! # Why the old "repeated middle" duplicate-expansion path is gone
//!
//! Before this node existed, a chain containing a `*` (Whatever) placeholder
//! was expanded with the shared middle operand *duplicated* as two separate
//! AST nodes (`(a OP m) && (m OP b)`, no temp variable) instead of routing
//! through the single-evaluation temp-variable form every other chain used.
//! That existed only so the Whatever-curry walkers (`count_whatever`,
//! `replace_whatever_*`) — which pattern-matched the *expanded* `&&` tree —
//! could still see and substitute the placeholder inside what would otherwise
//! be an opaque `Stmt::VarDecl` in a `DoBlock` they never descended into.
//!
//! With `Expr::ChainedCompare` as a first-class marker, Whatever substitution
//! now runs on `operands` directly (see `whatever_curry::{build,replace}`'s
//! `ChainedCompare` arms) *before* this module's `expand` ever runs — by the
//! time `expand` sees the operands, any `*` has already been replaced with a
//! plain parameter variable, or the chain never had one. The visibility
//! problem the duplicate path existed to work around cannot occur anymore, so
//! `expand` always uses the safe single-evaluation form
//! (`build_chain_cmp_expr`), which is also a latent correctness fix: the old
//! `operands.iter().any(contains_whatever)` gate chose the duplicating path
//! whenever *any* operand contained a Whatever, even one unrelated to the
//! shared middle, so an effectful non-Whatever middle sitting next to an
//! unrelated Whatever operand could have been evaluated twice.

use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;

pub mod set_relations;

/// One link of a chain being expanded.
#[derive(Clone, Copy)]
enum Link<'a> {
    /// A link of an [`Expr::ChainedCompare`]: its operator, and whether it is
    /// negated.
    Op(&'a TokenKind, bool),
    /// The application of a set relation, whose operands the link replaces.
    Relation(&'a Expr),
}

impl Link<'_> {
    /// The comparison of `left` and `right` through this link.
    // Cost: O(1).
    fn compare(self, left: Expr, right: Expr) -> Expr {
        match self {
            Link::Op(op, negated) => make_chain_cmp(left, op.clone(), right, negated),
            Link::Relation(application) => set_relations::with_operands(application, left, right),
        }
    }
}

/// Whether `op` is a comparison the parser chains: every operator of
/// `parser::expr::operators::ComparisonOp` except the non-associative
/// structural ones (`<=>`, `leg`, `cmp`, `coll`, `unicmp`), which bind tighter
/// than `==` and never chain (a unit test there keeps the two lists equal).
// Cost: O(1).
pub fn is_chain_op(op: &TokenKind) -> bool {
    match op {
        TokenKind::EqEqEq
        | TokenKind::BangEqEqEq
        | TokenKind::EqEq
        | TokenKind::BangPercentPercent
        | TokenKind::BangEq
        | TokenKind::BangTilde
        | TokenKind::SmartMatch
        | TokenKind::Lte
        | TokenKind::Gte
        | TokenKind::Lt
        | TokenKind::Gt => true,
        TokenKind::Ident(name) => matches!(
            name.as_str(),
            "eq" | "ne"
                | "lt"
                | "gt"
                | "le"
                | "ge"
                | "eqv"
                | "before"
                | "after"
                | "=~="
                | "=:="
                | "!=:="
        ),
        _ => false,
    }
}

/// The base operator of a reversed link of a chain (`R<`, kept as
/// `TokenKind::Ident`: no comparison is spelled with a leading `R`).
// Cost: O(1).
pub fn reversed_link(op: &TokenKind) -> Option<&str> {
    match op {
        TokenKind::Ident(name) => name.strip_prefix('R'),
        _ => None,
    }
}

/// The operands and links of a comparison, or of a chain of them, that ends an
/// expression so far; the expression itself when it is something else.
// Cost: O(1).
pub fn into_chain(expr: Expr) -> Result<ChainParts, Expr> {
    let link = |left: Box<Expr>, op, negated, right: Box<Expr>| ChainParts {
        operands: vec![*left, *right],
        ops: vec![(op, negated)],
    };
    let (expr, negated) = match expr {
        Expr::Unary {
            op: TokenKind::Bang,
            expr,
            word: false,
        } if matches!(&*expr, Expr::Binary { op, .. } if is_chain_op(op)) => (*expr, true),
        expr => (expr, false),
    };
    match expr {
        Expr::ChainedCompare { operands, ops } => Ok(ChainParts { operands, ops }),
        Expr::Binary {
            left, op, right, ..
        } if is_chain_op(&op) => Ok(link(left, op, negated, right)),
        Expr::MetaOp {
            meta,
            op,
            left,
            right,
        } if meta == "R" => Ok(link(left, TokenKind::Ident(format!("R{op}")), false, right)),
        Expr::MetaOp {
            meta,
            op,
            left,
            right,
        } if meta == "!" && op.starts_with('R') => {
            Ok(link(left, TokenKind::Ident(op), true, right))
        }
        other => Err(other),
    }
}

/// A chain of comparisons taken apart: `ops[i]` links `operands[i]` and
/// `operands[i + 1]`, and says whether the link is negated.
pub struct ChainParts {
    pub operands: Vec<Expr>,
    pub ops: Vec<(TokenKind, bool)>,
}

/// Build a single (possibly negated) comparison `left OP right`.
pub fn make_chain_cmp(left: Expr, op: TokenKind, right: Expr, negated: bool) -> Expr {
    let cmp = if let Some(base) = reversed_link(&op) {
        Expr::MetaOp {
            meta: "R".to_string(),
            op: base.to_string(),
            left: Box::new(left),
            right: Box::new(right),
        }
    } else {
        Expr::Binary {
            left: Box::new(left),
            op,
            right: Box::new(right),
            form: Default::default(),
        }
    };
    if negated {
        Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(cmp),
            word: false,
        }
    } else {
        cmp
    }
}

/// Expand `operands`/`ops` into the runtime conjunction shape, evaluating
/// every intermediate operand exactly once via a synthesized temp variable.
/// `ops.len() == operands.len() - 1` is required (the parser only builds a
/// `ChainedCompare` for `ops.len() >= 2`, i.e. a real chain).
// ast-walkers: allow -- a lowering: builds a new tree from a comparison chain
fn build_chain_cmp_expr(operands: &[Expr], links: &[Link<'_>], index: usize, left: Expr) -> Expr {
    let link = links[index];
    if index == links.len() - 1 {
        return link.compare(left, operands[index + 1].clone());
    }

    // A middle operand that is a plain variable or a literal has no side
    // effect to run twice and no value that can change between the two
    // comparisons, so it is read in place, as the first operand already is
    // (`expand`). That keeps the common `0x41 <= $ord <= 0x5A` free of the
    // temp's declaration and the block that scopes it. (A `Proxy` FETCHes
    // once per read; rakudo FETCHes a chain's middle more than once too.)
    let middle = &operands[index + 1];
    if is_inline_operand(middle) {
        let cmp = link.compare(left, middle.clone());
        let rest = build_chain_cmp_expr(operands, links, index + 1, middle.clone());
        return Expr::Binary {
            left: Box::new(cmp),
            op: TokenKind::AndAnd,
            right: Box::new(rest),
            form: Default::default(),
        };
    }

    // Minted from the compile session, so a cacheable compile names its temps
    // the same in every process (ADR-11756 §2.3).
    let tmp_idx = crate::compile_session::mint();
    let tmp_name = format!("__mutsu_chain_cmp_{tmp_idx}");
    let tmp_var = Expr::Var(tmp_name.clone());
    let cmp = link.compare(left, tmp_var.clone());
    let rest = build_chain_cmp_expr(operands, links, index + 1, tmp_var);
    Expr::desugar_block(vec![
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp_name,
            expr: operands[index + 1].clone(),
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
        },
        Stmt::Expr(Expr::Binary {
            left: Box::new(cmp),
            op: TokenKind::AndAnd,
            right: Box::new(rest),
            form: Default::default(),
        }),
    ])
}

/// Whether a chain operand is read in place rather than through a temp: a
/// plain variable or a literal, whose evaluation has no side effect.
// Cost: O(1).
fn is_inline_operand(operand: &Expr) -> bool {
    matches!(
        operand,
        Expr::Var(_) | Expr::Literal(_) | Expr::LiteralSrc(..)
    )
}

/// Expand an `Expr::ChainedCompare { operands, ops }` marker into its runtime
/// shape. Called from the compiler's `Expr::ChainedCompare` arm, which
/// immediately compiles the result — the expanded tree never re-enters any
/// AST-level walker, exactly like `whatever_curry::build_closure`.
pub fn expand(operands: &[Expr], ops: &[(TokenKind, bool)]) -> Expr {
    let links: Vec<Link<'_>> = ops
        .iter()
        .map(|(op, negated)| Link::Op(op, *negated))
        .collect();
    expand_links(operands, &links)
}

/// [`expand`] over links of either kind.
// Cost: O(n), n = nodes of the operands.
fn expand_links(operands: &[Expr], links: &[Link<'_>]) -> Expr {
    debug_assert_eq!(operands.len(), links.len() + 1);
    // Operands evaluate left to right, so a first operand that can have side
    // effects (`(@a[0] = 0) == @a[0] == 0`) runs before the middle one is
    // read. A plain variable or literal has none and stays inline, which
    // keeps container identity for `=:=`.
    let first = &operands[0];
    let identity_op = matches!(links[0], Link::Op(TokenKind::Ident(n), _) if n == "=:=" || n == "!=:=")
        || matches!(links[0], Link::Relation(Expr::Binary { op: TokenKind::Ident(n), .. }) if n == "=:=");
    if identity_op || is_inline_operand(first) {
        return build_chain_cmp_expr(operands, links, 0, first.clone());
    }
    let tmp_idx = crate::compile_session::mint();
    let tmp_name = format!("__mutsu_chain_cmp_{tmp_idx}");
    let rest = build_chain_cmp_expr(operands, links, 0, Expr::Var(tmp_name.clone()));
    Expr::desugar_block(vec![
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp_name,
            expr: first.clone(),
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
        },
        Stmt::Expr(rest),
    ])
}
