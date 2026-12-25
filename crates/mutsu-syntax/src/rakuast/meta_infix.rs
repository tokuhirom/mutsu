//! The `Z` / `X` / `R` metaoperators across the RakuAST boundary.
//!
//! Measured against rakudo 2026.09:
//!
//! ```text
//! @a Z @b       ApplyListInfix(Infix("Z"), operands => (@a, @b))
//! @a Z+ @b      ApplyListInfix(MetaInfix::Zip(Infix("+")), operands => (…))
//! @a X~ @b      ApplyListInfix(MetaInfix::Cross(Infix("~")), operands => (…))
//! @a R- @b      ApplyInfix(left, MetaInfix::Reverse(Infix("-")), right)
//! @a R, @b      ApplyListInfix(MetaInfix::Reverse(Infix(",")), operands => (…))
//! ```
//!
//! `Z` and `X` are list-associative, so a chain of the same operator is one
//! flat operand list; `R` is a list application only over a list-associative
//! base operator (`,`, `min`, `(|)`, ...). mutsu keeps every one of them as a
//! left-nested [`Expr::MetaOp`], so the view flattens the chain and the
//! lowering folds the operands back.

use super::lower::{
    list_field, lower_expr, named_child, positional_leaf, rakuast_node_of, unsupported,
};
use super::view::{node_field, plain_infix, unsupported as unsupported_expr, view_expr};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// Whether the base operator `op` is list-associative, which makes a reversed
/// application of it an `ApplyListInfix` (measured: `,` `min` `max` `minmax`
/// `andthen` `orelse` `notandthen` `|` `&` `^` `^^` `xor` `...` and the set
/// operators; `and`, `or`, `//`, `~` and the like are ordinary infixes).
// Cost: O(1).
pub(super) fn is_list_assoc(op: &str) -> bool {
    matches!(
        op,
        "," | "min"
            | "max"
            | "minmax"
            | "andthen"
            | "orelse"
            | "notandthen"
            | "|"
            | "&"
            | "^"
            | "^^"
            | "xor"
            | "..."
            | "...^"
            | "\u{2026}"
            | "\u{2026}^"
            | "(|)"
            | "(&)"
            | "(-)"
            | "(^)"
            | "(+)"
            | "(.)"
            | "\u{222a}"
            | "\u{2229}"
            | "\u{2216}"
            | "\u{2296}"
            | "\u{228e}"
            | "\u{228d}"
    )
}

fn meta_class(meta: &str) -> Option<RakuAstClass> {
    match meta {
        "Z" => Some(RakuAstClass::MetaInfixZip),
        "X" => Some(RakuAstClass::MetaInfixCross),
        "R" => Some(RakuAstClass::MetaInfixReverse),
        "!" => Some(RakuAstClass::MetaInfixNegate),
        _ => None,
    }
}

/// The metaoperator spelling (`Z`, `X`, `R`) of a `MetaInfix::*` class.
fn meta_of(class: RakuAstClass) -> Option<&'static str> {
    match class {
        RakuAstClass::MetaInfixZip => Some("Z"),
        RakuAstClass::MetaInfixCross => Some("X"),
        RakuAstClass::MetaInfixReverse => Some("R"),
        RakuAstClass::MetaInfixNegate => Some("!"),
        _ => None,
    }
}

/// The metaoperator letter `op` starts with and the operator under it (`!` over
/// `==` for the `!==` of `R!==`, `X` over `==` for `RX==`), or `None` when `op`
/// is an infix of its own (`!=`, `Z`, a user's `Xyz`).
// Cost: O(k), k = length of `op`.
pub(super) fn nested_meta(op: &str) -> Option<(&'static str, &str)> {
    if crate::core_infix_names::rakudo_declares_infix(op) {
        return None;
    }
    let meta = ["R", "X", "Z", "!"]
        .into_iter()
        .find(|meta| op.starts_with(meta))?;
    let base = &op[1..];
    (crate::core_infix_names::rakudo_declares_infix(base) || nested_meta(base).is_some())
        .then_some((meta, base))
}

/// The infix node of `op`, a metaoperator application inside another included.
// Cost: O(k), k = length of `op`.
pub(super) fn spelled_infix(op: &str) -> RakuAstNode {
    if let Some(routine) = super::function_meta::routine_infix(op) {
        return spelled_routine_infix(routine);
    }
    match nested_meta(op).and_then(|(meta, base)| Some((meta_class(meta)?, base))) {
        Some((class, base)) => RakuAstNode {
            origin: Default::default(),
            class,
            fields: vec![node_field(None, spelled_infix(base))],
        },
        None => plain_infix(op),
    }
}

/// The infix node of a routine under metaoperators: `R[&op]`, or `R[&op]=` as
/// `Reverse(Assign(FunctionInfix))`.
// Cost: O(k), k = length of the operator.
fn spelled_routine_infix(routine: super::function_meta::RoutineInfix<'_>) -> RakuAstNode {
    let mut infix = super::function_meta::infix_node(routine.name);
    if routine.assigns {
        infix = wrapped(RakuAstClass::MetaInfixAssign, infix);
    }
    routine
        .metas
        .chars()
        .rev()
        .filter_map(|meta| meta_class(meta.encode_utf8(&mut [0; 4])))
        .fold(infix, |infix, class| wrapped(class, infix))
}

/// The infix node of a link of a comparison chain: `<`, or the `R<` that
/// [`crate::chain_compare`] keeps under its spelling.
// Cost: O(k), k = length of the operator.
pub(super) fn link_infix(op: &crate::token_kind::TokenKind) -> RakuAstNode {
    match op {
        crate::token_kind::TokenKind::Ident(name)
            if crate::chain_compare::reversed_link(op).is_some() =>
        {
            spelled_infix(name)
        }
        _ => super::view::operator_node(RakuAstClass::Infix, op),
    }
}

/// The operands `expr` chains: the left spine of same-operator metaoperator
/// applications, then the right operand of each.
// Cost: O(n), n = operands of the chain.
fn chain_operands<'a>(expr: &'a Expr, meta: &str, op: &str) -> Vec<&'a Expr> {
    let mut operands = Vec::new();
    let mut current = expr;
    loop {
        match current {
            Expr::MetaOp {
                meta: m,
                op: o,
                left,
                right,
            } if m == meta && o == op => {
                operands.push(&**right);
                current = left;
            }
            _ => {
                operands.push(current);
                break;
            }
        }
    }
    operands.reverse();
    operands
}

/// The base operator of a meta-assignment `op` (`+` of `X+=`): the parser spells
/// `@a X+= @b` as a [`Expr::MetaOp`] whose `op` keeps the trailing `=`. An
/// operator that itself ends in `=` (`==`, `<=`, `>=`, `!=`, `===`, `=:=`, `=~=`)
/// is not one.
// Cost: O(1).
fn assign_base(op: &str) -> Option<&str> {
    const COMPARISONS: [&str; 7] = ["==", "<=", ">=", "!=", "===", "=:=", "=~="];
    // `R!==`, `RX==`: a metaoperator over the comparison is no assignment.
    if COMPARISONS.contains(&op)
        || COMPARISONS.contains(&op.trim_start_matches(['R', 'X', 'Z', '!']))
    {
        return None;
    }
    op.strip_suffix('=').filter(|base| !base.is_empty())
}

/// The infix node of the base operator of an assignment: `+`, or `[+]` as a
/// `BracketedInfix`.
// Cost: O(k), k = length of `base`.
fn spelled_base(base: &str) -> RakuAstNode {
    if let Some(name) = base.strip_prefix('&')
        && super::function_meta::routine_infix(base).is_some()
    {
        return super::function_meta::infix_node(name);
    }
    match base.strip_prefix('[').and_then(|b| b.strip_suffix(']')) {
        Some(inner) if !inner.is_empty() => {
            wrapped(RakuAstClass::BracketedInfix, spelled_base(inner.trim()))
        }
        _ => spelled_infix(base),
    }
}

fn wrapped(class: RakuAstClass, inner: RakuAstNode) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class,
        fields: vec![node_field(None, inner)],
    }
}

/// The `Assignment.new(:item)` under a metaoperator over `=`.
// Cost: O(1).
fn item_assignment() -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Assignment,
        fields: vec![RakuAstField {
            name: None,
            value: RakuAstFieldValue::Adverb("item"),
        }],
    }
}

/// The infix node of the `op` of `XR-=`, an assignment under one or more `R`s:
/// `MetaInfix::Reverse(MetaInfix::Assign(Infix("-")))`, or over an `Assignment`
/// for `XR=`. `None` for any other `op`.
// Cost: O(k), k = length of `op`.
fn reversed_assign_infix(op: &str) -> Option<RakuAstNode> {
    let assign = op.trim_start_matches('R');
    let reversals = op.len() - assign.len();
    if reversals == 0 {
        return None;
    }
    let mut infix = if assign == "=" {
        item_assignment()
    } else {
        wrapped(
            RakuAstClass::MetaInfixAssign,
            spelled_base(assign_base(assign)?),
        )
    };
    for _ in 0..reversals {
        infix = wrapped(RakuAstClass::MetaInfixReverse, infix);
    }
    Some(infix)
}

/// `@a X+= @b` -> `ApplyInfix(left, MetaInfix::Assign(MetaInfix::Cross(Infix("+"))), right)`.
// Cost: O(n), n = nodes of the operands.
fn view_assign(
    names: &NameScope,
    meta: &str,
    base: &str,
    left: &Expr,
    right: &Expr,
    whole: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    let class = match meta {
        "X" | "Z" => meta_class(meta).ok_or_else(|| unsupported_expr(&format!("{whole:?}")))?,
        _ => return Err(unsupported_expr(&format!("{whole:?}"))),
    };
    let inner = RakuAstNode {
        origin: Default::default(),
        class,
        fields: vec![node_field(None, spelled_base(base))],
    };
    let assign = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::MetaInfixAssign,
        fields: vec![node_field(None, inner)],
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyInfix,
        fields: vec![
            node_field(Some("left"), view_expr(names, left)?),
            node_field(Some("infix"), assign),
            node_field(Some("right"), view_expr(names, right)?),
        ],
    })
}

/// `left !OP right`, which the parser reads as the negation of `left OP right`.
// Cost: O(n), n = nodes of the operands.
pub(super) fn view_negated(names: &NameScope, expr: &Expr) -> Result<RakuAstNode, ParseFailure> {
    if let Expr::Unary {
        op: crate::token_kind::TokenKind::Bang,
        expr: relation,
        word: false,
    } = expr
        && let Expr::Binary {
            left, op, right, ..
        } = relation.as_ref()
    {
        let op = crate::op_names::token_kind_to_op_name(op);
        return view_node(names, "!", &op, left, right, expr);
    }
    Err(super::view::unsupported(
        "negated infix spelling without a negated binary operator",
    ))
}

/// An [`Expr::MetaOp`] as its `ApplyListInfix` / `ApplyInfix`.
// Cost: O(n), n = nodes of the operands.
pub(super) fn view_node(
    names: &NameScope,
    meta: &str,
    op: &str,
    left: &Expr,
    right: &Expr,
    whole: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    if let Some(list) = super::sequence_meta::view_sequential_comma(names, whole) {
        return list;
    }
    if let Some(node) = super::meta_routine_term::view_node(names, meta, op, left, right, whole) {
        return node;
    }
    let Some(class) = meta_class(meta) else {
        return Err(unsupported_expr(&format!("{whole:?}")));
    };
    let reversed_assign = matches!(meta, "X" | "Z")
        .then(|| reversed_assign_infix(op))
        .flatten();
    // `RX=` / `RZ=`: `R` over the list assignment, not an assignment itself.
    let reversed_list = meta == "R" && matches!(op, "X=" | "Z=");
    if reversed_assign.is_none()
        && !reversed_list
        && !(meta == "R" && super::function_meta::routine_infix(op).is_some())
        && let Some(base) = assign_base(op)
    {
        return view_assign(names, meta, base, left, right, whole);
    }
    let infix = if let Some(reversed) = reversed_assign {
        wrapped(class, reversed)
    } else if op.is_empty() {
        // The bare `Z` / `X` operator.
        if meta == "R" {
            return Err(unsupported_expr(&format!("{whole:?}")));
        }
        plain_infix(meta)
    } else if reversed_list {
        let list = meta_class(&op[..1]).ok_or_else(|| unsupported_expr(&format!("{whole:?}")))?;
        wrapped(class, wrapped(list, item_assignment()))
    } else {
        RakuAstNode {
            origin: Default::default(),
            class,
            fields: vec![node_field(None, spelled_infix(op))],
        }
    };
    let list = matches!(meta, "X" | "Z")
        || reversed_list
        || (meta == "R" && (is_list_assoc(op) || nested_meta(op).is_some_and(|(m, _)| m != "!")));
    if !list {
        return Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyInfix,
            fields: vec![
                node_field(Some("left"), view_expr(names, left)?),
                node_field(Some("infix"), infix),
                node_field(Some("right"), view_expr(names, right)?),
            ],
        });
    }
    let mut operands = chain_operands(left, meta, op);
    operands.push(right);
    let mut nodes = Vec::with_capacity(operands.len());
    for operand in operands {
        nodes.push(Item::rakuast(Box::new(view_expr(names, operand)?)));
    }
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyListInfix,
        fields: vec![
            node_field(Some("infix"), infix),
            RakuAstField {
                name: Some("operands"),
                value: RakuAstFieldValue::List(nodes),
            },
        ],
    })
}

/// A bracketed compound assignment whose parser execution form erased the
/// bracket pairs. `depth` is the number of pairs inside `MetaInfix::Assign`.
// Cost: O(n + d), n = operand nodes, d = bracket depth (bounded at 128).
pub(super) fn view_bracketed_assignment(
    names: &NameScope,
    expr: &Expr,
    depth: usize,
) -> Result<RakuAstNode, ParseFailure> {
    if depth == 0 || depth > 128 {
        return Err(unsupported_expr(
            "a bracketed infix nested beyond 128 levels",
        ));
    }
    let (target, meta, op, rhs) = match expr {
        Expr::AssignExpr { expr, .. } => match expr.as_ref() {
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } => (left.as_ref(), meta.as_str(), op.as_str(), right.as_ref()),
            _ => {
                return Err(unsupported_expr(
                    "bracketed assignment without a metaoperator",
                ));
            }
        },
        Expr::MetaOp {
            meta,
            op,
            left,
            right,
        } => (left.as_ref(), meta.as_str(), op.as_str(), right.as_ref()),
        _ => {
            return Err(unsupported_expr(
                "bracketed assignment without its source form",
            ));
        }
    };
    let mut inner = plain_infix(op);
    if meta != "reduce" {
        inner = RakuAstNode {
            origin: Default::default(),
            class: meta_class(meta)
                .ok_or_else(|| unsupported_expr("unknown bracketed metaoperator"))?,
            fields: vec![node_field(None, inner)],
        };
    }
    for _ in 0..depth {
        inner = RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::BracketedInfix,
            fields: vec![node_field(None, inner)],
        };
    }
    let assign = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::MetaInfixAssign,
        fields: vec![node_field(None, inner)],
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyInfix,
        fields: vec![
            node_field(Some("left"), view_expr(names, target)?),
            node_field(Some("infix"), assign),
            node_field(Some("right"), view_expr(names, rhs)?),
        ],
    })
}

/// The operator the `infix` node under a metaoperator spells: `+`, `R-`,
/// `[+]`, `R-=`.
// Cost: O(k), k = nested infix nodes.
fn base_spelling(names: &NameScope, infix: &RakuAstNode) -> Result<String, ParseFailure> {
    let child = || {
        super::lower::named_child_or_positional(infix).and_then(|inner| base_spelling(names, inner))
    };
    if let Some(meta) = meta_of(infix.class) {
        return Ok(format!("{meta}{}", child()?));
    }
    match infix.class {
        RakuAstClass::Infix => {
            let leaf = positional_leaf(infix)?;
            let ItemView::Str(op) = leaf.view() else {
                return Err(unsupported(infix));
            };
            Ok(op.to_string())
        }
        RakuAstClass::BracketedInfix => Ok(format!("[{}]", child()?)),
        RakuAstClass::MetaInfixAssign => Ok(format!("{}=", child()?)),
        RakuAstClass::FunctionInfix => {
            let leaf = positional_leaf(infix)?;
            let ItemView::RakuAst(routine) = leaf.view() else {
                return Err(unsupported(infix));
            };
            match lower_expr(names, routine)? {
                Expr::CodeVar(name) => Ok(format!("&{name}")),
                _ => Err(unsupported(infix)),
            }
        }
        RakuAstClass::Assignment => Ok("=".to_string()),
        _ => Err(unsupported(infix)),
    }
}

/// The `(meta, op)` an `infix` node of a metaoperator application spells, or
/// `None` for an ordinary infix.
// Cost: O(1).
fn spelling(
    names: &NameScope,
    infix: &RakuAstNode,
) -> Result<Option<(&'static str, String)>, ParseFailure> {
    if let Some(meta) = meta_of(infix.class) {
        let base = super::lower::named_child_or_positional(infix)?;
        return Ok(Some((meta, base_spelling(names, base)?)));
    }
    if infix.class == RakuAstClass::Infix {
        let leaf = positional_leaf(infix)?;
        if let ItemView::Str(op) = leaf.view() {
            match op.to_string().as_str() {
                "Z" => return Ok(Some(("Z", String::new()))),
                "X" => return Ok(Some(("X", String::new()))),
                _ => {}
            }
        }
    }
    Ok(None)
}

/// `X=` / `Z=` inside any number of brackets: the metaoperator and its depth
/// when `infix` applies `MetaInfix::Cross` / `Zip` over an `Assignment`.
// Cost: O(d), d = bracket depth.
pub(super) fn eq_meta_assignment(
    infix: &RakuAstNode,
) -> Option<(crate::ast::parsed::BracketedMeta, u8)> {
    let mut depth = 0u8;
    let mut infix = infix;
    while infix.class == RakuAstClass::BracketedInfix {
        infix = super::lower::named_child_or_positional(infix).ok()?;
        depth = depth.checked_add(1)?;
    }
    let kind = match infix.class {
        RakuAstClass::MetaInfixCross => crate::ast::parsed::BracketedMeta::Cross,
        RakuAstClass::MetaInfixZip => crate::ast::parsed::BracketedMeta::Zip,
        _ => return None,
    };
    super::lower::named_child_or_positional(infix)
        .is_ok_and(|child| child.class == RakuAstClass::Assignment)
        .then_some((kind, depth))
}

/// The two-operand `ApplyListInfix` of [`eq_meta_assignment`] through the
/// parser's one lowering of the compound-assignment family.
// Cost: O(n), n = nodes of the operands.
fn lower_eq_meta_assignment(
    names: &NameScope,
    node: &RakuAstNode,
    kind: crate::ast::parsed::BracketedMeta,
    depth: u8,
) -> Result<Expr, ParseFailure> {
    let operands = list_field(node, "operands")?;
    if operands.len() != 2 {
        return Err(unsupported(node));
    }
    let target = rakuast_node_of(&operands[0]).ok_or_else(|| unsupported(node))?;
    let source = rakuast_node_of(&operands[1]).ok_or_else(|| unsupported(node))?;
    super::compound::lower::lower_compound_expression(crate::ast::parsed::CompoundAssign {
        target: lower_expr(names, target)?,
        op: "=".to_string(),
        meta: crate::ast::parsed::CompoundMeta::BracketedMeta(kind, depth),
        source: lower_expr(names, source)?,
    })
    .map_err(super::compound::runtime_error)
}

/// A metaoperator application node as the parser's [`Expr::MetaOp`] chain, or
/// `None` when `node` is not one.
// Cost: O(n), n = nodes of the operands.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Option<Result<Expr, ParseFailure>> {
    match node.class {
        RakuAstClass::ApplyListInfix | RakuAstClass::ApplyInfix => {}
        _ => return None,
    }
    if let Some(applied) = super::meta_routine_term::lower(names, node) {
        return Some(applied);
    }
    let infix = named_child(node, "infix").ok()?;
    if node.class == RakuAstClass::ApplyListInfix
        && let Some((kind, depth)) = eq_meta_assignment(infix)
    {
        return Some(lower_eq_meta_assignment(names, node, kind, depth));
    }
    if infix.class == RakuAstClass::MetaInfixAssign && node.class == RakuAstClass::ApplyInfix {
        return lower_assign(names, node, infix);
    }
    let (meta, op) = match spelling(names, infix) {
        Ok(Some(found)) => found,
        Ok(None) => return None,
        Err(e) => return Some(Err(e)),
    };
    Some(fold(names, node, meta, op))
}

/// `ApplyInfix(left, MetaInfix::Assign(MetaInfix::Cross|Zip(Infix(OP))), right)`
/// as the parser's `MetaOp` over `OP=`, or `None` for a plain `OP=`.
// Cost: O(n), n = nodes of the operands.
fn lower_assign(
    names: &NameScope,
    node: &RakuAstNode,
    assign: &RakuAstNode,
) -> Option<Result<Expr, ParseFailure>> {
    let inner = super::lower::named_child_or_positional(assign).ok()?;
    let meta = meta_of(inner.class).filter(|m| *m != "R")?;
    Some((|| {
        let (_, base) = spelling(names, inner)?.ok_or_else(|| unsupported(node))?;
        Ok(Expr::MetaOp {
            meta: meta.to_string(),
            op: format!("{base}="),
            left: Box::new(lower_expr(names, named_child(node, "left")?)?),
            right: Box::new(lower_expr(names, named_child(node, "right")?)?),
        })
    })())
}

fn fold(
    names: &NameScope,
    node: &RakuAstNode,
    meta: &str,
    op: String,
) -> Result<Expr, ParseFailure> {
    let operands = if node.class == RakuAstClass::ApplyInfix {
        vec![
            lower_expr(names, named_child(node, "left")?)?,
            lower_expr(names, named_child(node, "right")?)?,
        ]
    } else {
        let mut items = Vec::new();
        for v in list_field(node, "operands")? {
            let Some(child) = rakuast_node_of(v) else {
                return Err(unsupported(node));
            };
            items.push(lower_expr(names, child)?);
        }
        items
    };
    let mut items = operands.into_iter();
    let (Some(first), Some(second)) = (items.next(), items.next()) else {
        return Err(unsupported(node));
    };
    // The parser spells a negated comparison as `!(left OP right)` (so
    // `!=:=` sees the operand expressions themselves, which a `MetaOp` call
    // would pass as plain values: `$list[0] !=:= $x` compared the element's
    // value, and a priming `*` is found by the same walk as for the plain op).
    if meta == "!"
        && items.as_slice().is_empty()
        && let Some(token) = crate::op_names::op_name_to_token_kind(&op)
    {
        let mut link = Expr::Unary {
            op: crate::token_kind::TokenKind::Bang,
            expr: Box::new(Expr::Binary {
                left: Box::new(first),
                op: token,
                right: Box::new(second),
                form: Default::default(),
            }),
            word: false,
        };
        crate::chain_compare::set_relations::mark_negated_link(&mut link);
        return Ok(link);
    }
    let mut acc = Expr::MetaOp {
        meta: meta.to_string(),
        op: op.clone(),
        left: Box::new(first),
        right: Box::new(second),
    };
    for right in items {
        acc = Expr::MetaOp {
            meta: meta.to_string(),
            op: op.clone(),
            left: Box::new(acc),
            right: Box::new(right),
        };
    }
    // A standalone `*` operand of `X` / `Z` makes the whole a WhateverCode. The
    // lowered leaf of such a priming `*` is `WhateverArg`; a `*` that is a value
    // (`1 xx *`, the extender of a list operand) is not one.
    if matches!(meta, "X" | "Z") && primes(&acc) {
        return Ok(Expr::curry(acc));
    }
    Ok(acc)
}

/// Whether a (possibly chained) `X` / `Z` metaoperator has a priming `*` as an
/// operand.
// Cost: O(n), n = operands of the chain.
fn primes(expr: &Expr) -> bool {
    let mut pending = vec![expr];
    while let Some(operand) = pending.pop() {
        match operand {
            Expr::WhateverArg => return true,
            Expr::MetaOp {
                meta, left, right, ..
            } if meta == "X" || meta == "Z" => {
                pending.push(left);
                pending.push(right);
            }
            _ => {}
        }
    }
    false
}
