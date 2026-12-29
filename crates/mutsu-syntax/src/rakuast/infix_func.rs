//! Named, user-declared and flip-flop infixes across the RakuAST boundary.
//!
//! An infix the parser cannot fold into a `TokenKind` operator -- a word or
//! symbol the unit declares itself (`infix:<foo>`, `infix:<⊕>`), a flip-flop
//! (`ff`), or a core operator the unit overloads (`infix:<~>`, except the
//! arithmetic ones, see [`keeps_native_dispatch`]) -- is an
//! [`Expr::InfixFunc`] that calls the routine of that name at run time.
//! Measured against rakudo 2026.09 it is an ordinary application of an `Infix`:
//!
//! ```text
//! $a foo $b            ApplyInfix(left, Infix("foo"), right)
//! $a minmax $b         ApplyListInfix(Infix("minmax"), operands)   (list-assoc)
//! $a | $b | $c         ApplyListInfix(Infix("|"), operands)        (flat chain)
//! ```
//!
//! Trailing adverbs (`1 foo 3 :round`) are the `colonpairs` of an
//! `ApplyInfix`. On an `ApplyListInfix` (`$z & $y :adverb`) rakudo keeps them
//! in its private `$!adverbs`, filled by `add-colonpair`, which neither its
//! constructor form nor `visit-children` shows; mutsu keeps them in the same
//! hidden `adverbs` field ([`ADVERBS`]).
//!
//! The lowering cannot see the parser's scope, so it re-derives "this operator
//! is declared here" from the declarations it passes on the way: each statement
//! list is a scope, and an `infix:<…>` sub or `&infix:<…>` variable declared in
//! it counts for the rest of that list and for what is nested in it.

use super::lower::{
    list_field, lower_expr, named_child, positional_leaf, rakuast_node_of, unsupported,
};
use super::meta_infix::is_list_assoc;
use super::view::{
    leaf_field, node_field, plain_infix, unsupported as unsupported_expr, view_expr,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::flip_flop::is_flip_flop_name;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The hidden field holding an `ApplyListInfix`'s adverbs.
pub(super) const ADVERBS: &str = "adverbs";

/// Whether `field` is the hidden adverb list of an `ApplyListInfix`.
// Cost: O(1).
pub(super) fn is_hidden_adverbs(node: &RakuAstNode, field: &RakuAstField) -> bool {
    node.class == RakuAstClass::ApplyListInfix && field.name == Some(ADVERBS)
}

/// `$node.add-colonpair($pair)`: append an adverb to an `ApplyInfix` (its
/// `colonpairs`) or an `ApplyListInfix` (its hidden adverbs), or a colonpair
/// to a `Name`.
// Cost: O(1) amortized.
pub fn add_colonpair(node: &mut RakuAstNode, pair: Item) -> Result<(), ParseFailure> {
    let field = match node.class {
        RakuAstClass::ApplyInfix => "colonpairs",
        RakuAstClass::ApplyListInfix => ADVERBS,
        // `Name.add-colonpair($pair)` (#18976).
        RakuAstClass::Name => "colonpairs",
        _ => {
            return Err(ParseFailure::new(
                "add-colonpair is only available on RakuAST::ApplyInfix and RakuAST::ApplyListInfix",
            ));
        }
    };
    if rakuast_node_of(&pair).is_none() {
        return Err(ParseFailure::new("add-colonpair expects a RakuAST node"));
    }
    match node.fields.iter_mut().find(|f| f.name == Some(field)) {
        Some(RakuAstField {
            value: RakuAstFieldValue::List(items),
            ..
        }) => items.push(pair),
        Some(_) => return Err(ParseFailure::new("add-colonpair: malformed adverb list")),
        None => node.fields.push(RakuAstField {
            name: Some(field),
            value: RakuAstFieldValue::List(vec![pair]),
        }),
    }
    Ok(())
}

/// Whether `name` over `left` is a real infix: the parser also uses
/// `InfixFunc` as a vehicle for the class trait `also is X`, whose left is the
/// bare word `also`; a user `infix:<is>` (`1 is 2`, #22962) is a real one. A
/// `__` prefix is a legal user operator name (`infix:<__>`), not a parser helper.
// Cost: O(1).
fn is_operator_name(name: &str, left: &Expr) -> bool {
    !name.is_empty() && !(name == "is" && matches!(left, Expr::BareWord(w) if w == "also"))
}

/// Whether `[NAME]` is read as a reduction with a flip-flop: not one whose
/// name starts with a `^`.
// Cost: O(1).
pub fn is_reducible_flip_flop(name: &str) -> bool {
    is_flip_flop_name(name) && !name.starts_with('^')
}

/// The node of the infix `name` in a place that takes any operator.
// Cost: O(|name|).
pub(super) fn infix_node(name: &str) -> RakuAstNode {
    if !is_flip_flop_name(name) {
        return plain_infix(name);
    }
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::FlipFlop,
        fields: vec![leaf_field(None, Item::str(name.to_string()))],
    }
}

/// Whether `expr` is the trailing colonpair adverb `attach_trailing_adverbs`
/// appends to an operator's operands.
fn is_adverb(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Binary { left, op, .. }
            if *op == crate::token_kind::TokenKind::FatArrow
                && matches!(&**left, Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Str(_)))
    )
}

/// An [`Expr::InfixFunc`] as its `ApplyInfix` / `ApplyListInfix`.
// Cost: O(n), n = nodes of the operands.
pub(super) fn view_node(
    names: &NameScope,
    name: &str,
    left: &Expr,
    right: &[Expr],
    modifier: &Option<String>,
    whole: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    if modifier.is_some() || !is_operator_name(name, left) || right.is_empty() {
        return Err(unsupported_expr(&format!("{whole:?}")));
    }
    // `1 foo 3 :round`: the trailing adverbs `attach_trailing_adverbs`
    // appended are the application's `colonpairs`.
    let operand_count = right.len()
        - right
            .iter()
            .skip(1)
            .rev()
            .take_while(|e| is_adverb(e))
            .count();
    let (right, adverbs) = right.split_at(operand_count);
    if right.iter().skip(1).any(is_adverb) {
        return Err(unsupported_expr(&format!("{whole:?}")));
    }
    let infix = infix_node(name);
    if right.len() == 1 && !is_list_assoc(name) {
        let mut fields = vec![
            node_field(Some("left"), view_expr(names, left)?),
            node_field(Some("infix"), infix),
            node_field(Some("right"), view_expr(names, &right[0])?),
        ];
        if !adverbs.is_empty() {
            let mut colonpairs = Vec::with_capacity(adverbs.len());
            for adverb in adverbs {
                colonpairs.push(Item::rakuast(Box::new(view_expr(names, adverb)?)));
            }
            fields.push(RakuAstField {
                name: Some("colonpairs"),
                value: RakuAstFieldValue::List(colonpairs),
            });
        }
        return Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyInfix,
            fields,
        });
    }
    // List-associative: the left spine of the same operator is one operand
    // list, and a multi-operand node (`a op b op c`) already is.
    let mut operands: Vec<&Expr> = Vec::new();
    let mut current = left;
    let mut spine: Vec<&Expr> = right.iter().collect();
    while let Expr::InfixFunc {
        name: inner,
        left: inner_left,
        right: inner_right,
        modifier: None,
    } = current
        && inner == name
        && !inner_right.iter().any(is_adverb)
    {
        for r in inner_right.iter().rev() {
            spine.insert(0, r);
        }
        current = inner_left;
    }
    operands.push(current);
    operands.extend(spine);
    let mut nodes = Vec::with_capacity(operands.len());
    for operand in operands {
        nodes.push(Item::rakuast(Box::new(view_expr(names, operand)?)));
    }
    let mut node = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyListInfix,
        fields: vec![
            node_field(Some("infix"), infix),
            RakuAstField {
                name: Some("operands"),
                value: RakuAstFieldValue::List(nodes),
            },
        ],
    };
    for adverb in adverbs {
        add_colonpair(
            &mut node,
            Item::rakuast(Box::new(view_expr(names, adverb)?)),
        )?;
    }
    Ok(node)
}

/// The spelling of an `Infix` node.
fn infix_name(infix: &RakuAstNode) -> Option<String> {
    if !matches!(infix.class, RakuAstClass::Infix | RakuAstClass::FlipFlop) {
        return None;
    }
    let leaf = positional_leaf(infix).ok()?;
    match leaf.view() {
        ItemView::Str(s) => Some(s.to_string()),
        _ => None,
    }
}

/// The operators whose parser layer builds a `Binary` even when the unit
/// declares `infix:<op>`: measured by declaring each core operator and
/// reading `--dump-ast` back (`+ - * / % %% ** <=> div mod gcd lcm`, the
/// integer bitwise `+& +| +^`, string bitwise `~& ~| ~^`, and the
/// three-way comparisons `cmp` and `leg`).
// Cost: O(1).
fn keeps_native_dispatch(name: &str) -> bool {
    matches!(
        name,
        "+" | "-"
            | "*"
            | "/"
            | "%"
            | "%%"
            | "**"
            | "div"
            | "mod"
            | "gcd"
            | "lcm"
            | "cmp"
            | "leg"
            | "+&"
            | "+|"
            | "+^"
            | "~&"
            | "~|"
            | "~^"
    )
}

/// Start a statement list: operators declared in it are visible to the rest of
/// it and to what it contains, as in the parser.
// Cost: O(1).
pub(super) fn enter_scope(names: &NameScope) -> crate::scope::ListScope<'_> {
    crate::scope::ListScope::enter(names, crate::scope::ListStack::Operators)
}

/// Record the `infix:<…>` the statement `stmt` declares, if it declares one.
// Cost: O(1).
pub(super) fn note_declaration(names: &NameScope, stmt: &RakuAstNode) {
    if let Some(name) = declared_operator(stmt) {
        names.note_in_list(crate::scope::ListStack::Operators, name);
    }
}

/// The `infix:<…>` routine the statement `stmt` declares, if it declares one,
/// spelled with angle brackets: `sub infix:«>»` names the same routine as
/// `infix:<>>` (#20165).
// Cost: O(1).
pub(super) fn declared_operator(stmt: &RakuAstNode) -> Option<String> {
    let target = if stmt.class == RakuAstClass::StatementExpression {
        named_child(stmt, "expression").ok()?
    } else {
        stmt
    };
    let name = super::declared_routines::declared_by(target)?;
    let name = match name
        .strip_prefix("infix:«")
        .and_then(|op| op.strip_suffix('»'))
    {
        Some(op) => format!("infix:<{op}>"),
        None => name,
    };
    (name.starts_with("infix:<") && name.ends_with('>')).then_some(name)
}

/// Whether an enclosing scope, or the scope that runs the `EVAL`, declares
/// the operator `name` (`infix:<name>`).
// Cost: O(s), s = open scopes.
fn is_declared(names: &NameScope, name: &str) -> bool {
    let routine = format!("infix:<{name}>");
    names.in_open_list(crate::scope::ListStack::Operators, &routine)
        || super::bareword::caller_declares_operator(names, &routine)
        || crate::parser::lowering_imported_routine(&routine)
}

/// An infix application the parser makes an [`Expr::InfixFunc`] of, or `None`
/// when `node` lowers as a plain `Expr::Binary` (or is not an infix at all).
// Cost: O(n), n = nodes of the operands.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Option<Result<Expr, ParseFailure>> {
    match node.class {
        RakuAstClass::ApplyInfix | RakuAstClass::ApplyListInfix => {}
        _ => return None,
    }
    let infix = named_child(node, "infix").ok()?;
    let name = infix_name(infix)?;
    if name == "," {
        return None;
    }
    // The arithmetic and bitwise layers of the parser keep a `Binary` when the
    // unit overloads their operator (the overload is a dispatch candidate of the
    // native operator, ADR-0071); every other layer rewrites an overloaded
    // operator into an `InfixFunc` call. A flip-flop is syntax, not a routine.
    // An application with adverbs (`1 foo 3 :round`) calls the routine,
    // whatever its operator: the native layers take no named arguments.
    let adverbs = if node.class == RakuAstClass::ApplyInfix {
        list_field(node, "colonpairs").unwrap_or_default()
    } else {
        list_field(node, ADVERBS).unwrap_or_default()
    };
    if !adverbs.is_empty() {
        if !is_declared(names, &name)
            && let Some(refused) = crate::parser::refusal_of_call(&name)
        {
            return Some(Err(refused));
        }
        // The adverbs go to the outermost call, as the parser attaches them. A
        // core operator is called too: it declares no named parameter, so the
        // call is rejected at run time exactly as on the ordinary frontend.
        return Some(fold(names, node, name).and_then(|mut call| {
            if let Expr::InfixFunc { right, .. } = &mut call {
                for adverb in adverbs {
                    let child = rakuast_node_of(adverb).ok_or_else(|| unsupported(node))?;
                    right.push(lower_expr(names, child)?);
                }
            }
            Ok(call)
        }));
    }
    // A chain of comparisons keeps the parser's `ChainedCompare`, which asks
    // the declared candidates pair by pair.
    if node.class == RakuAstClass::ApplyInfix && super::chain::is_chain(node) {
        return None;
    }
    let overloaded = is_declared(names, &name) && !keeps_native_dispatch(&name);
    if !is_flip_flop_name(&name) && !overloaded && !is_imported_list_chain(node, &name) {
        return None;
    }
    Some(fold(names, node, name))
}

/// A list-associative chain (`1 op 2 op 3`) of a word the lowering cannot
/// resolve to a core operator: an infix a `use` in the tree imports, which the
/// scopes above never saw. The routine takes the whole chain
/// ([`Expr::InfixFunc`]); folding it left would call it pairwise. `min`, `max`,
/// `xor` and the set operators are core list infixes the parser keeps as
/// `Binary` nodes.
// Cost: O(n), n = operands.
fn is_imported_list_chain(node: &RakuAstNode, name: &str) -> bool {
    node.class == RakuAstClass::ApplyListInfix
        && !matches!(name, "min" | "max" | "xor")
        && super::compound::set::set_op_from_spelling(name).is_none()
        && matches!(
            crate::op_names::op_name_to_token_kind(name),
            Some(crate::token_kind::TokenKind::Ident(_))
        )
        && list_field(node, "operands").is_ok_and(|operands| operands.len() > 2)
}

fn fold(names: &NameScope, node: &RakuAstNode, name: String) -> Result<Expr, ParseFailure> {
    let call = |left: Expr, right: Vec<Expr>| Expr::InfixFunc {
        name: name.clone(),
        left: Box::new(left),
        right,
        modifier: None,
    };
    if node.class == RakuAstClass::ApplyInfix {
        let left = lower_expr(names, named_child(node, "left")?)?;
        let right = lower_expr(names, named_child(node, "right")?)?;
        return Ok(call(left, vec![right]));
    }
    let mut operands = Vec::new();
    for v in list_field(node, "operands")? {
        let Some(child) = rakuast_node_of(v) else {
            return Err(unsupported(node));
        };
        operands.push(lower_expr(names, child)?);
    }
    let mut items = operands.into_iter();
    let first = items.next().ok_or_else(|| unsupported(node))?;
    let rest: Vec<Expr> = items.collect();
    if rest.is_empty() {
        return Err(unsupported(node));
    }
    Ok(call(first, rest))
}
