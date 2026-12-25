//! Subscript adverbs across the RakuAST boundary.
//!
//! Measured against rakudo 2026.09, an adverb on a subscript is a colonpair
//! of the postcircumfix itself, in source order:
//!
//! ```text
//! @a[0]:!exists     Postcircumfix::ArrayIndex(index => …,
//!                       colonpairs => (ColonPair::False("exists"),))
//! %h{"x"}:delete:v  Postcircumfix::HashIndex(index => …,
//!                       colonpairs => (ColonPair::True("delete"), ColonPair::True("v")))
//! @a[0]:exists(0)   … colonpairs => (ColonPair::Value(key => "exists",
//!                       value => Circumfix::Parentheses(…)))
//! ```
//!
//! The parser keeps the colonpairs as written (`ParsedExpr::SubscriptAdverbs`);
//! [`postcircumfix_node`] is their view and [`lower`] the one lowering, which expands them
//! into the shapes the compiler executes (`ast::subscript_adverb::expand`).

use super::lower::{list_field, lower_expr, unsupported};
use super::view::{
    angle_key_text, angle_subscript_node, leaf_field, splat_dimensions, subscript_dims_node,
    unsupported as view_unsupported, view_expr,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::subscript_adverb;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

mod clash;
mod hyperslice;

/// `%h{**}:k`: the hash hyperslice the parser keeps as `Expr::HyperSlice`.
// Cost: O(n), n = nodes under the target.
pub(super) fn view_hyper_slice(
    names: &NameScope,
    expr: &Expr,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    let Expr::HyperSlice { target, adverb } = expr else {
        return None;
    };
    let pair = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ColonPairTrue,
        fields: vec![leaf_field(
            None,
            Item::str(hyperslice::name(*adverb).to_string()),
        )],
    };
    Some(subscript_dims_node(
        names,
        target,
        &[Expr::HyperWhatever],
        false,
        None,
        vec![Item::rakuast(Box::new(pair))],
    ))
}

/// The postcircumfix node of `subscript` carrying the colonpairs `pairs`, as
/// the parser kept them (`ParsedExpr::SubscriptAdverbs`).
// Cost: O(n), n = nodes under the subscript and its adverbs.
pub(super) fn postcircumfix_node(
    names: &NameScope,
    subscript: &Expr,
    pairs: &[Expr],
) -> Result<RakuAstNode, ParseFailure> {
    let colonpairs = pairs
        .iter()
        .map(|pair| view_expr(names, pair).map(|node| Item::rakuast(Box::new(node))))
        .collect::<Result<Vec<_>, _>>()?;
    match subscript {
        Expr::Index {
            target,
            index,
            is_positional: false,
            spelling: crate::ast::IndexSpelling::Angle,
        } if angle_key_text(index).is_some() => {
            angle_subscript_node(names, target, index, None, colonpairs)
        }
        Expr::Index {
            target,
            index,
            is_positional,
            ..
        } => {
            // The parser writes `[]:adverb` with a literal Whatever index;
            // a written `[*]:adverb` is `Expr::Whatever`. Rakudo keeps the
            // former as an empty SemiList, though both execute as a slice.
            let dims = if matches!(index.as_ref(), Expr::Literal(value) if matches!(value.view(), crate::ast::LitView::Whatever))
            {
                &[][..]
            } else {
                std::slice::from_ref(index.as_ref())
            };
            subscript_dims_node(names, target, dims, *is_positional, None, colonpairs)
        }
        Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        } => subscript_dims_node(
            names,
            target,
            &splat_dimensions(dimensions),
            *is_positional,
            None,
            colonpairs,
        ),
        _ => Err(view_unsupported("subscript adverb source form")),
    }
}

/// A subscript (`Expr::Index` / `Expr::MultiDimIndex`) carrying the colonpairs
/// `pairs`, at least one of them not a built-in adverb: Raku passes them all as
/// named arguments to the subscript operator.
///
/// With a user `postcircumfix:<...>` candidate in scope the call goes to the
/// operator itself, so multi-dispatch picks the candidate exactly as an
/// explicit call would. Otherwise it goes to the CORE candidate model
/// (`subscript_adverb::named_adverb_call`), which raises what rakudo's
/// candidates raise for these arguments. `None` for any other expression.
// Cost: O(n), n = nodes under the subscript and its adverbs.
fn named_subscript(subscript: &Expr, pairs: Vec<Expr>) -> Option<Expr> {
    let (target, index, op_name) = match subscript {
        Expr::Index {
            target,
            index,
            is_positional,
            ..
        } => {
            let op = if *is_positional {
                "postcircumfix:<[ ]>"
            } else {
                "postcircumfix:<{ }>"
            };
            (target.as_ref(), index.as_ref().clone(), op)
        }
        Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        } => {
            let op = if *is_positional {
                "postcircumfix:<[; ]>"
            } else {
                "postcircumfix:<{; }>"
            };
            (target.as_ref(), Expr::ArrayLiteral(dimensions.clone()), op)
        }
        _ => return None,
    };
    if crate::parser::is_user_declared_sub(op_name) {
        let mut args = vec![target.clone(), index];
        args.extend(pairs);
        return Some(Expr::Call {
            name: crate::symbol::Symbol::intern(op_name),
            args,
            listop: false,
        });
    }
    subscript_adverb::named_adverb_call(subscript, pairs)
}

/// `subscript` with the postcircumfix's `colonpairs` applied; `subscript`
/// itself when it has none.
// Cost: O(a), a = colonpairs (plus lowering their values).
pub(super) fn lower(
    names: &NameScope,
    subscript: Expr,
    postfix: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let Ok(colonpairs) = list_field(postfix, "colonpairs") else {
        return Ok(subscript);
    };
    if colonpairs.is_empty() {
        return Ok(subscript);
    }
    let adverbs = colonpairs
        .iter()
        .map(|pair| {
            let ItemView::RakuAst(node) = pair.view() else {
                return Err(unsupported(postfix));
            };
            if !matches!(
                node.class,
                RakuAstClass::ColonPairTrue
                    | RakuAstClass::ColonPairFalse
                    | RakuAstClass::ColonPairValue
                    | RakuAstClass::ColonPairVariable
            ) {
                return Err(unsupported(node));
            }
            match lower_expr(names, node)? {
                Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    right,
                    ..
                } => match left.as_ref() {
                    Expr::Literal(key) => match key.view() {
                        crate::ast::LitView::Str(key) => Ok((key.to_string(), *right)),
                        _ => Err(unsupported(node)),
                    },
                    _ => Err(unsupported(node)),
                },
                _ => Err(unsupported(node)),
            }
        })
        .collect::<Result<Vec<_>, _>>()?;
    apply_adverbs(subscript, &adverbs).ok_or_else(|| unsupported(postfix))
}

/// [`lower`] for the adverbs the parser kept (`ParsedExpr::SubscriptAdverbs`):
/// `subscript` and the values of `pairs` are already lowered; each pair is the
/// colonpair expression the source spells (`key => value`).
// Cost: O(a), a = adverbs.
pub(super) fn lower_parsed(subscript: Expr, pairs: Vec<Expr>) -> Result<Expr, ParseFailure> {
    let mut adverbs = Vec::with_capacity(pairs.len());
    for pair in pairs {
        let Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            right,
            ..
        } = pair
        else {
            return Err(ParseFailure::new("subscript adverb: not a colonpair"));
        };
        let Expr::Literal(key) = *left else {
            return Err(ParseFailure::new("subscript adverb: the key is not a name"));
        };
        let crate::ast::LitView::Str(key) = key.view() else {
            return Err(ParseFailure::new("subscript adverb: the key is not a name"));
        };
        adverbs.push((key.to_string(), *right));
    }
    apply_adverbs(subscript, &adverbs)
        .ok_or_else(|| ParseFailure::new("subscript adverb: unsupported combination"))
}

/// The colonpair expressions of `adverbs`.
// Cost: O(a), a = adverbs.
fn colonpairs_of(adverbs: &[(String, Expr)]) -> Vec<Expr> {
    adverbs
        .iter()
        .map(|(key, value)| Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(key.clone()))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(value.clone()),
            form: Default::default(),
        })
        .collect()
}

/// The adverb rules of a multi-dimensional subscript, or `None` where the
/// adverbs expand as written.
///
/// Before 6.e, `postcircumfix:<[; ]>` has a candidate for each single adverb
/// and `postcircumfix:<{; }>` for `:exists` alone, so anything else matches no
/// signature; only a shaped hash takes any. In 6.e one candidate takes them
/// all: a false adverb beside another does nothing, and it refuses the
/// combinations it has no answer for by name.
// Cost: O(a log a), a = adverbs, plus copying the subscript.
fn multidim_adverbs(subscript: &Expr, adverbs: &[(String, Expr)], six_e: bool) -> Option<Expr> {
    let Expr::MultiDimIndex {
        target,
        is_positional,
        ..
    } = subscript
    else {
        return None;
    };
    if !six_e {
        let only = match adverbs {
            [(key, _)] => Some(key.as_str()),
            _ => None,
        };
        if *is_positional {
            return match only {
                Some(_) => None,
                None => subscript_adverb::named_adverb_call(subscript, colonpairs_of(adverbs)),
            };
        }
        // A lone `:delete` lowers to a builtin that makes the same distinction.
        let lone_delete = only == Some("delete")
            && !matches!(&adverbs[0].1, Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Bool(false)));
        if only == Some("exists") || lone_delete {
            return None;
        }
        let refused = subscript_adverb::named_adverb_call(subscript, colonpairs_of(adverbs))?;
        let Some(shaped) = subscript_adverb::expand(subscript.clone(), adverbs, six_e) else {
            return Some(refused);
        };
        return Some(Expr::Ternary {
            cond: Box::new(Expr::Call {
                name: crate::symbol::Symbol::intern(subscript_adverb::IS_SHAPED_HASH_FN),
                args: vec![target.as_ref().clone()],
                listop: false,
            }),
            then_expr: Box::new(shaped),
            else_expr: Box::new(refused),
        });
    }
    let literal = |value: &Expr| match value {
        Expr::Literal(v) => match v.view() {
            crate::ast::LitView::Bool(b) => Some(b),
            _ => None,
        },
        _ => None,
    };
    let values = adverbs
        .iter()
        .map(|(key, value)| literal(value).map(|on| (key.as_str(), on)))
        .collect::<Option<Vec<_>>>()?;
    let kept: Vec<usize> = (0..values.len())
        .filter(|&i| values[i].1 || values[i].0 == "exists")
        .collect();
    if kept.is_empty() || (kept.len() == 1 && adverbs.len() == 1) {
        return None;
    }
    let mut names: Vec<String> = kept
        .iter()
        .map(|&i| match values[i] {
            (key, true) => key.to_string(),
            (key, false) => format!("!{key}"),
        })
        .collect();
    names.sort();
    names.dedup();
    let has = |name: &str| names.iter().any(|n| n == name);
    let shapes = names
        .iter()
        .filter(|n| matches!(n.as_str(), "k" | "v" | "kv" | "p"))
        .count();
    let refused = shapes > 1
        || (has("exists") && (has("k") || has("v")))
        || (has("!exists") && names.len() > 1);
    if refused {
        return Some(subscript_adverb::build_adverb_error_call(
            "slice",
            &target.sigiled_var_name().unwrap_or_default(),
            Some(target),
            &names,
            &[],
        ));
    }
    if kept.len() == adverbs.len() {
        return None;
    }
    let kept: Vec<(String, Expr)> = kept.iter().map(|&i| adverbs[i].clone()).collect();
    subscript_adverb::expand(subscript.clone(), &kept, six_e)
}

/// `subscript` with the builtin or user adverbs `adverbs` (key, value) applied:
/// the shapes the compiler executes. `None` for a combination with no shape.
// Cost: O(a), a = adverbs.
fn apply_adverbs(subscript: Expr, adverbs: &[(String, Expr)]) -> Option<Expr> {
    if let Expr::Index {
        target,
        index,
        is_positional: false,
        ..
    } = &subscript
        && matches!(index.as_ref(), Expr::HyperWhatever)
        && crate::parser::current_language_version().starts_with("6.e")
        && let [(key, Expr::Literal(value))] = adverbs
        && matches!(value.view(), crate::ast::LitView::Bool(true))
        && let Some(adverb) = hyperslice::adverb(key)
    {
        return Some(Expr::HyperSlice {
            target: target.clone(),
            adverb,
        });
    }
    if adverbs
        .iter()
        .any(|(key, _)| !subscript_adverb::is_builtin_name(key))
    {
        return named_subscript(&subscript, colonpairs_of(adverbs));
    }
    let six_e = crate::parser::current_language_version().starts_with("6.e");
    if matches!(subscript, Expr::MultiDimIndex { .. })
        && let Some(answer) = multidim_adverbs(&subscript, adverbs, six_e)
    {
        return Some(answer);
    }
    let one_dimension = !matches!(subscript, Expr::MultiDimIndex { .. });
    if one_dimension && exists_clashes(adverbs) {
        return clash::expand(&subscript, adverbs);
    }
    if let Some(expanded) = subscript_adverb::expand(subscript.clone(), adverbs, six_e) {
        return Some(expanded);
    }
    if one_dimension {
        return clash::expand(&subscript, adverbs);
    }
    let Expr::MultiDimIndex { target, .. } = &subscript else {
        return None;
    };
    (value_adverbs(adverbs) >= 2).then(|| {
        let names: Vec<String> = adverbs
            .iter()
            .map(|(key, value)| match clash::constant_truth(value) {
                Some(false) => format!("!{key}"),
                _ => key.clone(),
            })
            .collect();
        subscript_adverb::build_adverb_error_call(
            "slice",
            &target.sigiled_var_name().unwrap_or_default(),
            Some(target),
            &names,
            &[],
        )
    })
}

/// How many of `adverbs` choose what a subscript answers with.
// Cost: O(a), a = adverbs.
fn value_adverbs(adverbs: &[(String, Expr)]) -> usize {
    adverbs
        .iter()
        .filter(|(key, _)| matches!(key.as_str(), "k" | "v" | "kv" | "p"))
        .count()
}

/// Whether `:exists` stands beside `:k` or `:v`, which it does not go with.
// Cost: O(a), a = adverbs.
fn exists_clashes(adverbs: &[(String, Expr)]) -> bool {
    let has = |name: &str| adverbs.iter().any(|(key, _)| key == name);
    has("exists") && (has("k") || has("v"))
}

/// `RakuAST::Postcircumfix::ArrayIndex.new(index => …, colonpairs => (…),
/// assignee => …)` and its `HashIndex` / `LiteralHashIndex` siblings; `None`
/// for any other constructor.
// Cost: O(a), a = colonpairs.
pub(super) fn construct(class_name: &str, args: &[Item]) -> Option<Result<Item, ParseFailure>> {
    let class = match class_name {
        "RakuAST::Postcircumfix::ArrayIndex" => RakuAstClass::PostcircumfixArrayIndex,
        "RakuAST::Postcircumfix::HashIndex" => RakuAstClass::PostcircumfixHashIndex,
        "RakuAST::Postcircumfix::LiteralHashIndex" => RakuAstClass::PostcircumfixLiteralHashIndex,
        _ => return None,
    };
    let constructor = format!("{class_name}.new");
    let build = || {
        let index = super::named_arg(args, "index")
            .ok_or_else(|| ParseFailure::new(format!("{constructor} requires `index`")))?;
        super::require_any_rakuast(&index, &constructor, "index")?;
        let mut fields = vec![RakuAstField {
            name: Some("index"),
            value: RakuAstFieldValue::Node(index),
        }];
        if let Some(colonpairs) = super::named_arg(args, "colonpairs") {
            let colonpairs = colonpairs
                .as_list_items()
                .map(std::borrow::Cow::into_owned)
                .ok_or_else(|| {
                    ParseFailure::new(format!("{constructor} expects `colonpairs` to be a list"))
                })?;
            for pair in &colonpairs {
                let is_colonpair = matches!(pair.view(), ItemView::RakuAst(node) if matches!(
                    node.class,
                    RakuAstClass::ColonPairTrue
                        | RakuAstClass::ColonPairFalse
                        | RakuAstClass::ColonPairValue
                        | RakuAstClass::ColonPairVariable
                ));
                if !is_colonpair {
                    return Err(ParseFailure::new(format!(
                        "{constructor} expects `colonpairs` to hold RakuAST::ColonPair nodes"
                    )));
                }
            }
            if !colonpairs.is_empty() {
                fields.push(RakuAstField {
                    name: Some("colonpairs"),
                    value: RakuAstFieldValue::List(colonpairs),
                });
            }
        }
        if let Some(assignee) = super::named_arg(args, "assignee") {
            super::require_any_rakuast(&assignee, &constructor, "assignee")?;
            fields.push(RakuAstField {
                name: Some("assignee"),
                value: RakuAstFieldValue::Node(assignee),
            });
        }
        Ok(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class,
            fields,
        })))
    };
    Some(build())
}

/// Whether the postcircumfix's first colonpair is `:exists` / `:!exists`.
// Cost: O(1).
pub(super) fn leads_with_exists(postfix: &RakuAstNode) -> bool {
    let Ok(colonpairs) = list_field(postfix, "colonpairs") else {
        return false;
    };
    let Some(first) = colonpairs.first() else {
        return false;
    };
    let ItemView::RakuAst(node) = first.view() else {
        return false;
    };
    matches!(
        node.class,
        RakuAstClass::ColonPairTrue | RakuAstClass::ColonPairFalse
    ) && matches!(
        node.fields.first().map(|f| &f.value),
        Some(RakuAstFieldValue::Node(key)) if matches!(key.view(), ItemView::Str(k) if k == "exists")
    )
}
