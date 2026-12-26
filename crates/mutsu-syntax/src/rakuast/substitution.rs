//! `s///`, `S///` and `tr///` across the RakuAST boundary.
//!
//! Measured against rakudo 2026.09:
//!
//! ```text
//! s:g/a/b/    Substitution(immutable => False, samespace => False,
//!                          adverbs => (ColonPair::True("g"),),
//!                          pattern => Regex::Literal("a"),
//!                          replacement => QuotedString(StrLiteral("b")))
//! S/a/b/      the same with immutable => True
//! ss/a/b/     the same with samespace => True and no adverb
//! s[a] = 1    the same with infix => Assignment and the replacement an
//!             expression
//! s:2nth/a/b/ adverbs => (ColonPair::Number(key => "nth", value => 2),)
//! s:x(2)/a/b/ adverbs => (ColonPair::Value(key => "x", value => (2)),)
//! tr:d/a//    Transliteration(destructive => True, left => QuotedString,
//!                             right => QuotedString, adverbs => (True("d"),))
//! TR/a/b/     destructive => False
//! ```
//!
//! The pattern is a regex tree directly, with no `QuotedRegex` around it. The
//! parser carries the tree and the adverbs as written beside what it executes
//! (`Expr::Subst::tree`), and lowering derives the executable form from them
//! again through the parser's own adverb routine
//! ([`subst_pattern_source`](crate::parser::subst_pattern_source)). The
//! replacement lowers to the per-match thunk of `s[...] = EXPR` — mutsu
//! evaluates it with the match bound as `$/`, which is what a `qq` replacement
//! reads — because a tree has no `qq` source to give back.

use super::lower::{
    bool_field, leaf_str, list_field, lower_expr, lower_regex_node, named_child,
    named_child_or_positional, positional_leaf, rakuast_node_of, unsupported,
};
use super::view::{
    leaf_field, node_field, plain_infix, quoted_string, regex_node, statement_expression,
    unsupported as unsupported_what, view_expr,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, SubstThunk};
use crate::rakuast::{Item, ItemView};
use crate::regex_tree::{RegexAdverb, RegexTree};
use crate::scope::NameScope;

/// `s///`, `S///` and `tr///` as their RakuAST nodes.
// Cost: O(n), n = size of the pattern and replacement.
pub(super) fn view_node(names: &NameScope, expr: &Expr) -> Result<RakuAstNode, ParseFailure> {
    match expr {
        Expr::Subst {
            samespace,
            replacement,
            replacement_thunk,
            tree,
            ..
        } => substitution(
            names,
            true,
            *samespace,
            replacement,
            replacement_thunk.as_deref(),
            tree.as_deref(),
        ),
        Expr::NonDestructiveSubst {
            samespace,
            replacement,
            replacement_thunk,
            tree,
            ..
        } => substitution(
            names,
            false,
            *samespace,
            replacement,
            replacement_thunk.as_deref(),
            tree.as_deref(),
        ),
        Expr::Transliterate {
            from,
            to,
            non_destructive,
            adverbs,
            ..
        } => transliteration(from, to, !*non_destructive, adverbs),
        _ => Err(unsupported_what("substitution")),
    }
}

// Cost: O(n), n = size of the pattern and replacement.
fn substitution(
    names: &NameScope,
    destructive: bool,
    samespace: bool,
    replacement: &str,
    thunk: Option<&SubstThunk>,
    tree: Option<&RegexTree>,
) -> Result<RakuAstNode, ParseFailure> {
    let tree =
        tree.ok_or_else(|| unsupported_what("substitution pattern without a source tree"))?;
    // `ss/a/b/` sets `samespace` without writing an adverb; `s:ss/a/b/` writes one.
    let written_ss = tree
        .adverbs
        .iter()
        .any(|a| matches!(a.name.as_str(), "ss" | "samespace"));
    let mut fields = vec![
        leaf_field(Some("immutable"), Item::truth(!destructive)),
        leaf_field(Some("samespace"), Item::truth(samespace && !written_ss)),
    ];
    push_adverbs(
        &mut fields,
        tree.adverbs.iter().map(|adverb| adverb_node(names, adverb)),
    )?;
    // `s[a] = EXPR` is `infix => Assignment`, `s[a] OP= EXPR`
    // `infix => MetaInfix::Assign(Infix(OP))` with EXPR as the replacement.
    let replacement = match thunk {
        Some(SubstThunk {
            expr,
            infix: None,
            item,
        }) => {
            let fields_of_assign = if *item {
                vec![RakuAstField {
                    name: None,
                    value: RakuAstFieldValue::Adverb("item"),
                }]
            } else {
                Vec::new()
            };
            fields.push(node_field(
                Some("infix"),
                RakuAstNode {
                    origin: Default::default(),
                    class: RakuAstClass::Assignment,
                    fields: fields_of_assign,
                },
            ));
            view_expr(names, expr)?
        }
        Some(SubstThunk {
            expr,
            infix: Some(op),
            ..
        }) => {
            fields.push(node_field(
                Some("infix"),
                RakuAstNode {
                    origin: Default::default(),
                    class: RakuAstClass::MetaInfixAssign,
                    fields: vec![node_field(None, plain_infix(op))],
                },
            ));
            let rhs = crate::parser::subst_compound_rhs(expr)
                .ok_or_else(|| unsupported_what("compound substitution replacement"))?;
            view_expr(names, rhs)?
        }
        None => view_expr(names, &crate::parser::interpolate_qq_content(replacement)?)?,
    };
    fields.push(node_field(Some("pattern"), regex_node(names, &tree.body)?));
    fields.push(node_field(Some("replacement"), replacement));
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Substitution,
        fields,
    })
}

// Cost: O(|from| + |to| + a), a = number of adverbs.
fn transliteration(
    from: &str,
    to: &str,
    destructive: bool,
    adverbs: &[String],
) -> Result<RakuAstNode, ParseFailure> {
    let mut fields = vec![
        leaf_field(Some("destructive"), Item::truth(destructive)),
        node_field(Some("left"), quoted_string(Item::str(from.to_string()))),
        node_field(Some("right"), quoted_string(Item::str(to.to_string()))),
    ];
    push_adverbs(
        &mut fields,
        adverbs.iter().map(|name| {
            Ok(RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::ColonPairTrue,
                fields: vec![leaf_field(None, Item::str(name.clone()))],
            })
        }),
    )?;
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Transliteration,
        fields,
    })
}

/// The `adverbs` field, left out when there are none.
fn push_adverbs(
    fields: &mut Vec<RakuAstField>,
    nodes: impl Iterator<Item = Result<RakuAstNode, ParseFailure>>,
) -> Result<(), ParseFailure> {
    let nodes = nodes
        .map(|node| node.map(|n| Item::rakuast(Box::new(n))))
        .collect::<Result<Vec<_>, _>>()?;
    if !nodes.is_empty() {
        fields.push(RakuAstField {
            name: Some("adverbs"),
            value: RakuAstFieldValue::List(nodes),
        });
    }
    Ok(())
}

/// One written adverb: `:g`, `:2nth`, `:x(2)`.
// Cost: O(|argument|).
pub(super) fn adverb_node(
    names: &NameScope,
    adverb: &RegexAdverb,
) -> Result<RakuAstNode, ParseFailure> {
    let digits = adverb
        .name
        .chars()
        .take_while(char::is_ascii_digit)
        .collect::<String>();
    if !digits.is_empty() {
        let key = &adverb.name[digits.len()..];
        let count = digits
            .parse::<i64>()
            .map_err(|_| unsupported_what("regex adverb count"))?;
        return Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ColonPairNumber,
            fields: vec![
                leaf_field(Some("key"), Item::str(key.to_string())),
                node_field(
                    Some("value"),
                    RakuAstNode {
                        origin: Default::default(),
                        class: RakuAstClass::IntLiteral,
                        fields: vec![leaf_field(None, Item::int(count))],
                    },
                ),
            ],
        });
    }
    let Some(argument) = &adverb.argument else {
        return Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ColonPairTrue,
            fields: vec![leaf_field(None, Item::str(adverb.name.clone()))],
        });
    };
    let expr = crate::parser::parse_adverb_argument(argument)
        .ok_or_else(|| unsupported_what("regex adverb argument"))?;
    let value = view_expr(names, &expr)?;
    let dynamic_position = matches!(adverb.name.as_str(), "p" | "pos" | "c" | "continue");
    if crate::regex_tree::expression_argument_source(&expr).is_none() && !dynamic_position {
        return Err(unsupported_what("regex adverb argument"));
    }
    let semilist = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::SemiList,
        fields: vec![node_field(None, statement_expression(value))],
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ColonPairValue,
        fields: vec![
            leaf_field(Some("key"), Item::str(adverb.name.clone())),
            node_field(
                Some("value"),
                RakuAstNode {
                    origin: Default::default(),
                    class: RakuAstClass::CircumfixParentheses,
                    fields: vec![node_field(None, semilist)],
                },
            ),
        ],
    })
}

/// The text of an adverb argument that is a number, `*`, a scalar variable, a
/// range of those or a comma list of those; `None` for anything else.
// Cost: O(n), n = size of the argument.
fn argument_text(node: &RakuAstNode) -> Option<String> {
    let text_of = |v: Item| match v.view() {
        ItemView::Str(s) => Some(s.to_string()),
        ItemView::Int(_) | ItemView::BigInt(_) => Some(v.to_string_value()),
        _ => None,
    };
    match node.class {
        RakuAstClass::IntLiteral | RakuAstClass::VarLexical => text_of(positional_leaf(node).ok()?),
        RakuAstClass::TermWhatever => Some("*".to_string()),
        RakuAstClass::ApplyInfix => {
            let op = text_of(positional_leaf(named_child(node, "infix").ok()?).ok()?)?;
            if !matches!(op.as_str(), ".." | "..^" | "^.." | "^..^") {
                return None;
            }
            let left = argument_text(named_child(node, "left").ok()?)?;
            let right = argument_text(named_child(node, "right").ok()?)?;
            Some(format!("{left}{op}{right}"))
        }
        RakuAstClass::ApplyListInfix => {
            let op = text_of(positional_leaf(named_child(node, "infix").ok()?).ok()?)?;
            let separator = match op.as_str() {
                "," => ",",
                "|" => "|",
                _ => return None,
            };
            let mut parts = Vec::new();
            for operand in list_field(node, "operands").ok()? {
                parts.push(argument_text(rakuast_node_of(operand)?)?);
            }
            Some(parts.join(separator))
        }
        _ => None,
    }
}

/// The adverbs a node lists, as the parser spells them.
// Cost: O(a * n), a = number of adverbs, n = size of an argument.
fn adverbs_of(names: &NameScope, node: &RakuAstNode) -> Result<Vec<RegexAdverb>, ParseFailure> {
    if !node.fields.iter().any(|f| f.name == Some("adverbs")) {
        return Ok(Vec::new());
    }
    list_field(node, "adverbs")?
        .iter()
        .map(|item| {
            let adverb = rakuast_node_of(item).ok_or_else(|| unsupported(node))?;
            lower_adverb(names, adverb)
        })
        .collect()
}

// Cost: O(n), n = size of the adverb.
pub(super) fn lower_adverb(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<RegexAdverb, ParseFailure> {
    let string = |v: Item| match v.view() {
        ItemView::Str(s) => Ok(s.to_string()),
        _ => Err(unsupported(node)),
    };
    match node.class {
        RakuAstClass::ColonPairTrue => Ok(RegexAdverb {
            name: string(positional_leaf(node)?)?,
            argument: None,
        }),
        RakuAstClass::ColonPairNumber => {
            let count =
                argument_text(named_child(node, "value")?).ok_or_else(|| unsupported(node))?;
            Ok(RegexAdverb {
                name: format!("{count}{}", leaf_str(node, "key")?),
                argument: None,
            })
        }
        RakuAstClass::ColonPairValue => {
            let value = named_child(node, "value")?;
            let expression = parenthesized_expression(value).ok_or_else(|| unsupported(node))?;
            let argument =
                crate::regex_tree::expression_argument_source(&lower_expr(names, expression)?)
                    .ok_or_else(|| unsupported(node))?;
            Ok(RegexAdverb {
                name: leaf_str(node, "key")?,
                argument: Some(argument),
            })
        }
        _ => Err(unsupported(node)),
    }
}

pub(super) struct LoweredMatchAdverbs {
    pub(super) adverbs: Vec<RegexAdverb>,
    pub(super) pos_expr: Option<Box<crate::ast::Expr>>,
    pub(super) continue_expr: Option<Box<crate::ast::Expr>>,
}

/// Split dynamic `m:p(EXPR)` / `m:c(EXPR)` values from the static adverbs so
/// lowering can reuse the parser's existing per-match expression path.
pub(super) fn lower_match_adverbs(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<LoweredMatchAdverbs, ParseFailure> {
    let mut adverbs = Vec::new();
    let mut pos_expr = None;
    let mut continue_expr = None;
    if let Some(field) = node
        .fields
        .iter()
        .find(|field| field.name == Some("adverbs"))
    {
        let RakuAstFieldValue::List(items) = &field.value else {
            return Err(unsupported(node));
        };
        for item in items {
            let adverb = rakuast_node_of(item).ok_or_else(|| unsupported(node))?;
            if adverb.class == RakuAstClass::ColonPairValue {
                let key = leaf_str(adverb, "key")?;
                let dynamic_slot = match key.as_str() {
                    "p" | "pos" => Some(&mut pos_expr),
                    "c" | "continue" => Some(&mut continue_expr),
                    _ => None,
                };
                if let Some(slot) = dynamic_slot {
                    let argument = named_child(adverb, "value")?;
                    let expression =
                        parenthesized_expression(argument).ok_or_else(|| unsupported(adverb))?;
                    if expression.class != RakuAstClass::IntLiteral {
                        if slot.is_some() {
                            return Err(unsupported(adverb));
                        }
                        *slot = Some(Box::new(lower_expr(names, expression)?));
                        adverbs.push(RegexAdverb {
                            name: key,
                            argument: None,
                        });
                        continue;
                    }
                }
            }
            adverbs.push(lower_adverb(names, adverb)?);
        }
    }
    Ok(LoweredMatchAdverbs {
        adverbs,
        pos_expr,
        continue_expr,
    })
}

/// The expression of `(EXPR)`: a parenthesis holding one statement.
fn parenthesized_expression(node: &RakuAstNode) -> Option<&RakuAstNode> {
    if node.class != RakuAstClass::CircumfixParentheses {
        return None;
    }
    let semilist = match &node.fields.first()?.value {
        RakuAstFieldValue::Node(v) => rakuast_node_of(v)?,
        _ => return None,
    };
    let [only] = semilist.fields.as_slice() else {
        return None;
    };
    let RakuAstFieldValue::Node(v) = &only.value else {
        return None;
    };
    named_child(rakuast_node_of(v)?, "expression").ok()
}

/// Whether `text`, read as the `qq` source of a replacement, is just itself:
/// nothing in it starts an escape, an interpolation or a block.
// Cost: O(n), n = length of `text`.
pub(super) fn is_plain_qq_source(text: &str) -> bool {
    !text.chars().any(|c| {
        matches!(
            c,
            '\\' | '$' | '@' | '%' | '&' | '{' | '}' | '\u{ab}' | '\u{bb}'
        )
    })
}

/// `Substitution` as the parser's `Expr::Subst` / `Expr::NonDestructiveSubst`.
// Cost: O(n), n = size of the pattern and replacement.
pub(super) fn lower_substitution(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let adverbs = adverbs_of(names, node)?;
    let samespace = bool_field(node, "samespace")?;
    // `None` for `s[a] = EXPR`, the operator of `s[a] OP= EXPR`.
    let mut compound_op = None;
    // `Assignment.new(:item)`, kept for the view.
    let mut item = false;
    if let Some(infix) = node.fields.iter().find(|f| f.name == Some("infix")) {
        let infix = match &infix.value {
            RakuAstFieldValue::Node(v) => rakuast_node_of(v).ok_or_else(|| unsupported(node))?,
            _ => return Err(unsupported(node)),
        };
        match infix.class {
            RakuAstClass::Assignment => {
                item = infix
                    .fields
                    .iter()
                    .any(|f| matches!(f.value, RakuAstFieldValue::Adverb("item")));
            }
            RakuAstClass::MetaInfixAssign => {
                let plain = named_child_or_positional(infix)?;
                if plain.class != RakuAstClass::Infix {
                    return Err(unsupported(node));
                }
                compound_op = match positional_leaf(plain)?.view() {
                    ItemView::Str(op) => Some(op.to_string()),
                    _ => return Err(unsupported(node)),
                };
            }
            _ => return Err(unsupported(node)),
        }
    }
    let mut regex = RegexTree {
        body: lower_regex_node(names, named_child(node, "pattern")?)?,
        match_immediately: false,
        adverbs: Vec::new(),
        declaration_kind: None,
        name_written: crate::regex_tree::no_written_name(),
    };
    let (pattern, flags) =
        crate::parser::subst_pattern_source(regex.to_source(), &adverbs, samespace)
            .ok_or_else(|| unsupported(node))?;
    let replacement = lower_expr(names, named_child(node, "replacement")?)?;
    // A replacement that is a constant string with nothing in it a `qq` source
    // would read (`s:g/\d+/#/`) is the parser's own shape: the text, and no
    // thunk. The thunk evaluates the replacement once per match with `$/`
    // bound, which a constant never needs (#15157).
    let constant = match (&compound_op, &replacement) {
        (None, Expr::Literal(value)) => match value.view() {
            crate::ast::LitView::Str(text) if is_plain_qq_source(text) => Some(text.to_string()),
            _ => None,
        },
        _ => None,
    };
    let (replacement, thunk) = match constant {
        Some(text) => (text, None),
        None => (
            String::new(),
            Some(Box::new(match compound_op {
                Some(op) => SubstThunk {
                    expr: crate::parser::subst_compound_thunk(&op, replacement),
                    infix: Some(op.into()),
                    item: false,
                },
                None => SubstThunk {
                    expr: replacement,
                    infix: None,
                    item,
                },
            })),
        ),
    };
    // The checks of the unit read the pattern's declarations from it.
    regex.adverbs = adverbs;
    let tree = Some(Box::new(regex));
    let crate::parser::SubstFlags {
        samecase,
        sigspace,
        samemark,
        samespace,
        global,
        nth,
        x,
        start,
    } = flags;
    Ok(if bool_field(node, "immutable")? {
        Expr::NonDestructiveSubst {
            pattern,
            replacement,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk: thunk,
            tree,
        }
    } else {
        Expr::Subst {
            pattern,
            replacement,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk: thunk,
            tree,
        }
    })
}

/// A table side: a quoted string of plain text.
fn table_text(names: &NameScope, node: &RakuAstNode) -> Result<String, ParseFailure> {
    match lower_expr(names, node)? {
        Expr::Literal(v) | Expr::LiteralSrc(v, _) => match v.view() {
            crate::ast::LitView::Str(s) => Ok(s.to_string()),
            _ => Err(unsupported(node)),
        },
        _ => Err(unsupported(node)),
    }
}

/// `Transliteration` as the parser's `Expr::Transliterate`.
// Cost: O(|from| + |to| + a), a = number of adverbs.
pub(super) fn lower_transliteration(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let (mut delete, mut complement, mut squash) = (false, false, false);
    let mut written = Vec::new();
    for adverb in adverbs_of(names, node)? {
        match adverb.name.as_str() {
            "d" | "delete" => delete = true,
            "c" | "complement" => complement = true,
            "s" | "squash" => squash = true,
            _ => return Err(unsupported(node)),
        }
        if adverb.argument.is_some() {
            return Err(unsupported(node));
        }
        written.push(adverb.name);
    }
    Ok(Expr::Transliterate {
        from: table_text(names, named_child(node, "left")?)?,
        to: table_text(names, named_child(node, "right")?)?,
        delete,
        complement,
        squash,
        non_destructive: !bool_field(node, "destructive")?,
        adverbs: written,
    })
}
