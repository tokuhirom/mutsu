//! The regex constructs of [`RegexExtension`] across the RakuAST boundary
//! (the shapes are in that type's documentation).
//!
//! A statement keeps its spelling in the hidden `source` field of
//! [`regex_code`](super::regex_code), as a code block does, because there is no
//! deparser to turn the statement back into the text the matcher reads.

use super::lower::{lower_regex_node, lower_stmt, positional_leaf, rakuast_node_of};
use super::view::{
    block_statements, leaf_field, name_from_identifier, node_field, quoted_string, regex_node,
    unsupported, var_lexical, view_expr,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::regex_tree::{RegexCode, RegexExtension, RegexNode};
use crate::scope::NameScope;

/// `extension` as its RakuAST node.
// Cost: O(n), n = size of the construct.
pub(super) fn view_node(
    names: &NameScope,
    extension: &RegexExtension,
) -> Result<RakuAstNode, ParseFailure> {
    Ok(match extension {
        RegexExtension::Lookahead { negated, assertion } => {
            let mut fields = Vec::new();
            if *negated {
                fields.push(leaf_field(Some("negated"), Item::truth(true)));
            }
            fields.push(node_field(Some("assertion"), regex_node(names, assertion)?));
            RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::RegexAssertionLookahead,
                fields,
            }
        }
        RegexExtension::Words(text) => {
            let mut quoted = quoted_string(Item::str(unescape_words(text)));
            quoted.fields.insert(
                0,
                RakuAstField {
                    name: Some("processors"),
                    value: RakuAstFieldValue::List(vec![Item::str("words".to_string())]),
                },
            );
            RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::RegexQuote,
                fields: vec![node_field(None, quoted)],
            }
        }
        RegexExtension::Tilde { goal, expr } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexNested,
            fields: vec![
                node_field(None, regex_node(names, goal)?),
                node_field(None, regex_node(names, expr)?),
            ],
        },
        RegexExtension::Statement(code) => {
            let mut statements = block_statements(names, &code.body)?;
            let (Some(statement), None) = (statements.pop(), statements.pop()) else {
                return Err(unsupported("regex statement"));
            };
            RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::RegexStatement,
                fields: vec![
                    node_field(None, statement),
                    super::regex_code::source_field(&code.code),
                ],
            }
        }
        RegexExtension::BackReferenceNamed(name) => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexBackReferenceNamed,
            fields: vec![leaf_field(None, Item::str(name.clone()))],
        },
        RegexExtension::BackReferencePositional(index) => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexBackReferencePositional,
            fields: vec![leaf_field(None, Item::int(i64::from(*index)))],
        },
        RegexExtension::Dba(name) => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexInternalModifierDba,
            fields: vec![leaf_field(Some("name"), Item::str(name.clone()))],
        },
        RegexExtension::Recurse => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexAssertionRecurse,
            fields: Vec::new(),
        },
        RegexExtension::BacktrackModified { atom, backtrack } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexBacktrackModifiedAtom,
            fields: vec![
                node_field(Some("atom"), regex_node(names, atom)?),
                leaf_field(
                    Some("backtrack"),
                    super::regex_quantifier::backtrack_value(*backtrack),
                ),
            ],
        },
        RegexExtension::Conjunction(operands) => {
            branches(names, RakuAstClass::RegexConjunction, operands)?
        }
        RegexExtension::SequentialConjunction(operands) => {
            branches(names, RakuAstClass::RegexSequentialConjunction, operands)?
        }
        RegexExtension::ContextualizedInterpolation {
            sequential,
            assertion,
            code,
            bare: true,
            ..
        } => {
            let expr = code
                .body
                .iter()
                .find_map(|stmt| match stmt {
                    crate::ast::Stmt::Expr(expr) => Some(expr),
                    _ => None,
                })
                .ok_or_else(|| super::view::unsupported("regex variable without its expression"))?;
            RakuAstNode {
                origin: Default::default(),
                class: interpolation_class(*assertion),
                fields: vec![
                    leaf_field(Some("sequential"), Item::truth(*sequential)),
                    node_field(Some("var"), super::view::view_expr(names, expr)?),
                ],
            }
        }
        RegexExtension::ContextualizedInterpolation {
            sigil,
            sequential,
            assertion,
            code,
            bare: false,
        } => {
            let class = contextualizer_class(*sigil)?;
            let sequence = RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::StatementSequence,
                fields: block_statements(names, &code.body)?
                    .into_iter()
                    .map(|statement| node_field(None, statement))
                    .collect(),
            };
            let mut fields = vec![
                leaf_field(Some("sequential"), Item::truth(*sequential)),
                node_field(
                    Some("var"),
                    RakuAstNode {
                        origin: Default::default(),
                        class,
                        fields: vec![node_field(None, sequence)],
                    },
                ),
            ];
            if !*assertion {
                fields.push(super::regex_code::source_field(&code.code));
            }
            RakuAstNode {
                origin: Default::default(),
                class: interpolation_class(*assertion),
                fields,
            }
        }
        RegexExtension::ContextualizedVariable {
            sigil,
            name,
            sequential,
            assertion,
        } => RakuAstNode {
            origin: Default::default(),
            class: interpolation_class(*assertion),
            fields: vec![
                leaf_field(Some("sequential"), Item::truth(*sequential)),
                node_field(
                    Some("var"),
                    RakuAstNode {
                        origin: Default::default(),
                        class: contextualizer_class(*sigil)?,
                        fields: vec![node_field(None, var_lexical("$", name))],
                    },
                ),
            ],
        },
        RegexExtension::Placeholder { name, sequential } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexInterpolation,
            fields: vec![
                leaf_field(Some("sequential"), Item::truth(*sequential)),
                node_field(
                    Some("var"),
                    super::placeholder::placeholder_node(
                        RakuAstClass::VarDeclarationPlaceholderPositional,
                        "$",
                        name,
                    ),
                ),
            ],
        },
        RegexExtension::AnonymousInterpolation { sequential } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexInterpolation,
            fields: vec![
                leaf_field(Some("sequential"), Item::truth(*sequential)),
                node_field(
                    Some("var"),
                    RakuAstNode {
                        origin: Default::default(),
                        class: RakuAstClass::VarDeclarationAnonymous,
                        fields: vec![
                            leaf_field(Some("scope"), Item::str_from("state")),
                            leaf_field(Some("sigil"), Item::str_from("$")),
                        ],
                    },
                ),
            ],
        },
        RegexExtension::Alias { alias, assertion } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexAssertionAlias,
            fields: vec![
                leaf_field(Some("name"), Item::str(alias.clone())),
                node_field(Some("assertion"), regex_node(names, assertion)?),
            ],
        },
        RegexExtension::VariableAlias {
            name,
            sequential,
            array,
            gaps,
            regex,
        } => super::regex_variable_alias::view_node(
            names,
            (name, *sequential, *array),
            gaps.as_deref().map_or(("", ""), |g| (&g.0[..], &g.1[..])),
            regex,
        )?,
        RegexExtension::NamedRegexArg { name, regex_arg } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexAssertionNamedRegexArg,
            fields: vec![
                node_field(Some("name"), name_from_identifier(name)),
                node_field(Some("regex-arg"), regex_node(names, regex_arg)?),
            ],
        },
        RegexExtension::InterpolatedQuote { source, expr } => RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::RegexQuote,
            fields: vec![
                node_field(None, view_expr(names, expr)?),
                super::regex_code::source_field(source),
            ],
        },
    })
}

/// The contextualizer class a regex interpolation's `sigil` names.
// Cost: O(1).
fn contextualizer_class(sigil: char) -> Result<RakuAstClass, ParseFailure> {
    match sigil {
        '$' => Ok(RakuAstClass::ContextualizerItem),
        '@' => Ok(RakuAstClass::ContextualizerList),
        '%' => Ok(RakuAstClass::ContextualizerHash),
        _ => Err(unsupported("regex interpolation sigil")),
    }
}

/// A branching node over `operands`, which are its positional children.
// Cost: O(n), n = size of the operands.
fn branches(
    names: &NameScope,
    class: RakuAstClass,
    operands: &[RegexNode],
) -> Result<RakuAstNode, ParseFailure> {
    Ok(RakuAstNode {
        origin: Default::default(),
        class,
        fields: operands
            .iter()
            .map(|operand| regex_node(names, operand).map(|node| node_field(None, node)))
            .collect::<Result<Vec<_>, _>>()?,
    })
}

/// The node of `class` as a [`RegexNode`], or `None` when it is not one of
/// these constructs.
// Cost: O(n), n = size of the construct.
pub(super) fn lower(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<RegexNode, ParseFailure>> {
    let extension = match node.class {
        RakuAstClass::RegexAssertionLookahead => return lower_lookahead(names, node),
        RakuAstClass::RegexQuote => return lower_quote(node),
        RakuAstClass::RegexNested => lower_tilde(names, node),
        RakuAstClass::RegexStatement => lower_statement(names, node),
        RakuAstClass::RegexBackReferenceNamed => {
            positional_leaf(node).and_then(|name| match name.view() {
                ItemView::Str(name) => Ok(RegexExtension::BackReferenceNamed(name.to_string())),
                _ => Err(super::lower::unsupported(node)),
            })
        }
        RakuAstClass::RegexBackReferencePositional => {
            positional_leaf(node).and_then(|index| match index.view() {
                ItemView::Int(n) if n >= 0 => u32::try_from(n)
                    .map(RegexExtension::BackReferencePositional)
                    .map_err(|_| super::lower::unsupported(node)),
                _ => Err(super::lower::unsupported(node)),
            })
        }
        RakuAstClass::RegexAssertionRecurse => Ok(RegexExtension::Recurse),
        RakuAstClass::RegexInternalModifierDba => {
            super::lower::leaf_str(node, "name").map(RegexExtension::Dba)
        }
        RakuAstClass::RegexConjunction => {
            lower_branches(names, node).map(RegexExtension::Conjunction)
        }
        RakuAstClass::RegexSequentialConjunction => {
            lower_branches(names, node).map(RegexExtension::SequentialConjunction)
        }
        RakuAstClass::RegexInterpolation => {
            return super::regex_variable_alias::lower(names, node)
                .or_else(|| lower_contextualized(names, node))
                .or_else(|| lower_twigil_variable(names, node))
                .or_else(|| lower_placeholder(node))
                .or_else(|| lower_anonymous(node));
        }
        RakuAstClass::RegexAssertionInterpolatedVar => {
            return lower_contextualized(names, node)
                .or_else(|| lower_twigil_variable(names, node));
        }
        RakuAstClass::RegexAssertionAlias => return lower_alias(names, node),
        RakuAstClass::RegexAssertionNamedRegexArg => return lower_named_regex_arg(names, node),
        RakuAstClass::RegexBacktrackModifiedAtom => lower_backtrack_modified(names, node),
        _ => return None,
    };
    Some(extension.map(RegexNode::Extension))
}

/// A `Regex::Quote`: a word list, or an interpolating quote converted from the
/// parser's (which keeps its spelling); any other is a plain quote.
fn lower_quote(node: &RakuAstNode) -> Option<Result<RegexNode, ParseFailure>> {
    let source = super::regex_code::source_of(node);
    if source.is_empty() {
        return lower_words(node);
    }
    let expr = match crate::parser::interpolate_qq_content(&source) {
        Ok(expr) => expr,
        Err(error) => return Some(Err(error)),
    };
    Some(Ok(RegexNode::Extension(
        RegexExtension::InterpolatedQuote {
            source,
            expr: Box::new(expr),
        },
    )))
}

fn lower_backtrack_modified(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<RegexExtension, ParseFailure> {
    let atom = super::lower::named_child(node, "atom")?;
    let backtrack = node
        .fields
        .iter()
        .find(|f| f.name == Some("backtrack"))
        .and_then(|f| match &f.value {
            RakuAstFieldValue::Node(value) => super::regex_quantifier::backtrack(value),
            _ => None,
        })
        .ok_or_else(|| super::lower::unsupported(node))?;
    Ok(RegexExtension::BacktrackModified {
        atom: Box::new(lower_regex_node(names, atom)?),
        backtrack,
    })
}

/// `< a b >`: a quote with the `words` processor.
fn lower_words(node: &RakuAstNode) -> Option<Result<RegexNode, ParseFailure>> {
    let quoted = super::lower::named_child_or_positional(node).ok()?;
    let processors = quoted
        .fields
        .iter()
        .find(|f| f.name == Some("processors"))?;
    let RakuAstFieldValue::List(items) = &processors.value else {
        return None;
    };
    if !matches!(items.as_slice(), [only] if matches!(only.view(), ItemView::Str(s) if s == "words"))
    {
        return None;
    }
    Some(
        super::lower::list_field(quoted, "segments").and_then(|segments| {
            let [segment] = segments else {
                return Err(super::lower::unsupported(node));
            };
            let segment =
                rakuast_node_of(segment).ok_or_else(|| super::lower::unsupported(node))?;
            match positional_leaf(segment)?.view() {
                ItemView::Str(text) => Ok(RegexNode::Extension(RegexExtension::Words(
                    escape_words(text),
                ))),
                _ => Err(super::lower::unsupported(node)),
            }
        }),
    )
}

/// `<?name>` / `<!name>` / `<?[x]>`: a lookahead whose assertion is not the
/// `before` / `after` keyword form, which the tree models on its own.
fn lower_lookahead(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<RegexNode, ParseFailure>> {
    let assertion = super::lower::named_child(node, "assertion").ok()?;
    let keyword_form = assertion.class == RakuAstClass::RegexAssertionNamedRegexArg
        || assertion.class == RakuAstClass::RegexAssertionInterpolatedVar
            && lower_contextualized(names, assertion).is_none();
    if keyword_form {
        return None;
    }
    Some(
        super::lower::bool_field(node, "negated").and_then(|negated| {
            Ok(RegexNode::Extension(RegexExtension::Lookahead {
                negated,
                assertion: Box::new(lower_regex_node(names, assertion)?),
            }))
        }),
    )
}

/// The positional children of a branching node, lowered.
fn lower_branches(names: &NameScope, node: &RakuAstNode) -> Result<Vec<RegexNode>, ParseFailure> {
    node.fields
        .iter()
        .filter(|f| f.name.is_none())
        .map(|field| {
            let RakuAstFieldValue::Node(value) = &field.value else {
                return Err(super::lower::unsupported(node));
            };
            let child = rakuast_node_of(value).ok_or_else(|| super::lower::unsupported(node))?;
            lower_regex_node(names, child)
        })
        .collect()
}

/// `$(EXPR)` and its siblings: an interpolation whose `var` is a contextualizer
/// over a statement sequence (any other interpolation is the tree's own node).
fn lower_contextualized(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<RegexNode, ParseFailure>> {
    let var = super::lower::named_child(node, "var").ok()?;
    let sigil = match var.class {
        RakuAstClass::ContextualizerItem => '$',
        RakuAstClass::ContextualizerList => '@',
        RakuAstClass::ContextualizerHash => '%',
        _ => return None,
    };
    Some((|| {
        let sequence = super::lower::named_child_or_positional(var)?;
        let sequential = super::lower::bool_field(node, "sequential")?;
        let assertion = node.class == RakuAstClass::RegexAssertionInterpolatedVar;
        // `@$ref`: the contextualizer holds the variable itself.
        if sequence.class == RakuAstClass::VarLexical {
            let name = positional_leaf(sequence)?;
            return match name.view() {
                ItemView::Str(name)
                    if name.len() > 1
                        && name.starts_with('$')
                        && name[1..]
                            .chars()
                            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-')) =>
                {
                    Ok(RegexNode::Extension(
                        RegexExtension::ContextualizedVariable {
                            sigil,
                            name: name[1..].to_string(),
                            sequential,
                            assertion,
                        },
                    ))
                }
                _ => Err(super::lower::unsupported(node)),
            };
        }
        let mut body = Vec::new();
        for field in &sequence.fields {
            let RakuAstFieldValue::Node(value) = &field.value else {
                return Err(super::lower::unsupported(node));
            };
            let statement =
                rakuast_node_of(value).ok_or_else(|| super::lower::unsupported(node))?;
            body.push(lower_stmt(names, statement)?);
        }
        // The assertion form carries no source field (rakudo's tree has none);
        // spell the code from its single expression.
        let code = if assertion {
            let mut exprs = body
                .iter()
                .filter(|stmt| !matches!(stmt, crate::ast::Stmt::SetLine(..)));
            match (exprs.next(), exprs.next()) {
                (Some(crate::ast::Stmt::Expr(expr)), None) => {
                    crate::regex_tree::expression_argument_source(expr)
                        .ok_or_else(|| super::lower::unsupported(node))?
                }
                _ => return Err(super::lower::unsupported(node)),
            }
        } else {
            super::regex_code::source_of(node)
        };
        Ok(RegexNode::Extension(
            RegexExtension::ContextualizedInterpolation {
                sigil,
                sequential,
                assertion,
                code: Box::new(RegexCode { code, body }),
                bare: false,
            },
        ))
    })())
}

/// The class of an interpolation, bare or written as an assertion.
// Cost: O(1).
fn interpolation_class(assertion: bool) -> RakuAstClass {
    if assertion {
        RakuAstClass::RegexAssertionInterpolatedVar
    } else {
        RakuAstClass::RegexInterpolation
    }
}

/// `$.x`, `@.x`, `@^w`, `<$^w>`: a variable whose value is computed. A bare
/// `$^w` is the tree's own node ([`lower_placeholder`]).
// Cost: O(n), n = length of the name.
fn lower_twigil_variable(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<RegexNode, ParseFailure>> {
    let var = super::lower::named_child(node, "var").ok()?;
    let assertion = node.class == RakuAstClass::RegexAssertionInterpolatedVar;
    let code = match var.class {
        RakuAstClass::VarAttributePublic => super::lower::leaf_str(var, "name").ok()?,
        RakuAstClass::VarLexical | RakuAstClass::VarDynamic if !assertion => {
            let name = super::lower::positional_leaf(var).ok()?;
            match name.view() {
                ItemView::Str(name) if name.starts_with('&') => name.to_string(),
                _ => return None,
            }
        }
        RakuAstClass::VarDeclarationPlaceholderPositional => {
            match super::placeholder::spelling(var).ok()? {
                ('$', _) if !assertion => return None,
                (sigil, name) => format!("{sigil}^{name}"),
            }
        }
        _ => return None,
    };
    let sigil = match code.chars().next()? {
        '&' => '$',
        sigil @ ('$' | '@') => sigil,
        _ => return None,
    };
    Some((|| {
        let expr = super::lower::lower_expr(names, var)?;
        Ok(RegexNode::Extension(
            RegexExtension::ContextualizedInterpolation {
                sigil,
                sequential: super::lower::bool_field(node, "sequential")?,
                assertion,
                code: Box::new(RegexCode {
                    code,
                    body: vec![crate::ast::Stmt::Expr(expr)],
                }),
                bare: true,
            },
        ))
    })())
}

/// `$^a`: an interpolated placeholder parameter.
fn lower_placeholder(node: &RakuAstNode) -> Option<Result<RegexNode, ParseFailure>> {
    let var = super::lower::named_child(node, "var").ok()?;
    if var.class != RakuAstClass::VarDeclarationPlaceholderPositional {
        return None;
    }
    Some((|| match super::placeholder::spelling(var)? {
        ('$', name) => Ok(RegexNode::Extension(RegexExtension::Placeholder {
            name,
            sequential: super::lower::bool_field(node, "sequential")?,
        })),
        _ => Err(super::lower::unsupported(node)),
    })())
}

/// A bare `$` interpolated immediately before a quote in a regex.
// Cost: O(1).
fn lower_anonymous(node: &RakuAstNode) -> Option<Result<RegexNode, ParseFailure>> {
    let var = super::lower::named_child(node, "var").ok()?;
    if var.class != RakuAstClass::VarDeclarationAnonymous {
        return None;
    }
    Some((|| {
        if super::lower::leaf_str(var, "scope")? != "state"
            || super::lower::leaf_str(var, "sigil")? != "$"
        {
            return Err(super::lower::unsupported(node));
        }
        Ok(RegexNode::Extension(
            RegexExtension::AnonymousInterpolation {
                sequential: super::lower::bool_field(node, "sequential")?,
            },
        ))
    })())
}

/// `<rx=$r>` / `<foo=[bao]>` / `<q=::(EXPR)>`: an alias over an assertion
/// that is no named subrule call (those are the tree's own `SubruleAlias`).
fn lower_alias(names: &NameScope, node: &RakuAstNode) -> Option<Result<RegexNode, ParseFailure>> {
    let assertion = super::lower::named_child(node, "assertion").ok()?;
    let symbolic_call = assertion.class == RakuAstClass::RegexAssertionNamed
        && super::lower::named_child(assertion, "name").is_ok_and(|name| {
            matches!(
                super::name_parts::name_shape(name),
                Some(super::name_parts::NameShape::Indirect { .. })
            )
        });
    if !symbolic_call
        && !matches!(
            assertion.class,
            RakuAstClass::RegexAssertionInterpolatedVar
                | RakuAstClass::RegexAssertionCallable
                | RakuAstClass::RegexAssertionCharClass
                | RakuAstClass::RegexAssertionInterpolatedBlock
                | RakuAstClass::RegexInterpolation
        )
    {
        return None;
    }
    Some((|| {
        Ok(RegexNode::Extension(RegexExtension::Alias {
            alias: super::lower::leaf_str(node, "name")?,
            assertion: Box::new(lower_regex_node(names, assertion)?),
        }))
    })())
}

/// `<name regex>` is a named assertion with a regex argument. The `before`
/// and `after` names remain the lookaround forms handled by the core lowerer.
fn lower_named_regex_arg(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<RegexNode, ParseFailure>> {
    let name = super::lower::named_child(node, "name")
        .and_then(super::lower::lower_regex_subrule_name)
        .ok()?;
    if matches!(name.as_str(), "before" | "after") {
        return None;
    }
    Some((|| {
        let regex_arg = super::lower::named_child(node, "regex-arg")?;
        Ok(RegexNode::Extension(RegexExtension::NamedRegexArg {
            name,
            regex_arg: Box::new(lower_regex_node(names, regex_arg)?),
        }))
    })())
}

fn lower_tilde(names: &NameScope, node: &RakuAstNode) -> Result<RegexExtension, ParseFailure> {
    let [goal, expr] = node.fields.as_slice() else {
        return Err(super::lower::unsupported(node));
    };
    let child = |field: &RakuAstField| -> Result<Box<RegexNode>, ParseFailure> {
        let RakuAstFieldValue::Node(value) = &field.value else {
            return Err(super::lower::unsupported(node));
        };
        let child = rakuast_node_of(value).ok_or_else(|| super::lower::unsupported(node))?;
        lower_regex_node(names, child).map(Box::new)
    };
    Ok(RegexExtension::Tilde {
        goal: child(goal)?,
        expr: child(expr)?,
    })
}

fn lower_statement(names: &NameScope, node: &RakuAstNode) -> Result<RegexExtension, ParseFailure> {
    let statement = node
        .fields
        .iter()
        .find(|f| f.name.is_none())
        .and_then(|f| match &f.value {
            RakuAstFieldValue::Node(value) => rakuast_node_of(value),
            _ => None,
        })
        .ok_or_else(|| super::lower::unsupported(node))?;
    super::pattern_declarations::note_clause();
    Ok(RegexExtension::Statement(Box::new(RegexCode {
        code: super::regex_code::source_of(node),
        body: vec![lower_stmt(names, statement)?],
    })))
}

/// The accessors of `Regex::Nested`, whose two positional children are
/// `goal` and `expr`.
// Cost: O(1).
pub(super) fn nested_accessor(node: &RakuAstNode, method: &str) -> Option<Item> {
    if node.class != RakuAstClass::RegexNested {
        return None;
    }
    let at = match method {
        "goal" => 0,
        "expr" => 1,
        _ => return None,
    };
    match &node.fields.get(at)?.value {
        RakuAstFieldValue::Node(value) => Some(value.clone()),
        _ => None,
    }
}

/// The text of a `< a \< \> >` word list as the quote holds it: `\\`, `\<`
/// and `\>` stand for the character after the backslash; any other backslash
/// stays (rakudo 2026.09: `< a \\ \< \> \x >` is `" a \ < > \x "`).
// Cost: O(n), n = length of the list.
fn unescape_words(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        match (c, chars.peek()) {
            ('\\', Some(&next @ ('\\' | '<' | '>'))) => {
                out.push(next);
                chars.next();
            }
            _ => out.push(c),
        }
    }
    out
}

/// The inverse of [`unescape_words`]: the spelling that reads back as `text`.
// Cost: O(n), n = length of the list.
fn escape_words(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        if matches!(c, '\\' | '<' | '>') {
            out.push('\\');
        }
        out.push(c);
    }
    out
}
