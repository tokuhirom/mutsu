//! Quoted string conversion and lowering, including ordered format processing.
use super::lower::{
    list_field, lower_block, lower_expr, lower_statement_sequence, named_child_or_positional,
    positional_leaf, unsupported,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, Stmt};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

const SOURCE_CLOSED_BLOCK_HEREDOC: &str = "source-closed-block-heredoc";

/// Keep the parser's lexical-scope diagnostic while exposing the public
/// interpolated string tree.
// Cost: O(n), n = heredoc content size.
pub(super) fn view_closed_block_heredoc(
    names: &NameScope,
    content: &str,
) -> Result<RakuAstNode, ParseFailure> {
    let mut quoted =
        super::view::view_expr(names, &crate::parser::interpolate_heredoc_content(content)?)?;
    if quoted.class != RakuAstClass::QuotedString {
        return Err(super::view::unsupported("closed-block heredoc contents"));
    }
    quoted.fields.push(super::view::leaf_field(
        Some(SOURCE_CLOSED_BLOCK_HEREDOC),
        Item::str(content.to_string()),
    ));
    Ok(quoted)
}

// Cost: O(1).
pub(super) fn is_source_field(field: &RakuAstField) -> bool {
    field.name == Some(SOURCE_CLOSED_BLOCK_HEREDOC)
}

// Cost: O(n), n = quoted-string expression size.
pub(super) fn view_format(names: &NameScope, args: &[Expr]) -> Result<RakuAstNode, ParseFailure> {
    view_processed(names, args, "format")
}

/// A shell quote's command run (`qx/echo hi/`, the `exec` processor): the
/// `QuotedString` of its command with `exec` first in its processors (#17950).
// Cost: O(n), n = the command's node size.
pub(super) fn view_exec(names: &NameScope, args: &[Expr]) -> Result<RakuAstNode, ParseFailure> {
    view_processed(names, args, "exec")
}

/// The quote `args`' one string is, with `processor` first in its processors.
// Cost: O(n), n = the string's node size.
fn view_processed(
    names: &NameScope,
    args: &[Expr],
    processor: &str,
) -> Result<RakuAstNode, ParseFailure> {
    let [string] = args else {
        return Err(super::view::unsupported("processed quote arguments"));
    };
    let mut quoted = super::view::view_expr(names, string)?;
    if quoted.class != RakuAstClass::QuotedString {
        return Err(super::view::unsupported("processed quote contents"));
    }
    if let Some(field) = quoted
        .fields
        .iter_mut()
        .find(|f| f.name == Some("processors"))
    {
        let RakuAstFieldValue::List(processors) = &mut field.value else {
            return Err(unsupported(&quoted));
        };
        processors.insert(0, Item::str_from(processor));
    } else {
        quoted.fields.insert(
            0,
            RakuAstField {
                name: Some("processors"),
                value: RakuAstFieldValue::List(vec![Item::str_from(processor)]),
            },
        );
    }
    Ok(quoted)
}

/// The processors and text of a word quote (`processors => <words val>` over one
/// literal segment), lowered through the parser's own `angle_words_expr`;
/// `None` for a string without processors. Any other processor list stays
/// the boundary.
// Cost: O(p), p = processors of the node.
pub(super) fn word_quote_content(
    node: &RakuAstNode,
) -> Result<Option<(bool, bool, String)>, ParseFailure> {
    let Some((quotewords, val)) = words_processors(node)? else {
        return Ok(None);
    };
    let [segment] = list_field(node, "segments")? else {
        return Err(unsupported(node));
    };
    let ItemView::RakuAst(segment) = segment.view() else {
        return Err(unsupported(node));
    };
    if segment.class != RakuAstClass::StrLiteral {
        return Err(unsupported(node));
    }
    match positional_leaf(segment)?.view() {
        ItemView::Str(text) => Ok(Some((quotewords, val, text.to_string()))),
        _ => Err(unsupported(node)),
    }
}

/// `(quotewords, val)` for a word quote's processors; `None` for a string
/// without processors.
// Cost: O(p), p = processors of the node.
fn words_processors(node: &RakuAstNode) -> Result<Option<(bool, bool)>, ParseFailure> {
    if !node.fields.iter().any(|f| f.name == Some("processors")) {
        return Ok(None);
    }
    let processors = list_field(node, "processors")?;
    let names: Vec<_> = processors.iter().filter_map(|p| p.as_str()).collect();
    if processors.is_empty() {
        return Ok(None);
    }
    Ok(Some(match names.as_slice() {
        ["words", "val"] => (false, true),
        ["words"] => (false, false),
        ["quotewords", "val"] => (true, true),
        ["quotewords"] => (true, false),
        _ => return Err(unsupported(node)),
    }))
}

/// `Some(val)` for a `quotewords` string whose segments are not one literal
/// run: an interpolating word quote (see `word_quote`).
// Cost: O(p), p = processors of the node.
fn interpolating_words(
    node: &RakuAstNode,
    segments: &[Item],
) -> Result<Option<bool>, ParseFailure> {
    if !node.fields.iter().any(|f| f.name == Some("processors")) {
        return Ok(None);
    }
    let processors = list_field(node, "processors")?;
    let names: Vec<_> = processors.iter().filter_map(|p| p.as_str()).collect();
    let val = match names.as_slice() {
        ["quotewords", "val"] => true,
        ["quotewords"] => false,
        _ => return Ok(None),
    };
    let one_literal = matches!(segments, [s]
        if matches!(s.view(), ItemView::RakuAst(seg) if seg.class == RakuAstClass::StrLiteral));
    Ok((!one_literal).then_some(val))
}

/// The body `content` of a heredoc as finalized code: the unit of a converted
/// tree is not finalized after its lowering. `None` for a body that does not
/// parse, which is reported where it compiles.
// Cost: O(n), n = length of `content`.
fn heredoc_body(names: &NameScope, content: &str) -> Option<Expr> {
    let body = crate::parser::interpolate_heredoc_content(content).ok()?;
    let mut unit = super::frontend::finish_unit_in(names, vec![Stmt::Expr(body)]).ok()?;
    match (unit.pop(), unit.is_empty()) {
        (Some(Stmt::Expr(body)), true) => Some(body),
        _ => None,
    }
}

// Cost: O(n), n = quoted-string node size.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    if let Some(field) = node
        .fields
        .iter()
        .find(|field| field.name == Some(SOURCE_CLOSED_BLOCK_HEREDOC))
    {
        let RakuAstFieldValue::Node(content) = &field.value else {
            return Err(unsupported(node));
        };
        let ItemView::Str(content) = content.view() else {
            return Err(unsupported(node));
        };
        // The count is not kept; one closed block is what the field records.
        let body = heredoc_body(names, content).map(Box::new);
        return Ok(Expr::HeredocInterpolation(content.to_string(), 1, body));
    }
    if let Some(literal) = crate::rakuast::nf_quote::lower(node) {
        return literal;
    }
    if node
        .fields
        .iter()
        .any(|field| field.name == Some("processors"))
    {
        let processors = list_field(node, "processors")?;
        // `heredoc` removes the margin, which the node's text no longer has.
        if processors.iter().any(|p| p.as_str() == Some("heredoc")) {
            let mut plain = node.clone();
            for field in &mut plain.fields {
                if let RakuAstFieldValue::List(processors) = &mut field.value
                    && field.name == Some("processors")
                {
                    processors.retain(|p| p.as_str() != Some("heredoc"));
                }
            }
            return lower(names, &plain);
        }
        let first = processors.first().and_then(Item::as_str);
        if matches!(first, Some("format" | "exec")) {
            let wrap = if first == Some("exec") {
                crate::ast::quote_processing::exec
            } else {
                crate::ast::quote_processing::format
            };
            let mut contents = node.clone();
            let field = contents
                .fields
                .iter_mut()
                .find(|field| field.name == Some("processors"))
                .ok_or_else(|| unsupported(node))?;
            let RakuAstFieldValue::List(processors) = &mut field.value else {
                return Err(unsupported(node));
            };
            // The first processor was checked above; take only its own list.
            *processors = processors.iter().skip(1).cloned().collect();
            return Ok(wrap(lower_contents(names, &contents)?));
        }
    }
    lower_contents(names, node)
}

/// `q:v//`: the empty string under the `val` processor alone.
// Cost: O(1).
pub fn empty_val_quote() -> RakuAstNode {
    let mut node = super::view::quoted_string(Item::str(String::new()));
    node.fields.insert(
        0,
        RakuAstField {
            name: Some("processors"),
            value: RakuAstFieldValue::List(vec![Item::str("val".to_string())]),
        },
    );
    node
}

// Cost: O(n), n = segments and their expression sizes.
fn lower_contents(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let segments = list_field(node, "segments")?;
    // `q:v/3/`: the string through `val`, without splitting it into words.
    if node.fields.iter().any(|f| f.name == Some("processors"))
        && matches!(list_field(node, "processors")?, [only] if only.as_str() == Some("val"))
    {
        let mut plain = node.clone();
        plain.fields.retain(|f| f.name != Some("processors"));
        return Ok(super::quoted_word_val(lower_expr(names, &plain)?));
    }
    if let Some(val) = interpolating_words(node, segments)? {
        return super::word_quote::lower(names, node, val);
    }
    // `<a <b c> d>`: literal runs around nested quotes are the text they
    // spell (#18457).
    if let Ok(Some((false, val))) = words_processors(node)
        && let Some(content) = super::nested_words::joined(segments)
    {
        return Ok(if val {
            crate::parser::angle_words_expr(&content)
        } else {
            super::word_list::lower_word_quote(false, val, &content)
        });
    }
    // `qqw/a $x/`: the interpolated string, split into words at run time.
    if node.fields.iter().any(|f| f.name == Some("processors"))
        && let Some(val) = super::word_quote::interpolating_plain_words(node, segments)
    {
        let mut plain = node.clone();
        plain.fields.retain(|f| f.name != Some("processors"));
        return Ok(super::word_list::lower_words_atom(
            lower_expr(names, &plain)?,
            val,
        ));
    }
    if let Some((quotewords, val, content)) = word_quote_content(node)? {
        // `<…>` keeps its own lowering (a lone numeric word is a
        // literal term there).
        return Ok(if !quotewords && val {
            crate::parser::angle_words_expr(&content)
        } else {
            super::word_list::lower_word_quote(quotewords, val, &content)
        });
    }
    if segments.len() == 1
        && let ItemView::RakuAst(seg) = segments[0].view()
        && seg.class == RakuAstClass::StrLiteral
    {
        return Ok(Expr::Literal(crate::ast::Literal::from(positional_leaf(
            seg,
        )?)));
    }
    // A multi-segment (interpolated) string -> StringInterpolation of the
    // lowered segments (`StrLiteral` runs and interpolated terms alike).
    let mut parts = Vec::with_capacity(segments.len());
    for s in segments {
        let ItemView::RakuAst(seg) = s.view() else {
            return Err(unsupported(node));
        };
        // An interpolated code block (`"a{ $x }b"`) is a `Block`
        // segment, but as a *segment* it is evaluated, not a closure
        // value. mutsu spells that `DoStmt(Block)`; lowering it through
        // the ordinary expression path would build a closure and
        // interpolate its stringification instead of its result.
        if seg.class == RakuAstClass::Block {
            parts.push(Expr::DoStmt(Box::new(Stmt::Block(lower_block(
                names, seg,
            )?))));
            continue;
        }
        // `"a$(EXPR)b"` is the parser's `DoStmt(Expr(EXPR))`.
        if seg.class == RakuAstClass::ContextualizerItem
            && let Some(contents) = super::contextualizer::lower_segment(names, seg)?
        {
            parts.push(Expr::DoStmt(Box::new(Stmt::Expr(contents))));
            continue;
        }
        // `"a$(my $x = 1; $x)b"`: the parser's scope-transparent block.
        if seg.class == RakuAstClass::ContextualizerItem
            && let Ok(sequence) = named_child_or_positional(seg)
            && sequence.class == RakuAstClass::StatementSequence
            && sequence.fields.len() > 1
        {
            parts.push(Expr::desugar_block(lower_statement_sequence(
                names, sequence,
            )?));
            continue;
        }
        parts.push(lower_expr(names, seg)?);
    }
    Ok(Expr::StringInterpolation(parts))
}
