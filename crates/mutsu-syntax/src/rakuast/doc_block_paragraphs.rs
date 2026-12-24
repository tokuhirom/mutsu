//! `RakuAST::Doc::Block.from-paragraphs(:@paragraphs, ...)`: rakudo 2026.11's
//! constructor in `src/core.c/RakuAST/Fixups.rakumod`. The block is built by
//! `new` from the other arguments; each string paragraph loses the block's
//! margin (`!marginalize`) and is then interpreted by the block's type:
//! verbatim (`comment`, `data`, `ignore`), formatting codes only (`code`,
//! `input`, `output` and any other type), a table (`table`, `numtable`), or
//! text with implicit code blocks (`defn` after its lemma, `item`, `pod`,
//! ...). Nodes among the paragraphs are kept as they are (#18981).

use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};

/// The types whose paragraphs hold implicit code blocks.
const IMPLICIT: &[&str] = &[
    "cell", "defn", "item", "nested", "pod", "rakudoc", "section",
];

/// `Doc::Block.from-paragraphs(:@paragraphs, *%_)`.
// Cost: O(a + n), a = arguments, n = size of the paragraphs.
pub fn from_paragraphs(args: &[Item]) -> Result<Item, ParseFailure> {
    build(args, None)
}

/// [`from_paragraphs`] for `$=pod`: a table is read whatever its text is, and
/// one rakudo does not take is its error. `config` holds the block's pairs.
// Cost: O(a + n), a = arguments, n = size of the paragraphs.
pub(super) fn from_paragraphs_total(
    args: &[Item],
    config: Vec<Item>,
) -> Result<Item, ParseFailure> {
    build(args, Some(config))
}

// Cost: O(a + n), a = arguments, n = size of the paragraphs.
fn build(args: &[Item], config: Option<Vec<Item>>) -> Result<Item, ParseFailure> {
    let total = config.is_some();
    let mut raw = Vec::new();
    let mut rest = Vec::with_capacity(args.len());
    for arg in args {
        match arg.view() {
            ItemView::Pair(key, value) if key.as_str() == Some("paragraphs") => {
                raw = items(value);
            }
            _ => rest.push(arg.clone()),
        }
    }
    let block =
        super::named_ctor::construct("RakuAST::Doc::Block", &rest).unwrap_or_else(|| {
            Err(ParseFailure::new(
                "RakuAST::Doc::Block.new is not available",
            ))
        })?;
    let ItemView::RakuAst(node) = block.view() else {
        return Ok(block);
    };
    let mut node = (*node).clone();
    if let Some(config) = config.filter(|config| !config.is_empty()) {
        super::doc_block_edit::set_config(&mut node, &Item::array(config))?;
    }
    let paragraphs = marginalize(&str_field(&node, "margin"), raw)?;
    let kind = str_field(&node, "type");
    let mut out = Vec::new();
    match kind.as_str() {
        "comment" | "data" | "ignore" => out = paragraphs,
        "table" | "numtable" if paragraphs.first().is_some_and(is_str) => {
            table(&mut node, &paragraphs, total, &mut out)?;
        }
        "table" | "numtable" if total && paragraphs.is_empty() => {
            return Err(ParseFailure::new(super::pod_table::NO_DATA));
        }
        "table" | "numtable" => out = paragraphs,
        "defn" | "numdefn" => {
            let mut parts = paragraphs.into_iter();
            if let Some(first) = parts.next() {
                let mut rest_parts = Vec::new();
                match first.as_str() {
                    Some(text) => {
                        let (lemma, body) = match text.split_once('\n') {
                            Some((lemma, body)) => (lemma.to_string(), Some(body.to_string())),
                            None => (text.to_string(), None),
                        };
                        out.push(Item::str(lemma));
                        if let Some(body) = body {
                            rest_parts.push(Item::str(body));
                        }
                    }
                    None => out.push(first),
                }
                rest_parts.extend(parts);
                implicit_code_blocks(&rest_parts, &mut out)?;
            }
        }
        k if IMPLICIT.contains(&k) => implicit_code_blocks(&paragraphs, &mut out)?,
        _ => {
            out = paragraphs
                .into_iter()
                .map(|p| from_string_value(&p))
                .collect::<Result<_, _>>()?
        }
    }
    for paragraph in out {
        super::doc_block_edit::add_paragraph(&mut node, &paragraph)?;
    }
    Ok(Item::rakuast(Box::new(node)))
}

/// The items of a list argument, or the argument itself.
// Cost: O(n), n = items.
fn items(value: &Item) -> Vec<Item> {
    value.as_list_items().map_or_else(
        || vec![value.clone()],
        |items| items.iter().map(|i| i.deref_container()).collect(),
    )
}

// Cost: O(1).
fn is_str(value: &Item) -> bool {
    value.as_str().is_some()
}

/// The text of the leaf field `name`, empty when absent.
// Cost: O(f), f = fields of the node.
fn str_field(node: &RakuAstNode, name: &str) -> String {
    node.fields
        .iter()
        .find(|f| f.name == Some(name))
        .and_then(|f| match &f.value {
            RakuAstFieldValue::Node(v) => v.as_str().map(str::to_string),
            _ => None,
        })
        .unwrap_or_default()
}

/// Rakudo's `Str.leading-whitespace`.
// Cost: O(w), w = the leading whitespace.
fn leading_ws(line: &str) -> &str {
    let end = line
        .char_indices()
        .find(|(_, c)| !c.is_whitespace())
        .map_or(line.len(), |(i, _)| i);
    &line[..end]
}

/// `.substr($n)`: `line` without its first `n` characters.
// Cost: O(n).
fn after_chars(line: &str, n: usize) -> &str {
    line.char_indices().nth(n).map_or("", |(i, _)| &line[i..])
}

/// `!marginalize(@raw)`: each line of a string paragraph loses `margin`'s
/// width of leading whitespace; a blank line becomes `"\n"`; a line with too
/// little whitespace dies, as rakudo does.
// Cost: O(n), n = size of the paragraphs.
fn marginalize(margin: &str, raw: Vec<Item>) -> Result<Vec<Item>, ParseFailure> {
    let width = margin.chars().count();
    if width == 0 {
        return Ok(raw);
    }
    raw.into_iter()
        .map(|paragraph| {
            if matches!(paragraph.view(), ItemView::RakuAst(_)) {
                return Ok(paragraph);
            }
            let text = paragraph.to_string_value();
            let mut out = String::with_capacity(text.len());
            for line in text.split_inclusive('\n') {
                if leading_ws(line).chars().count() >= width {
                    out.push_str(after_chars(line, width));
                } else if line.chars().all(char::is_whitespace) {
                    out.push('\n');
                } else {
                    return Err(ParseFailure::new(format!(
                        "'{}'\n    does not have enough whitespace to allow for a margin of {width} positions",
                        line.strip_suffix('\n').unwrap_or(line)
                    )));
                }
            }
            Ok(Item::str(out))
        })
        .collect()
}

/// `Paragraph.from-string($text)` of a string paragraph; a node stays.
// Cost: O(n), n = length of the text.
fn from_string_value(paragraph: &Item) -> Result<Item, ParseFailure> {
    match paragraph.as_str() {
        Some(text) => super::doc_edit::paragraph_from_text(text),
        None => Ok(paragraph.clone()),
    }
}

/// The leading whitespace of a paragraph: of a block, that of its first
/// paragraph (`""` when it has none).
// Cost: O(w + d), w = the whitespace, d = depth of the first paragraph.
fn node_leading_ws(paragraph: &Item) -> String {
    match paragraph.view() {
        ItemView::RakuAst(node) => match node.class {
            RakuAstClass::DocBlock => node
                .fields
                .iter()
                .find(|f| f.name == Some("paragraphs"))
                .and_then(|f| match &f.value {
                    RakuAstFieldValue::List(items) => items.first(),
                    _ => None,
                })
                .map(node_leading_ws)
                .unwrap_or_default(),
            RakuAstClass::DocParagraph => super::doc_edit::leading_whitespace(node)
                .as_str()
                .map(str::to_string)
                .unwrap_or_default(),
            _ => String::new(),
        },
        ItemView::Str(_) => leading_ws(&paragraph.to_string_value()).to_string(),
        _ => String::new(),
    }
}

/// `!interpret-implicit-code-blocks(@paragraphs)`: lines indented deeper than
/// the text around them become `implicit-code` blocks, the rest paragraphs.
// Cost: O(n), n = size of the paragraphs.
fn implicit_code_blocks(paragraphs: &[Item], out: &mut Vec<Item>) -> Result<(), ParseFailure> {
    let mut ws = String::new();
    let mut offset = 0usize;
    let mut lines: Vec<String> = Vec::new();
    let mut codes: Vec<String> = Vec::new();
    let add_lines = |lines: &mut Vec<String>, out: &mut Vec<Item>| {
        if !lines.is_empty() {
            out.push(super::doc_edit::paragraph_from_text(&lines.concat())?);
            lines.clear();
        }
        Ok::<(), ParseFailure>(())
    };
    let add_codes = |codes: &mut Vec<String>, ws: &str, out: &mut Vec<Item>| {
        if !codes.is_empty() {
            let paragraph = super::doc_edit::paragraph_from_text(&codes.concat())?;
            out.push(implicit_code(ws, paragraph));
            codes.clear();
        }
        Ok::<(), ParseFailure>(())
    };
    for paragraph in paragraphs {
        let Some(text) = paragraph.as_str() else {
            add_codes(&mut codes, &ws, out)?;
            add_lines(&mut lines, out)?;
            ws = node_leading_ws(paragraph);
            offset = ws.chars().count();
            out.push(paragraph.clone());
            continue;
        };
        for line in text.split_inclusive('\n') {
            if line.chars().all(char::is_whitespace) {
                if codes.is_empty() {
                    lines.push("\n".to_string());
                } else {
                    codes.push("\n".to_string());
                }
            } else if leading_ws(line) == ws
                || (!lines.is_empty() && lines.last().is_some_and(|l| l != "\n"))
            {
                if codes.is_empty() {
                    lines.push(line.trim_start().to_string());
                } else {
                    codes.push(after_chars(line, offset).to_string());
                }
            } else {
                let line_ws = leading_ws(line).to_string();
                let leading = line_ws.chars().count();
                if leading > offset {
                    add_lines(&mut lines, out)?;
                    if codes.is_empty() {
                        ws = line_ws;
                        offset = leading;
                    }
                    codes.push(after_chars(line, offset).to_string());
                } else if leading > 0 {
                    add_codes(&mut codes, &ws, out)?;
                    ws = line_ws;
                    offset = leading;
                    codes.push(after_chars(line, offset).to_string());
                } else {
                    add_codes(&mut codes, &ws, out)?;
                    ws = line_ws;
                    offset = leading;
                    lines.push(line.trim_start().to_string());
                }
            }
        }
        add_lines(&mut lines, out)?;
    }
    add_codes(&mut codes, &ws, out)?;
    add_lines(&mut lines, out)?;
    Ok(())
}

/// `Doc::Block.new(:margin($ws), :type<implicit-code>, :paragraphs(...))`.
// Cost: O(1).
fn implicit_code(ws: &str, paragraph: Item) -> Item {
    let leaf = |name: &'static str, value: Item| RakuAstField {
        name: Some(name),
        value: RakuAstFieldValue::Node(value),
    };
    let mut fields = Vec::with_capacity(3);
    if !ws.is_empty() {
        fields.push(leaf("margin", Item::str(ws.to_string())));
    }
    fields.push(leaf("type", Item::str("implicit-code".to_string())));
    fields.push(RakuAstField {
        name: Some("paragraphs"),
        value: RakuAstFieldValue::List(vec![paragraph]),
    });
    Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::DocBlock,
        fields,
    }))
}

/// `!interpret-as-table(@paragraphs)`: the rows and dividers of the table the
/// paragraphs spell, and `:header-row(0)` when the legacy heuristic finds a
/// header and none was configured.
// Cost: O(n), n = size of the paragraphs.
fn table(
    node: &mut RakuAstNode,
    paragraphs: &[Item],
    total: bool,
    out: &mut Vec<Item>,
) -> Result<(), ParseFailure> {
    let text: String = paragraphs.iter().map(Item::to_string_value).collect();
    let lines: Vec<&str> = text.lines().collect();
    let table = if total {
        crate::rakuast::pod_table::read_total(&lines).map_err(ParseFailure::new)?
    } else {
        crate::rakuast::pod_table::read(&lines)
    };
    let Some(table) = table else {
        return Ok(());
    };
    if total {
        table.check()?;
    }
    for part in table.parts {
        out.push(match part {
            crate::rakuast::pod_table::TablePart::Row(row) => {
                Item::rakuast(Box::new(crate::rakuast::pod_table::row_node(&row)))
            }
            crate::rakuast::pod_table::TablePart::Separator(text) => Item::str(text),
        });
    }
    let configured = super::doc_block_edit::config_keys(node)
        .as_list_items()
        .is_some_and(|keys| keys.iter().any(|k| k.as_str() == Some("header-row")));
    if table.header_row && !configured {
        let zero = Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::IntLiteral,
            fields: vec![RakuAstField {
                name: None,
                value: RakuAstFieldValue::Node(Item::int(0)),
            }],
        }));
        let key = Item::str("header-row".to_string());
        // `add-config` refuses only a non-block or a non-Str key.
        let _ = super::doc_block_edit::add_config(node, &key, &zero);
    }
    Ok(())
}
