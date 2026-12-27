//! Every Pod block of a source, for `$=pod` (#23532).
//!
//! A port of the `doc-block` rules of rakudo 2026.11's `Raku::Grammar` and of
//! their actions: a block is read from the text into its margin, type, level,
//! configuration and raw paragraphs, and
//! [`doc_block_paragraphs`](super::doc_block_paragraphs) (rakudo's
//! `Doc::Block.from-paragraphs`) makes the `RakuAST::Doc::Block` of them.
//!
//! [`pod_blocks`](super::pod_blocks) places the blocks of a `.AST` between its
//! statements and leaves out what it cannot give exactly. This reader takes
//! every block. Where rakudo refuses the program (an unclosed block, text
//! after a configuration) the parser reports it, so the reader only has to go
//! on. A configuration is kept as written: each pair of the node's `config`
//! holds the colonpair's own text, which the interpreter evaluates.

use super::{RakuAstClass, doc_block_edit, doc_block_paragraphs};
use crate::ast::parse_failure::ParseFailure;
use crate::parser::unit_layout::Layout;
use crate::rakuast::{Item, ItemView};

pub mod words;
pub use words::directive_of_line;
use words::{
    DIRECTIVES, VERBATIM, colonpair, identifier_len, is_blank, split_level, strip_numbered,
};

/// The value of the colonpair `text` of a configuration, as a node; `None`
/// when it does not parse.
// Cost: O(n), n = length of the text, plus the parse.
pub fn pair_value(text: &str) -> Option<super::RakuAstNode> {
    super::pod_blocks::pair_value(text)
}

/// A block of a source and the bytes it was read from.
pub struct UnitBlock {
    /// The `RakuAST::Doc::Block`.
    pub node: Item,
    pub from: usize,
    pub to: usize,
}

/// The Pod blocks of `source`, the code of a unit, in order. A block rakudo
/// refuses is left out: the parser reports it (see [`check`]), unless its
/// lines are the text of a string.
// Cost: O(n * d), n = length of the source, d = depth of the blocks.
pub fn read(source: &str) -> Vec<UnitBlock> {
    read_each(source, None, |_| Ok(())).unwrap_or_default()
}

/// [`read`] for the code of a parsed unit, whose directives are at the places
/// of `layout`.
// Cost: O(n * d), n = length of the source, d = depth of the blocks.
pub fn read_laid_out(source: &str, layout: &Layout) -> Vec<UnitBlock> {
    read_each(source, Some(layout), |_| Ok(())).unwrap_or_default()
}

/// The error rakudo has for a block of `source`: a formatting code without
/// its end, a table without data or with mixed column separators.
// Cost: O(n * d), n = length of the source, d = depth of the blocks.
pub fn check(source: &str) -> Result<(), ParseFailure> {
    read_each(source, None, Err).map(drop)
}

/// [`read`], an unreadable block handed to `refused`.
// Cost: O(n * d), n = length of the source, d = depth of the blocks.
fn read_each(
    source: &str,
    layout: Option<&Layout>,
    refused: impl Fn(ParseFailure) -> Result<(), ParseFailure>,
) -> Result<Vec<UnitBlock>, ParseFailure> {
    let reader = Reader { source };
    let mut blocks = Vec::new();
    let mut at = 0;
    while at < source.len() {
        let directive = reader
            .directive(at)
            .filter(|_| layout.is_none_or(|layout| layout.has_pod_at(at)));
        let Some((margin, name, rest)) = directive else {
            at = reader.next_line(at);
            continue;
        };
        match reader.block(at, margin, name, rest) {
            Ok(Some((node, to))) => {
                blocks.push(UnitBlock { node, from: at, to });
                at = to;
            }
            Ok(None) => at = reader.next_line(at),
            Err(why) => {
                refused(why)?;
                at = reader.next_line(at);
            }
        }
    }
    Ok(blocks)
}

/// The end of the header of the directive `name`, `rest` being the text after
/// that name: its line, and the `=   :key` lines that go on with its
/// configuration. `None` when the header holds text that is no part of it,
/// which rakudo refuses (`=begin foo x`, `=config head1 x`, `=alias FOO`).
// Cost: O(n), n = length of the header.
pub fn header_end(name: &str, rest: &str, margin: &str) -> Option<usize> {
    let reader = Reader { source: rest };
    let line = reader.line(0);
    let text = line.trim_start_matches(is_blank);
    let blanks = line.len() - text.len();
    let word = match name {
        "begin" | "for" | "alias" => identifier_len(text)?,
        "place" if !text.starts_with(':') => text.find(is_blank).unwrap_or(text.len()),
        _ => identifier_len(text).unwrap_or(0),
    };
    if name == "alias" {
        let defined = &text[word..];
        return (defined.starts_with(is_blank) && !defined.trim().is_empty()).then_some(line.len());
    }
    let (_, at) = reader.config(blanks + word, margin);
    let left = reader.line(at);
    left.trim().is_empty().then_some(at + left.len())
}

/// How a block was written.
#[derive(Clone, Copy)]
enum Form {
    Delimited,
    For,
    Abbreviated,
    Directive,
}

/// A block before its paragraphs are interpreted.
struct Raw<'a> {
    margin: &'a str,
    /// The type as written, its level included.
    name: &'a str,
    form: Form,
    config: Vec<Item>,
}

impl Raw<'_> {
    /// The node of the block with these paragraphs.
    // Cost: O(n), n = size of the paragraphs.
    fn finish(self, paragraphs: Vec<Item>) -> Result<Item, ParseFailure> {
        let (kind, level) = split_level(self.name);
        let pair = |name: &str, value: Item| Item::pair(name.to_string(), value);
        let mut args = vec![
            pair("margin", Item::str(self.margin.to_string())),
            pair("type", Item::str(kind.to_string())),
            pair("level", Item::int(level)),
            pair("paragraphs", Item::array(paragraphs)),
        ];
        let flag = match self.form {
            Form::Delimited => None,
            Form::For => Some("for"),
            Form::Abbreviated => Some("abbreviated"),
            Form::Directive => Some("directive"),
        };
        args.extend(flag.map(|flag| pair(flag, Item::TRUE)));
        doc_block_paragraphs::from_paragraphs_total(&args, self.config)
    }
}

struct Reader<'a> {
    source: &'a str,
}

impl<'a> Reader<'a> {
    /// The offset of the line after the one that holds `at`.
    // Cost: O(l), l = length of the line.
    fn next_line(&self, at: usize) -> usize {
        self.source[at..]
            .find('\n')
            .map_or(self.source.len(), |end| at + end + 1)
    }

    /// The text of the line from `at`, without its newline.
    // Cost: O(l), l = length of the line.
    fn line(&self, at: usize) -> &'a str {
        let line = &self.source[at..self.next_line(at)];
        let line = line.strip_suffix('\n').unwrap_or(line);
        line.strip_suffix('\r').unwrap_or(line)
    }

    /// The directive of the line at `at`: its indentation, its name and the
    /// offset after the name.
    // Cost: O(l), l = length of the line.
    fn directive(&self, at: usize) -> Option<(&'a str, &'a str, usize)> {
        let line = self.line(at);
        let (margin, name, rest) = directive_of_line(line)?;
        Some((margin, name, at + line.len() - rest.len()))
    }

    /// The first offset from `at` whose line is not blank.
    // Cost: O(b), b = length of the blank lines.
    fn skip_blank_lines(&self, mut at: usize) -> usize {
        while at < self.source.len() && self.line(at).trim().is_empty() {
            at = self.next_line(at);
        }
        at
    }

    /// The colonpairs from `at` on (`= :key` lines included) as `config`
    /// pairs, and the offset after the last.
    // Cost: O(c), c = length of the configuration.
    fn config(&self, mut at: usize, margin: &str) -> (Vec<Item>, usize) {
        let mut pairs = Vec::new();
        loop {
            let rest = &self.source[at..];
            let mut text = rest.trim_start_matches(is_blank);
            let mut spaced = text.len() < rest.len();
            // A continuation line: the margin, a `=`, then more pairs.
            if let Some(more) = text
                .strip_prefix('\n')
                .or_else(|| text.strip_prefix("\r\n"))
                .and_then(|line| line.strip_prefix(margin))
                .and_then(|line| line.strip_prefix('='))
            {
                text = more.trim_start_matches(is_blank);
                spaced = text.len() < more.len();
            }
            let Some((key, len)) = spaced.then(|| colonpair(text)).flatten() else {
                return (pairs, at);
            };
            pairs.push(Item::pair(
                key.to_string(),
                Item::str(text[..len].to_string()),
            ));
            at = self.source.len() - text.len() + len;
        }
    }

    /// The block of the directive `name` on the line at `at`, `rest` being
    /// the offset after the name, and the offset it ends at. `None` for a
    /// line that begins no block (a stray `=end`).
    // Cost: O(n * d), n = length of the block, d = its depth.
    fn block(
        &self,
        at: usize,
        margin: &'a str,
        name: &'a str,
        rest: usize,
    ) -> Result<Option<(Item, usize)>, ParseFailure> {
        match name {
            "end" | "finish" => Ok(None),
            "begin" | "for" => {
                let line = &self.source[rest..at + self.line(at).len()];
                let kind = line.trim_start_matches(is_blank);
                let Some(len) = identifier_len(kind).filter(|_| kind.len() < line.len()) else {
                    return Ok(None);
                };
                let after = rest + line.len() - kind.len() + len;
                let kind = &kind[..len];
                if name == "begin" {
                    self.delimited(margin, kind, after).map(Some)
                } else {
                    self.paragraph(margin, kind, after, Form::For).map(Some)
                }
            }
            "alias" => self.alias(rest).map(Some),
            _ if DIRECTIVES.contains(&name) => self.simple_directive(margin, name, rest).map(Some),
            "formula" => self.formula(margin, rest).map(Some),
            _ => self
                .paragraph(margin, name, rest, Form::Abbreviated)
                .map(Some),
        }
    }

    /// A `=for TYPE` or `=TYPE` block: the rest of its line and the lines up
    /// to a blank one or a directive.
    // Cost: O(n), n = length of the block.
    fn paragraph(
        &self,
        margin: &'a str,
        name: &'a str,
        rest: usize,
        form: Form,
    ) -> Result<(Item, usize), ParseFailure> {
        let mut config = Vec::new();
        let mut at = rest;
        if let Some(after) = strip_numbered(&self.source[at..]) {
            config.push(Item::pair(
                "numbered".to_string(),
                Item::str(":1numbered".to_string()),
            ));
            at = self.source.len() - after.len();
        }
        if matches!(form, Form::For) {
            let (pairs, after) = self.config(at, margin);
            config.extend(pairs);
            at = after;
        }
        let mut text = String::new();
        let header = self.line(at).trim_start_matches(is_blank);
        let mut next = self.next_line(at);
        if !header.is_empty() {
            text.push_str(margin);
            text.push_str(header);
            if self.source[..next].ends_with('\n') {
                text.push('\n');
            }
        }
        while next < self.source.len() {
            let line = self.line(next);
            let belongs = line.starts_with(margin)
                && !line.trim().is_empty()
                && directive_of_line(line).is_none();
            if !belongs {
                break;
            }
            text.push_str(line);
            next = self.push_newline(next, &mut text);
        }
        while next < self.source.len() && self.line(next).is_empty() {
            next = self.push_newline(next, &mut text);
        }
        let paragraphs = if text.is_empty() {
            Vec::new()
        } else {
            vec![Item::str(text)]
        };
        let raw = Raw {
            margin,
            name,
            form,
            config,
        };
        Ok((raw.finish(paragraphs)?, next))
    }

    /// End a line copied from `at` as the source does; the next line's
    /// offset.
    // Cost: O(l), l = length of the line.
    fn push_newline(&self, at: usize, text: &mut String) -> usize {
        let next = self.next_line(at);
        if self.source[..next].ends_with('\n') {
            text.push('\n');
        }
        next
    }

    /// A `=begin TYPE` block.
    // Cost: O(n * d), n = length of the block, d = its depth.
    fn delimited(
        &self,
        margin: &'a str,
        name: &'a str,
        rest: usize,
    ) -> Result<(Item, usize), ParseFailure> {
        let (config, at) = self.config(rest, margin);
        let body = self.next_line(at);
        let raw = Raw {
            margin,
            name,
            form: Form::Delimited,
            config,
        };
        if VERBATIM.contains(&name) || name == "ignore" {
            let from = if name == "ignore" {
                body
            } else {
                self.skip_blank_lines(body)
            };
            let mut at = from;
            while at < self.source.len() && !self.ends(at, margin, name) {
                at = self.next_line(at);
            }
            let text = &self.source[from..at];
            let paragraphs = if text.is_empty() {
                Vec::new()
            } else {
                vec![Item::str(text.replace("\r\n", "\n"))]
            };
            return Ok((raw.finish(paragraphs)?, self.next_line(at)));
        }
        let mut at = self.skip_blank_lines(body);
        let mut paragraphs = Vec::new();
        while at < self.source.len() && !self.ends(at, margin, name) {
            let Some((inner_margin, inner, rest)) = self.directive(at) else {
                let next = self.text(at);
                let text = &self.source[at..next];
                paragraphs.push(Item::str(text.replace("\r\n", "\n")));
                at = next;
                continue;
            };
            at = match self.block(at, inner_margin, inner, rest)? {
                Some((node, next)) => {
                    paragraphs.push(node);
                    self.skip_blank_lines(next)
                }
                None => self.next_line(at),
            };
        }
        Ok((raw.finish(paragraphs)?, self.next_line(at)))
    }

    /// Whether the line at `at` is the `=end` of the `name` block written at
    /// `margin`.
    // Cost: O(l), l = length of the line.
    fn ends(&self, at: usize, margin: &str, name: &str) -> bool {
        self.directive(at).is_some_and(|(indent, directive, rest)| {
            directive == "end"
                && indent == margin
                && self.source[rest..at + self.line(at).len()].trim() == name
        })
    }

    /// The offset after the lines of text from `at` and the blank ones that
    /// follow them.
    // Cost: O(n), n = length of the text.
    fn text(&self, mut at: usize) -> usize {
        while at < self.source.len() {
            let line = self.line(at);
            if line.trim().is_empty() || directive_of_line(line).is_some() {
                break;
            }
            at = self.next_line(at);
        }
        self.skip_blank_lines(at)
    }

    /// `=alias NAME text`, on one line.
    // Cost: O(l), l = length of the line.
    fn alias(&self, rest: usize) -> Result<(Item, usize), ParseFailure> {
        let text = self.line(rest).trim_start_matches(is_blank);
        let (lemma, defined) = text.split_at(identifier_len(text).unwrap_or(0));
        let text = format!("{}\n", defined.trim_start_matches(is_blank));
        let raw = Raw {
            margin: "",
            name: "alias",
            form: Form::Directive,
            config: Vec::new(),
        };
        let paragraphs = vec![Item::str(lemma.to_string()), Item::str(text)];
        Ok((raw.finish(paragraphs)?, self.next_line(rest)))
    }

    /// `=config TYPE :key(value)` and the other directives of that shape: the
    /// word after the name, when there is one, is the block's paragraph.
    // Cost: O(n), n = length of the directive.
    fn simple_directive(
        &self,
        margin: &'a str,
        name: &'a str,
        rest: usize,
    ) -> Result<(Item, usize), ParseFailure> {
        let line = self.line(rest);
        let text = line.trim_start_matches(is_blank);
        let word = if text.starts_with(':') {
            ""
        } else {
            text.split_whitespace().next().unwrap_or_default()
        };
        let after = rest + line.len() - text.len() + word.len();
        let (mut config, at) = self.config(if word.is_empty() { rest } else { after }, margin);
        let mut node = Raw {
            margin: "",
            name,
            form: Form::Directive,
            config: Vec::new(),
        }
        .finish(Vec::new())?;
        if name == "place" {
            let uri = Item::str(format!(":uri<{word}>"));
            config.insert(0, Item::pair("uri".to_string(), uri));
        }
        if let ItemView::RakuAst(held) = node.view()
            && held.class == RakuAstClass::DocBlock
        {
            let mut held = held.clone();
            doc_block_edit::set_config(&mut held, &Item::array(config))?;
            if matches!(name, "config" | "counter") {
                doc_block_edit::add_paragraph(&mut held, &Item::str(word.to_string()))?;
            }
            node = Item::rakuast(Box::new(held));
        }
        Ok((node, self.next_line(at)))
    }

    /// `=formula TEXT :key(value)`, on one line.
    // Cost: O(l), l = length of the line.
    fn formula(&self, margin: &'a str, rest: usize) -> Result<(Item, usize), ParseFailure> {
        let start = rest + self.source[rest..].len() - self.source[rest..].trim_start().len();
        let line = self.line(start);
        let len = line.find(':').unwrap_or(line.len());
        // The blank before the first pair belongs to the pair.
        let text = line[..len].trim_end();
        let (config, at) = self.config(start + text.len(), margin);
        let raw = Raw {
            margin: "",
            name: "formula",
            form: Form::Abbreviated,
            config,
        };
        let paragraphs = vec![Item::str(text.to_string())];
        Ok((raw.finish(paragraphs)?, self.next_line(at.max(start))))
    }
}
