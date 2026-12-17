//! Origins of the arguments of a regex call assertion, `<name(ARGS)>`
//! (ADR-10723 Stage 2).
//!
//! The regex tree (ADR-0088) keeps the arguments as expressions parsed from
//! the call's text, with no positions. The text is parsed again here as a
//! fragment that keeps its spelled terms, those ranges are moved to where the
//! text sits in the unit, and the argument list is converted with them in
//! reach: the conversion finds each term's range by its shape within the
//! arguments' range (`expr_origins::of`). Exact or absent.

use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::spelled::Spelling;
use crate::ast::{Expr, SrcSpan};
use crate::ast_visit::VisitMut;
use crate::scope::NameScope;
use crate::rakuast::Item;

/// Moves every term range and statement position of a fragment by the
/// fragment's offset in the unit.
pub(super) struct Shift(pub(super) usize);

impl VisitMut for Shift {
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::Spelled(spelled) = expr
            && let Spelling::Origin(at) = &mut spelled.spelling
        {
            *at = SrcSpan::new(at.from as usize + self.0, at.to as usize + self.0);
        }
        crate::ast_visit::walk_expr_mut(self, expr);
    }

    // A statement's line marker (inside a block of the fragment) moves too.
    fn visit_stmt_mut(&mut self, stmt: &mut crate::ast::Stmt) {
        if let crate::ast::Stmt::SetLine(_, span) = stmt
            && span.is_some()
        {
            *span = SrcSpan::new(span.from as usize + self.0, span.to as usize + self.0);
        }
        crate::ast_visit::walk_stmt_mut(self, stmt);
    }
}

/// The byte length of the call's argument text starting right after its `(`
/// (the `)` excluded), when brackets and quotes in it balance plainly.
// Cost: O(n), n = length of the text.
pub(super) fn args_len(text: &str) -> Option<usize> {
    bracketed_len(text, ')')
}

/// The byte length of the text starting right after an opening bracket, up
/// to the `close` that ends it (excluded), when brackets and quotes in it
/// balance plainly.
// Cost: O(n), n = length of the text.
pub(super) fn bracketed_len(text: &str, close: char) -> Option<usize> {
    let mut stack: Vec<char> = Vec::new();
    let mut chars = text.char_indices();
    // The last character that was not a blank, to tell a `/.../` regex
    // literal in term position from a division.
    let mut last: Option<char> = None;
    while let Some((at, c)) = chars.next() {
        let term_position = matches!(last, None | Some('(' | ','));
        if !c.is_whitespace() {
            last = Some(c);
        }
        match c {
            // `<v(/\d+/)>`: a regex literal argument, to its closing `/`.
            '/' if term_position => loop {
                match chars.next()?.1 {
                    '\\' => {
                        chars.next()?;
                    }
                    '/' => break,
                    _ => {}
                }
            },
            '(' | '[' | '{' => stack.push(c),
            ')' | ']' | '}' => {
                let Some(open) = stack.pop() else {
                    return (c == close).then_some(at);
                };
                if !matches!((open, c), ('(', ')') | ('[', ']') | ('{', '}')) {
                    return None;
                }
            }
            '\'' | '"' => loop {
                match chars.next()?.1 {
                    '\\' => {
                        chars.next()?;
                    }
                    q if q == c => break,
                    _ => {}
                }
            },
            // Comments, heredocs and the like are not read here.
            '#' | '\\' | '「' | '」' => return None,
            _ => {}
        }
    }
    None
}

/// The byte length of a colon call's argument text (`<.name: ARGS>`) starting
/// right after its `:`, up to the `>` that closes the assertion (excluded),
/// when brackets and quotes in it balance plainly.
// Cost: O(n), n = length of the text.
pub(super) fn colon_args_len(text: &str) -> Option<usize> {
    let mut stack: Vec<char> = Vec::new();
    let mut chars = text.char_indices();
    while let Some((at, c)) = chars.next() {
        match c {
            '(' | '[' | '{' | '<' => stack.push(c),
            '>' if stack.is_empty() => return Some(at),
            ')' | ']' | '}' | '>' => {
                let open = stack.pop()?;
                if !matches!((open, c), ('(', ')') | ('[', ']') | ('{', '}') | ('<', '>')) {
                    return None;
                }
            }
            '\'' | '"' => loop {
                match chars.next()?.1 {
                    '\\' => {
                        chars.next()?;
                    }
                    q if q == c => break,
                    _ => {}
                }
            },
            '#' | '\\' | '「' | '」' => return None,
            _ => {}
        }
    }
    None
}

/// Give the `args` of `node`, the call assertion whose argument text `inner`
/// starts at byte `at` of the unit, their ranges.
// Cost: O(n), n = length of the argument text, plus the parse of it.
pub(super) fn place(
    names: &NameScope,
    node: &mut RakuAstNode,
    inner: &str,
    at: usize,
) -> Option<()> {
    let lead = inner.len() - inner.trim_start().len();
    let text = inner.trim();
    if text.is_empty() {
        return Some(());
    }
    let base = at + lead;
    let (_, args) = crate::regex_tree::parse_subrule_target(&format!("x({text})"))?;
    let args = args?;
    // Parsed as the arguments of a call, as the regex tree parses them, so
    // that a term keeps the shape it has there (a colonpair argument is a
    // named one). A known routine (`say`) keeps the call from being deferred
    // as a bareword, whose arguments would be read again unnoted.
    let shift = base.checked_sub("say(".len())?;
    let (mut stmts, _) = crate::parser::parse_fragment_unfinalized(&format!("say({text})")).ok()?;
    crate::ast_visit::walk_stmts_mut(&mut Shift(shift), &mut stmts);
    let _origins = super::expr_origins::strip(&mut stmts);
    let range = SrcSpan::new(base, base + text.len());
    let _statement = super::expr_origins::InStatement::enter(Some(range));
    // The fragment's own arguments are converted: a block among them keeps
    // the statement positions the regex tree's copy was parsed without, so
    // each term finds its range by its shape.
    let mut args = args;
    if let Some(parsed) = call_args(&stmts)
        && parsed.len() == args.args.len()
    {
        for (arg, parsed) in args.args.iter_mut().zip(parsed) {
            if print(arg) != print(&parsed) {
                *arg = parsed;
            }
        }
    }
    let mut list = super::view::regex_arg_list(names, &args).ok()?;
    super::origin::set_span(&mut list, range);
    let field = node.fields.iter_mut().find(|f| f.name == Some("args"))?;
    debug_assert_eq!(list.class, RakuAstClass::ArgList);
    field.value = RakuAstFieldValue::Node(Item::rakuast(Box::new(list)));
    Some(())
}

/// `node`, the conversion of the call argument `expr` by a helper of its own
/// (a colonpair), placed as `view::view_expr` places any other argument: by
/// the range of the term it was parsed from, then its parts.
// Cost: O(n), n = size of the argument.
pub(super) fn placed(names: &NameScope, expr: &Expr, mut node: RakuAstNode) -> RakuAstNode {
    if let Some(span) = super::expr_origins::of(expr) {
        super::origin::set_span(&mut node, span);
    }
    super::infix_origins::derive(names, &mut node);
    node
}

/// The arguments of the one `say(...)` call `stmts` hold.
// Cost: O(a), a = size of the arguments.
fn call_args(stmts: &[crate::ast::Stmt]) -> Option<Vec<Expr>> {
    let call = stmts.iter().find_map(|stmt| match stmt {
        crate::ast::Stmt::Expr(expr) => Some(expr),
        _ => None,
    })?;
    let Expr::Call { args, .. } = call else {
        return None;
    };
    Some(args.clone())
}

/// A structural fingerprint of `expr`.
// Cost: O(n), n = size of `expr`.
fn print(expr: &Expr) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut hasher = rustc_hash::FxHasher::default();
    // A collision only costs an origin (see `identity_hash`).
    crate::ast::origin_hash::with_bounded_debug_fallback(|| expr.hash(&mut hasher));
    hasher.finish()
}
