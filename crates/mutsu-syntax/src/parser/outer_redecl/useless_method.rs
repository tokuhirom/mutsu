//! A method that no class takes: `method m { }` in the mainline, or in a
//! `module` or `package`. rakudo worries about each (#24685).

use super::Ctx;
use crate::ast::regex_lit::RegexLit;
use crate::ast::{Literal, PackageKind, SrcSpan, Stmt};
use crate::parser::primary::span_text;

/// Where the methods declared at a point of the walk go.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum MethodHome {
    /// To a class, a role or a grammar, or to one an `EVAL` may be written in.
    Class,
    /// To nobody: rakudo's name of the place.
    Nowhere(&'static str),
}

impl MethodHome {
    pub(super) const MAINLINE: Self = MethodHome::Nowhere("the mainline");

    /// Where the methods in the body of the package `stmt` go.
    // Cost: O(1).
    pub(super) fn of_package(stmt: &Stmt) -> Self {
        match stmt {
            Stmt::Package {
                kind: PackageKind::Module,
                ..
            } => MethodHome::Nowhere("a module"),
            Stmt::Package {
                kind: PackageKind::Package,
                ..
            } => MethodHome::Nowhere("a package"),
            _ => MethodHome::Class,
        }
    }
}

/// A worry about the method `name`, written at `at`.
#[derive(Clone)]
pub(in crate::parser) struct UselessMethod {
    pub name: String,
    pub place: &'static str,
    pub line: i64,
    pub at: u32,
}

impl UselessMethod {
    /// The message of rakudo's `X::Useless::Declaration`.
    // Cost: O(l), l = length of the name.
    pub(in crate::parser) fn message(&self) -> String {
        let UselessMethod { name, place, .. } = self;
        crate::word_wrap::naive_word_wrap(
            &format!(
                "Useless declaration of a has-scoped method in {place}. \
                 Did you mean 'my method {name}'?"
            ),
            WIDTH,
        )
    }
}

/// The declarators of a method that is a regex.
const RULE_DECLARATORS: [&str; 3] = ["token", "rule", "regex"];

/// The width rakudo wraps the message to.
const WIDTH: usize = 72;

/// The words that may stand between a scope declarator and a method's name.
const DECLARATORS: [&str; 8] = [
    "proto",
    "multi",
    "only",
    "method",
    "submethod",
    "token",
    "rule",
    "regex",
];

impl Ctx {
    /// Records a worry when the method (or `token`, `rule`, `regex`) `name`,
    /// with its name at `site`, is declared where no class takes it. `site` is
    /// `None` for a declaration that keeps no place of its name.
    // Cost: O(s + w), s = length of the statement, w = worries so far.
    pub(super) fn check_useless_method(&mut self, name: &str, site: Option<SrcSpan>) {
        let MethodHome::Nowhere(place) = self.method_home else {
            return;
        };
        if name.is_empty() {
            return;
        }
        let at = match site {
            Some(site) if site.is_some() => Some(site.from),
            Some(_) => None,
            None => self.name_of_rule(name),
        };
        let Some(at) = at.and_then(before_twigil) else {
            return;
        };
        if self.useless_methods.iter().any(|known| known.at == at) || !is_has_scoped(at) {
            return;
        }
        self.useless_methods.push(UselessMethod {
            name: name.to_string(),
            place,
            line: self.line,
            at,
        });
    }

    /// [`Self::check_useless_method`] for a `token x { }` that is a term.
    // Cost: O(1), and for a named regex O(s + w), s = length of the statement,
    // w = worries so far.
    pub(super) fn check_useless_regex(&mut self, literal: &Literal) {
        if self.method_home == MethodHome::Class {
            return;
        }
        let Some(source) = literal.as_regex().and_then(RegexLit::declared_source) else {
            return;
        };
        let name = RULE_DECLARATORS
            .iter()
            .find_map(|word| source.strip_prefix(word))
            .and_then(|rest| rest.split(|c: char| matches!(c, '{' | '(')).next())
            .and_then(|rest| rest.split_whitespace().next());
        if let Some(name) = name {
            let name = name.to_string();
            self.check_useless_method(&name, None);
        }
    }

    /// Where the statement at hand writes `name` after `token`, `rule` or
    /// `regex`.
    // Cost: O(s), s = length of the statement.
    fn name_of_rule(&self, name: &str) -> Option<u32> {
        let text = span_text::span_text(self.statement)?;
        let known = |at: u32| self.useless_methods.iter().any(|worry| worry.at == at);
        text.match_indices(name)
            .filter(|(at, _)| {
                let before = &text[..*at];
                let words = before.trim_end();
                words.len() < before.len()
                    && RULE_DECLARATORS
                        .iter()
                        .any(|declarator| last_word(words) == *declarator)
            })
            .filter_map(|(at, _)| Some(self.statement.from + u32::try_from(at).ok()?))
            .find(|at| !known(*at))
    }
}

/// `at`, or the place of the `!` or `^` in front of the name there.
// Cost: O(l), l = the length of the line.
fn before_twigil(at: u32) -> Option<u32> {
    let (before, _) = span_text::around(at)?;
    Some(match before.ends_with(['!', '^']) {
        true => at - 1,
        false => at,
    })
}

/// Whether the method whose name is at `at` has no other scope declarator
/// (`my`, `our`, `anon`) on its line.
// Cost: O(l), l = the length of the line.
fn is_has_scoped(at: u32) -> bool {
    let Some((before, _)) = span_text::around(at) else {
        return false;
    };
    let mut words = before.trim_end();
    while DECLARATORS.contains(&last_word(words)) {
        words = words[..words.len() - last_word(words).len()].trim_end();
    }
    !["my", "our", "anon", "state", "unit"].contains(&last_word(words))
}

/// The identifier `text` ends with.
// Cost: O(w), w = its length.
fn last_word(text: &str) -> &str {
    let start = text
        .rfind(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '$' | '@' | '%' | '&')))
        .map_or(0, |i| {
            i + text[i..].chars().next().map_or(1, char::len_utf8)
        });
    &text[start..]
}
