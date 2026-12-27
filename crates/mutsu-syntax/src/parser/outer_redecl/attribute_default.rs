//! An attribute whose default can never fit its type: `has Int $.a = "x"`,
//! `has Str $.a = Int` and `has Int $.a is default("x")` are
//! `X::TypeCheck::Attribute::Default` at compile time.
//!
//! Judged are the values and the types the text shows: a string, a number, a
//! core type and a type the unit declares. A subset, a type from a module and
//! a computed default are left to the check of the running declaration.

use super::literal_type::{written_raku, written_type};
use super::{Ctx, ScopeDiagnostic};
use crate::ast::lit_view::LitView;
use crate::ast::{Expr, Literal, SrcSpan, Stmt};
use crate::builtin_types::ancestry::{builtin_role_ancestors, builtin_type_is_a};
use crate::builtin_types::catalog::builtin_type_mro_strs;

/// How many characters of a value's `.raku` a message shows whole, and how
/// many of a longer one.
const SHOWN_WHOLE: usize = 23;
const SHOWN_CUT: usize = 20;

/// A default of the wrong type, ready to be reported.
#[derive(Debug, Clone)]
pub struct MistypedDefault {
    /// The attribute as `.name` gives it, `$!a`.
    pub name: String,
    /// The type name of the default.
    pub got: String,
    /// The declared type, with its smiley.
    pub expected: String,
    /// The argument of `is default(...)`, when that is the default judged.
    pub trait_value: Option<Literal>,
    pub message: String,
    pub line: i64,
    /// Where the attribute's name stands in the unit.
    pub at: Option<u32>,
}

/// The type of a default.
pub(super) struct Given {
    pub(super) name: String,
    defined: bool,
    /// A class of the unit that has no parent and does no role.
    plain_class: bool,
    /// The value itself, for a constant.
    pub(super) value: Option<Literal>,
}

impl Given {
    fn value(name: &str, value: Option<Literal>) -> Self {
        Given {
            name: name.to_string(),
            defined: true,
            plain_class: false,
            value,
        }
    }

    /// The type object `name` of the setting.
    pub(super) fn type_object(name: &str) -> Self {
        Given {
            name: name.to_string(),
            defined: false,
            plain_class: false,
            value: Some(Literal::package(crate::symbol::Symbol::intern(name))),
        }
    }

    /// Whether it is an `expected`, a class or role of the setting when
    /// `core` and one the unit declares otherwise.
    // Cost: O(m), m = length of the type's ancestry.
    fn fits(&self, expected: &str, core: bool) -> bool {
        match (core, self.plain_class) {
            (false, plain) => return plain && self.name == expected,
            (true, _) if matches!(expected, "Any" | "Mu") => {
                return true;
            }
            (true, true) => return false,
            (true, false) => {}
        }
        self.name == expected
            // The catalog has no ancestry of the setting's exceptions.
            || is_core_exception(&self.name)
                && (expected == "Exception" || expected.starts_with("X::"))
            || builtin_type_is_a(&self.name, expected)
            || builtin_role_ancestors(&self.name).contains(&expected)
    }
}

/// Whether `name` is a class or a role of the setting whose ancestry the
/// catalog knows.
// Cost: O(1) expected.
fn is_judged_core_type(name: &str) -> bool {
    match name {
        "Any" | "Mu" => true,
        // A subset, whose values are checked when the object is built.
        "UInt" => false,
        // A native type boxes and unboxes what it holds.
        _ if name.starts_with(|c: char| c.is_ascii_lowercase()) => false,
        _ => builtin_type_mro_strs(name).is_some() || !builtin_role_ancestors(name).is_empty(),
    }
}

/// Whether `name` is an exception class of the setting (`X::AdHoc`).
// Cost: O(n), n = length of the name.
fn is_core_exception(name: &str) -> bool {
    name.starts_with("X::") && crate::known_compound_types::is_known_compound_type(name)
}

/// The `.raku` of a constant, as far as this check spells it.
// Cost: O(s), s = length of the value.
pub(super) fn raku(value: &Literal) -> Option<String> {
    Some(match value.view() {
        LitView::Str(text) if !text.contains(char::is_control) => {
            let mut quoted = String::from("\"");
            for c in text.chars() {
                if "\"\\$@%&{".contains(c) {
                    quoted.push('\\');
                }
                quoted.push(c);
            }
            quoted.push('"');
            quoted
        }
        LitView::Bool(true) => "Bool::True".to_string(),
        LitView::Bool(false) => "Bool::False".to_string(),
        LitView::Package(name) => name.resolve(),
        LitView::Nil => "Nil".to_string(),
        _ => return written_raku(value),
    })
}

/// `text` as a message shows a value: cut when it is long.
// Cost: O(s), s = length of `text`.
pub(super) fn shown(text: &str) -> String {
    match text.char_indices().nth(SHOWN_WHOLE) {
        Some(_) => {
            let kept: String = text.chars().take(SHOWN_CUT).collect();
            format!("({kept}...)")
        }
        None => format!("({text})"),
    }
}

impl Ctx {
    /// What the default `expr` is, when the text shows it.
    // Cost: O(d + p + g), d = lexical scope depth, p = nesting of the package,
    // g = parentheses around the value.
    fn given(&self, expr: &Expr) -> Option<Given> {
        let mut expr = expr;
        loop {
            expr = match expr {
                Expr::Grouped(inner) => inner,
                Expr::Spelled(spelled) => &spelled.expr,
                _ => break,
            };
        }
        match expr {
            Expr::StringInterpolation(_) | Expr::HeredocInterpolation(..) => {
                Some(Given::value("Str", None))
            }
            Expr::Literal(literal) => match literal.view() {
                LitView::Package(name) => self.given_type(&name.resolve()),
                LitView::Str(_) => Some(Given::value("Str", Some(literal.clone()))),
                _ if literal.is_version() => Some(Given::value("Version", None)),
                _ => written_type(expr).map(|name| Given::value(name, Some(literal.clone()))),
            },
            Expr::BareWord(name) => self.given_type(name),
            _ => None,
        }
    }

    /// What `arg`, the argument of `is default(...)`, is.
    // Cost: as `given`.
    pub(super) fn trait_given(&self, arg: &Expr) -> Option<Given> {
        if let Expr::Literal(literal) = arg {
            match literal.view() {
                LitView::Bool(_) => return Some(Given::value("Bool", Some(literal.clone()))),
                // The type object of a `Cool`, not a missing value.
                LitView::Nil => {
                    return Some(Given {
                        value: Some(literal.clone()),
                        ..Given::type_object("Nil")
                    });
                }
                _ => {}
            }
        }
        self.given(arg)
    }

    /// The type object `name` as a default. `Mu` fits every attribute.
    // Cost: O(d + p), d = lexical scope depth, p = nesting of the package.
    fn given_type(&self, name: &str) -> Option<Given> {
        let plain_class = match self.visible_type(name) {
            Some((declared, _)) if declared.is_plain_class() => true,
            Some(_) => return None,
            None if name != "Mu" && self.is_core_type(name) => false,
            None if is_core_exception(name) => false,
            None => return None,
        };
        Some(Given {
            name: name.to_string(),
            defined: false,
            plain_class,
            value: Some(Literal::package(crate::symbol::Symbol::intern(name))),
        })
    }

    /// Whether `name` means the setting's class or role here.
    // Cost: O(d), d = lexical scope depth.
    fn is_core_type(&self, name: &str) -> bool {
        is_judged_core_type(name)
            && !self.is_redeclared_term(name)
            && (name == "Any" || !crate::parser::stmt::simple::is_user_declared_type(name))
    }

    /// Judges the default of the attribute `stmt` declares.
    // Cost: O(d + p + s), d = lexical scope depth, p = nesting of the package,
    // s = length of the statement up to the attribute's name.
    pub(super) fn check_attribute_default(&mut self, stmt: &Stmt) {
        let Stmt::HasDecl {
            name,
            is_public,
            is_alias,
            sigil: '$',
            type_constraint: Some(constraint),
            type_smiley,
            where_constraint: None,
            default,
            default_is_seed,
            default_is_trait,
            is_default,
            is_our: false,
            is_my: false,
            ..
        } = stmt
        else {
            return;
        };
        if self.found.is_some() {
            return;
        }
        let (expected, core) = match self.visible_type(constraint) {
            Some((declared, name)) if declared.is_nominal() => (name, false),
            Some(_) => return,
            None if self.is_core_type(constraint) => (constraint.clone(), true),
            None => return,
        };
        let smiley = type_smiley.as_deref().unwrap_or("_");
        let refused = |given: &Given| {
            let fits_smiley = match smiley {
                "D" => given.defined,
                "U" => !given.defined,
                _ => true,
            };
            !fits_smiley || !given.fits(if core { &expected } else { constraint }, core)
        };
        let expected = match smiley {
            "_" => expected.clone(),
            smiley => format!("{expected}:{smiley}"),
        };
        let written = default
            .as_ref()
            .filter(|_| !default_is_seed && !default_is_trait);
        // `is default(...)` is applied before the initializer is.
        let by_trait = is_default.as_ref().and_then(|arg| {
            let given = self.trait_given(arg)?;
            if !refused(&given) {
                return None;
            }
            Some((given.name, given.value?))
        });
        let (got, trait_value, message) = if let Some((got, value)) = by_trait {
            let Some(text) = raku(&value) else {
                return;
            };
            let message = format!(
                "Can never assign default value {got} {} to attribute '$!{name}', it expects: {expected}",
                shown(&text)
            );
            (got, Some(value), message)
        } else {
            let Some(given) = written.and_then(|expr| self.given(expr)).filter(refused) else {
                return;
            };
            let got = given.name;
            let message = format!(
                "Can never assign default value \"{got}\" to attribute '$!{name}', it expects: \"{expected}\""
            );
            (got, None, message)
        };
        let twigil = match (is_alias, is_public) {
            (true, _) => "",
            (_, true) => ".",
            _ => "!",
        };
        let at = self.place_in_statement(&format!("${twigil}{name}"));
        self.found = Some(ScopeDiagnostic::AttributeDefault(Box::new(
            MistypedDefault {
                name: format!("$!{name}"),
                got,
                expected,
                trait_value,
                message,
                line: self.line_of(at),
                at,
            },
        )));
    }

    /// The line of the place `at` in the current statement.
    // Cost: O(s), s = length of the statement.
    pub(super) fn line_of(&self, at: Option<u32>) -> i64 {
        let from = self.statement.from;
        let breaks = at.and_then(|at| crate::parser::primary::span_text::line_between(from, at));
        self.line + breaks.unwrap_or(0)
    }

    /// Where the variable `written` first stands in the current statement.
    // Cost: O(s), s = length of the statement.
    pub(super) fn place_in_statement(&self, written: &str) -> Option<u32> {
        let SrcSpan { from, .. } = self.statement;
        let text = crate::parser::primary::span_text::span_text(self.statement)?;
        let ends = |at: &usize| {
            let next = text[at + written.len()..].chars().next();
            next.is_none_or(|c| !(c.is_alphanumeric() || c == '_'))
        };
        let at = text.match_indices(written).map(|(at, _)| at).find(ends)?;
        Some(from + u32::try_from(at).ok()?)
    }

    /// Where the current statement ends.
    // Cost: O(s), s = length of the statement.
    pub(super) fn end_of_statement(&self) -> Option<u32> {
        let text = crate::parser::primary::span_text::span_text(self.statement)?;
        let text = text.trim_end_matches(|c: char| c == ';' || c.is_whitespace());
        Some(self.statement.from + u32::try_from(text.len()).ok()?)
    }

    /// Where the variable `written` last stands in the current statement
    /// before `to`, the end of the group of variables that declares it.
    // Cost: O(s), s = length of the statement.
    pub(super) fn place_in_group(&self, written: &str, to: u32) -> Option<u32> {
        let SrcSpan { from, .. } = self.statement;
        let text = crate::parser::primary::span_text::span_text(SrcSpan { from, to })?;
        let ends = |at: &usize| {
            let next = text[at + written.len()..].chars().next();
            next.is_none_or(|c| !(c.is_alphanumeric() || c == '_'))
        };
        let at = text.rmatch_indices(written).map(|(at, _)| at).find(ends)?;
        Some(from + u32::try_from(at).ok()?)
    }
}
