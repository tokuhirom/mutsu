//! `is default(...)` on a native type. No native variable takes the trait
//! (`my int $a is default(3)` is `X::Comp::Trait::NotOnNative`), and a native
//! attribute takes only its own type object: a value is boxed, which `int` is
//! not (`has int $.a is default(3)` is `X::TypeCheck::Attribute::Default`).

use super::attribute_default::{Given, MistypedDefault, raku, shown};
use super::{Ctx, ScopeDiagnostic};
use crate::ast::lit_view::LitView;
use crate::ast::{Expr, Stmt};
use crate::native_types::{is_core_native_type_name, native_array_declared_type};

/// `is default` on a native variable, ready to be reported.
#[derive(Debug, Clone)]
pub struct NativeDefault {
    /// `array[int]` for an array.
    pub array: Option<String>,
    pub line: i64,
    /// Where the variable's name stands in the unit.
    pub at: Option<u32>,
}

/// The name of the native type `expr` is.
// Cost: O(n), n = length of the name.
fn native_type_object(expr: &Expr) -> Option<String> {
    let name = match expr.peel_parens() {
        Expr::BareWord(name) => name.clone(),
        Expr::Literal(literal) => match literal.view() {
            LitView::Package(name) => name.resolve(),
            _ => return None,
        },
        _ => return None,
    };
    is_core_native_type_name(&name).then_some(name)
}

impl Ctx {
    /// Whether `name` means the setting's native type here.
    // Cost: O(d + p), d = lexical scope depth, p = nesting of the package.
    fn is_native_type(&self, name: &str) -> bool {
        is_core_native_type_name(name)
            && self.visible_type(name).is_none()
            && !self.is_redeclared_term(name)
    }

    /// Judges the `is default` of the variable `stmt` declares.
    // Cost: O(t + d + p + s), t = traits, d = lexical scope depth, p = nesting
    // of the package, s = length of the statement when it is refused.
    pub(super) fn check_native_variable_default(&mut self, stmt: &Stmt) {
        let Stmt::VarDecl {
            name,
            type_constraint: Some(constraint),
            custom_traits,
            ..
        } = stmt
        else {
            return;
        };
        if self.found.is_some()
            || !custom_traits.iter().any(|(name, _)| name == "default")
            || !self.is_native_type(constraint)
        {
            return;
        }
        let array = native_array_declared_type(name.chars().next().unwrap_or('$'), constraint);
        let at = match name.starts_with(['@', '%', '&']) {
            true => self.place_in_statement(name),
            false => self.place_in_statement(&format!("${name}")),
        };
        self.found = Some(ScopeDiagnostic::NativeDefault(Box::new(NativeDefault {
            array,
            line: self.line_of(at),
            at,
        })));
    }

    /// Judges the `is default` of the attribute `stmt` declares, when its type
    /// is native; returns whether it is. A computed value is left to the
    /// running declaration.
    // Cost: as `check_native_variable_default`.
    pub(super) fn check_native_attribute_default(&mut self, stmt: &Stmt) -> bool {
        let Stmt::HasDecl {
            type_constraint: Some(expected),
            is_default,
            is_our: false,
            is_my: false,
            ..
        } = stmt
        else {
            return false;
        };
        if !self.is_native_type(expected) {
            return false;
        }
        let Some(arg) = is_default.as_ref().filter(|_| self.found.is_none()) else {
            return true;
        };
        let given = match native_type_object(arg) {
            Some(own) if own == *expected => return true,
            Some(other) => Some(Given::type_object(&other)),
            None => self.trait_given(arg),
        };
        if let Some(given) = given {
            self.refuse_attribute_default(stmt, given, expected);
        }
        true
    }

    /// Judges the `is default` of the untyped `&` attribute `stmt` declares: a
    /// literal is no Callable. Anything else is left to the running
    /// declaration.
    // Cost: O(s), s = length of the statement when it is refused.
    pub(super) fn check_code_attribute_default(&mut self, stmt: &Stmt) {
        let Stmt::HasDecl {
            sigil: '&',
            type_constraint: None,
            is_default: Some(arg),
            is_our: false,
            is_my: false,
            ..
        } = stmt
        else {
            return;
        };
        if self.found.is_none()
            && let Some(given) = self.trait_given(arg).filter(Given::is_defined)
        {
            self.refuse_attribute_default(stmt, given, "Callable");
        }
    }

    /// Reports that the attribute `stmt` declares, which expects `expected`,
    /// takes no `given` as its default, when the text shows the value.
    // Cost: O(s), s = length of the statement.
    fn refuse_attribute_default(&mut self, stmt: &Stmt, given: Given, expected: &str) {
        let Stmt::HasDecl {
            name,
            is_public,
            is_alias,
            sigil,
            ..
        } = stmt
        else {
            return;
        };
        let got = given.name;
        let Some(value) = given.value else {
            return;
        };
        let Some(text) = raku(&value) else {
            return;
        };
        let twigil = match (is_alias, is_public) {
            (true, _) => "",
            (_, true) => ".",
            _ => "!",
        };
        let at = self.place_in_statement(&format!("{sigil}{twigil}{name}"));
        let message = format!(
            "Can never assign default value {got} {} to attribute '{sigil}!{name}', it expects: {expected}",
            shown(&text)
        );
        self.found = Some(ScopeDiagnostic::AttributeDefault(Box::new(
            MistypedDefault {
                name: format!("{sigil}!{name}"),
                got,
                expected: expected.to_string(),
                trait_value: Some(value),
                message,
                line: self.line_of(at),
                at,
            },
        )));
    }
}
