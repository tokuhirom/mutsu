//! The typed compile-time errors the declaration-scope walk reports.

use super::ScopeDiagnostic;
use super::rebind::Rebind;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parse_failure::RuntimeErrorCode;

/// Turn a [`ScopeDiagnostic`] into the error rakudo raises for it.
pub fn scope_diagnostic_error(diag: ScopeDiagnostic) -> ParseFailure {
    match diag {
        ScopeDiagnostic::OuterRedeclaration(symbol, line, at) => {
            let mut err = build_outer_redeclaration_error(&symbol, line);
            point_at(&mut err, at);
            err
        }
        ScopeDiagnostic::SelfInitializer(symbol, line) => {
            build_self_initializer_error(&symbol, line)
        }
        ScopeDiagnostic::Rebind(symbol, why, line) => build_rebind_error(&symbol, why, line),
        ScopeDiagnostic::BindAfterRoutine(line) => infix_after_routine_error(":=", line),
        ScopeDiagnostic::NoBindTarget(line) => {
            build_bind_error("X::Bind", NO_BIND_TARGET.to_string(), None, line)
        }
        ScopeDiagnostic::HeredocHiddenName(symbol, line) => {
            build_heredoc_error("X::Syntax::Heredoc::HiddenName", &symbol, line)
        }
        ScopeDiagnostic::HeredocAmbiguousName(symbol, line) => {
            build_heredoc_error("X::Syntax::Heredoc::AmbiguousName", &symbol, line)
        }
        ScopeDiagnostic::HeredocPlaceholder(placeholder, nested, line) => {
            build_heredoc_placeholder_error(&placeholder, nested, line)
        }
        ScopeDiagnostic::LiteralType(literal) => build_literal_type_error(*literal),
        ScopeDiagnostic::AttributeDefault(default) => build_attribute_default_error(*default),
        ScopeDiagnostic::NativeDefault(default) => build_native_default_error(*default),
        ScopeDiagnostic::RedeclaredSymbol(symbol, line, at) => {
            let message = format!("Redeclaration of symbol '{symbol}'.");
            let mut err = build_redeclaration_error(&symbol, "symbol", "", message, line);
            point_at(&mut err, at);
            err
        }
        ScopeDiagnostic::RedeclaredByPlaceholder(symbol, line) => {
            let postfix = "as a placeholder parameter";
            let message = format!("Redeclaration of symbol '{symbol}' {postfix}.");
            build_redeclaration_error(&symbol, "symbol", postfix, message, line)
        }
        ScopeDiagnostic::NonPlaceholder {
            variable,
            placeholder,
            routine,
            line,
        } => {
            let decl = if routine { "sub" } else { "block" };
            non_placeholder_error(&variable, &placeholder, decl, line)
        }
        ScopeDiagnostic::ItemTrait(param, line) => build_item_trait_error(&param, line),
        ScopeDiagnostic::OurMulti(line) => build_our_multi_error(line),
        ScopeDiagnostic::RedeclaredMethod(name, line) => {
            let message = format!("Redeclaration of method '{name}'.");
            build_redeclaration_error(&name, "method", "", message, line)
        }
        ScopeDiagnostic::RedeclaredRoutine(name, line, at) => {
            let message =
                format!("Redeclaration of routine '{name}'. Did you mean to declare a multi-sub?");
            let mut err = build_redeclaration_error(&name, "routine", "", message, line);
            point_at(&mut err, at);
            err
        }
    }
}

/// The `X::Comp::Trait::Invalid` of `is item` on the scalar or code parameter
/// `param`.
// Cost: O(n), n = length of the name.
fn build_item_trait_error(param: &str, line: i64) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let (message, mut attrs) = CompileError::item_trait_attrs(param);
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        attrs.insert("line", ErrAttr::int(line));
        err.set_line(Some(line as usize));
    }
    let class = crate::symbol::Symbol::intern("X::Comp::Trait::Invalid");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// The `X::Declaration::Scope::Multi` of an `our multi` without a `proto`.
// Cost: O(1).
fn build_our_multi_error(line: i64) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let message = "Cannot use 'our' with individual multi candidates. \
                   Please declare an our-scoped proto instead";
    let mut err = ParseFailure::new(message.to_string());
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(CompileError::make_exception(
        "X::Declaration::Scope::Multi",
        &[
            ("scope", ErrAttr::str_from("our")),
            ("declaration", ErrAttr::str_from("multi")),
            ("message", ErrAttr::str_from(message)),
            ("line", ErrAttr::int(line)),
        ],
    )));
    err
}

/// Points `err` at unit offset `at`.
// Cost: O(l), l = length of the line.
fn point_at(err: &mut ParseFailure, at: Option<u32>) {
    let around = at.and_then(crate::parser::primary::span_text::around);
    if let Some((before, after)) = around {
        err.set_column(Some(before.chars().count() + 1));
        err.set_pre_post_context(before, after);
    }
}

/// Build the `X::TypeCheck::Attribute::Default` rakudo raises for a default
/// that can never fit its attribute. An initializer reports both types by
/// name, the argument of `is default(...)` the value and the type.
fn build_attribute_default_error(
    default: super::attribute_default::MistypedDefault,
) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let mut attrs = ErrAttrs::new();
    let (got, expected) = match default.trait_value {
        Some(value) => {
            let expected = crate::symbol::Symbol::intern(&default.expected);
            (ErrAttr::Lit(value), ErrAttr::package(expected))
        }
        None => (ErrAttr::str(default.got), ErrAttr::str(default.expected)),
    };
    attrs.insert("name", ErrAttr::str(default.name));
    attrs.insert("got", got);
    attrs.insert("expected", expected);
    attrs.insert("message", ErrAttr::str(default.message.clone()));
    let mut err = ParseFailure::new(default.message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if default.line > 0 {
        attrs.insert("line", ErrAttr::int(default.line));
        err.set_line(Some(default.line as usize));
    }
    point_at(&mut err, default.at);
    let class = crate::symbol::Symbol::intern("X::TypeCheck::Attribute::Default");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// The `X::Comp::Trait::NotOnNative` rakudo raises for `is default` on a
/// native variable.
// Cost: O(l), l = length of the line.
fn build_native_default_error(default: super::native_default::NativeDefault) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let mut attrs = ErrAttrs::new();
    let mut message = "Can't use trait 'is default' on a native".to_string();
    if let Some(array) = default.array {
        message.push_str(&format!(" {array}"));
        attrs.insert("native", ErrAttr::str(array));
    }
    message.push('.');
    attrs.insert("type", ErrAttr::str_from("is"));
    attrs.insert("subtype", ErrAttr::str_from("default"));
    attrs.insert("message", ErrAttr::str(message.clone()));
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if default.line > 0 {
        attrs.insert("line", ErrAttr::int(default.line));
        err.set_line(Some(default.line as usize));
    }
    point_at(&mut err, default.at);
    let class = crate::symbol::Symbol::intern("X::Comp::Trait::NotOnNative");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// Build the `X::Syntax::Number::LiteralType` rakudo raises for a number whose
/// variable is of another numeric type.
fn build_literal_type_error(literal: super::literal_type::MistypedLiteral) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let mut attrs = ErrAttrs::new();
    let vartype = crate::symbol::Symbol::intern(&literal.vartype);
    attrs.insert("varname", ErrAttr::str(literal.varname));
    attrs.insert("vartype", ErrAttr::package(vartype));
    attrs.insert("value", ErrAttr::Lit(literal.value));
    attrs.insert("suggestiontype", ErrAttr::str(literal.suggestiontype));
    attrs.insert("native", ErrAttr::int(literal.native));
    attrs.insert("message", ErrAttr::str(literal.message.clone()));
    let mut err = ParseFailure::new(literal.message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if literal.line > 0 {
        attrs.insert("line", ErrAttr::int(literal.line));
        err.set_line(Some(literal.line as usize));
    }
    point_at(&mut err, literal.at);
    let class = crate::symbol::Symbol::intern("X::Syntax::Number::LiteralType");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// Build the `X::Redeclaration` rakudo raises for a name its scope has already;
/// `what` is the kind of name, `postfix` how it is declared again, if unusual.
fn build_redeclaration_error(
    symbol: &str,
    what: &str,
    postfix: &str,
    message: String,
    line: i64,
) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let mut attrs = ErrAttrs::new();
    attrs.insert("symbol", ErrAttr::str(symbol.to_string()));
    attrs.insert("what", ErrAttr::str(what.to_string()));
    if !postfix.is_empty() {
        attrs.insert("postfix", ErrAttr::str(postfix.to_string()));
    }
    attrs.insert("message", ErrAttr::str(message.clone()));
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        attrs.insert("line", ErrAttr::int(line));
        err.set_line(Some(line as usize));
    }
    let class = crate::symbol::Symbol::intern("X::Redeclaration");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// The `X::Placeholder::NonPlaceholder` rakudo raises for a `placeholder` whose
/// plain name its block (`decl` is `block` or `sub`) has used as `variable`.
// Cost: O(|variable| + |placeholder|).
pub fn non_placeholder_error(
    variable: &str,
    placeholder: &str,
    decl: &str,
    line: i64,
) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let text = format!(
        "'{variable}' has already been used as a non-placeholder in the surrounding {decl}, so \
         you will confuse the reader if you suddenly declare {placeholder} here."
    );
    let message = crate::word_wrap::naive_word_wrap(&text, 72);
    let mut attrs = ErrAttrs::new();
    attrs.insert("variable_name", ErrAttr::str(variable.to_string()));
    attrs.insert("placeholder", ErrAttr::str(placeholder.to_string()));
    attrs.insert("decl", ErrAttr::str(decl.to_string()));
    attrs.insert("message", ErrAttr::str(message.clone()));
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        attrs.insert("line", ErrAttr::int(line));
        err.set_line(Some(line as usize));
    }
    let class = crate::symbol::Symbol::intern("X::Placeholder::NonPlaceholder");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// The message of a `:=` whose left side names no container.
pub const NO_BIND_TARGET: &str = "Cannot use bind operator with this left-hand side";

/// The `X::Bind::Rebind` for `term := ...`, a sigilless name of the scope
/// around the code.
// Cost: O(|term|).
pub fn term_rebind_error(term: &str) -> ParseFailure {
    build_rebind_error(term, Rebind::Term, 0)
}

/// The `X::Bind::Rebind` for `name := ...`, a name with a package in front: a
/// type of this program or of the core cannot be rebound, nor can any other term.
// Cost: O(s * |name| + t), s = the open scopes, t = the types in them.
pub fn qualified_rebind_error(name: &str) -> ParseFailure {
    let is_type = crate::parser::stmt::simple::is_user_declared_type(name)
        || crate::parser::stmt::simple::has_type_in_package(name)
        || crate::known_compound_types::is_known_compound_type(name);
    let why = if is_type { Rebind::Type } else { Rebind::Term };
    build_rebind_error(name, why, 0)
}

/// Build the compile-time error rakudo raises for a `:=` to a name its
/// declaration fixed: `X::Bind::Rebind`, whose `target` is the name.
fn build_rebind_error(symbol: &str, why: Rebind, line: i64) -> ParseFailure {
    let reason = match why {
        Rebind::Term => "it is a term and terms cannot be rebound",
        Rebind::Code => "Code items cannot be rebound",
        Rebind::Type => "Types cannot be rebound",
        Rebind::Parameter | Rebind::Allowed | Rebind::NoTarget | Rebind::RoutineName => {
            "it was bound in a signature and variables\n\
             bound in signatures cannot be rebound unless they were declared with the\n\
             'is rw' or 'is copy' traits"
        }
    };
    let message = format!("Cannot bind to '{symbol}' because {reason}");
    build_bind_error("X::Bind::Rebind", message, Some(symbol), line)
}

/// The refusal of a `:=` whose left side, the start of `input`, is a core term
/// that has a name and reads as a value: `pi := 3`, `True := 3`.
// Cost: O(|name|).
pub fn core_term_rebind(input: &str) -> Option<ParseFailure> {
    let end = input
        .find(|c: char| !c.is_alphanumeric())
        .unwrap_or(input.len());
    let name = &input[..end];
    let why = match name {
        "pi" | "tau" | "e" | "i" | "π" | "τ" | "𝑒" | "True" | "False" | "Empty" => {
            Rebind::Term
        }
        "Nil" => Rebind::Type,
        _ if name.starts_with(|c: char| c.is_ascii_uppercase())
            && !matches!(name, "Inf" | "NaN")
            && crate::known_types::is_known_type_constraint(name) =>
        {
            Rebind::Type
        }
        _ => return None,
    };
    Some(build_rebind_error(name, why, 0))
}

/// The `X::Syntax::InfixInTermPosition` of an `infix` (`:=`, `=`) after the
/// bare name of a routine, which is a call rakudo looks for an argument of.
// Cost: O(1).
pub fn infix_after_routine_error(infix: &str, line: i64) -> ParseFailure {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let message = format!("Preceding context expects a term, but found infix {infix} instead.");
    let mut attrs = ErrAttrs::new();
    attrs.insert("infix", ErrAttr::str_from(infix));
    attrs.insert("message", ErrAttr::str(message.clone()));
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        attrs.insert("line", ErrAttr::int(line));
        err.set_line(Some(line as usize));
    }
    let class = crate::symbol::Symbol::intern("X::Syntax::InfixInTermPosition");
    err.exception = Some(Box::new(CompileError::make_instance(class, attrs)));
    err
}

/// A bind error of `class` with its `target`, if it names one.
fn build_bind_error(class: &str, message: String, target: Option<&str>, line: i64) -> ParseFailure {
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    if let Some(target) = target {
        attrs.insert(
            "target",
            crate::ast::compile_error::ErrAttr::str(target.to_string()),
        );
    }
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    if line > 0 {
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
    }
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern(class),
            attrs,
        ),
    ));
    err
}

/// Build the compile-time error rakudo 2026.11 raises for a heredoc body name
/// that does not mean the same declaration where the heredoc starts and where
/// its body is written (`class` is `X::Syntax::Heredoc::HiddenName` or
/// `::AmbiguousName`).
fn build_heredoc_error(class: &str, symbol: &str, line: i64) -> ParseFailure {
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "symbol",
        crate::ast::compile_error::ErrAttr::str(symbol.to_string()),
    );
    let message =
        crate::ast::compile_error_typed::heredoc_name_message(class, symbol).unwrap_or_default();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    if line > 0 {
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
    }
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern(class),
            attrs,
        ),
    ));
    err
}

/// The error for a placeholder in a heredoc body whose block closed before it.
// Cost: O(|placeholder|).
fn build_heredoc_placeholder_error(placeholder: &str, nested: bool, line: i64) -> ParseFailure {
    let kind = if nested { "block" } else { "mainline" };
    let exception = crate::ast::compile_error::CompileError::placeholder_scope(kind, placeholder);
    let mut err = ParseFailure::new(exception.message());
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(exception));
    err
}

/// Build the compile-time error rakudo raises when a lexical is redeclared with
/// `my`/`state` after it has already been referenced as an outer symbol in the
/// same scope: `X::Redeclaration::Outer`.
fn build_outer_redeclaration_error(symbol: &str, line: i64) -> ParseFailure {
    let message = format!(
        "Lexical symbol '{sym}' is already bound to an outer symbol. The implicit\n\
         outer binding must be rewritten as 'OUTER::<{sym}>' before you can\n\
         unambiguously declare a new '{sym}' in this scope.",
        sym = symbol
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "payload",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "symbol",
        crate::ast::compile_error::ErrAttr::str(symbol.to_string()),
    );
    attrs.insert(
        "postfix",
        crate::ast::compile_error::ErrAttr::str(String::new()),
    );
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("symbol".to_string()),
    );
    if line > 0 {
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
    }
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Redeclaration::Outer"),
            attrs,
        ),
    ));
    err
}

/// Build the compile-time error rakudo raises when a declaration's initializer
/// reads the variable being declared (`my $x = $x + 1`):
/// `X::Syntax::Variable::Initializer`.
fn build_self_initializer_error(symbol: &str, line: i64) -> ParseFailure {
    let message = format!("Cannot use variable {symbol} in declaration to initialize itself");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "payload",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "name",
        crate::ast::compile_error::ErrAttr::str(symbol.to_string()),
    );
    if line > 0 {
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
    }
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Syntax::Variable::Initializer"),
            attrs,
        ),
    ));
    err
}
