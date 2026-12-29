/// Identifier and pseudo-package parsing utilities.
///
/// These functions are used throughout the var-parsing submodules and by
/// external callers inside and outside `parser::primary`.
use crate::ast::Expr;
use crate::parser::helpers::{
    is_raku_identifier_continue, is_raku_identifier_start, normalize_raku_identifier,
};
use crate::parser::parse_result::{PError, PResult};

/// Parse identifier allowing kebab-case hyphens and apostrophes (e.g., `my-var`, `same'proto`).
/// A hyphen/apostrophe is only part of the name if followed by an alphabetic char or `_`,
/// so `$pd--` parses as `$pd` + postfix `--`.
pub fn parse_ident_with_hyphens<'a>(input: &'a str) -> PResult<'a, &'a str> {
    let first = input
        .chars()
        .next()
        .ok_or_else(|| PError::expected("identifier"))?;
    if !is_raku_identifier_start(first) && !first.is_numeric() {
        return Err(PError::expected("identifier"));
    }
    let mut end = first.len_utf8();
    for c in input[end..].chars() {
        if is_raku_identifier_continue(c) {
            end += c.len_utf8();
        } else {
            break;
        }
    }
    loop {
        let remaining = &input[end..];
        let sep = if remaining.starts_with('-') {
            Some('-')
        } else if remaining.starts_with('\'') {
            Some('\'')
        } else {
            None
        };
        if let Some(sep) = sep {
            let after_sep = &remaining[sep.len_utf8()..];
            if let Some(next) = after_sep.chars().next()
                && is_raku_identifier_start(next)
            {
                end += sep.len_utf8();
                for c in after_sep.chars() {
                    if is_raku_identifier_continue(c) {
                        end += c.len_utf8();
                    } else {
                        break;
                    }
                }
                continue;
            }
        }
        break;
    }
    let end = crate::parser::stmt::simple::slang_identifier_end(input, end);
    Ok((&input[end..], &input[..end]))
}

/// Whether `input` is exactly one Raku identifier, with no trailing source.
pub fn is_identifier_spelling(input: &str) -> bool {
    parse_ident_with_hyphens(input).is_ok_and(|(rest, parsed)| rest.is_empty() && parsed == input)
}

pub fn parse_qualified_ident_with_hyphens<'a>(input: &'a str) -> PResult<'a, String> {
    let (mut rest, first) = parse_ident_with_hyphens(input)?;
    let mut full = first.to_string();
    while let Some(after) = rest.strip_prefix("::") {
        let (r2, part) = parse_ident_with_hyphens(after)?;
        full.push_str("::");
        full.push_str(part);
        rest = r2;
    }
    Ok((rest, normalize_raku_identifier(&full)))
}

pub fn parse_qualified_ident_prefix_with_hyphens<'a>(input: &'a str) -> PResult<'a, String> {
    let (mut rest, first) = parse_ident_with_hyphens(input)?;
    let mut full = first.to_string();
    while let Some(after) = rest.strip_prefix("::") {
        if after.starts_with('(') {
            break;
        }
        if let Ok((r2, part)) = parse_ident_with_hyphens(after) {
            full.push_str("::");
            full.push_str(part);
            rest = r2;
        } else {
            break;
        }
    }
    Ok((rest, full))
}

/// Skip the trailing `::` of a variable's long name. Rakudo reads `$pkg::`,
/// `@a::` and `%h::` as the variable itself (`$pkg::.WHO` is `$pkg.WHO`), so
/// the separator is consumed rather than left behind as a stray term. A
/// following `(` is the symbolic-lookup form `$a::(...)` and is kept.
pub fn skip_trailing_package_sep(rest: &str) -> &str {
    match rest.strip_prefix("::") {
        Some(after) if !after.starts_with('(') => after,
        _ => rest,
    }
}

/// Parse an `@`/`%` variable's long name, accepting a trailing `::` (see
/// [`skip_trailing_package_sep`]).
pub fn parse_var_longname_with_hyphens(input: &str) -> PResult<'_, String> {
    let (rest, name) = parse_qualified_ident_prefix_with_hyphens(input)?;
    Ok((
        skip_trailing_package_sep(rest),
        normalize_raku_identifier(&name),
    ))
}

pub fn parse_interpolation_qualified_ident_with_hyphens_or_empty(input: &str) -> (&str, String) {
    // Interpolation variable names should stop before Unicode superscript
    // exponent markers (e.g. "$no²" -> var "no", then literal "²").
    let mut rest = input;
    let mut full = String::new();
    let mut parsed_any = false;
    while let Some(first) = rest.chars().next() {
        if !is_raku_identifier_start(first) {
            break;
        }
        let mut end = first.len_utf8();
        for c in rest[end..].chars() {
            if is_raku_identifier_continue(c) {
                end += c.len_utf8();
            } else if c == '-' || c == '\'' {
                // Kebab-case and apostrophes: `-` or `'` is part of the
                // identifier only when an alphabetic character or `_`
                // follows (`$my-var`, `$don't`, #18326). A trailing one
                // (`$a-`, `"'$src' is"`) is NOT part of the name.
                let next_pos = end + 1; // '-' and '\'' are ASCII, always 1 byte
                if rest[next_pos..]
                    .chars()
                    .next()
                    .is_some_and(|n| n.is_alphabetic() || n == '_')
                {
                    end += c.len_utf8();
                } else {
                    break;
                }
            } else {
                break;
            }
        }
        let end = crate::parser::stmt::simple::slang_identifier_end(rest, end);
        if parsed_any {
            full.push_str("::");
        }
        full.push_str(&rest[..end]);
        rest = &rest[end..];
        parsed_any = true;
        if let Some(after_scope) = rest.strip_prefix("::") {
            rest = after_scope;
        } else {
            break;
        }
    }
    if parsed_any {
        (rest, full)
    } else {
        (input, String::new())
    }
}

/// Check if an identifier is a known pseudo-package name.
pub fn is_pseudo_package(name: &str) -> bool {
    matches!(
        name,
        "SETTING"
            | "CALLER"
            | "CALLERS"
            | "OUTER"
            | "OUTERS"
            | "CORE"
            | "GLOBAL"
            | "MY"
            | "OUR"
            | "DYNAMIC"
            | "UNIT"
            | "LEXICAL"
            | "CLIENT"
            | "PROCESS"
            | "COMPILING"
    )
}

/// The variable `sigil ~ "::" ~ name` (`$::Pkg::x`). A name in a package is
/// looked up as `$::("Pkg::x")` is: a missing one is a Failure (#24869). A name
/// alone and one in a pseudo-package are the `plain` variable.
// Cost: O(n), n = length of `name`.
pub(super) fn leading_colon_variable(sigil: &str, name: String, plain: fn(String) -> Expr) -> Expr {
    match name.split("::").next() {
        Some(package) if package.len() < name.len() && !is_pseudo_package(package) => {
            Expr::SymbolicDeref {
                sigil: sigil.to_string(),
                expr: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
            }
        }
        _ => plain(name),
    }
}

/// The name `A` of the dynamic variable at `input` (`$*A::B`) when a package
/// separator follows it, and the text from the separator on.
// Cost: O(n), n = length of the name.
fn dynamic_in_package(input: &str) -> Option<(&str, &str)> {
    let name = input
        .strip_prefix(['$', '@', '%', '&'])?
        .strip_prefix('*')?;
    let (rest, name) = parse_ident_with_hyphens(name).ok()?;
    rest.starts_with("::").then_some((name, rest))
}

/// Refuses the variable at `input` when it is a dynamic one in a package:
/// `$*A::B`.
// Cost: O(n), n = length of the name.
pub(in crate::parser) fn refuse_dynamic_in_package(input: &str) -> Result<(), PError> {
    let Some((_, separator)) = dynamic_in_package(input) else {
        return Ok(());
    };
    // `$*A::("b")` is the symbol `$*A::b` as well.
    let quoted = separator
        .strip_prefix("::(")
        .and_then(|name| name.split_once(')'))
        .and_then(|(name, _)| {
            name.trim()
                .strip_prefix(['"', '\''])?
                .strip_suffix(['"', '\''])
        });
    let symbol = match quoted {
        Some(tail) => format!("{}::{tail}", &input[..input.len() - separator.len()]),
        None => {
            let end = separator
                .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':')))
                .unwrap_or(separator.len());
            input[..input.len() - separator.len() + end].to_string()
        }
    };
    let message = crate::word_wrap::naive_word_wrap(
        &format!(
            "Dynamic variables cannot have package-like names (with '::'), so '{symbol}' is not allowed."
        ),
        72,
    );
    Err(crate::parser::stmt::decl::refusal(
        "X::Dynamic::Package",
        &message,
        &[("symbol", &symbol)],
        input,
    ))
}

/// Refuses the parameter at `input` when its name is a dynamic one in a
/// package: rakudo reads `$*A` and finds no way on at the `::`.
// Cost: O(n), n = length of the name.
pub(in crate::parser) fn refuse_dynamic_parameter(input: &str) -> Result<(), PError> {
    match dynamic_in_package(input) {
        None => Ok(()),
        Some((_, separator)) => Err(PError::raw_with_what(
            "X::Syntax::Malformed: Malformed parameter".to_string(),
            Some(separator.len()),
            "X::Syntax::Malformed",
            "parameter",
        )),
    }
}
