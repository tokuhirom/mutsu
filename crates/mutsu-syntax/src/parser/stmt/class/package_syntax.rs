//! Committed syntax errors for brace-scoped package declarators.

use crate::parser::parse_result::PError;
use crate::symbol::Symbol;

/// All declarators describe this action as `package name`.
pub fn check_pseudo_package_in_decl(name: &str) -> Result<(), PError> {
    if crate::parser::primary::var::is_pseudo_package(name) {
        let action = "package name";
        let message = format!("Cannot use pseudo package {name} in {action}");
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "pseudo-package",
            crate::ast::compile_error::ErrAttr::str_from(name),
        );
        attrs.insert(
            "action",
            crate::ast::compile_error::ErrAttr::str_from(action),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        );
        let exception = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::PseudoPackage::InDeclaration"),
            attrs,
        );
        return Err(PError::fatal_with_exception(message, Box::new(exception)));
    }
    Ok(())
}

/// `X::UnitScope::TooLate`: a semicolon-form (`unit`) package declarator
/// where a block form is required -- inside a package, or after the unit
/// has already declared one. `at` is where the error is reported.
// Cost: O(1).
pub(in crate::parser::stmt) fn unit_scope_too_late(what: &str, at: &str) -> PError {
    let message =
        format!("Too late for unit-scoped {what} definition;\nPlease use the block form.");
    let mut error = PError::raw_with_what(
        message.clone(),
        Some(at.len()),
        "X::UnitScope::TooLate",
        what,
    );
    let exception = error
        .exception
        .take()
        .expect("raw_with_what carries its exception");
    PError::fatal_with_exception_at(message, exception, at)
}

/// Refuses a `kind` declaration of `C::<a>`: that looks a symbol up, so it
/// names nothing. `header` starts at the name.
// Cost: O(n), n = length of the name.
pub(super) fn refuse_subscripted_name(header: &str, kind: &str) -> Result<(), PError> {
    let header = header.trim_start();
    let in_name = |c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':');
    let rest = header.trim_start_matches(in_name);
    if rest.starts_with('<') && header[..header.len() - rest.len()].ends_with("::") {
        return Err(unparsable_definition(kind, rest));
    }
    Ok(())
}

/// rakudo's error for a `kind` declaration that stops making sense at `at`.
// Cost: O(1).
fn unparsable_definition(kind: &str, at: &str) -> PError {
    PError::comp_adhoc_at(format!("Unable to parse {kind} definition"), at)
}

/// Refuses a named `kind` declaration that no block follows (`class does R {`,
/// `role A B {`): `header` starts at its name and `rest` follows what was read
/// of it.
// Cost: O(n), n = length of the header.
pub(super) fn require_definition(header: &str, rest: &str, kind: &str) -> Result<(), PError> {
    refuse_subscripted_name(header, kind)?;
    if rest.starts_with(['{', ';']) {
        return Ok(());
    }
    let read = header[..header.len() - rest.len()].trim_end();
    Err(unparsable_definition(kind, &header[read.len()..]))
}

/// Skips the `;` of the `unit` declaration `input` starts with; `rest` follows
/// its header. The end of the text is no substitute for it.
// Cost: O(1).
pub(super) fn end_of_unit_header<'a>(rest: &'a str, input: &str) -> Result<&'a str, PError> {
    if rest.is_empty() {
        let kind = input.split_whitespace().nth(1).unwrap_or("package");
        let message = format!("Unable to parse {kind} definition");
        return Err(PError::comp_adhoc_at(message, rest));
    }
    Ok(rest.strip_prefix(';').unwrap_or(rest))
}

/// Refuses the `;` that `rest` may start with where the block of a `what`
/// belongs.
// Cost: O(d), d = enclosing package depth.
pub(in crate::parser::stmt) fn require_block(rest: &str, what: &str) -> Result<(), PError> {
    if !rest.starts_with(';') {
        return Ok(());
    }
    let late = !crate::parser::stmt::simple::snapshot_package_path().is_empty()
        || crate::parser::stmt::simple::package_declared()
        || crate::parser::stmt::simple::statement_package().is_some();
    let (class, message) = if late {
        (
            "X::UnitScope::TooLate",
            format!("Too late for unit-scoped {what} definition;\nPlease use the block form."),
        )
    } else {
        (
            "X::UnitScope::MustHaveUnit",
            format!(
                "Semicolon form of '{what}' without 'unit' is illegal. You probably want to use 'unit {what}'"
            ),
        )
    };
    // Reported after the `;`, and at the end of a block or of the unit after
    // the white space too.
    let after = &rest[1..];
    let next = after.trim_start();
    let rest = if next.is_empty() || next.starts_with('}') {
        next
    } else {
        after
    };
    let mut error = PError::raw_with_what(message.clone(), Some(rest.len()), class, what);
    let exception = error
        .exception
        .take()
        .expect("raw_with_what carries its exception");
    Err(PError::fatal_with_exception_at(message, exception, rest))
}

/// The name of a brace-scoped `module`/`package` declarator, after its
/// keyword: `Name`, or nothing (`module { }`, `package :: { }`), which makes
/// an anonymous package. An anonymous one gets a freshly minted registry name
/// (`anon`), which renders as `<anon|N>` for a module and `<anon>` for a
/// package, as rakudo does. Returns the rest, the name, its span and whether
/// it is anonymous.
// Cost: O(|name|).
pub(in crate::parser::stmt) fn package_name_or_anon<'a>(
    input: &'a str,
    anon: fn() -> String,
) -> crate::parser::parse_result::PResult<'a, (String, crate::ast::SrcSpan, bool)> {
    let (rest, _) = crate::parser::helpers::ws(input)?;
    let anon_rest = rest
        .strip_prefix("::")
        .filter(|r| !r.starts_with(crate::parser::helpers::is_raku_identifier_start))
        .map_or(Ok((rest, ())), crate::parser::helpers::ws)
        .map(|(r, _)| r)?;
    if anon_rest.starts_with('{') {
        return Ok((anon_rest, (anon(), crate::ast::SrcSpan::NONE, true)));
    }
    // A named declarator needs whitespace after its keyword.
    if rest.len() == input.len() {
        return Err(PError::expected("package name"));
    }
    // `module ::N { }`: a leading `::` before the name declares `N` (#22962).
    let rest = rest
        .strip_prefix("::")
        .filter(|r| r.starts_with(crate::parser::helpers::is_raku_identifier_start))
        .unwrap_or(rest);
    let (after, name) = crate::parser::stmt::sub::declared_or_known_name(rest)?;
    let span = crate::parser::primary::source_span(rest, after);
    check_pseudo_package_in_decl(&name)?;
    Ok((after, (name, span, false)))
}
