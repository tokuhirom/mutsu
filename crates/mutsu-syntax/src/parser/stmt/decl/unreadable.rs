//! What rakudo says of a declarator (`my`, `has`, ...) that no variable
//! follows: `my Int;`, `my foo = 3`, `my foo(3)`, `has 3`.

use super::parse_decl_type_constraint;
use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::helpers::ws;
use crate::parser::parse_result::PError;
use crate::parser::stmt::idents::qualified_ident;
use crate::parser::stmt::modifier::is_stmt_modifier_keyword;
use crate::parser::stmt::{keyword, simple};

/// The refusal of what follows the declarator `scope`, from its type or name
/// on.
// Cost: O(n), n = length of the names, each looked up as a type.
pub(super) fn unreadable_declaration(scope: &str, declared: &str) -> PError {
    let mut name_at = declared;
    let mut types_read = 0;
    let mut types_end = declared;
    while let Ok((after, name)) = qualified_ident(name_at) {
        let next = ws(after).map_or(after, |(next, _)| next);
        let ended = next.is_empty()
            || next.starts_with([';', '}', ')', ']'])
            || is_stmt_modifier_keyword(next);
        if types_read > 1 && matches!(name.as_str(), "sub" | "multi" | "method") {
            break;
        }
        if !is_type(&name) {
            let assigned = next.starts_with(":=")
                || next.starts_with("::=")
                || next.starts_with('=') && !next.starts_with("==") && !next.starts_with("=>");
            let has_trait = ["is", "does", "of", "will"]
                .iter()
                .any(|word| keyword(word, next).is_some());
            if !name.contains("::") && (ended || assigned || has_trait) {
                return PError::malformed(
                    &format!("{scope} (did you mean to declare a sigilless \\{name} or ${name}?)"),
                    after,
                );
            }
            return undeclared_type(scope, &name, after);
        }
        let after_type =
            parse_decl_type_constraint(name_at).map_or(after, |(after_type, _)| after_type);
        // `my Int(3)`: the type a value is coerced from cannot be read.
        if after_type.len() == after.len()
            && let Some(source_type) = after.strip_prefix('(')
        {
            return crate::parser::primary::fail_goal_error_at(
                "typename",
                "')'",
                Some(source_type),
            );
        }
        types_read += 1;
        types_end = after_type;
        let next = ws(after_type).map_or(after_type, |(next, _)| next);
        let ended = next.is_empty()
            || next.starts_with([';', '}', ')', ']'])
            || is_stmt_modifier_keyword(next);
        if ended && types_read == 1 {
            return PError::malformed(
                &format!("{scope} (did you forget a variable after type?)"),
                after_type,
            );
        }
        if next.len() == name_at.len() {
            break;
        }
        name_at = next;
    }
    if types_read > 1 {
        return PError::raw(
            super::MULTIPLE_CONSTRAINTS.to_string(),
            Some(types_end.len()),
        );
    }
    PError::malformed(scope, declared)
}

/// Refuses `my foo ($a)`, whose type `foo` nothing declares. `declared` starts
/// with the type.
// Cost: O(n + s), n = length of the name, s = the open scopes.
pub(super) fn refuse_undeclared_type(scope: &str, declared: &str) -> Result<(), PError> {
    match qualified_ident(declared) {
        Ok((after, name)) if !is_type(&name) && !simple::has_unknown_imports() => {
            Err(undeclared_type(scope, &name, after))
        }
        _ => Ok(()),
    }
}

// Cost: O(1).
fn is_type(name: &str) -> bool {
    crate::known_types::is_known_type_constraint(name)
        || simple::is_user_declared_type(name)
        // An imported constant may hold a type: `constant T is export = long`.
        || simple::is_imported_value_term(name)
}

/// `my foo 3`: nothing declares `foo`, which leaves the declaration
/// unreadable. `after` follows the name.
// Cost: O(n), n = length of `name`.
fn undeclared_type(scope: &str, name: &str, after: &str) -> PError {
    let undeclared = format!("Type '{name}' is not declared");
    let malformed = format!("Malformed {scope}");
    let mut error = PError::comp_group_with_panic(
        CompileError::make_exception(
            "X::Undeclared",
            &[
                ("what", ErrAttr::str_from("Type")),
                ("symbol", ErrAttr::str_from(name)),
                ("suggestions", ErrAttr::array(Vec::new())),
                ("message", ErrAttr::str(undeclared.clone())),
            ],
        ),
        false,
        CompileError::make_exception(
            "X::Syntax::Malformed",
            &[
                ("what", ErrAttr::str_from(scope)),
                ("message", ErrAttr::str(malformed.clone())),
            ],
        ),
        format!("{undeclared}\n{malformed}"),
    );
    error.remaining_len = Some(after.len());
    error
}
