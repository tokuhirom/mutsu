//! A parameter with two types in front of its variable (`sub f(Int Str $x)`),
//! which rakudo reads to the end and then refuses.

use super::type_constraint::parse_type_constraint_expr;
use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::helpers::ws;
use crate::parser::parse_result::PError;
use crate::parser::stmt::{keyword, simple};
use crate::symbol::Symbol;

const ONE_TYPE: &str = "may only have one prefix type constraint";

/// Refuses the parameter at `param` when another type stands at `behind`, the
/// text behind its type `first`.
// Cost: O(n), n = length of the types, each looked up.
pub(super) fn refuse(param: &str, first: &str, behind: &str) -> Result<(), PError> {
    let mut outer = first.to_string();
    let mut inner = None;
    let mut rest = behind;
    while let Some((after, name)) = parse_type_constraint_expr(rest).filter(|(_, n)| is_type(n)) {
        if let Some(previous) = inner.replace(name) {
            outer = previous;
        }
        rest = ws(after)?.0;
    }
    let marked = rest.trim_start_matches([':', '*', '+', '|']);
    let named = marked.starts_with(['$', '@', '%', '&', '\\']);
    let Some(inner) = inner else {
        // `Int Foo $x`: what stands there is no type.
        let undeclared = parse_type_constraint_expr(behind)
            .is_some_and(|(after, _)| after.trim_start().starts_with(['$', '@', '%', '&', '\\']));
        return if undeclared {
            let mut error = PError::malformed("parameter", behind);
            error.remaining_len = Some(behind.len() + crate::parser::primary::gap_before(behind));
            Err(error)
        } else {
            Ok(())
        };
    };
    let ends = rest.is_empty()
        || rest.starts_with([')', ']', ',', ';', '=', '{'])
        || ["is", "does", "where"]
            .iter()
            .any(|word| keyword(word, rest).is_some());
    if !named && !ends {
        return Ok(());
    }
    if !named {
        return Err(one_type("A parameter", param));
    }
    let sigil = marked.starts_with(['$', '@', '%', '&']);
    let end = marked[1..]
        .find(|c: char| !(c.is_alphanumeric() || "_-'!.*".contains(c)))
        .map_or(marked.len(), |at| at + 1);
    let variable = marked[usize::from(!sigil)..end].trim_end_matches('!');
    let who = format!("Parameter {variable}");
    if !sigil {
        return Err(one_type(&who, param));
    }
    let message =
        format!("{inner} not allowed here; variable list already declared with type {outer}");
    let conflict = CompileError::make_exception(
        "X::Syntax::Variable::ConflictingTypes",
        &[
            ("outer", ErrAttr::package(Symbol::intern(&outer))),
            ("inner", ErrAttr::package(Symbol::intern(&inner))),
            ("message", ErrAttr::str(message.clone())),
        ],
    );
    let whole = format!("{message}\n{who} {ONE_TYPE}");
    let group = CompileError::make_comp_group(
        whole.clone(),
        Some(exception(&who, variable).ahead_of_end(param.len())),
        vec![conflict.ahead_of_end(marked.len())],
        vec![],
    );
    Err(PError::fatal_with_exception_at(
        format!("X::Comp::Group: {whole}"),
        Box::new(group),
        param,
    ))
}

/// Whether `name`, with or without a smiley, names a type.
// Cost: O(n), n = length of the name.
fn is_type(name: &str) -> bool {
    let base = [":D", ":U", ":_"]
        .iter()
        .find_map(|smiley| name.strip_suffix(smiley))
        .unwrap_or(name);
    crate::known_types::is_known_type_constraint(base) || simple::is_user_declared_type(base)
}

// Cost: O(n), n = length of `who`.
fn exception(who: &str, variable: &str) -> CompileError {
    CompileError::make_exception(
        "X::Parameter::MultipleTypeConstraints",
        &[
            ("parameter", ErrAttr::str(variable.to_string())),
            ("message", ErrAttr::str(format!("{who} {ONE_TYPE}"))),
        ],
    )
}

/// The refusal without a variable whose type list `ConflictingTypes` names.
// Cost: O(n), n = length of `who`.
fn one_type(who: &str, param: &str) -> PError {
    let variable = who.strip_prefix("Parameter ").unwrap_or("");
    PError::fatal_with_exception_at(
        format!("{who} {ONE_TYPE}"),
        Box::new(exception(who, variable)),
        param,
    )
}
