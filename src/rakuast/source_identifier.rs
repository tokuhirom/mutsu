//! Conversion of source-written identifiers, independent of generated helpers.
use super::view::{call_name, leaf_field, node_field, unsupported};
use super::{RakuAstClass, RakuAstNode, name_parts};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::scope::NameScope;
use crate::value::Value;

/// Source provenance applies to this identifier only. Arguments still pass
/// through ordinary conversion, including its generated-construct guards.
// Cost: O(n), n = identifier length and converted argument nodes.
pub(super) fn written_identifier(
    names: &NameScope,
    expr: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    match expr {
        Expr::Var(name) => Ok(written_variable("$", name)),
        Expr::ArrayVar(name) => Ok(written_variable("@", name)),
        Expr::HashVar(name) => Ok(written_variable("%", name)),
        Expr::CodeVar(name) => Ok(written_variable("&", name)),
        Expr::Call { name, args, listop } | Expr::UserRoutineCall { name, args, listop } => {
            named_routine_call(names, expr, name.as_str(), args, *listop)
        }
        _ => Err(unsupported(
            "source identifier without an identifier expression",
        )),
    }
}

pub(super) fn named_routine_call(
    names: &NameScope,
    expr: &Expr,
    name: &str,
    args: &[Expr],
    listop: bool,
) -> Result<RakuAstNode, ParseFailure> {
    let mut node = call_name(names, name, args, listop)?;
    // The parser emits ControlFlow/Last/Next/Redo for the core controls.
    // A Call with one of these names therefore records a routine that
    // shadowed the control through an import; keep that choice through AST.
    if matches!(expr, Expr::UserRoutineCall { .. })
        || (matches!(expr, Expr::Call { .. }) && matches!(name, "last" | "next" | "redo"))
    {
        node.fields
            .push(super::declared_routines::user_call_field());
    }
    Ok(node)
}

/// A source-written name is never an anonymous parser temporary.
// Cost: O(n), n = identifier length.
pub(super) fn written_variable(sigil: &str, name: &str) -> RakuAstNode {
    // The user lexical `$self` is keyed `"$self"` (ADR-0061); it reads `$self`.
    let name = if sigil == "$" && name == crate::env_key_names::LEX_SELF {
        "self"
    } else {
        name
    };
    // A `$!x` private attribute is a `Var::Attribute` of the whole spelling; a
    // `$.x` public one a `Var::Attribute::Public` whose `name` is the whole
    // spelling too (measured on 2026.09).
    if name.len() > 1 && name.starts_with('!') {
        return RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarAttribute,
            fields: vec![leaf_field(None, Value::str(format!("{sigil}{name}")))],
        };
    }
    if name.len() > 1 && name.starts_with('.') {
        return RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarAttributePublic,
            fields: vec![leaf_field(
                Some("name"),
                Value::str(format!("{sigil}{name}")),
            )],
        };
    }
    if name.len() > 1 && name.starts_with('*') {
        return RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarDynamic,
            fields: vec![leaf_field(None, Value::str(format!("{sigil}{name}")))],
        };
    }
    // `$~MAIN` / `@~MAIN`: a slang variable, whose `name` is what follows the
    // `~` (rakudo keeps no sigil and renders it as `$~MAIN`).
    if let Some(slang) = name.strip_prefix('~')
        && !slang.is_empty()
    {
        return RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarSlang,
            fields: vec![leaf_field(Some("name"), Value::str(slang.to_string()))],
        };
    }
    // `$=pod` / `$=finish`: a Pod variable, whose `name` is what follows `$=`.
    if sigil == "$"
        && let Some(pod) = name.strip_prefix('=')
        && matches!(pod, "pod" | "finish")
    {
        return RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarDoc,
            fields: vec![leaf_field(None, Value::str(pod.to_string()))],
        };
    }
    if name_parts::is_qualified_identifier(name) {
        return RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarPackage,
            fields: vec![
                node_field(Some("name"), name_parts::qualified_name(name)),
                leaf_field(Some("sigil"), Value::str(sigil.to_string())),
            ],
        };
    }
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::VarLexical,
        fields: vec![leaf_field(None, Value::str(format!("{sigil}{name}")))],
    }
}
