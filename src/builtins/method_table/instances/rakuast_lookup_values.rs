//! `compile-time-value` / `maybe-compile-time-value` of the lookups whose value
//! is their resolution's (#14916), and of the derived types built from them
//! (`Type::Definedness`, `Type::Parameterized`, `Type::Coercion`): a type name
//! (`Type::Simple`, `Type::Setting`;
//! rakudo's `RakuAST::Meta` / `RakuAST::CompileTimeValue`) and a lexical
//! variable (`Var::Lexical.maybe-compile-time-value`).
//!
//! Measured on rakudo 2026.09 (`RAKUDO_RAKUAST=1`), in `$*CU` at CHECK time:
//! `Str` answers the type object `Str`, a unit's `class Foo` answers `Foo`;
//! `$x` of `my Int $x` answers `Int` (its container's type object), an untyped
//! variable, a parameter or `$_` of a file answers `Any`, `&say` the routine. A node
//! built by hand is not resolved: a type name dies with `'Int' has not been
//! resolved.`, a variable with `This element has not been resolved.`.

use super::super::{Handler, MethodRow, Named, RowFlags};
use super::rakuast_accessors::compiled_value;
use crate::rakuast::RakuAstClass;
use crate::runtime::Interpreter;
use crate::value::ItemValueExt;
use crate::value::{RuntimeError, Value, ValueView};

/// The compile-time value of a lookup's `resolution`, by the kind of
/// declaration it resolved to; `None` for a kind that has none.
// Cost: O(1) plus the interpreter's lookup of a core or imported name.
pub(super) fn resolution_value(
    interp: &mut Interpreter,
    resolution: &Value,
) -> Option<Result<Value, RuntimeError>> {
    match resolution.view() {
        ValueView::Instance { class_name, .. } => match class_name.as_str() {
            "RakuAST::Declaration::External::Setting"
            | "RakuAST::Declaration::External::Constant"
            | "RakuAST::Declaration::Import"
            | "RakuAST::Declaration::LexicalPackage" => {
                super::rakuast_node::external_value(interp, resolution, &[], Named::NONE)
            }
            "RakuAST::VarDeclaration::Implicit::EnumValue"
            | "RakuAST::VarDeclaration::Implicit::Special"
            | "RakuAST::VarDeclaration::Implicit::Outer" => {
                super::rakuast_external_value::implicit_value(interp, resolution, &[], Named::NONE)
            }
            // A block's topic, `&?ROUTINE`, a name of the scope around an
            // `EVAL`: rakudo's class has no such method, and says so.
            "RakuAST::VarDeclaration::Implicit::BlockTopic"
            | "RakuAST::VarDeclaration::Implicit::Routine"
            | "RakuAST::Declaration::External" => Some(interp.call_method_with_values(
                resolution.clone(),
                "compile-time-value",
                Vec::new(),
            )),
            _ => None,
        },
        ValueView::RakuAst(node) => match node.class {
            RakuAstClass::VarDeclarationSimple | RakuAstClass::ParameterTargetVar => {
                variable_value(interp, node)
            }
            RakuAstClass::VarDeclarationImplicitSelf => {
                Some(Ok(Value::package(crate::sym!("Any"))))
            }
            // A multi-part core type name: the type object it holds.
            RakuAstClass::DeclarationResolvedConstant => {
                let value = crate::value::node_accessor_value(node, "compile-time-value")?;
                Some(super::rakuast_external_value::held_value(interp, value))
            }
            RakuAstClass::DeclarationImport => {
                super::rakuast_compile_state::built_import_field(resolution, "compile-time-value")
                    .map(Ok)
            }
            // A unit-declared routine, package, subset, ...: its meta-object.
            _ => super::rakuast_node::sub_value(interp, resolution, &[], Named::NONE),
        },
        _ => None,
    }
}

/// What a declared variable holds at compile time: an empty array or hash of
/// its type, a scalar's literal `is default(…)`, else its container's type. A
/// native scalar has no object, which reads as `Mu`.
// Cost: O(t + f), t = the declaration's traits, f = its fields.
pub(super) fn variable_value(
    interp: &mut Interpreter,
    node: &crate::rakuast::RakuAstNode,
) -> Option<Result<Value, RuntimeError>> {
    let field = |name: &str| crate::value::node_accessor_value(node, name);
    let sigil = field("sigil").map(|sigil| sigil.to_string_value());
    let is_container = match &sigil {
        Some(sigil) => matches!(sigil.as_str(), "@" | "%"),
        None => field("name").is_some_and(|n| n.to_string_value().starts_with(['@', '%'])),
    };
    if is_container {
        let container = field(if sigil.is_some() {
            "container-type"
        } else {
            "compile-time-value"
        })?;
        return Some(interp.call_method_with_values(container, "new", Vec::new()));
    }
    if sigil.as_deref() == Some("$")
        && let Some(traits) = field("traits")
        && let ValueView::Array(items, _) = traits.view()
        && let Some(default) = items.iter().find_map(default_argument)
        && let Some(value) = maybe_value(interp, &default, &[], Named::NONE)
        && !matches!(&value, Ok(value) if value.is_nil())
    {
        return Some(value);
    }
    let declared = field("compile-time-value")?;
    if let ValueView::Package(name) = declared.view()
        && crate::native_types::is_native_type_name(name.as_str())
    {
        return Some(Ok(Value::package(crate::sym!("Mu"))));
    }
    Some(Ok(declared))
}

/// The expression of an `is default(…)` trait.
// Cost: O(1).
fn default_argument(item: &Value) -> Option<Value> {
    fn held(node: &Value, name: &str) -> Option<Value> {
        match node.view() {
            ValueView::RakuAst(node) => crate::value::node_accessor_value(node, name),
            _ => None,
        }
    }
    let name = held(&held(item, "name")?, "canonicalize")?;
    if name.to_string_value() != "default" {
        return None;
    }
    let mut value = held(item, "argument")?;
    for step in ["semilist", "statements"] {
        value = held(&value, step)?;
    }
    let ValueView::Array(statements, _) = value.view() else {
        return None;
    };
    let [statement] = &statements[..] else {
        return None;
    };
    held(statement, "expression")
}

/// The resolution `target`'s lookup node carries, or the "not resolved" error
/// rakudo raises for it, in which a type goes by its name.
// Cost: O(f), f = fields of the node.
pub(super) fn resolution_of(target: &Value) -> Result<Value, RuntimeError> {
    let ValueView::RakuAst(node) = target.view() else {
        return Err(RuntimeError::new("This element has not been resolved."));
    };
    let resolution = crate::value::node_accessor_value(node, "resolution").unwrap_or(Value::NIL);
    if !resolution.is_nil() {
        return Ok(resolution);
    }
    let what = match node.class {
        RakuAstClass::TypeSimple | RakuAstClass::TypeSetting => {
            let name = crate::value::node_accessor_value(node, "name")
                .and_then(|name| match name.view() {
                    ValueView::RakuAst(name) => {
                        crate::value::node_accessor_value(name, "canonicalize")
                    }
                    _ => None,
                })
                .map(|n| n.to_string_value())
                .unwrap_or_default();
            format!("'{name}'")
        }
        _ => "This element".to_string(),
    };
    Err(RuntimeError::new(format!(
        "{what} has not been resolved. Type: {}",
        node.class.printed_name()
    )))
}

/// `Lookup.resolved-value`: the compile-time value of the resolution `target`
/// carries, or the "not resolved" error.
// Cost: as `resolution_value`.
pub(super) fn value_of_resolution(
    interp: &mut Interpreter,
    target: &Value,
) -> Result<Value, RuntimeError> {
    let resolution = resolution_of(target)?;
    resolution_value(interp, &resolution).unwrap_or(Ok(Value::NIL))
}

/// `Type::Simple.compile-time-value` / `Var::Lexical.maybe-compile-time-value`:
/// the value the lookup's resolution has at compile time (a type object, a
/// variable's container type, a routine). `None` for any other node.
// Cost: as `resolution_value`.
pub(super) fn lookup_value(
    interp: &mut Interpreter,
    target: &Value,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::RakuAst(node) = target.view() else {
        return None;
    };
    let resolution = match node.class {
        RakuAstClass::TypeSimple
        | RakuAstClass::TypeSetting
        | RakuAstClass::VarLexical
        | RakuAstClass::TermName
        | RakuAstClass::TermEnum => resolution_of(target),
        RakuAstClass::TypeDefinedness
        | RakuAstClass::TypeParameterized
        | RakuAstClass::TypeCoercion => return derived_type_value(interp, target, node),
        _ => return None,
    };
    let resolution = match resolution {
        Ok(resolution) => resolution,
        Err(err) => return Some(Err(err)),
    };
    Some(resolution_value(interp, &resolution).unwrap_or(Ok(Value::NIL)))
}

/// `Int:D`, `Array[Int]`, `Str(Int)`: the type a derived type node names. As
/// in rakudo, every type name in it must be resolved first (an unresolved one
/// raises its own "has not been resolved"), the parameterization's arguments
/// before its base, a definedness's or coercion's base before its constraint;
/// the type itself is then built by evaluating the node.
// Cost: O(t) for the t type names in the node, plus building the type.
fn derived_type_value(
    interp: &mut Interpreter,
    target: &Value,
    node: &crate::rakuast::RakuAstNode,
) -> Option<Result<Value, RuntimeError>> {
    let mut parts: Vec<Value> = Vec::new();
    let field = |name: &str| crate::value::node_accessor_value(node, name);
    if node.class == RakuAstClass::TypeParameterized {
        if let Some(args) = field("args")
            && let ValueView::RakuAst(args) = args.view()
            && let Some(list) = crate::value::node_accessor_value(args, "args")
            && let ValueView::Array(items, _) = list.view()
        {
            parts.extend(items.iter().cloned());
        }
        parts.extend(field("base-type"));
    } else {
        parts.extend(field("base-type"));
        parts.extend(field("constraint"));
    }
    for part in &parts {
        if let ValueView::RakuAst(inner) = part.view()
            && matches!(
                inner.class,
                RakuAstClass::TypeSimple
                    | RakuAstClass::TypeSetting
                    | RakuAstClass::TypeDefinedness
                    | RakuAstClass::TypeParameterized
                    | RakuAstClass::TypeCoercion
            )
            && let Some(Err(err)) = lookup_value(interp, part)
        {
            return Some(Err(err));
        }
    }
    Some(interp.eval_rakuast_node(target))
}

/// The one `maybe-compile-time-value` row of a plain RakuAST node (every
/// class shares the node's dispatch shape): a lookup's resolution value, a
/// literal's value, a quoted string's text.
// Cost: as `lookup_value`, or O(s) for a quoted string, s = its length.
fn maybe_value(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let target = super::rakuast_visit::native_node(target)?;
    let ValueView::RakuAst(node) = target.view() else {
        return None;
    };
    // A quote's literal value, its words too (`<a 42>`, #17922).
    if matches!(
        node.class,
        RakuAstClass::QuotedString | RakuAstClass::Heredoc
    ) {
        return Some(Ok(super::rakuast_quoted_literal::literal_value(
            node, false,
        )
        .unwrap_or(Value::NIL)));
    }
    if matches!(
        node.class,
        RakuAstClass::VarDeclarationImplicitConstant
            | RakuAstClass::DeclarationResolvedConstant
            | RakuAstClass::TypeCapture
    ) {
        return resolution_value(interp, &target);
    }
    if let Some(answer) = lookup_value(interp, &target) {
        return Some(answer);
    }
    Some(Ok(
        (crate::rakuast_model::literal_queries::literal_compile_time_value(node)).to_value(),
    ))
}

macro_rules! lookup_row {
    ($owner:literal, $name:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Interp($handler),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

// `compile-time-value` is served by the node's one row of that name
// (`compiled_value`, which reaches [`lookup_value`] through `sub_value`); these
// rows declare it on the classes that have it.
pub(super) static ROWS: &[MethodRow] = &[
    lookup_row!(
        "RakuAST::Type::Simple",
        "compile-time-value",
        compiled_value
    ),
    lookup_row!(
        "RakuAST::Type::Simple",
        "maybe-compile-time-value",
        maybe_value
    ),
    lookup_row!(
        "RakuAST::Type::Setting",
        "compile-time-value",
        compiled_value
    ),
    lookup_row!(
        "RakuAST::Type::Setting",
        "maybe-compile-time-value",
        maybe_value
    ),
    lookup_row!(
        "RakuAST::Var::Lexical",
        "maybe-compile-time-value",
        maybe_value
    ),
    lookup_row!(
        "RakuAST::Term::Name",
        "maybe-compile-time-value",
        maybe_value
    ),
    lookup_row!(
        "RakuAST::Type::Definedness",
        "compile-time-value",
        compiled_value
    ),
    lookup_row!(
        "RakuAST::Type::Definedness",
        "maybe-compile-time-value",
        maybe_value
    ),
    lookup_row!(
        "RakuAST::Type::Parameterized",
        "compile-time-value",
        compiled_value
    ),
    lookup_row!(
        "RakuAST::Type::Parameterized",
        "maybe-compile-time-value",
        maybe_value
    ),
    lookup_row!(
        "RakuAST::Type::Coercion",
        "compile-time-value",
        compiled_value
    ),
    lookup_row!(
        "RakuAST::Type::Coercion",
        "maybe-compile-time-value",
        maybe_value
    ),
];
