//! Compile-time values of external and imported RakuAST declarations.

use super::super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::runtime::lexical_imports::LexicalImport;
use crate::symbol::Symbol;
use crate::value::{ItemValueExt, RuntimeError, Value, ValueView};

/// The value a declaration's `lexical-name` (`&say`, `&infix:<==>`, `Str`)
/// denotes in the asking compilation scope.
// Cost: O(s) for an imported routine, s = visible lexical import sets;
// otherwise the interpreter's name lookup cost.
pub(super) fn external_value(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // A module-built Import can carry its value directly (CompUnit::Util).
    if let Some(value) =
        super::rakuast_compile_state::built_import_field(target, "compile-time-value")
    {
        return Some(Ok(value));
    }
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    let text = |key: &str| attributes.as_map().get(key).map(|n| n.to_string_value());
    let name = text(crate::rakuast::FULL_NAME).or_else(|| text("lexical-name"))?;
    let declaration = attributes
        .as_map()
        .get(crate::rakuast::DECLARED_BY)
        .cloned();
    if let Some(routine) = name.strip_prefix('&') {
        if class_name == crate::sym!("RakuAST::Declaration::Import") {
            let chain = interp.compile_time_import_chain();
            if let Some(binding) = interp
                .module
                .lexical_import_binding(&chain, Symbol::intern(routine))
            {
                let value = match binding {
                    LexicalImport::Code(value) => value,
                    LexicalImport::Routine(def) => {
                        interp.sub_value_from_function_def((*def).clone())
                    }
                };
                return Some(Ok(value));
            }
        }
        let found = interp.resolve_code_var(routine);
        if !matches!(found.view(), ValueView::Sub(_))
            // Analysis can run in a module's scope while its import is in the caller's.
            && let Some(imported) = interp.unit_import_routine(crate::runtime::main_unit(), routine)
        {
            return Some(Ok(imported));
        }
        // What a `use` of a `.AST` unit imports: that unit has not run.
        if !matches!(found.view(), ValueView::Sub(_) | ValueView::Routine { .. })
            && let Some(declaration) = declaration
        {
            return Some(run_declaration(interp, &declaration, &name));
        }
        return Some(Ok(found));
    }
    // An enum or subset of the unit, or a member of the enum.
    if let Some(declaration) = declaration {
        return Some(run_declaration(interp, &declaration, &name));
    }
    if name == "Nil" {
        return Some(Ok(Value::NIL));
    }
    if crate::core_type_names::contains(&name) {
        return Some(Ok(Value::package(Symbol::intern(&name))));
    }
    if let Some(term) = interp.compile_time_term(&name) {
        return Some(Ok(term));
    }
    let value = interp.eval_code_string(&name);
    // The package of a `.AST` unit, which has not run: its type object.
    if value.is_err() && class_name == crate::sym!("RakuAST::Declaration::LexicalPackage") {
        return Some(Ok(Value::package(Symbol::intern(&name))));
    }
    Some(value)
}

/// The value of `name` once `declaration` (an `enum`, `subset` or `use` node)
/// has run, as rakudo has it from the parse on.
// Cost: as the `EVAL` of the declaration.
fn run_declaration(
    interp: &mut Interpreter,
    declaration: &Value,
    name: &str,
) -> Result<Value, RuntimeError> {
    let tree =
        crate::rakuast::declared_lookup(&crate::rakuast::Item::from_value(declaration), name);
    interp.eval_rakuast_node(&tree.to_value())
}

/// The value a `value` or `compile-time-value` field of a resolution holds:
/// itself, or what the declaration object standing in for it makes.
// Cost: O(1), or as [`external_value`].
pub(super) fn held_value(interp: &mut Interpreter, value: Value) -> Result<Value, RuntimeError> {
    let stands_in = matches!(value.view(), ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("RakuAST::VarDeclaration::Implicit::EnumValue")
            || class_name == crate::sym!("RakuAST::Declaration::External::Constant"));
    if stands_in && let Some(made) = external_value(interp, &value, &[], Named::NONE) {
        return made;
    }
    Ok(value)
}

/// `compile-time-value` of an implicit declaration: an enum member's value, a
/// special variable's `Any` (`Nil` for `$/` and `$!`). A block's topic and `&?ROUTINE` have none.
// Cost: O(1), or as [`external_value`].
pub(super) fn implicit_value(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    match class_name.as_str() {
        "RakuAST::VarDeclaration::Implicit::EnumValue" => {
            external_value(interp, target, args, named)
        }
        "RakuAST::VarDeclaration::Implicit::Special"
        | "RakuAST::VarDeclaration::Implicit::Outer" => {
            let nil = attributes
                .as_map()
                .get("name")
                .is_some_and(|name| name.to_string_value() != "$_");
            Some(Ok(if nil {
                Value::NIL
            } else {
                Value::package(crate::sym!("Any"))
            }))
        }
        _ => None,
    }
}

/// `has-compile-time-value` of an implicit declaration; a plain
/// `Declaration::External` has no such method.
// Cost: O(1).
fn implicit_has_value(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let has = match target.view() {
        ValueView::Instance { class_name, .. } => match class_name.as_str() {
            "RakuAST::Declaration::External" => return None,
            "RakuAST::VarDeclaration::Implicit::BlockTopic"
            | "RakuAST::VarDeclaration::Implicit::Routine" => false,
            _ => true,
        },
        _ => true,
    };
    Some(Ok(Value::truth(has)))
}

/// `EnumValue.value`; no other of these declarations has a `value`.
// Cost: as [`external_value`].
fn enum_member_value(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    matches!(target.view(), ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("RakuAST::VarDeclaration::Implicit::EnumValue"))
    .then(|| external_value(interp, target, args, named))
    .flatten()
}

const fn implicit_row(name: &'static str, handler: Handler) -> MethodRow {
    MethodRow {
        owner: "RakuAST::VarDeclaration::Implicit::Special",
        name,
        arity: 0,
        handler,
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    }
}

const fn external_row(name: &'static str, handler: Handler) -> MethodRow {
    MethodRow {
        owner: "RakuAST::Declaration::External",
        name,
        arity: 0,
        handler,
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    }
}

// Cost: O(1).
fn has_value(_target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::TRUE)
}

pub(super) static ROWS: &[MethodRow] = &[
    external_row("maybe-compile-time-value", Handler::Interp(external_value)),
    external_row("has-compile-time-value", Handler::Pure(has_value)),
    implicit_row("compile-time-value", Handler::Interp(implicit_value)),
    implicit_row("maybe-compile-time-value", Handler::Interp(implicit_value)),
    implicit_row(
        "has-compile-time-value",
        Handler::Narrow(implicit_has_value),
    ),
    implicit_row("value", Handler::Interp(enum_member_value)),
];
