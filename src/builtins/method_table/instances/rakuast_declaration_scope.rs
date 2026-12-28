//! `is-lexical` of a RakuAST declaration, and `scope` / `default-scope` of the
//! declarations that are no written node (`Declaration::External`,
//! `VarDeclaration::Implicit::*`), as rakudo 2026.12 answers them (#24929).

use super::super::{Handler, MethodRow, Named, RowFlags};
use super::rakuast_visit::native_node;
use crate::rakuast::{RakuAstClass as C, RakuAstNode};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// `Declaration::LexicalPackage` has no default scope, and every question that
/// needs one dies.
const NO_SCOPE: &str = "default-scope is not implemented on RakuAST::Declaration::LexicalPackage";

/// Whether the declaration `node` makes a lexical; `None` for a class that has
/// no `is-lexical` (`ParameterTarget::Var` has none, and no node that declares
/// nothing).
// Cost: O(f), f = fields of the node.
fn node_is_lexical(node: &RakuAstNode) -> Option<bool> {
    let scopes: &[&str] = match node.class {
        // Rakudo: an enum and a subset always name something in their scope.
        C::TypeEnum
        | C::TypeSubset
        | C::VarDeclarationImplicitSelf
        | C::VarDeclarationPlaceholderNamed
        | C::VarDeclarationPlaceholderPositional
        | C::VarDeclarationPlaceholderSlurpyArray
        | C::VarDeclarationPlaceholderSlurpyHash
        | C::DeclarationImport => return Some(true),
        C::DeclarationResolvedConstant => return Some(false),
        // An `our` variable is a lexical alias.
        C::VarDeclarationSimple | C::VarDeclarationAnonymous | C::VarDeclarationSignature => {
            &["my", "state", "our"]
        }
        C::Sub
        | C::Method
        | C::Submethod
        | C::RegexDeclaration
        | C::TokenDeclaration
        | C::RuleDeclaration => &["my", "state", "our", "unit"],
        C::Class
        | C::Role
        | C::Grammar
        | C::Module
        | C::Package
        | C::Native
        | C::TypeCapture
        | C::ParameterTargetTerm
        | C::VarDeclarationConstant
        | C::VarDeclarationImplicitConstant
        | C::VarDeclarationTerm => &["my", "state"],
        _ => return None,
    };
    let scope = crate::value::node_accessor_value(node, "scope");
    Some(scope.is_none_or(|scope| scopes.contains(&scope.to_string_value().as_str())))
}

/// `scope` and `default-scope` of a node that stands for a declaration nobody
/// wrote: `package` for a constant found through its package, else `my`. The
/// written scope of an implicit constant is an accessor.
// Cost: O(1).
fn implicit_node_scope(node: &RakuAstNode, default: bool) -> Option<Value> {
    match node.class {
        C::DeclarationResolvedConstant => Some(Value::str_from("package")),
        C::VarDeclarationImplicitSelf | C::VarDeclarationImplicitConstant => {
            default.then(|| Value::str_from("my"))
        }
        _ => None,
    }
}

/// The scope of a declaration object: the one its declaration was written with
/// (an enum's), else `my`.
// Cost: O(1).
fn object_scope(target: &Value) -> Result<Value, RuntimeError> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return Ok(Value::str_from("my"));
    };
    if class_name == crate::sym!("RakuAST::Declaration::LexicalPackage") {
        return Err(RuntimeError::new(NO_SCOPE));
    }
    Ok(attributes
        .as_map()
        .get("scope")
        .cloned()
        .unwrap_or_else(|| Value::str_from("my")))
}

/// `Declaration.is-lexical`.
// Cost: O(f), f = fields of the node.
fn is_lexical(
    _interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if let Some(node) = native_node(target)
        && let ValueView::RakuAst(node) = node.view()
    {
        return node_is_lexical(node).map(|lexical| Ok(Value::truth(lexical)));
    }
    Some(object_scope(target).map(|scope| {
        let scope = scope.to_string_value();
        Value::truth(scope == "my" || scope == "state")
    }))
}

/// `Declaration.scope`; `None` for a written node, whose accessor answers.
// Cost: O(1).
fn scope(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let Some(node) = native_node(target)
        && let ValueView::RakuAst(node) = node.view()
    {
        return implicit_node_scope(node, false).map(Ok);
    }
    Some(object_scope(target))
}

/// `Declaration.default-scope`; `None` as for [`scope`].
// Cost: O(1).
fn default_scope(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let Some(node) = native_node(target)
        && let ValueView::RakuAst(node) = node.view()
    {
        return implicit_node_scope(node, true).map(Ok);
    }
    Some(object_scope(target).map(|_| Value::str_from("my")))
}

const fn row(owner: &'static str, name: &'static str, handler: Handler) -> MethodRow {
    MethodRow {
        owner,
        name,
        arity: 0,
        handler,
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    }
}

const fn lexical_row(owner: &'static str) -> MethodRow {
    row(owner, "is-lexical", Handler::Interp(is_lexical))
}

const fn scope_row(owner: &'static str) -> MethodRow {
    row(owner, "scope", Handler::Narrow(scope))
}

const fn default_scope_row(owner: &'static str) -> MethodRow {
    row(owner, "default-scope", Handler::Narrow(default_scope))
}

pub(super) static ROWS: &[MethodRow] = &[
    lexical_row("RakuAST::Declaration::External"),
    lexical_row("RakuAST::Declaration::Import"),
    lexical_row("RakuAST::Declaration::LexicalPackage"),
    lexical_row("RakuAST::Declaration::ResolvedConstant"),
    lexical_row("RakuAST::Package"),
    lexical_row("RakuAST::ParameterTarget::Term"),
    lexical_row("RakuAST::Routine"),
    lexical_row("RakuAST::Type::Capture"),
    lexical_row("RakuAST::Type::Enum"),
    lexical_row("RakuAST::Type::Subset"),
    lexical_row("RakuAST::VarDeclaration::Anonymous"),
    lexical_row("RakuAST::VarDeclaration::Constant"),
    lexical_row("RakuAST::VarDeclaration::Implicit::Constant"),
    lexical_row("RakuAST::VarDeclaration::Implicit::Self"),
    lexical_row("RakuAST::VarDeclaration::Implicit::Special"),
    lexical_row("RakuAST::VarDeclaration::Placeholder"),
    lexical_row("RakuAST::VarDeclaration::Signature"),
    lexical_row("RakuAST::VarDeclaration::Simple"),
    lexical_row("RakuAST::VarDeclaration::Term"),
    scope_row("RakuAST::Declaration::External"),
    default_scope_row("RakuAST::Declaration::External"),
    scope_row("RakuAST::Declaration::LexicalPackage"),
    default_scope_row("RakuAST::Declaration::LexicalPackage"),
    scope_row("RakuAST::Declaration::ResolvedConstant"),
    default_scope_row("RakuAST::Declaration::ResolvedConstant"),
    default_scope_row("RakuAST::VarDeclaration::Implicit"),
    scope_row("RakuAST::VarDeclaration::Implicit::Special"),
    default_scope_row("RakuAST::VarDeclaration::Implicit::Special"),
];
