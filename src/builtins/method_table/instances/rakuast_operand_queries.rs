//! `category`, `num-traits` and `resolved-value` of the RakuAST nodes, the
//! methods rakudo 2026.12 added (#24873), on the classes rakudo declares them
//! on.

use super::super::{Handler, MethodRow, Named, RowFlags};
use super::rakuast_visit::native_node;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! category_row {
    ($owner:literal, $category:literal) => {
        MethodRow {
            owner: $owner,
            name: "category",
            arity: 0,
            handler: Handler::Pure(|_, _| Ok(Value::str_from($category))),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

macro_rules! num_traits_row {
    ($owner:literal) => {
        MethodRow {
            owner: $owner,
            name: "num-traits",
            arity: 0,
            handler: Handler::Interp(num_traits),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

macro_rules! resolved_value_row {
    ($owner:literal) => {
        MethodRow {
            owner: $owner,
            name: "resolved-value",
            arity: 0,
            handler: Handler::Interp(resolved_value),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

/// The answer of the lookup or declaration `target` to its accessor `name`;
/// `None` for a node whose class does not declare it. The dispatch shape of a
/// RakuAST node holds one row of a name for every class, so the handlers
/// below decline the classes that have no such method.
// Cost: O(f), f = fields of the node.
fn declared_accessor(node: &Value, name: &str) -> Option<Value> {
    match node.view() {
        ValueView::RakuAst(held) => crate::value::node_accessor_value(held, name),
        _ => None,
    }
}

/// How many traits a declaration carries, those rakudo adds to an `enum`
/// included.
// Cost: O(f + t), f = fields of the node, t = its traits.
fn num_traits(
    _interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let traits = declared_accessor(&native_node(target)?, "traits")?;
    let count = match traits.view() {
        ValueView::Array(items, _) => items.len(),
        _ => 0,
    };
    Some(Ok(Value::int(count as i64)))
}

/// `self.resolution.compile-time-value`; a node that is not resolved dies.
// Cost: as `rakuast_lookup_values::value_of_resolution`.
fn resolved_value(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let node = native_node(target)?;
    declared_accessor(&node, "is-resolved")?;
    Some(super::rakuast_lookup_values::value_of_resolution(
        interp, &node,
    ))
}

pub(super) static ROWS: &[MethodRow] = &[
    category_row!("RakuAST::Infixish", "infix"),
    category_row!("RakuAST::Prefixish", "prefix"),
    category_row!("RakuAST::Postfixish", "postfix"),
    category_row!("RakuAST::Postcircumfix", "postcircumfix"),
    category_row!("RakuAST::Circumfix::Parentheses", "circumfix"),
    num_traits_row!("RakuAST::Package"),
    num_traits_row!("RakuAST::Parameter"),
    num_traits_row!("RakuAST::ParameterTarget::Var"),
    num_traits_row!("RakuAST::Routine"),
    num_traits_row!("RakuAST::Statement::Also"),
    num_traits_row!("RakuAST::Type::Enum"),
    num_traits_row!("RakuAST::Type::Subset"),
    num_traits_row!("RakuAST::VarDeclaration::Constant"),
    num_traits_row!("RakuAST::VarDeclaration::Signature"),
    num_traits_row!("RakuAST::VarDeclaration::Simple"),
    resolved_value_row!("RakuAST::Call::Name"),
    resolved_value_row!("RakuAST::Call::NameAsMethod"),
    resolved_value_row!("RakuAST::Call::PrivateMethod"),
    resolved_value_row!("RakuAST::Circumfix::ArrayComposer"),
    resolved_value_row!("RakuAST::Circumfix::HashComposer"),
    resolved_value_row!("RakuAST::Infix"),
    resolved_value_row!("RakuAST::Package"),
    resolved_value_row!("RakuAST::Postcircumfix::ArrayIndex"),
    resolved_value_row!("RakuAST::Postcircumfix::HashIndex"),
    resolved_value_row!("RakuAST::Postcircumfix::LiteralHashIndex"),
    resolved_value_row!("RakuAST::Postfix"),
    resolved_value_row!("RakuAST::Postfix::Literal"),
    resolved_value_row!("RakuAST::Prefix"),
    resolved_value_row!("RakuAST::Term::EmptySet"),
    resolved_value_row!("RakuAST::Term::Name"),
    resolved_value_row!("RakuAST::Term::Named"),
    resolved_value_row!("RakuAST::Term::Rand"),
    resolved_value_row!("RakuAST::Term::Self"),
    resolved_value_row!("RakuAST::Type::Simple"),
    resolved_value_row!("RakuAST::Type::Subset"),
    resolved_value_row!("RakuAST::Var::Compiler::Lookup"),
    resolved_value_row!("RakuAST::Var::Dynamic"),
    resolved_value_row!("RakuAST::Var::Lexical"),
    resolved_value_row!("RakuAST::Var::Package"),
];
