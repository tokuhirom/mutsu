//! The RakuAST view of a `Str.AST` unit's `BEGIN` that ran at parse time
//! (`Stmt::BeginRan`, ADR-18342 D3): the phaser as written, its
//! `StatementPrefix::Phaser::Begin` node marked with the values it left
//! (`origin::mark_begin_ran`), so lowering writes them instead of running it.

use super::RakuAstFieldValue;
use super::RakuAstNode;
use crate::ast::Stmt;
use crate::value::{RuntimeError, Value, ValueView};

/// View `stmt` with `view_node` (`view::view_stmt_node`): a `BEGIN` that
/// already ran is viewed as written, then marked with what it left.
// Cost: O(1) besides `view_node`.
pub(super) fn view(
    stmt: &Stmt,
    view_node: impl FnOnce(&Stmt) -> Result<Option<RakuAstNode>, RuntimeError>,
) -> Result<Option<RakuAstNode>, RuntimeError> {
    let (stmt, ran) = match stmt {
        Stmt::BeginRan { begin, left } => (&**begin, Some(left)),
        _ => (stmt, None),
    };
    let node = view_node(stmt)?.map(|node| super::stub_package::apply(stmt, node));
    Ok(match ran {
        Some(left) => node.map(|node| mark(node, left)),
        None => node,
    })
}

/// Mark the phaser of `statement`, the view of a `BEGIN` statement, as run
/// with `left`.
// Cost: O(f + l), f = fields of `statement`, l = the values left.
fn mark(mut statement: RakuAstNode, left: &[(String, Value)]) -> RakuAstNode {
    if let Some(field) = statement
        .fields
        .iter_mut()
        .find(|f| f.name == Some("expression"))
        && let RakuAstFieldValue::Node(held) = &mut field.value
        && let ValueView::RakuAst(phaser) = held.view()
    {
        let mut phaser = RakuAstNode::clone(phaser);
        super::origin::mark_begin_ran(&mut phaser, left);
        *held = Value::rakuast(Box::new(phaser));
    }
    statement
}
