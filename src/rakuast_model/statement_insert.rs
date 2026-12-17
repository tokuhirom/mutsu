//! `StatementList.insert-statement($i, $statement)` (#14916): put a statement
//! in front of the `$i`-th one (or after the last, for `$i` = the count), in
//! place, so every holder of the list sees it. As rakudo 2026.09, the answer is
//! the list's statements, and an index outside `0 .. count` dies with
//! `Cannot insert a statement at $i in a list of $n statements`.

use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::rakuast::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::value::ItemValueExt;
use crate::value::ValueView;

/// Insert `statement` at statement index `index` of the list `node`.
// Cost: O(f), f = fields of the list.
pub(crate) fn insert_statement(
    node: &mut RakuAstNode,
    index: i64,
    statement: Item,
) -> Result<Item, ParseFailure> {
    if node.class != RakuAstClass::StatementList {
        return Err(ParseFailure::new(
            "insert-statement is only available on RakuAST::StatementList",
        ));
    }
    let slots = statement_slots(node);
    let count = slots.len();
    let at = usize::try_from(index)
        .ok()
        .filter(|i| *i <= count)
        .ok_or_else(|| {
            ParseFailure::new(format!(
                "Cannot insert a statement at {index} in a list of {count} statements"
            ))
        })?;
    let is_node = match statement.view() {
        ItemView::RakuAst(_) => true,
        ItemView::Host(_) => matches!(
            statement.to_value().view(),
            ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::RakuAst(_))
        ),
        _ => false,
    };
    if !is_node {
        return Err(ParseFailure::new(
            "RakuAST::StatementList.insert-statement expects a RakuAST node",
        ));
    }
    let position = match slots.get(at) {
        Some(field) => *field,
        None => slots.last().map_or(node.fields.len(), |last| last + 1),
    };
    node.fields.insert(
        position,
        RakuAstField {
            name: None,
            value: RakuAstFieldValue::Node(statement),
        },
    );
    let statements = statement_slots(node)
        .into_iter()
        .map(|i| match &node.fields[i].value {
            RakuAstFieldValue::Node(v) => v.clone(),
            RakuAstFieldValue::List(items) => Item::array(items.clone()),
            RakuAstFieldValue::Adverb(name) => Item::str(name.to_string()),
        })
        .collect();
    Ok(Item::array(statements))
}

/// The field positions of the list's statements (not its origin or hidden
/// bookkeeping fields), in order.
// Cost: O(f), f = fields of the list.
fn statement_slots(node: &RakuAstNode) -> Vec<usize> {
    node.fields
        .iter()
        .enumerate()
        .filter(|(_, f)| {
            !crate::rakuast::origin::is_origin(f) && !crate::rakuast::is_unvisited_field(node, f)
        })
        .map(|(i, _)| i)
        .collect()
}
