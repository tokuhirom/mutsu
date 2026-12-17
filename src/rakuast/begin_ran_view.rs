//! The RakuAST view of a `Str.AST` unit's `BEGIN` that ran at parse time
//! (`Stmt::BeginRan`, ADR-18342 D3): the phaser as written, its
//! `StatementPrefix::Phaser::Begin` node marked with the values it left
//! (`origin::mark_begin_ran`), so lowering writes them instead of running it.

use super::RakuAstFieldValue;
use super::RakuAstNode;
use crate::ast::Stmt;
use crate::ast::parse_failure::ParseFailure;
use crate::value::{Value, ValueView};

/// View `stmt` with `view_node` (`view::view_stmt_node`): a `BEGIN` that
/// already ran is viewed as written, then marked with what it left.
// Cost: O(1) besides `view_node`.
pub(super) fn view(
    stmt: &Stmt,
    view_node: impl FnOnce(&Stmt) -> Result<Option<RakuAstNode>, ParseFailure>,
) -> Result<Option<RakuAstNode>, ParseFailure> {
    let (stmt, ran) = match stmt {
        Stmt::BeginRan { begin, left, value } => (&**begin, Some((left, value.as_ref()))),
        _ => (stmt, None),
    };
    let node = view_node(stmt)?.map(|node| super::stub_package::apply(stmt, node));
    Ok(match ran {
        Some((left, value)) => node.map(|node| {
            let left: Vec<(String, Value)> = left
                .iter()
                .map(|(name, value)| (name.clone(), value.to_value()))
                .collect();
            mark(
                node,
                &left,
                value.map(crate::ast::Literal::to_value).as_ref(),
            )
        }),
        None => node,
    })
}

/// Mark the phaser of `statement`, the view of a `BEGIN` statement, as run
/// with `left`, giving `value`.
// Cost: O(f + l), f = fields of `statement`, l = the values left.
fn mark(
    mut statement: RakuAstNode,
    left: &[(String, Value)],
    value: Option<&Value>,
) -> RakuAstNode {
    if let Some(field) = statement
        .fields
        .iter_mut()
        .find(|f| f.name == Some("expression"))
        && let RakuAstFieldValue::Node(held) = &mut field.value
        && let ValueView::RakuAst(phaser) = held.view()
    {
        let mut phaser = RakuAstNode::clone(phaser);
        super::origin::mark_begin_ran(&mut phaser, left, value);
        *held = Value::rakuast(Box::new(phaser));
    }
    statement
}

/// `tree`, a `Str.AST` unit's `StatementList`, with its `n`-th top-level
/// `CHECK` phaser marked as run for every `n` that `ran` answers true for
/// (ADR-18342 D6): lowering the tree skips it, as it skips a `BEGIN` that ran.
// Cost: O(s), s = the unit's top-level statements.
pub(crate) fn mark_check_phasers_ran(tree: &Value, ran: impl Fn(usize) -> bool) -> Value {
    let ValueView::RakuAst(list) = tree.view() else {
        return tree.clone();
    };
    let mut list = RakuAstNode::clone(list);
    let mut nth = 0;
    for field in &mut list.fields {
        let RakuAstFieldValue::Node(held) = &mut field.value else {
            continue;
        };
        let ValueView::RakuAst(statement) = held.view() else {
            continue;
        };
        if !is_check_statement(statement) {
            continue;
        }
        if ran(nth) {
            let marked = mark(RakuAstNode::clone(statement), &[], None);
            *held = Value::rakuast(Box::new(marked));
        }
        nth += 1;
    }
    Value::rakuast(Box::new(list))
}

/// Whether `tree`, a `StatementList`, has a top-level `CHECK` phaser.
// Cost: O(s), s = the unit's top-level statements.
pub(crate) fn has_check_phaser(tree: &Value) -> bool {
    let ValueView::RakuAst(list) = tree.view() else {
        return false;
    };
    list.fields.iter().any(|field| {
        matches!(&field.value, RakuAstFieldValue::Node(held)
            if matches!(held.view(), ValueView::RakuAst(statement) if is_check_statement(statement)))
    })
}

/// Whether `statement` is a `CHECK { ... }` statement.
// Cost: O(f), f = fields of `statement`.
fn is_check_statement(statement: &RakuAstNode) -> bool {
    statement.class == super::RakuAstClass::StatementExpression
        && statement.fields.iter().any(|f| {
            f.name == Some("expression")
                && matches!(&f.value, RakuAstFieldValue::Node(held)
                    if matches!(held.view(), ValueView::RakuAst(node)
                        if node.class == super::RakuAstClass::StatementPrefixPhaserCheck))
        })
}

/// The `StatementList` a `CompUnit` holds.
// Cost: O(f), f = fields of `cu`.
pub(crate) fn compunit_statement_list(cu: &Value) -> Option<Value> {
    let ValueView::RakuAst(node) = cu.view() else {
        return None;
    };
    node.fields.iter().find_map(|f| match (&f.value, f.name) {
        (RakuAstFieldValue::Node(list), Some("statement-list")) => Some(list.clone()),
        _ => None,
    })
}
