//! A module's `BEGIN` that ran at the module's parse (`Stmt::BeginRanAtParse`,
//! ADR-21056 A2) on its way through the RakuAST form of the statement around
//! it: a package with a method in a nested block is viewed and lowered as a
//! whole (`carried::stmt_carried`).
//!
//! Its two halves travel apart. The body as written is viewed like any other
//! code, as the block of a statement with a hidden field. What the run left
//! holds containers of this process, which no node stands for, so it waits
//! here under the number in that field.
//!
//! A program's `BEGIN` that ran at its parse is its replay alone (bindings to
//! containers, then a value), which waits here the same way.

use super::lower::lower_block;
use super::view::{block_node, leaf_field, statement_expression, view_literal};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Stmt;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;
use std::cell::{Cell, RefCell};

/// The hidden field of the statement that stands for a `BEGIN` that ran at
/// its module's parse: the number of its replay.
pub(super) const RAN_AT_PARSE: &str = "begin-ran-at-parse";

thread_local! {
    /// The replays of the conversion in progress.
    static REPLAYS: RefCell<Vec<Option<Vec<Stmt>>>> = const { RefCell::new(Vec::new()) };
    /// A conversion is in progress: what is viewed is lowered again.
    static REPLAYING: Cell<bool> = const { Cell::new(false) };
}

/// Run `convert`, the view and the lowering of one statement, and forget the
/// replays it left here.
// Cost: O(1) besides `convert`.
pub(super) fn converting<T>(convert: impl FnOnce() -> T) -> T {
    let around = REPLAYS.with_borrow(Vec::len);
    let outer = REPLAYING.replace(true);
    let converted = convert();
    REPLAYING.set(outer);
    REPLAYS.with_borrow_mut(|replays| replays.truncate(around));
    converted
}

/// The view of the `BEGIN` body `body` that left `replay`.
// Cost: O(n), n = size of `body` and `replay`.
fn view(
    names: &NameScope,
    body: &[Stmt],
    replay: Option<&[Stmt]>,
) -> Result<RakuAstNode, ParseFailure> {
    let mut statement = statement_expression(block_node(names, body)?);
    let number = REPLAYS.with_borrow_mut(|replays| {
        replays.push(replay.map(<[Stmt]>::to_vec));
        replays.len() - 1
    });
    statement.fields.push(RakuAstField {
        name: Some(RAN_AT_PARSE),
        value: RakuAstFieldValue::Node(Item::int(number as i64)),
    });
    Ok(statement)
}

/// The view of `stmts` when they are the body of a `BEGIN` that ran at parse
/// time, as one statement: a module's, or all that a program's left of itself,
/// whose written body is empty.
// Cost: O(1) for other code; else O(n), n = size of `stmts`.
pub(super) fn view_replay(
    names: &NameScope,
    stmts: &[Stmt],
) -> Option<Result<RakuAstNode, ParseFailure>> {
    if let [Stmt::BeginRanAtParse { body, replay }] = stmts {
        return Some(view(names, body, replay.as_deref()));
    }
    let converting = REPLAYING.get() && Stmt::is_begin_bind_replay(stmts.get(..1)?);
    let value = matches!(stmts.last(), Some(Stmt::Expr(_)));
    let binds = &stmts[..stmts.len() - usize::from(value)];
    (converting && Stmt::is_begin_bind_replay(binds)).then(|| view(names, &[], Some(stmts)))
}

/// What the statement `node` stands for, when it is the view of a `BEGIN` that
/// ran: the statement of a module, or the replay of a program.
// Cost: O(f) for another statement, f = fields of `node`; else O(n), n = size
// of the body and its replay.
pub(super) fn lower(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<Vec<Stmt>, ParseFailure>> {
    let field = node.fields.iter().find(|f| f.name == Some(RAN_AT_PARSE))?;
    let RakuAstFieldValue::Node(number) = &field.value else {
        return None;
    };
    let ItemView::Int(number) = number.view() else {
        return None;
    };
    let replay = usize::try_from(number)
        .ok()
        .and_then(|number| REPLAYS.with_borrow(|replays| replays.get(number).cloned()))
        .flatten();
    let body =
        super::lower::named_child(node, "expression").and_then(|block| lower_block(names, block));
    Some(body.map(|body| match replay {
        Some(replay) if body.is_empty() => replay,
        replay => vec![Stmt::BeginRanAtParse { body, replay }],
    }))
}

/// The node of the literal `lit`. The value of a constant that was computed at
/// parse time can be one no source spells as a literal (a list, a hash): on
/// its way through a conversion it is a `RakuAST::Literal` of that value.
// Cost: as `view_literal`.
pub(super) fn constant(
    names: &NameScope,
    lit: &crate::ast::Literal,
) -> Result<RakuAstNode, ParseFailure> {
    let viewed = view_literal(names, lit);
    match lit.host() {
        Some(value) if viewed.is_err() && REPLAYING.get() => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::Literal,
            fields: vec![leaf_field(None, Item::host(value.clone()))],
        }),
        _ => viewed,
    }
}
