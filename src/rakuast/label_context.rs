//! Lexical label terms while lowering a constructed statement tree.

use crate::value::ExprConstantExt;
use std::cell::RefCell;

use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::Item;
use crate::symbol::Symbol;

thread_local! {
    static LABELS: RefCell<Vec<(Symbol, Item)>> = const { RefCell::new(Vec::new()) };
}

pub(super) struct Scope(bool);

impl Drop for Scope {
    fn drop(&mut self) {
        if self.0 {
            LABELS.with(|labels| labels.borrow_mut().pop());
        }
    }
}

// Cost: O(n), n = label name length.
pub(super) fn enter(name: Option<&str>) -> Result<Scope, ParseFailure> {
    let Some(name) = name else {
        return Ok(Scope(false));
    };
    // A constructed tree has no source cursor. Parsed label terms already
    // carry their original Label value and retain its real source metadata.
    let value = crate::value::label::make_label(name, "", 0, "", "");
    LABELS.with(|labels| {
        let mut labels = labels.borrow_mut();
        labels
            .try_reserve(1)
            .map_err(|_| ParseFailure::new("RakuAST label scope is too large"))?;
        labels.push((Symbol::intern(name), Item::from(value)));
        Ok(Scope(true))
    })
}

// Cost: O(n + d), n = name length, d = labelled statement nesting depth.
pub(super) fn lookup(name: &str) -> Option<Item> {
    let name = Symbol::intern(name);
    LABELS.with(|labels| {
        labels
            .borrow()
            .iter()
            .rev()
            .find(|(label, _)| *label == name)
            .map(|(_, value)| value.clone())
    })
}

/// The label a loop control's single argument names, or `None` when the
/// argument is a value (`next 42`, v6.e's `next Empty`). A bare word is a
/// label when one of that name is in scope, or by the parser's own rule
/// ([`crate::parser::is_loop_control_label`]).
// Cost: O(n + d), n = label name length, d = labelled statement nesting depth.
pub(super) fn expression_name(expr: &Expr) -> Option<String> {
    match expr {
        Expr::BareWord(name)
            if lookup(name).is_some() || crate::parser::is_loop_control_label(name) =>
        {
            Some(name.clone())
        }
        Expr::Literal(_) | Expr::Host(_) => {
            crate::value::label::label_name(&expr.constant_value()?)
        }
        _ => None,
    }
}
