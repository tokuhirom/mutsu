//! A slang's override of the core `statement` action (ADR-15762 slice 3,
//! ADR-21813).
//!
//! rakudo runs `method statement(Mu $/)` of a slang's actions role for every
//! statement it parses, after the core action attached the statement's node:
//! the override `callsame`s, reads `$/.made`, and may attach a replacement
//! (Dawa wraps each statement in a call of its debugger's stop point), or
//! declare a lexical in the scope being compiled (BDD::Behave's `let(:name)`
//! installs `&name`). Its `$/` is the statement within the unit's text, so
//! `.orig`, `.from` and `.to` place it, and `$*ORIGIN-SOURCE.original-file`
//! names the unit's file.
//!
//! The Rust parser builds statements without running actions, so the statement
//! list offers each statement here as it commits it (ADR-21813 §2.1): its node,
//! and its span in the unit's text. A node the override hands back unchanged
//! leaves the parsed statement as it is.

use super::RakuAstFieldValue;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{SrcSpan, Stmt};
use crate::rakuast::Item;
use crate::scope::NameScope;
use crate::value::ItemValueExt;
use std::cell::RefCell;

thread_local! {
    /// The lexicals the running offer's action merged (`$*R.current-scope.
    /// merge-generated-lexical-declaration`), as `(name, value)`; `None` while
    /// no offer runs.
    static MERGES: RefCell<Option<Vec<(String, Item)>>> = const { RefCell::new(None) };
}

/// Record a lexical the running `statement` action merged into the scope being
/// parsed: `false` when no parse-time offer is running.
// Cost: O(1) amortized.
pub(crate) fn note_merge(name: String, value: Item) -> bool {
    MERGES.with(|m| match m.borrow_mut().as_mut() {
        Some(merges) => {
            merges.push((name, value));
            true
        }
        None => false,
    })
}

/// What the `statement` action made of one statement.
#[derive(Clone, Default)]
pub(crate) struct Offered {
    /// The statement that stands for the offered one, when the action
    /// attached a node other than the core one.
    pub(crate) replacement: Option<Stmt>,
    /// The lexicals the action declared in the scope of the statement, in the
    /// order it merged them.
    pub(crate) merges: Vec<(String, Item)>,
}

/// Offer `stmt`, which occupies `span` of the unit's source, to the slang's
/// `statement` override as the parser commits it.
///
/// A statement whose node cannot be built (a shape the conversion does not
/// model yet), or with no span in the unit's text, is not offered.
// TODO: offer every statement once the conversion models them all; a
// declaration whose node cannot be built is skipped rather than failing the
// unit.
// Cost: O(n + s) to build the node (twice) and send the unit's text, n = size
// of the statement, s = length of the unit's source; plus the slang's own
// action.
pub(crate) fn offer(stmt: &Stmt, span: SrcSpan) -> Result<Offered, ParseFailure> {
    if !span.is_some() {
        return Ok(Offered::default());
    }
    let Some(source) = crate::unit_source_text::innermost_source() else {
        return Ok(Offered::default());
    };
    let (from, to) = (span.from as usize, span.to as usize);
    let (Some(before), Some(text)) = (source.get(..from), source.get(from..to)) else {
        return Ok(Offered::default());
    };
    let names = NameScope::default();
    let Ok(list) = super::statements::statement_list(&names, std::slice::from_ref(stmt)) else {
        return Ok(Offered::default());
    };
    let Some(RakuAstFieldValue::Node(core)) = list.fields.first().map(|f| &f.value) else {
        return Ok(Offered::default());
    };
    // The host indexes the text by characters.
    let start = before.chars().count();
    let action_span = crate::slang_link::ActionSpan {
        end: start + text.chars().count(),
        file: crate::unit_source_file::current().map(|file| file.resolve().to_string()),
        parse_scope: true,
    };
    let outer = MERGES.with(|m| m.replace(Some(Vec::new())));
    let attached = crate::parser::run_slang_action_at(
        "statement",
        core.to_value(),
        &source,
        start,
        action_span,
    );
    let merges = MERGES.with(|m| m.replace(outer)).unwrap_or_default();
    let attached =
        attached.map_err(|e| ParseFailure::new(format!("slang action statement: {e}")))?;
    let attached = Item::from(attached);
    // The override may change the core node in place (BDD::Behave pushes an
    // argument onto the call it reads), so it is compared with a node built
    // afresh from the statement, not with the one it was handed.
    let pristine = super::statements::statement_list(&names, std::slice::from_ref(stmt))?;
    let unchanged = matches!(
        pristine.fields.first().map(|f| &f.value),
        Some(RakuAstFieldValue::Node(fresh)) if attached == *fresh
    );
    let replacement = if unchanged {
        None
    } else {
        Some(super::slang_bridge::lower_statement(&attached)?)
    };
    Ok(Offered {
        replacement,
        merges,
    })
}
