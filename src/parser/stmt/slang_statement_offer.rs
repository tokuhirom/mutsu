//! The statement list offers each statement it commits to a slang's
//! `statement` action (ADR-21813 §2.1).
//!
//! rakudo runs the action as it reduces each statement, before it parses the
//! next one, so a lexical the action declares (`let(:owner, ...)` installs
//! `&owner`) is visible to the statements after it. The parser parses
//! speculatively and memoizes statements, so the action runs once per
//! statement range: a statement list that commits the same range again (a memo
//! hit, the re-parse after a discarded attempt) takes the recorded result and
//! declares its lexicals again in the scope that commits it.

use super::super::memo::MemoKey;
use crate::ast::Stmt;
use rustc_hash::FxHashMap as HashMap;
use std::cell::RefCell;

use super::super::parse_result::PError;

/// The record of one statement's action, keyed by its start ([`MemoKey`]) and
/// its end (the length of the input after it).
type Runs = HashMap<(MemoKey, usize), crate::rakuast::slang_statement_action::Offered>;

thread_local! {
    static RUNS_TLS: RefCell<Runs> = RefCell::new(HashMap::default());
}

/// Forget the recorded runs, with the statement memo they stand beside.
// Cost: O(n), n = recorded runs.
pub(super) fn reset() {
    RUNS_TLS.with(|m| m.borrow_mut().clear());
}

/// This module's per-unit thread-local, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(super) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&RUNS_TLS, HashMap::default());
}

/// Offer `stmt`, which a statement list commits from `start` up to `rest`, to
/// the slang's `statement` action: the statement that stands for it, and the
/// declarations of the lexicals the action merged, which follow it.
///
/// A unit with no `statement` override, or a path that parses without running
/// code (no slang is active there, ADR-21813 §2.4), keeps the statement as it
/// is.
// Cost: O(1) without an override; otherwise one table probe, plus the action
// on the first commit of the range (`slang_statement_action::offer`).
pub(super) fn offer_statement(
    start: &str,
    rest: &str,
    stmt: Stmt,
) -> Result<(Stmt, Vec<Stmt>), PError> {
    if matches!(stmt, Stmt::Use { .. } | Stmt::SetLine(..))
        || crate::parser::slang_action_activator().is_none()
        || !crate::parser::slang_overrides_action("statement")
    {
        return Ok((stmt, Vec::new()));
    }
    let key = super::super::memo::memo_key(start).map(|start| (start, rest.len()));
    let recorded = key.and_then(|key| RUNS_TLS.with(|m| m.borrow().get(&key).cloned()));
    let offered = match recorded {
        Some(offered) => offered,
        None => {
            let span = crate::parser::primary::statement_span(start, rest);
            let offered = crate::rakuast::slang_statement_action::offer(&stmt, span)
                .map_err(PError::from_runtime)?;
            if let Some(key) = key {
                RUNS_TLS.with(|m| m.borrow_mut().insert(key, offered.clone()));
            }
            offered
        }
    };
    let declarations = offered
        .merges
        .iter()
        .map(|(name, value)| declare(name, crate::ast::Literal::from(value)))
        .collect();
    Ok((offered.replacement.unwrap_or(stmt), declarations))
}

/// Declare the lexical `name` a `statement` action merged into the scope being
/// parsed, bound to `value` (ADR-21813 §2.3): a `&name` is a routine of the
/// scope, which a later bareword `name` calls; any other name a sigilless
/// term. The declaration is a constant whose value the action computed.
// Cost: O(1).
fn declare(name: &str, value: crate::ast::Literal) -> Stmt {
    // A merge makes the unit uncacheable: a cache hit would not run the
    // action that declares it (ADR-21813 §2.5).
    crate::compile_time_loader::note_uncacheable_parse_effect();
    super::decl::register_term_symbol_from_decl_name(name);
    let constant = if name.starts_with('&') {
        crate::ast::ConstantSigil::Code
    } else {
        crate::ast::ConstantSigil::Term
    };
    Stmt::VarDecl {
        name: name.to_string(),
        anonymous: false,
        expr: match value.host() {
            Some(host) => crate::ast::Expr::Host(host.clone()),
            None => crate::ast::Expr::Literal(value),
        },
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: true,
        constant: Some(constant),
        bind: None,
        marks: crate::ast::var_marks::VarMarks::default(),
        where_constraint: None,
    }
}
