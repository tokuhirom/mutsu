//! `MUTSU_TRACE=begin` reports of the unit-level `BEGIN`s the parse leaves in
//! the BEGIN-time prologue, and why: the measurement ADR-20166 §2.4's close
//! condition reads. The parse that only rebuilds a unit's tree for `$*CU`
//! (`slang_replay::replaying`) reports nothing: the unit's own parse did.

use crate::ast::Stmt;

/// Report, under `MUTSU_TRACE=begin`, a unit-level `BEGIN` the parse leaves in
/// the BEGIN-time prologue, and why: the measurement ADR-20166 §2.4's close
/// condition reads.
// Cost: O(1) unless tracing; O(n) then, n = size of `body`.
pub(super) fn trace_kept(body: &[Stmt], nested: bool, why: &str) {
    if !crate::trace::is_enabled("begin") || crate::slang_replay::replaying() {
        return;
    }
    let mut shown = format!("{body:?}");
    shown.truncate(shown.floor_char_boundary(160));
    crate::trace::trace_log!(
        "begin",
        "kept in the prologue ({why}{}): {} {shown}",
        if nested { ", nested" } else { "" },
        super::parser_source_file().unwrap_or_default()
    );
}

/// Report, under `MUTSU_TRACE=begin`, the statement that first holds every
/// later `BEGIN` of the unit in the prologue ("a prologue effect precedes
/// it"): what ADR-20166 §2.4's measurement attributes those BEGINs to.
// Cost: O(1) unless tracing; O(n) then, n = size of `stmt`.
pub(super) fn trace_prologue_effect(stmt: &Stmt) {
    if !crate::trace::is_enabled("begin") || crate::slang_replay::replaying() {
        return;
    }
    let mut shown = format!("{stmt:?}");
    shown.truncate(shown.floor_char_boundary(160));
    crate::trace::trace_log!(
        "begin",
        "prologue effect: {} {shown}",
        super::parser_source_file().unwrap_or_default()
    );
}

/// Report, under `MUTSU_TRACE=begin`, an effect the prologue runs that a
/// declaration (not a statement [`trace_prologue_effect`] names) leaves, and
/// which holds every later `BEGIN` of the unit in the prologue.
// Cost: O(1) unless tracing.
pub(in crate::parser) fn trace_effect_reason(why: &str) {
    if !crate::trace::is_enabled("begin") || crate::slang_replay::replaying() {
        return;
    }
    crate::trace::trace_log!(
        "begin",
        "prologue effect: {} ({why})",
        super::parser_source_file().unwrap_or_default()
    );
}

/// Report, under `MUTSU_TRACE=begin`, a statement of a scope inside the
/// unit's top level whose prologue effect holds every later `BEGIN` of the
/// unit in the prologue.
// Cost: O(1) unless tracing; O(n) then, n = size of `stmt`.
pub(super) fn trace_nested_effect(stmt: &Stmt) {
    if !crate::trace::is_enabled("begin") || crate::slang_replay::replaying() {
        return;
    }
    let mut shown = format!("{stmt:?}");
    shown.truncate(shown.floor_char_boundary(160));
    crate::trace::trace_log!(
        "begin",
        "prologue effect: {} (an effect in a nested scope) {shown}",
        super::parser_source_file().unwrap_or_default()
    );
}
