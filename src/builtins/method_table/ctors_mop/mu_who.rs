//! `Mu.WHO` (ADR-21132 D1, G1): the frame-bound row.
//!
//! On a pseudo-package (`MY`, `LEXICAL`, `OUTER`, `OUR`, ...) `.WHO` answers a
//! `PseudoStash` of the scope the call is made in. `MY`'s lists the calling
//! frame's slot locals, which only the VM's call-method ops can read, so the
//! row's frame path builds it from the frame; the fallback, which every other
//! entry runs (`.^find_method('WHO')(MY)`), builds it from the environment as
//! `EVAL` sees it. On any other receiver both paths answer the package's
//! `Stash` (`Interpreter::dispatch_who`).
//!
//! The row is owner-only: the receivers that are no pseudo-package keep their
//! by-name `.WHO` lanes, and reach the row only through an owner lookup.

use crate::builtins::method_table::{CallFrameCtx, Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

pub(super) static ROWS: &[MethodRow] = &[MethodRow {
    owner: "Mu",
    name: "WHO",
    arity: 0,
    handler: Handler::Frame(who_in_frame, who),
    flags: RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK),
    named: &[],
}];

/// The name of the pseudo-package `target` is, if it is one.
// Cost: O(1).
fn pseudo_package(target: &Value) -> Option<String> {
    match target.view() {
        ValueView::Package(name) if Interpreter::is_pseudo_package_name(name.as_str()) => {
            Some(name.resolve())
        }
        _ => None,
    }
}

/// The frame path: a pseudo-package's stash with the calling frame's locals.
/// Any other receiver declines to the call's ordinary dispatch.
// Cost: O(l + e), l = the frame's locals, e = environment entries.
fn who_in_frame(
    interp: &mut Interpreter,
    ctx: &CallFrameCtx<'_>,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    let name = pseudo_package(target)?;
    Some(Ok(interp.build_pseudo_stash(Some(ctx.code), &name)))
}

/// The fallback: a pseudo-package's stash from the environment, the
/// package's `Stash` for any other receiver.
// Cost: O(e), e = environment entries, for a pseudo-package; see
// `Interpreter::dispatch_who` otherwise.
fn who(interp: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    match pseudo_package(target) {
        Some(name) => Some(Ok(interp.build_pseudo_stash(None, &name))),
        None => Some(interp.dispatch_who(target)),
    }
}
