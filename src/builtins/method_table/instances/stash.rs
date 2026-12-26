//! `Stash`'s rows (ADR-11276 §9.198): `merge-symbols`, which Rakudo declares
//! on `Stash` and which a loader runs as
//! `GLOBALish.WHO.merge-symbols($handle.globalish-package)` to publish the
//! symbols a loaded unit declared (`CompUnit::Handle.globalish-package`).
//!
//! `BIND-KEY`, `ASSIGN-KEY` and `package_at_key` (ADR-21132 D1, G1) install a
//! symbol (`Interpreter::bind_stash_key`). `BIND-KEY` is a frame row: called
//! from the VM with the source variable of its value (`MY::<$x>.BIND-KEY('$y',
//! $x)`, what `MY::<$y> := $x` compiles to), the frame path makes the symbol
//! and the variable share one container, and updates the variable's slot in
//! the calling frame; the fallback, which has no frame, binds the value.
//! `ASSIGN-KEY` stores a value and `package_at_key` mints a package, so neither
//! reads the frame: their frame paths are their fallbacks. They are frame rows
//! so that the VM's call-method ops answer them where they answer `BIND-KEY`,
//! ahead of the ops' own `ASSIGN-KEY` lanes for a hash element, and on a
//! `CALLER::` receiver, which only the op can classify by its spelling.
//!
//! A `Stash` reached as a value is an instance of the opaque shape
//! `DispatchShape::Stash`: the table's owner lookup sees it, while the hash
//! and associative paths (which read `dispatch_shape`, not `receiver_shape`)
//! do not, so its indexing is unchanged. A `PseudoStash` (`MY::`) is not a
//! `Stash` and declares no `merge-symbols`.

use super::super::{CallFrameCtx, Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "Stash",
        name: "merge-symbols",
        arity: 1,
        handler: Handler::Interp(merge_symbols),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "Stash",
        name: "BIND-KEY",
        arity: 2,
        handler: Handler::Frame(bind_key_in_frame, bind_key),
        flags: KEY_ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Stash",
        name: "ASSIGN-KEY",
        arity: 2,
        handler: Handler::Frame(assign_key_in_frame, bind_key),
        flags: KEY_ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Stash",
        name: "package_at_key",
        arity: 1,
        handler: Handler::Frame(package_at_key_in_frame, package_at_key),
        flags: KEY_ARGS,
        named: &[],
    },
];

/// The symbol rows bind any key and any value, a user object included.
const KEY_ARGS: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::OBJECT_ARGS);

/// `Stash.BIND-KEY($key, \value)` from the VM: the symbol shares the
/// container of the variable the value was read from.
// Cost: see `Interpreter::bind_stash_key`.
fn bind_key_in_frame(
    interp: &mut Interpreter,
    ctx: &CallFrameCtx<'_>,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let [key, value] = args else {
        return None;
    };
    Some(interp.bind_stash_key(
        Some(ctx.code),
        target,
        &key.to_string_value(),
        value.clone(),
        ctx.bind_source,
    ))
}

/// `Stash.BIND-KEY` from an entry without a frame, and `Stash.ASSIGN-KEY`:
/// the symbol holds the value.
// Cost: see `Interpreter::bind_stash_key`.
fn bind_key(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let [key, value] = args else {
        return None;
    };
    Some(interp.bind_stash_key(None, target, &key.to_string_value(), value.clone(), None))
}

/// `Stash.ASSIGN-KEY` from the VM: the fallback, since a stored value has no
/// source to share.
// Cost: see `Interpreter::bind_stash_key`.
fn assign_key_in_frame(
    interp: &mut Interpreter,
    _ctx: &CallFrameCtx<'_>,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    bind_key(interp, target, args, named)
}

/// `Stash.package_at_key` from the VM: the fallback.
// Cost: see `Interpreter::stash_package_at_key`.
fn package_at_key_in_frame(
    interp: &mut Interpreter,
    _ctx: &CallFrameCtx<'_>,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    package_at_key(interp, target, args, named)
}

/// `Stash.package_at_key($key)`.
// Cost: see `Interpreter::stash_package_at_key`.
fn package_at_key(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    Some(interp.stash_package_at_key(target, &args.first()?.to_string_value()))
}

/// `Stash.merge-symbols(\globalish)`: makes the symbols the package carries
/// resolvable (`Interpreter::merge_global_symbols`).
// Cost: see `Interpreter::merge_global_symbols`.
fn merge_symbols(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // `EXPORT.WHO.merge-symbols($handle.export-package)` at BEGIN time publishes
    // the incoming `EXPORT::<tag>` stashes as the loading unit's own exports
    // (CompUnit::Util `re-export`).
    if interp.module.stash_is_unit_export_target(target) {
        return Some(Ok(interp.merge_unit_export_symbols(args.first()?)));
    }
    // `$EXPORTHOW.WHO.merge-symbols($handle.export-how-package)` (CompUnit::Util
    // `re-exporthow`): the source unit's declarators become the loading
    // module's.
    if let Some(merged) = interp.module.merge_exporthow_symbols(args.first()?) {
        return Some(Ok(merged));
    }
    let symbols = args.first()?;
    if let Some(answer) = interp.merge_second_unit(symbols) {
        return Some(answer);
    }
    Some(Ok(interp.merge_global_symbols(symbols)))
}
