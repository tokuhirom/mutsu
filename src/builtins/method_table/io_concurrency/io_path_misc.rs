//! `IO::Path`'s remaining rows (ADR-11276 §9.19): `Numeric` (the basename as a
//! number), `child` (with `:secure`, which resolves against the filesystem),
//! `resolve`, `resolve-inside`, `dir` and `watch`.

use super::io_path_ctx::{PathCtx, joined_args, str_segments};
use crate::builtins::method_table::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

macro_rules! row {
    ($name:literal, $arity:literal, $handler:ident, $flags:expr, $named:expr) => {
        MethodRow {
            owner: "IO::Path",
            name: $name,
            arity: $arity,
            handler: Handler::Interp($handler),
            flags: $flags,
            named: $named,
        }
    };
}

/// A segment method binds any argument: an object segment is joined by the
/// string its own `Str` answers ([`str_segments`]; ADR-11276 §9.247).
const SEGMENT_ARGS: RowFlags = RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS);

pub(super) static ROWS: &[MethodRow] = &[
    row!(
        "Numeric",
        0,
        numeric_row,
        RowFlags::NONE.or(RowFlags::DEFINITE),
        &[]
    ),
    row!("child", 1, child_row, SEGMENT_ARGS, &["secure"]),
    row!("sibling", 1, sibling_row, SEGMENT_ARGS, &[]),
    row!(
        "add",
        0,
        add_row,
        SEGMENT_ARGS.or(RowFlags::SLURPY).or(RowFlags::DEFINITE),
        &[]
    ),
    row!(
        "resolve",
        0,
        resolve_row,
        RowFlags::NONE.or(RowFlags::DEFINITE),
        &["completely"]
    ),
    row!(
        "resolve-inside",
        1,
        resolve_inside_row,
        RowFlags::NONE.or(RowFlags::DEFINITE),
        &[]
    ),
    row!("dir", 0, dir_row, RowFlags::DEFINITE_MULTI, &["test"]),
    row!(
        "watch",
        0,
        watch_row,
        RowFlags::NONE.or(RowFlags::DEFINITE),
        &[]
    ),
];

/// `IO::Path.Numeric`: the basename as a number, or a `Failure`.
// Cost: O(p), p = chars of the path.
fn numeric_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(interp.io_path_numeric(&ctx.attributes))
}

/// `IO::Path.child($name, :secure)`.
// Cost: O(p + n), p = chars of the path, n = chars of the name, plus the
// filesystem walk of `:secure`.
fn child_row(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let args = match str_segments(interp, args) {
        Ok(args) => args,
        Err(err) => return Some(Err(err)),
    };
    Some(interp.io_path_child(
        &ctx.attributes,
        ctx.class,
        &joined_args(&args, named.pairs()),
    ))
}

/// `IO::Path.sibling($name)`: the lexical sibling, an object `$name` joined by
/// its `Str`.
// Cost: O(p) plus the segment's `Str`, p = chars of the path.
fn sibling_row(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    PathCtx::of(target)?;
    match str_segments(interp, args) {
        Ok(args) => super::io_path_lexical::sibling_row(target, &args),
        Err(err) => Some(Err(err)),
    }
}

/// `IO::Path.add(*@children)`: the lexical join, each object child joined by
/// its `Str`.
// Cost: O(c * p) plus one `Str` per object child, c = children, p = chars of
// the joined path.
fn add_row(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    PathCtx::of(target)?;
    match str_segments(interp, args) {
        Ok(args) => super::io_path_lexical::add_row(target, &args),
        Err(err) => Some(Err(err)),
    }
}

/// `IO::Path.resolve(:completely)`.
// Cost: O(p) plus one filesystem query per path segment, p = path length.
fn resolve_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(interp.io_path_resolve(&ctx.attributes, ctx.class, named.pairs()))
}

/// `IO::Path.resolve-inside($io)`: the resolved path when inside `$io`, else
/// `Nil`.
// Cost: O(p + q) plus one filesystem query per segment of either path, p, q =
// lengths of the two paths.
fn resolve_inside_row(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let root = args.first()?;
    Some(interp.io_path_resolve_inside(&ctx.attributes, ctx.class, root))
}

/// `IO::Path.dir(:test)`.
// Cost: O(n), n = directory entries (plus the `test` smartmatch per entry).
fn dir_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(interp.io_path_dir(&ctx.attributes, ctx.class, named.pairs()))
}

/// `IO::Path.watch`: a Supply of the changes under the path.
// Cost: O(1) here; the watcher thread pays O(n) per poll, n = entries of the
// watched directory (1 for a file).
fn watch_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(interp.io_path_watch(&ctx.attributes))
}
