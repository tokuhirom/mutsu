//! `IO::Path`'s lexical rows (ADR-11276 §9.19): the methods that derive a new
//! path (or a string or a bool) from the receiver's `path` and `SPEC`
//! attributes and the arguments alone, with no filesystem access, no cwd and no
//! environment.
//!
//! Rakudo declares each on `IO::Path`; the `IO::Path::Unix`, `Win32`, `Cygwin`
//! and `QNX` classes share these rows (one shape, `DispatchShape::IoPath`), and
//! a handler round-trips the receiver's concrete class, so
//! `IO::Path::Win32.new("x").parent` stays an `IO::Path::Win32`. A user
//! subclass of `IO::Path` has no shape and reaches the same handlers through
//! the owner lookup of the slow path (`method_table::invoke_owner`).

use super::io_path_ctx::PathCtx;
use crate::builtins::method_table::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::io_spec_lexical as lexical;
use crate::runtime::{Interpreter, SpecKind};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};
use std::collections::HashMap;

/// The path rules the receiver follows.
// Cost: O(1).
fn kind(ctx: &PathCtx) -> SpecKind {
    Interpreter::io_path_spec_kind(&ctx.attributes)
}

/// The receiver's volume, dirname and basename.
// Cost: O(p), p = chars of the path.
fn split(ctx: &PathCtx) -> (String, String, String) {
    lexical::split(kind(ctx), &ctx.path)
}

/// A zero-argument row.
macro_rules! row0 {
    ($name:literal, $handler:ident) => {
        row0!($name, $handler, RowFlags::NONE)
    };
    ($name:literal, $handler:ident, $flags:expr) => {
        MethodRow {
            owner: "IO::Path",
            name: $name,
            arity: 0,
            handler: Handler::Narrow($handler),
            flags: $flags,
            named: &[],
        }
    };
}

/// A row with positional arguments (any plain scalar) and no named one.
macro_rules! rown {
    ($name:literal, $arity:literal, $handler:ident) => {
        MethodRow {
            owner: "IO::Path",
            name: $name,
            arity: $arity,
            handler: Handler::Narrow($handler),
            flags: RowFlags::ANY_ARGS,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "IO::Path",
        name: "Str",
        arity: 0,
        handler: Handler::Interp(str_interp_row),
        flags: RowFlags::NONE,
        named: &[],
    },
    row0!("gist", gist_row),
    row0!("IO", io_row),
    row0!("platform-library-name", platform_library_name_row),
    row0!("SPEC", spec_row),
    row0!("basename", basename_row, RowFlags::DEFINITE),
    row0!("dirname", dirname_row, RowFlags::DEFINITE),
    row0!("volume", volume_row, RowFlags::DEFINITE),
    row0!("cleanup", cleanup_row, RowFlags::DEFINITE),
    row0!("parts", parts_row),
    row0!("parent", parent_row, RowFlags::DEFINITE_MULTI),
    rown!("parent", 1, parent_row),
    row0!("is-absolute", is_absolute_row),
    row0!("is-relative", is_relative_row),
    row0!("succ", succ_row, RowFlags::DEFINITE),
    row0!("pred", pred_row, RowFlags::DEFINITE),
    MethodRow {
        owner: "IO::Path",
        name: "extension",
        arity: 0,
        handler: Handler::Named(extension_row),
        // Every candidate is `IO::Path:D:` (`IO::Path.extension` finds none).
        flags: RowFlags::DEFINITE_MULTI,
        named: &["parts"],
    },
    MethodRow {
        owner: "IO::Path",
        name: "extension",
        arity: 1,
        handler: Handler::Named(extension_row),
        flags: RowFlags::ANY_ARGS,
        named: &["parts", "joiner"],
    },
];

/// `IO::Path.Str`: the path as given. `Str` of a `%?RESOURCES` entry
/// (`Distribution::Resource`) is deprecated in rakudo and records its notice
/// at the call site (#16055); an interpreter row because the notice needs the
/// callsite's file and line.
// Cost: O(p), p = chars of the path.
fn str_interp_row(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    if ctx.class == crate::sym!("Distribution::Resource") {
        interp.check_deprecation_for_method(
            "Str",
            "Distribution::Resource",
            "%?RESOURCES<key> directly",
        );
    }
    Some(Ok(Value::str(ctx.path)))
}

/// `Mu.Stringy` (what `~$r` and interpolation call) of a `%?RESOURCES` entry:
/// rakudo reaches `Str` from inside `Mu.rakumod`, so the deprecation's
/// `seen at:` names that frame and not the user's line (#16095). `None` for any
/// other receiver, which takes the ordinary `Str` call.
// Cost: O(p), p = chars of the path.
pub(crate) fn resource_stringy(target: &Value) -> Option<Value> {
    let ctx = PathCtx::of(target)?;
    if ctx.class != crate::sym!("Distribution::Resource") {
        return None;
    }
    crate::runtime::deprecation::record_deprecation(
        "Method",
        "Str",
        "Distribution::Resource",
        "%?RESOURCES<key> directly",
        "SETTING::src/core.c/Mu.rakumod",
        867,
    );
    Some(Value::str(ctx.path))
}

/// `IO::Path.gist`: the path as the `.IO` call that makes it. An absolute path
/// with a volume or `\\` shows its canonical form.
// Cost: O(p), p = chars of the path.
fn gist_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let kind = kind(&ctx);
    let canonical = match kind {
        SpecKind::Unix | SpecKind::Qnx => false,
        SpecKind::Win32 => !ctx.path.ends_with(['/', '\\']),
        SpecKind::Cygwin => true,
    };
    let shown = if canonical && lexical::is_absolute(kind, &ctx.path) {
        lexical::canonpath(kind, &ctx.path, false)
    } else {
        ctx.path
    };
    Some(Ok(Value::str(format!("\"{shown}\".IO"))))
}

/// `IO::Path.IO`: the path itself (`Empty` for a path-less `Distribution::Resource`).
// Cost: O(a), a = attributes of the instance.
fn io_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    // A `%?RESOURCES` key the distribution does not declare has no path:
    // its `.IO` is `Empty`, as rakudo's `Distribution::Resource.IO` is.
    if ctx.attributes.contains_key("pathless") {
        return Some(Ok(Value::slip(Vec::new())));
    }
    // A path is its own `.IO`. A `Distribution::Resource` answers the plain
    // `IO::Path` it stands for.
    Some(Ok(if ctx.class == crate::sym!("Distribution::Resource") {
        Value::make_instance(crate::sym!("IO::Path"), ctx.attributes)
    } else {
        target.deref_container()
    }))
}

/// `Distribution::Resource.platform-library-name`: the IO::Path of the resource's
/// platform library file (`%?RESOURCES<libraries/foo>` already resolves to
/// `libfoo.so`/`.dylib`). Only a resource answers it; `None` for a real
/// `IO::Path`, which has no such method (NativeCall's `guess_library_name`).
// Cost: O(a), a = attributes of the instance.
fn platform_library_name_row(
    target: &Value,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    if ctx.class != crate::sym!("Distribution::Resource") {
        return None;
    }
    io_row(target, args)
}

/// `IO::Path.SPEC`: the `IO::Spec` type object the path follows.
// Cost: O(a), a = attributes of the instance.
fn spec_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let spec_name = ctx
        .attributes
        .get("SPEC")
        .and_then(|s| match s.view() {
            ValueView::Package(n) => Some(n.resolve().to_string()),
            ValueView::Instance { class_name, .. } => Some(class_name.resolve().to_string()),
            _ => None,
        })
        .unwrap_or_else(|| "IO::Spec::Unix".to_string());
    Some(Ok(Value::package(Symbol::intern(&spec_name))))
}

/// `IO::Path.basename`.
// Cost: O(p), p = chars of the path.
fn basename_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::str(basename(target)?)))
}

/// The basename of an `IO::Path`, `None` for any other receiver.
// Cost: O(p), p = chars of the path.
pub(crate) fn basename(target: &Value) -> Option<String> {
    let ctx = PathCtx::of(target)?;
    let (_, _, basename) = split(&ctx);
    Some(basename)
}

/// `IO::Path.dirname`.
// Cost: O(p), p = chars of the path.
fn dirname_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let (_, dirname, _) = split(&ctx);
    Some(Ok(Value::str(dirname)))
}

/// `IO::Path.volume`.
// Cost: O(p), p = chars of the path.
fn volume_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let (volume, _, _) = split(&ctx);
    Some(Ok(Value::str(volume)))
}

/// `IO::Path.cleanup`: the path with its `.` and `..` segments and repeated
/// separators folded, purely lexically.
// Cost: O(p), p = chars of the path.
fn cleanup_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(Ok(ctx.with_path(lexical::canonpath(
        kind(&ctx),
        &ctx.path,
        false,
    ))))
}

/// `IO::Path.parts`: the `volume`, `dirname` and `basename` as an
/// `IO::Path::Parts`.
// Cost: O(p), p = chars of the path.
fn parts_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let (volume, dirname, basename) = split(&ctx);
    let mut parts = HashMap::new();
    parts.insert("volume".to_string(), Value::str(volume));
    parts.insert("dirname".to_string(), Value::str(dirname));
    parts.insert("basename".to_string(), Value::str(basename));
    Some(Ok(Value::make_instance(
        crate::sym!("IO::Path::Parts"),
        parts,
    )))
}

/// `IO::Path.parent` and `parent($levels)`: the path `$levels` directories up.
// Cost: O(l * p), l = levels, p = chars of the path.
fn parent_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let p = &ctx.path;
    let mut levels = 1i64;
    if let Some(depth) = args.first() {
        let number = crate::builtins::method_table::index_arg::int_of(depth);
        let depth = number.as_ref().unwrap_or(depth);
        let ValueView::Int(i) = depth.view() else {
            return Some(Err(
                crate::runtime::methods_signature_errors::builtin_method_no_match(
                    target, "parent", args,
                ),
            ));
        };
        if i < 0 {
            return Some(Err(RuntimeError::out_of_range_named(
                "Depth of .parent",
                Value::int(i),
                "0..*",
            )));
        }
        levels = i;
    }
    let mut path = p.clone();
    for _ in 0..levels {
        let next = lexical::parent(kind(&ctx), &path);
        // A root is its own parent.
        if next == path {
            break;
        }
        path = next;
    }
    Some(Ok(ctx.with_path(path)))
}

/// `IO::Path.sibling($name)`: the path of `$name` in the same directory.
// Cost: O(p + n), p = chars of the path, n = chars of the name.
pub(super) fn sibling_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let sibling_name = args.first().map(Value::to_string_value).unwrap_or_default();
    let (volume, dirname, _) = split(&ctx);
    Some(Ok(ctx.with_path(lexical::join(
        kind(&ctx),
        &volume,
        &dirname,
        &sibling_name,
    ))))
}

/// `IO::Path.add(*@children)`: a lexical join of each child, flattened, onto
/// the path. `.add(<bar baz>)` is `foo/bar/baz`, not `foo/bar baz`.
// Cost: O(c * p), c = children after flattening, p = chars of the joined path.
pub(super) fn add_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let mut children = Vec::new();
    for value in args {
        crate::builtins::flat_val(value, &mut children, true);
    }
    let mut segments: Vec<String> = children.iter().map(Value::to_string_value).collect();
    // The children are joined with `/`, so an empty last one leaves it.
    if let [.., last, end] = segments.as_mut_slice()
        && end.is_empty()
        && !last.is_empty()
    {
        last.push('/');
    }
    Some(join_children(&ctx, segments.into_iter()))
}

fn join_children(
    ctx: &PathCtx,
    segments: impl Iterator<Item = String>,
) -> Result<Value, RuntimeError> {
    let mut current = ctx.path.clone();
    for segment in segments {
        current = Interpreter::io_path_join_child(&ctx.attributes, &current, &segment)?;
    }
    Ok(ctx.with_path(current))
}

/// `IO::Path.extension`, `extension($replacement)`: the extension, or the path
/// with it replaced. `:parts` selects how many dot-separated parts count and
/// `:joiner` is what goes before the replacement.
// Cost: O(p), p = chars of the path.
fn extension_row(
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    // The new extension is a `Str`, not coerced.
    use crate::runtime::refused_argument::{has_no_text, is_number_or_list};
    if args.first().is_some_and(|new| {
        new.is_nil() || is_number_or_list(new) || has_no_text(&new.deref_container())
    }) {
        return Some(Err(
            crate::runtime::methods_signature_errors::builtin_method_no_match(
                target,
                "extension",
                args,
            ),
        ));
    }
    let subst = args.first().map(Value::to_string_value);
    let parts = named.get("parts").cloned();
    let joiner = named.get("joiner").cloned();
    Some((|| -> Result<Value, RuntimeError> {
        let (volume, dirname, basename) = split(&ctx);
        let parts_spec = Interpreter::io_path_extension_parts_spec_of(parts.as_ref())?;
        let dots = basename.chars().filter(|&c| c == '.').count() as i64;
        let selected = parts_spec.select(dots);
        let Some(subst) = subst else {
            let extension = selected
                .and_then(|n| Interpreter::io_path_extension_with_n_parts(&basename, n))
                .unwrap_or_default();
            return Ok(Value::str(extension));
        };
        // Without `:parts` a basename that has no extension gets one.
        let selected = match selected {
            None if parts.is_none() => Some(0),
            selected => selected,
        };
        let stem =
            selected.and_then(|n| Interpreter::io_path_extension_strip_n_parts(&basename, n));
        // Replacing no part still replaces the dot a basename ends with
        // (`"foo.".IO.extension("txt", :parts(0))` is `foo.txt`).
        let stem = match (selected, stem) {
            (Some(0), Some(stem)) => {
                Some(stem.strip_suffix('.').map(str::to_string).unwrap_or(stem))
            }
            (_, stem) => stem,
        };
        let new_basename = match stem {
            Some(stem) => {
                let joiner = joiner
                    .map(|v| v.to_string_value())
                    .unwrap_or_else(|| if subst.is_empty() { "" } else { "." }.to_string());
                match format!("{stem}{joiner}{subst}") {
                    empty if empty.is_empty() => ".".to_string(),
                    name => name,
                }
            }
            None => basename,
        };
        Ok(ctx.with_path(lexical::join(kind(&ctx), &volume, &dirname, &new_basename)))
    })())
}

/// `IO::Path.is-absolute`.
// Cost: O(p), p = chars of the path.
fn is_absolute_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(Ok(Value::truth(lexical::is_absolute(
        kind(&ctx),
        &ctx.path,
    ))))
}

/// `IO::Path.is-relative`.
// Cost: O(p), p = chars of the path.
fn is_relative_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    Some(Ok(Value::truth(!lexical::is_absolute(
        kind(&ctx),
        &ctx.path,
    ))))
}

/// `IO::Path.succ`: the path incremented as the string it is.
// Cost: O(p), p = chars of the path.
fn succ_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let next = crate::value::str_increment::string_succ(&ctx.path);
    Some(Ok(ctx.with_path(next)))
}

/// `IO::Path.pred`: the path decremented as the string it is; dies where
/// `Str.pred` fails (`"a".IO.pred`).
// Cost: O(p), p = chars of the path.
fn pred_row(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ctx = PathCtx::of(target)?;
    let previous = crate::value::str_increment::string_pred_checked(&ctx.path);
    Some(match previous {
        Some(path) => Ok(ctx.with_path(path)),
        None => Err(RuntimeError::new("Decrement out of range")),
    })
}
