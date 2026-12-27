//! What an `IO::Path` row reads of its receiver, shared by the family modules
//! (ADR-11276 §9.19).

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{AttrMap, Value, ValueView};

/// What a path method reads of its receiver: the concrete class (the result
/// round-trips it), the attributes and the path string.
pub(super) struct PathCtx {
    pub(super) class: Symbol,
    pub(super) attributes: AttrMap,
    pub(super) path: String,
}

impl PathCtx {
    /// The context of an `IO::Path` instance, `None` for any other value.
    // Cost: O(a), a = attributes of the instance (one copy of the map).
    pub(super) fn of(target: &Value) -> Option<PathCtx> {
        match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                let attributes = AttrMap::clone(&attributes.as_map());
                let path = attributes
                    .get("path")
                    .map(Value::to_string_value)
                    .unwrap_or_default();
                Some(PathCtx {
                    class: class_name,
                    attributes,
                    path,
                })
            }
            _ => None,
        }
    }

    /// The same path value with another `path` attribute.
    // Cost: O(a + p), a = attributes of the instance, p = chars of the path.
    pub(super) fn with_path(&self, path: String) -> Value {
        Interpreter::clone_io_path_with_path(&self.attributes, self.class, path)
    }

    /// The receiver itself, rebuilt with the same class and attributes.
    // Cost: O(a), a = attributes of the instance.
    pub(super) fn same(&self) -> Value {
        Value::make_instance(self.class, self.attributes.clone())
    }
}

/// The arguments of a call as one list, positional first and the named
/// `Pair`s after, which is the shape the interpreter's `IO` primitives read.
// Cost: O(a), a = arguments of the call.
pub(super) fn joined_args(positional: &[Value], named: &[Value]) -> Vec<Value> {
    positional.iter().chain(named).cloned().collect()
}

/// The segments of an `add`/`child`/`sibling` call, an object among them
/// replaced by the string its own `Str` answers (a `Str` that answers an
/// object dies, as in Rakudo). An `IO::Path` segment stringifies natively.
// Cost: O(a) plus one `Str` call per object segment, a = arguments.
pub(super) fn str_segments(
    interp: &mut Interpreter,
    args: &[Value],
) -> Result<Vec<Value>, crate::value::RuntimeError> {
    let mut out = Vec::with_capacity(args.len());
    for arg in args {
        let inner = arg.descalarize();
        let is_object = matches!(
            inner.view(),
            ValueView::Instance { .. }
                | ValueView::Mixin(..)
                | ValueView::Sub(_)
                | ValueView::WeakSub(_)
                | ValueView::Routine { .. }
        ) && !Interpreter::is_io_path_value(inner);
        if is_object {
            let answer = interp.call_method_with_values(inner.clone(), "Str", vec![])?;
            out.push(Value::str(crate::runtime::unbox_str_answer(&answer)?));
        } else {
            out.push(arg.clone());
        }
    }
    Ok(out)
}
