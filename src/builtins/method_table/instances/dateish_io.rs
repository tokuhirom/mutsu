//! `Date.IO` and `DateTime.IO` (ADR-11276 section 9.58).
//!
//! `IO` is `Cool`'s: the invocant is stringified (`2024-01-02`, an ISO timestamp)
//! and the string becomes an `IO::Path` rooted at the current `$*CWD`. The path
//! factory is the interpreter's (`$*CWD`, `$*SPEC`), so these are interpreter rows.
//! `:CWD` and `:SPEC` are accepted and ignored, as `Cool.IO` does.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

const NAMED: &[&str] = &["CWD", "SPEC"];

const fn row(owner: &'static str) -> MethodRow {
    MethodRow {
        owner,
        name: "IO",
        arity: 0,
        handler: Handler::Interp(io),
        flags: RowFlags::TYPE_OBJECT_OK,
        named: NAMED,
    }
}

pub(super) static ROWS: &[MethodRow] = &[row("Date"), row("DateTime")];

/// `.IO`: the path named by the rendering of the date.
// Cost: O(n), n = chars of the rendering, plus its formatter.
fn io(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // On the type object rakudo's `Dateish.IO` refuses the invocant's
    // concreteness (`Date.IO`), as every `Dateish:D` method does.
    if let crate::value::ValueView::Package(name) = target.view() {
        return crate::runtime::utils::dateish_io_concreteness_error(name.as_str()).map(Err);
    }
    // A formatter has its say.
    let text = interp.call_method_with_values(target.clone(), "Str", Vec::new());
    let path = match text {
        Ok(text) => text.to_string_value(),
        Err(err) => return Some(Err(err)),
    };
    if path.contains('\0') {
        return Some(Err(crate::runtime::null_in_path()));
    }
    Some(Ok(interp.make_io_path_instance(&path)))
}
