//! The `Routine` and `Code` rows a regex answers (ADR-14477).
//!
//! `Regex is Method`, so its owner chain reaches `Routine`'s and `Code`'s rows
//! (`code_class::owners_of`). A regex value (`ValueView::Regex`) is not a
//! routine the registry holds nor a `Sub` carrying a body, so it has none of
//! the state those rows read: each answers what a routine with no
//! declaration, no multi candidates and no traits answers.

use crate::runtime::{CodeOp, PrecQuery};
use crate::value::{RuntimeError, Value, ValueMap, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// Whether `target` is a regex value.
// Cost: O(1).
pub(super) fn is_regex(target: &Value) -> bool {
    matches!(
        target.view(),
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(..)
    )
}

/// The answer of the `Routine`/`Code` row `op` for the regex `target`, or
/// `None` for a row no regex answer is modelled for.
// Cost: O(1).
pub(super) fn answer(target: &Value, op: CodeOp) -> Answer {
    let value = match op {
        CodeOp::Multi
        | CodeOp::IsDispatcher
        | CodeOp::Yada
        | CodeOp::Rw
        | CodeOp::Prec(PrecQuery::ImplementationDetail | PrecQuery::Iffy)
        | CodeOp::Onlystar => Value::FALSE,
        CodeOp::Dispatcher | CodeOp::Dispatchees | CodeOp::Soft => Value::NIL,
        CodeOp::Package => Value::package(crate::sym!("Mu")),
        CodeOp::Candidates => Value::array(vec![target.clone()]),
        CodeOp::Prec(PrecQuery::Prec) => Value::hash(ValueMap::default()),
        CodeOp::Prec(
            PrecQuery::Precedence
            | PrecQuery::Associative
            | PrecQuery::Category
            | PrecQuery::Thunky,
        ) => Value::str(String::new()),
        CodeOp::Prec(PrecQuery::Properties) => Value::package(crate::sym!("OperatorProperties")),
        CodeOp::Prec(PrecQuery::Reducer)
        | CodeOp::Wrap
        | CodeOp::Unwrap
        | CodeOp::IsWrapped
        | CodeOp::AddDispatchee
        | CodeOp::Assuming
        | CodeOp::Cando
        | CodeOp::SetName => return None,
    };
    Some(Ok(value))
}

/// `Regex.cando(\capture)`: a regex takes exactly one positional argument (its
/// invocant), so the capture fits it, and so the answer is the regex, only
/// then; named arguments do not count.
// Cost: O(a), a = arguments of the capture.
pub(super) fn cando(target: &Value, args: &[Value]) -> Value {
    let positional = args
        .first()
        .map(|capture| {
            crate::runtime::Interpreter::capture_to_call_args(capture)
                .iter()
                .filter(|a| !a.is_string_pair_value())
                .count()
        })
        .unwrap_or(0);
    if positional == 1 {
        Value::array(vec![target.clone()])
    } else {
        Value::array(Vec::new())
    }
}
