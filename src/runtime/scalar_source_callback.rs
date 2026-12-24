//! `map`/`grep`/`first` over one scalar (`compiler::scalar_source_callback`).

use super::*;

impl Interpreter {
    /// `args`: the routine's name, the callback, the scalar's value, and a list
    /// of its one container. A value that is one item runs through the list, so
    /// the callback's topic is the container; one that is a list to run over
    /// (rakudo's single-argument rule for `+values`) is passed as it is.
    // Cost: O(1) plus the call.
    pub(super) fn builtin_scalar_source_callback(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let Ok([name, code, value, containers]) = <[Value; 4]>::try_from(args) else {
            return Err(RuntimeError::new("map, grep and first take a callback and a source"));
        };
        let name = name.to_string_value();
        let is_callable = matches!(code.view(), ValueView::Sub(_));
        let in_container = matches!(
            containers.view(),
            ValueView::Array(items, _) if items.first().is_some_and(Value::is_container_ref)
        );
        let is_item = match value.view() {
            // TODO: a `$x` that holds an Array or a Hash is captured as that
            // value, not in a container, so a write to the topic is lost.
            ValueView::Array(_, kind) => in_container && kind.is_itemized(),
            ValueView::Hash(_) => in_container && value.hash_is_itemized(),
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::Str(_)
            | ValueView::Bool(_) => true,
            _ => false,
        };
        if is_callable && is_item {
            return self.call_method_with_values(containers, &name, vec![code]);
        }
        self.call_function(&name, vec![code, value])
    }
}
