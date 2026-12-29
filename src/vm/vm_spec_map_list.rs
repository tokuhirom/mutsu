//! The list methods without a block between the ones `vm_spec_map_decl` runs
//! (`%h.keys.sort.join(',')`, `@l.reverse.map({ ... }).sum`): each makes the
//! next list from the one before, and nothing else sees either.

use super::vm_spec_loop_source::plain_array_source;
use super::vm_spec_map_key::{MapVerb, by_key, plain_key};
use super::vm_spec_map_shape::plain_call;
use super::*;

/// One of these methods, called without arguments.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct ListStep(Symbol);

impl ListStep {
    /// The one body op `at` calls.
    // Cost: O(1).
    pub(super) fn at(body: &CompiledCode, at: usize) -> Option<Self> {
        let name = plain_call(body, at, 0)?;
        crate::sym_in!(
            name,
            "sort" | "reverse" | "unique" | "values" | "keys" | "kv" | "List" | "list"
        )
        .then_some(ListStep(name))
    }

    // Cost: O(1).
    pub(super) fn name(self) -> Symbol {
        self.0
    }

    /// It reads the elements, which must then be plain numbers or strings.
    // Cost: O(1).
    pub(super) fn compares(self) -> bool {
        crate::sym_in!(self.0, "sort" | "unique")
    }

    /// Whether the built-in method over `source`, the chain's own, is one this
    /// module runs.
    // Cost: O(1).
    pub(super) fn takes(self, source: &Value) -> bool {
        match source.view() {
            ValueView::Hash(map) => {
                !map.composition.is_composed() && crate::sym_in!(self.0, "values" | "keys" | "kv")
            }
            _ => plain_array_source(source),
        }
    }

    /// The list the method makes of `source`, each element without its
    /// container. `None` when making it could run user code.
    // Cost: O(e), e = elements; O(e log e) for `.sort`.
    pub(super) fn run(self, source: &Value) -> Option<Vec<Value>> {
        let items = || {
            let items = source.as_list_items()?;
            Some(items.iter().map(Value::deref_container).collect::<Vec<_>>())
        };
        if self.compares() {
            let items = items()?;
            if !items.iter().all(plain_key) {
                return None;
            }
            if self.0 == crate::sym!("sort") {
                return by_key(MapVerb::Sort, items.clone(), items);
            }
            return listed(&Value::real_array(items), self.0);
        }
        match source.view() {
            ValueView::Hash(_) => listed(source, self.0),
            _ if crate::sym_in!(self.0, "values" | "List" | "list") => items(),
            _ => listed(source, self.0),
        }
    }
}

/// The elements of what the built-in `method` answers for `list`.
// Cost: O(e), e = elements.
fn listed(list: &Value, method: Symbol) -> Option<Vec<Value>> {
    let answer = crate::builtins::native_method_0arg(list, method)?.ok()?;
    let items = answer.as_list_items()?;
    Some(items.iter().map(Value::deref_container).collect())
}
