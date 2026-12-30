//! `.Supply` of a list that nothing has read yet: a `.map` or `.grep` whose
//! callback has not run, a `gather`, an endless list (#24307).
//!
//! Rakudo's `List.Supply` iterates the list in the tap, so an element is
//! made when it is emitted, a tap that says `done` stops the source, and what
//! the source dies of is the supply's `quit`. The Supply is an ordinary
//! on-demand one whose native producer (`__ElementsSupply`) pulls the source an
//! element at a time. The source keeps what was pulled, so a second tap emits
//! the same elements without running it again.

use super::native_shim::native_method_shim;
use crate::runtime::*;
use crate::symbol::Symbol;
use crate::value::AttrMap;

const CLASS: &str = "__ElementsSupply";
const START: &str = "__mutsu_elements_supply_start";

/// Whether `producer` is the one of a [`Interpreter::make_elements_supply`].
// Cost: O(1).
pub(in crate::runtime) fn is_elements_producer(producer: &Value) -> bool {
    super::native_shim::is_native_method_shim(producer, START)
}

impl Interpreter {
    /// An element of the list behind a Supply: `from-list(+@values)` emits
    /// the elements of an array, so a list is an item and a hole is `Any`.
    // Cost: O(1).
    pub(crate) fn as_supplied_item(value: Value) -> Value {
        if value.is_nil() {
            return Value::package(crate::sym!("Any"));
        }
        value.itemize_for_element_store()
    }

    /// The Supply of a source that `pull_source_element` reads; `items` makes
    /// its elements those of an array ([`Self::as_supplied_item`]), as
    /// `.Supply` does and `from-list` of a `Seq` does not.
    // Cost: O(1).
    pub(crate) fn make_elements_supply(source: Value, items: bool) -> Value {
        let mut producer_attrs = HashMap::new();
        producer_attrs.insert("source".to_string(), source);
        producer_attrs.insert("items".to_string(), Value::truth(items));
        let producer = native_method_shim(
            Value::make_instance(Symbol::intern(CLASS), producer_attrs),
            START,
            true,
        );
        let mut attrs = HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("live".to_string(), Value::FALSE);
        attrs.insert("on_demand_callback".to_string(), producer);
        Value::make_instance(crate::sym!("Supply"), attrs)
    }

    /// The producer, run once per tap: emit the elements, then `done`.
    // Cost: O(e) pulls and emits, e = elements of the source.
    pub(in crate::runtime) fn native_elements_supply(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (START, Some(source)) = (method, attributes.get("source").cloned()) else {
            return Err(RuntimeError::new(format!(
                "No native method '{method}' on '{CLASS}'"
            )));
        };
        let emitter = args.into_iter().next().unwrap_or(Value::NIL).deref_container();
        let items = attributes.get("items").is_some_and(Value::truthy);
        let mut index = 0;
        while let Some(value) = self.pull_source_element(&source, index)? {
            let value = if items {
                Self::as_supplied_item(value)
            } else {
                value
            };
            match self.call_method_with_values(emitter.clone(), "emit", vec![value]) {
                // A `last` in the tap leaves this loop, as it leaves Rakudo's.
                Err(err) if err.is_last() => break,
                answer => answer?,
            };
            if self.tap_of_body_stopped() {
                return Ok(Value::NIL);
            }
            index += 1;
        }
        self.call_method_with_values(emitter, "done", vec![])
    }
}
