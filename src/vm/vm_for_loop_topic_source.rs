//! Which variable a `for` loop's topic stands for (`topic_source_var`).

use super::*;

impl Interpreter {
    /// Does the loop's tagged source still hold `item` itself?
    ///
    /// An `@`/`%`/`&`/`$`-tagged source (an array, a hash's values, a
    /// dereferenced container) is a container OF the items and always
    /// qualifies; the per-element routing decides the rest. A bare name is a
    /// scalar variable, and the topic is that variable's container only while
    /// the variable holds the item: the compiler stages `for $m<list>` in a
    /// `__for_scalar_elem_src_*` scalar that holds the whole flattening list,
    /// whose items are the list's elements, not the scalar (#19609).
    // Cost: O(l) for the by-name slot lookup, l = frame locals; O(1) compare.
    pub(super) fn scalar_loop_source_holds_item(
        &self,
        code: &CompiledCode,
        source: &str,
        item: &Value,
    ) -> bool {
        if source.starts_with(['@', '%', '&', '$']) {
            return true;
        }
        let current = match self.find_local_slot(code, source) {
            Some(slot) => self.locals.get(slot).map(Value::deref_container),
            None => self
                .get_env_with_main_alias(source)
                .map(|v| v.deref_container()),
        };
        let item = item.deref_container();
        current.is_none_or(|v| {
            v.same_binding(&item) || crate::value::identity::values_identical(&v, &item)
        })
    }
}
