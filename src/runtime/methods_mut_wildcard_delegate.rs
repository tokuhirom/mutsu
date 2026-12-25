use super::*;

impl Interpreter {
    /// Whether an instance of the type `type_name` has a method `method`: what
    /// `handles TypeObject` asks before it forwards a call.
    // Cost: O(1) amortized (memoized per class and method).
    pub(super) fn type_can_method(&mut self, type_name: &str, method: &str) -> bool {
        let type_object = Value::package(Symbol::intern(type_name));
        !self.collect_can_methods_memo(&type_object, method).is_empty()
    }

    /// The `handles *` or `handles TypeObject` delegate (attribute key and current value) that answers
    /// for `method` on an instance of `class_name`, for an lvalue assignment
    /// `$obj.method = v` where the class itself has no such method or accessor.
    /// Regex (`handles /re/`) and method-based (`method inner() handles *`)
    /// delegations are not considered.
    // Cost: O(w * m), w = wildcard-delegating attributes in the MRO, m = cost of one `can` probe.
    pub(super) fn wildcard_delegate_for_assign(
        &mut self,
        class_name: &str,
        target: &Value,
        method: &str,
    ) -> Option<(String, Value)> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        for entry in self.types.collect_wildcard_handles(class_name) {
            let attr_var = match entry.split_once(":type:") {
                Some((source, type_name)) if self.type_can_method(type_name, method) => source,
                Some(_) => continue,
                None => entry.as_str(),
            };
            if attr_var.contains(":regex:") || attr_var.starts_with('&') {
                continue;
            }
            let attr_key = attr_var.trim_start_matches('!').trim_start_matches('.');
            let Some(delegate) = attributes.as_map().get(attr_key).cloned() else {
                continue;
            };
            if delegate != Value::NIL && self.value_can_method(&delegate, method) {
                return Some((attr_key.to_string(), delegate));
            }
        }
        None
    }
}
