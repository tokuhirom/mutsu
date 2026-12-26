//! Instance-specific dispatch before the compiled method resolver.

use super::*;

impl Interpreter {
    /// Native IO interception and storage delegation for an instance entering
    /// the compiled method resolver. The caller has already checked its tag.
    pub(super) fn try_compiled_instance_special(
        &mut self,
        target: &Value,
        class: &str,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let method = method_sym.as_str();
        // User-subclassed IO::Handle may override WRITE/READ/EOF. Its high-level
        // methods must reach those overrides before the native path.
        if let Some(result) = self.try_user_io_handle_method(target, method, args) {
            return Some(result);
        }
        // IO::Path.watch and IO::Notification::Change.IO/gist share the
        // interpreter's native-class implementation.
        if let Some(result) = self.try_io_notification_instance_method(target, method) {
            return Some(result);
        }
        // An Array subclass keeps its positional storage in an attribute.
        // The opcode's instance delegation makes the same redirect.
        if !self.has_user_method(class, method)
            && !self.writes_via_class_print(class, method)
            && !Self::is_type_identity_method(method)
            && let ValueView::Instance { attributes, .. } = target.view()
            && attributes.contains_key(crate::symbol::wk::array_storage())
            && self
                .types
                .mro_readonly(class)
                .iter()
                .any(|n| Self::is_positional_base(n))
        {
            if let Some(number) = self.number_by_own_elems(target, class, method, args) {
                return Some(number);
            }
            let storage = attributes
                .as_map()
                .get(crate::symbol::wk::array_storage())
                .cloned()
                .unwrap_or(Value::real_array(Vec::new()));
            if let Some(result) = self.try_native_method(&storage, method_sym, args) {
                self.dispatch.method_dispatch_pure = true;
                return Some(result);
            }
        }
        // The Associative and QuantHash subclasses, and classes composing
        // Sequence, delegate to their own storage/protocol implementations.
        if let Some(result) = self.try_hash_storage_delegate(target, method_sym, args) {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        if let Some(result) = self.try_baggy_storage_delegate(target, method_sym, args) {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        if let Some(result) = self.try_sequence_role_delegate(target, method_sym, args) {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        None
    }
}
