//! The representation of a class that `is repr<...>` names, and the one a
//! role's pun takes from its role.

use super::*;

impl Interpreter {
    /// Record that the class stored as `storage_name` has the representation
    /// `repr_name`.
    // Cost: O(n), n = length of the names.
    pub(crate) fn register_class_repr(&mut self, storage_name: &str, repr_name: &str) {
        if repr_name == "CUnion" {
            self.register_cunion_class(storage_name);
        } else if repr_name == "CStruct" {
            self.types.register_cstruct_class(storage_name);
        } else if repr_name == "CPPStruct" {
            self.types.register_cppstruct_class(storage_name);
        } else if repr_name == "CPointer" {
            self.types.register_cpointer_class(storage_name);
        } else if repr_name == "CArray" {
            self.types.register_carray_class(storage_name);
        } else if repr_name == "Uninstantiable" {
            self.types
                .registry_mut()
                .uninstantiable_classes
                .insert(storage_name.to_string());
        } else if repr_name == "NativeCall" {
            self.types.register_nativecall_class(storage_name);
        } else if repr_name == "CStr" {
            self.types
                .registry_mut()
                .cstr_classes
                .insert(storage_name.to_string());
        } else {
            if repr_name == "VMArray" || repr_name == "VMHash" {
                self.types
                    .register_vm_storage_class(storage_name, repr_name == "VMHash");
            }
            if let Some(repr) = crate::ast::repr_name::known_repr(repr_name)
                && repr != "P6opaque"
            {
                self.types
                    .registry_mut()
                    .named_repr_classes
                    .insert(storage_name.to_string(), repr);
            }
        }
    }
}
