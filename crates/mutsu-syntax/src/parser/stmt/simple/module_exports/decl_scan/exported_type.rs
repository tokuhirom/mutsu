//! The exported types a module's scan records (`exported_types.rs`).

use super::{DeclScan, package_type_name};

impl DeclScan {
    /// Record that the module exports its `my` type `name`, when that is a
    /// native type's name: a parameter of the importer typed `int8` then means
    /// the module's type (#24752).
    // Cost: O(1).
    pub(super) fn note_exported_native_name(&mut self, name: &str) {
        if self.spine && crate::native_types::is_core_native_type_name(name) {
            self.out.native_named_types.push(name.to_string());
        }
    }

    /// Record the type `name`, declared at the current package path, as
    /// exported under `tags` (`DEFAULT` when there are none).
    pub(super) fn export_type(&mut self, name: &str, tags: &[String]) {
        if !self.spine {
            return;
        }
        let short = name.rsplit_once("::").map_or(name, |(_, short)| short);
        let tags = if tags.is_empty() {
            vec!["DEFAULT".to_string()]
        } else {
            tags.to_vec()
        };
        self.out
            .exported_types
            .push(super::super::exported_types::ExportedType {
                name: short.to_string(),
                qualified: package_type_name(&self.prefix, name),
                tags,
            });
    }
}
