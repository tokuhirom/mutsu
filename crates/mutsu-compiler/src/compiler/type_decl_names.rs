//! Explicit declaration-name provenance shared by plans and their body chunks.

use super::Compiler;

impl Compiler {
    pub(super) fn decl_name_is_prequalified(&self) -> bool {
        self.in_unit_package
            && self.current_package != "GLOBAL"
            && !self.current_package.contains("::&")
    }

    pub(super) fn declared_type_name(&self, name: &str, prequalified: bool) -> String {
        if let Some(absolute) = name.strip_prefix("GLOBAL::") {
            absolute.to_string()
        } else if prequalified || self.runtime_current_package() == "GLOBAL" {
            name.to_string()
        } else {
            format!("{}::{name}", self.runtime_current_package())
        }
    }

    /// The name the registry will hold the class or role `name` under. A stub
    /// and its completion are one type, held under the first one's name.
    // Cost: O(n), n = length of the names.
    pub(super) fn declared_class_storage_name(
        &self,
        name: &str,
        prequalified: bool,
        lexical: bool,
        decl_id: u64,
    ) -> String {
        let qualified = self.declared_type_name(name, prequalified);
        let spelled = name.rsplit("::").next().unwrap_or(name);
        // While the routines of a `for` body are hoisted, its frame is parked
        // and the innermost entry is the scope around the loop.
        let scope = self
            .pending_scope_frame
            .as_ref()
            .or_else(|| self.local_scopes.last().map(|scope| &**scope));
        if let Some(first) = scope.and_then(|scope| scope.declared_type(spelled))
            && first
                .strip_prefix(&qualified)
                .is_some_and(|id| id.is_empty() || id.starts_with('\0'))
        {
            return first.to_string();
        }
        let first = self.first_decl_in_this_body(spelled);
        let decl_id = first.unwrap_or(if lexical { decl_id } else { 0 });
        if decl_id != 0 {
            format!("{qualified}\u{0}{decl_id}")
        } else {
            qualified
        }
    }
}
