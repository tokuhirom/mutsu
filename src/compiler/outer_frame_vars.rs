//! The compile side of `crate::outer_frame_vars` (ADR-19959 §7.2).

use super::*;

impl Compiler {
    /// After the declaration of `name` (its `VarDecl` spelling: a scalar
    /// without its sigil), publish its container when code a slang action
    /// compiled at parse time asked for the declaration
    /// (`OpCode::PublishOuterVar`). The declaration is named by the unit's
    /// source file and the start offset of its statement.
    // Cost: O(n), n = length of `name`; one relaxed load when nothing asked.
    pub(super) fn publish_requested_outer_var(&mut self, name: &str) {
        let Some(from) = self.last_stmt_from else {
            return;
        };
        let Some(file) = crate::unit_source_file::current() else {
            return;
        };
        let sigiled = if name.starts_with(['@', '%', '&']) {
            name.to_string()
        } else {
            format!("${name}")
        };
        if !crate::outer_frame_vars::requested(file, from, &sigiled) {
            return;
        }
        let Some(&slot) = self.local_map.get(name) else {
            return;
        };
        let file_idx = self
            .code
            .add_constant(Value::str(file.resolve().to_string()));
        self.code.emit(OpCode::PublishOuterVar {
            slot,
            file_idx,
            from,
        });
    }
}
