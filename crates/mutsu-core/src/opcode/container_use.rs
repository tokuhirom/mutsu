//! Whether a body may keep a variable's container.

use super::{CompiledCode, OpCode};

impl CompiledCode {
    /// Whether this body names a variable for its container (`a => \x`,
    /// `my $y := \x`, `f(\x)`) or makes a closure, which may. A body that does
    /// neither reads and writes its variables' values only.
    // Cost: O(n) once per code, n = its ops; O(1) after.
    pub fn hands_on_containers(&self) -> bool {
        *self.hands_on_containers.get_or_init(|| {
            !self.closure_compiled_codes.is_empty()
                || self
                    .ops
                    .iter()
                    .any(|op| matches!(op, OpCode::WrapVarRef { .. }))
        })
    }
}
