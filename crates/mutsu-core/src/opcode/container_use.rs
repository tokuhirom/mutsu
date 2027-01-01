//! Whether a body may keep a variable's container.

use super::{CompiledCode, OpCode};

/// What a body does with its variables' containers.
#[derive(Debug, Clone, Copy)]
pub struct ContainerUse {
    hands_on: bool,
    hands_on_to_code: bool,
    stores: bool,
}

/// Whether `op` is part of an assignment to a variable.
// Cost: O(1).
fn stores_variable(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::CheckReadOnly(_)
            | OpCode::CheckReadOnlyModify(_)
            | OpCode::PreIncrement(..)
            | OpCode::PreDecrement(..)
            | OpCode::PostIncrement(..)
            | OpCode::PostDecrement(..)
            | OpCode::Subst { .. }
            | OpCode::Transliterate { .. }
    )
}

impl CompiledCode {
    /// Whether this body names a variable for its container (`a => \x`,
    /// `my $y := \x`, `f(\x)`), asks for it (`\x.VAR`) or makes a closure,
    /// which may. A body that does neither reads and writes its variables' values only.
    // Cost: O(n) once per code, n = its ops; O(1) after.
    pub fn hands_on_containers(&self) -> bool {
        self.container_use().hands_on
    }

    /// [`Self::hands_on_containers`], where a built-in function that only reads
    /// its argument (`abs(\x)`) is not one that gets the container.
    // Cost: O(n) once per code, n = its ops; O(1) after.
    pub fn hands_on_containers_to_code(&self) -> bool {
        self.container_use().hands_on_to_code
    }

    /// Whether this body assigns to a variable of its own, or makes a closure,
    /// which may.
    // Cost: O(n) once per code, n = its ops; O(1) after.
    pub fn stores_variables(&self) -> bool {
        self.container_use().stores
    }

    fn container_use(&self) -> ContainerUse {
        *self.container_use.get_or_init(|| {
            let closes = !self.closure_compiled_codes.is_empty();
            ContainerUse {
                hands_on: closes || self.ops.iter().any(|op| self.names_container(op)),
                hands_on_to_code: closes
                    || self
                        .ops
                        .iter()
                        .enumerate()
                        .any(|(at, op)| self.names_container(op) && !self.only_read(at)),
                stores: closes || self.ops.iter().any(stores_variable),
            }
        })
    }

    /// Whether what the op at `at` pushes is the last argument of a built-in
    /// function that only reads it.
    // Cost: O(|name|).
    fn only_read(&self, at: usize) -> bool {
        matches!(self.ops[at], OpCode::WrapVarRef { .. })
            && matches!(
                self.ops.get(at + 1),
                Some(OpCode::CallFunc { name_idx, .. })
                    if self.const_sym(*name_idx).with_str(crate::light_closure_methods::frame_free_builtin)
            )
    }

    /// Whether `op` names a variable for its container: it hands the container
    /// on, asks for it (`\x.VAR`) or compares it.
    // Cost: O(1).
    fn names_container(&self, op: &OpCode) -> bool {
        match op {
            OpCode::WrapVarRef { .. }
            | OpCode::ContainerEq(_)
            | OpCode::ContainerEqNamed { .. }
            | OpCode::ContainerEqDeconted { .. }
            | OpCode::ContainerEqRaw
            | OpCode::ContainerEqRawAggregate => true,
            OpCode::CallMethodMut { name_idx, .. } | OpCode::CallMethod { name_idx, .. } => {
                self.const_sym(*name_idx).as_str() == "VAR"
            }
            _ => false,
        }
    }
}
