//! `our @x` / `our %x` declared again.
//!
//! ```raku
//! our @q = 3; my @r := @q; { our @q = 5 }; say @r   # raku: [5]
//! ```
//!
//! Every declaration of a package variable names one container, as
//! `OpCode::DeclareOurScalar` gives a scalar one cell. The first declaration
//! makes the container with the ordinary stores; a later one assigns to it.

use super::*;

impl Interpreter {
    /// `OpCode::RedeclareOurContainer`.
    // Cost: O(1), plus the list assignment of the initializer with `assign`.
    pub(super) fn exec_redeclare_our_container_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        qualified_idx: u32,
        assign: bool,
    ) -> Result<(), RuntimeError> {
        let key = code.const_sym(qualified_idx);
        let container = if self.lexicals.declared_our_containers.contains(&key) {
            self.get_our_var(key.as_str())
                .filter(is_plain_untyped_container)
        } else {
            crate::runtime::cow_table_mut(&mut self.lexicals.declared_our_containers).insert(key);
            None
        };
        let Some(container) = container else {
            self.stack.push(Value::TRUE);
            return Ok(());
        };
        let slot = slot as usize;
        self.locals[slot] = container.clone();
        self.env_mut().insert(code.locals[slot].clone(), container);
        if assign {
            self.exec_set_local_op(code, slot as u32)?;
        } else {
            self.stack.pop();
        }
        self.stack.push(Value::FALSE);
        Ok(())
    }
}

/// An `Array` or `Hash` with no type, shape or default of its own.
// Cost: O(1).
fn is_plain_untyped_container(value: &Value) -> bool {
    match value.view() {
        ValueView::Array(data, kind) => {
            kind.is_real_array()
                && !data.has_type_meta()
                && data.shape.is_none()
                && data.default.is_none()
        }
        ValueView::Hash(data) => !data.has_type_meta() && data.default.is_none(),
        _ => false,
    }
}
