//! The lane in front of `@a[$i][$j]++` / `++%h<a>{$k}`
//! ([`OpCode::StepNestedElement`]).

use super::*;

/// The most subscripts the lane takes: its opcode keeps one bit for each.
const MAX_DEPTH: usize = 7;

/// The variable at the bottom of an element chain and its subscripts, first to
/// last, each with whether it is `[ ]`. `None` when a subscript is no literal
/// and no variable (evaluating it twice could be seen).
// Cost: O(d), d = subscripts.
fn plain_chain(expr: &Expr) -> Option<(&Expr, Vec<(&Expr, bool)>)> {
    let mut keys = Vec::new();
    let mut cur = expr;
    while let Expr::Index {
        target,
        index,
        is_positional,
        ..
    } = cur
    {
        if !matches!(index.as_ref(), Expr::Literal(_) | Expr::Var(_)) {
            return None;
        }
        keys.push((index.as_ref(), *is_positional));
        cur = target;
    }
    keys.reverse();
    Some((cur, keys))
}

impl Compiler {
    /// Emit the lane for a nested element step, then `general`, which runs when
    /// the lane declines. Either way the step's answer is left on the stack.
    // Cost: O(d) compile time, d = subscripts, plus `general`.
    pub(super) fn compile_nested_step_with_lane(
        &mut self,
        expr: &Expr,
        increment: bool,
        return_new: bool,
        general: impl FnOnce(&mut Self),
    ) {
        if !self.emit_nested_step_operands(expr, increment, return_new) {
            return general(self);
        }
        let declined = self.code.emit(OpCode::JumpIfFalse(0));
        let done = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(declined);
        self.code.emit(OpCode::Pop);
        general(self);
        self.code.patch_jump(done);
    }

    /// Emit the root, the subscripts and the step itself; `false`, emitting
    /// nothing, for a chain the lane is not for.
    // Cost: O(d) compile time, d = subscripts.
    fn emit_nested_step_operands(
        &mut self,
        expr: &Expr,
        increment: bool,
        return_new: bool,
    ) -> bool {
        let Some((root, keys)) = plain_chain(expr) else {
            return false;
        };
        if !(2..=MAX_DEPTH).contains(&keys.len()) {
            return false;
        }
        match root {
            // Reading an array or a hash variable has no effect of its own.
            Expr::ArrayVar(_) | Expr::HashVar(_) => self.compile_expr(root),
            // The word in the slot: reading a variable bound to a `Proxy` would
            // run its FETCH once more.
            Expr::Var(name) => match self.local_map.get(name.as_str()) {
                Some(&slot) => {
                    self.code.emit(OpCode::GetLocalRaw(slot));
                }
                None => return false,
            },
            _ => return false,
        }
        let mut positional = 0u8;
        for (at, (key, is_positional)) in keys.iter().enumerate() {
            self.compile_expr(key);
            positional |= u8::from(*is_positional) << at;
        }
        self.code.emit(OpCode::StepNestedElement {
            depth: keys.len() as u8,
            positional,
            increment,
            return_new,
        });
        true
    }
}
