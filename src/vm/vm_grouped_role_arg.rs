//! `R[(a, b)]` and `R[$list]`: one item is one role type argument (#19881).
//!
//! A subscript's bracket content is the parameterization's argument list, so
//! `R[(1, 2)]` and `R[$list]` pass one `List` where `R[1, 2]` passes two
//! values. The compiler emits [`OpCode::WrapGroupedRoleArg`] between a
//! bareword target and such a subscript. Only the runtime knows whether the
//! bareword names a role: a sigilless list, a constant or a sub's result
//! slices with the same list (`t[(0, 1)]` is `t[0, 1]`).
use super::*;

impl Interpreter {
    /// Stack: `[target, index] -> [target, index']`. `index'` is `(index,)`
    /// when `target` is a role type object, so the role arm of the subscript
    /// op spreads it into the single argument `index`; otherwise `index`. A
    /// Slip still spreads into the argument list, as `R[|@a]` does.
    // Cost: O(1).
    pub(super) fn exec_wrap_grouped_role_arg_op(&mut self) {
        let len = self.stack.len();
        if len < 2 {
            return;
        }
        let is_role_target = match self.stack[len - 2].view() {
            ValueView::Package(name) => self.types.is_role(&name.resolve()),
            _ => false,
        };
        if is_role_target && !matches!(self.stack[len - 1].view(), ValueView::Slip(_)) {
            let index = std::mem::replace(&mut self.stack[len - 1], Value::NIL);
            self.stack[len - 1] = Value::array_with_kind(
                Value::array_arc(vec![index]),
                crate::value::ArrayKind::List,
            );
        }
    }
}
