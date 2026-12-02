//! `R[(a, b)]`: a parenthesized list is one role type argument (#19881).
//!
//! A subscript's bracket content is the parameterization's argument list, so
//! `R[(1, 2)]` passes one `List` where `R[1, 2]` passes two values. The
//! compiler emits [`OpCode::WrapGroupedRoleArg`] between a bareword target and
//! such a subscript. Only the runtime knows whether the bareword names a role:
//! a sigilless list, a constant or a sub's result slices with the same list
//! (`t[(0, 1)]` is `t[0, 1]`).
use super::*;

impl Interpreter {
    /// Stack: `[target, list] -> [target, list']`. `list'` is `(list,)` when
    /// `target` is a role type object, so the role arm of the subscript op
    /// spreads it into the single argument `list`; otherwise `list`.
    // Cost: O(1).
    pub(super) fn exec_wrap_grouped_role_arg_op(&mut self) {
        let len = self.stack.len();
        if len < 2 {
            return;
        }
        let is_role_target = match self.stack[len - 2].view() {
            ValueView::Package(name) => self.is_role(&name.resolve()),
            _ => false,
        };
        if is_role_target {
            let list = self.stack.pop().unwrap();
            self.stack.push(Value::array_with_kind(
                Value::array_arc(vec![list]),
                crate::value::ArrayKind::List,
            ));
        }
    }
}
