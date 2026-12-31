//! A `Proxy` on top of the stack read as a value: a subscript of an element
//! store or increment, and the operand of a definedness test.

use super::*;

impl Interpreter {
    /// FETCH a `Proxy` sitting on top of the stack all the way down to its
    /// value. The element store and increment paths read a subscript as a
    /// value (`%h{$p} = v`, `@a[$q]++`), as the subscript read does; `//`
    /// (`JumpIfNotNil`) and `with`/`andthen` (`CallDefined`) test the
    /// fetched value, as rakudo decontainerizes the invocant of `.defined`.
    // Cost: O(1) unless the top is a `Proxy` (a tag probe); then its FETCH
    // chain, bounded by `auto_fetch_proxy`.
    pub(super) fn fetch_proxy_on_top(&mut self) -> Result<(), RuntimeError> {
        if let Some(top) = self.stack.last()
            && top.is_proxy_value()
        {
            let key = self.stack.pop().unwrap_or(Value::NIL);
            let fetched = self.auto_fetch_proxy(&key)?;
            self.stack.push(fetched);
        }
        Ok(())
    }

    /// The items of `for @$p { … }` and `for $p[] { … }`, on top of the stack,
    /// where `$p` is a `Proxy`: the element containers of the Array it holds,
    /// since the loop finds no Array in the variable itself.
    // Cost: O(e), e = elements; plus the FETCH when the items are the `Proxy`.
    pub(super) fn proxied_loop_elements(&mut self) -> Result<(), RuntimeError> {
        self.fetch_proxied_aggregate(0)?;
        let at = self.stack.len() - 1;
        let held = self.stack[at].deref_container().into_descalarized();
        if let ValueView::Array(_, kind) = held.view()
            && kind.is_real_array()
        {
            self.exec_array_element_cells_op(0);
        }
        Ok(())
    }

    /// Put the Array or Hash that a `Proxy` holds in place of the `Proxy`,
    /// `below` values under the top of the stack: a subscript that answers the
    /// element's container finds it there (`my $m := $p[0]`). Anything else the
    /// `Proxy` may hold stays behind it.
    // Cost: O(1) for no `Proxy`; else its FETCH chain.
    pub(super) fn fetch_proxied_aggregate(&mut self, below: usize) -> Result<(), RuntimeError> {
        let Some(at) = self.stack.len().checked_sub(below + 1) else {
            return Ok(());
        };
        if !self.stack[at].with_deref(Value::is_proxy_value) {
            return Ok(());
        }
        let proxy = self.stack[at].deref_container();
        let held = self.auto_fetch_proxy(&proxy)?;
        if held.with_deref(|v| matches!(v.view(), ValueView::Array(..) | ValueView::Hash(_))) {
            self.stack[at] = held;
        }
        Ok(())
    }
}
