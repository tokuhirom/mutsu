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
}
