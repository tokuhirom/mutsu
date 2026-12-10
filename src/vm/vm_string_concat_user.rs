//! A string interpolation in the scope of a user `infix:<~>` (#15932).
//!
//! `"A: $a"` is `"A: " ~ $a` as far as operator overloading goes: when a user
//! `multi infix:<~>` is in scope, its candidates are asked with the pieces as
//! they are (an object whose `.Str` answers itself is not stringified first),
//! and only a pair no candidate takes is stringified the ordinary way.

use super::*;

impl Interpreter {
    /// The `StringConcat(n)` op at `ip`: its source line, the join, and the
    /// render guard. The interpreter's arm and the JIT's direct shim
    /// (`vm_jit_concat_step`) both run exactly this.
    // Cost: as `exec_string_concat_op`.
    pub(crate) fn exec_string_concat_at(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        n: u32,
    ) -> Result<(), RuntimeError> {
        self.sync_source_line(code, ip);
        // #11217: a render truncated by a stack overflow raises.
        crate::value::render_guard::check_render(
            self.exec_string_concat_op(n, code.interp_part_names_at(ip)),
        )
    }

    /// Build the string of the `n` pieces on top of the stack.
    // Cost: O(1) over the plain op when no user `infix:<~>` is in scope;
    // otherwise O(n) candidate rankings plus the winners' calls.
    pub(crate) fn exec_string_concat_op(
        &mut self,
        n: u32,
        part_names: &[Option<crate::symbol::Symbol>],
    ) -> Result<(), RuntimeError> {
        if n < 2 || self.dispatch.string_concat_user_fold || !self.user_infix_override("infix:<~>")
        {
            return self.exec_string_concat_plain(n, part_names);
        }
        let start = self.stack.len() - n as usize;
        let mut pieces = self.stack.drain(start..);
        let Some(mut acc) = pieces.next() else {
            return Ok(());
        };
        let rest: Vec<Value> = pieces.collect();
        self.dispatch.string_concat_user_fold = true;
        let folded = self.fold_pieces_through_user_concat(&mut acc, rest);
        self.dispatch.string_concat_user_fold = false;
        folded?;
        self.stack.push(acc);
        Ok(())
    }

    /// An interpolation with a Junction piece (the stack from `start` up):
    /// it autothreads as a whole, as rakudo joins the pieces through infix
    /// `~`. `"a$j"` is `any("a1", "a2")`, and each eigenstate is stringified
    /// through its own `.Str`. The pieces fold through the same `~`
    /// (`infix_concat`), which threads and coerces.
    // Cost: O(n + e), n = pieces, e = eigenstate combinations produced.
    pub(super) fn string_concat_threading_junctions(
        &mut self,
        start: usize,
    ) -> Result<(), RuntimeError> {
        let values: Vec<Value> = self.stack.drain(start..).collect();
        let mut acc = Value::str(String::new());
        for v in values {
            acc = self.infix_concat(acc, v)?;
        }
        self.stack.push(acc);
        Ok(())
    }

    fn fold_pieces_through_user_concat(
        &mut self,
        acc: &mut Value,
        rest: Vec<Value>,
    ) -> Result<(), RuntimeError> {
        for next in rest {
            // The CORE (Str:D, Str:D) candidate wins for two ordinary string
            // parts. A user `sub infix:<~>` still handles an explicit `~`,
            // but its interpolated result must not call it for every piece.
            let user_result = if matches!(acc.view(), ValueView::Str(_))
                && matches!(next.view(), ValueView::Str(_))
            {
                None
            } else {
                self.try_user_concat(acc, &next)?
            };
            match user_result {
                Some(v) => *acc = v,
                None => {
                    let left = std::mem::replace(acc, Value::NIL);
                    self.stack.push(left);
                    self.stack.push(next);
                    self.exec_string_concat_plain(2, &[None, None])?;
                    *acc = self.stack.pop().unwrap_or(Value::NIL);
                }
            }
        }
        Ok(())
    }
}
