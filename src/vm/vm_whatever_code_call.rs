//! Calling a `WhateverCode` (or any `Callable`) that stands in a subscript or a
//! `Buf` offset — `@a[*-1]`, `@a[*-3..*-1]`, `$b.subbuf(*-2)`.
//!
//! Such a closure is called with the container's element count bound to every
//! one of its parameters (`*-4 .. *-2` curries two). It is a closure like any
//! other, so it runs its own pre-compiled bytecode (`SubData::compiled_code`);
//! issue #10118 is the history of the sites that instead re-compiled its AST
//! `body` on every access (one `Compiler::compile` per subscript).

use super::*;

impl Interpreter {
    /// Call the subscript closure `data` with the element count `len` bound to
    /// each of its parameters, and return what it yields (`Nil` if it dies,
    /// which is what every subscript site did with a failed evaluation).
    ///
    /// Every subscript / delete / assign / `Buf` offset site that resolves a
    /// `Callable` index goes through here.
    // Cost: O(p + b), p = the closure's parameter count, b = the cost of one
    // run of its compiled body. No compilation on the path that has bytecode.
    pub(crate) fn call_subscript_code(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        len: i64,
    ) -> Value {
        self.call_subscript_code_checked(data, len)
            .unwrap_or(Value::NIL)
    }

    /// [`Self::call_subscript_code_checked`] for an index that is known to be
    /// a code object; any other index is answered as it is.
    // Cost: as [`Self::call_subscript_code`].
    pub(crate) fn call_index_code(
        &mut self,
        index: &Value,
        len: i64,
    ) -> Result<Value, RuntimeError> {
        match index.view() {
            ValueView::Sub(data) => self.call_subscript_code_checked(&data, len),
            _ => Ok(index.clone()),
        }
    }

    /// [`Self::call_subscript_code`] that lets the closure's exception through,
    /// for the read-subscript sites where rakudo dies (`@a[-> $n { die }]`,
    /// `@a[$i % *]` over an empty array). An endless range it answers is
    /// returned as the indices below `len`.
    // Cost: as [`Self::call_subscript_code`], plus O(k) for an endless range,
    // k = indices from its start to `len`.
    pub(crate) fn call_subscript_code_checked(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        len: i64,
    ) -> Result<Value, RuntimeError> {
        // A bare block without parameters takes the count as its topic
        // (`@a[{ $_ - 1 }]`); a pointy block or a routine without any is
        // called with nothing.
        let arity = match data.params.len() {
            0 if data.is_bare_block && !data.empty_sig => 1,
            n => n,
        };
        let args = vec![Value::int(len); arity];
        let empty_fns = CompiledFns::default();
        let position = if let Some(cc) = data.compiled_code.clone() {
            let fns = data.compiled_fns.as_deref().unwrap_or(&empty_fns);
            self.call_compiled_closure(data, &cc, args, fns)?
        } else if let Some(cf) = data.compiled_routine.clone() {
            // A code object built from a registry routine carries that routine's
            // own bytecode (ADR-0019 C6c), the same way `vm_call_map_block` runs it.
            let fns = cf.compiled_fns.as_deref().unwrap_or(&empty_fns);
            self.call_compiled_closure(data, &cf.code, args, fns)?
        } else {
            // Runtime-created routine objects can carry only an AST body. Share
            // the cached compilation used by ordinary value calls to those objects.
            let (code, fns) = self.caches.value_call_compiled_body(data);
            self.call_compiled_closure(data, &code, args, &fns)?
        };
        // A block that ends in a variable answers its container
        // (`@a[{ $i }]`).
        let position = position.deref_container();
        // `*-2 .. *` answers an endless range: it stops at the last element.
        let indices = usize::try_from(len)
            .ok()
            .and_then(|len| crate::runtime::utils::expand_unbounded_range_dim(&position, len));
        Ok(indices.map_or(position, Value::array))
    }

    /// `$buf.subbuf($from, $len)` / `.subbuf-rw(...)` with a `Callable` offset
    /// (`*-2`) or end (`*-1`), Rakudo's `&From`/`&End` candidates: the
    /// argument list with each Callable resolved to the `Int` the `subbuf`
    /// row reads, or `None` when there is nothing to resolve. The rows'
    /// handler (`method_table::blob_read`) calls it.
    ///
    /// A Callable `$from` is called with the element count and yields the start
    /// offset; a Callable second argument yields an inclusive END index, so it
    /// becomes the length `end - from + 1` (clamped at 0).
    // Cost: O(n + b), n = the argument count, b = one run of each Callable.
    pub(crate) fn resolve_subbuf_callable_args(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if !args.iter().any(|a| matches!(a.view(), ValueView::Sub(_)))
            || !crate::builtins::is_buf_like(target)
        {
            return Ok(None);
        }
        let Some(items) = crate::builtins::buf_get_int_items(target) else {
            return Ok(None);
        };
        let len = items.len();
        let mut resolved = args.to_vec();
        if let Some(first) = resolved.first_mut()
            && matches!(first.view(), ValueView::Sub(_))
        {
            let start = self.call_sub_value(first.clone(), vec![Value::int(len as i64)])?;
            *first = Value::int(crate::runtime::utils::to_int(&start));
        }
        if let Some(second) = resolved.get(1)
            && matches!(second.view(), ValueView::Sub(_))
        {
            let start = crate::builtins::resolve_buf_index(&resolved[0], len);
            let end_idx = self.call_sub_value(second.clone(), vec![Value::int(len as i64)])?;
            let sub_len = crate::runtime::utils::to_int(&end_idx) - start + 1;
            resolved[1] = Value::int(sub_len.max(0));
        }
        Ok(Some(resolved))
    }
}
