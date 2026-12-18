use super::*;
use crate::symbol::Symbol;
use crate::value::value_buf::{buf_attrs, buf_elems, buf_elems_or_empty, extend_buf_elems, make_buf};

impl Interpreter {
    // Cost: O(n + r), n = chars of the target, r = chars of the replacement (the
    // whole string is rebuilt; Rakudo's strings are immutable too).
    pub(crate) fn assign_substr_rw(
        &mut self,
        target_var: Option<&str>,
        target: Value,
        method_args: Vec<Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // A boxed raw invocant (`native_method_writes_raw_invocant`): read the
        // string through it and write the result back into it.
        let container = target.is_container_ref().then(|| target.clone());
        // Otherwise the write goes by name, and a name that is readonly for any
        // reason (bound straight to a value, sigilless, a non-`is rw`
        // parameter) has no container to write into: Rakudo's
        // `substr-rw(\SELF: ...)` refuses it before touching the string.
        if container.is_none()
            && let Some(var) = target_var
            && self.name_is_readonly_binding_for(var.trim_start_matches('$'), None)
        {
            return Err(RuntimeError::requires_writeable_container("substr-rw"));
        }
        let target = if container.is_some() {
            target.deref_container()
        } else {
            target
        };
        // Positions and lengths count graphemes, like `.substr`.
        let s = target.to_string_value();
        let chars = crate::builtins::string_pos::grapheme_units(&s);
        let str_len = chars.len();

        // `substr-rw`'s own arguments are plain offsets, not containers. The
        // lvalue lowering deliberately hands the whole argument list through
        // WITHOUT the call-site auto-FETCH (a user `method m(\x) is rw` needs
        // its argument's container — ADR-0067), and the arguments travel inside
        // an array carrier whose elements are `Scalar` containers per ADR-0040.
        // So a variable offset arrives as a `ContainerRef` while a literal one
        // arrives bare: `resolve_substr_rw_range`'s length arm then saw neither
        // an `Int` nor a `Whatever` and fell to its "no length given" default,
        // replacing the whole tail of the string
        // (`$s.substr-rw(1, $len) = "Z"`). Read through the container here,
        // where we know these are offsets.
        let method_args: Vec<Value> = method_args.iter().map(Value::deref_container).collect();

        // A read of `substr` returns a Failure for a start beyond either end,
        // but an lvalue assignment must throw X::OutOfRange. Clamping here
        // would turn `substr-rw($s, 7) = "gap"` into an append, which is not
        // the lvalue contract used by P5substr's Proxy STORE.
        if let Some(first_arg) = method_args.first()
            && self.substr_extract_range(first_arg, str_len)?.is_none()
        {
            let start_raw = self.substr_resolve_position(first_arg, str_len)?;
            if start_raw > str_len as i64 || start_raw < -(str_len as i64) {
                return Err(self.out_of_range_error(Value::int(start_raw)));
            }
        }

        // Resolve start and end using the same logic as dispatch_substr
        let (start, end) = self.resolve_substr_rw_range(&method_args, str_len)?;

        let replacement = value.to_string_value();

        // Build new string: prefix + replacement + suffix
        let prefix: String = chars[..start].concat();
        let suffix: String = chars[end..].concat();
        let new_str = format!("{}{}{}", prefix, replacement, suffix);

        // A `but`-mixed Str keeps its mixin: the splice rewrites the string,
        // not the roles the value does (`"abc" but R` stays `Str+{R}`).
        let result = match target.view() {
            ValueView::Mixin(_, mixins) => {
                Value::mixin_parts(
                    std::sync::Arc::new(Value::str(new_str)),
                    crate::gc::Gc::new((**mixins).clone()),
                )
            }
            _ => Value::str(new_str),
        };
        if let Some(container) = container {
            if let Some(stored) = self.assign_lvalue_container(&container, result) {
                stored?;
            }
        } else if let Some(var) = target_var {
            // The target may be a sigilless parameter captured by a Proxy
            // callback. Its environment still holds the caller's
            // `ContainerRef`; replace-the-binding would sever that alias and
            // make `substr(...) = ...` report success without changing the
            // original scalar. Assign through the existing cell instead.
            self.env.insert_through(var.to_string(), result);
        }
        // The assignment's value is the substring now stored through the lvalue
        // (the `substr-rw` Proxy's FETCH), not the whole rewritten invocant.
        Ok(Value::str(replacement))
    }

    /// Resolve substr-rw start and end positions from arguments.
    /// Reuses the same logic as dispatch_substr for consistency.
    pub(crate) fn resolve_substr_rw_range(
        &mut self,
        method_args: &[Value],
        str_len: usize,
    ) -> Result<(usize, usize), RuntimeError> {
        // Check if first arg is a Range
        if let Some(first_arg) = method_args.first()
            && let Some((range_start, range_end)) = self.substr_extract_range(first_arg, str_len)?
        {
            let rs: usize = range_start.min(str_len);
            let re: usize = range_end.min(str_len);
            return Ok((rs, re));
        }

        // First arg: start position
        let start_raw: i64 = if let Some(pos) = method_args.first() {
            self.substr_resolve_position(pos, str_len)?
        } else {
            0
        };

        let start = if start_raw < 0 {
            (str_len as i64 + start_raw).max(0) as usize
        } else {
            (start_raw as usize).min(str_len)
        };

        // Second arg: length
        let end = if let Some(len_val) = method_args.get(1) {
            match len_val.view() {
                ValueView::Int(i) => {
                    let len = i.max(0) as usize;
                    (start + len).min(str_len)
                }
                ValueView::Num(f) if f.is_infinite() && f > 0.0 => str_len,
                ValueView::Num(f) => {
                    let len = (f as i64).max(0) as usize;
                    (start + len).min(str_len)
                }
                ValueView::Rat(n, d) if d != 0 => {
                    let len = (n / d).max(0) as usize;
                    (start + len).min(str_len)
                }
                ValueView::Whatever => str_len,
                ValueView::Sub(_) => {
                    // WhateverCode/Callable: call with remaining length
                    let remaining = if start <= str_len {
                        (str_len - start) as i64
                    } else {
                        0
                    };
                    let result =
                        self.eval_call_on_value(len_val.clone(), vec![Value::int(remaining)])?;
                    let len = match result.view() {
                        ValueView::Int(i) => i.max(0) as usize,
                        ValueView::Num(f) => (f as i64).max(0) as usize,
                        ValueView::Rat(n, d) if d != 0 => (n / d).max(0) as usize,
                        _ => 0,
                    };
                    (start + len).min(str_len)
                }
                _ => str_len,
            }
        } else {
            str_len
        };

        Ok((start, end))
    }

    pub(crate) fn assign_subbuf_rw(
        &mut self,
        target_var: Option<&str>,
        target: Value,
        method_args: Vec<Value>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // The routine spelling's first argument may arrive as the variable's
        // own container (`box_named_sub_lvalue_target`, ADR-19693 D1): splice
        // the Buf it holds, and store a rebuilt one into it.
        let container = target.is_container_ref().then(|| target.clone());
        let target = match &container {
            Some(c) => c.deref_container(),
            None => target,
        };
        let new_bytes = if let ValueView::Instance { attributes, .. } = value.view() {
            buf_elems_or_empty(&attributes)
        } else {
            Vec::new()
        };

        // See `assign_substr_rw`: `subbuf-rw`'s from/length are plain offsets,
        // and a variable one arrives wrapped in its element container.
        let method_args: Vec<Value> = method_args.iter().map(Value::deref_container).collect();
        crate::runtime::methods_sub_rw_proxy::check_subbuf_rw_from(method_args.first(), "Numeric")?;
        // The store unboxes `$elems` to a native int, as rakudo's does: a
        // Callable count (`*-2`, a block) is refused, not read as 0 (which
        // made the store an insertion at `$from`, #21229). The read form
        // resolves a Callable end instead (`resolve_subbuf_callable_args`).
        if let Some(elems) = method_args.get(1)
            && matches!(elems.view(), ValueView::Sub(_))
        {
            return Err(RuntimeError::new(format!(
                "This type cannot unbox to a native integer: P6opaque, {}",
                crate::value::type_name::unbox_debug_name(elems)
            )));
        }

        // Splice `new_bytes` over the `[from, from+len)` window. Shared by the
        // in-place and the rebuild path below, so the two cannot drift.
        //
        // With no explicit length (or a `*` Whatever), `subbuf-rw($from)` spans
        // from `$from` to the end of the buffer — replacing the whole tail, not
        // inserting at `$from`.
        let splice_window = |items: &mut Vec<Value>, new_bytes: Vec<Value>| {
            let from = (method_args
                .first()
                .map(crate::runtime::to_int)
                .unwrap_or(0)
                .max(0) as usize)
                .min(items.len());
            let len = match method_args.get(1) {
                Some(v) if matches!(v.view(), ValueView::Whatever) => items.len() - from,
                Some(v) => crate::runtime::to_int(v).max(0) as usize,
                None => items.len() - from,
            };
            let end = (from + len).min(items.len());
            items.splice(from..end, new_bytes);
        };

        // Mutate the buffer's storage node **in place**, through the shared
        // attribute cell, rather than rebuilding a fresh `Buf` and writing it
        // back over the variable. `subbuf-rw` is an lvalue on the buffer
        // itself, so every alias of it must see the write — and a rebuild only
        // reaches the one name the caller managed to identify. The
        // function-call form (`subbuf-rw($b, 2, 1) = Buf.new(42)`) has no such
        // name to work from: it recovers `$b` by scanning `self.env` for a
        // value identical to `call_args[0]`, and when that scan misses (a
        // caller-local slot that never reached `env`) the whole assignment used
        // to be a silent no-op. Writing through the node makes the mutation
        // independent of whether the name was found at all.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        {
            if crate::value::value_buf::with_buf_elems_mut(&attributes, |items| {
                splice_window(items, new_bytes.clone());
            })
            .is_some()
            {
                // Keep the dual store coherent for a caller holding a stale
                // copy under this name; the in-place write above is what makes
                // the aliases (and the nameless function form) correct.
                if let Some(var) = target_var {
                    self.env.insert(var.to_string(), target.clone());
                }
                return Ok(target);
            }

            // No storage node (a `Buf`-shaped instance built some other way):
            // fall back to rebuilding and writing back over the name.
            let mut items = buf_elems_or_empty(&attributes);
            splice_window(&mut items, new_bytes);
            let new_buf = make_buf(class_name, items);
            if let Some(container) = &container {
                if let Some(stored) = self.assign_lvalue_container(container, new_buf.clone()) {
                    stored?;
                }
            } else if let Some(var) = target_var {
                self.env.insert(var.to_string(), new_buf.clone());
            }
            return Ok(new_buf);
        }

        let mut items = Vec::new();
        splice_window(&mut items, new_bytes);
        let new_buf = make_buf(Symbol::intern("Buf"), items);
        if let Some(container) = &container {
            if let Some(stored) = self.assign_lvalue_container(container, new_buf.clone()) {
                stored?;
            }
        } else if let Some(var) = target_var {
            self.env.insert(var.to_string(), new_buf.clone());
        }
        Ok(new_buf)
    }

    pub(crate) fn buf_reallocate(
        &mut self,
        target_var: &str,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (class_name_sym, mut bytes, orig_id, attrs_cell) = if let ValueView::Instance {
            class_name,
            attributes,
            id,
            ..
        } = target.view()
        {
            // Blob is immutable — cannot reallocate
            let cn = class_name.resolve();
            if crate::runtime::utils::is_blob_like_class(&cn) && !cn.starts_with("utf") {
                return Err(RuntimeError::new(format!(
                    "Cannot reallocate an immutable {}",
                    cn
                )));
            }
            let items = buf_elems_or_empty(&attributes);
            (class_name, items, id, attributes.clone())
        } else {
            return Err(RuntimeError::new("Not a Buf".to_string()));
        };
        let new_size = match args.first() {
            Some(v) => super::to_int(v) as usize,
            None => 0,
        };
        // Guard the grow path with a fallible reservation so an absurd size
        // (`$b.reallocate(1e15)`) yields a catchable `X::` instead of an
        // uncatchable abort; `truncate` then handles the shrink case.
        Self::autoviv_resize(&mut bytes, new_size, Value::int(0))?;
        bytes.truncate(new_size);
        let updated = Value::write_back_sharing(
            &attrs_cell,
            class_name_sym,
            buf_attrs(class_name_sym, bytes),
            orig_id,
        );
        self.env
            .insert_through(target_var.to_string(), updated.clone());
        Ok(updated)
    }

    /// Recursively flatten arguments for Buf mutate methods.
    /// Handles nested arrays, Seq, Slip, and Buf/Blob instances.
    pub(crate) fn flatten_buf_args(args: Vec<Value>) -> Vec<Value> {
        let mut result = Vec::new();
        for a in args {
            let handled = match a.view() {
                ValueView::Int(_) => false,
                ValueView::Array(items, ..) => {
                    // Recursively flatten
                    result.extend(Self::flatten_buf_args(items.to_vec()));
                    true
                }
                ValueView::Seq(items) => {
                    // Recursively flatten
                    result.extend(Self::flatten_buf_args(items.to_vec()));
                    true
                }
                ValueView::Slip(items) => {
                    // Recursively flatten
                    result.extend(Self::flatten_buf_args(items.to_vec()));
                    true
                }
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if crate::runtime::utils::is_buf_or_blob_class(&class_name.resolve()) => {
                    result.extend(buf_elems_or_empty(&attributes));
                    true
                }
                _ => false,
            };
            if !handled {
                result.push(a);
            }
        }
        result
    }

    /// The arguments of a `Buf` push/append flattened, with every element that
    /// is a Proxy (a `CArray[uint8]` slot, `UIntPosRef`) fetched, and every
    /// plain object (not a number, string or buffer) coerced through `.Int`.
    // Cost: O(k) plus one `.Int` call per object element, k = elements.
    pub(crate) fn coerce_buf_element_objects(
        &mut self,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut items = Self::flatten_buf_args(args.to_vec());
        for item in items.iter_mut() {
            if item.is_proxy_value() {
                *item = self.auto_fetch_proxy(item)?;
            } else if let ValueView::Instance { class_name, .. } = item.view()
                && !crate::runtime::utils::is_buf_or_blob_class(&class_name.resolve())
            {
                *item = self.call_method_with_values(item.clone(), "Int", vec![])?;
            }
        }
        Ok(items)
    }

    /// The `X::TypeCheck` of a `Str` pushed onto a `Buf`.
    // Cost: O(1).
    pub(crate) fn buf_element_type_error(got: &Value) -> RuntimeError {
        let msg = "Type check failed in assignment; expected Int but got Str".to_string();
        let mut ex_attrs = HashMap::new();
        ex_attrs.insert("message".to_string(), Value::str(msg.clone()));
        ex_attrs.insert("got".to_string(), got.clone());
        ex_attrs.insert("expected".to_string(), Value::str("Int".to_string()));
        let exception =
            Value::make_instance(crate::symbol::Symbol::intern("X::TypeCheck"), ex_attrs);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(exception));
        err
    }

    /// The `X::Cannot::Empty` of a `pop` or `shift` of an empty `Buf`.
    // Cost: O(1).
    pub(crate) fn buf_empty_error(method: &str) -> RuntimeError {
        let message = format!("Cannot {method} from an empty Buf");
        let mut ex_attrs = HashMap::new();
        ex_attrs.insert("action".to_string(), Value::str(method.to_string()));
        ex_attrs.insert("what".to_string(), Value::str("Buf".to_string()));
        ex_attrs.insert("message".to_string(), Value::str(message.clone()));
        let exception = Value::make_instance(
            crate::symbol::Symbol::intern("X::Cannot::Empty"),
            ex_attrs,
        );
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(exception));
        err
    }

    pub(crate) fn buf_mutate_method(
        &mut self,
        target_var: &str,
        target: Value,
        op: BufOp,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let Some(end) = op.growing_end() else {
            unreachable!("buf_mutate_method takes push/append/unshift/prepend")
        };
        let (class_name_sym, orig_id, attrs_cell) = if let ValueView::Instance {
            class_name,
            attributes,
            id,
            ..
        } = target.view()
        {
            // Blob is immutable. The rvalue path below and `buf_pop_shift_splice`
            // both refuse here; this path used to let a named `Blob` be pushed
            // to, which mutated it in place.
            let cn = class_name.as_str();
            if crate::runtime::utils::is_blob_like_class(cn) {
                return Err(RuntimeError::new(format!(
                    "Cannot modify immutable {} with {}",
                    cn,
                    op.name()
                )));
            }
            (class_name, id, attributes.clone())
        } else {
            return Err(RuntimeError::new("Not a Buf".to_string()));
        };

        // Validate and flatten args to int values
        // String args should throw X::TypeCheck
        if let Some(bad) = args.iter().find(|a| matches!(a.view(), ValueView::Str(_))) {
            return Err(Self::buf_element_type_error(bad));
        }
        let new_items: Vec<Value> = Self::flatten_buf_args(args);
        // Encode and append only the *new* elements. Rebuilding the whole
        // attribute map here (decode every existing byte to a boxed `Value`,
        // extend, re-encode) made filling a buffer quadratic — see #7680.
        extend_buf_elems(&attrs_cell, class_name_sym, &new_items, end);
        let updated = Value::instance_sharing_cell(&attrs_cell, class_name_sym, orig_id);
        // Every Buf mutator in this file re-seats the receiver binding THROUGH
        // a shared cell (`insert_through`), never over it. A `Buf` held by a
        // lexical that a closure captured lives in a `ContainerRef` cell that
        // the closure, its creator and every nested sub share. A plain `insert`
        // here replaced that cell with a bare value in the running closure's
        // own overlay, so a nested `my sub` that later reassigned the variable
        // wrote the cell while the overlay kept the pushed Buf -- and the
        // closure's exit rejoin then stored that stale overlay value back over
        // the nested sub's write (`$seq.push($b); reset()` in a bare block).
        self.env
            .insert_through(target_var.to_string(), updated.clone());
        Ok(updated)
    }

    /// Remove `count` elements at `offset` from `bytes` (Raku's `Buf.splice`
    /// argument rules), insert the replacement, and return the removed elements.
    /// Shared by the named-receiver path and the by-value row.
    // Cost: O(e + k), e = elements, k = replacement elements.
    pub(crate) fn splice_buf_bytes(bytes: &mut Vec<Value>, args: &[Value]) -> Vec<Value> {
    // .splice(offset?, count?, replacement*): remove `count` elements
    // at `offset` (defaults: offset 0, count = rest), insert the
    // replacement bytes, return a Buf of the removed elements. With no
    // args this removes everything (offset 0, count = len). A negative
    // offset/count counts from the end (Raku semantics).
    let len = bytes.len() as i64;
    let resolve = |v: &Value| -> i64 {
        match v.view() {
            ValueView::Int(i) => i,
            ValueView::Whatever => len,
            ValueView::Num(n) => n as i64,
            ValueView::Str(s) => s.parse::<i64>().unwrap_or(0),
            ValueView::Mixin(inner, _) => match inner.as_ref().view() {
                ValueView::Int(i) => i,
                _ => 0,
            },
            _ => 0,
        }
    };
    let offset = match args.first() {
        Some(v) => {
            let o = resolve(v);
            if o < 0 { (len + o).max(0) } else { o.min(len) }
        }
        None => 0,
    };
    let count = match args.get(1) {
        Some(v) => {
            let c = resolve(v);
            if c < 0 { (len - offset + c).max(0) } else { c }
        }
        None => len - offset,
    };
    let start = offset as usize;
    let end = ((offset + count).min(len).max(offset)) as usize;
    // Replacement bytes: flatten any remaining args (Buf/Blob bytes or
    // integer bytes).
    let mut replacement: Vec<Value> = Vec::new();
    for arg in args.iter().skip(2) {
        match arg.view() {
            ValueView::Instance { attributes, .. }
                if buf_elems(&attributes).is_some() =>
            {
                replacement.extend(buf_elems_or_empty(&attributes));
            }
            // A plain list/array of replacement values (`<3 2 1>`,
            // `(3, 2, 1)`): coerce each element to a byte, matching
            // the scalar arm — otherwise Str elements leak into the
            // Buf and render as 0.
            ValueView::Array(items, ..) => replacement
                .extend(items.iter().map(|it| Value::int(resolve(it) & 0xff))),
            _ => replacement.push(Value::int(resolve(arg) & 0xff)),
        }
    }
    bytes.splice(start..end, replacement).collect()
    }

    pub(crate) fn buf_pop_shift_splice(
        &mut self,
        target_var: &str,
        target: Value,
        op: BufOp,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (class_name_sym, mut bytes, orig_id, attrs_cell) = if let ValueView::Instance {
            class_name,
            attributes,
            id,
            ..
        } = target.view()
        {
            let cn = class_name.resolve();
            // Blob is immutable
            if crate::runtime::utils::is_blob_like_class(&cn) {
                return Err(RuntimeError::new(format!(
                    "Cannot modify immutable {} with {}",
                    cn,
                    op.name()
                )));
            }
            (
                class_name,
                buf_elems_or_empty(&attributes),
                id,
                attributes.clone(),
            )
        } else {
            return Err(RuntimeError::new("Not a Buf".to_string()));
        };

        match op {
            BufOp::Pop => {
                if bytes.is_empty() {
                    return Err(Self::buf_empty_error("pop"));
                }
                let popped = bytes.pop().unwrap();
                let updated = Value::write_back_sharing(
                    &attrs_cell,
                    class_name_sym,
                    buf_attrs(class_name_sym, bytes),
                    orig_id,
                );
                self.env.insert_through(target_var.to_string(), updated);
                Ok(popped)
            }
            BufOp::Shift => {
                if bytes.is_empty() {
                    return Err(Self::buf_empty_error("shift"));
                }
                let shifted = bytes.remove(0);
                let updated = Value::write_back_sharing(
                    &attrs_cell,
                    class_name_sym,
                    buf_attrs(class_name_sym, bytes),
                    orig_id,
                );
                self.env.insert_through(target_var.to_string(), updated);
                Ok(shifted)
            }
            BufOp::Splice => {
                let removed = Self::splice_buf_bytes(&mut bytes, &args);
                let updated = Value::write_back_sharing(
                    &attrs_cell,
                    class_name_sym,
                    buf_attrs(class_name_sym, bytes),
                    orig_id,
                );
                self.env.insert_through(target_var.to_string(), updated);
                Ok(make_buf(class_name_sym, removed))
            }
            BufOp::Push
            | BufOp::Append
            | BufOp::Unshift
            | BufOp::Prepend
            | BufOp::Reallocate => {
                unreachable!("buf_pop_shift_splice takes pop/shift/splice")
            }
        }
    }
}
