use super::*;
use crate::value::value_buf::{
    BufEnd, buf_elems_or_empty, buf_len_or_zero, extend_buf_elems, has_buf_elems, make_buf,
    pop_buf_elem, resize_buf, shift_buf_elem, splice_buf_elems,
};

impl Interpreter {
    /// The value `substr-rw` takes its window from, held by `container` (or
    /// given bare). Rakudo's method first stores the text of a value that is no
    /// string back (`$container = self.Str`), so a container whose type refuses
    /// a `Str` stops the call here. A receiver without the method is refused.
    // Cost: O(n), n = chars of the value's text; O(1) for a string.
    pub(crate) fn settle_substr_rw_container(
        &mut self,
        container: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let held = container.deref_container();
        if held.is_proxy_value() {
            return Ok(held);
        }
        if let Some(refused) = self.substr_rw_refuses_receiver(&held, args) {
            return Err(refused);
        }
        if matches!(held.view(), ValueView::Str(_) | ValueView::Mixin(..)) {
            return Ok(held);
        }
        let text = Value::str(held.to_string_value());
        if container.is_container_ref()
            && let Some(stored) = self.assign_lvalue_container(container, text.clone())
        {
            stored?;
        }
        Ok(text)
    }

    /// The error of `substr-rw` on a value that has no such method (no `Cool`)
    /// or on a type object, which no candidate takes.
    // Cost: O(1) for a string; otherwise a type check of the value.
    fn substr_rw_refuses_receiver(&mut self, held: &Value, args: &[Value]) -> Option<RuntimeError> {
        if matches!(held.view(), ValueView::Str(_)) {
            return None;
        }
        if let Some(Err(refused)) = self.cool_type_object_string_method(held, "substr-rw", args) {
            return Some(refused);
        }
        let has_method =
            !matches!(held.view(), ValueView::Package(_)) && self.type_matches_value("Cool", held);
        (!has_method).then(|| {
            crate::runtime::methods_signature_errors::method_not_found_for_value("substr-rw", held)
        })
    }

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
        let target = self.settle_substr_rw_container(&target, &method_args)?;
        // A literal, or what a routine or a method returned.
        if container.is_none() && target_var.is_none_or(|var| var.starts_with(['@', '%', '&'])) {
            return Err(RuntimeError::requires_writeable_container("substr-rw"));
        }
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
        let method_args = self.substr_rw_positions(&Value::str(String::new()), method_args)?;

        // A read of `substr` returns a Failure for a start beyond either end,
        // but an lvalue assignment must throw X::OutOfRange. Clamping here
        // would turn `substr-rw($s, 7) = "gap"` into an append, which is not
        // the lvalue contract used by P5substr's Proxy STORE.
        if let Some(first_arg) = method_args.first()
            && self.substr_extract_range(first_arg, str_len)?.is_none()
        {
            let start_raw = self.substr_resolve_position(first_arg, str_len)?;
            if start_raw > str_len as i64 || start_raw < 0 {
                return Err(super::methods_string_substr::substr_start_out_of_range(
                    start_raw, str_len,
                ));
            }
        }

        // Resolve start and end using the same logic as dispatch_substr
        let (start, end) = self.resolve_substr_rw_range(&method_args, str_len)?;

        let replacement = self.stringify_value(value.deref_container())?;

        // Build new string: prefix + replacement + suffix
        let prefix: String = chars[..start].concat();
        let suffix: String = chars[end..].concat();
        let new_str = format!("{}{}{}", prefix, replacement, suffix);

        // A `but`-mixed Str keeps its mixin: the splice rewrites the string,
        // not the roles the value does (`"abc" but R` stays `Str+{R}`).
        let result = match target.view() {
            // An allomorph's string half is what the splice replaced.
            ValueView::Mixin(inner, mixins)
                if crate::value::types::allomorph_type_name(inner, mixins).is_some() =>
            {
                Value::str(new_str)
            }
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
            && !method_args
                .get(1)
                .is_some_and(super::methods_string_substr::is_length)
            && let Some((range_start, range_end)) = self.substr_extract_range(first_arg, str_len)?
        {
            if range_start < 0 || range_start as usize > str_len {
                return Err(super::methods_string_substr::substr_start_out_of_range(
                    range_start,
                    str_len,
                ));
            }
            let start = range_start as usize;
            return match range_end.saturating_sub(range_start) {
                -1 => Ok((start, str_len)),
                chars if chars < 0 => {
                    Err(super::methods_string_substr::substr_length_out_of_range(chars))
                }
                _ => Ok((start, (range_end as usize).min(str_len))),
            };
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
        let value = value.deref_container().descalarize().clone();
        let new_bytes = match value.view() {
            ValueView::Instance { attributes, .. }
                if crate::value::value_buf::has_buf_elems(&attributes) =>
            {
                buf_elems_or_empty(&attributes)
            }
            _ => return Err(self.typecheck_binding_parameter_failure("$new", "Blob", &value)),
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

        // The method keeps `self.subbuf($from, $elems)` in a `Blob` variable,
        // which refuses the Failure of a window outside the buffer.
        if let ValueView::Instance { attributes, .. } = target.view()
            && let Some(elems) = crate::value::value_buf::buf_len(&attributes)
        {
            let from = method_args.first().map_or(0, crate::runtime::to_int);
            let is_outside = usize::try_from(from).map_or(true, |from| from > elems);
            if is_outside {
                let window =
                    self.call_method_with_values(target.clone(), "subbuf", method_args.clone())?;
                if crate::value::failure_class::is_failure_value(&window) {
                    return Err(self.type_check_assignment_failure("$subbuf", "Blob", &window));
                }
            }
        }

        // The `[from, from+len)` window `new_bytes` goes over. Shared by the
        // in-place and the rebuild path below, so the two cannot drift.
        //
        // With no explicit length (or a `*` Whatever), `subbuf-rw($from)` spans
        // from `$from` to the end of the buffer — replacing the whole tail, not
        // inserting at `$from`.
        let window = |elems: usize| {
            let from = (method_args
                .first()
                .map(crate::runtime::to_int)
                .unwrap_or(0)
                .max(0) as usize)
                .min(elems);
            let len = match method_args.get(1) {
                Some(v) if matches!(v.view(), ValueView::Whatever) => elems - from,
                Some(v) => crate::runtime::to_int(v).max(0) as usize,
                None => elems - from,
            };
            from..from.saturating_add(len).min(elems)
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
            let over = window(buf_len_or_zero(&attributes));
            if splice_buf_elems(&attributes, over.start, over.end, &new_bytes).is_some() {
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
            items.splice(window(items.len()), new_bytes);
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
        items.splice(window(items.len()), new_bytes);
        let new_buf = make_buf(crate::sym!("Buf"), items);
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
        let (class_name_sym, orig_id, attrs_cell) = if let ValueView::Instance {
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
            (class_name, id, attributes.clone())
        } else {
            return Err(RuntimeError::new("Not a Buf".to_string()));
        };
        let new_size = match args.first() {
            Some(v) => super::to_int(v) as usize,
            None => 0,
        };
        Self::resize_buf_storage(&attrs_cell, class_name_sym, new_size)?;
        let updated = Value::instance_sharing_cell(&attrs_cell, class_name_sym, orig_id);
        self.env
            .insert_through(target_var.to_string(), updated.clone());
        Ok(updated)
    }

    /// Make the buffer in `attrs` `elems` elements long. An absurd size
    /// (`$b.reallocate(1e15)`) is a catchable error, not an abort.
    // Cost: O(g) amortized, g = elements added.
    pub(crate) fn resize_buf_storage(
        attrs: &crate::value::InstanceAttrs,
        class: Symbol,
        elems: usize,
    ) -> Result<(), RuntimeError> {
        if !has_buf_elems(attrs) {
            extend_buf_elems(attrs, class, &[], BufEnd::Back);
        }
        match resize_buf(attrs, elems) {
            Some(false) => Err(crate::vm::autoviv_alloc_error(elems)),
            _ => Ok(()),
        }
    }

    /// The `X::Cannot::Empty` of a `pop` or `shift` of an empty `Buf`.
    // Cost: O(1).
    pub(crate) fn buf_empty_failure(method: &str) -> Value {
        let message = format!("Cannot {method} from an empty Buf");
        let mut ex_attrs = HashMap::new();
        ex_attrs.insert("action".to_string(), Value::str(method.to_string()));
        ex_attrs.insert("what".to_string(), Value::str("Buf".to_string()));
        ex_attrs.insert("message".to_string(), Value::str(message.clone()));
        let exception = Value::make_instance(
            crate::sym!("X::Cannot::Empty"),
            ex_attrs,
        );
        crate::value::failure_class::new_failure(HashMap::from([(
            "exception".to_string(),
            exception,
        )]))
    }

    /// The elements the growing mutator `op` adds to the buffer in `attrs`. On
    /// a refusal the buffer keeps what was stored before it, as in rakudo.
    // Cost: O(k), k = elements added.
    pub(crate) fn buf_growth(
        &mut self,
        attrs: &crate::value::InstanceAttrs,
        class: Symbol,
        op: BufOp,
        end: BufEnd,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        self.buf_added_elements(class.as_str(), op.fill(), args)
            .map_err(|refused| {
                extend_buf_elems(attrs, class, &refused.stored, end);
                refused.error
            })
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

        let new_items = self.buf_growth(&attrs_cell, class_name_sym, op, end, &args)?;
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

    /// `Buf.splice` on the buffer `target`, whose storage is `attrs`: remove
    /// `$size` elements at `$offset`, put the elements of the third argument
    /// there, and answer the removed ones.
    // Cost: O(t + r + k), t = elements after the removed ones, r = removed
    // elements, k = replacement elements.
    pub(crate) fn splice_buf_storage(
        &mut self,
        target: &Value,
        class: Symbol,
        attrs: &crate::value::InstanceAttrs,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        if !has_buf_elems(attrs) {
            extend_buf_elems(attrs, class, &[], BufEnd::Back);
        }
        let held = buf_len_or_zero(attrs);
        let args: Vec<Value> = args.iter().map(Value::deref_container).collect();
        let Some(offset) = args.first() else {
            return Ok(splice_buf_elems(attrs, 0, held, &[]).unwrap_or_default());
        };
        let offset = offset.descalarize();
        let replacement = args.get(2).map(Value::descalarize);
        let no_offset = !super::buf_elements::is_int(offset) || super::buf_elements::is_type_object(offset);
        // `Any:U` and a third argument too many bind to no candidate.
        if no_offset
            || args.len() > 3
            || replacement.is_some_and(super::buf_elements::is_type_object)
        {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                target, "splice", &args,
            ));
        }
        let len = held as i64;
        let start = super::to_int(offset);
        let size = match args.get(1).map(Value::descalarize) {
            None => len - start,
            Some(size) if matches!(size.view(), ValueView::Whatever) => len - start,
            Some(size) if super::buf_elements::is_int(size) => super::to_int(size),
            Some(size) => {
                let size = self.call_method_with_values(size.clone(), "Int", vec![])?;
                super::to_int(&size)
            }
        };
        let out_of_range = crate::builtins::method_table::scalars::blob_read::subbuf_out_of_range;
        if size < 0 {
            return Err(out_of_range("Len element to subbuf", size, held));
        }
        if !(0..=len).contains(&start) {
            return Err(out_of_range("\"From argument to subbuf", start, held));
        }
        let new_items = match replacement {
            Some(replacement) => self.buf_spliced_elements(class.as_str(), replacement)?,
            None => Vec::new(),
        };
        let end = start.saturating_add(size).min(len);
        Ok(splice_buf_elems(attrs, start as usize, end as usize, &new_items).unwrap_or_default())
    }

    /// What `Buf.splice` answers: a range outside the buffer is a `Failure`,
    /// not an exception.
    // Cost: O(1).
    pub(crate) fn removed_or_failure(
        &mut self,
        removed: Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        removed.or_else(|err| {
            if crate::builtins::method_table::scalars::blob_read::is_out_of_range(&err) {
                return Ok(self.fail_error_to_failure_value(&err));
            }
            Err(err)
        })
    }

    pub(crate) fn buf_pop_shift_splice(
        &mut self,
        target_var: &str,
        target: Value,
        op: BufOp,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (class_name_sym, orig_id, attrs_cell) = if let ValueView::Instance {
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
            (class_name, id, attributes.clone())
        } else {
            return Err(RuntimeError::new("Not a Buf".to_string()));
        };

        // The storage is edited in place; the binding is re-seated for the
        // reasons `buf_mutate_method` gives.
        let result = match op {
            BufOp::Pop => match pop_buf_elem(&attrs_cell).flatten() {
                Some(popped) => popped,
                None => Self::buf_empty_failure("pop"),
            },
            BufOp::Shift => match shift_buf_elem(&attrs_cell).flatten() {
                Some(shifted) => shifted,
                None => Self::buf_empty_failure("shift"),
            },
            BufOp::Splice => {
                let removed = self.splice_buf_storage(&target, class_name_sym, &attrs_cell, &args);
                self.removed_or_failure(removed.map(|removed| make_buf(class_name_sym, removed)))?
            }
            BufOp::Push
            | BufOp::Append
            | BufOp::Unshift
            | BufOp::Prepend
            | BufOp::Reallocate => {
                unreachable!("buf_pop_shift_splice takes pop/shift/splice")
            }
        };
        let updated = Value::instance_sharing_cell(&attrs_cell, class_name_sym, orig_id);
        self.env.insert_through(target_var.to_string(), updated);
        Ok(result)
    }
}
