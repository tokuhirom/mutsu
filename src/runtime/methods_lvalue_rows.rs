//! The stores of the lvalue rows (`method_table::lvalue`, ADR-11276 §9.239):
//! what `$obj.method = $value` does for a built-in `rw` method. Each returns
//! `None` for a receiver it does not cover, so the assignment goes on down the
//! MRO and then down the rest of the lvalue path.

use super::*;
use crate::builtins::method_table::LvalueCall;

type Answer = Option<Result<Value, RuntimeError>>;

impl Interpreter {
    /// `Failure.handled = value`: set the handled state in the global registry.
    // Cost: O(1).
    pub(crate) fn lvalue_failure_handled(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance { class_name, id, .. } = call.target.view() else {
            return None;
        };
        if !call.args.is_empty() || !crate::value::failure_class::is_failure_class(class_name) {
            return None;
        }
        let handled = call.value.truthy();
        crate::value::set_failure_handled(id, handled);
        Some(Ok(Value::truth(handled)))
    }

    /// `IO::Handle.out-buffer = size`: the method's own setter form.
    // Cost: as `IO::Handle.out-buffer($size)`.
    pub(crate) fn lvalue_handle_out_buffer(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance { class_name, .. } = call.target.view() else {
            return None;
        };
        if class_name != crate::sym!("IO::Handle") || !call.args.is_empty() {
            return None;
        }
        Some(
            self.call_method_with_values(call.target.clone(), "out-buffer", vec![call.value.clone()])
                .map(|_| call.value.clone()),
        )
    }

    /// `nl-in = $sep` (or a list of separators) on an open `IO::Handle` or
    /// `IO::Socket::INET`: the handle's line separators; on a user subclass of
    /// `IO::Handle` with no OS handle, the instance attribute.
    // Cost: O(s), s = total length of the separators.
    pub(crate) fn lvalue_handle_nl_in(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = call.target.view()
        else {
            return None;
        };
        if (class_name == crate::sym!("IO::Socket::INET")
            || class_name == crate::sym!("IO::Handle"))
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get(crate::sym!("handle")).map(Value::view)
        {
            let id = handle_id as usize;
            let new_seps = super::handle_io::normalize_line_separators(
                super::handle_io::parse_nl_in_value(call.value),
            );
            self.io.io_handles()
                .with_mut(id, |state| {
                    state.line_separators = new_seps;
                    state.given_nl_in = Some(call.value.deref_container().item());
                });
            return Some(Ok(call.value.clone()));
        }
        self.types.lvalue_user_handle_attr(call, "nl-in")
    }

    /// `nl-out = $str` on an open `IO::Handle`: the handle's line ending; on a
    /// user subclass with no OS handle, the instance attribute.
    // Cost: O(n), n = chars of the line ending.
    pub(crate) fn lvalue_handle_nl_out(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = call.target.view()
        else {
            return None;
        };
        if (class_name == crate::sym!("IO::Socket::INET")
            || class_name == crate::sym!("IO::Handle"))
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get(crate::sym!("handle")).map(Value::view)
        {
            let id = handle_id as usize;
            let new_nl_out = call.value.to_string_value();
            self.io.io_handles()
                .with_mut(id, |state| state.nl_out = new_nl_out);
            return Some(Ok(call.value.clone()));
        }
        self.types.lvalue_user_handle_attr(call, "nl-out")
    }

    /// `encoding = $enc` on a user subclass of `IO::Handle` with no OS handle:
    /// the instance attribute the user I/O path reads.
    // Cost: O(1).
    pub(crate) fn lvalue_handle_encoding(&mut self, call: &LvalueCall<'_>) -> Answer {
        self.types.lvalue_user_handle_attr(call, "encoding")
    }


    /// `chomp = $bool` on an open `IO::Handle`: the handle's line chomping,
    /// mirrored into the instance attribute so `.open` inherits it. On a
    /// pure-Raku subclass (`class Text::IO::String is IO::Handle`) with no
    /// native handle, the inherited `$.chomp is rw` attribute itself, which the
    /// reader in `methods_call_dispatch` answers from (default True).
    // Cost: O(a) to rewrite the instance's attributes, a = attributes.
    pub(crate) fn lvalue_handle_chomp(&mut self, call: &LvalueCall<'_>) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            id: inst_id,
        } = call.target.view()
        else {
            return None;
        };
        if class_name == crate::sym!("IO::Handle")
            && let Some(ValueView::Int(handle_id)) =
                attributes.as_map().get(crate::sym!("handle")).map(Value::view)
        {
            let hid = handle_id as usize;
            let new_chomp = call.value.truthy();
            self.io.io_handles()
                .with_mut(hid, |state| state.line_chomp = new_chomp);
            let mut new_attrs = attributes.to_map();
            new_attrs.insert("chomp".to_string(), Value::truth(new_chomp));
            attributes.commit_attrs(new_attrs);
            if let Some(var_name) = call.target_var {
                self.env.insert_through(
                    var_name.to_string(),
                    Value::instance_sharing_cell(&attributes, class_name, inst_id).with_itemization_of(call.target),
                );
            }
            return Some(Ok(call.value.clone()));
        }
        let cn = class_name.resolve();
        if !call.args.is_empty()
            || self.types.class_has_user_method(&cn, "chomp")
            || !self
                .types.class_mro(&cn)
                .iter()
                .any(|c| *c == crate::sym!("IO::Handle"))
        {
            return None;
        }
        let mut new_attrs = attributes.to_map();
        new_attrs.insert("chomp".to_string(), call.value.clone());
        attributes.commit_attrs(new_attrs);
        if let Some(var_name) = call.target_var {
            self.env.insert_through(
                var_name.to_string(),
                Value::instance_sharing_cell(&attributes, class_name, inst_id).with_itemization_of(call.target),
            );
        }
        Some(Ok(call.value.clone()))
    }

    /// `@a.first(matcher) = $v`: re-run the match and write the element it
    /// finds. No match leaves `Nil`, which is immutable (`X::Assignment::RO`).
    // Cost: O(n) to find the element, n = elements, plus the matcher's calls.
    pub(crate) fn lvalue_first(&mut self, call: &LvalueCall<'_>) -> Answer {
        if call.args.iter().any(|arg| matches!(arg.view(), ValueView::Pair(..))) {
            return self.lvalue_first_with_adverbs(call);
        }
        if is_lazy_tailed_array(call.target) {
            return Some(self.lvalue_first_lazy(call));
        }
        let ValueView::Array(items, kind) = call.target.view() else {
            return None;
        };
        let func = call.args.first().cloned();
        Some((|| {
            let Some((idx, _)) =
                self.find_first_match_over_items(func, &items.to_vec(), false)?
            else {
                return Err(RuntimeError::assignment_ro_value(Value::NIL));
            };
            self.store_list_slot(call, kind, idx, &items[idx])
        })())
    }

    /// `@a.first(matcher, :end) = $v`: the call answers a container only
    /// without an adverb that changes the answer. A `:k`/`:kv`/`:p` answer and
    /// what `:end` matched are values, which refuse the store (#24002).
    // Cost: as `.first` with those arguments.
    fn lvalue_first_with_adverbs(&mut self, call: &LvalueCall<'_>) -> Answer {
        if !matches!(call.target.view(), ValueView::Array(..)) {
            return None;
        }
        let from_end = call.args.iter().any(|arg| {
            matches!(arg.view(), ValueView::Pair(key, value) if key == "end" && value.truthy())
        });
        let answer = match self.call_method_with_values(
            call.target.clone(),
            "first",
            call.args.to_vec(),
        ) {
            Ok(answer) => answer,
            Err(err) => return Some(Err(err)),
        };
        if let Some(stored) = self.assign_lvalue_container(&answer, call.value.clone()) {
            return Some(stored);
        }
        // An Array or a Hash is a container itself: `([1], 2).head = 5`.
        if matches!(answer.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            let list = answer.clone().into_descalarized();
            if let Some(stored) = self
                .store_into_aggregate_lvalue(&list, call.value.clone())
                .transpose()
            {
                return Some(stored);
            }
        }
        // What `:end` matched is a readonly copy, not a bare value.
        if from_end && !answer.is_nil() && !matches!(answer.view(), ValueView::Pair(..)) {
            return Some(Err(RuntimeError::new(
                "Cannot assign to a readonly variable or a value",
            )));
        }
        Some(Err(self.assignment_ro_error_for(answer)))
    }

    /// `@a.head = $v`: the first element.
    // Cost: O(1) in place, O(n) when the array is rebuilt, n = elements.
    pub(crate) fn lvalue_head(&mut self, call: &LvalueCall<'_>) -> Answer {
        // A lazy Array's head is its first element once reified (#21183).
        if is_lazy_tailed_array(call.target)
            && let Err(err) = self.reify_array_to(call.target, 1)
        {
            return Some(Err(err));
        }
        // `@a.lazy.head = 5`: the lazy list hands on the element's container.
        if call.args.is_empty() && matches!(call.target.view(), ValueView::LazyList(_)) {
            return match self.lazy_list_element_cell(call.target, &Value::int(0)) {
                Ok(element) => self.assign_lvalue_container(&element?, call.value.clone()),
                Err(err) => Some(Err(err)),
            };
        }
        self.lvalue_end_slot(call, |_| 0)
    }

    /// `@a.tail = $v`: the last element.
    // Cost: as [`Self::lvalue_head`].
    pub(crate) fn lvalue_tail(&mut self, call: &LvalueCall<'_>) -> Answer {
        // A lazy Array has no end to write (rakudo: `Cannot tail a lazy list`).
        if is_lazy_tailed_array(call.target) {
            return Some(Err(RuntimeError::cannot_lazy_action("tail")));
        }
        self.lvalue_end_slot(call, |len| len - 1)
    }

    // Cost: as [`Self::lvalue_head`].
    fn lvalue_end_slot(&mut self, call: &LvalueCall<'_>, index: fn(usize) -> usize) -> Answer {
        let ValueView::Array(items, kind) = call.target.view() else {
            return None;
        };
        if !call.args.is_empty() || items.is_empty() {
            return None;
        }
        let idx = index(items.len());
        Some(self.store_list_slot(call, kind, idx, &items[idx]))
    }

    /// Assign the call's value to element `idx` (now `slot`) of its receiver, as `@a[idx] =`
    /// does: checked against the element type, `Nil` giving the default.
    // Cost: as [`Self::lvalue_head`], plus the type check; O(m) for a List's Array or
    // Hash, m = elements assigned.
    fn store_list_slot(
        &mut self,
        call: &LvalueCall<'_>,
        kind: crate::value::ArrayKind,
        idx: usize,
        slot: &Value,
    ) -> Result<Value, RuntimeError> {
        // A Proxy in a List, or bound to an Array's element, is the container.
        if (slot.is_proxy_value() || slot.deref_container().is_proxy_value())
            && let Some(stored) = self.assign_lvalue_container(slot, call.value.clone())
        {
            return stored;
        }
        if let Err(refused) = check_list_slot_writable(kind, slot) {
            // An Array or a Hash in a List is a container itself.
            let list = slot.clone().into_descalarized();
            return match list.view() {
                ValueView::Array(..) | ValueView::Hash(..) => self
                    .store_into_aggregate_lvalue(&list, call.value.clone())?
                    .ok_or(refused),
                _ => Err(refused),
            };
        }
        // A native array takes the value in its own representation.
        let native = call
            .target
            .with_array_inplace(|data, _| data.value_type.clone())
            .flatten()
            .filter(|ty| crate::runtime::native_types::is_native_array_element_type(ty));
        if let Some(ty) = native {
            let value = super::native_elements::plain_native_element(&ty, call.value.clone())?;
            self.write_array_slot_lvalue(call.target_var, call.target, kind, idx, value.clone());
            return Ok(value);
        }
        let declares = |data: &crate::value::ArrayData| {
            data.default.is_some() || data.value_type.is_some()
        };
        if (call.value.is_nil()
            || call.target.with_array_inplace(|data, _| declares(data)).unwrap_or(false))
            && crate::runtime::methods_mut_method_lvalue::array_kind_is_mutable(kind)
            && let Some(element) = call.target.array_slot_ref(idx, true)
            && let Some(stored) = self.assign_lvalue_container(&element, call.value.clone())
        {
            return stored;
        }
        self.write_array_slot_lvalue(call.target_var, call.target, kind, idx, call.value.clone());
        Ok(call.value.clone())
    }


    /// [`Self::lvalue_first`] on a lazy Array: reify one element at a time
    /// until the matcher accepts one, then write it in the live array, as
    /// `@l[i] = $v` does (#21183). No match ever is the infinite search
    /// rakudo runs too.
    // Cost: O(k) elements reified and tested, k = the match's index.
    fn lvalue_first_lazy(&mut self, call: &LvalueCall<'_>) -> Result<Value, RuntimeError> {
        let func = call.args.first().cloned();
        let mut idx = 0;
        loop {
            self.reify_array_to(call.target, idx + 1)?;
            let ValueView::Array(items, kind) = call.target.view() else {
                return Err(RuntimeError::assignment_ro_value(Value::NIL));
            };
            let Some(item) = items.get(idx).cloned() else {
                return Err(RuntimeError::assignment_ro_value(Value::NIL));
            };
            if self
                .find_first_match_over_items(func.clone(), std::slice::from_ref(&item), false)?
                .is_some()
            {
                return self.store_list_slot(call, kind, idx, &item);
            }
            idx += 1;
        }
    }


    /// `$s.substr-rw(...) = $v`.
    // Cost: as `assign_substr_rw`.
    pub(crate) fn lvalue_substr_rw(&mut self, call: &LvalueCall<'_>) -> Answer {
        Some(self.assign_substr_rw(
            call.target_var,
            call.target.clone(),
            call.args.to_vec(),
            call.value.clone(),
        ))
    }

    /// `$buf.subbuf-rw(...) = $v`.
    // Cost: as `assign_subbuf_rw`.
    pub(crate) fn lvalue_subbuf_rw(&mut self, call: &LvalueCall<'_>) -> Answer {
        Some(self.assign_subbuf_rw(
            call.target_var,
            call.target.clone(),
            call.args.to_vec(),
            call.value.clone(),
        ))
    }
}

/// Whether `target` is an `Array` with a not-yet-reified lazy tail
/// (`my @l = 1..*`).
// Cost: O(1).
fn is_lazy_tailed_array(target: &Value) -> bool {
    target
        .with_array_inplace(|data, _| data.is_lazy() && !data.lazy_tail_done())
        .unwrap_or(false)
}

/// An element of an immutable `List` is writable only when it is a
/// container (`(1, my $x)`); a bare value refuses the store, as rakudo's
/// `Cannot modify an immutable Int (1)`. An `Array` element always is one.
// Cost: O(1), plus the refused value's gist.
fn check_list_slot_writable(
    kind: crate::value::ArrayKind,
    slot: &Value,
) -> Result<(), RuntimeError> {
    if crate::runtime::methods_mut_method_lvalue::array_kind_is_mutable(kind) || matches!(slot.view(), ValueView::ContainerRef(_)) {
        Ok(())
    } else {
        Err(RuntimeError::assignment_ro_value(slot.clone()))
    }
}

impl crate::runtime::type_state::TypeState {
    /// `nl-in`/`nl-out`/`encoding` of a USER SUBCLASS of `IO::Handle` that
    /// overrides `READ`/`WRITE`/`EOF` and has no OS handle: store the value in
    /// the instance attribute through the shared cell, so the user I/O path
    /// (`.lines`/`.get`, the output path) sees it. See
    /// `try_user_io_handle_method`.
    // Cost: O(d) for the MRO check, d = MRO depth.
    fn lvalue_user_handle_attr(&mut self, call: &LvalueCall<'_>, method: &str) -> Answer {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = call.target.view()
        else {
            return None;
        };
        let cn = class_name.resolve();
        if attributes.as_map().get(crate::sym!("handle")).is_some()
            || !self
                .class_mro(&cn)
                .iter()
                .any(|c| *c == crate::sym!("IO::Handle"))
        {
            return None;
        }
        attributes.insert(method.to_string(), call.value.clone());
        Some(Ok(call.value.clone()))
    }
}
