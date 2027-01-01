//! Pair construction and named argument container transport.

use super::*;

impl Interpreter {
    /// `OpCode::MakePair`: build a data-minted Pair (ADR-0021 I2), always the
    /// positional flavour — this is every fat-arrow compile except
    /// argument-position named-arg synthesis (`OpCode::MakeNamedArg`, below).
    // Cost: O(k + l), k = key work, l = by-name locals fallback, plus Proxy/Seq evaluation.
    pub(super) fn exec_make_pair_op(
        &mut self,
        code: &crate::opcode::CompiledCode,
    ) -> Result<(), RuntimeError> {
        let (left, right) = self.pop_pair_operands_capturing(code);
        // The key is a decontainerized `Mu $key` of `infix:<=>`, so a Proxy key
        // is FETCHed once here (`($proxy => 1).key`, `%h = $proxy => 1`).
        let left = self.pair_key_fetching_proxy(left)?;
        // A `gather` Seq key is read when the Pair lands in a hash or a string
        // (`%h = (gather { take "k" }) => 1` keys "k"); that read cannot pull
        // the deferred source itself, so it is pulled here, once.
        if let ValueView::Seq(body) = left.view() {
            let body = body.clone();
            self.pull_seq_body(&body)?;
        }
        self.stack.push(Value::value_pair(left, right));
        Ok(())
    }

    /// `OpCode::MakeNamedArg`: build a named-argument-flavour Pair (ADR-0021
    /// I2/I3). Emitted only where the call-site syntax genuinely intends a
    /// named argument (a literal `key => value` / `:key(value)` written
    /// directly in an argument list, or a Capture literal's named-lane
    /// element `\(:$a)`) — preserving the in-band named marker those sites
    /// need to reach the callee's binder.
    // Cost: O(k + l), k = key bytes for a strand or slice key (a flat one is shared), l = by-name locals fallback. Rakudo: O(1) -- see #9252.
    ///
    /// `lazy` (#19384): a `WrapVarRef`-tagged value stays in the Pair as it
    /// is, for the `CallMethodMut` site to resolve (`vm_lazy_named_args`).
    pub(super) fn exec_make_named_arg_op(
        &mut self,
        code: &crate::opcode::CompiledCode,
        readonly: bool,
        lazy: bool,
    ) {
        let (left, right) = if lazy && !readonly {
            let right = self.stack.pop().unwrap_or(Value::NIL);
            let left = self.stack.pop().unwrap_or(Value::NIL).deitemize_element();
            (left, right)
        } else {
            self.pop_pair_operands_capturing(code)
        };
        let right = if readonly {
            Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly_binding(
                    right.deref_container(),
                    crate::ast::ReadonlyKind::Alias,
                ),
            ))
        } else {
            right
        };
        // Preserve the original key type for `.key` to return the correct type.
        // Use ValuePair for non-string keys, Pair (the named flavour) for
        // string keys — the shape every named-arg key actually has.
        match left.view() {
            ValueView::Str(_) => self.stack.push(Value::pair_str_key(&left, right)),
            _ => {
                self.stack.push(Value::value_pair(left, right));
            }
        }
    }

    /// Shared operand pop for `MakePair`/`MakeNamedArg`: `key => $var` tags
    /// the RHS scalar variable with `WrapVarRef`, so capture its container.
    /// The Pair's value becomes a `ContainerRef` shared with `$var`, giving
    /// Raku's write-through semantics: `$pair.value = X` updates `$var`, and
    /// `$pair.value<k> = v` writes through to `$var`'s backing Array/Hash.
    /// (See S02:1704 / roast S02-types/pair.t.)
    // Cost: O(1) with a source slot; O(l) by-name fallback, l = frame locals.
    /// The value an element bind (`%h{k} := RHS`) stores for its RHS: the
    /// shared cell of a sigilless term's container (`%h{$k} := v` with
    /// `Mu \v` bound to the caller's `$c`, #21067), and the plain value of
    /// any other `VarRef`-tagged operand, whose source name the bind
    /// resolves itself.
    // Cost: O(1), plus O(l) for a term's cell capture, l = frame locals.
    pub(super) fn index_bind_source_value(
        &mut self,
        code: &crate::opcode::CompiledCode,
        value: Value,
    ) -> Value {
        if let ValueView::VarRef {
            name, value: inner, ..
        } = value.view()
            && crate::runtime::term_names::term_spelling(name.as_str()).is_some()
            && !inner.is_container_ref()
        {
            let inner = inner.clone();
            let slot_hint = value.varref_slot();
            return self.capture_rw_arg_cell(code, name.as_str(), inner, slot_hint);
        }
        crate::vm::vm_call_helpers::unwrap_var_ref_value(value)
    }

    /// The source variables of an element bind (`%h{k} := $v`), without the
    /// ones that stand for a value: a parameter `$v`, or `my $v := (1, 2)`.
    /// The element is bound to that value and refuses an assignment, as
    /// `%h{k} := 5` does; a cell shared with `$v` would rewrite `$v`.
    // Cost: O(s), s = number of sources.
    pub(super) fn writable_bind_sources(&self, sources: Value) -> Value {
        let ValueView::Array(names, ..) = sources.view() else {
            return sources;
        };
        let read_only = |source: &Value| {
            matches!(source.view(), ValueView::Str(name)
                if !name.starts_with(['@', '%', '&'])
                    && !name.contains('\0')
                    && self.name_is_readonly_binding(&name))
        };
        if !names.iter().any(read_only) {
            return sources;
        }
        Value::array(
            names
                .iter()
                .map(|source| {
                    if read_only(source) {
                        Value::str(String::new())
                    } else {
                        source.clone()
                    }
                })
                .collect(),
        )
    }

    /// Whether an element bind's source is an element (`@z[0] := $l[0]`) that
    /// has no container, as those of a List or a Map: the new element then
    /// stands for the value, as `@z[0] := 5` does.
    // Cost: O(|name|).
    pub(super) fn names_element_without_container(sources: &Value, value: &Value) -> bool {
        let ValueView::Array(names, ..) = sources.view() else {
            return false;
        };
        let held = crate::vm::vm_call_helpers::unwrap_var_ref_value(value.clone());
        names.len() == 1
            && names[0]
                .as_str()
                .is_some_and(|name| name.contains("\0idx\0"))
            && !held.names_container()
            && !matches!(
                held.view(),
                ValueView::Proxy { .. } | ValueView::Array(..) | ValueView::Hash(..)
            )
    }

    /// The operands of an element bind whose source `$v` or `&v` has no
    /// container yet while the name leads to that of ANOTHER variable, one
    /// that a parameter or an inner `my` hides (#25828). The source gets its
    /// container here, or stands for its value when it is read-only.
    // Cost: O(d), d = env depth, plus an identity check of the value.
    pub(super) fn own_bind_source(
        &mut self,
        code: &crate::opcode::CompiledCode,
        sources: Value,
        value: Value,
    ) -> (Value, Value) {
        let name = match sources.view() {
            ValueView::Array(names, ..) if names.len() == 1 => names[0].clone(),
            ValueView::Array(names, ..) if names.len() > 1 => {
                return (
                    self.own_code_sources(&names, &value).unwrap_or(sources),
                    value,
                );
            }
            _ => return (sources, value),
        };
        let Some(name) = name
            .as_str()
            .filter(|name| !name.is_empty() && !name.starts_with(['@', '%']))
            .filter(|name| !name.contains('\0'))
        else {
            return (sources, value);
        };
        let slot = value.varref_slot().map(|slot| slot as usize);
        let plain = crate::vm::vm_call_helpers::unwrap_var_ref_value(value.clone());
        if plain.names_container() || matches!(plain.view(), ValueView::Proxy { .. }) {
            return (sources, value);
        }
        let elsewhere = self.name_leads_elsewhere(name, slot, &plain);
        // Of two variables of one name the store would box the outer one.
        let one_of_two = || {
            slot.is_some_and(|slot| {
                code.local_slots_named(name).len() > 1
                    && self
                        .locals
                        .get(slot)
                        .is_some_and(|own| !own.names_container())
            })
        };
        if !elsewhere && !one_of_two() {
            return (sources, value);
        }
        let none = Value::array(vec![Value::str(String::new())]);
        if self.name_is_readonly_binding(name) {
            return (none, plain);
        }
        let slot = slot.or_else(|| self.slot_showing(code, name, &plain));
        let Some(slot) = slot else {
            return (sources, value);
        };
        let name = name.to_string();
        let cell = Value::container_ref(self.promote_bind_source_cell(&name, plain));
        self.locals[slot] = cell.clone();
        if !elsewhere {
            self.set_env_with_main_alias(&name, cell.clone());
        }
        (none, cell)
    }

    /// The sources `names` of a slice bind (`%h<a b> := (&f, &g)`) without the
    /// read-only `&f` whose name leads to another variable. `None` when all
    /// stay.
    // Cost: O(s * d), s = number of sources, d = env depth.
    fn own_code_sources(&self, names: &crate::value::ArrayData, value: &Value) -> Option<Value> {
        let hidden = |(i, name): (usize, &Value)| {
            let Some(name) = name.as_str().filter(|name| name.starts_with('&')) else {
                return false;
            };
            let ValueView::Array(values, ..) = value.view() else {
                return false;
            };
            values.get(i).is_some_and(|value| {
                self.name_is_readonly_binding(name) && self.name_leads_elsewhere(name, None, value)
            })
        };
        if !names.iter().enumerate().any(hidden) {
            return None;
        }
        Some(Value::array(
            names
                .iter()
                .enumerate()
                .map(|(i, name)| match hidden((i, name)) {
                    true => Value::str(String::new()),
                    false => name.clone(),
                })
                .collect(),
        ))
    }

    /// Whether the container that `name` leads to is not that of the variable
    /// in `slot` that was just read as `value`.
    // Cost: O(d), d = env depth, plus an identity check of the value.
    fn name_leads_elsewhere(&self, name: &str, slot: Option<usize>, value: &Value) -> bool {
        let Some(held) = self.env().get(name).filter(|held| held.is_container_ref()) else {
            return false;
        };
        if held.names_missing_element() {
            return false;
        }
        match slot.and_then(|slot| self.locals.get(slot)) {
            Some(own) => !own.names_container(),
            None => !crate::value::identity::values_identical(held, value),
        }
    }

    /// The local slot of a variable `name` that holds `value` itself, in no
    /// container.
    // Cost: O(s), s = slots of that name, plus an identity check for each.
    pub(crate) fn slot_showing(
        &self,
        code: &crate::opcode::CompiledCode,
        name: &str,
        value: &Value,
    ) -> Option<usize> {
        code.local_slots_named(name)
            .iter()
            .map(|&slot| slot as usize)
            .find(|&slot| {
                self.locals.get(slot).is_some_and(|held| {
                    !held.names_container() && crate::value::identity::values_identical(held, value)
                })
            })
    }

    fn pop_pair_operands_capturing(
        &mut self,
        code: &crate::opcode::CompiledCode,
    ) -> (Value, Value) {
        let mut right = self.stack.pop().unwrap();
        // Rakudo's `infix:<< => >>` binds the key as a plain `Mu $key` and the
        // value as `Mu alue`, so only the VALUE keeps a container: with
        // `my $s = $(1, 2)`, `($s => "x").key.raku` is `(1, 2)` and
        // `.key.VAR.^name` is `List`, not `Scalar`. mutsu handed the key
        // through whole, so an itemized key stayed itemized (`$(1, 2) => "x"`)
        // -- and a `List:D`-keyed object hash then saw a `Scalar`, not a
        // `List`. The value side is unchanged: `("k" => $t).value.raku` is
        // still `$(8, 9)` for an itemized `$t`, and the write-through capture
        // below still applies to it.
        let left = self.stack.pop().unwrap().deitemize_element();
        if let ValueView::VarRef {
            name: source_name,
            value: inner,
            ..
        } = right.view()
        {
            let source_name = source_name.as_str();
            let inner = inner.clone();
            let slot_hint = right.varref_slot();
            // `box_type_objects` is set: an UNINITIALIZED declared scalar
            // (`my Int $x`, which holds the bare type object `Int`) is still a
            // container, and raku aliases it — `my Int $x; my $p = ("k" => $x);
            // $p.value = 5` leaves `$x` at 5. Without boxing, the Pair captured
            // the bare type object, `$p.value = 5` had nothing to write
            // through to, and the write was faked by rebinding `$p`'s own env
            // entry: the Pair printed `k => 5` while `$x` stayed `Int`.
            //
            // The cell carries the variable's type and default, which a store
            // through `.value` obeys (#24605).
            right = self.capture_named_arg_cell(code, source_name, inner, slot_hint);
        }
        (left, right)
    }

    /// The shared cell a Pair or a named argument `:$name` holds, so an
    /// `is rw` / raw binding, a `|c` capture or a `*%h` slurpy writes through
    /// to the caller's variable.
    // Cost: O(1) with a source slot; O(l) by-name fallback, l = frame locals.
    pub(super) fn capture_named_arg_cell(
        &mut self,
        code: &crate::opcode::CompiledCode,
        source_name: &str,
        inner: Value,
        slot_hint: Option<u32>,
    ) -> Value {
        let cell = self.capture_rw_arg_cell(code, source_name, inner, slot_hint);
        self.register_slot_cell_constraint(code, slot_hint, &cell, source_name);
        cell
    }
}
