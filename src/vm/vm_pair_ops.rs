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
        let (left, right) = self.pop_pair_operands_capturing(code, false);
        // The key is a decontainerized `Mu $key` of `infix:<=>`, so a Proxy key
        // is FETCHed once here (`($proxy => 1).key`, `%h = $proxy => 1`).
        let left = self.pair_key_fetching_proxy(left)?;
        // A `gather` Seq key is read when the Pair lands in a hash or a string
        // (`%h = (gather { take "k" }) => 1` keys "k"); that read cannot pull
        // the deferred source itself, so it is pulled here, once.
        if let ValueView::Seq(body) = left.view() {
            let body = body.clone();
            self.reify_seq_body(&body)?;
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
            self.pop_pair_operands_capturing(code, true)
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
    /// ones that are read-only aliases: a parameter `$v` stands for the value
    /// it was given, so the element is bound to that value and refuses an
    /// assignment, as `%h{k} := 5` does.
    // Cost: O(s), s = number of sources.
    pub(super) fn writable_bind_sources(&self, sources: Value) -> Value {
        let ValueView::Array(names, ..) = sources.view() else {
            return sources;
        };
        let read_only = |source: &Value| {
            matches!(source.view(), ValueView::Str(name)
                if !name.starts_with(['@', '%', '&'])
                    && self.lexicals.readonly_kind_sym(crate::symbol::Symbol::intern(&name))
                        == Some(crate::ast::ReadonlyKind::Alias))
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

    fn pop_pair_operands_capturing(
        &mut self,
        code: &crate::opcode::CompiledCode,
        named: bool,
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
            right = if named {
                self.capture_named_arg_cell(code, source_name, inner, slot_hint)
            } else {
                self.capture_rw_arg_cell(code, source_name, inner, slot_hint)
            };
        }
        (left, right)
    }

    /// The shared cell a named argument `:$name` hands its callee, so an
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
