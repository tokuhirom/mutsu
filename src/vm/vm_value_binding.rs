use super::*;

impl Interpreter {
    /// True when a `$`-sigil `:=` bind SOURCE has no assignable container
    /// behind it, so a later `$x = v` through the bound name is rakudo's
    /// X::AdHoc "Cannot assign to an immutable value".
    ///
    /// An actual Scalar, Proxy or deferred entry keeps its assignable home.
    /// Every other scalar value binds as the value itself, including code,
    /// buffers and objects with mutable attributes. Whole aggregate containers
    /// and type objects have their separate declaration/error rules below.
    // Cost: O(1).
    pub(super) fn bind_source_has_no_container(v: &Value) -> bool {
        match v.view() {
            ValueView::ContainerRef(_)
            | ValueView::ContainerView(_)
            | ValueView::Scalar(_)
            | ValueView::Proxy { .. }
            | ValueView::HashEntryRef { .. }
            | ValueView::VarRef { .. } => false,
            ValueView::Array(_, kind) => kind.is_immutable_list(),
            // These have declaration-only aggregate rules or the separate
            // type-object error kind below, rather than a Scalar container.
            ValueView::Hash(_)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Package(_) => false,
            _ => true,
        }
    }

    /// True when a `$`-sigil `:=` bind SOURCE is a container that is not a
    /// **Scalar** container, so a later whole-value `$x = v` through the bound
    /// name is rakudo's X::AdHoc "Cannot assign to an immutable value".
    ///
    /// rakudo's rule is sharper than "immutable": `$x = v` needs `$x` bound to a
    /// Scalar, and no other container qualifies — a real `Array`, a `Hash`, a
    /// `Map` and a `Pair` all refuse it, though each is mutable through its own
    /// interface. `my $x := @a; $x = 5` is a hard error there and used to
    /// overwrite `@a` here.
    ///
    /// Separate from [`Self::bind_source_has_no_container`] because the two say
    /// different things and are gated differently. That one is about
    /// immutability and applies to any `:=`; this one is about *which kind of
    /// container the name owns*, and its caller restricts it to a DECLARATION —
    /// a parameter bind reaches the same store, and an `is raw` / `\x`
    /// parameter bound to an array must stay assignable.
    ///
    /// The aliasing these binds exist for is untouched: only the whole-value
    /// `=` is refused, so `$x.push(9)`, `$x<k> = 2` and `$x[0]` keep working.
    /// True when a `$`-sigil `:=` bind SOURCE is an itemized aggregate
    /// (`$(%h)`, `$(@a)`, `(1, 2).item`): the value sits in a `Scalar`, so the
    /// name binds that Scalar -- `.VAR.^name` is `Scalar` and `=:=` sees a
    /// container -- but the Scalar is readonly, and an assignment is rakudo's
    /// "Cannot assign to a readonly variable or a value" (#11129).
    // Cost: O(1).
    pub(super) fn bind_source_is_itemized_aggregate(v: &Value) -> bool {
        match v.view() {
            ValueView::Hash(_) => v.hash_is_itemized(),
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Scalar(inner) => {
                matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(_))
            }
            _ => false,
        }
    }

    // Cost: O(1).
    pub(super) fn bind_source_is_non_scalar_container(v: &Value) -> bool {
        matches!(
            v.view(),
            ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
        )
    }

    /// True when a `$`-sigil `:=` bind SOURCE is a bare TYPE OBJECT (`$s :=
    /// IB`, `$s := Int`) — no Scalar container at all, so a later `$s = v` is
    /// rakudo's own "assign requires a concrete object (got a IB type object
    /// instead)", not the generic immutable-value wording.
    ///
    /// Kept apart from [`Self::bind_source_has_no_container`] —
    /// which deliberately excludes `Package` — because the two shapes raise
    /// DIFFERENT exceptions ([`crate::ast::ReadonlyKind::TypeObject`] vs.
    /// `::Immutable`) even though both leave the name with no container.
    // Cost: O(1).
    pub(super) fn bind_source_is_type_object(v: &Value) -> bool {
        matches!(v.view(), ValueView::Package(_))
    }

    /// True when `v` reads the same through a binding cell as it does bare.
    /// A cell itemizes what it holds, so a list-like value (`my $r := 1..3`,
    /// a `Seq`, an immutable `List`) iterates as one item behind one, while
    /// rakudo iterates the value a container-less `$r` is bound to. Those
    /// keep a bare slot and only the readonly registry's mark.
    // Cost: O(1).
    pub(super) fn binding_cell_keeps_value_semantics(v: &Value) -> bool {
        !matches!(
            v.view(),
            ValueView::Array(..)
                | ValueView::Hash(_)
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Seq(_)
                | ValueView::HyperSeq(_)
                | ValueView::RaceSeq(_)
                | ValueView::LazyList(_)
                | ValueView::Slip(_)
                | ValueView::Mixin(..)
                | ValueView::Scalar(_)
                | ValueView::Proxy { .. }
                | ValueView::ContainerRef(_)
                | ValueView::ContainerView(_)
                | ValueView::HashEntryRef { .. }
                | ValueView::VarRef { .. }
        )
    }

    /// A plain scalar parameter handed out as a routine's or block's value
    /// (`OpCode::ReadonlyParamCell`): a fresh read-only `Scalar` around the
    /// value, refusing assignment as a parameter does. Unlike a `:=` binding
    /// ([`Self::readonly_value_binding`]) a list-like value is wrapped too:
    /// rakudo binds an `Iterable` argument of a `$` parameter inside that
    /// Scalar, so `sub f($l) { $l }; for f((1, 2)) { }` iterates once.
    // Cost: O(1).
    pub(crate) fn readonly_param_cell(value: Value) -> Value {
        if value.is_container_ref() {
            return value;
        }
        Value::container_ref(crate::gc::Gc::new(
            crate::value::ContainerCell::new_readonly_binding(
                value,
                crate::ast::ReadonlyKind::Alias,
            ),
        ))
    }

    /// `OpCode::ReadonlyParamCell` at `ip`: the parameter value on the stack
    /// top becomes its read-only Scalar, unless the routine's caller reads
    /// the result only for its value (#20099).
    // Cost: O(1), plus O(b) as `routine_result_value_only`.
    #[inline(never)]
    pub(super) fn exec_readonly_param_cell_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        // The two marks are exclusive: a site is an operator operand
        // (value-only) or a call argument (owed), never both. The owed check
        // is O(1), so it goes first.
        if self
            .locals
            .owed_mut()
            .claim_owed_result(code as *const CompiledCode as usize)
        {
            // The result is an argument of the caller's enclosing call, which
            // pays the Scalar unless it binds the value (ADR-20111).
        } else if self.routine_result_value_only(code) {
            // The caller reads only the value (#20099).
        } else {
            let val = self.stack.pop().unwrap_or(Value::NIL);
            self.stack.push(Self::readonly_param_cell(val));
        }
        *ip += 1;
        Ok(())
    }

    /// `OpCode::ReadonlyParamCellTyped`: `OpCode::ReadonlyParamCell` when the
    /// parameter's user type itemizes, else nothing (the value stays bare).
    // Cost: O(c + r), as `user_param_type_itemizes`.
    pub(super) fn exec_readonly_param_cell_typed_at(
        &mut self,
        code: &CompiledCode,
        type_idx: u32,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        if self.user_param_type_itemizes(Self::const_str(code, type_idx)) {
            self.exec_readonly_param_cell_at(code, ip)
        } else {
            *ip += 1;
            Ok(())
        }
    }

    /// Whether a parameter of the user type `ty` is bound inside a read-only
    /// `Scalar`, as rakudo's binder decides: when its nominal type could hold
    /// an `Iterable` (`nqp::istype($nomtype, Iterable) || nqp::istype(Iterable,
    /// $nomtype)`). A subset answers for its refinee; a class or role that
    /// does `Iterable`, or inherits an `Iterable` CORE class, itemizes; any
    /// other user type does not.
    // Cost: O(c + r), c = the subset chain, r = the class's roles and parents.
    pub(crate) fn user_param_type_itemizes(&self, ty: &str) -> bool {
        use crate::compiler::readonly_return_params::{param_type_itemizes, param_user_type};
        let nominal = self.resolve_subset_base_type(ty);
        if param_user_type(Some(&nominal)).is_none() {
            // A CORE type (or one of the itemizing ones) after the subset chain.
            return param_type_itemizes(Some(&nominal));
        }
        let base = nominal.split(['(', ':', '[']).next().unwrap_or(&nominal);
        self.class_does_role(base, "Iterable")
            || self.registry().class_mro_cached(base).is_some_and(|mro| {
                mro.iter().any(|parent| {
                    let parent = parent.as_str();
                    !matches!(parent, "Mu" | "Any" | "Cool") && param_type_itemizes(Some(parent))
                })
            })
    }

    /// ADR-20111: pay the read-only Scalar of every owed argument at or above
    /// operand-stack position `from` in place, before the operand stack is
    /// saved for a resume that will not restore the owed record (a parked
    /// `await`, a suspended `gather`).
    // Cost: O(s), s = stack positions from `from`.
    pub(crate) fn pay_owed_args_from(&mut self, from: usize) {
        for index in from..self.stack.len() {
            if self.locals.owed_mut().take(index) {
                let val = std::mem::replace(&mut self.stack[index], Value::NIL);
                self.stack[index] = Self::readonly_param_cell(val);
            }
        }
    }

    /// `OpCode::ReadonlyParamLocal(slot)` at `ip`: the parameter in local
    /// `slot`, read as `GetLocal` reads it, then made its read-only Scalar
    /// as `ReadonlyParamCell` does.
    // Cost: O(1), plus O(b) as `routine_result_value_only`.
    #[inline(never)]
    pub(super) fn exec_readonly_param_local_at(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        self.exec_get_local_op(code, slot)?;
        self.exec_readonly_param_cell_at(code, ip)
    }

    /// Whether the routine whose `code` is running was called from a site
    /// that reads its result only for its value
    /// ([`crate::runtime::RoutineFrame::value_only_result`]): its frame is the
    /// innermost one not an inlined block, and it runs this very code. A
    /// block or a closure has frames (and code) of its own, so it never
    /// matches its enclosing routine's mark (#20099).
    // Cost: O(b), b = inlined-block frames above the routine's own (usually 0).
    pub(super) fn routine_result_value_only(&self, code: &CompiledCode) -> bool {
        let code_ptr = code as *const CompiledCode as usize;
        for frame in self.routine_stack().iter().rev() {
            if frame.is_inlined_block {
                continue;
            }
            // A user infix operator may take its operands `is raw`, and so
            // see the container: none may exist.
            return frame.value_only_result
                && frame.code == code_ptr
                && super::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0;
        }
        false
    }

    /// Seat a containerless value in the binding's own immutable home when
    /// doing so preserves its iteration and itemization semantics.
    // Cost: O(1).
    pub(crate) fn readonly_value_binding(value: Value, kind: crate::ast::ReadonlyKind) -> Value {
        if Self::binding_cell_keeps_value_semantics(&value) {
            Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly_binding(value, kind),
            ))
        } else {
            value
        }
    }

    /// The readonly kind a `$` variable `:=`-bound straight to the value `v`
    /// has: `TypeObject` for a type object, `Immutable` for a value with no
    /// container of its own (the shapes `bind_marks_type_object` and
    /// `bind_marks_immutable` mark at a declaration), else none.
    // Cost: O(1).
    pub(crate) fn rebound_value_kind(v: &Value) -> Option<crate::ast::ReadonlyKind> {
        if Self::bind_source_is_type_object(v) {
            Some(crate::ast::ReadonlyKind::TypeObject)
        } else if Self::bind_source_has_no_container(v) {
            Some(crate::ast::ReadonlyKind::Immutable)
        } else {
            None
        }
    }

    /// Classify a declaration's source without consulting a name marker.
    // Cost: O(1).
    pub(super) fn value_declaration_readonly_kind(
        value: &Value,
        source: Option<&str>,
    ) -> Option<crate::ast::ReadonlyKind> {
        match source {
            None if Self::bind_source_is_itemized_aggregate(value) => {
                Some(crate::ast::ReadonlyKind::Alias)
            }
            None => Self::rebound_value_kind(value).or_else(|| {
                Self::bind_source_is_non_scalar_container(value)
                    .then_some(crate::ast::ReadonlyKind::Immutable)
            }),
            Some(name) if name.starts_with(['@', '%']) => Some(crate::ast::ReadonlyKind::Immutable),
            Some(_) => None,
        }
    }
}
