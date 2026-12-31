//! Assignment to a sigilless name bound to a mutable `Array` / `Hash`.
//!
//! `my \v = @a; v = Empty` assigns *into* the Array: a sigilless name holds no
//! container of its own, so rakudo's assignment falls back to the bound
//! object's `STORE`, and `Array.STORE` / `Hash.STORE` replace the elements in
//! place. Every other holder of that Array (`@a`, a package stash entry, a
//! `for OUR::.kv -> \k, \v { v = Empty }` loop variable, as P5reset's `reset`
//! does) sees the new contents. mutsu used to reject it with "Cannot modify an
//! immutable Array".
//!
//! The compiler emits `SigillessAggregateStore` ahead of the store of every
//! assignment whose target is a source-level sigilless name (never ahead of
//! the synthetic per-iteration binds of a `for` loop's parameters, which must
//! re-seat the name rather than write into the previous iteration's value).
//! When the name holds such an aggregate, the op stores into it in place and
//! leaves the aggregate for the ordinary store, which then re-seats the same
//! object. `CheckReadOnly` lets the assignment through for a read-only
//! sigilless binding the same way it does for an object with a user `STORE`
//! (#9551).

use super::*;

impl Interpreter {
    /// Whether `value` is an aggregate a sigilless name can assign into: a
    /// real `Array` (not a `List`, which rakudo refuses as immutable) or a
    /// `Hash` that is not a `Map`. An itemized one is the content of a Scalar
    /// (`my $h = {...}; f($h)` binding `\c`), so the assignment replaces the
    /// Scalar's value instead.
    // Cost: O(1).
    pub(crate) fn is_sigilless_assignable_aggregate(value: &Value) -> bool {
        match value.view() {
            ValueView::Array(_, kind) => {
                !kind.is_itemized() && (kind.is_real_array() || kind.is_shaped())
            }
            ValueView::Hash(_) => !value.hash_is_itemized() && !value.is_immutable_map(),
            _ => false,
        }
    }

    /// Whether an assignment to a sigilless name bound to `value` stores into
    /// `value` itself: an aggregate above, or a `List`, whose `STORE` assigns
    /// into each element (`my \t = ($p, $q); t = 3, 4`) and names the element
    /// that holds no container.
    // Cost: O(1).
    pub(crate) fn sigilless_store_goes_into(value: &Value) -> bool {
        Self::is_sigilless_assignable_aggregate(value)
            || matches!(
                value.view(),
                ValueView::Array(_, crate::value::ArrayKind::List)
            )
    }

    /// Whether `arg` is an `@`/`%` variable that a bind made a name of an
    /// immutable value (`my @v := 1..4`, `my %s is Set = ...`). A raw parameter
    /// bound to it is bound to that value, as a term is: there is no container
    /// to write into, and nothing to carry back by name.
    // Cost: O(1).
    pub(crate) fn is_aggregate_name_of_a_value(arg: &Value) -> bool {
        let Some((name, held, None)) = arg.as_varref() else {
            return false;
        };
        let held = held.deref_container();
        name.as_str().starts_with(['@', '%'])
            && (held.is_immutable_map()
                || matches!(
                    held.view(),
                    ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. }
                        | ValueView::Set(_, false)
                        | ValueView::Bag(_, false)
                        | ValueView::Mix(_, false)
                        | ValueView::Pair(..)
                        | ValueView::ValuePair(..)
                ))
    }

    /// The value `Nil` resets to when assigned through a sigilless name bound
    /// to a shared Scalar cell (`for ($z,) -> \q { q = Nil }`): the cell's own
    /// `is default`, else its `of` type object, else `Any`. `None` when the
    /// name is bound to an aggregate or a Proxy; an alias reached by name decays through
    /// `sigilless_alias_nil_decay` instead.
    // Cost: O(1); O(k) for a missing element, k = the subscripts to it.
    fn sigilless_nil_reset_value(
        &mut self,
        name: Symbol,
        bound: Option<&Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        if self
            .env()
            .get_sym(crate::runtime::sigilless_alias_key(name.as_str()))
            .is_some_and(|v| matches!(v.view(), ValueView::Str(_)))
        {
            return Ok(None);
        }
        let Some(bound) = bound else {
            return Ok(None);
        };
        if let Some(default) = self.missing_element_nil(bound)? {
            return Ok(Some(default));
        }
        Ok(match bound.view() {
            ValueView::ContainerRef(cell) => Some(self.cell_nil_reset_value(&cell)),
            // Aggregates and Proxies take the `Nil` by rules of their own.
            ValueView::Proxy { .. } | ValueView::Array(..) | ValueView::Hash(_) => None,
            // The topic of the caller (`f($_)`), written back by name once the
            // call returns: an untyped container (#25198).
            _ => Some(Value::package(crate::symbol::wk::any())),
        })
    }

    /// Whether the sigilless `name` is an alias of a `%` variable.
    // Cost: O(1).
    fn names_hash_variable(&self, name: Symbol) -> bool {
        self.lexicals.sigilless_alias_seen
            && self
                .env()
                .get_sym(crate::runtime::sigilless_alias_key(name.as_str()))
                .is_some_and(
                    |v| matches!(v.view(), ValueView::Str(source) if source.starts_with('%')),
                )
    }

    /// `OpCode::SigillessAggregateStore`: when the sigilless name (local
    /// `slot`, or `env` when `slot` is `u32::MAX`) is bound to a mutable
    /// Array/Hash, replace the right-hand side on the stack with that
    /// aggregate after storing the right-hand side into it. For a term of an
    /// enclosing scope this is the read-only check too.
    // Cost: O(n), n = elements of the right-hand side when the name holds a
    // mutable aggregate (plus one type check each when it is typed);
    // otherwise O(1) (one slot read or env probe).
    pub(super) fn exec_sigilless_aggregate_store_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: u32,
    ) -> Result<(), RuntimeError> {
        let bound = if slot == u32::MAX {
            if crate::vm::vm_value_helpers::const_str(code, name_idx).starts_with('\\') {
                self.check_free_term_store(code, name_idx)?;
            }
            self.free_scalar_binding(
                crate::vm::vm_value_helpers::const_str(code, name_idx),
                code.const_sym(name_idx),
            )
        } else {
            self.locals.get(slot as usize).cloned()
        };
        // A bare element (`my \e = f(1)`, where `f` answers `@x[0]` of its
        // `*@x`) is the value itself.
        if let Some(element) = bound.as_ref().filter(|v| v.is_immutable_element()) {
            let held = element.deref_container();
            // An object with a `STORE` of its own takes the assignment.
            if !matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_))
                && !Self::tied_instance_type_name(&held).is_some_and(|class| {
                    self.has_user_method_including_role(class.as_str(), "STORE")
                })
            {
                return Err(self.assignment_ro_error_for(held));
            }
        }
        if let Some(list) = bound.as_ref().map(Value::deref_container)
            && matches!(
                list.view(),
                ValueView::Array(_, crate::value::ArrayKind::List)
            )
        {
            // A Scalar that holds the List is what is assigned to. The cell of
            // a captured name that `CheckReadOnly` found bound to a value is
            // none.
            if bound.as_ref().is_some_and(Value::is_container_ref)
                && !self.sigilless_store_context().get()
            {
                return Ok(());
            }
            let rhs = self.stack.pop().unwrap_or(Value::NIL);
            self.store_into_bound_positional(&list, &rhs)?;
            self.stack.push(list);
            return Ok(());
        }
        let names_aggregate = bound
            .as_ref()
            .is_some_and(|held| Self::is_sigilless_assignable_aggregate(&held.deref_container()));
        if !names_aggregate
            && self.stack.last().is_some_and(Value::is_nil)
            && let Some(reset) =
                self.sigilless_nil_reset_value(code.const_sym(name_idx), bound.as_ref())?
        {
            self.stack.pop();
            self.stack.push(reset);
            return Ok(());
        }
        // `sub f(\h) { h = "a" }` given a `my %s is SetHash`: `SetHash.STORE`
        // takes the list, as it does for `%s = "a"`. In a Scalar the QuantHash
        // is replaced instead.
        if let Some(held) = bound.as_ref()
            && matches!(
                held.view(),
                ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
            )
            && self.names_hash_variable(code.const_sym(name_idx))
        {
            let rhs = self.stack.pop().unwrap_or(Value::NIL);
            let stored = crate::runtime::quanthash_store::quanthash_store(held, &[rhs])?;
            self.stack
                .push(held.store_quanthash_in_place(&stored).unwrap_or(stored));
            return Ok(());
        }
        let Some(aggregate) = bound.map(|v| v.deref_container()) else {
            return Ok(());
        };
        if !Self::is_sigilless_assignable_aggregate(&aggregate) {
            return Ok(());
        }
        let rhs = self.stack.last().cloned().unwrap_or(Value::NIL);
        let rhs = self.read_before_aggregate_store(&aggregate, rhs)?;
        // `Array.STORE` / `Hash.STORE` type-check every element before they
        // replace the contents, so a failed store leaves the aggregate as it
        // was (#20802).
        self.check_sigilless_aggregate_store_types(code.const_sym(name_idx), &aggregate, &rhs)?;
        self.stack.pop();
        match self.store_into_aggregate_lvalue(&aggregate, rhs.clone())? {
            Some(stored) => self.stack.push(stored),
            None => self.stack.push(rhs),
        }
        Ok(())
    }

    /// `OpCode::BoundAggregateStore`: `$t += 3` after `my $t := @a` assigns to
    /// the Array, although `$t = 3` is refused: rakudo's `OP=` calls the
    /// target's `STORE` (#23611). A scalar whose container merely holds an
    /// Array has an itemized one, and is replaced as usual.
    // Cost: as `exec_sigilless_aggregate_store_op`, plus the read-only check.
    pub(super) fn exec_bound_aggregate_store_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: u32,
    ) -> Result<(), RuntimeError> {
        let bound = if slot == u32::MAX {
            self.free_scalar_binding(
                crate::vm::vm_value_helpers::const_str(code, name_idx),
                code.const_sym(name_idx),
            )
        } else {
            self.locals.get(slot as usize).cloned()
        };
        let stores = bound
            .is_some_and(|held| Self::is_sigilless_assignable_aggregate(&held.deref_container()))
            && self.exec_check_read_only_op(code, name_idx).is_err();
        if stores {
            self.exec_sigilless_aggregate_store_op(code, name_idx, slot)?;
        }
        self.stack.push(Value::truth(stores));
        Ok(())
    }

    /// Check the elements `rhs` would store into the typed `aggregate` a
    /// sigilless `name` is bound to against its element type, naming the
    /// variable the name aliases (`@t` for `sub f(\v)` called as `f(@t)`).
    // Cost: O(1) for an untyped aggregate; else O(n) type checks, n = the
    // elements of `rhs`.
    fn check_sigilless_aggregate_store_types(
        &mut self,
        name: Symbol,
        aggregate: &Value,
        rhs: &Value,
    ) -> Result<(), RuntimeError> {
        let typed = self
            .types
            .container_type_metadata(aggregate)
            .is_some_and(|info| {
                !info.value_type.is_empty() && info.value_type != "Mu" && info.value_type != "Any"
            });
        // The store resets a `Nil`, and checks what it resets to.
        if !typed || rhs.is_nil() {
            return Ok(());
        }
        let values: Vec<Value> = match aggregate.view() {
            ValueView::Array(..) => {
                let coerced = crate::runtime::utils::coerce_to_array(rhs.clone());
                match coerced.view() {
                    ValueView::Array(items, _) => {
                        items.iter().filter(|v| !v.is_nil()).cloned().collect()
                    }
                    _ => return Ok(()),
                }
            }
            ValueView::Hash(_) => {
                let coerced = self.coerce_object_to_hash(rhs.clone())?;
                match coerced.view() {
                    ValueView::Hash(map) => map.values().map(|v| v.deref_container()).collect(),
                    _ => return Ok(()),
                }
            }
            _ => return Ok(()),
        };
        let name = name.resolve();
        let owner = self
            .env()
            .get_sym(crate::runtime::sigilless_alias_key(&name))
            .and_then(|v| match v.view() {
                ValueView::Str(s) => Some(s.to_string()),
                _ => None,
            })
            .unwrap_or_else(|| name.trim_start_matches('\\').to_string());
        self.check_named_array_element_types(aggregate, &values, &owner)
    }
}

impl Interpreter {
    /// Whether a sigilless parameter's final value is the very `Array` /
    /// `Hash` node every hop of its `__mutsu_sigilless_alias::` chain holds.
    ///
    /// Such a parameter was bound to its caller's aggregate (ADR-19693 D1):
    /// an element store, a `push` and an assignment (`STORE`, above) all
    /// write into that node in place, so the frame-exit flush of its value by
    /// name back into each hop is a no-op write, and queueing it for the
    /// caller's slot drain only re-stores the same node.
    ///
    /// So is one that holds the node of an argument still: the caller's
    /// variable may have been bound to another aggregate meanwhile
    /// (`sub f(\h) { @a := @b }; f(@a)`), which is no business of the
    /// parameter.
    // Cost: O(a + h^2), a = arguments, h = alias-chain hops (one or two in
    // practice).
    pub(super) fn sigilless_param_shares_callers_aggregate(
        &self,
        storage: &str,
        final_val: &Value,
        args: &[Value],
    ) -> bool {
        // A List (`my @l := (1, 2)`) is not replaced either: writing it back
        // through the `@` name would turn the caller's List into an Array.
        if !Self::sigilless_store_goes_into(final_val) {
            return false;
        }
        if args.iter().any(|arg| {
            arg.unwrap_varref()
                .deref_container()
                .same_binding(final_val)
        }) {
            return true;
        }
        let hop_of = |interp: &Self, name: &str| {
            interp
                .env()
                .get_sym(crate::runtime::sigilless_alias_key(name))
                .and_then(|v| match v.view() {
                    ValueView::Str(s) => Some(s.to_string()),
                    _ => None,
                })
        };
        // The chain can loop: a relay's parameter has the name of the
        // caller's own sigilless parameter (`\h` to `\h`), and both alias
        // keys are visible from here. A repeated hop ends the walk, as in
        // `propagate_sigilless_alias_chain`.
        let mut seen: Vec<String> = Vec::new();
        let mut hop = hop_of(self, storage);
        while let Some(target) = hop {
            if seen.contains(&target) {
                break;
            }
            let holds_same = self
                .env()
                .get(&target)
                .is_some_and(|v| v.deref_container().same_binding(final_val));
            if !holds_same {
                return false;
            }
            hop = hop_of(self, &target);
            seen.push(target);
        }
        !seen.is_empty()
    }
}
