//! The thread-shared lane of `Array`'s mutator rows (ADR-11276 §9.169).
//!
//! A plain lexical `@name` that more than one thread can reach has one
//! cross-thread home: the decl-site `ContainerRef` cell (ADR-0039 / ADR-0055)
//! when the binding holds one, otherwise the atomic store keyed by the name
//! (`__mutsu_atomic_arr::`). A mutation must go there, or a sibling thread's
//! push is lost to a stale snapshot. The VM's `CallMethodMut` used to answer
//! these calls from a copy of the mutators of its own; they are the first step
//! of the rows' handlers now, so the place decides the lane and the rows keep
//! the one implementation of each method.

use super::*;

impl Interpreter {
    /// What `method` (`pop`, `shift`) answers when it `removed` that from the
    /// array `name`: a Failure for an empty one.
    // Cost: O(1).
    fn popped_or_failure(&self, name: &str, method: &str, removed: Option<Value>) -> Value {
        removed.unwrap_or_else(|| {
            let what = crate::builtins::method_table::mutating::array::empty_what(self, Some(name));
            crate::runtime::utils::make_empty_array_failure_what(method, &what)
        })
    }

    /// Whether a mutating call on the binding `name` holding `target` takes
    /// the thread-shared lane: the binding is held in a shared cell (`celled`),
    /// or threads share variables and the name is not one this lineage
    /// re-declared (the store's entry would belong to the shadowed outer
    /// binding).
    // Cost: O(1), one env read.
    pub(crate) fn shared_array_lane_applies(&self, name: &str, target: &Value) -> bool {
        if !name.starts_with('@') || !self.threads.shared_vars_active {
            return false;
        }
        let celled = self.env().get(name).is_some_and(Value::is_container_ref);
        if celled {
            return Self::is_plain_lexical_array_name(name);
        }
        matches!(target.view(), ValueView::Array(..)) && self.container_lane_applies(name)
    }

    /// `method` (`push`, `unshift`, `append`, `prepend`, `pop`, `shift`) on the thread-shared binding `name`, or `None` when the call
    /// takes the ordinary path (another method, no shared entry yet for a
    /// removal, a twigil'd name).
    // Cost: O(k) for k elements added (one type check each), O(1) for a pop or
    // shift, each under the store's or the cell's lock.
    pub(crate) fn shared_array_lane(
        &mut self,
        name: &str,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.shared_array_lane_applies(name, target) {
            return None;
        }
        // The ordinary path refuses to change a `List` or an array of a set
        // size.
        if target.with_deref(|array| {
            matches!(array.view(), ValueView::Array(_, kind) if !kind.is_real_array())
                || crate::value::shaped_array::has_fixed_size(array)
        }) {
            return None;
        }
        let real_array = matches!(
            target.view(),
            ValueView::Array(_, crate::value::ArrayKind::Array)
        );
        let pop_or_shift = |data: &mut crate::value::ArrayData| {
            if data.items().is_empty() {
                None
            } else if method == "shift" {
                Some(data.remove(0))
            } else {
                data.pop()
            }
        };
        // A binding held in a shared `ContainerRef` cell: the cell already IS
        // the container's one cross-thread home, so a mutation goes into it
        // under its structure lock. The name-keyed store only knows the names
        // seeded when the thread was spawned, so a worker running a closure
        // over an `@a` declared after the spawn pushed into a worker-local entry
        // the declaring frame never saw (#11343).
        if self.env().get(name).is_some_and(Value::is_container_ref) {
            return match method {
                "push" | "unshift" | "append" | "prepend" if !args.is_empty() => {
                    let items = match self.shared_lane_items(method, args) {
                        Ok(items) => items,
                        Err(err) => return Some(Err(err)),
                    };
                    let (items, refused) = match self.lane_elements(name, target, method, items) {
                        Ok(checked) => checked,
                        Err(err) => return Some(Err(err)),
                    };
                    let front = matches!(method, "unshift" | "prepend");
                    let result = self.celled_array_extend(name, items, front)?;
                    crate::vm::vm_stats::record_dispatch_entry_intercept(
                        "callmethodmut",
                        "celled-array-push",
                    );
                    Some(refused.map_or(Ok(result), Err))
                }
                "pop" | "shift" if args.is_empty() && real_array => {
                    let (removed, _) = self.celled_array_mutate(name, pop_or_shift)?;
                    let result = self.popped_or_failure(name, method, removed);
                    crate::vm::vm_stats::record_dispatch_entry_intercept(
                        "callmethodmut",
                        "celled-array-pop-shift",
                    );
                    Some(Ok(result))
                }
                _ => None,
            };
        }
        // Only a plain *lexical* `@name` is a single variable shared across
        // threads. Instance-attribute arrays (`@!order` / `@.order`) and other
        // twigil'd forms (`@*dyn`) have per-instance / per-context identity, so
        // they must NOT funnel into the global atomic store keyed by name —
        // that would accumulate pushes across every object (roles-6e.t DESTROY:
        // each `C1` instance's `@!order` doubled).
        let plain = Self::is_plain_lexical_array_name(name);
        match method {
            // Route through the atomic shared store. The base-key
            // `push_to_existing_shared_array`/`push_to_shared_var` write the
            // plain `@a` shared entry, which `set_shared_var` can clobber with a
            // stale empty snapshot during env sync — losing concurrent
            // `start { @a.push(...) }` updates from sibling threads. The
            // `__mutsu_atomic_arr::` store is exempt from that clobber, so
            // concurrent push/unshift serialize and all land. append/prepend
            // MUST funnel here too: once a push created the atomic entry, reads
            // prefer it, so an append applied to the stale base/env copy is
            // silently invisible (the zef `populate-distributions` bug).
            "push" | "unshift" | "append" | "prepend" if plain && !args.is_empty() => {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmut",
                    "shared-array-push-atomic",
                );
                // Stored through a native slot, so each element wraps to the
                // element width (`my uint8 @e; @e.push(1, 300, 2)` -> 1, 44, 2).
                let items = match self.shared_lane_items(method, args) {
                    Ok(items) => items,
                    Err(err) => return Some(Err(err)),
                };
                let (items, refused) = match self.lane_elements(name, target, method, items) {
                    Ok(checked) => checked,
                    Err(err) => return Some(Err(err)),
                };
                let front = matches!(method, "unshift" | "prepend");
                let result = self.shared_array_extend(name, items, front);
                Some(refused.map_or(Ok(result), Err))
            }
            // Appends only: `push_to_shared_var` adds at the end, so an
            // `unshift` here (an attribute `@!p` once a second thread exists)
            // came out as a push (Terminal::LineEditor's prefix sums read
            // `[1, 2, 3, 0]`). It takes the ordinary path, as `prepend` does.
            "push" if !args.is_empty() => {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmut",
                    "shared-array-push-legacy",
                );
                let (items, refused) = match self.lane_elements(name, target, method, args.to_vec())
                {
                    Ok(checked) => checked,
                    Err(err) => return Some(Err(err)),
                };
                let result = self
                    .push_to_existing_shared_array(name, items.clone())
                    .unwrap_or_else(|| self.push_to_shared_var(name, items, target));
                Some(refused.map_or(Ok(result), Err))
            }
            // Removal ops only lose updates once the atomic entry shadows the
            // base copy, so gate on its existence and keep the richer ordinary
            // path (arity/lazy/immutable errors, callable splice args) for the
            // unshadowed case.
            "pop" | "shift"
                if plain
                    && args.is_empty()
                    && real_array
                    && self.threads.atomic_array_entry_exists(name) =>
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethodmut",
                    "shared-array-pop-shift",
                );
                let (removed, _) = self.shared_array_mutate(name, |data, _| pop_or_shift(data));
                let result = self.popped_or_failure(name, method, removed);
                Some(Ok(result))
            }
            _ => None,
        }
    }
}

impl Interpreter {
    /// Run `f`, which splices, on the one shared home of the thread-shared
    /// binding `name` holding `target`. `None`, with `f` not run, when the
    /// binding has none ([`Self::shared_array_lane`]): the caller edits the
    /// array the name holds.
    // Cost: O(1) plus `f`, under the store's or the cell's lock.
    pub(crate) fn shared_array_splice<R>(
        &mut self,
        name: &str,
        target: &Value,
        f: impl FnOnce(&mut crate::value::ArrayData) -> R,
    ) -> Option<R> {
        if !self.shared_array_lane_applies(name, target) {
            return None;
        }
        if self.env().get(name).is_some_and(Value::is_container_ref) {
            return self.celled_array_mutate(name, f).map(|(answer, _)| answer);
        }
        (Self::is_plain_lexical_array_name(name) && self.threads.atomic_array_entry_exists(name))
            .then(|| self.shared_array_mutate(name, |data, _| f(data)).0)
    }

    /// What the array `name` stores for the `items` that `method` adds, and the
    /// error to raise once it has: a native array keeps what came before a
    /// value it refuses.
    // Cost: O(k), k = items.
    fn lane_elements(
        &mut self,
        name: &str,
        target: &Value,
        method: &str,
        items: Vec<Value>,
    ) -> Result<(Vec<Value>, Option<RuntimeError>), RuntimeError> {
        if let Some(native) =
            crate::runtime::native_elements::native_element_type(self, Some(name), target)
        {
            let growth = self.native_growth(&native, method, items);
            return Ok((growth.values, growth.refused));
        }
        let items = crate::builtins::method_table::mutating::array::checked_elements(
            self,
            Some(name),
            target,
            items,
        )?;
        Ok((self.decay_grown_nils(name, target, items)?, None))
    }

    /// The elements a growing method adds: `push`/`unshift` take each argument
    /// as one element, `append`/`prepend` flatten (the one-argument rule). An
    /// on-demand pull list argument (`Channel.list`, a supply's `.list`) has
    /// nothing cached until pulled, so `append`/`prepend` read it to its end
    /// first, as the unshared path does.
    // Cost: O(a), a = arguments (plus the elements a flattened one holds).
    fn shared_lane_items(
        &mut self,
        method: &str,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        if matches!(method, "push" | "unshift") {
            return Ok(crate::runtime::Interpreter::normalize_push_unshift_args(
                args.to_vec(),
            ));
        }
        let one_arg = args.len() == 1;
        let args = args
            .iter()
            .map(|arg| match arg.view() {
                ValueView::LazyList(ll) if ll.is_finite_cat_pull() => {
                    self.force_lazy_list_vm(&ll).map(Value::array)
                }
                _ if one_arg => self.list_subclass_operand(arg),
                _ => Ok(arg.clone()),
            })
            .collect::<Result<Vec<_>, _>>()?;
        Ok(crate::runtime::flatten_append_args(args))
    }
}
