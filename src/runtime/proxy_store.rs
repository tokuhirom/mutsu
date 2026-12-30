//! ADR-0040's store boundary, `Proxy` half.
//!
//! ADR-0040 decided that an `Array`/`Hash` element is a `Scalar` container, and
//! that mutsu makes that true at the *store* rather than compensating at the
//! read. A `Proxy` asks the same question and gets the same answer: raku reads
//! the RHS of `=` in value context, so a `Proxy` that lands inside a container
//! is FETCHed on the way in and the element that lands is a plain value.
//!
//! See ADR-0040 §9 for the boundary's full site list and the two deliberate
//! exemptions (`:=` binds, and `List` elements — which are not containers).

use super::*;

impl Interpreter {
    /// ADR-0040's store boundary, `Proxy` half: a `Proxy` that lands *inside* a
    /// container — a `$` `Scalar`, an `Array` element, a `Hash` value — is
    /// FETCHed on the way in, because raku reads the RHS of `=` in value
    /// context. The element that lands is a plain value, so a later mutation of
    /// the Proxy's backing lexical no longer changes it, and an `is rw` alias to
    /// that element writes the ARRAY rather than firing the Proxy's `STORE`.
    ///
    /// Two things must NOT come through here. A `:=` bind installs the `Proxy`
    /// itself (that is what keeps `$p.VAR.^name` a `Proxy` and makes `$p = 1`
    /// call `STORE`), and a `List`'s elements are not containers, so
    /// `my $l = (1, $p, 3)` keeps the Proxy and re-FETCHes it on every read.
    pub(crate) fn fetch_proxy_for_store(&mut self, value: Value) -> Result<Value, RuntimeError> {
        // Tag probe first: the overwhelmingly common non-Proxy store pays one
        // discriminant test and no clone.
        if !value.is_proxy_value() {
            return Ok(value);
        }
        self.auto_fetch_proxy(&value)
    }

    /// [`Self::fetch_proxy_for_store`] for the value a plain `$` variable
    /// assignment lands. `.VAR` hands back the Proxy object itself, so
    /// `my $v = $q.VAR` keeps it as a VALUE with no FETCH (#15893): the Scalar
    /// wrapper keeps the slot a value holder, so a read does not FETCH it and
    /// `$v = 5` replaces it instead of calling the Proxy's STORE. Every other
    /// store boundary (array element, operand, argument) still FETCHes.
    // Cost: O(1) for a non-Proxy.
    pub(crate) fn fetch_proxy_for_scalar_store(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if value.is_proxy_var_object() {
            return Ok(Value::scalar(value));
        }
        self.fetch_proxy_for_store(value)
    }


    /// [`Self::fetch_proxy_for_store`] for a container-mutator argument,
    /// reaching through a `Pair` to its value half — see
    /// [`crate::runtime::proxy_store::arg_carries_store_proxy`].
    pub(crate) fn fetch_proxy_in_store_arg(&mut self, arg: Value) -> Result<Value, RuntimeError> {
        match arg.view() {
            ValueView::Pair(k, v) if v.is_proxy_value() => {
                let fetched = self.auto_fetch_proxy(v)?;
                Ok(Value::pair(k.clone(), fetched))
            }
            ValueView::ValuePair(k, v) if v.is_proxy_value() => {
                let fetched = self.auto_fetch_proxy(v)?;
                Ok(Value::value_pair(k.clone(), fetched))
            }
            _ => self.fetch_proxy_for_store(arg),
        }
    }

    /// ADR-0040's store boundary, Proxy half, for a container mutator's
    /// arguments: every element `push`/`unshift`/`append`/`prepend`/`splice`
    /// stores is a `Scalar` container, so a `Proxy` argument is FETCHed on the
    /// way in exactly as `@a[0] = $p` is. Scoped to those methods — a method
    /// call is NOT a general FETCH boundary, and this sits on the hot dispatch
    /// path — and a no-op unless an argument really carries a Proxy.
    pub(crate) fn fetch_proxy_mutator_args(
        &mut self,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !matches!(method, "push" | "unshift" | "append" | "prepend" | "splice")
            || !args.iter().any(arg_carries_store_proxy)
        {
            return Ok(args);
        }
        let mut fetched = Vec::with_capacity(args.len());
        for arg in args {
            fetched.push(self.fetch_proxy_in_store_arg(arg)?);
        }
        Ok(fetched)
    }

    /// FETCH every `Proxy` among the arguments of a native value constructor
    /// (`DateTime.new($elem<attr>)` where `AT-KEY` is `is rw` and answers a
    /// `Proxy`): the self-free `build_native_*` builders read plain values and
    /// cannot run a FETCH themselves. A no-op unless an argument (or a named
    /// pair's value) really carries a Proxy.
    // Cost: O(a), a = number of arguments (plus one FETCH per Proxy argument).
    pub(crate) fn fetch_proxy_ctor_args(
        &mut self,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut fetched = Vec::with_capacity(args.len());
        for arg in args {
            fetched.push(if arg_carries_store_proxy(arg) {
                self.fetch_proxy_in_store_arg(arg.clone())?
            } else {
                arg.clone()
            });
        }
        Ok(fetched)
    }

    /// The list `target` with the value of every `Proxy` among its elements in
    /// its place, for a native method that computes with the elements'
    /// values (`(1, $proxy).sum`); `None` when it holds none.
    // Cost: O(e), e = elements, plus one FETCH per Proxy.
    pub(crate) fn list_with_proxies_fetched(
        &mut self,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !holds_proxy_element(target) {
            return None;
        }
        // A FETCH runs user code, which may reach this list.
        let list = crate::value::container_read::read_operand(target.clone());
        let ValueView::Array(items, kind) = list.view() else {
            return None;
        };
        let items = items.to_vec();
        let mut fetched = Vec::with_capacity(items.len());
        for item in items {
            fetched.push(if is_proxy_element(&item) {
                match self.auto_fetch_proxy(&item.deref_container()) {
                    Ok(value) => value,
                    Err(e) => return Some(Err(e)),
                }
            } else {
                item
            });
        }
        Some(Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(fetched)),
            kind,
        )))
    }

    /// The element-wise twin of [`Self::fetch_proxy_for_store`], for a whole
    /// container store or construction (`my @a = (1, $p, 3)`, `[1, $p]`).
    /// Discriminated by `ArrayKind` exactly like `itemize_real_array_elements`:
    /// only a REAL `Array`'s elements (and a `Hash`'s values) are containers.
    /// Scan-then-rebuild-only-if-needed, so a Proxy-free container is untouched
    /// and keeps sharing its `Gc`.
    pub(crate) fn fetch_proxy_container_elements(
        &mut self,
        mut value: Value,
    ) -> Result<Value, RuntimeError> {
        let needs = match value.view() {
            ValueView::Array(items, kind) if kind.is_real_array() => {
                items.iter().any(Value::is_proxy_value)
            }
            ValueView::Hash(map) => map.values().any(Value::is_proxy_value),
            _ => false,
        };
        if !needs {
            return Ok(value);
        }
        // FETCH first, mutate after: a FETCH body runs arbitrary user code that
        // may itself reach this container, so nothing may hold it borrowed.
        match value.view() {
            ValueView::Array(items, _) => {
                let sources: Vec<Value> = items.iter().cloned().collect();
                let mut fetched = Vec::with_capacity(sources.len());
                for item in sources {
                    fetched.push(self.fetch_proxy_for_scalar_store(item)?);
                }
                value.with_array_mut(|items, _kind| {
                    let data = crate::gc::Gc::make_mut(items);
                    let mut fetched = fetched.into_iter();
                    data.rewrite_items_raw(|_, slot| {
                        if let Some(new) = fetched.next() {
                            *slot = new;
                        }
                    });
                });
            }
            ValueView::Hash(map) => {
                let sources: Vec<(String, Value)> =
                    map.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
                let mut fetched = Vec::with_capacity(sources.len());
                for (k, v) in sources {
                    if v.is_proxy_value() {
                        let v = self.fetch_proxy_for_scalar_store(v)?;
                        fetched.push((k, v));
                    }
                }
                value.with_hash_mut(|data| {
                    let data = crate::gc::Gc::make_mut(data);
                    for (k, v) in fetched {
                        Value::hash_insert_through(&mut data.map, k, v);
                    }
                });
            }
            _ => {}
        }
        Ok(value)
    }
}

/// Whether the core list method `method` computes its answer from the values of
/// the elements, instead of handing the elements on.
// Cost: O(1).
pub(crate) fn computes_with_elements(method: &str) -> bool {
    matches!(
        method,
        "sum"
            | "min"
            | "max"
            | "minmax"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "classify"
            | "categorize"
            | "produce"
    )
}

/// Whether a row with the name facts `facts` must leave the call on `target`
/// to the full path, which runs the FETCH of the `Proxy`s among the elements,
/// and reads the Seqs among them nothing has read yet, before the row renders
/// them or computes with them.
// Cost: O(1) unless the name is one of these; else O(e), e = elements (nested
// ones too for a renderer).
#[inline]
pub(crate) fn row_owes_element_fetch(facts: u16, target: &Value) -> bool {
    use crate::builtins::method_table::name_fact::{COMPUTES_ELEMENTS, RENDERS_ELEMENTS};
    (facts & RENDERS_ELEMENTS != 0 && Interpreter::renders_through_full_call(target))
        || (facts & COMPUTES_ELEMENTS != 0
            && holds_element(target, |item| {
                is_proxy_element(item) || item.with_deref(is_untouched_seq)
            }))
}

/// Whether `item` is a Seq whose elements are still to be pulled.
// Cost: O(1).
fn is_untouched_seq(item: &Value) -> bool {
    item.seq_body_of().is_some_and(|body| !body.holds_eager_elements())
}

/// Whether the list `target` has a `Proxy` among its elements.
// Cost: O(e), e = elements.
pub(crate) fn holds_proxy_element(target: &Value) -> bool {
    holds_element(target, is_proxy_element)
}

/// Whether `wanted` is true of an element of the list `target`.
// Cost: O(e), e = elements.
fn holds_element(target: &Value, wanted: impl Fn(&Value) -> bool) -> bool {
    if !target.is_array_view_value() {
        return false;
    }
    // Another thread may be changing the list.
    let _read_exclusion = crate::value::container_lock::multi_mutator_threads_live()
        .then(|| crate::value::container_lock::ContainerStructGuard::acquire_for(None, target));
    matches!(target.view(), ValueView::Array(items, ..) if items.iter().any(wanted))
}

/// Whether the element `item` is a `Proxy`, or the cell of one
/// (`@a[0] := $proxy`).
// Cost: O(1).
fn is_proxy_element(item: &Value) -> bool {
    item.is_proxy_value()
        || (item.is_container_ref() && item.with_deref(|inner| inner.is_proxy_value()))
}

/// Whether a container-mutator argument carries a `Proxy` that the store
/// will land in an element container — the argument itself, or the value
/// half of a `Pair` (`%h.push(k => $p)` stores that value in `%h<k>`).
pub(crate) fn arg_carries_store_proxy(arg: &Value) -> bool {
    match arg.view() {
        ValueView::Proxy { .. } => true,
        ValueView::Pair(_, v) | ValueView::ValuePair(_, v) => v.is_proxy_value(),
        _ => false,
    }
}
