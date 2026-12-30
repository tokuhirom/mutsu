//! Reifying an `@` array's lazy tail (ADR-19760 D2).
//!
//! An `Array` assigned a lazy source keeps its reified prefix in `items` and
//! the source in `ArrayData::lazy_tail`. Pulling from the source runs user
//! code (a `gather` body, a `map` callback, a sequence generator), so only the
//! VM layer reifies, here, at one primitive. The array node is never borrowed
//! while the source runs: the tail is read, the source is pulled, and the new
//! elements are appended afterwards, so the user code may read or write the
//! same array.

use super::*;
use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::value::LazyList;

impl Interpreter {
    /// Reify `array` (an `@` array value) until it holds at least `n`
    /// elements, or its source runs out. A source that runs out leaves the
    /// array eager. A value that is not an array, or an array with no lazy
    /// tail, is left as it is.
    // Cost: O(k) to append the k new elements, plus what producing them costs.
    pub(crate) fn reify_array_to(&mut self, array: &Value, n: usize) -> Result<(), RuntimeError> {
        let Some((source, pulled, missing)) = lazy_tail_request(array, Some(n)) else {
            return Ok(());
        };
        let ValueView::LazyList(list) = source.view() else {
            return Ok(());
        };
        let wanted = pulled.saturating_add(missing);
        let fresh = self.lazy_source_window(&list, pulled, wanted)?;
        let exhausted = pulled + fresh.len() < wanted;
        // A generator that answers a Failure throws it when the array reaches
        // that element, as rakudo's sequence does (#19344).
        for value in &fresh {
            crate::vm::vm_var_ops::throw_if_failure(value)?;
        }
        // An element the tail hands a typed array is checked as a store of it
        // is: `my Int @a = lazy gather { take 'x' }` fails at `@a[0]`.
        self.check_lazy_tail_element_types(array, &fresh)?;
        let fresh = self.array_store_elements(fresh);
        append_from_lazy_tail(array, pulled, fresh, exhausted);
        Ok(())
    }

    /// Reify all of `array`. The caller has checked the source is finite: an
    /// infinite one never returns, as in rakudo.
    // Cost: O(m) to append the m remaining elements, plus what producing them
    // costs.
    pub(crate) fn reify_array_all(&mut self, array: &Value) -> Result<(), RuntimeError> {
        let Some((source, pulled, _)) = lazy_tail_request(array, None) else {
            return Ok(());
        };
        let ValueView::LazyList(list) = source.view() else {
            return Ok(());
        };
        self.async_state.next_gather_reads_values = list.coroutine.is_some();
        let all = self.force_lazy_list_vm(&list);
        self.async_state.next_gather_reads_values = false;
        let all = all?;
        let fresh = all.get(pulled..).map(<[Value]>::to_vec).unwrap_or_default();
        // A generator that answers a Failure throws it when the array reaches
        // that element, as rakudo's sequence does (#19344).
        for value in &fresh {
            crate::vm::vm_var_ops::throw_if_failure(value)?;
        }
        // An element the tail hands a typed array is checked as a store of it
        // is: `my Int @a = lazy gather { take 'x' }` fails at `@a[0]`.
        self.check_lazy_tail_element_types(array, &fresh)?;
        let fresh = self.array_store_elements(fresh);
        append_from_lazy_tail(array, pulled, fresh, true);
        Ok(())
    }

    /// Reify a lazy-tailed array (or a container holding one) far enough for
    /// a positional subscript `index` to read from `items`. An index with no
    /// finite bound (a lazy index list) reifies the whole array, as the
    /// subscript of an array-context `LazyList` forces it; a computed one
    /// (`*-1`) reifies nothing.
    // Cost: O(1) for an array without a tail; otherwise as `reify_array_to` /
    // `reify_array_all`, plus O(k) to bound a k-leaf index list.
    pub(crate) fn reify_array_for_index(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<(), RuntimeError> {
        let array = match target.view() {
            ValueView::ContainerRef(_) => target.deref_container(),
            _ => target.clone(),
        };
        if !array
            .with_array_inplace(|data, _| data.is_lazy())
            .unwrap_or(false)
        {
            return Ok(());
        }
        let index = &crate::vm::vm_positional_index_key::positional_index_as_int(index.clone());
        match crate::vm::vm_helpers_lazy::index_list_needed(index) {
            Some(n) => self.reify_array_to(&array, n),
            // A computed index (`*-1`) asks the array's `.elems`, which a lazy
            // array refuses, as rakudo's does: nothing to reify for it.
            None if matches!(index.view(), ValueView::Sub(_)) => Ok(()),
            None => self.reify_array_all(&array),
        }
    }

    /// Elements `from..needed` of a lazy source, pulled as little as its kind
    /// allows (the same dispatch as `force_lazy_list_for_index`).
    // Cost: O(needed - from) for the copy, plus what producing them costs; a
    // source with no incremental pull is forced whole.
    fn lazy_source_window(
        &mut self,
        list: &LazyList,
        from: usize,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        // The elements are all there (`lazy 1..9`): forcing would copy each.
        if list.is_cache_only()
            && let Some(all) = list
                .cache
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .as_deref()
        {
            if needed >= all.len() {
                list.mark_exhausted();
            }
            let end = needed.min(all.len());
            return Ok(all
                .get(from..end)
                .map(<[Value]>::to_vec)
                .unwrap_or_default());
        }
        let prefix = if list.scan_spec.is_some() {
            self.force_scan_lazy_list(list, needed)?
        } else if list.coroutine.is_some()
            || list.lazy_pipe.is_some()
            || list.sequence_spec.is_some()
            || list.closure_seq.is_some()
            || list.cat_pull.is_some()
        {
            // An array stores each element as it gets it (#24237).
            self.async_state.next_gather_reads_values = list.coroutine.is_some();
            let window = self.force_lazy_list_vm_window(list, from, needed);
            self.async_state.next_gather_reads_values = false;
            return window;
        } else {
            self.force_lazy_list_vm(list)?
        };
        let end = needed.min(prefix.len());
        Ok(prefix
            .get(from..end)
            .map(<[Value]>::to_vec)
            .unwrap_or_default())
    }

    /// The element store of an `Array` applied to elements pulled from its
    /// tail: a `Nil` decays to the element default and each element is
    /// itemized (ADR-0040), as every other array store does. The source hands
    /// out bare values: it is a `Seq`'s source too.
    // Cost: O(k), k = elements.
    fn array_store_elements(&mut self, fresh: Vec<Value>) -> Vec<Value> {
        // (The source can hand out containers: `my @w = @lazy.values`.)
        let fresh = fresh.into_iter().map(Value::into_deref).collect();
        crate::vm::vm_helpers_lazy::itemize_lazy_array_elements(self.decay_nil_vec_elements(fresh))
    }
}

/// The array's tail source, how many elements it has pulled, and how many
/// more elements reaching `n` takes; `None` when there is nothing to pull.
// Cost: O(1).
fn lazy_tail_request(array: &Value, n: Option<usize>) -> Option<(Value, usize, usize)> {
    // Another thread may be appending to the array (`append_from_lazy_tail`).
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
    array
        .with_array_inplace(|data, _| {
            let tail = data.lazy_tail.as_deref().filter(|tail| !tail.done)?;
            let missing = match n {
                Some(n) => n.checked_sub(data.len()).filter(|m| *m > 0)?,
                None => usize::MAX,
            };
            Some((tail.source.clone(), tail.pulled, missing))
        })
        .flatten()
}

/// Append `fresh`, pulled from the tail after its first `pulled`
/// elements, unless the user code that produced them already replaced or
/// advanced the tail. `exhausted` drops the tail.
// Cost: O(k), k = fresh elements.
fn append_from_lazy_tail(array: &Value, pulled: usize, fresh: Vec<Value>, exhausted: bool) {
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
    array.with_array_inplace(|data, _| {
        let Some(tail) = data.lazy_tail.as_deref_mut() else {
            return;
        };
        // `fresh` holds the source's elements `pulled..pulled + len`. A
        // generator that reads its own array (`my @h = 0, {@h[$++] + 1}
        // ... *`) reifies it again while running, so the tail may have
        // advanced past `pulled` already: only the rest is new.
        if tail.done || tail.pulled < pulled {
            return;
        }
        let skip = tail.pulled - pulled;
        if skip > fresh.len() {
            return;
        }
        tail.pulled = pulled + fresh.len();
        if exhausted {
            // The source is released; the array is eager from now on.
            tail.done = true;
            tail.source = Value::NIL;
        }
        data.extend(fresh.into_iter().skip(skip));
    });
}

impl Interpreter {
    /// Type-check the elements `fresh` the lazy tail of `array` hands it, as a
    /// store of them is checked; a failure names the variable the array was
    /// stored into, as rakudo's container descriptor does (#20160).
    // Cost: O(k) type checks, k = elements.
    fn check_lazy_tail_element_types(
        &mut self,
        array: &Value,
        fresh: &[Value],
    ) -> Result<(), RuntimeError> {
        let name = array
            .with_array_inplace(|data, _| data.lazy_tail.as_deref().and_then(|tail| tail.name))
            .flatten();
        match name {
            Some(name) => self.check_named_array_element_types(array, fresh, name.as_str()),
            None => self.check_array_value_element_types(array, fresh),
        }
    }
}

impl Interpreter {
    /// The lazy list an `Array` with a lazy tail reads its *elements* as: its
    /// reified prefix followed by the source's elements past the ones already
    /// taken. The readers that already answer a lazy list (`map`, `grep`,
    /// iteration, slips, reductions, sequence seeds) take it in place of the
    /// array. It is a plain list: a question about the array itself (its
    /// rendering, `default`, `of`, the type a refusal names) is answered by
    /// the array (ADR-19760 §6, Option C). `None` for any value without a
    /// tail.
    ///
    /// The view is a fresh list each time, so it shares no pull position with
    /// the array: what it pulls lands in the source's cache, where the array's
    /// own `reify_array_to` finds it again.
    // Cost: O(n) to copy the n reified elements, plus O(1).
    pub(crate) fn lazy_array_view(array: &Value) -> Option<Value> {
        let (prefix, source, pulled) = array
            .with_array_inplace(|data, _| {
                let tail = data.lazy_tail.as_deref().filter(|tail| !tail.done)?;
                Some((data.to_vec(), tail.source.clone(), tail.pulled))
            })
            .flatten()?;
        let lazy_marked = matches!(source.view(), ValueView::LazyList(ll) if ll.is_lazy_marked());
        let rest = if pulled == 0 {
            source
        } else {
            let mut skip = crate::value::LazyList::new_adaptor_pipe(
                source,
                Value::NIL,
                crate::value::PipeAdaptor::Skip { remaining: pulled },
            );
            if lazy_marked {
                skip.mark_lazy();
            }
            Value::lazy_list(crate::gc::Gc::new(skip))
        };
        let parts = if prefix.is_empty() {
            vec![rest]
        } else {
            vec![Value::real_array(prefix), rest]
        };
        Some(Self::lazy_concat_pipe(parts))
    }
}

/// A fresh `Array` whose elements all still come from the lazy `source`
/// (ADR-19760 D3, [`Value::lazy_tailed_array`]), stored into the `@`
/// variable `name`, which a reified element's type-check failure names
/// (#20160).
// Cost: O(1).
pub(crate) fn named_lazy_tailed_array(source: Value, name: &str) -> Value {
    let array = Value::lazy_tailed_array(source);
    array.with_array_inplace(|data, _| {
        if let Some(tail) = data.lazy_tail.as_deref_mut() {
            tail.name = Some(crate::symbol::Symbol::intern(name));
        }
    });
    array
}

/// A method call on an `Array` with a lazy tail is answered by the lazy
/// view of the array ([`crate::runtime::Interpreter::lazy_array_view`]), which the lazy step
/// (ADR-13891) already answers as rakudo answers a lazy array. Identity
/// and the mutators stay with the array itself: the view is a copy.
/// `None` when `target` keeps its own dispatch.
// Cost: O(1) for an array without a tail; O(n) to build the view
// otherwise, n = reified elements.
pub(crate) fn lazy_array_receiver_view(target: &Value, method: &str) -> Option<Value> {
    // A metamethod (`.^name`, `.^methods`) asks the array's own type.
    if method.starts_with('^') {
        return None;
    }
    if matches!(
        method,
        "WHICH"
            // `List.sink` is a no-op: sinking a lazy array never forces it.
            | "sink"
            // `.list` of an Array is that Array.
            | "list"
            | "WHERE"
            | "VAR"
            | "WHAT"
            | "HOW"
            // Renders as the array: `[...]`.
            | "say"
            | "note"
            | "isa"
            | "does"
            | "can"
            | "push"
            | "append"
            | "pop"
            | "shift"
            | "unshift"
            | "prepend"
            | "splice"
            // Refused, and the refusal names the array's own type.
            | "rotate"
            | "sort"
            | "STORE"
            | "BIND-POS"
            | "ASSIGN-POS"
            | "DELETE-POS"
    ) {
        return None;
    }
    if hands_out_elements(method) {
        return lazy_array_cells(target);
    }
    crate::runtime::Interpreter::lazy_array_view(target)
}

/// The arguments of the routine form `name` (`map(&f, @a)`, `flat(@a, 3)`)
/// with each `Array` that has a lazy tail replaced by the lazy list of its
/// elements. `flat` descends into every argument that is no item; the others
/// (`&matcher, +values`) into their only list.
// Cost: O(a), a = arguments; O(r) more for a list read by value, r = elements
// the array already holds.
pub(crate) fn lazy_arrays_as_lists(name: &str, mut args: Vec<Value>) -> Vec<Value> {
    let is_flat = name == "flat";
    let first = usize::from(matches!(name, "map" | "grep" | "first"));
    let lists = args
        .iter()
        .skip(first)
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .count();
    if !is_flat && lists != 1 {
        return args;
    }
    let method_args = args.first().cloned().into_iter().collect::<Vec<_>>();
    for arg in args.iter_mut().skip(first) {
        let is_item = matches!(arg.view(), ValueView::Array(_, kind) if kind.is_itemized());
        if has_lazy_tail(arg) && (!is_item || is_flat && lists == 1) {
            let elements = lazy_receiver_elements(arg, name, &method_args);
            if let Some(elements) = elements {
                *arg = elements;
            }
        }
    }
    args
}

/// [`lazy_array_receiver_view`] for a call with `args`: a `.map` or `.flatmap` whose callback
/// only reads the element gets the values, which costs no container for each.
// Cost: as `lazy_array_receiver_view`, plus O(p + n) for a `.map`, p =
// parameters and n = instructions of the callback.
fn lazy_receiver_elements(target: &Value, method: &str, args: &[Value]) -> Option<Value> {
    if matches!(method, "map" | "flatmap")
        && let [callback] = args
        && !crate::runtime::callback_containers::map_callback_takes_containers(callback)
    {
        return crate::runtime::Interpreter::lazy_array_view(target);
    }
    lazy_array_receiver_view(target, method)
}

/// Whether `method` answers elements of its receiver, or passes them to a
/// callback, so that a write to one reaches the array.
// Cost: O(1).
fn hands_out_elements(method: &str) -> bool {
    matches!(
        method,
        "values"
            | "Seq"
            | "kv"
            | "pairs"
            | "map"
            | "flatmap"
            | "grep"
            | "first"
            | "head"
            | "skip"
            | "lazy"
            | "rotor"
            | "batch"
            | "flat"
            | "iterator"
    )
}

/// The elements of an `Array` with a lazy tail as their containers, read one
/// at a time ([`crate::value::PipeAdaptor::ArrayCells`]). `None` for any value without a
/// tail.
// Cost: O(1).
pub(crate) fn lazy_array_cells(array: &Value) -> Option<Value> {
    let lazy_marked = array
        .with_array_inplace(|data, _| {
            let tail = data.lazy_tail.as_deref().filter(|tail| !tail.done)?;
            Some(matches!(tail.source.view(), ValueView::LazyList(ll) if ll.is_lazy_marked()))
        })
        .flatten()?;
    let mut cells = crate::value::LazyList::new_adaptor_pipe(
        array.clone(),
        Value::NIL,
        crate::value::PipeAdaptor::ArrayCells,
    );
    if lazy_marked {
        cells.mark_lazy();
    }
    Some(Value::lazy_list(crate::gc::Gc::new(cells)))
}

impl Interpreter {
    /// The receiver a mutating-lane method call on `target` runs on, when
    /// `target` is an `Array` with a lazy tail. `push`/`pop`/`append` need
    /// the end of the array and refuse, as rakudo does. `shift` and a
    /// `splice` with a bounded extent reify what they remove and then edit
    /// the reified prefix of the array itself; `unshift`/`prepend` edit the
    /// prefix as it is. Any other method reads the lazy view. A value with no
    /// tail is returned as it is.
    // Cost: O(1) without a tail; otherwise as `reify_array_to`, or O(n) to
    // build the view, n = reified elements.
    pub(crate) fn lazy_tail_mut_receiver(
        &mut self,
        target: Value,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (lazy, done) = target
            .with_array_inplace(|data, _| (data.is_lazy(), data.lazy_tail_done()))
            .unwrap_or((false, false));
        if done {
            return Ok(settled_lazy_array(target));
        }
        if !lazy {
            return Ok(target);
        }
        let action = match method {
            "push" => Some("push to"),
            "pop" => Some("pop from"),
            "append" => Some("append to"),
            "List" => Some(".List"),
            _ => None,
        };
        if let Some(action) = action {
            return Err(RuntimeError::cannot_lazy_with_action(action, "Array"));
        }
        match method {
            "unshift" | "prepend" => Ok(target),
            // `.eager` reifies the whole array and answers it, eager.
            "eager" => {
                self.reify_array_all(&target)?;
                Ok(match target.view() {
                    ValueView::Array(data, _) => {
                        Value::array_with_kind(data.clone(), crate::value::ArrayKind::Array)
                    }
                    _ => target,
                })
            }
            // These answer an Array of the same shape, so they read all of it.
            "deepmap" | "duckmap" => {
                self.reify_ending_lazy_array(&target)?;
                if crate::vm::has_lazy_tail(&target) {
                    return Ok(lazy_array_receiver_view(&target, method).unwrap_or(target));
                }
                Ok(settled_lazy_array(target))
            }
            "shift" => {
                self.reify_array_to(&target, 1)?;
                Ok(target)
            }
            "splice" => {
                let bound = match args {
                    [start, count, ..] => start
                        .as_int()
                        .zip(count.as_int())
                        .and_then(|(s, c)| usize::try_from(s.checked_add(c)?).ok()),
                    _ => None,
                };
                let Some(bound) = bound else {
                    return Err(RuntimeError::cannot_lazy(method));
                };
                self.reify_array_to(&target, bound)?;
                Ok(target)
            }
            _ => Ok(lazy_receiver_elements(&target, method, args).unwrap_or(target)),
        }
    }
}

impl Interpreter {
    /// The container of element `index` of the lazy list `list`, when its
    /// elements are containers (`@lazy.values[2]`). `None` for anything else.
    // Cost: O(1) to decline; else as pulling the list up to that element.
    pub(super) fn lazy_list_element_cell(
        &mut self,
        list: &Value,
        index: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !matches!(list.view(), ValueView::LazyList(_)) {
            return Ok(None);
        }
        let Some(position) = index.as_int().and_then(|i| usize::try_from(i).ok()) else {
            return Ok(None);
        };
        let element = self.pull_source_element(list, position)?;
        Ok(element.filter(Value::is_container_ref))
    }
}

/// The receiver the lazy step's pulls see, for a call made on `original`
/// that now reads as `target`: an `Array` read through its lazy view
/// stays the receiver, so a pull answers its identity questions
/// (rendering, `default`, `of`, the type a refusal names) from the array
/// and its elements from the view (ADR-19760 §6). Any other call's
/// receiver is `target`.
// Cost: O(1).
pub(crate) fn lazy_step_receiver<'a>(original: &'a Value, target: &'a Value) -> &'a Value {
    if matches!(original.view(), ValueView::Array(..))
        && matches!(target.view(), ValueView::LazyList(_))
    {
        original
    } else {
        target
    }
}

impl Interpreter {
    /// Before a positional element store `@name[index] = value` or
    /// `@name[index]++` (the index on top of the stack): reify the variable's lazy tail far enough for the
    /// index. A variable that holds no lazy-tailed array is left alone.
    // Cost: O(1) without a tail; otherwise as `reify_array_for_index`.
    pub(crate) fn reify_named_root_for_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let Some(index) = self.stack.last().cloned() else {
            return Ok(());
        };
        let root = match target_slot {
            Some(slot) => self.locals.get(slot as usize).cloned(),
            None => self
                .env()
                .get(crate::vm::vm_value_helpers::const_str(code, name_idx))
                .cloned(),
        };
        match root {
            Some(root) => self.reify_array_for_index(&root, &index),
            None => Ok(()),
        }
    }
}

/// An array whose lazy tail is exhausted, as the eager `Array` it now is:
/// a handle that still carries the `Lazy` kind is re-tagged. Any other
/// value is returned as it is.
// Cost: O(1).
pub(crate) fn settled_lazy_array(value: Value) -> Value {
    match value.view() {
        ValueView::Array(data, crate::value::ArrayKind::Lazy) if data.lazy_tail_done() => {
            Value::array_with_kind(data.clone(), crate::value::ArrayKind::Array)
        }
        _ => value,
    }
}

/// Whether a Slip's `items` are the one-item Slip `|` makes of a lazy
/// list an `@` store keeps lazy (`my @a = |(1..*)`, see
/// `exec_make_slip_op`): the store makes that list the array's tail.
// Cost: O(1).
pub(crate) fn is_lazy_array_slip(items: &[Value]) -> bool {
    matches!(
        items,
        [only] if matches!(only.view(), ValueView::LazyList(l) if l.preserve_lazy_on_array_assign())
    )
}
