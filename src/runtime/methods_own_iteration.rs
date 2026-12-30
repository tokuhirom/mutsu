//! `Any`'s methods on a receiver that brings its own `iterator` or `list`
//! (ADR-11276 §9.148).
//!
//! Rakudo writes `Any`'s list methods on top of `self.iterator` (`head`,
//! `map`, `sort`, `sum`, ...) or `self.list` (`join`, `elems`, `kv`, `flat`,
//! ...), and `Any.iterator` is `self.list.iterator`. So a receiver that
//! declares `iterator` answers the first group from its elements, and one that
//! declares `list` answers both groups from its list; neither needs to compose
//! `Iterable`. The method sets were measured against Rakudo 2026.09 on a plain
//! class declaring only `iterator` and on one declaring only `list`.
//!
//! The built-in classes mutsu keeps as an instance follow the same rule:
//! `Backtrace` and a buffer-backed `CArray` have a `list` of their own, an
//! `IterationBuffer` an `iterator`. A receiver that declares the method itself
//! is not redirected.

use super::*;

use crate::builtins::method_table::ANY_VIA_ITERATOR as VIA_ITERATOR;

/// `Any`'s methods that read `self.list` (besides those of [`VIA_ITERATOR`],
/// which reach it through `Any.iterator`).
const VIA_LIST: [&str; 21] = [
    "join",
    "elems",
    "reverse",
    "kv",
    "pairs",
    "keys",
    "Array",
    "List",
    "list",
    "cache",
    "eager",
    "flat",
    "Slip",
    "classify",
    "categorize",
    "combinations",
    "permutations",
    "end",
    "antipairs",
    "maxpairs",
    "minpairs",
];

/// The methods of a `Range`/`Seq` subclass that read the subclass's own `list`
/// when it declares one (see [`Interpreter::payload_instance_reads_own_list`]).
const PAYLOAD_LIST_METHODS: [&str; 5] = ["join", "Array", "List", "pick", "Str"];

/// Where a receiver's elements come from.
enum Source {
    /// Its own `iterator`: the [`VIA_ITERATOR`] methods, and when it is
    /// `Iterable`, `flat` (the role declares it on the iterator) and the
    /// methods that iterate what they classify.
    Iterator { iterable: bool },
    /// Its own `list`: those and the [`VIA_LIST`] methods.
    List,
}

impl Source {
    /// Whether `method` reads the elements this source gives.
    // Cost: O(m), m = names in the two sets.
    fn reads(&self, method: &str) -> bool {
        match self {
            Source::Iterator { iterable } => {
                VIA_ITERATOR.contains(&method)
                    || (*iterable && matches!(method, "flat" | "classify" | "categorize"))
            }
            // `Any.iterator` is `self.list.iterator`.
            Source::List => {
                method == "iterator"
                    || VIA_ITERATOR.contains(&method)
                    || VIA_LIST.contains(&method)
                    || PAYLOAD_LIST_METHODS.contains(&method)
            }
        }
    }
}

impl Interpreter {
    /// Whether `Any`'s `method` on an instance of the user class `class` reads
    /// the class's own `iterator` or `list` ([`Self::own_iteration_view`]
    /// answers it), so the method table must not answer it as one item.
    // Cost: memoized method probes plus O(m), m = names in the two sets.
    pub(crate) fn own_iteration_reads(&mut self, class: &str, method: &str) -> bool {
        !self.has_user_method(class, method)
            && self
                .class_source(class)
                .is_some_and(|source| source.reads(method))
    }

    /// Whether `method` on `target`, an instance of an `is Range` / `is Seq`
    /// subclass, reads the subclass's own `iterator` (`Range.list` is
    /// `self.iterator`-based) rather than the range or seq it carries.
    // Cost: O(m) name scan plus memoized method probes, m = names in the set.
    pub(crate) fn payload_instance_lists_own_iterator(
        &mut self,
        target: &Value,
        method: &str,
    ) -> bool {
        if !list_method_via_own_iterator(method)
            || !crate::builtins::native_base::has_iterable_payload(target)
        {
            return false;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        let class = class_name.resolve();
        self.has_user_method(&class, "iterator")
            && !self.has_user_method(&class, "list")
            && !self.has_user_method(&class, method)
    }

    /// Whether `method` on `target`, an instance of an `is Range` / `is Seq`
    /// subclass that declares `list` (and no `iterator`), reads that `list`
    /// rather than the range or seq it carries: `Range.join` / `.Array` /
    /// `.List` / `.pick` / `.Str` are written on `self.list` (#16022; measured
    /// against Rakudo 2026.09).
    // Cost: O(m) name scan plus memoized method probes, m = names in the set.
    pub(crate) fn payload_instance_reads_own_list(
        &mut self,
        target: &Value,
        method: &str,
    ) -> bool {
        if !PAYLOAD_LIST_METHODS.contains(&method)
            || !crate::builtins::native_base::has_iterable_payload(target)
        {
            return false;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        let class = class_name.resolve();
        self.has_user_method(&class, "list")
            && !self.has_user_method(&class, "iterator")
            && !self.has_user_method(&class, method)
    }


    /// Whether `target` is buffer-backed storage whose class declares its own
    /// `list` (upstream's `CArray`), so `Any`'s `method` reads that `list`
    /// ([`Self::own_iteration_view`] answers it) and no native entry may.
    // Cost: O(m) name scan plus memoized method probes, m = names in the two sets.
    pub(crate) fn buf_own_list_reads(&mut self, target: &Value, method: &str) -> bool {
        if !VIA_ITERATOR.contains(&method)
            && !VIA_LIST.contains(&method)
            && !matches!(method, "flat" | "iterator")
        {
            return false;
        }
        let Some((class, _)) = crate::value::value_buf::buf_target(target) else {
            return false;
        };
        let class = class.resolve();
        !self.types.mixin_composes_method(target, method)
            && !self.has_user_method(&class, method)
            && self.has_user_method(&class, "list")
    }

    /// The method of `target`'s own class that `method` reads the elements
    /// from, `target` being an instance of a user quant-hash class:
    /// `Bag.list` is written on `pairs`, `List` and `Array` on `list`.
    // Cost: O(1) to decline by the name, else memoized method probes.
    pub(crate) fn quanthash_own_list_source(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<&'static str> {
        if !matches!(method, "list" | "List" | "Array") || target.is_lazy_match_value() {
            return None;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !attributes.contains_key(crate::symbol::wk::baggy_data()) {
            return None;
        }
        let class = class_name.resolve();
        if self.has_user_method(&class, method) {
            return None;
        }
        ["list", "pairs"]
            .into_iter()
            .find(|source| self.has_user_method(&class, source))
    }

    /// The answer of `minpairs` or `maxpairs` on an instance of a user
    /// quant-hash class that declares its own `pairs`, which these methods are
    /// written on, rather than the elements the instance carries.
    // Cost: O(1) to decline (memoized method probes); else that `pairs` plus
    // `dispatch_minmaxpairs`'s own cost.
    fn own_pairs_view(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "minpairs" | "maxpairs") || target.is_lazy_match_value() {
            return None;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !attributes.contains_key(crate::symbol::wk::baggy_data()) {
            return None;
        }
        let class = class_name.resolve();
        if !self.has_user_method(&class, "pairs") || self.has_user_method(&class, method) {
            return None;
        }
        if !self.types.class_is_setty(&class) {
            return Some(self.dispatch_minmaxpairs(target.clone(), method, None));
        }
        Some(self.call_method_with_values(target.clone(), "pairs", Vec::new()))
    }

    /// The answer of `method` for a receiver with its own `iterator` or `list`,
    /// redispatched on its elements; `None` when `method` reads neither, the
    /// receiver has neither, or it declares `method` itself.
    // Cost: O(1) to decide (short list scans and memoized method probes);
    // O(n) to collect n elements, plus the method on them.
    pub(super) fn own_iteration_view(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if args.is_empty()
            && let Some(answer) = self.own_pairs_view(target, method)
        {
            return Some(answer);
        }
        if args.is_empty()
            && let Some(source) = self.quanthash_own_list_source(target, method)
        {
            let elements = self.call_method_with_values(target.clone(), source, Vec::new());
            return Some(elements.and_then(|e| self.call_method_with_values(e, method, Vec::new())));
        }
        if !VIA_ITERATOR.contains(&method)
            && !VIA_LIST.contains(&method)
            && !PAYLOAD_LIST_METHODS.contains(&method)
            && !matches!(method, "flat" | "iterator")
        {
            return None;
        }
        let source = self.iteration_source(target, method)?;
        // `Range.list` / `Seq.list` read `self.iterator`, so a subclass with its
        // own `iterator` answers the `self.list` methods from it too (#15361).
        let payload_reads_iterator = matches!(source, Source::Iterator { .. })
            && list_method_via_own_iterator(method)
            && crate::builtins::native_base::has_iterable_payload(target);
        if !source.reads(method) && !payload_reads_iterator {
            return None;
        }
        self.redispatch_on_elements(target, &source, method, args)
    }

    /// `Any`'s `method` as the last candidate behind a method of that name the
    /// class of `target` declares (`method map(|c) { nextsame }`): it reads the
    /// class's own `iterator` or `list` as if the class had no `method`.
    /// `None` when it reads neither.
    // Cost: O(m) name scan plus memoized method probes, m = names in the two
    // sets; then that of `method` on the elements.
    pub(super) fn own_iteration_base(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method == "list" || !VIA_ITERATOR.contains(&method) && !VIA_LIST.contains(&method) {
            return None;
        }
        if target.is_lazy_match_value() || crate::builtins::native_base::has_iterable_payload(target)
        {
            return None;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if attributes.contains_key(crate::symbol::wk::array_storage())
            || attributes.contains_key(crate::symbol::wk::baggy_data())
            || crate::value::value_buf::buf_target(target).is_some()
        {
            return None;
        }
        let class = class_name.resolve();
        let source = if VIA_ITERATOR.contains(&method) && self.has_user_method(&class, "iterator") {
            Source::Iterator {
                iterable: self.class_does_role(&class, "Iterable"),
            }
        } else {
            self.class_source(&class)?
        };
        if !source.reads(method) {
            return None;
        }
        self.redispatch_on_elements(target, &source, method, args)
    }

    /// `method` called on the elements `source` gives for `target`.
    // Cost: O(1) for an `iterator` source, which the method pulls, O(n), n =
    // elements, for a `list` source; plus the method on them.
    fn redispatch_on_elements(
        &mut self,
        target: &Value,
        source: &Source,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // An `Iterable` object that says it is lazy is not read to its end.
        if method == "classify"
            && let ValueView::Instance { class_name, .. } = target.view()
            && self.has_user_method_including_role(class_name.as_str(), "is-lazy")
        {
            match self.call_method_with_values(target.clone(), "is-lazy", Vec::new()) {
                Ok(lazy) if lazy.truthy() => {
                    return Some(Err(RuntimeError::cannot_lazy_with_action(
                        method,
                        "Hash[Mu,Mu,Any]",
                    )));
                }
                Ok(_) => {}
                Err(err) => return Some(Err(err)),
            }
        }
        let elements = match self.buf_callback_elements(target, method, args) {
            Some(elements) => Ok(elements),
            None => self.own_elements(target, source),
        };
        let elements = match elements {
            Ok(elements) => elements,
            Err(err) => return Some(Err(err)),
        };
        // `.head(n)` / `.first` pull only the prefix they need from the Seq.
        let elements = match self.take_seq_prefix(&elements, method, args) {
            Ok(Some(prefix)) if Self::is_lazy_head_result(&prefix, method, args) => {
                return Some(Ok(prefix));
            }
            Ok(Some(prefix)) => prefix,
            Ok(None) => elements,
            Err(err) => return Some(Err(err)),
        };
        Some(self.call_method_with_values(elements, method, args.to_vec()))
    }

    /// The source of a user class's elements: its own `list`, else its own
    /// `iterator`.
    // Cost: memoized method probes.
    fn class_source(&mut self, class: &str) -> Option<Source> {
        if self.has_user_method(class, "list") {
            return Some(Source::List);
        }
        self.has_user_method(class, "iterator")
            .then(|| Source::Iterator {
                iterable: self.class_does_role(class, "Iterable"),
            })
    }

    /// Whether `target` brings its own `iterator` or `list` for `method`.
    // Cost: O(1) plus memoized method probes.
    fn iteration_source(&mut self, target: &Value, method: &str) -> Option<Source> {
        // A buffer's elements are its own; it declares `elems`, `list` and
        // the other `self.list` methods itself.
        if let Some((class, _)) = crate::value::value_buf::buf_target(target) {
            // `deepmap` rebuilds a buffer with its own type (`Any.deepmap` on
            // the buffer itself, #21538), so it is not redispatched on the
            // elements.
            if method == "deepmap"
                || self.types.mixin_composes_method(target, method)
                || self.has_user_method(class.as_str(), method)
            {
                return None;
            }
            // A buffer-backed class that declares its own `list` (upstream's
            // `CArray`) answers `Any`'s `self.list` methods from it too.
            if self.has_user_method(class.as_str(), "list") {
                return Some(Source::List);
            }
            return Some(Source::Iterator { iterable: true });
        }
        match target.view() {
            ValueView::Mixin(..) => (self.types.mixin_composes_method(target, "iterator")
                && !self.types.mixin_composes_method(target, method))
            .then_some(Source::Iterator { iterable: false }),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                // An `is Array`/`is List` subclass iterates its storage
                // (`positional_subclass_iteration_source`).
                if attributes.contains_key(crate::symbol::wk::array_storage()) {
                    return None;
                }
                let class = class_name.resolve();
                if self.has_user_method(&class, method) {
                    return None;
                }
                // A number, a string or a date has a `Str` of its own, which
                // reads no `list`.
                if matches!(method, "Str" | "Stringy" | "gist")
                    && (crate::value::numeric_payload::native_base_payload(target).is_some()
                        || attributes.contains_key(crate::value::temporal_core::DATE_MARK)
                        || attributes.contains_key(crate::value::temporal_core::DATETIME_MARK))
                {
                    return None;
                }
                // `Mu.Str` names the object: only a `Range` or a `Seq` joins
                // what its `list` answers.
                if method == "Str" && !crate::builtins::native_base::has_iterable_payload(target) {
                    return None;
                }
                // `Backtrace.Str` is `.nice`, a row of its own (refused above).
                if class == "Backtrace" {
                    return Some(Source::List);
                }
                // A `Range`/`Seq` subclass keeps the base type's own `iterator`
                // (the carried range or sequence), so declaring only `list`
                // redirects the `self.list` methods but not those that read
                // `self.iterator` (`map`, `grep`, `sort`, ..., #16022).
                if crate::builtins::native_base::has_iterable_payload(target)
                    && !self.has_user_method(&class, "iterator")
                    && !VIA_LIST.contains(&method)
                    && !PAYLOAD_LIST_METHODS.contains(&method)
                {
                    return None;
                }
                if crate::runtime::nqp_ops_list::is_iteration_buffer(target) {
                    return Some(Source::Iterator { iterable: false });
                }
                // `Any`'s `Seq`/`map`/`head`/... read `self.iterator`, so a
                // class that declares both gives its `iterator` the say
                // (BinaryHeap's `method list { self.Seq.list }` would
                // otherwise recurse through its own `list`).
                if VIA_ITERATOR.contains(&method) && self.has_user_method(&class, "iterator") {
                    return Some(Source::Iterator {
                        iterable: self.class_does_role(&class, "Iterable"),
                    });
                }
                self.class_source(&class)
            }
            _ => None,
        }
    }

    /// The elements `source` gives for `target`, as a `List`.
    // Cost: O(1) for an `iterator` source (pulled on demand by the consumer),
    // O(n), n = elements, for a `list` source.
    fn own_elements(&mut self, target: &Value, source: &Source) -> Result<Value, RuntimeError> {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        {
            if class_name == crate::sym!("Backtrace") {
                return Ok(attributes
                    .as_map()
                    .get("frames")
                    .cloned()
                    .unwrap_or_else(|| Value::array(Vec::new())));
            }
            if crate::runtime::nqp_ops_list::is_iteration_buffer(target) {
                let items = match attributes
                    .as_map()
                    .get(crate::runtime::nqp_ops_list::iteration_buffer_items_key())
                    .map(Value::view)
                {
                    Some(ValueView::Array(values, ..)) => values.to_vec(),
                    Some(ValueView::Seq(values)) => values.to_vec(),
                    Some(ValueView::Slip(values)) => values.to_vec(),
                    _ => Vec::new(),
                };
                return Ok(Value::array(items));
            }
        }
        match source {
            Source::List => {
                let list = self.call_method_with_values(target.clone(), "list", Vec::new())?;
                Ok(Value::array(crate::runtime::utils::value_to_list(&list)))
            }
            Source::Iterator { .. } if crate::value::value_buf::buf_target(target).is_some() => {
                let list = self.call_method_with_values(target.clone(), "list", Vec::new())?;
                Ok(Value::array(crate::runtime::utils::value_to_list(&list)))
            }
            // The class's own `iterator` becomes a deferred `Seq` over it, as
            // `Seq.new($iterator)`: Rakudo's `Any.map`/`head`/... pull from
            // `self.iterator` on demand, so an iterator that never ends
            // (`is-lazy`) must not be drained up front.
            Source::Iterator { .. } => {
                let iterator = if let Some(result) =
                    self.dispatch_mixin_method_call(target, "iterator", Vec::new())
                {
                    result?
                } else {
                    self.try_compiled_method_or_interpret(target.clone(), "iterator", vec![])?
                };
                let seq = self.try_native_seq_construct(&[iterator]);
                if let ValueView::Seq(body) = seq.view() {
                    // Ask the user iterator its `is-lazy`, so `.head(n)` pulls
                    // only `n` items from one that never ends.
                    self.resolve_seq_iterator_laziness(&body)?;
                }
                Ok(seq)
            }
        }
    }
}

// Cost: O(m), m = names in the set.
fn list_method_via_own_iterator(method: &str) -> bool {
    matches!(method, "list" | "List" | "Array" | "join")
}
