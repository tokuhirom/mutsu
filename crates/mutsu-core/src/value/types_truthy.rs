use super::*;

impl Value {
    /// Whether a Range yields anything: its first element, past an excluded
    /// start, is not beyond the end.
    // Cost: O(1) for numbers; O(n) for strings, n = their length.
    fn range_has_element(&self) -> bool {
        let (start, end, excl_start, excl_end) = match self.view() {
            ValueView::Range(a, b) => (Value::int(a), Value::int(b), false, false),
            ValueView::RangeExcl(a, b) => (Value::int(a), Value::int(b), false, true),
            ValueView::RangeExclStart(a, b) => (Value::int(a), Value::int(b), true, false),
            ValueView::RangeExclBoth(a, b) => (Value::int(a), Value::int(b), true, true),
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => ((**start).clone(), (**end).clone(), excl_start, excl_end),
            _ => return true,
        };
        let is_nan = |v: &Value| v.as_num().is_some_and(f64::is_nan);
        if is_nan(&start) || is_nan(&end) {
            return false;
        }
        // An open end has no bound.
        if matches!(end.view(), ValueView::Whatever) {
            return true;
        }
        let order = super::compare::compare_values(&start, &end);
        if order >= 0 {
            return order == 0 && !excl_start && !excl_end;
        }
        if !excl_start {
            return true;
        }
        let first = match super::rat_parts::to_big_rat_parts(&start) {
            Some((n, d)) => crate::value::make_big_rat(n + &d, d),
            None => match start.view() {
                ValueView::Num(n) => Value::num(n + 1.0),
                ValueView::Str(s) => Value::str(super::str_increment::string_succ(&s)),
                _ => return true,
            },
        };
        let order = super::compare::compare_values(&first, &end);
        order < 0 || (order == 0 && !excl_end)
    }

    /// Check if this Failure instance is handled.
    /// Returns true if handled, false otherwise.
    /// Panics if called on a non-Failure.
    pub fn is_failure_handled(&self) -> bool {
        if let ValueView::Instance {
            class_name,
            attributes,
            id,
            ..
        } = self.view()
            && crate::value::failure_class::is_failure_class(class_name)
        {
            // Check the global registry first (shared across clones)
            if let Some(handled) = super::is_failure_handled(id) {
                return handled;
            }
            // Fall back to the attribute
            attributes
                .as_map()
                .get(crate::sym!("handled"))
                .is_some_and(|v| v.truthy())
        } else {
            false
        }
    }

    /// Mark this Failure as handled in the global registry.
    pub fn mark_failure_handled(&self) {
        // The header peek answers as the `Instance` view would (ADR-22594).
        if let Some(instance) = self.as_instance() {
            super::mark_failure_handled(instance.id);
        }
    }

    /// The truth of an eigenstate that its junction is asked for: asking a
    /// `Failure` handles it, as `Failure.Bool` does.
    // Cost: that of `truthy`.
    fn eigenstate_truthy(&self) -> bool {
        self.handle_if_failure();
        self.truthy()
    }

    /// Mark this value handled when it is a `Failure`: its truth or its
    /// definedness is asked.
    // Cost: O(1).
    pub fn handle_if_failure(&self) {
        if self
            .plain_instance_class()
            .is_some_and(crate::value::failure_class::is_failure_class)
        {
            self.mark_failure_handled();
        }
    }

    /// The `Instance` arm of [`Value::truthy`].
    fn instance_truthy_arm(&self, class_name: Symbol, attributes: &InstanceAttrs) -> bool {
        if class_name == crate::sym!("Proc") {
            // Proc is truthy when the child both exited with 0 and was
            // not killed by a signal (a signal death reports
            // `exitcode = 0`, so the exit code alone is not enough).
            return super::proc_status::exit_status(&attributes.as_map()) == (0, 0);
        }
        if crate::value::failure_class::is_failure_class(class_name) {
            return false;
        }
        // `StrDistance.Bool` is its distance's: false when `tr///`
        // changed nothing (`before` and `after` agree).
        if class_name == crate::sym!("StrDistance") {
            let map = attributes.as_map();
            return map.get("before").map(Value::to_string_value)
                != map.get("after").map(Value::to_string_value);
        }
        // A package's `Stash` is a `Hash`: true when it holds a symbol.
        if class_name == crate::sym!("Stash") {
            let map = attributes.as_map();
            return map.get(crate::sym!("symbols")).is_some_and(Value::truthy);
        }
        // `Duration` does `Real`: a zero Duration is false.
        if class_name == crate::sym!("Duration")
            && let Some(v) = attributes.as_map().get(crate::sym!("value"))
        {
            return v.truthy();
        }
        // A failed `.subparse` Match is falsy (but still defined).
        if self.is_match_instance() && self.match_is_failed() {
            return false;
        }
        // An `nqp::iterator` (runtime::nqp_iter): truthy while
        // elements remain, so `while $it { nqp::shift($it) }` ends.
        if class_name == crate::sym!("BOOTIter") {
            let map = attributes.as_map();
            let len = match map.get("items").map(Value::view) {
                Some(ValueView::Array(items, _)) => items.len() as i64,
                _ => 0,
            };
            let pos = map.get("pos").and_then(Value::as_int).unwrap_or(0);
            return pos < len;
        }
        // Buf/Blob: truthy when non-empty
        let cn = class_name.as_str();
        if crate::value::buf_class_names::is_buf_or_blob_class(cn) {
            return crate::value::value_buf::with_buf_elems(attributes, |items| !items.is_empty())
                .unwrap_or(false);
        }
        // An object of a class derived from a built-in container or from `Str`
        // is as true as the value it holds.
        let map = attributes.as_map();
        if !map.has_undeclared() {
            return true;
        }
        [
            crate::symbol::wk::array_storage(),
            crate::symbol::wk::hash_storage(),
            crate::symbol::wk::baggy_data(),
            crate::symbol::wk::str_payload(),
        ]
        .into_iter()
        .find_map(|key| map.get(key))
        .is_none_or(Value::truthy)
    }

    pub fn truthy(&self) -> bool {
        // An unmaterialized lazy Match is always a successful live match
        // (failed `.subparse` Matches are rebuilt as eager Instances carrying
        // `__failed_match__`) — answer without materializing. A boolean test
        // is the most common observation of `m//` in a condition.
        if let Some(node) = self.0.as_match_node()
            && node.forced().is_none()
        {
            return true;
        }
        // A Bool answers from its tag, without the general view (ADR-22594).
        if let Some(b) = self.0.as_bool() {
            return b;
        }
        // A plain instance takes its arm below through the header peek.
        if self.plain_instance_class().is_some()
            && let Some(instance) = self.as_instance()
        {
            return self.instance_truthy_arm(instance.class_name, &instance.attributes);
        }
        // An Array/List takes its arm below through the typed peek.
        if let Some((items, _)) = self.as_array() {
            let _structure = super::container_lock::ContainerStructGuard::acquire_for(None, self);
            return !items.is_empty() || items.is_lazy();
        }
        match self.view() {
            // A `VarRef` is a transient binder wrapper: it is as true as the
            // variable's value.
            ValueView::VarRef { value, .. } => value.truthy(),
            // A buffer is true when it has elements — the same rule the
            // instance-level `Buf` arm applies, so a stray storage value
            // cannot answer differently from the buffer holding it.
            ValueView::BufStorage(b) => !b.bytes.is_empty(),
            ValueView::RakuAst(_) => true,
            ValueView::Bool(b) => b,
            ValueView::Int(i) => i != 0,
            ValueView::BigInt(n) => !n.is_zero(),
            ValueView::Num(f) => f != 0.0 || f.is_nan(),
            ValueView::Str(s) => !s.is_empty(),
            // Up to 6.d every Range is true; from 6.e on, one with an element.
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => {
                !mutsu_syntax::parser::current_language_version_starts_with("6.e")
                    || self.range_has_element()
            }
            // Emptiness reads the container's live range, which another
            // thread's `push`/`shift` rewrites under the container's stripe;
            // take it too (a leaf read), or the range can be seen torn
            // mid-update (#11210). One relaxed load until a second mutator
            // thread exists.
            ValueView::Array(items, ..) => {
                let _structure =
                    super::container_lock::ContainerStructGuard::acquire_for(None, self);
                // A lazy tail answers as the array-context `LazyList` it
                // replaces does: true, without pulling (ADR-19760).
                !items.is_empty() || items.is_lazy()
            }
            ValueView::Hash(items) => {
                let _structure =
                    super::container_lock::ContainerStructGuard::acquire_for(None, self);
                !items.is_empty()
            }
            ValueView::Rat(n, _) => n != 0,
            ValueView::FatRat(n, _) => n != 0,
            ValueView::BigRat(n, _) => !n.is_zero(),
            ValueView::Complex(r, i) => r != 0.0 || i != 0.0,
            ValueView::Set(s, _) => !s.is_empty(),
            ValueView::Bag(b, _) => !b.is_empty(),
            ValueView::Mix(m, _) => !m.is_empty(),
            ValueView::Pair(_, _) | ValueView::ValuePair(_, _) => true,
            ValueView::Enum { value, .. } => match value {
                EnumValue::Int(i) => *i != 0,
                EnumValue::Str(s) => !s.is_empty(),
                EnumValue::Generic(v) => v.as_ref().truthy(),
            },
            ValueView::Package(_) | ValueView::ParametricRole { .. } => false,
            ValueView::Routine { .. } => true,
            ValueView::Sub(_) | ValueView::WeakSub(_) => true,
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => self.instance_truthy_arm(class_name, &attributes),
            ValueView::Junction { kind, values } => match kind {
                JunctionKind::Any => values.iter().any(|v| v.eigenstate_truthy()),
                JunctionKind::All => values.iter().all(|v| v.eigenstate_truthy()),
                JunctionKind::One => values.iter().filter(|v| v.eigenstate_truthy()).count() == 1,
                JunctionKind::None => values.iter().all(|v| !v.eigenstate_truthy()),
            },
            ValueView::Slip(items) => !items.is_empty(),
            // They have `Mu`'s `Bool`: true however many elements they hold.
            ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => true,
            ValueView::Seq(items) => {
                // `truthy` cannot pull (`&self`, no Interpreter access), so a
                // not-yet-read `IO::Handle.lines`/`.words` source (formerly
                // the separate `LazyIoLines`, always-truthy special case)
                // reports `true` without peeking. Every other Seq (reified,
                // or a not-yet-touched `Iterator` source reading its still-
                // empty seed) uses the element count.
                // ADR-0058: a not-yet-run `.map`/`.grep` (`SeqSource::MapGrep`)
                // reads its still-empty seed here, exactly like the IoLines
                // case above — report `true` rather than "empty". The pure
                // approximation is sound for `.map` (one result per source
                // element, so a non-empty source cannot map to nothing unless
                // the callback slips) and the VM forces the body at every
                // boolean chokepoint it can reach with an `&mut Interpreter`.
                items.is_io_lines_source() || items.is_map_grep_source() || !items.is_empty()
            }
            ValueView::LazyList(_) => true,
            ValueView::Promise(p) => p.is_resolved(),
            ValueView::Channel(_) => true,
            ValueView::Regex(_) | ValueView::RegexWithAdverbs { .. } => true,
            ValueView::Version { .. } => true,
            ValueView::Nil => false,
            ValueView::Whatever => true,
            ValueView::HyperWhatever => true,
            ValueView::Capture { positional, named } => !positional.is_empty() || !named.is_empty(),
            ValueView::Uni(u) => !u.is_empty(),
            ValueView::Mixin(inner, mixins) => {
                if let Some(bool_val) = mixins.get("Bool") {
                    bool_val.truthy()
                } else if inner.is_regex_shape() {
                    // The copy a role is mixed into has no topic to match
                    // (rakudo's `Regex.Bool`); a wrapped regex is one.
                    false
                } else {
                    inner.truthy()
                }
            }
            ValueView::Proxy { .. } => true,
            ValueView::CustomType { .. } => false,
            ValueView::CustomTypeInstance(_) => true,
            ValueView::Scalar(inner) => inner.truthy(),
            ValueView::ContainerRef(_) => self.with_deref(Value::truthy),
            ValueView::ContainerView(_) => self.with_deref(Value::truthy),
            ValueView::LazyThunk(thunk_data) => {
                let cache = thunk_data.cache.lock().unwrap();
                if let Some(ref cached) = *cache {
                    cached.truthy()
                } else {
                    // Unforced thunk is truthy (it exists)
                    true
                }
            }
            // An unmaterialized deferred bind token is undefined (and hence
            // falsy) until written through — see `value_is_defined`.
            ValueView::HashEntryRef { .. } => false,
        }
    }
}
