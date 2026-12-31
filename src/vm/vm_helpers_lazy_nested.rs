use super::*;

impl Interpreter {
    /// Reify nested map results only when a reader needs their elements.
    // Cost: O(n + c), n = nested collection elements, c = callbacks run.
    pub(crate) fn reify_nested_map_grep_for_read(
        &mut self,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let mut seen = SeenNodes::default();
        self.reify_nested_map_grep_for_read_inner(value, false, &mut seen)?;
        self.pull_nested_lists(value, false, &mut Default::default())
    }

    /// [`Self::reify_nested_map_grep_for_read`] for a reader that renders
    /// `value` as text by `.gist` or `.Str`: a `Seq` in it whose elements an
    /// earlier read took away has none to show, so it throws
    /// `X::Seq::Consumed`, as Rakudo's `Seq.gist` and `Seq.Str` do. (`.raku`
    /// shows such a Seq as `Seq.new()`.)
    // Cost: as `reify_nested_map_grep_for_read`.
    pub(crate) fn reify_nested_for_text(&mut self, value: &Value) -> Result<(), RuntimeError> {
        self.reify_nested_for_rendering(value, false)
    }

    /// [`Self::reify_nested_for_text`] for `.gist` when `gist` says so: that
    /// shows a hundred elements of a list, so no more than one past them are
    /// produced of a gather in `value`, which may be endless.
    // Cost: as `reify_nested_map_grep_for_read`.
    pub(crate) fn reify_nested_for_rendering(
        &mut self,
        value: &Value,
        gist: bool,
    ) -> Result<(), RuntimeError> {
        let mut seen = SeenNodes {
            for_text: true,
            pulled: gist.then_some(super::vm_gist_prefix::GIST_PULL),
            ..SeenNodes::default()
        };
        self.reify_nested_map_grep_for_read_inner(value, false, &mut seen)?;
        self.pull_nested_lists(value, false, &mut Default::default())
    }

    /// [`Self::reify_nested_map_grep_for_read`] for the elements `method`
    /// reads. `.flat` stays lazy, so it pulls no list.
    // Cost: as `reify_nested_map_grep_for_read`.
    pub(crate) fn reify_nested_for_method(
        &mut self,
        value: &Value,
        method: &str,
    ) -> Result<(), RuntimeError> {
        if method == "flat" {
            // The elements of an Array are items, which `.flat` hands on unread.
            let items = matches!(value.view(), ValueView::Array(_, kind) if kind.is_real_array());
            if items || is_rows_of_leaves(value) {
                return Ok(());
            }
            let mut seen = SeenNodes::default();
            return self.reify_nested_map_grep_for_read_inner(value, false, &mut seen);
        }
        // `.raku` of a hyper or race sequence names its configuration only.
        if matches!(method, "raku" | "perl")
            && matches!(value.view(), ValueView::HyperSeq(_) | ValueView::RaceSeq(_))
        {
            return Ok(());
        }
        if matches!(method, "gist" | "Str") {
            return self.reify_nested_for_rendering(value, method == "gist");
        }
        if matches!(method, "raku" | "perl") {
            let mut seen = SeenNodes {
                for_raku: true,
                ..SeenNodes::default()
            };
            self.reify_nested_map_grep_for_read_inner(value, false, &mut seen)?;
            return self.pull_nested_lists(value, false, &mut Default::default());
        }
        self.reify_nested_map_grep_for_read(value)
    }

    /// Whether `arg`, an argument or the value of a named one, is a list or a
    /// hash, whose elements a pure reader could find unread.
    // Cost: O(1), tag probes; one per pair in a pair.
    pub(crate) fn holds_elements(arg: &Value) -> bool {
        let holds = |value: &Value| {
            !value.is_scalar_leaf()
                && value.with_deref(|inner| {
                    matches!(
                        inner.descalarize().view(),
                        ValueView::Array(..) | ValueView::Hash(_)
                    )
                })
        };
        match arg.view() {
            // `:env(PATH => @dirs)` is a pair in a pair.
            ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => {
                Self::holds_elements(value)
            }
            _ => holds(arg),
        }
    }

    /// Read what `value` holds unread, for a caller that takes its text in
    /// pure code next.
    // Cost: O(1) for a value that is no list, hash or `Seq`, else as
    // `reify_nested_map_grep_for_read`.
    #[inline]
    pub(crate) fn reify_for_pure_text(&mut self, value: &Value) -> Result<(), RuntimeError> {
        if Self::holds_elements(value) || value.with_deref(Value::holds_seq_body) {
            return self.reify_nested_map_grep_for_read_element(value);
        }
        Ok(())
    }

    /// Read what `value` holds unread, for a reader that goes on without the
    /// elements that cannot be read. No `CATCH` of the program sees such an
    /// error. Of a gather, which may be endless, only a prefix is read, as
    /// `.gist` does.
    // Cost: as `reify_for_pure_text`.
    pub(crate) fn reify_dropping_errors(&mut self, value: &Value) {
        self.reify_prefix_dropping_errors(value, super::vm_gist_prefix::GIST_PULL);
    }

    /// [`Self::reify_dropping_errors`] for the reason of a broken promise,
    /// whose text shows every element. The limit is there for an endless
    /// gather: breaking the promise must return.
    // Cost: as `reify_for_pure_text`.
    pub(crate) fn reify_promise_reason(&mut self, value: &Value) {
        const REASON_PULL: usize = 100_000;
        self.reify_prefix_dropping_errors(value, REASON_PULL);
    }

    /// [`Self::reify_dropping_errors`], with up to `limit` elements of each
    /// gather.
    // Cost: as `reify_for_pure_text`.
    fn reify_prefix_dropping_errors(&mut self, value: &Value, limit: usize) {
        if !Self::holds_elements(value) && !value.with_deref(Value::holds_seq_body) {
            return;
        }
        let handlers = std::mem::take(&mut self.control.catch_handlers);
        let mut seen = SeenNodes {
            pulled: Some(limit),
            ..SeenNodes::default()
        };
        let _ = self.reify_nested_map_grep_for_read_inner(value, true, &mut seen);
        self.control.catch_handlers = handlers;
    }

    /// Whether the built-in methods of `target` read a list they are given as
    /// its text: those of a string or a number, of a file, and of a process.
    /// A list or a hash keeps what it is given.
    // Cost: O(1).
    pub(crate) fn reads_arguments_as_text(target: &Value) -> bool {
        target.with_deref(|inner| {
            inner.is_str_value()
                || match inner.view() {
                    ValueView::Instance { class_name, .. } => {
                        let name = class_name.as_str();
                        name.starts_with("IO::") || name.starts_with("Proc")
                    }
                    ValueView::Package(name) => {
                        name.as_str().starts_with("IO::")
                            || crate::sym_in!(
                                name,
                                "Set"
                                    | "SetHash"
                                    | "Bag"
                                    | "BagHash"
                                    | "Mix"
                                    | "MixHash"
                                    | "Version"
                                    | "Proc::Async"
                            )
                    }
                    ValueView::Int(_) | ValueView::Num(_) | ValueView::Rat(..) => true,
                    _ => false,
                }
        })
    }

    /// Read what the lists among `args` hold unread, when the built-in methods
    /// of `target` take the text of an argument. `.flat(:hammer)` goes into
    /// the elements of `target`, items or not.
    // Cost: O(a) without a list, a = arguments, else as
    // `reify_elements_of_args`.
    #[inline]
    pub(crate) fn reify_text_args(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if args.iter().any(is_hammer) {
            return self.reify_nested_map_grep_for_read(target);
        }
        if args.iter().any(Self::holds_elements) && Self::reads_arguments_as_text(target) {
            self.reify_elements_of_args(args)?;
        }
        Ok(())
    }

    /// [`Self::reify_text_args`] for a receiver at `base` of the stack, with
    /// its arguments above it. `None` when there is nothing to do.
    // Cost: as `reify_text_args`.
    #[inline]
    pub(crate) fn reify_text_args_on_stack(
        &mut self,
        base: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let (target, args) = self.stack.get(base..)?.split_first()?;
        if args.iter().any(is_hammer) {
            let target = target.clone();
            return Some(self.reify_nested_map_grep_for_read(&target));
        }
        if !args.iter().any(Self::holds_elements) || !Self::reads_arguments_as_text(target) {
            return None;
        }
        let args = args.to_vec();
        Some(self.reify_elements_of_args(&args))
    }

    /// Read what `left` and `right` hold unread, for a smartmatch that takes
    /// the text of a list or the elements of a `Seq`. Two lists are compared
    /// element by element, each read when its turn comes. `false` when there
    /// is no match: the elements of a `Seq` to compare with a list cannot be
    /// read, which Rakudo's list comparison takes for a difference.
    // Cost: O(1) for any other pair, else as `reify_nested_map_grep_for_read`.
    pub(crate) fn reify_match_operands(
        &mut self,
        left: &Value,
        right: &Value,
        err: &mut Option<RuntimeError>,
    ) -> bool {
        let is_seq = |value: &Value| value.with_deref(|inner| inner.holds_seq_body());
        let reads_text = |value: &Value| value.is_str_value() || value.is_regex_shape();
        let left_is_read = if is_seq(left) {
            reads_text(right) || Self::holds_elements(right)
        } else {
            reads_text(right) && Self::holds_elements(left)
        };
        if left_is_read && let Err(error) = self.reify_nested_map_grep_for_read(left) {
            if is_seq(left) && Self::holds_elements(right) {
                return false;
            }
            err.get_or_insert(error);
        }
        true
    }

    /// Whether the built-in function `name` reads a list it is given, or the
    /// elements of one, as text.
    // Cost: O(1).
    fn reads_lists_as_text(name: &str) -> bool {
        matches!(
            name,
            "spurt" | "run" | "shell" | "sprintf" | "printf" | "print" | "warn"
        ) || Self::keys_by_elements(name)
    }

    /// Whether the built-in function `name` makes keys of what it is given. An
    /// element that cannot be read is still a key.
    // Cost: O(1).
    fn keys_by_elements(name: &str) -> bool {
        matches!(name, "set" | "bag" | "mix")
    }

    /// Read what the arguments of the built-in function `name` hold unread,
    /// when it takes them as text.
    // Cost: O(1) for another function, else as `reify_elements_of_args`.
    pub(crate) fn reify_args_read_as_text(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if !Self::reads_lists_as_text(name) {
            return Ok(());
        }
        if Self::keys_by_elements(name) {
            for arg in args.iter().filter(|arg| Self::holds_elements(arg)) {
                self.reify_dropping_errors(arg);
            }
            return Ok(());
        }
        self.reify_elements_of_args(args)
    }

    /// Read what the lists and hashes among `args` hold unread, for a built-in
    /// that takes their text.
    // Cost: as `reify_nested_map_grep_for_read`, over the lists and hashes.
    pub(crate) fn reify_elements_of_args(&mut self, args: &[Value]) -> Result<(), RuntimeError> {
        for arg in args.iter().filter(|arg| Self::holds_elements(arg)) {
            self.reify_nested_for_text(arg)?;
        }
        Ok(())
    }

    /// Reify what `make` left in the Match `value` and in its captures, which
    /// `.raku` shows (`make $<w>.map({ .made }).List`).
    // Cost: O(c + n), c = captures, n = elements of the made values, plus
    // their callbacks.
    pub(crate) fn reify_made_of_match(&mut self, value: &Value) -> Result<(), RuntimeError> {
        crate::vm::vm_stack_guard::check_now()?;
        if let ValueView::Array(items, _) = value.view() {
            for item in items.iter() {
                self.reify_made_of_match(item)?;
            }
            return Ok(());
        }
        if !value.is_match_instance() {
            return Ok(());
        }
        if let Some(made) = value.match_ast() {
            self.reify_nested_map_grep_for_read_element(&made)?;
            self.pull_nested_lists(&made, true, &mut Default::default())?;
        }
        if let Some(list) = value.match_list() {
            self.reify_made_of_match(&list)?;
        }
        let named = value.match_named();
        if let Some(ValueView::Hash(named)) = named.as_ref().map(Value::view) {
            for capture in named.map.values() {
                self.reify_made_of_match(capture)?;
            }
        }
        Ok(())
    }

    /// Read `value` and every list below it that pulls its elements from a
    /// source to the end, for a string context.
    // Cost: as `pull_nested_lists`.
    #[inline]
    pub(crate) fn pull_lists_for_str(&mut self, value: &Value) -> Result<(), RuntimeError> {
        if !crate::value::LazyList::any_pull_list() {
            return Ok(());
        }
        self.reify_nested_map_grep_for_read_inner(value, false, &mut SeenNodes::default())?;
        self.pull_nested_lists(value, true, &mut Default::default())
    }

    /// Read every list below `value` that pulls its elements from a source
    /// (`Channel.list`, a supply's `.list`) to its end, so that a pure reader
    /// finds them. The value itself is left to its reader.
    // Cost: O(1) until the program makes such a list; then O(n), n = nested
    // elements, plus the pulls.
    fn pull_nested_lists(
        &mut self,
        value: &Value,
        nested: bool,
        seen: &mut std::collections::HashSet<usize>,
    ) -> Result<(), RuntimeError> {
        if !crate::value::LazyList::any_pull_list() {
            return Ok(());
        }
        crate::vm::vm_stack_guard::check_now()?;
        if value.is_scalar_leaf() || value.is_lazy_match_value() {
            return Ok(());
        }
        let below: Vec<Value> = match value.view() {
            ValueView::LazyList(ll) if nested && ll.is_unfinished_pull() => {
                self.force_lazy_list_vm(&ll)?
            }
            ValueView::Array(items, _) if seen.insert(crate::gc::Gc::as_ptr(&items) as usize) => {
                let _guard =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, value);
                items
                    .iter()
                    .filter(|item| reify_walk_may_descend(item))
                    .cloned()
                    .collect()
            }
            // The elements of a `.map` that made such lists.
            ValueView::Seq(body) if seen.insert(body.identity()) => body.iter().cloned().collect(),
            ValueView::Hash(h) if seen.insert(crate::gc::Gc::as_ptr(&*h) as *const () as usize) => {
                let _guard =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, value);
                h.map.values().cloned().collect()
            }
            ValueView::Scalar(inner) => return self.pull_nested_lists(inner, nested, seen),
            ValueView::Pair(_, inner) => vec![inner.clone()],
            ValueView::ValuePair(key, inner) => vec![key.clone(), inner.clone()],
            ValueView::ContainerRef(cell)
                if seen.insert(crate::gc::Gc::as_ptr(&cell) as *const () as usize) =>
            {
                let inner = cell.lock().ok().map(|held| held.clone());
                return match inner {
                    Some(inner) => self.pull_nested_lists(&inner, nested, seen),
                    None => Ok(()),
                };
            }
            _ => return Ok(()),
        };
        for item in &below {
            self.pull_nested_lists(item, true, seen)?;
        }
        Ok(())
    }

    /// [`Self::reify_nested_map_grep_for_read`] for one element of a
    /// collection, walked as the whole-collection walk walks its elements.
    // Cost: as `reify_nested_map_grep_for_read`, over `item`.
    pub(crate) fn reify_nested_map_grep_for_read_element(
        &mut self,
        item: &Value,
    ) -> Result<(), RuntimeError> {
        let mut seen = SeenNodes::default();
        self.reify_nested_map_grep_for_read_inner(item, true, &mut seen)
    }

    fn reify_nested_map_grep_for_read_inner(
        &mut self,
        value: &Value,
        nested: bool,
        seen: &mut SeenNodes,
    ) -> Result<(), RuntimeError> {
        // One native frame per nesting level: raise rather than overflow on a
        // structure nested deeper than the stack holds (#11217).
        crate::vm::vm_stack_guard::check_now()?;
        self.reify_map_grep_seq(value)?;
        // `[$/].raku` shows what `make` left in the Match.
        if seen.for_raku && nested && value.is_match_instance() {
            return self.reify_made_of_match(value);
        }
        // Nothing below a scalar leaf or a lazy `Match` is walked (neither is
        // one of the arms below), and `view()` on a lazy `Match` would
        // materialize every capture: `~$/` in grammar-action code reaches this
        // walk once per action (#12917).
        if value.is_scalar_leaf() || value.is_lazy_match_value() {
            return Ok(());
        }
        match value.view() {
            ValueView::Seq(body) => {
                if seen.for_text {
                    if body.is_consumed() && !body.is_cached() {
                        return Err(crate::value::seq_consumed_error());
                    }
                    // `Seq.gist` and `Seq.Str` read through the cache.
                    if !body.is_lazy() {
                        body.mark_cache_requested();
                    }
                }
                // A plain gather nested in a collection (ADR-11678): run it so
                // pure readers see its elements. The value itself is left to
                // its reader (`nested`).
                // The same for the lines of a file, and for a
                // `Seq.new($iterator)`, unless its iterator is lazy.
                if nested
                    && (body.is_gather_source()
                        || body.is_io_lines_source()
                        || body.unpulled_iterator().is_some()
                            && !crate::builtins::method_table::seq_touch::lazy_unpulled_iterator(
                                self, &body,
                            )?)
                {
                    let body = std::sync::Arc::clone(&body);
                    if let Some(limit) = seen.pulled {
                        self.reify_seq_body_prefix(&body, limit)?;
                    } else {
                        self.pull_seq_body(&body)?;
                    }
                }
                if seen.insert((0, body.identity())) {
                    for item in body.iter().filter(|item| reify_walk_may_descend(item)) {
                        self.reify_nested_map_grep_for_read_inner(item, true, seen)?;
                    }
                }
            }
            ValueView::Array(items, _) => {
                if seen.insert((1, crate::gc::Gc::as_ptr(&items) as usize)) {
                    // Clone what there is to walk under the stripe (a leaf: no
                    // user code), then recurse with nothing held (#12631).
                    // Scalar leaves, bare or in an element container, are not
                    // copied at all.
                    let elems: Vec<Value> = {
                        let _guard =
                            crate::value::container_lock::ContainerStructGuard::acquire_for(
                                None, value,
                            );
                        items
                            .iter()
                            .filter(|item| reify_walk_may_descend(item))
                            .cloned()
                            .collect()
                    };
                    for item in &elems {
                        self.reify_nested_map_grep_for_read_inner(item, true, seen)?;
                    }
                }
            }
            ValueView::Scalar(inner) => {
                self.reify_nested_map_grep_for_read_inner(inner, nested, seen)?;
            }
            // A Pair's value is an item container, so `$k => @seq.map(...)`
            // built from a variable (or by a `for` loop body) holds the
            // deferred Seq behind the Pair or a `ContainerRef` cell.
            ValueView::Pair(_, inner) => {
                self.reify_nested_map_grep_for_read_inner(inner, true, seen)?;
            }
            // `[@a.map(...), 1] | 1` shows its values.
            ValueView::Junction { values, .. } => {
                for item in values.iter().filter(|item| reify_walk_may_descend(item)) {
                    self.reify_nested_map_grep_for_read_inner(item, true, seen)?;
                }
            }
            // `slip(@a.map(...), 9)`.
            ValueView::Slip(items) => {
                for item in items.iter().filter(|item| reify_walk_may_descend(item)) {
                    self.reify_nested_map_grep_for_read_inner(item, true, seen)?;
                }
            }
            ValueView::Capture { positional, named } => {
                for item in positional.iter().chain(named.values()) {
                    self.reify_nested_map_grep_for_read_inner(item, true, seen)?;
                }
            }
            ValueView::ValuePair(key, inner) => {
                self.reify_nested_map_grep_for_read_inner(key, true, seen)?;
                self.reify_nested_map_grep_for_read_inner(inner, true, seen)?;
            }
            ValueView::Hash(h) => {
                if seen.insert((2, crate::gc::Gc::as_ptr(&*h) as *const () as usize)) {
                    // Under the container stripe: another thread may be inserting
                    // into a shared hash (#12631).
                    let values: Vec<Value> = {
                        let _guard =
                            crate::value::container_lock::ContainerStructGuard::acquire_for(
                                None, value,
                            );
                        h.map.values().cloned().collect()
                    };
                    for item in &values {
                        self.reify_nested_map_grep_for_read_inner(item, true, seen)?;
                    }
                }
            }
            // A cell can close a cycle through a Pair value (`$a = 1 => $a`),
            // so it is visited once like the other containers.
            ValueView::ContainerRef(cell)
                if seen.insert((4, crate::gc::Gc::as_ptr(&cell) as *const () as usize)) =>
            {
                let inner = cell.lock().ok().map(|held| held.clone());
                if let Some(inner) = inner {
                    self.reify_nested_map_grep_for_read_inner(&inner, nested, seen)?;
                }
            }
            _ => {}
        }
        Ok(())
    }
}

/// Whether `arg` is the named argument `:hammer`, which only `.flat` takes.
// Cost: O(1).
#[inline]
fn is_hammer(arg: &Value) -> bool {
    matches!(arg.view(), ValueView::Pair(key, set) if key.as_str() == "hammer" && set.truthy())
}

/// Whether the nested-read walk may have something to do for `item`:
/// everything but a scalar leaf (an `Int`, `Str`, ... holds no nested `Seq`),
/// bare or held by an element container. The walk skips the leaves of a list
/// without a stack check, a copy and a call per element.
// Cost: O(1).
#[inline]
fn reify_walk_may_descend(item: &Value) -> bool {
    if item.is_scalar_leaf() {
        return false;
    }
    match item.view() {
        ValueView::ContainerRef(cell) => cell.lock().is_ok_and(|held| !held.is_scalar_leaf()),
        _ => true,
    }
}

/// Whether `value` is a read `Seq` whose elements are scalar leaves or `List`s
/// of them, as a `Z` answers: the nested-read walk finds nothing in it.
// Cost: O(t), t = elements of the lists, up to the first one that is not a leaf.
fn is_rows_of_leaves(value: &Value) -> bool {
    let ValueView::Seq(body) = value.view() else {
        return false;
    };
    body.holds_eager_elements()
        && body.iter().all(|row| {
            !reify_walk_may_descend(row)
                || matches!(row.view(), ValueView::Array(items, crate::value::ArrayKind::List)
                    if !items.iter().any(reify_walk_may_descend))
        })
}

/// The containers one nested-read walk has visited, as (kind, address). Most
/// walks see a handful, which an inline array answers without hashing or an
/// allocation; the rest go to a set.
#[derive(Default)]
struct SeenNodes {
    few: [(u8, usize); Self::FEW],
    len: usize,
    rest: rustc_hash::FxHashSet<(u8, usize)>,
    /// Whether the walk reads for a text: it throws at a `Seq` that was read
    /// before and kept nothing, and caches the others.
    for_text: bool,
    /// The most elements to pull of a nested gather, for a gist, which shows
    /// the head of a list. `None` reads it whole.
    pulled: Option<usize>,
    /// Whether the walk reads for `.raku`, which shows what `make` left in a
    /// nested Match.
    for_raku: bool,
}

impl SeenNodes {
    const FEW: usize = 16;

    /// Record `node`; false when it was visited before.
    // Cost: O(1).
    fn insert(&mut self, node: (u8, usize)) -> bool {
        if self.few[..self.len].contains(&node) {
            return false;
        }
        if self.len < Self::FEW {
            self.few[self.len] = node;
            self.len += 1;
            return true;
        }
        self.rest.insert(node)
    }
}

#[cfg(test)]
mod tests {
    use super::SeenNodes;

    #[test]
    fn a_node_is_new_once_inline_and_in_the_set() {
        let mut seen = SeenNodes::default();
        let nodes = || (0..3 * SeenNodes::FEW).map(|i| ((i % 3) as u8, i / 3));
        for node in nodes() {
            assert!(seen.insert(node), "{node:?} is new");
        }
        for node in nodes() {
            assert!(!seen.insert(node), "{node:?} was seen");
        }
    }
}
