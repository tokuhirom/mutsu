use super::*;
use crate::compiled_operator::MetaKind;

/// Whether `value` is a `Slip`, whose elements are operands of their own.
// Cost: O(1).
fn is_slip(value: &Value) -> bool {
    !value.is_lazy_match_value() && matches!(value.view(), ValueView::Slip(_))
}

/// The `X` or `Z` operator that `op`, the operator under an `R`, spells and the
/// operator under that one: `Z-` is `Z` over `-`.
// Cost: O(1) plus interning the rest of the name.
fn reversed_list_meta(op: &str) -> Option<(MetaKind, Symbol)> {
    let meta = match op.as_bytes().first()? {
        b'X' => MetaKind::Cross,
        b'Z' => MetaKind::Zip,
        _ => return None,
    };
    Some((meta, Symbol::intern(&op[1..])))
}

/// Whether `value` can be an operand that [`Interpreter::rows_over_unread`]
/// reads as its rows are read.
// Cost: O(1).
fn may_be_read_late(value: &Value) -> bool {
    value.is_seq_value()
        || (!value.is_lazy_match_value()
            && matches!(
                value.view(),
                ValueView::Instance { .. } | ValueView::Package(_)
            ))
}

impl Interpreter {
    pub(super) fn exec_meta_op(&mut self, meta: MetaKind, op: Symbol) -> Result<(), RuntimeError> {
        self.settle_item_list_operands(2)?;
        let right = self.stack.pop().unwrap_or(Value::NIL);
        let left = self.stack.pop().unwrap_or(Value::NIL);
        // `|@a X @b` is one call whose list of operands `@a` slips into.
        if matches!(meta, MetaKind::Zip | MetaKind::Cross) && (is_slip(&left) || is_slip(&right)) {
            let operands =
                crate::runtime::builtins_collection_listops::slurped_elements(&[left, right]);
            let count = operands.len() as u32;
            self.stack.extend(operands);
            return self.exec_meta_op_nary(meta, op, count);
        }
        // The bare `X` / `Z` is the routine `infix:<X>` / `infix:<Z>`: a `multi`
        // candidate of that name that a `use` brought in (or the unit declared)
        // joins the core candidate and wins the call it accepts. The operands
        // are still unconsumed here.
        if op.as_str().is_empty()
            && let Some(canon) = list_infix_routine(meta)
            && self.user_infix_override(canon)
            && let Some(result) =
                self.try_user_list_infix(canon, vec![left.clone(), right.clone()])?
        {
            self.stack.push(result);
            return Ok(());
        }
        // A `.map` / `.grep` nothing has read runs as the rows are read.
        if matches!(meta, MetaKind::Zip | MetaKind::Cross)
            && (may_be_read_late(&left) || may_be_read_late(&right))
        {
            let operands = [left.clone(), right.clone()];
            let combine = meta_row_combine(op, matches!(meta, MetaKind::Zip));
            let combine = self.captured_row_combine(combine);
            if let Some(rows) = self.rows_over_unread(meta, &operands, &combine)? {
                self.stack.push(rows);
                return Ok(());
            }
        }
        // Both iterate their operands, consuming an uncached Seq; a plain
        // gather is streamed through a pipe over its body (ADR-11678), so
        // `(gather { loop { ... } }) Z (1..3)` stays lazy.
        // A shared Array/Hash operand is walked as a snapshot: the operator
        // runs user code per pair (ADR-0068 §20).
        // The lazy-tailed Arrays a `Z` reads through their views (#20152).
        let mut tailed: Vec<Value> = Vec::new();
        let (left, right) = if matches!(meta, MetaKind::Zip | MetaKind::Cross) {
            // The rows of a plain `Z` or `X` hold the elements' containers.
            let read = match op.as_str() {
                "" | "," => crate::value::container_read::read_sharing_operand,
                _ => crate::value::container_read::read_operand,
            };
            let left = read(left);
            let right = read(right);
            // An `Array` with a lazy tail is zipped/crossed by its elements:
            // its lazy view, not its reified prefix alone (ADR-19760, #20142).
            let mut view_of = |operand: Value| match Self::lazy_array_view(&operand) {
                Some(view) => {
                    tailed.push(operand);
                    view
                }
                None => operand,
            };
            let left = view_of(left);
            let right = view_of(right);
            let left = self.iterated_operand(left, true, false)?;
            (left, self.iterated_operand(right, true, false)?)
        } else {
            (left, right)
        };
        // ADR-0058: the meta-ops below read their operands' elements through
        // pure helpers (`value_to_list`), so a
        // still-deferred `.map` operand has to run its callback first.
        // A Seq in a `$` is one cell of the rows of a plain `Z` or `X`, which
        // do not read it.
        let cell = |operand: &Value| {
            matches!(meta, MetaKind::Zip | MetaKind::Cross)
                && matches!(op.as_str(), "" | ",")
                && matches!(operand.view(), ValueView::Seq(ref body)
                    if matches!(body.view(), crate::value::SeqView::ItemSeq))
        };
        for operand in [&left, &right] {
            if !cell(operand) {
                self.reify_map_grep_seq(operand)?;
            }
        }
        // Both operands are compile-time data: `meta` is typed and `op` was
        // interned by the compiler, so `as_str` hands back the interner's own
        // `&'static str` and nothing here allocates. Its structure is decoded
        // once here rather than once per cross/zip pair.
        let op_sym = op;
        let op = op.as_str();
        let op_shape = crate::compiled_operator::InfixShape::lower(op);
        // A sequence operator takes a row of `Z` or `X` whole.
        let rows_whole = Self::is_sequence_infix(op);
        let result = match meta {
            // `[op]=` compound assignment (e.g. `$x [+]= 6`) lowers to a "reduce"
            // meta-op: reducing the base op over the two operands is just the base
            // op applied once.
            MetaKind::Reduce => self.eval_infix_shape(op_shape.as_ref(), &left, &right)?,
            MetaKind::Reverse => {
                if op == "..." || op == "...^" {
                    let exclude_end = op == "...^";
                    loan_env!(self, eval_sequence_values(right, left, exclude_end))?
                } else if op == "," {
                    // `a R, b` is the two-element list `b, a`.
                    Value::array(vec![right, left])
                } else if let Some((list_meta, base)) = reversed_list_meta(op) {
                    // `a RZ- b` is `b Z- a`, which iterates its operands.
                    self.stack.push(right);
                    self.stack.push(left);
                    return self.exec_meta_op(list_meta, base);
                } else if op == "~~" {
                    self.smart_match_value(&right, &left)?
                } else if matches!(op, ".." | "..^" | "^.." | "^..^") {
                    // `a R.. b` == `b .. a`: build the range with operands
                    // reversed. Reuse the dedicated range builders (which pop
                    // `left`/`right` off the stack) so endpoint coercion and
                    // canonical Range-variant selection stay in one place.
                    self.stack.push(right);
                    self.stack.push(left);
                    match op {
                        ".." => self.exec_make_range_op()?,
                        "..^" => self.exec_make_range_excl_op()?,
                        "^.." => self.exec_make_range_excl_start_op()?,
                        "^..^" => self.exec_make_range_excl_both_op()?,
                        _ => unreachable!(),
                    }
                    return Ok(());
                } else if let Some(name @ ("min" | "max")) = op_shape.as_ref().as_plain() {
                    let (left, right) = (left.deref_container(), right.deref_container());
                    self.min_max_values(name == "min", false, right, left)?
                } else {
                    let pair = [&right, &left];
                    self.eval_infix_on_elements(op_shape.as_ref(), pair, pair, [0, 0])?
                }
            }
            // Cost: O(e_l + e_r + e_l * e_r), e = elements of each operand, every
            // pair built eagerly, when both are finite. With an infinite operand
            // the product is a lazy `PipeAdaptor::Cross` stage: O(1) pulls per
            // pair produced, as in Rakudo (#9159).
            MetaKind::Cross => {
                let mut columns = [left, right];
                crate::value::lazy_iterator_use::own_lazy_operands(&mut columns)?;
                let combine = self.captured_row_combine(meta_row_combine(op_sym, false));
                match Self::lazy_cross_pipe(&columns, combine) {
                    Some(pipe) => pipe,
                    None => {
                        let [left, right] = columns;
                        let lists_items = op.is_empty() || op == ",";
                        let left_list = self.cross_items(&left, lists_items)?;
                        let right_list = self.cross_items(&right, lists_items)?;
                        if lists_items {
                            Value::seq(crate::builtins::cross_product::cross_product_rows(
                                &[left_list, right_list],
                                false,
                            ))
                        } else if op == "~~" {
                            let mut results =
                                Vec::with_capacity(left_list.len() * right_list.len());
                            for l in &left_list {
                                for r in &right_list {
                                    results.push(self.match_element_value(l, r)?);
                                }
                            }
                            Value::seq(results)
                        } else if op == "=>" {
                            // A Junction is the key or the value of one Pair.
                            let mut results =
                                Vec::with_capacity(left_list.len() * right_list.len());
                            for l in left_list {
                                let key = self.pair_key_fetching_proxy(l)?;
                                for r in &right_list {
                                    results.push(Value::value_pair(key.clone(), r.clone()));
                                }
                            }
                            Value::seq(results)
                        } else {
                            let right_list = right_list
                                .into_iter()
                                .map(|r| self.taken_from_a_row(op, r))
                                .collect::<Result<Vec<_>, _>>()?;
                            let mut results =
                                Vec::with_capacity(left_list.len() * right_list.len());
                            for (i, l) in left_list.iter().enumerate() {
                                for (j, r) in right_list.iter().enumerate() {
                                    results.push(if rows_whole {
                                        let row = vec![l.clone(), r.clone()];
                                        self.combine_row(&meta_row_combine(op_sym, false), row)?
                                    } else {
                                        self.eval_infix_on_elements(
                                            op_shape.as_ref(),
                                            [l, r],
                                            [&left, &right],
                                            [i, j],
                                        )?
                                    });
                                }
                            }
                            Value::seq(results)
                        }
                    }
                }
            }
            // Cost: O(e_f + r) pulls, e_f = elements of a finite operand, r = rows
            // (its length), when some operand is finite: an unbounded operand is
            // only pulled as far as the rows need. With every operand unbounded
            // the zip is a lazy `PipeAdaptor::Zip` stage: O(1) pulls per row
            // produced, as in Rakudo (#9159).
            MetaKind::Zip => {
                let mut columns = [left, right];
                crate::value::lazy_iterator_use::own_lazy_operands(&mut columns)?;
                let combine = self.captured_row_combine(meta_row_combine(op_sym, true));
                match Self::lazy_zip_pipe(&columns, combine) {
                    Some(pipe) => pipe,
                    None => {
                        let rows = if op.is_empty() || op == "," {
                            self.zip_rows_with_element_containers(&columns)?
                        } else {
                            self.zip_rows_bounded(&columns)?
                        };
                        self.reify_zipped_tailed_arrays(&tailed, rows.len())?;
                        let mut results = Vec::with_capacity(rows.len());
                        if op.is_empty() || op == "," {
                            results.extend(rows.into_iter().map(Value::array));
                        } else if op == "=>" {
                            // ADR-0021 I2: data-minted pairs default positional,
                            // and the key keeps its own value/type -- including
                            // a List key produced by `cross()`/tuple-valued left
                            // operands, which stringifying here would flatten
                            // into `"1 2 3"`.
                            for row in rows {
                                let mut it = row.into_iter();
                                // A Proxy key is FETCHed, as `MakePair` does.
                                let k =
                                    self.pair_key_fetching_proxy(it.next().unwrap_or(Value::NIL))?;
                                results.push(Value::value_pair(k, it.next().unwrap_or(Value::NIL)));
                            }
                        } else if rows_whole {
                            let combine = meta_row_combine(op_sym, true);
                            for row in rows {
                                results.push(self.combine_row(&combine, row)?);
                            }
                        } else {
                            let [left, right] = &columns;
                            for (i, row) in rows.into_iter().enumerate() {
                                let mut it = row.into_iter();
                                let l = it.next().unwrap_or(Value::NIL);
                                let r = it.next().unwrap_or(Value::NIL);
                                let r = self.taken_from_a_row(op, r)?;
                                results.push(self.eval_infix_on_elements(
                                    op_shape.as_ref(),
                                    [&l, &r],
                                    [left, right],
                                    [i, i],
                                )?);
                            }
                        }
                        // `Z` is a Seq (so `.^name` is Seq, `.raku` shows `.Seq`).
                        Value::seq(results)
                    }
                }
            }
            MetaKind::Negate => {
                let inner = self.eval_infix_shape(op_shape.as_ref(), &left, &right)?;
                Value::truth(!inner.truthy())
            }
        };
        self.stack.push(result);
        Ok(())
    }

    /// The right element of a row of `X` or `Z` for `op`. `(-)` takes the
    /// elements of its nested lists there, unlike between two plain operands.
    // Cost: O(1); O(e) for `(-)`, e = elements, those of nested lists included.
    fn taken_from_a_row(&mut self, op: &str, element: Value) -> Result<Value, RuntimeError> {
        if !matches!(op, "(-)" | "\u{2216}") {
            return Ok(element);
        }
        self.flat_set_operand(element.into_deref())
    }

    /// A finite `Z` (one bounded by a finite column) read `rows` elements of
    /// each lazy-tailed Array column through its view. Rakudo pulls them from
    /// the Array's own iterator, which reifies them in place, and an Array
    /// whose every element was read turns eager (`my @a = lazy 1, 2;
    /// my @z = @a Z 3, 4, 5; @a.is-lazy` is False; with `lazy 1, 2, 3` it
    /// stays True). So each array reifies through `rows`, plus the one more
    /// element that tells whether its source ended there (#20152).
    // Cost: O(1) per array whose first `rows + 1` elements the view already
    // pulled into the source's cache; otherwise one more element produced.
    pub(crate) fn reify_zipped_tailed_arrays(
        &mut self,
        tailed: &[Value],
        rows: usize,
    ) -> Result<(), RuntimeError> {
        for array in tailed {
            self.reify_array_to(array, rows.saturating_add(1))?;
        }
        Ok(())
    }

    /// X/Z meta-assignment: `@a X[+=] @b`, `@a Z[+=] @b`. The inner op is an
    /// in-place assignment operator (`+=`, `~=`, `**=`, `min=`, …). Each cross
    /// (`X`, left index slowest) or zip (`Z`) pair mutates the corresponding
    /// left cell with the base op, in place. Pushes two values: the Seq of the
    /// per-op assignment results (bottom) and the mutated left container (top).
    /// The compiler stores the mutated container back into the lvalue, leaving
    /// the Seq as the expression value.
    pub(super) fn exec_meta_op_assign(
        &mut self,
        meta: MetaKind,
        op: Symbol,
        right_outer: bool,
    ) -> Result<(), RuntimeError> {
        self.settle_item_list_operands(2)?;
        let right = self.stack.pop().unwrap_or(Value::NIL);
        let left = self.stack.pop().unwrap_or(Value::NIL);
        let op = op.as_str();
        // Strip the trailing `=` to get the base op (`+=` -> `+`, `min=` -> `min`),
        // and decode its shape once for every pair below.
        let base_op = &op[..op.len() - 1];
        let op_shape = crate::compiled_operator::InfixShape::lower_assigning(base_op);
        // `X=` / `Z=`: each pair stores the right value itself.
        let plain = base_op.is_empty();

        // A scalar left operand (`$a X[+=] @b`), one that holds an array
        // included, folds into a single cell; a list-like left (`@a`) keeps its
        // per-element cells.
        let left_is_item = matches!(left.view(), ValueView::Array(_, kind) if kind.is_itemized());
        let left_is_listy = !left_is_item
            && matches!(
                left.view(),
                ValueView::Array(..)
                    | ValueView::Seq(_)
                    | ValueView::Slip(_)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::LazyList(_)
            );
        let shaped = crate::runtime::utils::is_shaped_array(&left);
        let mut left_cells = if left_is_item {
            vec![left.clone()]
        } else if shaped {
            crate::runtime::utils::shaped_array_leaves(&left)
        } else {
            runtime::value_to_list(&left)
        };
        let right_list = self.meta_assign_right_items(meta, &right, left_cells.len())?;

        // Per-op assignment results, in evaluation order.
        let mut results: Vec<Value> = Vec::new();
        if meta == MetaKind::Cross {
            // Cross: left index slowest, so all right values accumulate into the
            // first left cell before advancing to the next.
            // With `right_outer` the right values are walked slowest instead.
            let (outer, inner) = if right_outer {
                (right_list.len(), left_cells.len())
            } else {
                (left_cells.len(), right_list.len())
            };
            for (o, i) in (0..outer).flat_map(|o| (0..inner).map(move |i| (o, i))) {
                let (l, r) = if right_outer { (i, o) } else { (o, i) };
                let (cell, r) = (&mut left_cells[l], &right_list[r]);
                let v = if plain {
                    r.clone()
                } else {
                    self.eval_infix_shape(op_shape.as_ref(), cell, r)?
                };
                *cell = v.clone();
                results.push(v);
            }
        } else {
            // Zip: element-wise up to the shorter length.
            let n = left_cells.len().min(right_list.len());
            for i in 0..n {
                let v = if plain {
                    right_list[i].clone()
                } else {
                    self.eval_infix_shape(op_shape.as_ref(), &left_cells[i], &right_list[i])?
                };
                left_cells[i] = v.clone();
                results.push(v);
            }
        }

        let result_seq = Value::seq(results);
        let mutated_left = if shaped {
            crate::runtime::utils::replace_shaped_leaves(&left, &left_cells)
        } else if left_is_listy {
            Value::real_array(left_cells)
        } else {
            left_cells.into_iter().next().unwrap_or(Value::NIL)
        };
        // Bottom: the Seq (expression value). Top: the mutated container, which
        // the compiler stores back into the lvalue.
        self.stack.push(result_seq);
        self.stack.push(mutated_left);
        Ok(())
    }

    /// The items an `X`/`Z` assignment takes from its right side for `targets`
    /// left ones: `Z` pulls no more of an endless one than it pairs.
    // Cost: O(r), r = items taken.
    fn meta_assign_right_items(
        &mut self,
        meta: MetaKind,
        right: &Value,
        targets: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let wanted = match (right.view(), meta) {
            (ValueView::LazyList(_) | ValueView::Seq(_), MetaKind::Zip) => targets,
            // A `Seq` that nothing read yet (`X+= gather { ... }`).
            (ValueView::Seq(_), _) => usize::MAX,
            _ => return Ok(runtime::value_to_list(right)),
        };
        if super::vm_helpers_lazy_adaptor::is_item_seq(right) {
            return Ok(vec![right.clone()]);
        }
        let mut pulled = Vec::new();
        while pulled.len() < wanted
            && let Some(item) = self.pull_source_element(right, pulled.len())?
        {
            pulled.push(item);
        }
        Ok(pulled)
    }

    /// [`Self::exec_meta_op_assign`] over the targets `OpCode::AssignTargets`
    /// settled: each pair reads its operands after the pairs before it have
    /// stored (`($a, $a) X+= 1` steps `$a` twice). Leaves the results.
    // Cost: as `exec_meta_op_assign`, plus the stores.
    pub(super) fn exec_meta_assign_through(
        &mut self,
        meta: MetaKind,
        op: Symbol,
        right_outer: bool,
    ) -> Result<(), RuntimeError> {
        let targets = self.stack[self.stack.len() - 2].clone();
        // `@a X+= 1` hands over the array itself: elements in cells may be
        // bound to each other (`@a[1] := @a[0]`).
        let bound = match targets.view() {
            ValueView::Array(items, kind)
                if kind.is_real_array() && items.iter().any(Value::is_container_ref) =>
            {
                Self::array_element_cells(&targets)
            }
            _ => None,
        };
        let cells = match targets.view() {
            _ if let Some(cells) = bound => cells,
            ValueView::Array(items, kind) if !kind.is_real_array() => items.to_vec(),
            // An array without element containers.
            _ => {
                self.exec_meta_op_assign(meta, op, right_outer)?;
                let mutated = self.stack.pop().unwrap_or(Value::NIL);
                // An empty right side pairs with nothing: no target is
                // assigned, not even an immutable one.
                if self
                    .stack
                    .last()
                    .is_some_and(|results| !runtime::value_to_list(results).is_empty())
                {
                    self.store_meta_results(&targets, &mutated)?;
                }
                return Ok(());
            }
        };
        self.settle_item_list_operands(1)?;
        let right = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.pop();
        let items = self.meta_assign_right_items(meta, &right, cells.len())?;
        let op = op.as_str();
        let base_op = &op[..op.len() - 1];
        let shape = crate::compiled_operator::InfixShape::lower_assigning(base_op);
        let pairs = match (meta, right_outer) {
            (MetaKind::Cross, _) => cells.len() * items.len(),
            _ => cells.len().min(items.len()),
        };
        // An element that is not there yet is a container of its own for each
        // target that names it (`%h<a a> X+= 2` stores 2 twice).
        let read_missing = |cell: &Value| {
            cell.names_missing_element().then(|| {
                let mut value = cell.clone();
                value.read_missing_element();
                value
            })
        };
        let mut unmade: Vec<Option<Value>> = cells.iter().map(read_missing).collect();
        let mut results = Vec::with_capacity(pairs);
        for n in 0..pairs {
            let (l, r) = match (meta, right_outer) {
                (MetaKind::Cross, false) => (n / items.len(), n % items.len()),
                (MetaKind::Cross, true) => (n % cells.len(), n / cells.len()),
                _ => (n, n),
            };
            let value = if base_op.is_empty() {
                items[r].deref_container()
            } else {
                // `||` answers one of its operands, a container.
                let held = unmade[l].take().or_else(|| read_missing(&cells[l]));
                let left = held.as_ref().unwrap_or(&cells[l]);
                self.eval_infix_shape(shape.as_ref(), left, &items[r])?
                    .deref_container()
            };
            self.store_meta_target(&cells[l], value.clone())?;
            results.push(value);
        }
        self.stack.push(Value::seq(results));
        Ok(())
    }

    /// List-associative n-ary cross (`X`) / zip (`Z`). `a X b X c` combines all
    /// operands at once so each result is a flat n-tuple (or an n-way reduction
    /// when an operator is attached), matching Raku's list associativity.
    ///
    /// Cost: `X` is O(sum e_i + prod e_i) and `Z` is O(sum e_i + n * min e_i),
    /// e_i = elements of the i-th of n operands (each copied, results built
    /// eagerly) when finite; an infinite operand makes the result a lazy
    /// adaptor stage costing O(n) pulls per element, as in `exec_meta_op`.
    pub(super) fn exec_meta_op_nary(
        &mut self,
        meta: MetaKind,
        op: Symbol,
        count: u32,
    ) -> Result<(), RuntimeError> {
        let n = count as usize;
        self.settle_item_list_operands(n)?;
        let mut operands: Vec<Value> = Vec::with_capacity(n);
        for _ in 0..n {
            operands.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        operands.reverse();
        if operands.iter().any(is_slip) {
            operands = crate::runtime::builtins_collection_listops::slurped_elements(&operands);
        }
        let n = operands.len();
        // A chain `a X b X c` is one call of the list-associative `infix:<X>`.
        if op.as_str().is_empty()
            && let Some(canon) = list_infix_routine(meta)
            && self.user_infix_override(canon)
            && let Some(result) = self.try_user_list_infix(canon, operands.clone())?
        {
            self.stack.push(result);
            return Ok(());
        }
        let op_sym = op;
        // A `.map` / `.grep` nothing has read runs as the rows are read.
        if matches!(meta, MetaKind::Zip | MetaKind::Cross) && operands.iter().any(may_be_read_late)
        {
            let combine = meta_row_combine(op_sym, matches!(meta, MetaKind::Zip) && n == 2);
            let combine = self.captured_row_combine(combine);
            if let Some(rows) = self.rows_over_unread(meta, &operands, &combine)? {
                self.stack.push(rows);
                return Ok(());
            }
        }
        if matches!(meta, MetaKind::Zip | MetaKind::Cross) {
            crate::value::lazy_iterator_use::own_lazy_operands(&mut operands)?;
        }
        // A plain gather or a deferred `.map` / `.grep` operand is read whole,
        // as `exec_meta_op` reads its two.
        for operand in &operands {
            self.reify_gather_seq(operand)?;
            self.reify_map_grep_seq(operand)?;
        }

        let result = match meta {
            MetaKind::Cross => {
                let combine = self.captured_row_combine(meta_row_combine(op_sym, false));
                match Self::lazy_cross_pipe(&operands, combine.clone()) {
                    Some(pipe) => pipe,
                    None => {
                        let lists: Vec<Vec<Value>> = operands
                            .iter()
                            .map(|v| {
                                let cells = matches!(combine, crate::value::RowCombine::List);
                                self.cross_items(v, cells)
                            })
                            .collect::<Result<_, _>>()?;
                        if matches!(combine, crate::value::RowCombine::List) {
                            Value::seq(crate::builtins::cross_product::cross_product_rows(
                                &lists, false,
                            ))
                        } else {
                            // Cartesian product: iterate combinations in row-major
                            // order, varying the last operand fastest (matches
                            // Raku's X ordering).
                            let mut results: Vec<Value> = Vec::new();
                            let mut indices = vec![0usize; n];
                            if !lists.iter().any(|l| l.is_empty()) {
                                'outer: loop {
                                    let combo: Vec<Value> =
                                        (0..n).map(|k| lists[k][indices[k]].clone()).collect();
                                    results.push(self.combine_row(&combine, combo)?);
                                    // Increment the mixed-radix index from the right.
                                    let mut k = n;
                                    loop {
                                        if k == 0 {
                                            break 'outer;
                                        }
                                        k -= 1;
                                        indices[k] += 1;
                                        if indices[k] < lists[k].len() {
                                            break;
                                        }
                                        indices[k] = 0;
                                    }
                                }
                            }
                            // `X` is a Seq (so `.^name` is Seq, `.raku` shows `.Seq`).
                            Value::seq(results)
                        }
                    }
                }
            }
            MetaKind::Zip => {
                // `=>` is not list-associative, so an n-ary zip folds it
                // like any other infix.
                let combine = self.captured_row_combine(meta_row_combine(op_sym, n == 2));
                match Self::lazy_zip_pipe(&operands, combine.clone()) {
                    Some(pipe) => pipe,
                    None => {
                        let rows = if matches!(combine, crate::value::RowCombine::List) {
                            self.zip_rows_with_element_containers(&operands)?
                        } else {
                            self.zip_rows_bounded(&operands)?
                        };
                        let mut results: Vec<Value> = Vec::with_capacity(rows.len());
                        for row in rows {
                            results.push(self.combine_row(&combine, row)?);
                        }
                        // `Z` is a Seq (so `.^name` is Seq, `.raku` shows `.Seq`).
                        Value::seq(results)
                    }
                }
            }
            // `a R| b R| c` is `c | b | a`, and `a RZ~ b RZ~ c` is `c Z~ b Z~ a`.
            // Of an operator that is `assoc<chain>` it is no chain:
            // `c op (b op a)`.
            MetaKind::Reverse => {
                let spelled = op_sym.as_str();
                let routine = crate::compiled_operator::infix_names(spelled).infix;
                if self.infix_associativity(routine.as_str()).as_deref() == Some("chain") {
                    let combine = self.captured_row_combine(meta_row_combine(op_sym, false));
                    let mut operands = operands.into_iter();
                    let mut answer = operands.next().unwrap_or(Value::NIL);
                    for operand in operands {
                        answer = self.combine_row(&combine, vec![operand, answer])?;
                    }
                    self.stack.push(answer);
                    return Ok(());
                }
                operands.reverse();
                let kind = match spelled {
                    "|" => Some((crate::value::JunctionKind::Any, "infix:<|>")),
                    "&" => Some((crate::value::JunctionKind::All, "infix:<&>")),
                    "^" => Some((crate::value::JunctionKind::One, "infix:<^>")),
                    _ => None,
                };
                if let Some((kind, routine)) = kind {
                    self.stack.extend(operands);
                    return self.exec_junction_n_op(count, kind, routine);
                }
                if let Some((list_meta, base)) = reversed_list_meta(spelled) {
                    self.stack.extend(operands);
                    return self.exec_meta_op_nary(list_meta, base, count);
                }
                let combine = self.captured_row_combine(meta_row_combine(op_sym, false));
                self.combine_row(&combine, operands)?
            }
            // Only `X`, `Z` and `R` over a list-associative operator chain, so
            // the compiler never emits this opcode for another meta-operator.
            MetaKind::Reduce | MetaKind::Negate => {
                return Err(RuntimeError::new(format!(
                    "Unknown n-ary meta operator: {}",
                    meta.as_str()
                )));
            }
        };
        self.stack.push(result);
        Ok(())
    }

    /// The list-associative `infix:<X>` / `infix:<Z>` applied to `operands`.
    // Cost: as `exec_meta_op_nary`.
    pub(crate) fn list_meta_value(
        &mut self,
        meta: MetaKind,
        operands: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.meta_op_value(meta, crate::sym!(""), operands)
    }

    /// `Z` or `X` with the operator `op` (`Zxy`) applied to `operands`.
    // Cost: as `exec_meta_op_nary`.
    pub(crate) fn meta_op_value(
        &mut self,
        meta: MetaKind,
        op: Symbol,
        operands: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let count = operands.len() as u32;
        self.stack.extend(operands);
        self.exec_meta_op_nary(meta, op, count)?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }
}

impl Interpreter {
    /// `combine` with an operator only the program declares replaced by its
    /// routine. A lazy `Z`/`X` computes its rows wherever it is read, and
    /// there the name may mean nothing: an `infix:<op>` declared in a class
    /// body, read by a method of the parent class.
    // Cost: O(1) for a built-in operator, else one code-variable lookup.
    fn captured_row_combine(
        &mut self,
        combine: crate::value::RowCombine,
    ) -> crate::value::RowCombine {
        let crate::value::RowCombine::Infix(op) = &combine else {
            return combine;
        };
        if mutsu_syntax::op_names::is_builtin_infix(op.as_str()) {
            return combine;
        }
        let name = format!("infix:<{op}>");
        if !self.user_infix_override(&name) {
            return combine;
        }
        let func = loan_env!(self, resolve_code_var(&name));
        if matches!(func.view(), ValueView::Sub(_) | ValueView::Routine { .. }) {
            return crate::value::RowCombine::With { func };
        }
        combine
    }
}

/// How a `Z`/`X` with infix `op` combines one row (`is_zip` picks the
/// `Z=>` Pair form, which keeps a List key intact).
/// Takes the compiler-interned `op` so nothing is interned per execution.
pub(super) fn meta_row_combine(op: Symbol, is_zip: bool) -> crate::value::RowCombine {
    use crate::value::RowCombine;
    match op.as_str() {
        "" | "," => RowCombine::List,
        "=>" if is_zip => RowCombine::Pair,
        "~~" => RowCombine::SmartMatch,
        _ => RowCombine::Infix(op),
    }
}

/// The routine a bare `X` / `Z` metaoperator is (`infix:<X>`), which
/// user candidates extend.
// Cost: O(1).
fn list_infix_routine(meta: MetaKind) -> Option<&'static str> {
    match meta {
        MetaKind::Cross => Some("infix:<X>"),
        MetaKind::Zip => Some("infix:<Z>"),
        _ => None,
    }
}

pub(super) fn should_retry_with_canonical_infix_name(name: &str) -> bool {
    matches!(
        name,
        "(<=)" | "⊆" | "(>=)" | "⊇" | "(<)" | "⊂" | "(>)" | "⊃" | "⊈" | "⊉" | "⊄" | "⊅"
    )
}
