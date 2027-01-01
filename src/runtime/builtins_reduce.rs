use super::*;

#[derive(Debug, Clone, Copy)]
pub(super) enum OpAssoc {
    Left,
    Right,
    Chain,
}

impl Interpreter {
    pub(super) fn callable_produce_arity(&self, callable: &Value) -> usize {
        let (params, param_defs) = self.callable_signature(callable);
        if !param_defs.is_empty() {
            let mut total = 0usize;
            let mut required = 0usize;
            for pd in &param_defs {
                if pd.named
                    || pd.slurpy
                    || pd.double_slurpy
                    || pd.is_invocant
                {
                    continue;
                }
                total += 1;
                let is_required = pd.required || (!pd.optional_marker && pd.default.is_none());
                if is_required {
                    required += 1;
                }
            }
            if required >= 2 {
                return required;
            }
            if total >= 2 {
                return total;
            }
        }
        params.len().max(2)
    }

    /// Whether `callable` is an operator of the program declared
    /// `is assoc<list>`, whose one call takes every operand.
    // Cost: O(1) while no operator is declared with a trait of its own; else one
    // lookup by name.
    fn is_declared_list_infix(&self, callable: &Value) -> bool {
        let name = match callable.view() {
            ValueView::Sub(data) => data.name,
            ValueView::Routine { name, .. } => name,
            _ => return false,
        };
        self.infix_associativity(name.as_str())
            .is_some_and(|assoc| assoc == "list")
    }

    pub(super) fn callable_produce_assoc(&self, callable: &Value) -> OpAssoc {
        let callable_name: Option<String> = match callable.view() {
            ValueView::Sub(data) => Some(data.name.resolve()),
            ValueView::Routine { name, .. } => Some(name.resolve()),
            _ => None,
        };
        if let Some(name) = &callable_name
            && let Some(assoc) = self.infix_associativity(name)
        {
            return match assoc.as_str() {
                "right" => OpAssoc::Right,
                "chain" => OpAssoc::Chain,
                _ => OpAssoc::Left,
            };
        }
        op_associativity(callable)
    }

    /// Cost: O(e) callable calls, e = elements (every running value is kept, so
    /// the output is e values). A lazy source throws X::Cannot::Lazy before
    /// reaching here (see `lazy_lane_reification`).
    pub(super) fn eval_produce_over_items(
        &mut self,
        callable: Value,
        items: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        if items.is_empty() {
            return Ok(Vec::new());
        }
        // `&infix:<,>` takes the whole prefix at once, as `[\\,]` does.
        if is_list_infix(&callable) || self.is_declared_list_infix(&callable) {
            return (1..=items.len())
                .map(|n| self.call_sub_value(callable.clone(), items[..n].to_vec()))
                .collect();
        }
        if let Some(is_min) = extreme_infix(&callable) {
            let mut out = self.extreme_prefixes(is_min, &items)?;
            // The operator of one list is that list's own extreme.
            if let Some(first) = out.first_mut() {
                let op = if is_min { "min" } else { "max" };
                *first = self.extreme_of_one(op, first.clone())?;
            }
            return Ok(out);
        }
        if items.len() == 1 {
            return Ok(vec![items[0].clone()]);
        }

        let arity = self.callable_produce_arity(&callable);
        let step = arity.saturating_sub(1).max(1);
        let assoc = self.callable_produce_assoc(&callable);

        // `last`/`next` in the producer block follow Rakudo's one-behind emit
        // order: each accumulator value is emitted only after the NEXT reducer
        // call completes. So `last` on call N truncates the output to the
        // initial element plus calls 1..N-2 (the pending value is dropped too:
        // `(2,3,4,5).produce({ last if $^a > 7; $^a + $^b })` is `(2 5)`, and a
        // first-call `last` yields `()`), while `next` skips that step's emit
        // and keeps the accumulator unchanged.
        match assoc {
            OpAssoc::Right => {
                let mut out = Vec::new();
                let mut acc = items.last().cloned().unwrap_or(Value::NIL);
                let mut right_edge = items.len().saturating_sub(1);
                while right_edge >= step {
                    let start = right_edge - step;
                    let mut call_args = items[start..right_edge].to_vec();
                    call_args.push(acc.clone());
                    match self.reduce_call_step(&callable, call_args) {
                        Ok(new_acc) => {
                            out.push(acc);
                            acc = new_acc;
                        }
                        Err(e) if e.is_own_last() => return Ok(out),
                        Err(e) if e.is_own_next() => {}
                        Err(e) => return Err(e),
                    }
                    right_edge = start;
                }
                out.push(acc);
                Ok(out)
            }
            _ => {
                let mut out = Vec::new();
                let mut acc = items[0].clone();
                let mut idx = 1usize;
                while idx + step <= items.len() {
                    let mut call_args = vec![acc.clone()];
                    call_args.extend(items[idx..idx + step].iter().cloned());
                    match self.reduce_call_step(&callable, call_args) {
                        Ok(new_acc) => {
                            out.push(acc);
                            acc = new_acc;
                        }
                        Err(e) if e.is_own_last() => return Ok(out),
                        Err(e) if e.is_own_next() => {}
                        Err(e) => return Err(e),
                    }
                    idx += step;
                }
                out.push(acc);
                Ok(out)
            }
        }
    }

    pub(super) fn builtin_reduce(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let callable = args
            .first()
            .cloned()
            .ok_or_else(|| RuntimeError::new("reduce expects a callable as first argument"))?;

        // `reduce &f, +values` follows the one-arg rule: a SINGLE list argument
        // supplies the item list (flattened), but with several arguments each
        // one is its own item — `reduce &f, (0, 0), |@nums` keeps the seed
        // tuple `(0, 0)` as one value (the reduce-with-destructuring shape).
        let mut items = Vec::new();
        if args.len() == 2 {
            let arg = &args[1];
            // A Buf/Blob is not Iterable in rakudo, so the one-arg rule keeps
            // it whole (mirrors the `[op]` metaop reduction path).
            let is_buf = matches!(
                arg.view(),
                ValueView::Instance { attributes, .. }
                    if crate::value::value_buf::has_buf_elems(&attributes)
            );
            if matches!(arg.view(), ValueView::Hash(_)) || is_buf || arg.is_iteration_buffer_view()
            {
                items.push(arg.clone());
            } else {
                if let Some(answer) = self.reduce_endless_with(&callable, arg) {
                    return answer;
                }
                let items = self.reduced_items(&callable, arg);
                return self.reduce_list(callable, items, Some(arg));
            }
        } else {
            items.extend(args.iter().skip(1).cloned());
        }
        self.reduce_list(callable, items, None)
    }

    /// The items of `list` for the reducer `callable`: the elements' containers
    /// when it writes to its arguments (`@a.reduce(&[+=])`, #24594), so that an
    /// ordinary reduction does not box the elements.
    // Cost: O(e + p), e = elements, p = parameters of the callable.
    pub(crate) fn reduced_items(&self, callable: &Value, list: &Value) -> Vec<Value> {
        // `is rw` parameters: `@a.reduce(-> $a is rw, $b { $a += $b })`, and those
        // of a declared sub.
        let binds_containers = || match callable.view() {
            ValueView::Sub(data) => data.param_defs.iter().any(takes_rw),
            ValueView::Routine {
                name,
                is_regex: false,
                ..
            } => {
                !name.as_str().starts_with("infix:")
                    && self.callable_signature(callable).1.iter().any(takes_rw)
            }
            _ => false,
        };
        if (Self::combiner_needs_element_cells(callable) || binds_containers())
            && let Some(cells) = Self::zip_column_element_cells(&list.deref_container())
        {
            return cells;
        }
        // Other threads may restructure the list meanwhile.
        crate::runtime::value_to_list(&crate::value::container_read::read_operand(list.clone()))
    }

    /// The reduction of a list, as `.reduce` and `reduce` answer it: a routine
    /// or block of the program is called with the one element there is, or with
    /// none, and refuses them when it needs two. A built-in operator has an
    /// answer of its own for both.
    // Cost: one call for a list of at most one element; else as
    // [`Self::reduce_items`].
    pub(crate) fn reduce_list(
        &mut self,
        callable: Value,
        items: Vec<Value>,
        source: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        if items.len() < 2 && self.reducer_is_user_code(&callable) {
            let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
            return self.reduce_call_step(&callable, items);
        }
        self.reduce_items(callable, items, source)
    }

    /// The reduction of a range without an end by the built-in operator `op`:
    /// its `.sum`, `.min` or `.max`, which take no walk. An operator that
    /// would walk it for ever is refused; `None` for one that may stop early
    /// (`[===] 1..*`), and for a list that ends.
    // Cost: O(1).
    pub(crate) fn reduce_endless(
        &mut self,
        op: &str,
        list: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !list.is_range() {
            return None;
        }
        let list = list.descalarize();
        let (from, to) = crate::value::flat::range_number_ends(list)?;
        if from.is_nan() || to.is_nan() || from >= to || (from.is_finite() && to.is_finite()) {
            return None;
        }
        let method = match op {
            "+" => "sum",
            "min" | "max" => op,
            "-" | "*" | "~" => {
                return Some(Err(RuntimeError::from_exception_value(
                    crate::runtime::utils::cannot_lazy_exception(".reduce", ""),
                )));
            }
            _ => return None,
        };
        Some(self.call_method_with_values(list.clone(), method, Vec::new()))
    }

    /// [`Self::reduce_endless`] for the reducer `callable`.
    // Cost: O(1), plus one routine-table probe for a range without an end.
    pub(crate) fn reduce_endless_with(
        &mut self,
        callable: &Value,
        list: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !list.is_range() || self.reducer_is_user_code(callable) {
            return None;
        }
        let name = match callable.view() {
            ValueView::Sub(data) => data.name,
            ValueView::Routine { name, .. } => name,
            _ => return None,
        };
        let op = name.as_str().strip_prefix("infix:<")?.strip_suffix('>')?;
        self.reduce_endless(op, list)
    }

    /// Whether `callable` is code the program wrote, not a built-in routine.
    // Cost: O(1) for a block; one routine-table probe for a named routine.
    fn reducer_is_user_code(&self, callable: &Value) -> bool {
        let (name, is_sub) = match callable.view() {
            ValueView::Sub(data) => (data.name.resolve(), true),
            ValueView::Routine { name, .. } => (name.resolve(), false),
            _ => return false,
        };
        match name
            .strip_prefix("infix:<")
            .and_then(|rest| rest.strip_suffix('>'))
        {
            Some(op) => {
                crate::runtime::reduction_identity_opt(op).is_none()
                    && self.has_declared_function(&name)
            }
            None => is_sub || self.has_declared_function(&name),
        }
    }

    /// Cost: O(e) callable calls, e = elements, plus whatever each step costs on
    /// its growing accumulator; the builtin `.reduce(&[~])` appends in place,
    /// O(t) amortized in the result's chars t, and `.reduce(&[*])` over plain
    /// Ints is a balanced product (`int_product`).
    pub(crate) fn reduce_items(
        &mut self,
        callable: Value,
        items: Vec<Value>,
        source: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        if items.is_empty() {
            // An empty reduce returns the operator's identity element (`0` for
            // `+`, `""` for `~`, `1` for `*`, `True` for chaining comparisons, …),
            // matching raku (`[+] ()` is `0`; `().reduce(&infix:<+>)` is `0`;
            // `reduce &infix:<*>, ()` is `1`). An operator with no known identity
            // (a bare block) yields Nil. An *undefined* invocant is caught earlier
            // by `dispatch_reduce_method` and returns Nil regardless of operator.
            let op_name = match callable.view() {
                ValueView::Sub(data) => Some(data.name.resolve()),
                ValueView::Routine { name, .. } => Some(name.resolve()),
                _ => None,
            };
            return Ok(match op_name {
                Some(op) => {
                    let bare_op = op
                        .strip_prefix("infix:<")
                        .and_then(|s| s.strip_suffix('>'))
                        .unwrap_or(op.as_str());
                    crate::runtime::reduction_identity_opt(bare_op)
                        .unwrap_or_else(|| crate::runtime::no_zero_arg_meaning_failure(bare_op))
                }
                None => Value::NIL,
            });
        }
        // Two operands are the binary `max`, which the fold below calls.
        if is_list_infix(&callable)
            || (items.len() > 2 && extreme_infix(&callable).is_some())
            || self.is_declared_list_infix(&callable)
        {
            return self.call_sub_value(callable, items);
        }
        if items.len() == 1 {
            // A single-element reduce returns the element's *value* coerced to the
            // operator's natural type — NOT `identity op elem` (that would negate
            // for `-`, invert for `/`, etc.). Raku: `[+] "2"` is `2` (Int), `[-] 10`
            // is `10`, `[~] 5` is `"5"` (Str). Numeric operators coerce the element
            // to Numeric; `~` (and other string ops) coerce to Str; everything else
            // (e.g. `[,]`, `[max]`, chaining ops) returns the element unchanged.
            let op_name = match callable.view() {
                ValueView::Sub(data) => Some(data.name.resolve()),
                ValueView::Routine { name, .. } => Some(name.resolve()),
                _ => None,
            };
            let elem = items.into_iter().next().unwrap();
            if let Some(ref op) = op_name {
                // Strip infix:<...> wrapper if present
                let bare_op = op
                    .strip_prefix("infix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .unwrap_or(op.as_str());
                if matches!(
                    bare_op,
                    "+" | "-" | "*" | "/" | "%" | "**" | "+|" | "+&" | "+^"
                ) {
                    let elem = elem.deref_container();
                    // The one-argument candidate is `.Numeric`: a string that
                    // is no number is its Failure, which `+` throws.
                    if let ValueView::Str(s) = elem.view()
                        && crate::runtime::str_numeric::parse_raku_str_to_numeric(&s).is_none()
                    {
                        return if bare_op == "+" {
                            Err(crate::builtins::methods_0arg::str_numeric_error(&s))
                        } else {
                            Ok(crate::builtins::methods_0arg::str_numeric_failure(&s))
                        };
                    }
                    let is_real = self.is_real_role_object(&elem);
                    if !is_real {
                        crate::runtime::require_numeric_candidate(&elem)?;
                    }
                    if is_real
                        || crate::builtins::method_table::list_aggregate::is_dispatched_addend(&elem)
                    {
                        return self.call_method_with_values(elem, "Numeric", Vec::new());
                    }
                    return Ok(crate::runtime::utils::coerce_to_numeric(elem));
                }
                // `~` of one Blob is that Blob.
                if matches!(bare_op, "~" | "x") && !Interpreter::is_buf_value(&elem) {
                    return Ok(Value::str(elem.to_str_context()));
                }
            }
            // A chain of one operand holds.
            if let Some(ref op) = op_name
                && let bare_op = op
                    .strip_prefix("infix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .unwrap_or(op.as_str())
                && crate::runtime::reduction_identity_opt(bare_op)
                    .is_some_and(|identity| matches!(identity.view(), ValueView::Bool(true)))
                && matches!(self.callable_reduce_assoc(&callable), OpAssoc::Chain)
            {
                return Ok(Value::TRUE);
            }
            return Ok(elem);
        }

        // A built-in operator computes with what a `Proxy` element holds.
        let mut items = items;
        if matches!(callable.view(), ValueView::Routine { .. }) {
            for item in &mut items {
                if let std::borrow::Cow::Owned(fetched) = self.fetched_element(item)? {
                    *item = fetched;
                }
            }
        }
        let arity = self.reduce_callable_arity(&callable);
        let step = arity.saturating_sub(1).max(1);
        let assoc = self.callable_reduce_assoc(&callable);
        let is_thunky = is_thunky_reduce_op(&callable);
        let array = source.and_then(|list| self.reduction_source(&callable, list));
        let operand = |i: usize| Self::named_reduction_item(array, &items[i], i);

        match assoc {
            OpAssoc::Right => {
                let mut acc = operand(items.len() - 1);
                let mut right_edge = items.len().saturating_sub(1);
                let mut out = Ok(());
                while right_edge >= step {
                    let start = right_edge - step;
                    let mut call_args: Vec<_> = (start..right_edge).map(operand).collect();
                    call_args.push(acc.clone());
                    right_edge = start;
                    // `last` inside the reduce block stops and keeps the current
                    // accumulator; `next` skips this step, also keeping the accumulator.
                    match self.reduce_call_step(&callable, call_args) {
                        Ok(v) => {
                            acc = if is_thunky {
                                match Self::dethunk(self, v) {
                                    Ok(d) => d,
                                    Err(e) => {
                                        out = Err(e);
                                        break;
                                    }
                                }
                            } else {
                                v
                            };
                        }
                        Err(e) if e.is_own_last() => break,
                        Err(e) if e.is_own_next() => continue,
                        Err(e) => {
                            out = Err(e);
                            break;
                        }
                    }
                }
                out.map(|()| acc)
            }
            OpAssoc::Chain => {
                let mut result = true;
                for i in 0..items.len() - 1 {
                    let v = self.reduce_call_step(
                        &callable,
                        vec![operand(i), operand(i + 1)],
                    )?;
                    if !v.truthy() {
                        result = false;
                        break;
                    }
                }
                Ok(Value::truth(result))
            }
            OpAssoc::Left => {
                // The builtin `&[~]` (no user `infix:<~>` candidate in scope)
                // folds through the `~` operator itself with the accumulator
                // moved in, so an unshared accumulated `Str` grows in place.
                // Passing it through the routine-call path held a second
                // reference to it and copied the whole string on every step,
                // making `.reduce(&[~])` quadratic (#9161).
                let builtin_concat = step == 1
                    && matches!(callable.view(), ValueView::Routine { name, .. }
                        if name.as_str() == "infix:<~>")
                    && !self.user_infix_override("infix:<~>");
                // The builtin `&[*]` over plain Ints is their product, as `[*]` is.
                if step == 1
                    && matches!(callable.view(), ValueView::Routine { name, .. }
                        if name.as_str() == "infix:<*>")
                    && !self.user_infix_override("infix:<*>")
                    && let Some(product) = crate::builtins::arith::int_product(&items)
                {
                    return Ok(product);
                }
                let mut acc = operand(0);
                let mut idx = 1usize;
                let mut out = Ok(());
                if builtin_concat {
                    for item in &items[1..] {
                        let left = std::mem::replace(&mut acc, Value::NIL);
                        match self.infix_concat(left, item.clone()) {
                            Ok(v) => acc = v,
                            Err(e) => {
                                out = Err(e);
                                break;
                            }
                        }
                    }
                    idx = items.len();
                }
                while idx + step <= items.len() {
                    let mut call_args = vec![acc.clone()];
                    call_args.extend((idx..idx + step).map(operand));
                    idx += step;
                    // `last` inside the reduce block stops and keeps the current
                    // accumulator; `next` skips this step, also keeping the accumulator.
                    match self.reduce_call_step(&callable, call_args) {
                        Ok(v) => {
                            acc = if is_thunky {
                                match Self::dethunk(self, v) {
                                    Ok(d) => d,
                                    Err(e) => {
                                        out = Err(e);
                                        break;
                                    }
                                }
                            } else {
                                v
                            };
                        }
                        Err(e) if e.is_own_last() => break,
                        Err(e) if e.is_own_next() => continue,
                        Err(e) => {
                            out = Err(e);
                            break;
                        }
                    }
                }
                out.map(|()| acc)
            }
        }
    }

    /// Call one reduce/produce step. Compiled-first: a `Sub` carrying bytecode
    /// dispatches through the VM closure path; the `call_sub_value` AST
    /// carrier re-compiles `data.body` on every step (Digest::RIPEMD's
    /// 80-round reduce lambda paid a full recompile — including its
    /// `BEGIN`-array's five anon subs — per round, per task).
    fn reduce_call_step(
        &mut self,
        callable: &Value,
        call_args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let has_bytecode = matches!(
            callable.view(),
            ValueView::Sub(d) if d.compiled_code.is_some() || d.compiled_routine.is_some()
        );
        if has_bytecode {
            if let Some(result) = self.try_native_call_closure_light_container(callable, &call_args) {
                return result;
            }
            self.vm_call_on_value(callable.clone(), call_args, None)
        } else {
            self.call_sub_value(callable.clone(), call_args)
        }
    }


    fn dethunk(&mut self, val: Value) -> Result<Value, RuntimeError> {
        // The item can be the container of a `&` variable.
        let code = val.deref_clone();
        match code.view() {
            ValueView::Sub(_) | ValueView::WeakSub(_) => self.call_sub_value(code, vec![]),
            _ => Ok(val),
        }
    }

    pub(super) fn reduce_callable_arity(&self, callable: &Value) -> usize {
        let (params, param_defs) = self.callable_signature(callable);
        if !param_defs.is_empty() {
            let mut total = 0usize;
            let mut required = 0usize;
            for pd in &param_defs {
                if pd.named
                    || pd.slurpy
                    || pd.double_slurpy
                    || pd.is_invocant
                {
                    continue;
                }
                total += 1;
                let is_required = pd.required || (!pd.optional_marker && pd.default.is_none());
                if is_required {
                    required += 1;
                }
            }
            if required >= 2 {
                return required;
            }
            if total >= 2 {
                return total;
            }
        }
        params.len().max(2)
    }

    pub(super) fn callable_reduce_assoc(&self, callable: &Value) -> OpAssoc {
        // Check the name in the operator_assoc map first (handles `is assoc<...>` trait)
        let name = match callable.view() {
            ValueView::Sub(data) => Some(data.name.resolve()),
            ValueView::Routine { name, .. } => Some(name.resolve()),
            _ => None,
        };
        if let Some(ref name_str) = name {
            if let Some(assoc) = self.infix_associativity(name_str) {
                return match assoc.as_str() {
                    "right" => OpAssoc::Right,
                    "chain" => OpAssoc::Chain,
                    _ => OpAssoc::Left,
                };
            }
            // Also try the infix:<name> form
            let infix_name = format!("infix:<{}>", name_str);
            if let Some(assoc) = self.infix_associativity(&infix_name) {
                return match assoc.as_str() {
                    "right" => OpAssoc::Right,
                    "chain" => OpAssoc::Chain,
                    _ => OpAssoc::Left,
                };
            }
        }
        op_associativity(callable)
    }

    pub(super) fn builtin_produce(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let callable = args
            .first()
            .map(|callable| callable.descalarize().clone())
            .ok_or_else(|| RuntimeError::new("produce expects a callable as first argument"))?;
        if !matches!(
            callable.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        ) {
            return Err(RuntimeError::new(
                "produce expects a callable as first argument",
            ));
        }

        let mut items = Vec::new();
        for arg in args.iter().skip(1) {
            if matches!(arg.view(), ValueView::Hash(_)) || arg.is_quanthash() {
                items.push(arg.clone());
            } else {
                items.extend(self.reduced_items(&callable, arg));
            }
        }
        let out = self.eval_produce_over_items(callable, items)?;
        Ok(Value::seq(out))
    }

    /// zip:with — zip lists using a custom combining function.
    // Cost: O(sum e_i + n * r), e_i = elements of the i-th of n lists (each
    // copied whole), r = rows (the shortest list), plus one combiner call per
    // pair folded. When every column is lazy the result is a lazy pipe
    // (`PipeAdaptor::Zip`) costing O(n) pulls plus the fold per row pulled.
    pub(super) fn builtin_zip_with(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut raw_inputs: Vec<&Value> = Vec::new();
        let mut with_fn: Option<Value> = None;
        for arg in args {
            if let ValueView::Pair(key, val) = arg.view()
                && key == "with"
            {
                with_fn = Some((*val).clone());
                continue;
            }
            raw_inputs.push(arg);
        }
        let combiner = with_fn.ok_or_else(|| RuntimeError::new("zip: missing :with argument"))?;
        if raw_inputs.is_empty() {
            // `zip` returns a Seq, with or without `:with` -- `zip().raku` and
            // `zip(with => &infix:<+>).raku` are both `().Seq` in raku. The
            // no-`:with` path already did; this one handed back a List, which
            // is how a chained `Zop` (`(1,2) Z+ (3,4) Z+ (5,6)`, lowered to this
            // multi-way call) answered `(9, 12)` where raku says `(9, 12).Seq`.
            return Ok(Value::seq(vec![]));
        }
        let mut columns: Vec<Value> = raw_inputs.iter().map(|v| (*v).clone()).collect();
        // The single-argument rule (`+@lol`): a lone list is the list of columns.
        if let [only] = &columns[..] {
            columns = self.slurped_infix_operands(",", std::slice::from_ref(only))?;
        }
        crate::value::lazy_iterator_use::own_lazy_operands(&mut columns)?;
        let combine = crate::value::RowCombine::With {
            func: combiner.clone(),
        };
        if let Some(pipe) = Self::lazy_zip_pipe(&columns, combine) {
            return Ok(pipe);
        }
        let rows = if Self::combiner_needs_element_cells(&combiner) {
            self.zip_rows_with_element_containers(&columns)?
        } else {
            self.zip_rows_bounded(&columns)?
        };
        let mut result = Vec::with_capacity(rows.len());
        for row in rows {
            result.push(self.zip_with_combine_row(&combiner, row)?);
        }
        Ok(Value::seq(result))
    }

    /// Whether the `:with` routine of a `zip` or `cross` may write the elements
    /// it is given (`cross(@a, 3, with => -> \a, \b { a = a + b })`), so it
    /// must get their containers and not their values.
    // Cost: O(p * n), p = parameters, n = AST nodes of the routine's body.
    pub(super) fn combiner_needs_element_cells(combiner: &Value) -> bool {
        match combiner.view() {
            ValueView::Sub(data) => {
                crate::runtime::callback_containers::callback_needs_element_cells(&data)
            }
            // `&[+=]` assigns to its first argument.
            ValueView::Routine { name, .. } => name
                .as_str()
                .strip_prefix("infix:<")
                .and_then(|rest| rest.strip_suffix('>'))
                .is_some_and(mutsu_syntax::rakuast::function_meta::is_assignment_op),
            _ => false,
        }
    }

    /// Plain `zip(...)` (no `:with`) with an unbounded column: a lazy pipe
    /// when every column is unbounded, otherwise the rows the finite columns
    /// bound, pulling the unbounded ones only that far. `None` when every
    /// column is finite (the native `zip` handles it) or `:with` is present.
    // Cost: O(n) to classify the n columns, then as `zip_rows_bounded` /
    // O(n) pulls per row pulled from the lazy result.
    pub(crate) fn builtin_zip_unbounded(
        &mut self,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if args.iter().any(|a| matches!(a.view(), ValueView::Pair(..))) {
            return Ok(None);
        }
        // The single-argument rule (`+@lol`): one list argument is the list
        // of columns.
        let columns: Vec<Value> = match args {
            [single] => match single.view() {
                ValueView::Array(items, kind) if !kind.is_itemized() => items.to_vec(),
                ValueView::Seq(items) => items.to_vec(),
                _ => return Ok(None),
            },
            _ => args.to_vec(),
        };
        // An `Array` with a lazy tail is a column of its elements: its lazy
        // view, not its reified prefix alone (ADR-19760, #20142).
        let mut tailed = Vec::new();
        let mut columns: Vec<Value> = columns
            .into_iter()
            .map(|c| {
                let array = c.deref_container();
                match Self::lazy_array_view(&array) {
                    Some(view) => {
                        tailed.push(array);
                        view
                    }
                    None => c,
                }
            })
            .collect();
        if !columns.iter().any(crate::vm::is_unbounded_operand) {
            return Ok(None);
        }
        crate::value::lazy_iterator_use::own_lazy_operands(&mut columns)?;
        if let Some(pipe) = Self::lazy_zip_pipe(&columns, crate::value::RowCombine::List) {
            return Ok(Some(pipe));
        }
        let rows = self.zip_rows_bounded(&columns)?;
        self.reify_zipped_tailed_arrays(&tailed, rows.len())?;
        Ok(Some(Value::seq(
            rows.into_iter().map(Value::array).collect(),
        )))
    }

    /// Combine one row of a `zip(..., :with(&op))` or `cross` by the operator's
    /// associativity (or all at once for the multi-arg set operators). The
    /// single home for this rule: the eager `zip:with` and
    /// `cross:with` and the lazy `PipeAdaptor` stages all call it.
    // Cost: O(n) combiner calls, n = elements in the row.
    pub(crate) fn zip_with_combine_row(
        &mut self,
        combiner: &Value,
        mut elements: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // An operator reads an element that is not there; a block may write it.
        if !Self::combiner_needs_element_cells(combiner) {
            elements.iter_mut().for_each(Value::read_missing_element);
        }
        // Rakudo hands `infix:<...>` the row as its one argument, so that
        // `zip(1, 3, with => &infix:<...>)` is `(1 3)`.
        if infix_routine_name(combiner).is_some_and(|op| Interpreter::is_sequence_infix(&op)) {
            return self.call_row_combiner(combiner, vec![Value::array(elements)]);
        }
        // A lone element is an operator's own business (`infix:<,>` makes a
        // list of it).
        if elements.len() == 1 && infix_routine_name(combiner).is_some() {
            return self.call_row_combiner(combiner, elements);
        }
        if elements.len() <= 1 {
            return Ok(elements.into_iter().next().unwrap_or(Value::NIL));
        }
        if elements.len() > 2
            && (combiner_needs_multi_arg(combiner) || self.is_declared_list_infix(combiner))
        {
            // Pass all elements at once for operators with special
            // multi-arg semantics (e.g. set symmetric difference).
            return self.call_row_combiner(combiner, elements);
        }
        match self.callable_reduce_assoc(combiner) {
            OpAssoc::Right => {
                // Right-associative: fold from right
                let mut rev = elements.into_iter().rev();
                let mut acc = rev.next().unwrap_or(Value::NIL);
                for elem in rev {
                    acc = self.call_row_combiner(combiner, vec![elem, acc])?;
                }
                Ok(acc)
            }
            OpAssoc::Chain => {
                // Chain-associative: the answer is that of the last pair asked,
                // the first that is false.
                let mut answer = Value::truth(true);
                for pair in elements.windows(2) {
                    let pair = vec![pair[0].clone(), pair[1].clone()];
                    answer = self.call_row_combiner(combiner, pair)?;
                    if !answer.truthy() {
                        break;
                    }
                }
                Ok(answer)
            }
            OpAssoc::Left => {
                // Left-associative (default): fold from left
                let mut acc = elements[0].clone();
                for elem in &elements[1..] {
                    acc = self.call_row_combiner(combiner, vec![acc, elem.clone()])?;
                }
                Ok(acc)
            }
        }
    }

    /// Call the routine that combines a row. One that returns no container
    /// (neither `is rw` nor `is raw`) hands on the value of a `Proxy` it
    /// returns, as its call by name does.
    // Cost: one call.
    fn call_row_combiner(
        &mut self,
        combiner: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let fetches = matches!(combiner.view(),
            ValueView::Sub(data) if data.fetches_returned_proxy());
        let result = self.call_sub_value(combiner.clone(), args)?;
        self.maybe_fetch_rw_proxy(result, fetches)
    }

    /// Whether `.produce(&callable)` can stream one element per step (a
    /// two-argument, non-right-associative reducer), so a lazy invocant can
    /// become a `PipeAdaptor::Produce` stage instead of being forced.
    pub(crate) fn produce_streams(&self, callable: &Value) -> bool {
        matches!(
            callable.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        ) && self.callable_produce_arity(callable) == 2
            && !matches!(self.callable_produce_assoc(callable), OpAssoc::Right)
    }

    /// One `produce` step: fold `elem` into `acc` (shared with the eager
    /// `eval_produce_over_items` through `reduce_call_step`).
    pub(crate) fn produce_step(
        &mut self,
        callable: &Value,
        acc: Value,
        elem: Value,
    ) -> Result<Value, RuntimeError> {
        self.reduce_call_step(callable, vec![acc, elem])
    }


}

/// Whether `param` is a positional `is rw` or `is raw` one.
// Cost: O(t), t = traits.
fn takes_rw(param: &crate::ast::ParamDef) -> bool {
    !param.named && param.traits.iter().any(|t| t == "rw" || t == "raw")
}

fn is_thunky_reduce_op(callable: &Value) -> bool {
    let name = match callable.view() {
        ValueView::Routine { name, .. } => name.resolve(),
        ValueView::Sub(data) => data.name.resolve(),
        _ => return false,
    };
    matches!(
        name.as_str(),
        "infix:<&&>" | "infix:<||>" | "infix:<and>" | "infix:<or>"
    )
}

/// Check if a combiner operator needs all elements passed at once
/// (multi-arg semantics) rather than pairwise folding. This is true
/// for the list-associative operators, whose n-ary call is not a left fold
/// (`(^)`, `,`, `Z`, `|`).
fn combiner_needs_multi_arg(func: &Value) -> bool {
    is_list_infix(func)
        || infix_routine_name(func).is_some_and(|op| {
            matches!(
                op.as_str(),
                "(^)" | "⊖" | "(-)" | "∖" | "(|)" | "∪" | "(&)" | "∩" | "(.)" | "⊍" | "(+)" | "⊎"
            )
        })
}

/// Whether `func` is the core routine of an operator whose one call takes
/// every operand (`infix:<,>`, `infix:<Z>`).
// Cost: O(1), a string match.
fn is_list_infix(func: &Value) -> bool {
    infix_routine_name(func).is_some_and(|op| {
        matches!(
            op.as_str(),
            "," | "X" | "Z" | "|" | "&" | "^" | "minmax" | "^^" | "xor"
        )
    })
}

/// Whether `func` is the core routine `&infix:<min>` (`true`) or `&infix:<max>`
/// (`false`), whose call with more than two operands compares them as a list.
// Cost: O(1), a string match.
fn extreme_infix(func: &Value) -> Option<bool> {
    match infix_routine_name(func)?.as_str() {
        "min" => Some(true),
        "max" => Some(false),
        _ => None,
    }
}

/// The operator a core routine value (`&infix:<op>`) names.
// Cost: O(1).
fn infix_routine_name(func: &Value) -> Option<String> {
    let ValueView::Routine { name, .. } = func.view() else {
        return None;
    };
    let name = name.resolve();
    let op = name.strip_prefix("infix:<")?.strip_suffix('>')?;
    Some(op.to_string())
}

/// Determine the associativity of an operator from its name.
pub(super) fn op_associativity(func: &Value) -> OpAssoc {
    let name_str = match func.view() {
        ValueView::Routine { name, .. } => name.resolve(),
        _ => return OpAssoc::Left,
    };
    // Extract the operator from "infix:<op>"
    let op = name_str
        .strip_prefix("infix:<")
        .and_then(|s: &str| s.strip_suffix('>'))
        .map(|s| s.to_string())
        .unwrap_or_else(|| name_str.clone());
    match op.as_str() {
        "**" => OpAssoc::Right,
        // NOTE: `x`/`xx` (list/string repeat) are LEFT-associative in Raku
        // (`raku -e 'say [x] "a", 2, 3'` == "aaaaaa", i.e. `("a" x 2) x 3`),
        // unlike `=`/`:=`/`=>` which genuinely right-associate. They fall
        // through to the `_ => OpAssoc::Left` default below.
        "=" | ":=" | "=>" => OpAssoc::Right,
        "eqv" | "===" | "==" | "!=" | "<" | ">" | "<=" | ">=" | "eq" | "ne" | "lt" | "gt"
        | "le" | "ge" | "~~" | "=~=" | "=:=" | "!=:=" => OpAssoc::Chain,
        _ => OpAssoc::Left,
    }
}
