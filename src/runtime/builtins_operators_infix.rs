use super::*;
use crate::rakuast::hyper_assign::assignment_metaop_base;
use crate::value::ValueView;

/// Whether `op` names a built-in set operator (ASCII or Unicode spelling).
// Cost: O(1).
pub(crate) fn is_set_operator(op: &str) -> bool {
    matches!(
        op,
        "(-)"
            | "∖"
            | "(|)"
            | "∪"
            | "(&)"
            | "∩"
            | "(.)"
            | "⊍"
            | "(+)"
            | "⊎"
            | "(^)"
            | "⊖"
            | "(elem)"
            | "∈"
            | "(cont)"
            | "∋"
            | "(<=)"
            | "⊆"
            | "(>=)"
            | "⊇"
            | "⊈"
            | "⊉"
            | "⊄"
            | "⊅"
            | "(<)"
            | "⊂"
            | "(>)"
            | "⊃"
            | "(==)"
            | "≡"
            | "≢"
    )
}

impl Interpreter {
    /// Whether `callable` is the captured multi family bound as `&{infix_name}`
    /// whose candidates `try_user_infix` has just declined: dispatching the
    /// family again would reach this built-in operator once more, forever
    /// (the same `multi infix:` imported by an `EXPORT` hook and a direct
    /// `use`).
    // Cost: O(1).
    pub(super) fn declined_captured_family(&self, infix_name: &str, callable: &Value) -> bool {
        self.user_infix_override(infix_name)
            && matches!(callable.view(), ValueView::Sub(data)
                if data.env.get_sym(crate::symbol::wk::multi_dispatch_candidates()).is_some())
    }

    pub(crate) fn call_infix_routine(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.call_infix_routine_in(op, args, false)
    }

    /// The core operator `op` applied to `args`, ignoring every candidate of
    /// the same name the program or an import declared (`&CORE::infix:<op>`).
    // Cost: as `call_infix_routine`.
    pub(crate) fn call_core_infix_routine(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.call_infix_routine_in(op, args, true)
    }

    /// The routine `name` of the CORE setting called with `args`: the built-in
    /// operator or routine, never a same-named declaration of the program.
    // Cost: O(1) dispatch beyond the built-in's own cost.
    pub(crate) fn call_core_routine(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(op) = name
            .strip_prefix("infix:<")
            .and_then(|s| s.strip_suffix('>'))
        {
            return self.call_core_infix_routine(Self::normalize_unicode_infix(op), &args);
        }
        if let Some(answer) = self.native_prefix_next_candidate(name, &args) {
            return answer;
        }
        // `&CORE::last()` / `&CORE::next()` / `&CORE::redo()` raise the
        // loop-control signal even when the program or an import declares a
        // routine of that name (ParaSeq's `last` wrapper calls it).
        if let Some(control) = match name {
            "last" => Some(crate::value::Control::Last),
            "next" => Some(crate::value::Control::Next),
            "redo" => Some(crate::value::Control::Redo),
            _ => None,
        } {
            let label = match args.first().map(Value::view) {
                Some(ValueView::Str(l)) => Some(l.to_string()),
                _ => None,
            };
            let mut signal = crate::runtime::loop_handler_depth::loop_control_signal(control, label);
            // A value argument (`last VALUE`, v6.e) is the iteration's result.
            if let Some(v) = args.first()
                && !matches!(v.view(), ValueView::Str(_))
            {
                signal.return_value = Some(v.clone());
            }
            return Err(signal);
        }
        let (args, _) = self.sanitize_call_args_owned(args);
        // The method the routine calls runs its wrappers, as for a call by name.
        if self.types.has_any_wrap_chains()
            && !args
                .iter()
                .any(|arg| matches!(arg.view(), ValueView::Pair(..)))
            && let Some(result) =
                self.call_wrapped_method_of_core_sub(Symbol::intern(name), args.clone())
        {
            return result;
        }
        match self.call_function_arms(name, args.clone(), None) {
            // A routine over all of its arguments (`sum(1, 2)`), or of none
            // (the term `rand`).
            Err(err)
                if err.is_multi_no_match()
                    && args.len() != 1
                    && let Some(answer) =
                        crate::builtins::native_function(Symbol::intern(name), &args) =>
            {
                answer
            }
            Err(err)
                if err.is_multi_no_match()
                    && name == "comb"
                    && let [matcher, text, limit @ ..] = args.as_slice() =>
            {
                self.comb_routine(matcher, text, limit)
            }
            // A `Cool` routine (`abs`, `uc`, `sqrt`, ...) is its invocant's
            // method of the same name.
            Err(err) if err.is_multi_no_match() && !args.is_empty() => {
                let rest = args[1..].to_vec();
                self.call_method_with_values(args[0].clone(), name, rest)
            }
            result => result,
        }
    }

    /// `comb($matcher, $text)` and `comb($matcher, $text, $limit)`: the text is
    /// the invocant of the method.
    // Cost: that of the method `comb`.
    pub(crate) fn comb_routine(
        &mut self,
        matcher: &Value,
        text: &Value,
        limit: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut args = vec![matcher.clone()];
        args.extend_from_slice(limit);
        self.call_method_with_values(text.clone(), "comb", args)
    }

    /// The call of the built-in routine value `&name` (a `Routine` of the
    /// setting) where the calling scope has a routine or a `&name` variable
    /// of its own: the value is the built-in one wherever it is called
    /// (#25866). Also where a method is wrapped, which the routine may be a
    /// call of. `None` otherwise, or for a value that is no routine of the
    /// setting.
    // Cost: O(1) hashed probes beyond the built-in's own cost.
    pub(crate) fn call_shadowed_core_routine(
        &mut self,
        package: Symbol,
        name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::qualified::is_global_package(package) {
            return None;
        }
        let text = name.as_str();
        let operator = |kind: &str| {
            text.strip_prefix(kind)
                .and_then(|s| s.strip_prefix(":<"))
                .and_then(|s| s.strip_suffix('>'))
        };
        let is_operator = text.contains("fix:<");
        let built_in = if is_operator {
            crate::runtime::lexical_imports::extends_builtin_operator(text)
        } else {
            Self::is_builtin_routine_name(text)
        };
        let taken = self
            .env()
            .get_sym(crate::runtime::dispatch_key::amp_sym(name))
            .is_some()
            || self.has_declared_function_cached(text)
            || self.has_multi_candidates(text);
        let method_wrapped = !is_operator && self.types.has_any_wrap_chains();
        if !built_in || !(taken || method_wrapped) {
            return None;
        }
        if let (Some(op), [arg]) = (operator("prefix"), args) {
            return self.core_prefix_op(op, arg);
        }
        if let (Some(op), [arg]) = (operator("postfix"), args) {
            return self.core_postfix_op(op, arg);
        }
        if is_operator && operator("infix").is_none() {
            return None;
        }
        Some(self.call_core_routine(text, args.to_vec()))
    }

    // `core_only` skips the user candidates, the `&infix:<op>` env callable
    // and the expression-evaluation fallback (which would resolve the
    // operator by name again).
    fn call_infix_routine_in(
        &mut self,
        op: &str,
        args: &[Value],
        core_only: bool,
    ) -> Result<Value, RuntimeError> {
        // `&infix:<=:=>($a, $b)` reached through a code object (`my &f =
        // &[=:=]; f($a, $b)`): the operands arrive as values, but the call
        // site named the variables it passed, and `=:=` asks whether those
        // are one container. Two named scalar variables are identical only
        // when they share a binding root.
        if let [left, right] = args
            && matches!(op, "=:=" | "!=:=")
            && (left.unwrap_varref().is_container_ref()
                || right.unwrap_varref().is_container_ref())
        {
            let left = self
                .call_site_source_cell(0)
                .unwrap_or_else(|| left.unwrap_varref());
            let right = self
                .call_site_source_cell(1)
                .unwrap_or_else(|| right.unwrap_varref());
            let same = Self::operands_are_one_container(left, right);
            return Ok(Value::truth(same == (op == "=:=")));
        }
        if args.len() == 2
            && matches!(op, "=:=" | "!=:=")
            && let Some(same) = self.call_site_containers_identical(args)
        {
            return Ok(Value::truth(same == (op == "=:=")));
        }
        // A plain binary operator on two operands needs none of the meta, set,
        // sequence or short-circuit handling below (#15847). The one operand
        // shape that still does is the parser's `method` marker.
        if args.len() == 2
            && let Some(plain) = super::builtins_operators_infix_pair::plain_infix(op)
            && !matches!(args[0].view(), ValueView::Str(s) if s.as_str() == "method")
        {
            return self.infix_pair(op, Some(plain), args[0].clone(), &args[1], core_only);
        }
        if let Some(answer) = self.infix_routine_shape(op, args, core_only)? {
            return Ok(answer);
        }
        // Hyper meta-operators called via their subroutine name, e.g.
        // `&infix:<<<+>>>(@a, @b)` / `&infix:<»+«>(@a, @b)`. Apply the inner
        // operator elementwise according to the dwim sides.
        if args.len() == 2
            && let Some((inner, dwim_left, dwim_right)) = parse_hyper_infix(op)
        {
            return self.apply_hyper_infix(inner, dwim_left, dwim_right, &args[0], &args[1]);
        }
        // Assignment meta-operator called as a routine, e.g. `&[+=]` / `&[~=]`.
        // When the left operand is a writable reference (passed by a hyper
        // function-op or any rw caller), compute the base op and write the
        // result back into the referenced variable, mirroring `$a op= $b`.
        if args.len() == 2
            && let Some(base) = assignment_metaop_base(op)
            && let Some((source_name, inner, _)) =
                crate::runtime::types::indexed_varref_from_value(&args[0])
        {
            let result = self.call_infix_routine(base, &[inner, args[1].clone()])?;
            self.env.insert(source_name, result.clone());
            return Ok(result);
        }
        let is_set_op = is_set_operator(op);
        // Numeric operators whose only one-arg CORE candidate is `(\a)`: the lone
        // operand is numified as is (`infix:<+>($[1,2])` is 2), never spread.
        let is_one_arg_numify_op = matches!(op, "+" | "-" | "*" | "/" | "**" | "%" | "gcd" | "lcm");
        // A multi-dimensional shaped array is a set operand through its
        // leaves, as in the operator form (`3 ∈ @c`, #14308).
        let leaves;
        let args = if is_set_op {
            leaves = args
                .iter()
                .map(|arg| crate::value::shaped_array::shaped_array_leaves_list(arg).unwrap_or_else(|| arg.clone()))
                .collect::<Vec<_>>();
            &leaves[..]
        } else {
            args
        };
        // The list-taking operators read a lone iterable as their operands.
        let args: Vec<Value> = if args.len() == 1
            && matches!(op, "max" | "min" | "minmax" | "andthen" | "notandthen" | "orelse")
        {
            self.slurped_infix_operands(op, args)?
        } else {
            args.to_vec()
        };
        // `&infix:<orelse>(Nil, *.self)`: the routine form of the
        // topicalizing operators calls a Callable operand with the value so far.
        if matches!(op, "orelse" | "andthen" | "notandthen")
            && args.iter().skip(1).any(|arg| arg.as_sub().is_some())
        {
            return self.fold_topicalizing_infix(op, &args);
        }
        if args.len() == 2 {
            match op {
                "(elem)" | "∈" => {
                    return self.eval_counting_with_junctions(
                        args[0].clone(),
                        args[1].clone(),
                        Self::eval_set_elem_values,
                    );
                }
                "(cont)" | "∋" => {
                    return self.eval_counting_with_junctions(
                        args[0].clone(),
                        args[1].clone(),
                        Self::eval_set_cont_values,
                    );
                }
                _ => {}
            }
        }
        if op == "x" || op == "xx" {
            return self.call_repeat_infix(op, &args);
        }
        // Parser normalization fallback: `method foo { ... }` can appear as
        // InfixFunc(name="foo", left=BareWord("method"), right=[ArrayLiteral(...)]).
        // Treat this as a Method object value.
        // (`BareWord("method")` evaluates to a plain `Str`, so only a `Str`
        // can be the marker; stringifying every operand to test for it
        // allocated on each operator call.)
        if matches!(args.first().map(Value::view), Some(ValueView::Str(s)) if s.as_str() == "method")
        {
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("name".to_string(), Value::str(op.to_string()));
            attrs.insert("is_dispatcher".to_string(), Value::FALSE);
            let mut sig_attrs = std::collections::HashMap::new();
            sig_attrs.insert("params".to_string(), Value::array(Vec::new()));
            attrs.insert(
                "signature".to_string(),
                Value::make_instance(crate::sym!("Signature"), sig_attrs),
            );
            attrs.insert("returns".to_string(), Value::package(crate::sym!("Mu")));
            attrs.insert("of".to_string(), Value::package(crate::sym!("Mu")));
            return Ok(Value::make_instance(crate::sym!("Method"), attrs));
        }
        if args.is_empty() {
            return Ok(reduction_identity(op));
        }
        if args.len() == 1 {
            if op == "minmax" {
                return self.minmax_of(args.iter());
            }
            // An undefined value has no place in the order.
            if matches!(op, "max" | "min") && !crate::runtime::types::value_is_defined(&args[0]) {
                return Ok(reduction_identity(op));
            }
            if op == "(|)" || op == "∪" {
                let arg0 = match args[0].view() {
                    ValueView::Scalar(inner) => inner,
                    _ => &args[0],
                };
                let is_lazy_union_input = |value: &Value| match value.view() {
                    ValueView::LazyList(_) => true,
                    ValueView::GenericRange { start, end, .. } => {
                        let is_infinite = |bound: &Value| match bound.view() {
                            ValueView::Num(n) => n.is_infinite(),
                            ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d == 0,
                            ValueView::Mixin(inner, _) => match inner.view() {
                                ValueView::Num(n) => n.is_infinite(),
                                ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d == 0,
                                _ => false,
                            },
                            _ => false,
                        };
                        is_infinite(start) || is_infinite(end)
                    }
                    _ => false,
                };
                Self::unhandled_failure_error(arg0)?;
                if is_lazy_union_input(arg0) {
                    return Err(RuntimeError::cannot_lazy("coerce"));
                }
                return Ok(coerce_value_to_quanthash(arg0));
            }
            if is_chain_comparison_op(op) {
                return Ok(Value::TRUE);
            }
            if op == "~" {
                // Buf/Blob: arity-1 infix:<~> is identity (returns the same Buf/Blob)
                if let ValueView::Instance { class_name, .. } = args[0].view()
                    && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
                {
                    return Ok(args[0].clone());
                }
                return Ok(Value::str(crate::runtime::utils::coerce_to_str(&args[0])));
            }
            // Set operators with single arg: coerce to appropriate set type
            if matches!(op, "(.)" | "⊍" | "(+)" | "⊎") {
                let mut arg0 = match args[0].view() {
                    ValueView::Scalar(inner) => inner.clone(),
                    _ => args[0].clone(),
                };
                // De-itemize arrays for set operator coercion (e.g. [(+)] @a
                // passes .item-wrapped list, which should be coerced as elements)
                let relist = if let ValueView::Array(items, kind) = arg0.view() {
                    kind.is_itemized().then(|| items.clone())
                } else {
                    None
                };
                if let Some(items) = relist {
                    arg0 = Value::array_with_kind(items, crate::value::ArrayKind::List);
                }
                // Single-arg multiply preserves the operand's mutability
                // (`[(.)] SetHash` -> BagHash); single-arg addition does not
                // (`[(+)] SetHash` -> Bag).
                let mutable = matches!(op, "(.)" | "⊍") && set_result_mutability(&arg0);
                let coerced = if matches!(arg0.view(), ValueView::Mix(..)) {
                    self.dispatch_to_mix(arg0)?
                } else {
                    self.dispatch_to_bag_with_what(arg0, "Bag")?
                };
                return Ok(with_set_mutability(coerced, mutable));
            }
            if matches!(op, "(-)" | "∖") {
                // Single-arg difference always yields the immutable variant
                // (`[(-)] SetHash` -> Set), unlike union/intersection which
                // preserve the operand's mutability.
                return Ok(with_set_mutability(
                    coerce_value_to_quanthash(&args[0]),
                    false,
                ));
            }
            if matches!(op, "(|)" | "∪" | "(&)" | "∩" | "(^)" | "⊖") {
                return Ok(coerce_value_to_quanthash(&args[0]));
            }
            if is_one_arg_numify_op
                && crate::vm::vm_undefined_operands::is_undefined_operand(&args[0])
            {
                return self.numify_lone_operand(op, args[0].clone());
            }
            if is_one_arg_numify_op && let ValueView::Str(text) = args[0].view() {
                return Ok(crate::builtins::method_table::str_numeric::numeric_of_str(
                    &text,
                ));
            }
            if is_one_arg_numify_op
                && (matches!(args[0].view(), ValueView::Array(..)) || args[0].is_quanthash())
            {
                return Ok(crate::value::radix_numeric::coerce_to_numeric(
                    args[0].clone(),
                ));
            }
            return Ok(args[0].clone());
        }
        if let Some(result) = self.call_infix_sequence_or_short(op, &args)? {
            return Ok(result);
        }
        // Set operators: check for Failure and lazy list values
        if is_set_op {
            for arg in &args {
                Self::unhandled_failure_error(arg)?;
                if crate::runtime::is_lazy_set_operand(arg) {
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert(
                        "message".to_string(),
                        Value::str_from("Cannot coerce a lazy list onto a Set"),
                    );
                    let ex = Value::make_instance(crate::sym!("X::Cannot::Lazy"), attrs);
                    let mut err = RuntimeError::new("Cannot coerce a lazy list onto a Set");
                    err.exception = Some(Box::new(ex));
                    return Err(err);
                }
            }
        }
        if args.len() > 2
            && let Some(op) = crate::runtime::SetOp::from_op(op)
        {
            return self.set_op_chain(op, &args);
        }
        let mut acc = args[0].clone();
        for rhs in &args[1..] {
            acc = self.infix_pair(op, None, acc, rhs, core_only)?;
        }
        Ok(acc)
    }

    // `==`, `!=`, `<`, `>`, `<=`, `>=` and `<=>` are deliberately absent here:
    // they are intercepted earlier in `call_infix_routine` and routed through
    // the real operator body (`num_eq_values` etc.), so they never reach this
    // bridge.
    pub(super) fn infix_uses_numeric_bridge(&self, op: &str) -> bool {
        matches!(
            op,
            "+" | "-" | "*" | "/" | "%" | "**" | "cmp" | "before" | "after" | "min" | "max"
        )
    }

}

/// Subset of [`crate::runtime::Interpreter::infix_uses_numeric_bridge`] for which a non-numeric string
/// operand is an X::Str::Numeric Failure rather than a silent 0-coercion:
/// the arithmetic operators. The generic comparators left in the bridge
/// (`cmp`, `before`/`after`, `min`/`max`) compare strings as strings; the
/// numeric comparisons (`==`, `<`, ...) never reach this bridge and carry
/// the same check in their operator bodies (`num_eq_values` etc.).
pub(super) fn infix_is_strictly_numeric(op: &str) -> bool {
    matches!(op, "+" | "-" | "*" | "/" | "%" | "**")
}

/// Parse a hyper meta-operator name into `(inner_op, dwim_left, dwim_right)`.
/// Recognizes both ASCII (`<<`/`>>`) and Unicode (`«`/`»`) delimiters.
///
/// The dwimmy side (the one that may be recycled) is the one whose delimiter
/// points "outward" away from the operator. Verified against the reference
/// implementation:
///   `[1,2,3] »+» [4]`  => `5 6 7`   (right dwims; result length = left)
///   `[1] «+« [4,5,6]`  => `5 6 7`   (left dwims;  result length = right)
///   `[1] «+» [4,5,6]`  => dwim both (result length = max)
///   `[1] »+« [4,5,6]`  => non-dwimmy (length mismatch is an error)
/// So: left `«`/`<<` => dwim left; right `»`/`>>` => dwim right.
fn parse_hyper_infix(op: &str) -> Option<(&str, bool, bool)> {
    let (after_left, dwim_left) = if let Some(rest) = op.strip_prefix("<<") {
        (rest, true)
    } else if let Some(rest) = op.strip_prefix('\u{00AB}') {
        (rest, true)
    } else if let Some(rest) = op.strip_prefix(">>") {
        (rest, false)
    } else {
        let rest = op.strip_prefix('\u{00BB}')?;
        (rest, false)
    };
    let (inner, dwim_right) = if let Some(rest) = after_left.strip_suffix(">>") {
        (rest, true)
    } else if let Some(rest) = after_left.strip_suffix('\u{00BB}') {
        (rest, true)
    } else if let Some(rest) = after_left.strip_suffix("<<") {
        (rest, false)
    } else {
        let rest = after_left.strip_suffix('\u{00AB}')?;
        (rest, false)
    };
    if inner.is_empty() {
        return None;
    }
    Some((inner, dwim_left, dwim_right))
}

