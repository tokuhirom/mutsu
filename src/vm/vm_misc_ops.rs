use super::*;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum ReductionAssoc {
    Left,
    Right,
    Chain,
    /// A user infix declared `is assoc<list>`: `[op] a, b, c` is ONE call,
    /// `op(a, b, c)`, not a pairwise fold.
    List,
}

/// Check if a type name is a core Raku type that should always be accepted.
pub(super) fn is_core_raku_type(name: &str) -> bool {
    matches!(
        name,
        "Mu" | "Any"
            | "Cool"
            | "Junction"
            | "Pair"
            | "List"
            | "Seq"
            | "Range"
            | "Map"
            | "Slip"
            | "Set"
            | "Bag"
            | "Mix"
            | "SetHash"
            | "BagHash"
            | "MixHash"
            | "QuantHash"
            | "Capture"
            | "Signature"
            | "Parameter"
            | "Block"
            | "Code"
            | "Sub"
            | "Method"
            | "Routine"
            | "Regex"
            | "Match"
            | "Grammar"
            | "IO"
            | "Proc"
            | "Promise"
            | "Supply"
            | "Channel"
            | "Thread"
            | "ProtocolFamily"
            | "Instant"
            | "Duration"
            | "Version"
            | "Exception"
            | "Failure"
            | "Nil"
            | "Int"
            | "Num"
            | "Rat"
            | "Complex"
            | "Str"
            | "Bool"
            | "Whatever"
            | "HyperWhatever"
            | "WhateverCode"
            | "Stash"
            | "PseudoStash"
            | "Scalar"
            | "Numeric"
            | "Real"
            | "Stringy"
            | "Callable"
            | "Positional"
            | "Associative"
            | "Array"
            | "Hash"
            | "Iterable"
            | "Iterator"
            | "Dateish"
            | "Date"
            | "DateTime"
            | "Buf"
            | "Blob"
            | "utf8"
    ) || crate::runtime::native_types::is_native_int_type(name)
        || is_parameterized_core_type(name)
}

pub(super) fn is_parameterized_core_type(name: &str) -> bool {
    if let Some(base) = name.split('[').next()
        && name.contains('[')
        && name.ends_with(']')
    {
        return is_core_raku_type(base);
    }
    false
}

/// Compute the (lo, hi) bounds of a value for use in `minmax` reduction.
/// For scalars: returns (v, v).
/// For arrays/lists: returns (min_element, max_element), recursing into elements.
/// For ranges: returns (start, end).
///
/// Single authoritative impl shared by the Interpreter's `minmax` reduction and the
/// interpreter's `apply_reduction_op` `minmax` arm (which delegates here).
pub(crate) fn minmax_bounds_of_value(v: &Value) -> (Value, Value) {
    match v.view() {
        ValueView::Range(a, b)
        | ValueView::RangeExcl(a, b)
        | ValueView::RangeExclStart(a, b)
        | ValueView::RangeExclBoth(a, b) => (Value::int(a), Value::int(b)),
        ValueView::GenericRange { start, end, .. } => ((**start).clone(), (**end).clone()),
        ValueView::Array(items, _) => {
            if items.is_empty() {
                (Value::NIL, Value::NIL)
            } else {
                let (mut lo, mut hi) = minmax_bounds_of_value(&items[0]);
                for item in items.iter().skip(1) {
                    let (item_lo, item_hi) = minmax_bounds_of_value(item);
                    if crate::runtime::compare_values(&item_lo, &lo) < 0 {
                        lo = item_lo;
                    }
                    if crate::runtime::compare_values(&item_hi, &hi) > 0 {
                        hi = item_hi;
                    }
                }
                (lo, hi)
            }
        }
        ValueView::Seq(items) => {
            if items.is_empty() {
                (Value::NIL, Value::NIL)
            } else {
                let (mut lo, mut hi) = minmax_bounds_of_value(&items[0]);
                for item in items.iter().skip(1) {
                    let (item_lo, item_hi) = minmax_bounds_of_value(item);
                    if crate::runtime::compare_values(&item_lo, &lo) < 0 {
                        lo = item_lo;
                    }
                    if crate::runtime::compare_values(&item_hi, &hi) > 0 {
                        hi = item_hi;
                    }
                }
                (lo, hi)
            }
        }
        // An undefined value takes no part: the bounds of an empty list.
        _ if super::vm_undefined_operands::is_undefined_operand(v) => {
            (Value::num(f64::INFINITY), Value::num(f64::NEG_INFINITY))
        }
        // A variable among the operands contributes its value, not its
        // container: `($a, $b) minmax 1` is a Range of values.
        _ => {
            let value = v.deref_container();
            (value.clone(), value)
        }
    }
}

impl Interpreter {
    pub(super) fn reduction_op_associativity(&self, op: &str) -> ReductionAssoc {
        let names = crate::compiled_operator::infix_names(op);
        if let Some(assoc) = self.infix_associativity(names.infix.as_str()) {
            return match assoc.as_str() {
                "right" => ReductionAssoc::Right,
                "chain" => ReductionAssoc::Chain,
                "list" => ReductionAssoc::List,
                _ => ReductionAssoc::Left,
            };
        }
        match op {
            "**" => ReductionAssoc::Right,
            // NOTE: `x`/`xx` (list/string repeat) are LEFT-associative in Raku
            // (`raku -e 'say [x] "a", 2, 3'` == "aaaaaa", i.e. `("a" x 2) x 3`),
            // unlike `=`/`:=`/`=>` which genuinely right-associate. They fall
            // through to the `_ => ReductionAssoc::Left` default below.
            "=" | ":=" | "=>" => ReductionAssoc::Right,
            "eqv" | "===" | "==" | "!=" | "<" | ">" | "<=" | ">=" | "eq" | "ne" | "lt" | "gt"
            | "le" | "ge" | "~~" | "=~=" | "=:=" | "!=:=" => ReductionAssoc::Chain,
            _ => ReductionAssoc::Left,
        }
    }

    //
    // `code` is the executing chunk, when there is one: a `&op` the frame binds
    // itself (a `&op` parameter, a `my &op`) lives in a local slot the env
    // never sees (#9464). A deferred scan step has no frame and passes `None`.
    pub(super) fn reduction_callable_for_op(
        &mut self,
        op: &str,
        code: Option<&CompiledCode>,
    ) -> Option<Value> {
        if let Some(name) = op.strip_prefix('&') {
            let callable = code
                .and_then(|code| self.frame_amp_callable(code, name))
                .unwrap_or_else(|| loan_env!(self, resolve_code_var(name)));
            if matches!(
                callable.view(),
                ValueView::Sub(_)
                    | ValueView::WeakSub(_)
                    | ValueView::Routine { .. }
                    | ValueView::Instance { .. }
            ) {
                return Some(callable);
            }
        }
        if is_builtin_reduction_op(op) {
            return None;
        }
        // `infix:<op>` / `&infix:<op>` / `&op` are derived from `op`, so they
        // are built once per operator rather than once per reduction step.
        let names = crate::compiled_operator::infix_names(op);
        let callable = loan_env!(self, resolve_code_var(names.infix.as_str()));
        if matches!(
            callable.view(),
            ValueView::Sub(_)
                | ValueView::WeakSub(_)
                | ValueView::Routine { .. }
                | ValueView::Instance { .. }
        ) {
            return Some(callable);
        }
        if let Some(callable) = self.env().get(names.amp_infix.as_str()).cloned()
            && matches!(
                callable.view(),
                ValueView::Sub(_)
                    | ValueView::WeakSub(_)
                    | ValueView::Routine { .. }
                    | ValueView::Instance { .. }
            )
        {
            return Some(callable);
        }
        if let Some(callable) = self.env().get(names.amp_op.as_str()).cloned()
            && matches!(
                callable.view(),
                ValueView::Sub(_)
                    | ValueView::WeakSub(_)
                    | ValueView::Routine { .. }
                    | ValueView::Instance { .. }
            )
        {
            return Some(callable);
        }
        None
    }

    /// When a `[[&op]]` reduction's callable is really a BUILTIN infix routine
    /// (`my &op = &[+]`), the reduction still has that operator's identity and
    /// its documented one-element answer: rakudo answers `[[&op]]` with `0` and
    /// `[[&op]] 5` with `5`, exactly as `[+]` / `[+] 5` do. Report the operator
    /// name so the caller can drop the callable and reduce with the builtin,
    /// which is what `reduction_step_with_args` already does per step.
    ///
    /// A user declaration of the same name wins (`has_function`), so a
    /// user-defined `infix:<+>` is still called as a user routine.
    pub(super) fn reduction_builtin_op_for_callable(&self, callable: &Value) -> Option<Symbol> {
        let ValueView::Routine { name, .. } = callable.view() else {
            return None;
        };
        let name = name.resolve();
        if self.has_function(&name) {
            return None;
        }
        let op = name
            .strip_prefix("infix:<")
            .and_then(|rest| rest.strip_suffix('>'))?;
        // The diffy structural operators have no reduction form (`[leg]` is
        // X::Syntax::CannotMeta), so a callable naming one is folded as the
        // plain left-associative callable it is: rakudo answers
        // `my &l = &infix:<leg>; [[&l]] 10, 9` with `Less`. Unwrapping it
        // into the operator handed it to the chaining-comparison fold (#9464).
        if is_builtin_reduction_op(op) && !matches!(op, "leg" | "cmp" | "<=>" | "coll" | "unicmp") {
            Some(Symbol::intern(op))
        } else {
            None
        }
    }

    pub(super) fn reduction_callable_arity(&self, callable: &Value) -> usize {
        let (params, param_defs) = self.callable_signature(callable);
        if !param_defs.is_empty() {
            let mut total = 0usize;
            let mut required = 0usize;
            for pd in &param_defs {
                if pd.named || pd.slurpy || pd.double_slurpy || pd.onearg || pd.is_invocant {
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

    /// One step of a reduction: call the resolved routine, or apply the
    /// operator itself.
    ///
    /// `op` arrives decoded — a fold runs this once per element, and decoding
    /// the operator's spelling here is exactly the per-element work
    /// [`crate::compiled_operator::InfixShape`] exists to remove.
    pub(super) fn reduction_step_with_args(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        callable: Option<&Value>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(callable) = callable {
            if let ValueView::Routine { name, .. } = callable.view() {
                let name = name.resolve();
                // `&[+]` / `&infix:<+>` is a `Routine` value naming a BUILTIN
                // operator, which `call_user_routine_direct` cannot find (it
                // looks for a user declaration and then for an `&`-keyed env
                // binding, and a core operator is neither) -- `my &op = &[+];
                // [[&op]] 1, 2, 3` died with "Unknown function: infix:<+>".
                // Evaluate the operator itself in that case, exactly as the
                // no-callable path below does. A user-declared `infix:<+>`
                // still wins: `has_function` sees it and the direct call runs.
                if !self.has_function(&name)
                    && args.len() == 2
                    && let Some(routine_op) = name
                        .strip_prefix("infix:<")
                        .and_then(|rest| rest.strip_suffix('>'))
                    && is_builtin_reduction_op(routine_op)
                {
                    // A different operator from `op`: it comes from the
                    // routine's own name, so it is decoded here.
                    return self.eval_reduction_operator_values(routine_op, &args[0], &args[1]);
                }
                return loan_env!(self, call_user_routine_direct(&name, args));
            }
            return self.vm_call_on_value(callable.clone(), args, None);
        }
        debug_assert!(args.len() == 2);
        self.eval_infix_shape(op, &args[0], &args[1])
    }

    /// One pairwise step of a chain reduction (`[<] ...`, `[⊆] ...`): the
    /// routine an enclosing block's `use` bound for the operator when there
    /// is one (`OpCode::LexImportMeta`, ADR-8751 stage 2), else the operator.
    // Cost: one application of the operator.
    pub(super) fn reduction_chain_step(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        callable: Option<&Value>,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        match callable {
            Some(_) => {
                self.reduction_step_with_args(op, callable, vec![left.clone(), right.clone()])
            }
            None => self.eval_infix_shape(op, left, right),
        }
    }
}

/// Whether `op` names a builtin infix the reduction / hyper / meta
/// machinery implements itself.
///
/// The table lives in [`crate::compiled_operator`] because the compiler
/// consults it too, to decide a `[R op]` reduction's reverse parity at
/// compile time.
pub(super) fn is_builtin_reduction_op(op: &str) -> bool {
    crate::compiled_operator::is_builtin_infix(op)
}
