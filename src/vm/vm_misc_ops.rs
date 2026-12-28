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
pub(crate) fn is_core_raku_type(name: &str) -> bool {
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
            | "le" | "ge" | "before" | "after" | "~~" | "=~=" | "=:=" | "!=:=" => {
                ReductionAssoc::Chain
            }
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
        // `&&` is an operator, not the name `&` behind a sigil.
        if let Some(name) = op.strip_prefix('&')
            && !matches!(op, "&&" | "&")
        {
            let callable = code
                .and_then(|code| self.frame_amp_callable(code, name))
                .unwrap_or_else(|| loan_env!(self, resolve_code_var(name)))
                // `my &op = $(&f)` holds an item.
                .into_descalarized();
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
            return self.replaced_builtin_infix(op);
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

    /// The metaoperator of a `Z` or `X` reduction operator (`Z`, `Z+`, `X!==`), unless a routine of that very name is declared (`infix:<Xyz>`).
    // Cost: O(1) when no `infix` is declared; else two name lookups.
    pub(crate) fn list_meta_of_reduction(
        &mut self,
        op: &str,
    ) -> Option<crate::compiled_operator::MetaKind> {
        let kind = match op.as_bytes() {
            [b'Z', ..] => crate::compiled_operator::MetaKind::Zip,
            [b'X', ..] => crate::compiled_operator::MetaKind::Cross,
            _ => return None,
        };
        let names = crate::compiled_operator::infix_names(op);
        let declared = self.user_infix_override(names.infix.as_str())
            || self.env().get(names.amp_infix.as_str()).is_some();
        (!declared).then_some(kind)
    }

    /// The built-in operator `name` (`prefix:<->`) while it is wrapped.
    // Cost: O(1), one relaxed load while no operator is wrapped.
    #[inline]
    pub(crate) fn wrapped_builtin_operator(&self, name: &str) -> Option<Value> {
        if !crate::runtime::wrap_tables::inlined_routine_rewrapped() {
            return None;
        }
        let handle = self
            .dispatch
            .wraps
            .read()
            .handle_routines
            .get(name)
            .cloned()?;
        let ValueView::Sub(data) = handle.view() else {
            return None;
        };
        self.has_wrap_chain(&data).then_some(handle)
    }

    /// The routine that stands in for the built-in operator `op`: an only sub
    /// `infix:<op>` in scope, or the operator's own routine once it was
    /// wrapped. `None` for a multi, whose candidates join the built-in ones
    /// and are ranked per operand pair (`eval_infix_leaf`).
    // Cost: O(1) when no `infix` is declared or wrapped; else a code variable
    // lookup.
    fn replaced_builtin_infix(&mut self, op: &str) -> Option<Value> {
        let wrapped = crate::runtime::wrap_tables::inlined_routine_rewrapped();
        if !wrapped
            && self.dispatch.lexical_operator_scopes.is_empty()
            && self.dispatch.user_declared_infix_ops.is_empty()
        {
            return None;
        }
        let infix = crate::compiled_operator::infix_names(op).infix.as_str();
        // A routine a block declares or imports stands in for the operator; a
        // family of `multi` candidates joins the built-in ones.
        if let Some(dispatcher) = self.lexical_operator_dispatcher(infix) {
            return super::vm_lex_import_builtin_op::routine_replacing_core(dispatcher);
        }
        if let Some(handle) = self.wrapped_builtin_operator(infix) {
            return Some(handle);
        }
        if !self.user_infix_override(infix) || self.has_multi_candidates_cached(infix) {
            return None;
        }
        let callable = loan_env!(self, resolve_code_var(infix));
        matches!(callable.view(), ValueView::Sub(_) | ValueView::WeakSub(_)).then_some(callable)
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

    /// [`Self::reduction_step_with_args`] for a left fold's accumulator and next
    /// element, which are at `at` in `source`, a variable's array, while the
    /// accumulator is still the first element.
    // Cost: O(1) over the step.
    pub(super) fn reduction_fold_step(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        callable: Option<&Value>,
        args: Vec<Value>,
        source: Option<&Value>,
        at: [usize; 2],
    ) -> Result<Value, RuntimeError> {
        if let (Some(source), None, [left, right]) = (source, callable, args.as_slice()) {
            self.note_element_operands(op, [left, right], [source, source], at);
        }
        let result = self.reduction_step_with_args(op, callable, args);
        self.io.element_operand_names = None;
        result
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
