use super::*;

/// Whether `name` is one of the subscript adverbs CORE's `postcircumfix`
/// candidates take (`:k :v :kv :p :exists :delete`); any other name is an
/// unexpected adverb, reported as `X::Adverb` or `X::Multi::NoMatch`.
// Cost: O(1).
fn is_builtin_subscript_adverb(name: &str) -> bool {
    matches!(name, "k" | "v" | "kv" | "p" | "exists" | "delete")
}

/// The bits of an [`crate::opcode::OpCode::ExistsIndexAdv`] flag word for the
/// adverb `name` beside an `:exists`, as the compiler writes them.
// Cost: O(1).
fn exists_adverb_bits(name: &str, truthy: bool) -> u32 {
    match (name, truthy) {
        ("kv", true) => 1,
        ("kv", false) => 2,
        ("p", true) => 3,
        ("p", false) => 4,
        ("v", false) => 5,
        ("k", true) => 6,
        ("k", false) => 7,
        _ => 8,
    }
}

impl Interpreter {
    /// The CORE `postcircumfix:<[ ]>` / `postcircumfix:<{ }>` routines.
    ///
    /// Raku's subscript operators are ordinary (multi) subs in CORE, so they are
    /// callable by name (`postcircumfix:<[ ]>(@a, 1)`) and capturable as a term
    /// (`my constant &old-same = &postcircumfix:<[ ]>`). The latter is the
    /// standard idiom for a module that adds its own subscript candidates and
    /// wants to delegate the ordinary shapes back to the built-in behaviour
    /// (`Array::Rounded`). mutsu compiles `@a[...]` straight to the `Index`
    /// opcode family, so without this routine the operator existed only as
    /// syntax and `&postcircumfix:<[ ]>` resolved to nothing.
    ///
    /// The implementation drives the same opcode the syntax lowers to, with the
    /// user-candidate probe suppressed for exactly that one dispatch: the CORE
    /// candidate must perform native indexing, never re-enter a user override
    /// (which is what turned the delegation idiom into unbounded recursion).
    pub(crate) fn builtin_postcircumfix_subscript(
        &mut self,
        args: &[Value],
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        let op = if is_positional {
            "postcircumfix:<[ ]>"
        } else {
            "postcircumfix:<{ }>"
        };
        let Some(target) = args.first().cloned() else {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller {op}(); no invocant given"
            )));
        };
        // Named arguments arrive materialized as `Value::Pair` in place among
        // the positionals (see `exec_call_func_named_op_inner`); a `ValuePair`
        // (an ordinary `key => value` expression) is left alone (ADR-0021).
        // Splitting them off first, instead of letting them inflate
        // `args.len()`, is what keeps `@a[0, :nonesuch)` from being
        // misread as the 3-arg assignment form with the adverb as the RHS.
        let mut positional: Vec<Value> = Vec::with_capacity(args.len());
        let mut adverbs: Vec<(String, Value)> = Vec::new();
        for a in args {
            if let ValueView::Pair(key, val) = a.view() {
                adverbs.push((key.clone(), val.clone()));
            } else {
                positional.push(a.clone());
            }
        }
        if !adverbs.is_empty() {
            return self.postcircumfix_subscript_adverb(
                op,
                target,
                &positional,
                &adverbs,
                args,
                is_positional,
            );
        }
        match positional.len() {
            // `@a[]` / `%h{}` — the zen slice, which the compiler lowers to its
            // own `ZenSlice` node rather than an empty subscript, and which
            // simply answers the whole container.
            1 => Ok(target),
            2 => self.core_subscript(target, positional[1].clone(), is_positional),
            // The assignment form: raku dispatches `@a[1] = 99` to a separate
            // three-argument candidate, and `postcircumfix:<[ ]>(@a, 1, 99)`
            // written out by hand does the same store.
            3 => {
                // A counting subscript (`*-1`) is computed, and any other
                // `[ ]` index names the element its `Int` does.
                let mut index = positional[1].clone();
                if is_positional {
                    index = self.computed_store_index(index, &target, true)?;
                    index = crate::vm::vm_positional_index_key::positional_indices_as_int(index);
                }
                let value = positional[2].clone();
                let method = if is_positional {
                    "ASSIGN-POS"
                } else {
                    "ASSIGN-KEY"
                };
                // A slice index (`postcircumfix:<[ ]>(@a, (0, 1), <S Z>)`, the
                // form a user candidate delegates an assignment with) assigns
                // element by element, each index its value in turn, as
                // `@a[0, 1] = <S Z>` does (#20310).
                if is_slice_index(&index) {
                    let indices = crate::runtime::utils::value_to_list(&index);
                    let values = crate::runtime::utils::value_to_list(&value);
                    let mut assigned = Vec::with_capacity(indices.len());
                    for (i, idx) in indices.into_iter().enumerate() {
                        let v = values.get(i).cloned().unwrap_or(Value::NIL);
                        assigned.push(self.try_compiled_method_or_interpret(
                            target.clone(),
                            method,
                            vec![idx, v],
                        )?);
                    }
                    return Ok(Value::array(assigned));
                }
                self.try_compiled_method_or_interpret(target, method, vec![index, value])
            }
            n => Err(RuntimeError::new(format!(
                "Cannot resolve caller {op}(); got {n} arguments"
            ))),
        }
    }

    /// The CORE `postcircumfix:<[; ]>` routine: `postcircumfix:<[; ]>(@a, (1, 0))`
    /// reads `@a[1;0]`. The second argument carries one index per dimension
    /// (a list, as the `[; ]` syntax collects them); a lone non-list index is a
    /// one-dimensional subscript.
    // Cost: O(d), d = the number of dimensions (one `AT-POS` walk).
    pub(crate) fn builtin_postcircumfix_multidim(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (Some(target), Some(dims)) = (args.first().cloned(), args.get(1)) else {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller postcircumfix:<[; ]>(); got {} arguments",
                args.len()
            )));
        };
        let indices = match dims.as_list_items() {
            Some(items) => items.to_vec(),
            None => vec![dims.clone()],
        };
        // The same opcode the `[; ]` syntax lowers to: it walks a plain
        // container a dimension at a time (a `*` takes every element, a list
        // those indices) and defers to an object invocant's own protocol.
        let ndims = indices.len() as u32;
        self.stack.push(target);
        self.stack.extend(indices);
        self.dispatch.skip_postcircumfix_overload = true;
        let result = self.exec_multi_dim_index_op(ndims, true);
        self.dispatch.skip_postcircumfix_overload = false;
        result?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }

    /// The adverb-bearing call shapes of `postcircumfix:<[ ]>`/`<{ }>`
    /// (`postcircumfix:<[ ]>(@a, 1, :exists)`), mirroring what `@a[1]:exists`
    /// lowers to at the opcode level. A single index with a single built-in
    /// adverb is answered here. A call carrying an adverb that is not a
    /// built-in subscript adverb (`:nonesuch`) is classified exactly as the
    /// syntax form `@a[0,1]:nonesuch` is, by
    /// [`Interpreter::builtin_subscript_named_adverbs`]: a slice or an
    /// associative subscript raises `X::Adverb`, a single positional element
    /// `X::Multi::NoMatch`. Any other shape (several built-in adverbs, more
    /// than one index) has no matching CORE candidate, so it raises the same
    /// `X::Multi::NoMatch` a genuine multi-dispatch miss would.
    #[allow(clippy::too_many_arguments)]
    fn postcircumfix_subscript_adverb(
        &mut self,
        op: &str,
        target: Value,
        positional: &[Value],
        adverbs: &[(String, Value)],
        raw_args: &[Value],
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        if adverbs
            .iter()
            .any(|(name, _)| !is_builtin_subscript_adverb(name))
        {
            // One positional is the zen slice (`postcircumfix:<[ ]>(@a, :foo)`),
            // two are the ordinary subscript; more than one index has no
            // candidate at all (`X::Multi::NoMatch`).
            let (index, zen) = match positional {
                [_] => (Value::NIL, true),
                [_, index] => (index.clone(), false),
                _ => return Err(self.multi_no_match_error(op, raw_args)),
            };
            let shape = match (is_positional, zen) {
                (true, false) => "[ ]",
                (true, true) => "[ ] zen",
                (false, false) => "{ }",
                (false, true) => "{ } zen",
            };
            // The variable the container was declared as (`@a` / `%h`), for the
            // report's `.source`; an anonymous container is the bare sigil, as
            // in `array_slot_ref` (ADR-0064).
            let source = match target.view() {
                ValueView::Array(data, _) => data
                    .descriptor_name
                    .as_deref()
                    .filter(|n| n.starts_with('@'))
                    .unwrap_or("@")
                    .to_string(),
                ValueView::Hash(data) => data
                    .descriptor_name
                    .as_deref()
                    .filter(|n| n.starts_with('%'))
                    .unwrap_or("%")
                    .to_string(),
                _ => String::new(),
            };
            let mut args = vec![target, index, Value::str(source), Value::str_from(shape)];
            args.extend(
                raw_args
                    .iter()
                    .filter(|a| matches!(a.view(), ValueView::Pair(..)))
                    .cloned(),
            );
            return self.builtin_subscript_named_adverbs(&args);
        }
        let [_, index] = positional else {
            return Err(self.multi_no_match_error(op, raw_args));
        };
        // The opcodes and the routine the syntax lowers to answer, with the
        // probe for a user candidate left out: this IS the core candidate.
        self.dispatch.skip_postcircumfix_overload = true;
        let answer = self.core_subscript_adverbs(&target, index, adverbs, is_positional);
        self.dispatch.skip_postcircumfix_overload = false;
        match answer? {
            Some(value) => Ok(value),
            None => Err(self.multi_no_match_error(op, raw_args)),
        }
    }

    /// What `target[index]` answers with the built-in `adverbs`, as the
    /// subscript written with them does. `None` for two adverbs that exclude
    /// each other (`:k:v`).
    // Cost: that of the subscript, a name compare per adverb beside it.
    fn core_subscript_adverbs(
        &mut self,
        target: &Value,
        index: &Value,
        adverbs: &[(String, Value)],
        is_positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let given = |wanted: &str| {
            adverbs
                .iter()
                .find(|(name, _)| name == wanted)
                .map(|(_, value)| value.truthy())
        };
        let mut shown = adverbs
            .iter()
            .filter(|(name, _)| matches!(name.as_str(), "k" | "v" | "kv" | "p"));
        let show = shown.next();
        if shown.next().is_some() {
            return Ok(None);
        }
        let deletes = given("delete") == Some(true);
        let kind = crate::opcode::SubscriptKind::from_is_positional(is_positional);
        if let Some(exists) = given("exists") {
            let bits = match show {
                None => 0,
                Some((name, value)) => exists_adverb_bits(name, value.truthy()),
            };
            self.stack.push(target.clone());
            self.stack.push(index.clone());
            let flags = u32::from(!exists) | bits << 4 | kind.to_flag_bits();
            self.exec_exists_index_adv_op(flags, None)?;
        } else if let Some((name, value)) = show {
            let mode = if value.truthy() {
                name.clone()
            } else {
                format!("not-{name}")
            };
            let marker = if is_positional {
                crate::ast::SUBSCRIPT_POSITIONAL_MARKER
            } else {
                crate::ast::SUBSCRIPT_ASSOCIATIVE_MARKER
            };
            let mut args = vec![
                target.clone(),
                index.clone(),
                Value::str(mode),
                Value::NIL,
                Value::str_from(marker),
            ];
            if deletes {
                args.push(Value::pair("delete".to_string(), Value::TRUE));
            }
            return self.builtin_subscript_adverb(&args).map(Some);
        } else if !deletes {
            return self
                .core_subscript(target.clone(), index.clone(), is_positional)
                .map(Some);
        }
        let one_index = matches!(index.descalarize().view(), ValueView::Int(_));
        if deletes && one_index && is_positional && adverbs.len() == 1 {
            // The array ends at its last element left.
            return self
                .try_compiled_method_or_interpret(target.clone(), "DELETE-POS", vec![index.clone()])
                .map(Some);
        }
        if deletes {
            self.dispatch.skip_postcircumfix_overload = true;
            self.stack.push(target.clone());
            self.stack.push(index.clone());
            self.exec_delete_index_expr_op(kind)?;
            if given("exists").is_some() {
                self.stack.pop();
            }
        }
        Ok(Some(self.stack.pop().unwrap_or(Value::NIL)))
    }

    /// Call `def`, the user candidate that answers a subscript, as the winner
    /// of its family: `nextsame` and its kind go on to the next user
    /// candidate, and past the last one to the built-in subscript (#26048).
    // Cost: the callee's call, plus one copy of the arguments.
    pub(crate) fn call_user_subscript(
        &mut self,
        def: &FunctionDef,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.dispatch.push_samewith_context(def.name.as_str(), None, None);
        let pushed = self.push_multi_dispatch_frame_with_winner_sym(
            def.name.as_str(),
            def.name,
            &args,
            Some(def),
            &crate::runtime::call_site::CallSite::none(),
        );
        let result = self.call_routine_def(def, args);
        self.dispatch.pop_samewith_context();
        if pushed {
            self.dispatch.pop_multi_dispatch();
        }
        result
    }

    /// The built-in subscript as the candidate behind the last user one of the
    /// family `name`. `None` when `name` is no subscript operator, and for an
    /// adverb the built-in one does not take.
    // Cost: O(a), a = arguments, plus the subscript.
    pub(crate) fn native_subscript_next_candidate(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // The built-in candidates take no other adverb.
        let unknown = |arg: &Value| match arg.view() {
            ValueView::Pair(key, _) => !is_builtin_subscript_adverb(&key),
            _ => false,
        };
        if args.iter().any(unknown) {
            return None;
        }
        match name {
            "postcircumfix:<[ ]>" => Some(self.builtin_postcircumfix_subscript(args, true)),
            "postcircumfix:<{ }>" => Some(self.builtin_postcircumfix_subscript(args, false)),
            "postcircumfix:<[; ]>" => Some(self.builtin_postcircumfix_multidim(args)),
            _ => None,
        }
    }

    /// A subscript carrying an adverb that is not a built-in subscript adverb
    /// (`@a[0]:foo`, `%h<a>:$no`, `@a[1;0]:foo`, `@a[0]:k:foo`), with no user
    /// `postcircumfix` candidate in scope (see
    /// `parser::expr::postfix::named_adverb`). Raises what rakudo's CORE
    /// candidates raise for these arguments:
    ///
    /// - the multi-dimensional `postcircumfix:<[; ]>` / `<{; }>` have no
    ///   candidate taking an arbitrary named argument: `X::Multi::NoMatch`;
    /// - a single positional element (`Int:D`/`Any:D`/`Callable:D` index) has
    ///   only candidates that require a built-in adverb (`:$k!, *%_`), so
    ///   unknown adverbs alone are an `X::Multi::NoMatch`, and together with a
    ///   built-in one an `X::Adverb` on "element access";
    /// - every slice candidate (`Iterable`/`Range`/`Whatever`, the zen slice,
    ///   and every associative subscript) slurps `*%_`: an `X::Adverb`.
    ///
    /// Args: `(target, index, source, shape, |named adverbs)`, where `source`
    /// is the variable name the parser saw (empty when the target is not a
    /// variable) and `shape` names the subscript form (`"[ ]"`, `"[ ] zen"`,
    /// `"{ }"`, `"{ } zen"`, `"[; ]"`, `"{; }"`).
    // Cost: O(a log a), a = number of adverbs (sorted for the X::Adverb report).
    pub(crate) fn builtin_subscript_named_adverbs(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let [target, index, source, shape, adverbs @ ..] = args else {
            return Err(RuntimeError::new(
                "__mutsu_subscript_named_adverbs: missing arguments",
            ));
        };
        let shape = shape.to_string_value();
        let op = match shape.as_str() {
            "[ ]" | "[ ] zen" => "postcircumfix:<[ ]>",
            "{ }" | "{ } zen" => "postcircumfix:<{ }>",
            "[; ]" => "postcircumfix:<[; ]>",
            _ => "postcircumfix:<{; }>",
        };
        // A candidate a block's `use` imported takes the adverb: the parser
        // does not see it.
        if let Some(chain) = super::builtins_multidim_subscript::lexical_chain_of_subscript(args) {
            let mut call_args = vec![target.deref_container(), index.clone()];
            call_args.extend(adverbs.iter().filter(|a| matches!(a.view(), ValueView::Pair(..))).cloned());
            if let Some(result) = self.try_lexical_import_operator_at(chain, op, call_args)
                && let Some(value) = result?
            {
                return Ok(value);
            }
        }
        let no_match = |this: &mut Self| {
            let mut call_args = vec![target.clone(), index.clone()];
            call_args.extend(adverbs.iter().filter(|a| matches!(a.view(), ValueView::Pair(..))).cloned());
            this.multi_no_match_error(op, &call_args)
        };
        if shape.starts_with("[;") || shape.starts_with("{;") {
            return Err(no_match(self));
        }
        let mut nogo = Vec::new();
        let mut unexpected = Vec::new();
        for adverb in adverbs {
            let ValueView::Pair(name, value) = adverb.view() else {
                continue;
            };
            if is_builtin_subscript_adverb(name) {
                // A built-in adverb is reported the way it was passed: `:!k`
                // (or `:k(0)`) is `!k`.
                nogo.push(if value.truthy() {
                    name.to_string()
                } else {
                    format!("!{name}")
                });
            } else {
                unexpected.push(name.to_string());
            }
        }
        let what = match shape.as_str() {
            "[ ] zen" => "zen slice",
            "{ } zen" if nogo.is_empty() => "{} slice",
            "{ }" | "{ } zen" => "slice",
            _ => match index.view() {
                ValueView::Whatever => "whatever slice",
                ValueView::Array(_, kind) if !kind.is_itemized() => "slice",
                ValueView::LazyList(ll) if !ll.is_itemized() => "slice",
                ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => "slice",
                _ if index.is_range() => "slice",
                _ if nogo.is_empty() => return Err(no_match(self)),
                _ => "element access",
            },
        };
        let source = match container_descriptor_source(target) {
            Some(s) => s,
            None => match source.to_string_value() {
                s if s.is_empty() => crate::value::what_type_name(target),
                s => s,
            },
        };
        Ok(crate::runtime::native_io::fs_errors::open_error_failure(
            RuntimeError::x_adverb(what, &source, &nogo, &unexpected),
        ))
    }

    /// `$x.AT-POS($i)` on a builtin positional (an Array/List or a Str): the
    /// CORE `postcircumfix:<[ ]>` itself, so the method and the subscript
    /// cannot disagree (ADR-0118). They used to: `@a.AT-POS(-1)` was `Nil`
    /// where `@a[-1]` is an `X::OutOfRange` Failure, `my Int @i; @i.AT-POS(5)`
    /// was `Any` where `@i[5]` is `Int`, and `"abc".AT-POS(1)` indexed a
    /// character where the one-element-list rule makes it out of range.
    /// `None` for any other receiver (a user class's own `AT-POS`, a Range,
    /// a multi-dimensional call, ...).
    // Cost: that of the `Index` opcode for one index.
    pub(crate) fn builtin_at_pos(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [idx] = args else {
            return None;
        };
        if !matches!(target.view(), ValueView::Array(..) | ValueView::Str(_))
            || matches!(idx.view(), ValueView::Pair(..))
        {
            return None;
        }
        let index = match idx.view() {
            ValueView::Nil => {
                return Some(Err(RuntimeError::new("Cannot use 'Nil' as an index")));
            }
            ValueView::Package(name) => {
                return Some(Err(RuntimeError::new(format!(
                    "Cannot use '{}' as an index",
                    crate::value::user_facing_type_name(name.as_str())
                ))));
            }
            // One index, not the slice that `[ ]` reads from a list.
            _ if idx.is_range() || matches!(idx.view(), ValueView::Array(..) | ValueView::Hash(_) | ValueView::Seq(_)) => {
                match self.call_method_with_values(idx.clone(), "Int", Vec::new()) {
                    Ok(int) => int,
                    Err(err) => return Some(Err(err)),
                }
            }
            _ => idx.clone(),
        };
        // The fast read of an element does not know the bounds of a shape.
        if crate::value::shaped_array::is_shaped_array(target)
            && let Err(err) = self.shaped_subscript(target, std::slice::from_ref(&index))
        {
            return Some(Err(err));
        }
        Some(self.core_subscript(target.clone(), index, true))
    }


    /// Run the native subscript opcode for one (target, index) pair.
    fn core_subscript(
        &mut self,
        target: Value,
        index: Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        // A user candidate probed for the element an assignment addresses
        // (`vm_user_subscript_lvalue`): note the index it delegated with. The
        // first delegation is the one: a slice index runs this routine again
        // per element, which must not replace the slice with its last
        // element (`@a[0.5, 1.5] = <S Z>` on Array::Rounded, #20310).
        if let Some(capture) = self.dispatch.subscript_lvalue_capture.as_mut()
            && capture.is_none()
        {
            *capture = Some(index.clone());
        }
        // The ordinary `@a[$i]` read (`haystack.AT-POS($i)` in a binary
        // search loop) skips the general path's preamble, as the subscript
        // opcode's own fast path does.
        if is_positional && let Some(elem) = Self::plain_positional_element(&target, &index) {
            return Ok(elem);
        }
        self.stack.push(target);
        self.stack.push(index);
        self.dispatch.skip_postcircumfix_overload = true;
        let result = self.exec_index_op_with_positional(is_positional);
        // The op consumes the flag itself; clear it on the error path too so a
        // failed subscript cannot leak the suppression onto the next dispatch.
        self.dispatch.skip_postcircumfix_overload = false;
        result?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }
}

/// Whether a subscript index is a slice (several indices) rather than one
/// key: a non-itemized list, a `Seq` or a `Range`.
// Cost: O(1).
fn is_slice_index(index: &Value) -> bool {
    match index.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::Seq(_) | ValueView::LazyList(_) => true,
        _ => index.is_range(),
    }
}

/// The variable a subscripted container was declared as, from its container
/// descriptor (ADR-0064): what rakudo's `X::Adverb.source` reports, even when
/// the subscript spells a parameter bound to it (`-> @a { @a[1]:k:v }` called
/// with `@n` reports `@n`). `None` for a non-container or an unnamed one (the
/// `"element"` sentinel included), where the spelled name is the fallback.
// Cost: O(1).
pub(crate) fn container_descriptor_source(target: &Value) -> Option<String> {
    let (name, sigil) = match target.view() {
        ValueView::Array(data, _) => (data.descriptor_name.clone()?, '@'),
        ValueView::Hash(data) => (data.descriptor_name.clone()?, '%'),
        _ => return None,
    };
    name.starts_with(sigil).then(|| name.to_string())
}
