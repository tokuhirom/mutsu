use super::*;
use crate::value::ValueView;
use std::collections::HashMap as StdHashMap;

/// The elements a `+values` slurpy takes from several arguments: each argument
/// is one element, and only a `Slip` contributes its own, also one held in the
/// container of the variable an argument names.
// Cost: O(n), n = arguments and slipped elements.
pub(crate) fn slurped_elements(args: &[Value]) -> Vec<Value> {
    let mut items = Vec::with_capacity(args.len());
    for arg in args {
        crate::builtins::parameters::push_value(arg, &mut items);
    }
    items
}

/// A shaped array has a fixed size, whoever calls `operation` on it.
// Cost: O(1).
fn refuse_shaped(args: &[Value], operation: &str) -> Result<(), RuntimeError> {
    let shaped = args.first().is_some_and(|array| {
        matches!(array.view(), ValueView::Array(_, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped))
    });
    if shaped {
        return Err(RuntimeError::illegal_on_fixed_dimension_array(operation));
    }
    Ok(())
}

impl Interpreter {
    /// `args` as the parameters of the core routine `name` bind them, see
    /// [`crate::builtins::parameters`]. The deferred `Seq`s among several
    /// values are pulled here: inside the list no later step sees them.
    // Cost: O(a), a = arguments, plus pulling each deferred `.map`/`.grep`.
    pub(crate) fn bind_core_arguments(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let bound = crate::builtins::parameters::bind_arguments(name, args);
        if bound.is_some() {
            self.reify_map_grep_seq_args(args)?;
        }
        let now = bound.as_deref().unwrap_or(args);
        let Some(at) = crate::builtins::parameters::consumed_seq(name, now) else {
            return Ok(bound);
        };
        // An endless one is refused or streamed, not read.
        if Self::is_lazy_for_coerce(&now[at]) {
            return Ok(bound);
        }
        let list = self.consume_seq_as_list(now[at].clone())?;
        let mut read = now.to_vec();
        read[at] = list;
        Ok(Some(read))
    }

    /// The core routines that are the method on their one list where that list
    /// is lazy or native: a lazy list is refused or read as far as it is asked
    /// for, and a native array's `sort` and `reverse` keep its type. `None`
    /// leaves the call to the routine's own handler.
    // Cost: O(1), or that of the method.
    pub(crate) fn core_routine_as_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(answer) = self.routine_by_its_method(name, args) {
            return Some(answer);
        }
        let (list, method_args) = match (name, args) {
            ("sum" | "reverse" | "list" | "sort", [list]) => (list, Vec::new()),
            ("produce", [with, list]) => (list, vec![with.clone()]),
            _ => return None,
        };
        if let ValueView::LazyList(lazy) = list.view()
            && let Some(refused) =
                crate::builtins::method_table::lazy_refusal::sum_reverse(list, &lazy, &[], name)
        {
            return Some(refused);
        }
        let is_native = matches!(name, "sort" | "reverse")
            && crate::builtins::method_table::native_array_result::is_native_array(list);
        // `sort` words its own refusal.
        let is_lazy = name != "sort"
            && (matches!(list.view(), ValueView::LazyList(_) | ValueView::Seq(_))
                || (name == "sum" && list.is_range()))
            && Self::is_lazy_for_coerce(list);
        (is_native || is_lazy).then(|| self.call_method_with_values(list.clone(), name, method_args))
    }

    /// `answer` of a routine that lists its values: a native array argument
    /// gives a `Seq`, where the method gives a native array.
    // Cost: O(1), or O(n) for a native array of n elements.
    pub(super) fn routine_seq(answer: Value) -> Value {
        if !crate::builtins::method_table::native_array_result::is_native_array(&answer) {
            return answer;
        }
        Value::seq(Self::value_to_list(&answer))
    }

    /// The list a `+values` slurpy of a core routine is: a lone argument that
    /// is iterable and not itemized is the list itself, anything else is a
    /// list of the arguments.
    // Cost: O(n), n = arguments and slipped elements.
    pub(super) fn one_arg_rule_list(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let [only] = args {
            let only = Self::bare_subclass_storage(only).unwrap_or_else(|| only.clone());
            let is_list = match only.view() {
                ValueView::Array(_, kind) => !kind.is_itemized(),
                ValueView::Hash(_) => !only.hash_is_itemized(),
                ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_) => true,
                _ => only.is_range(),
            };
            if is_list {
                return Ok(only);
            }
        }
        Ok(Value::array(slurped_elements(args)))
    }

    /// The subs `pop(@a)` and `shift(@a)`: the method on the one argument,
    /// which has to bind an `@` parameter.
    // Cost: O(1) amortized for an array, or that of the argument's own method.
    pub(super) fn builtin_pop_or_shift(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            let msg = format!("Calling {name}() will never work with signature of the proto ($, *%)");
            let mut attrs = StdHashMap::new();
            attrs.insert("message".to_string(), Value::str(msg.clone()));
            let ex = Value::make_instance(crate::sym!("X::TypeCheck::Argument"), attrs);
            let mut err = RuntimeError::new(msg);
            err.exception = Some(Box::new(ex));
            return Err(err);
        }
        if args.len() > 1 {
            return Err(RuntimeError::new(format!(
                "Too many positionals passed; expected 1 argument but got {}",
                args.len()
            )));
        }
        refuse_shaped(args, name)?;
        match self.try_call_listop_function(name, args) {
            Some(result) => result,
            None => self.call_function_fallback(name, args),
        }
    }

    pub(super) fn builtin_join(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(threaded) = self.thread_join_separator(args.first(), |interp, separator| {
            let mut call = args.to_vec();
            call[0] = separator;
            interp.builtin_join(&call)
        }) {
            return threaded;
        }
        let sep = self.join_separator_text(args.first(), false)?;
        // (A later call of the site on plain values skips the way here:
        // `vm_plain_builtin_call.rs`.)
        self.caches.native_arm_answered = Some(crate::sym!("join"));
        // `join(sep, *@rest)` joins the flattened rest. Force any lazy lists
        // (join is eager over the flattened list) then run the single shared
        // `join_flat` helper — the same one the pure `native_function("join", ..)`
        // path uses. The previous inline copy here drifted from native (it had a
        // separate Range/Seq/itemized walk).
        let mut rest = Vec::with_capacity(args.len().saturating_sub(1));
        // `args.get(1..)` (not `&args[1..]`) so bare `join()` / `join(sep)` with no
        // list args doesn't panic on an empty slice.
        for v in args.get(1..).unwrap_or(&[]) {
            if crate::builtins::is_join_lazy(v) {
                rest.push(Value::str("...".to_string()));
                continue;
            }
            if let ValueView::LazyList(list) = v.view() {
                rest.push(Value::array(self.force_lazy_list(&list)?));
            } else {
                rest.push(v.clone());
            }
        }
        // `join_flat` is a pure helper, so it can only render an element with
        // `to_string_value` — a user-defined or role-composed `.Str` needs the
        // interpreter. Pre-render exactly those elements (and nothing else, so
        // Pair/Match/built-in rendering is untouched) before handing the list
        // over. Without this, `join(">", @a but role { method Str {...} })`
        // rendered the base list while `print` on the same value rendered the
        // role's `Str`.
        //
        // A `Proxy` element is the same shape of problem for the same reason
        // (ADR-0040 §9.2): rendering one means running its FETCH, which a pure
        // helper cannot do. `"@a[]"` interpolation compiles to this very
        // `join(" ", @a)` call, so this is where that spelling gets its FETCH —
        // the three method-dispatch guards never see it.
        // `join` flattens nested lists, so a deferred inner `.map` Seq (an
        // outer map's block returned `(1,).map({ ... })`) must run its
        // callback first: the pure `join_flat` would read its empty seed.
        for v in &rest {
            self.reify_nested_deferred_seqs(v, 0)?;
        }
        let mut rendered = Vec::with_capacity(rest.len());
        for v in &rest {
            // Other threads may restructure the lists (ADR-0068).
            let copy = crate::value::container_tree::rendered_copy(v, false);
            let v = copy.as_ref().unwrap_or(v);
            let v = if Self::holds_nested_proxy(v) {
                self.resolve_proxies_in_value(v)?
            } else {
                v.clone()
            };
            match self.join_prerender_user_stringifier(&v)? {
                Some(replacement) => rendered.push(replacement),
                None => rendered.push(v),
            }
        }
        // A Junction anywhere in the flattened list threads the whole `join`
        // over its eigenstates (`("a"|"b","c","d").join` => `any(acd, bcd)`)
        // instead of stringifying it in place. Flatten `rendered` the same
        // way `join_flat` itself would (its own flattening is opaque to a
        // caller, so redo it here to inspect the leaves) — only when a
        // Junction is actually present does this replace the plain
        // `join_flat` call below; the common case pays one extra flatten.
        let mut flat_items = Vec::new();
        for v in &rendered {
            if crate::runtime::utils::is_shaped_array(v) {
                flat_items.extend(crate::runtime::utils::shaped_array_leaves(v));
            } else {
                crate::builtins::flat_val(v, &mut flat_items, true);
            }
        }
        // `join_flat` below rejects a zero-denominator Rational itself; the
        // Junction-threading render bypasses it, so check that path here.
        if flat_items
            .iter()
            .any(|v| matches!(v.view(), ValueView::Junction { .. }))
            && let Some(err) = flat_items
                .iter()
                .find_map(crate::runtime::utils::zero_denominator_rational_error)
        {
            return Err(err);
        }
        if let Some(threaded) = crate::builtins::join_items_threading_junctions(&flat_items, &sep) {
            return Ok(threaded);
        }
        match crate::builtins::join_flat(&sep, &rendered) {
            Some(joined) => Ok(Value::str(joined?)),
            None => Ok(Value::str(String::new())),
        }
    }

    /// Reify every deferred Seq `join`'s flattening would descend into
    /// (non-itemized Arrays/Seqs, recursively), in place, so their elements are
    /// visible to the pure `join_flat`.
    // Cost: O(n), n = elements reached; each deferred Seq is pulled once.
    fn reify_nested_deferred_seqs(&mut self, v: &Value, depth: usize) -> Result<(), RuntimeError> {
        const MAX_DEPTH: usize = 64;
        if depth > MAX_DEPTH {
            return Ok(());
        }
        // An itemized Seq (`my @a = 1, $seq`) is one element, rendered by its
        // `.Str`, which reads it.
        let held;
        let v = if v.is_container_ref() {
            held = v.deref_container();
            &held
        } else {
            v
        };
        let v = if v.holds_seq_body() { v.descalarize() } else { v };
        let children: Vec<Value> = match v.view() {
            ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
                if body.is_consumed() && !body.is_cached() {
                    return Err(crate::value::seq_consumed_error());
                }
                if body.awaits_vm_reify() {
                    self.reify_seq_body(&body)?
                } else {
                    body.to_vec()
                }
            }
            ValueView::Array(items, kind) if !kind.is_itemized() => items.to_vec(),
            _ => return Ok(()),
        };
        for child in &children {
            self.reify_nested_deferred_seqs(child, depth + 1)?;
        }
        Ok(())
    }

    /// Replace every element `join` will stringify that carries a *user*
    /// stringifier (a class-declared `Str`/`Stringy`, or one composed by a
    /// `but`/`does` role mixin) with its dispatched string, recursing into the
    /// non-itemized arrays `join_flat` itself flattens. `None` means "nothing
    /// here needs the interpreter" — the value is then left completely alone so
    /// the pure path keeps its exact identity, kind, and built-in rendering
    /// (Pair, Match, Range, ... are untouched).
    fn join_prerender_user_stringifier(
        &mut self,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        match value.view() {
            // An element still inside its container cell (`@a.reverse` hands
            // back the array's own cells) renders as the value it holds.
            ValueView::ContainerRef(_) => {
                let inner = value.deref_container();
                self.join_prerender_user_stringifier(&inner)
            }
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                let originals: Vec<Value> = items.iter().cloned().collect();
                let mut mapped = Vec::with_capacity(originals.len());
                let mut changed = false;
                for v in &originals {
                    match self.join_prerender_user_stringifier(v)? {
                        Some(replacement) => {
                            changed = true;
                            mapped.push(replacement);
                        }
                        None => mapped.push(v.clone()),
                    }
                }
                Ok(changed.then(|| Value::array(mapped)))
            }
            // A Seq / Slip flattens into `join` like a List, so its elements
            // need the same user-`.Str` pre-render (`join "|", @objs.sort(...)`
            // handed the sort's Seq to `join_flat`, which stringified the
            // objects natively).
            ValueView::Seq(_) | ValueView::Slip(_) => {
                let originals: Vec<Value> = match value.view() {
                    ValueView::Seq(items) => items.iter().cloned().collect(),
                    ValueView::Slip(items) => items.iter().cloned().collect(),
                    _ => Vec::new(),
                };
                let mut mapped = Vec::with_capacity(originals.len());
                let mut changed = false;
                for v in &originals {
                    match self.join_prerender_user_stringifier(v)? {
                        Some(replacement) => {
                            changed = true;
                            mapped.push(replacement);
                        }
                        None => mapped.push(v.clone()),
                    }
                }
                Ok(changed.then(|| Value::array(mapped)))
            }
            // A NON-ITEMIZED Array-inner mixin (`@a but R`, `@a` a real
            // Positional) flattens through its inner elements for a slurpy,
            // exactly as `flat_val`'s own `Array`-inner `Mixin` arm does — the
            // role's `Str` override applies to the value as a whole, not to
            // the elements a flattening slurpy exposes instead of it. Only
            // recurse looking for a NESTED user stringifier; an ITEMIZED inner
            // (`my $r = @a but R` boxes it in a Scalar, `$r.raku` reads
            // `$[...]`) does NOT flatten — a scalar container never crosses a
            // slurpy boundary — so it stays the flattened element and keeps
            // its own `.Str`, same as any other non-container inner below.
            ValueView::Mixin(inner, _) if matches!(inner.as_ref().view(), ValueView::Array(_, kind) if !kind.is_itemized()) => {
                self.join_prerender_user_stringifier(inner)
            }
            ValueView::Mixin(..) => {
                // `join` stringifies elements through `.Str`, not through the
                // Stringy-first string-context helper used by `~`.
                match self.mixin_user_str(value) {
                    Some(r) => Ok(Some(Value::str(r?.to_string_value()))),
                    None => Ok(None),
                }
            }
            // A Range with a `Real`-object endpoint joins its elements, which
            // the pure `join_flat` cannot list (#20942).
            ValueView::GenericRange { .. } if Self::is_object_endpoint_range(value) => {
                let expanded = self.object_endpoint_range_for_str(value.clone())?;
                if Self::is_object_endpoint_range(&expanded) {
                    return Ok(None);
                }
                Ok(Some(
                    self.join_prerender_user_stringifier(&expanded)?
                        .unwrap_or(expanded),
                ))
            }
            // A user `^find_method` answers `.Str` (`find_method_intercept`).
            ValueView::Instance { .. } | ValueView::Package(_)
                if let Some(r) = self.user_find_method_stringify(value, "Str") =>
            {
                Ok(Some(r?))
            }
            // A `Str` subclass element already is a `Str`: join takes its
            // payload, not its own `.Str` (#11026).
            ValueView::Instance { .. }
                if let Some(payload) = crate::runtime::str_subclass_payload(value) =>
            {
                Ok(Some(payload))
            }
            ValueView::Instance { class_name, .. } => {
                let cn = class_name.resolve();
                // A user class doing `Real` stringifies through `Real.Str`
                // (`self.Bridge.Str`), which the pure renderer cannot call.
                if self.has_user_method(&cn, "Str") || self.is_real_object(value) {
                    let r = self.call_method_with_values(value.clone(), "Str", vec![])?;
                    return Ok(Some(Value::str(crate::runtime::unbox_str_answer(&r)?)));
                }
                Ok(None)
            }
            ValueView::Package(_) | ValueView::Nil => self.undefined_element_str(value),
            _ if value.is_regex_shape() => self.regex_str_coercion(value).transpose(),
            // A nested itemized list, hash or pair renders its own elements.
            ValueView::Array(..)
            | ValueView::Hash(_)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
                if Self::list_str_needs_interpreter(value) =>
            {
                let resolved = self.resolve_list_element_stringifiers(value)?;
                Ok(Some(Value::str(resolved.to_string_value())))
            }
            _ => Ok(None),
        }
    }

    /// The separator of a `join` as text: an undefined one warns and is empty.
    // Cost: as `undefined_element_str`.
    pub(crate) fn join_separator_text(
        &mut self,
        separator: Option<&Value>,
        takes_any: bool,
    ) -> Result<String, RuntimeError> {
        let Some(separator) = separator else {
            return Ok(String::new());
        };
        let separator = separator.deref_container();
        let separator = separator.descalarize();
        // `Str(Cool) $separator`, but `Str() $separator` for `Seq.join`
        // (`takes_any`). `Nil` leaves the parameter at its default.
        if !takes_any
            && !separator.is_nil() && !self.type_matches_value("Cool", separator) {
            return Err(self.typecheck_binding_parameter_failure(
                "$separator",
                "Str(Cool)",
                separator,
            ));
        }
        Ok(match self.undefined_element_str(separator)? {
            Some(text) => text.to_string_value(),
            None => separator.to_string_value(),
        })
    }

    pub(super) fn builtin_list(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `list` on a single Seq is a no-op (returns the Seq as-is)
        if args.len() == 1
            && let ValueView::Seq(_) = args[0].view()
        {
            return Ok(args[0].clone());
        }
        // `list(+values)`: several arguments are one element each.
        let result = match args {
            [only] => Self::value_to_list(only),
            _ => slurped_elements(args),
        };
        Ok(Value::array(result))
    }

    /// `circumfix:<[ ]>(LIST)`, the routine behind `[LIST]`: a lone argument
    /// gives its elements unless it is in a `$` container.
    // Cost: O(n), n = elements.
    pub(super) fn builtin_array_circumfix(args: &[Value]) -> Value {
        let elements = match args {
            [list] if !matches!(list.view(), ValueView::Scalar(_))
                && !matches!(list.view(), ValueView::Array(_, kind) if kind.is_itemized())
                && !list.hash_is_itemized() =>
            {
                Self::value_to_list(list)
            }
            _ => args.to_vec(),
        };
        Value::real_array(elements)
    }

    /// The words of a word quote (`«a $x»`): an interpolated one gives as many
    /// as its value splits into.
    // Cost: O(n), n = words.
    pub(super) fn builtin_word_list(args: &[Value]) -> Value {
        Value::array(args.iter().flat_map(Self::value_to_list).collect())
    }

    /// What a `*@a` holds that gets the elements of the list `args[0]`, all
    /// values in no container: they stay without one, unless a list among them
    /// is flattened.
    // Cost: O(n), n = elements after flattening.
    pub(super) fn builtin_bare_slurpy(args: &[Value]) -> Value {
        let items: Vec<Value> = args.iter().flat_map(Self::value_to_list).collect();
        if crate::runtime::callback_containers::all_bare_scalars(&items) {
            return Value::real_array(items.into_iter().map(Value::bound_element).collect());
        }
        let mut flat = Vec::new();
        crate::runtime::types::flatten_into_slurpy(&items, &mut flat);
        Value::real_array(flat)
    }

    /// [`Self::builtin_word_list`] for a `val` quote: one word is that word.
    // Cost: O(n), n = words.
    pub(super) fn builtin_val_word_list(args: &[Value]) -> Value {
        let mut words: Vec<Value> = args.iter().flat_map(Self::value_to_list).collect();
        if words.len() == 1 {
            return words.remove(0);
        }
        Value::array(words)
    }

    pub(super) fn builtin_cache(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `cache(gather {...})` is the gather's own `.cache`: a List over the
        // cached Seq that pulls the body only as far as it is read, so an
        // infinite gather works (ADR-11678). The Seq stays readable.
        if let [arg] = args
            && Self::is_gather_seq(arg)
            && let ValueView::Seq(body) = arg.view()
        {
            body.mark_cache_requested();
            return Ok(Value::seq_list_view(&body));
        }
        // `cache(+@l)` answers `@l`: the values as an Array, or a List over a
        // lone Seq, which reads a lazy one as far as it is asked to.
        if let [arg] = args
            && matches!(arg.view(), ValueView::LazyList(list) if list.is_genuinely_lazy())
        {
            return self.call_method_with_values(arg.clone(), "cache", Vec::new());
        }
        let from_seq = matches!(args, [arg] if match arg.view() {
            ValueView::Seq(body) => body.view() == crate::value::SeqView::Seq,
            ValueView::LazyList(list) => !list.in_list_context(),
            _ => false,
        });
        let mut values = Vec::new();
        for arg in args {
            values.extend(Self::value_to_list(arg));
        }
        if from_seq {
            return Ok(Value::array(values));
        }
        // An Array holds an element without the `$` it came in.
        Ok(Value::real_array(
            values.into_iter().map(Value::deitemize_element).collect(),
        ))
    }

    /// Pull every still-deferred `Seq` that `flat` is about to descend into
    /// (`flat((1, 2).map: -> $x { ($x, $x).map: ... })`: the outer map's
    /// elements are themselves unread `map` Seqs). The shared `flat_val`
    /// helper is pure and only sees a deferred body as empty.
    // Cost: O(n), n = elements reached through the descended Seqs and Lists.
    pub(crate) fn touch_flat_operand(&mut self, v: &Value) -> Result<(), RuntimeError> {
        match v.view() {
            // A list of containers (`$x, (1, 2).map: ...`) hands `.grep` and
            // `.flat` its elements in cells, which `flat_val` looks through.
            ValueView::ContainerRef(_) => self.touch_flat_operand(&v.deref_container())?,
            ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
                if matches!(
                    body.view(),
                    crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
                ) {
                    return Ok(());
                }
                let body = std::sync::Arc::clone(&body);
                let items = if body.needs_touch() {
                    self.reify_seq_body(&body)?
                } else {
                    body.iter().cloned().collect()
                };
                for item in &items {
                    self.touch_flat_operand(item)?;
                }
            }
            ValueView::Array(items, crate::value::ArrayKind::List) => {
                for item in items.iter() {
                    self.touch_flat_operand(item)?;
                }
            }
            ValueView::Slip(items) => {
                for item in items.iter() {
                    self.touch_flat_operand(item)?;
                }
            }
            // A plain gather argument arrives as a pipe over its Seq
            // (ADR-11678), the rows of an `X` over one as a pipe of their own:
            // run it, and touch the gathers it took.
            ValueView::LazyList(list)
                if list.seq_stream_source().is_some() || is_ending_pipe(&list) =>
            {
                for item in &self.force_lazy_list_vm(&list)? {
                    self.touch_flat_operand(item)?;
                }
            }
            _ => {}
        }
        Ok(())
    }

    pub(crate) fn builtin_flat(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // A lazy-tail Slip argument flattens its ending lazy items (#13117).
        let reified = self.reify_lazy_slip_args(args)?;
        let args = reified.as_deref().unwrap_or(args);
        // A plain gather (streamed to `flat` as a pipe over its Seq) is
        // flattened as it is pulled (ADR-11678), so an infinite gather works.
        if let [arg] = args
            && let ValueView::LazyList(ll) = arg.view()
            && let Some(seq) = ll.seq_stream_source()
        {
            return Ok(Self::lazy_flat_gather(seq));
        }
        if let Some(seq) = self.flat_args_around_streams(args)? {
            return Ok(seq);
        }
        for arg in args {
            // The sole operand is un-itemized before it is flattened (see
            // below), so a `$`-held Seq is read too.
            if args.len() == 1 {
                self.touch_flat_operand(&crate::builtins::deitemize_flat_operand(arg))?;
            } else {
                self.touch_flat_operand(arg)?;
            }
        }
        // `flat(a, b, c)` flattens the argument *list*, so wrap the args in a
        // `List` and run the single shared `flat` helper (the same one the pure
        // `native_function("flat", ..)` path uses). The previous `flat_into`
        // copy unconditionally flattened nested `[...]`, which over-flattened
        // `flat(1, [2, [3, 4]], (5, 6))` (raku keeps the inner `[3 4]`).
        // Onearg rule: `flat($(1,2,3))` un-itemizes its sole argument and
        // descends, but `flat(0, $(1,2,3))` keeps each itemized arg single.
        let items: Vec<Value> = if args.len() == 1 {
            vec![crate::builtins::deitemize_flat_operand(&args[0])]
        } else {
            args.to_vec()
        };
        let mut list = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
            crate::value::ArrayKind::List,
        );
        // `flat(C.new, 9)` reads the `iterator` of an `Iterable` argument (#15322).
        if let Some(expanded) = self.expand_iterable_instances(&list)? {
            list = expanded;
        }
        let mut result = Vec::new();
        crate::builtins::flat_val(&list, &mut result, true);
        Ok(Value::seq(result))
    }

    /// `flat(1, gather {...})`: a `Seq` of the flattened arguments that reads
    /// each gather among them as it is read itself, so one without an end is
    /// no obstacle. `None` when no argument is a streamed gather or a pipe over
    /// one (`gather { ... } X~ "a"`).
    // Cost: O(n), n = elements the other arguments flatten to.
    pub(crate) fn flat_around_streams(
        &mut self,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let gathers = |arg: &Value| match arg.view() {
            ValueView::LazyList(list) => {
                list.seq_stream_source().is_some() || is_ending_pipe(&list)
            }
            _ => Self::is_gather_seq(arg),
        };
        let streams = |arg: &Value| gathers(arg) || flattens_late(arg);
        if !args.iter().any(streams) {
            return Ok(None);
        }
        let mut parts = Vec::new();
        for run in args.chunk_by(|a, b| !streams(a) && !streams(b)) {
            parts.push(if !gathers(&run[0]) && flattens_late(&run[0]) {
                self.late_flat_part(&run[0])?
            } else if gathers(&run[0]) {
                let stream = self.gather_stream(run[0].clone());
                let source = match stream.view() {
                    ValueView::LazyList(list) => list.seq_stream_source(),
                    _ => None,
                };
                self.gather_stream(Self::lazy_flat_gather(
                    source.unwrap_or_else(|| run[0].clone()),
                ))
            } else {
                self.builtin_flat(&[Value::array(run.to_vec())])?
            });
        }
        Ok(Some(Value::seq_deferred(crate::value::SeqSource::Gather(
            Self::lazy_concat_pipe(parts),
        ))))
    }

    /// [`Self::flat_around_streams`] of the arguments of the routine `flat`: a
    /// sole one is un-itemized (`flat $list`).
    // Cost: as `flat_around_streams`, or `flat_of_list` for a sole List.
    pub(crate) fn flat_args_around_streams(
        &mut self,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if let [arg] = args
            && let ValueView::Array(items, crate::value::ArrayKind::ItemList) = arg.view()
        {
            return self.flat_of_list(&items);
        }
        self.flat_around_streams(args)
    }

    /// The elements of `arg`, for which [`flattens_late`] holds, as a part of
    /// a concatenation: flattened as they are pulled.
    // Cost: O(1); O(n) for a List of n elements.
    fn late_flat_part(&mut self, arg: &Value) -> Result<Value, RuntimeError> {
        if let ValueView::Array(items, _) = arg.view()
            && let Some(flat) = self.flat_around_streams(&items)?
        {
            return Ok(self.gather_stream(flat));
        }
        // The elements of a Range are no lists.
        if arg.is_range() {
            return Ok(arg.clone());
        }
        let list = crate::value::lazy_iterator_use::own_lazy_seq(arg.clone())?;
        Ok(Value::lazy_list(crate::gc::Gc::new(
            crate::value::LazyList::new_index_pipe(list, crate::value::IndexTransform::Flat),
        )))
    }

    pub(super) fn builtin_slip(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `slip(+args)`: under the single-argument rule a lone lazy list or
        // gather is the list, and it slips as a lazy tail (#13117).
        if let [only] = args {
            if let Some(lazy) = crate::builtins::lazy_slip::lazy_slip_tail(only) {
                return Ok(lazy);
            }
            if let Some(slip) = self.gather_slip(only, false)? {
                return Ok(slip);
            }
        }
        if args.len() > 1 {
            return Ok(Value::slip(slurped_elements(args)));
        }
        let mut items = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Array(elems, ..) => items.extend(elems.iter().cloned()),
                ValueView::Seq(elems) => items.extend(elems.iter().cloned()),
                ValueView::Slip(elems) => items.extend(elems.iter().cloned()),
                ValueView::LazyList(ll) => {
                    if ll.scan_spec.is_some() {
                        items.extend(crate::builtins::lazy_scan::force_scan_to(&ll, 200_000));
                    } else {
                        let cached = ll.cache.lock().unwrap().clone().unwrap_or_default();
                        items.extend(cached);
                    }
                }
                ValueView::Hash(_) if !arg.hash_is_itemized() => {
                    items.extend(Self::value_to_list(arg));
                }
                _ if arg.is_range() => items.extend(Self::value_to_list(arg)),
                _ => items.push(arg.clone()),
            }
        }
        Ok(Value::slip(items))
    }

    pub(super) fn builtin_reverse(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `reverse()` (empty) and `reverse(a, b, c)` reverse the argument *list*
        // (so `reverse()` is `()`, not `Nil`). Only the single-arg form reverses a
        // collection.
        if args.len() != 1 {
            let mut items: Vec<Value> = args.to_vec();
            items.reverse();
            return Ok(Value::seq(items));
        }
        // A not-yet-read Seq source (deferred Iterator or IO::Handle.lines —
        // ADR-0034) must be reified by the interpreter (native bails).
        if let ValueView::Seq(body) = args[0].view()
            && body.needs_touch()
        {
            let body = std::sync::Arc::clone(&body);
            let mut items = self.reify_seq_body(&body)?;
            items.reverse();
            self.caches.native_arm_answered = Some(crate::sym!("reverse"));
            return Ok(Value::seq(items));
        }
        // `gather` produces a finite LazyList whose elements are supplied by
        // a VM coroutine. The native single-argument reverse routine cannot
        // see that coroutine through `ValueView`, so it would treat the whole
        // lazy list as one item (`reverse gather ...` => `()`). Reify finite
        // lazy lists at this eager list-op boundary; genuinely lazy sources
        // remain on the native path and keep their existing lazy semantics.
        if let ValueView::LazyList(list) = args[0].view()
            && !list.is_genuinely_lazy()
        {
            let mut items = self.force_lazy_list_vm(&list)?;
            items.reverse();
            return Ok(Value::seq(items));
        }
        // `reverse($blob)` is `$blob.reverse`: its bytes, not one item.
        if Self::is_buf_value(&args[0]) {
            return self.call_method_with_values(args[0].clone(), "reverse", Vec::new());
        }
        self.caches.native_arm_answered = Some(crate::sym!("reverse"));
        // Single arg: delegate to the single shared native `reverse` (Array / Seq
        // / Slip / Range / 1-D shaped / Str), instead of a drifting second copy
        // that lacked Range/Slip/shaped arms.
        crate::builtins::native_function(crate::sym!("reverse"), args).unwrap_or(Ok(Value::NIL))
    }

    // Cost: as `builtin_uniq_family`.
    pub(super) fn builtin_unique(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_uniq_family(args, "unique")
    }

    // Cost: as `builtin_uniq_family`.
    pub(super) fn builtin_repeated(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_uniq_family(args, "repeated")
    }

    // Cost: as `builtin_uniq_family`.
    pub(super) fn builtin_squish(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_uniq_family(args, "squish")
    }

    /// The routine forms of `unique`/`repeated`/`squish` (`+values, :&as,
    /// :&with`): the `:as`/`:with` pairs go to the method, the rest is the
    /// list. `bind_core_arguments` has made one list of all but plain values.
    // Cost: O(n) to gather the arguments, n = arguments,
    // then the method's own cost.
    fn builtin_uniq_family(&mut self, args: &[Value], method: &str) -> Result<Value, RuntimeError> {
        let mut positional = Vec::new();
        let mut method_args = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, _) if key == "as" || key == "with" => {
                    method_args.push(arg.clone());
                }
                _ => positional.push(arg.clone()),
            }
        }
        if positional.is_empty() {
            return Ok(Value::array(Vec::new()));
        }
        // A lone Junction is one value of the list (`+values` takes it whole):
        // as the invocant it would thread.
        let target = if positional.len() == 1
            && Self::extract_junction_from_arg(&positional[0]).is_none()
            // So is an object, whose own method is not asked.
            && (!positional[0].is_instance_value() || positional[0].is_iterable_instance())
        {
            positional.pop().unwrap_or(Value::NIL)
        } else {
            Value::array(positional)
        };
        if method_args.is_empty() && self.is_plain_list_for(&target, method) {
            return match method {
                "unique" => self.dispatch_unique(target, &[]),
                "squish" => self.dispatch_squish(target, &[]),
                _ => self.dispatch_repeated(target, &[]),
            };
        }
        if method == "unique" {
            self.warm_which_identity(&target);
        }
        self.call_method_with_values(target, method, method_args)
            .map(Self::routine_seq)
    }
}

/// Whether `list` is a stage over other values that is not lazy: the rows of an
/// `X` or a `Z` over a gather.
// Cost: O(n), n = the stages of `list`.
fn is_ending_pipe(list: &crate::value::LazyList) -> bool {
    list.lazy_pipe.is_some() && !list.is_genuinely_lazy()
}

/// Whether `.flat` has to read the element `arg` as its answer is read: a list
/// that may not end (`1..Inf`, `(1..Inf).list`, `lazy gather { ... }`), or a
/// `List` that holds one.
// Cost: O(n), n = elements of the Lists nested in `arg`.
fn flattens_late(arg: &Value) -> bool {
    match arg.view() {
        ValueView::LazyList(list) => !list.is_cache_only(),
        ValueView::Array(items, crate::value::ArrayKind::List) => items.iter().any(flattens_late),
        _ => crate::value::flat::is_infinite_range(arg),
    }
}
