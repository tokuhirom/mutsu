use super::*;
use crate::value::ValueView;

const TEST_CALLSITE_LINE_KEY: &str = "__mutsu_test_callsite_line";

impl Interpreter {



    /// Run `f`, user code started on the runtime's own behalf (a Seq
    /// source's `push-all`, a deferred `.map` block), with no call-site
    /// argument names pending, then put the pending ones back.
    ///
    /// The VM records a call's argument names before it prepares the
    /// receiver, and reifying a Seq receiver can run a user method that
    /// takes arguments. Without this, that method's binder read the outer
    /// call's names as its own: a sigilless `push-all(\target)` took the
    /// name of `.categorize(&prefix:<->)`'s argument as the source of
    /// `target` and wrote the buffer back into `&prefix:<->` (#17935).
    // Cost: O(1) plus `f`.
    pub(crate) fn without_pending_call_arg_sources<T>(
        &mut self,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = self.dispatch.call_arg_sources.take();
        let result = f(self);
        self.dispatch.call_arg_sources = saved;
        result
    }






    pub(crate) fn container_of_arg_source(&self, index: usize) -> Option<Value> {
        let name = self.dispatch.pending_call_arg_sources()?.get(index)?.as_ref()?;
        if name.starts_with(['@', '%', '&']) || name.contains('=') {
            return None;
        }
        let value = self.env.get(name)?;
        value.is_container_ref().then(|| value.clone())
    }

    /// The caller's variable name a bare block's implicit `$_` may ALIAS for
    /// this call (`TopicArgSite::source`). `None` for every
    /// shape that is not a lone positional argument naming a plain scalar
    /// lexical, because those are the only ones raku binds the topic raw to.
    ///
    /// A block takes exactly one topic, so a multi-argument call has no topic
    /// to alias; a `@`/`%` source is a container in its own right (the
    /// topic would alias the whole array, not an element); and the `key=src`
    /// spelling is a named argument, which never becomes the topic. The caller's
    /// own `_` is a valid source: the call frame keeps its binding separate from
    /// the block's topic and writes the final value back on return.
    pub(crate) fn topic_alias_source(
        args: &[Value],
        arg_sources: Option<&Vec<Option<String>>>,
    ) -> Option<String> {
        let [arg] = args else {
            return None;
        };
        if arg.unwrap_varref().is_string_pair_value() {
            return None;
        }
        let name = arg_sources?.first()?.as_ref()?;
        if name.contains('=') || Self::is_named_value(arg.unwrap_varref(), name) {
            return None;
        }
        // A dynamic scalar (`*V`) is a plain scalar of the frame that declared
        // it, so a block called with `$*V` binds its topic to that container.
        // ... and so is a sigilless binding, named by its term key (ADR-12441).
        let plain = name.strip_prefix('*').unwrap_or(name);
        // A `&` variable is a container like a `$` one.
        let plain = plain.strip_prefix('&').unwrap_or(plain);
        let plain = crate::runtime::term_names::term_spelling(plain).unwrap_or(plain);
        plain
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            .then(|| name.clone())
    }


    /// Whether what the call passes shows if the sole argument is a container
    /// (`TopicArgSite::value_decides`): anything but a `$` variable or an
    /// attribute, which reach the call as their value.
    // Cost: O(1).
    pub(crate) fn topic_value_decides(
        args: &[Value],
        arg_sources: Option<&Vec<Option<String>>>,
        denotes_container: impl FnOnce(&str) -> bool,
    ) -> bool {
        let Some(name) = arg_sources
            .and_then(|sources| sources.first())
            .and_then(Option::as_deref)
        else {
            return true;
        };
        if crate::runtime::term_names::term_spelling(name).is_some() {
            return !denotes_container(name);
        }
        name.starts_with(['@', '%'])
            || args
                .first()
                .is_some_and(|arg| Self::is_named_value(arg.unwrap_varref(), name))
    }

    /// Whether `value` is what the bareword `name` names: a type object or an
    /// enum value of that name, which the call site cannot tell from a
    /// variable's.
    // Cost: O(l), l = the length of the name.
    fn is_named_value(value: &Value, name: &str) -> bool {
        match value.view() {
            ValueView::Package(package) => {
                crate::qualified::unqualified_part(package).as_str() == name
            }
            ValueView::Enum { key, .. } => key.as_str() == name,
            _ => value.is_iteration_end() && name == "IterationEnd",
        }
    }

    /// Whether a string pair of this name is the callsite-line marker
    /// ([`Self::is_callsite_line_marker`]).
    // Cost: O(1) unless the lengths agree.
    #[inline]
    pub(crate) fn is_callsite_line_key(name: &str) -> bool {
        name == TEST_CALLSITE_LINE_KEY
    }

    // Cost: O(1). The tag probe comes first: every closure call scans its
    // arguments with this, and a `view()` of a lazy Match argument (a subst
    // replacement block's `$/`) would materialize it.
    pub(crate) fn is_callsite_line_marker(arg: &Value) -> bool {
        if !arg.is_any_pair_value() {
            return false;
        }
        match arg.view() {
            ValueView::Pair(key, _) => key == TEST_CALLSITE_LINE_KEY,
            ValueView::ValuePair(key, _) => {
                matches!(key.view(), ValueView::Str(name) if name.as_str() == TEST_CALLSITE_LINE_KEY)
            }
            _ => false,
        }
    }

    pub(crate) fn peek_callsite_line(args: &[Value]) -> Option<i64> {
        for arg in args {
            if !arg.is_any_pair_value() {
                continue;
            }
            if let Some(line) = Self::callsite_line_of_view(&arg.view()) {
                return Some(line);
            }
        }
        None
    }

    /// Per-value half of `peek_callsite_line`: the callsite line carried by one
    /// (already-decoded) arg view, `None` when the value is not the marker.
    /// Takes the view so a caller that already matched on it (e.g. the fused
    /// junction+marker scan on the light-call hit path, J4d) doesn't decode the
    /// nanbox twice.
    pub(crate) fn callsite_line_of_view(view: &ValueView) -> Option<i64> {
        let value = match view {
            ValueView::Pair(key, value) if *key == TEST_CALLSITE_LINE_KEY => value,
            ValueView::ValuePair(key, value) => match key.view() {
                ValueView::Str(name) if name.as_str() == TEST_CALLSITE_LINE_KEY => value,
                _ => return None,
            },
            _ => return None,
        };
        match value.view() {
            ValueView::Int(i) => Some(i),
            ValueView::BigInt(i) => i.to_string().parse::<i64>().ok(),
            ValueView::Num(n) => Some(n as i64),
            ValueView::Str(s) => s.parse::<i64>().ok(),
            _ => None,
        }
    }

    /// Owned-`Vec` variant of [`Self::sanitize_call_args`]: when no callsite-line
    /// marker is present (the common case) the caller's `Vec` is returned as-is,
    /// skipping the per-arg clone and the rebuilt `Vec` allocation.
    /// A marker is removed in place: rebuilding the `Vec` cloned every other
    /// argument, on every closure call a `c()` site makes.
    // Cost: O(a), a = arguments.
    pub(crate) fn sanitize_call_args_owned(
        &self,
        mut args: Vec<Value>,
    ) -> (Vec<Value>, Option<i64>) {
        if !args.iter().any(Self::is_callsite_line_marker) {
            return (args, None);
        }
        let mut callsite_line = None;
        args.retain(|arg| {
            if Self::is_callsite_line_marker(arg) {
                callsite_line = Self::callsite_line_of_view(&arg.view());
                false
            } else {
                true
            }
        });
        (args, callsite_line)
    }

    /// The arguments as the core routine `name` reads them: plain values. A call
    /// whose name the program declared a routine of keeps the `VarRef` tag of a
    /// variable for that routine's `is rw` parameters, also where the
    /// declaration is not in scope and the call is the core routine's
    /// (`{ sub reduce($a, $b) { } }; reduce(&f, @a)`). `None` when no argument
    /// carries the tag, or `name` is no core routine that takes values.
    // Cost: O(n), n = arguments.
    pub(crate) fn args_of_core_routine(name: &str, args: &[Value]) -> Option<Vec<Value>> {
        let is_tagged = |arg: &Value| match arg.view() {
            ValueView::Pair(_, value) => value.as_varref().is_some(),
            _ => arg.as_varref().is_some(),
        };
        if !args.iter().any(is_tagged)
            || name.starts_with("__mutsu_")
            || !Self::is_builtin_routine_name(name)
        {
            return None;
        }
        // These two write through the variable's cell.
        let keeps_cell = matches!(name, "substr-rw" | "subbuf-rw");
        let value_of = |tagged: &Value| {
            let value = tagged.unwrap_varref().clone();
            if keeps_cell { value } else { value.into_deref() }
        };
        Some(
            args.iter()
                .map(|arg| match arg.view() {
                    ValueView::Pair(key, value) if value.as_varref().is_some() => {
                        Value::pair(key.to_string(), value_of(value))
                    }
                    _ if arg.as_varref().is_some() => value_of(arg),
                    _ => arg.clone(),
                })
                .collect(),
        )
    }

    /// Whether the call of the core name `name` at `site` runs a routine of the
    /// program, which the core routine's arms leave to the fallback.
    // Cost: one routine resolution, cached per name and argument types.
    pub(crate) fn fallback_answers_with_user_routine(
        &mut self,
        name: &str,
        args: &[Value],
        site: Option<&crate::runtime::call_site::CallSite>,
    ) -> Result<bool, RuntimeError> {
        match site {
            Some(site) => Ok(self.resolve_function_with_alias(name, args, site)?.is_some()),
            None => Ok(false),
        }
    }

    pub(crate) fn sanitize_call_args(&self, args: &[Value]) -> (Vec<Value>, Option<i64>) {
        let mut out = Vec::with_capacity(args.len());
        let mut callsite_line = None;
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) => {
                    if key == TEST_CALLSITE_LINE_KEY {
                        callsite_line = match value.view() {
                            ValueView::Int(i) => Some(i),
                            ValueView::BigInt(i) => i.to_string().parse::<i64>().ok(),
                            ValueView::Num(n) => Some(n as i64),
                            ValueView::Str(s) => s.parse::<i64>().ok(),
                            _ => None,
                        };
                        continue;
                    }
                    out.push(arg.clone());
                }
                ValueView::ValuePair(key, value) => {
                    if let ValueView::Str(name) = key.view()
                        && name.as_str() == TEST_CALLSITE_LINE_KEY
                    {
                        callsite_line = match value.view() {
                            ValueView::Int(i) => Some(i),
                            ValueView::BigInt(i) => i.to_string().parse::<i64>().ok(),
                            ValueView::Num(n) => Some(n as i64),
                            ValueView::Str(s) => s.parse::<i64>().ok(),
                            _ => None,
                        };
                        continue;
                    }
                    // ValuePair is kept as-is (positional pair, e.g. from (:a(3)))
                    out.push(arg.clone());
                }
                _ => out.push(arg.clone()),
            }
        }
        (out, callsite_line)
    }

    pub(crate) fn pending_callsite_line(&self) -> Option<i64> {
        self.test_pending_callsite_line
    }

    pub(crate) fn set_pending_callsite_line(&mut self, line: Option<i64>) {
        self.test_pending_callsite_line = line;
    }

    pub(crate) fn inject_pending_callsite_line(&mut self) {
        if let Some(line) = self.test_pending_callsite_line {
            self.cur_source_line = line;
        }
    }

    pub(crate) fn push_test_assertion_context(&mut self, is_test_assertion: bool) -> bool {
        if !is_test_assertion {
            return false;
        }
        let line = self
            .io
            .test_assertion_line_stack
            .last()
            .copied()
            .or(self.test_pending_callsite_line)
            .unwrap_or(1);
        self.io.test_assertion_line_stack.push(line);
        true
    }




    pub(crate) fn routine_is_test_assertion_by_name(&mut self, name: &str, args: &[Value]) -> bool {
        // Monotonic negative filter: unless some `is test-assertion` routine was
        // ever registered under this bare name, skip the full name resolution
        // (which clones an `Arc<FunctionDef>`'s AST per call — it profiled as
        // the single hottest allocation source in a tight compiled-call loop).
        if !crate::runtime::registration_sub::test_assertion_name_possible(name) {
            return false;
        }
        self.resolve_function_with_alias(name, args, &CallSite::none())
            .is_ok_and(|def| def.is_some_and(|def| def.is_test_assertion))
    }







    /// Convert a Failure value into an Err (simulating sink-context behavior).
    /// In Raku, a Failure in sink context throws its wrapped exception.
    /// This is used by throws-like to detect Failures returned by code blocks.
    pub(crate) fn sink_failure_to_error(val: Value) -> Result<Value, RuntimeError> {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = val.view()
            && crate::value::failure_class::is_failure_class(class_name)
            && let Some(exception) = attributes.as_map().get(crate::sym!("exception"))
        {
            let message = if let ValueView::Instance {
                attributes: ex_attrs,
                ..
            } = exception.view()
            {
                ex_attrs
                    .as_map()
                    .get(crate::sym!("message"))
                    .map(|v| v.to_string_value())
                    .unwrap_or_default()
            } else {
                exception.to_string_value()
            };
            let mut err = RuntimeError::new(message);
            err.exception = Some(Box::new(exception.clone()));
            return Err(err);
        }
        Ok(val)
    }
}

pub(super) fn positional_values(args: &[Value]) -> Vec<&Value> {
    args.iter()
        .filter(|v| !matches!(v.view(), ValueView::Pair(_, _)))
        .collect()
}

pub(super) fn positional_value(args: &[Value], index: usize) -> Option<&Value> {
    let mut count = 0;
    for arg in args {
        if !matches!(arg.view(), ValueView::Pair(_, _)) {
            if count == index {
                return Some(arg);
            }
            count += 1;
        }
    }
    None
}

pub(super) fn positional_string(args: &[Value], index: usize) -> String {
    positional_value(args, index)
        .map(|v| v.to_string_value())
        .unwrap_or_default()
}

pub(super) fn named_bool(args: &[Value], name: &str) -> bool {
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view()
            && key == name
        {
            return value.truthy();
        }
    }
    false
}

pub(super) fn named_value(args: &[Value], name: &str) -> Option<Value> {
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view()
            && key == name
        {
            return Some(value.deref_container());
        }
    }
    None
}

impl crate::runtime::io_state::IoState {
    pub(crate) fn pop_test_assertion_context(&mut self, pushed: bool) {
        if pushed {
            self.test_assertion_line_stack.pop();
        }
    }

    /// Current depth of `test_assertion_line_stack`, for panic-unwind
    /// recovery (`Interpreter::recover_call_frames_after_panic`). Pushed by
    /// `push_test_assertion_context`, popped by `pop_test_assertion_context`
    /// -- a stack separate from `call_frames`, so a panic caught mid-call
    /// leaves it holding every entry pushed since the boundary too. See
    /// `todo/deep/panic-unwind-leaks-side-channel-call-state.md`.
    pub(crate) fn test_assertion_line_stack_depth(&self) -> usize {
        self.test_assertion_line_stack.len()
    }

    /// Truncate `test_assertion_line_stack` back to `depth` (see
    /// [`Self::test_assertion_line_stack_depth`]).
    pub(crate) fn truncate_test_assertion_line_stack(&mut self, depth: usize) {
        self.test_assertion_line_stack
            .truncate(depth.min(self.test_assertion_line_stack.len()));
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    pub(crate) fn take_pending_call_arg_sources(&mut self) -> Option<Vec<Option<String>>> {
        self.call_arg_sources
            .take()
            .map(|shared| match std::sync::Arc::try_unwrap(shared) {
                Ok(sources) => sources.into_names(),
                Err(shared) => (**shared).clone(),
            })
    }

    /// [`Self::take_pending_call_arg_sources`] for a reader that only borrows
    /// the names: the shared list is handed over as it is, never copied.
    // Cost: O(1).
    pub(crate) fn take_pending_call_arg_sources_shared(
        &mut self,
    ) -> Option<std::sync::Arc<crate::opcode::ArgSourceNames>> {
        self.call_arg_sources.take()
    }

    /// Non-consuming peek at the pending call arg-source names, used by the
    /// method dispatch gate to decide whether a container argument shares the
    /// caller's container with a plain scalar `$` param (Slice 2d).
    /// A handle on the pending call's argument-source table: a reader that
    /// keeps calling `&mut self` methods while it reads a name borrows the
    /// name from the handle instead of copying it out.
    // Cost: O(1), one refcount bump.
    pub(crate) fn pending_call_arg_sources_handle(
        &self,
    ) -> Option<std::sync::Arc<crate::opcode::ArgSourceNames>> {
        self.call_arg_sources.clone()
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    pub(crate) fn set_pending_call_arg_sources(&mut self, sources: Option<Vec<Option<String>>>) {
        self.call_arg_sources = sources.map(crate::opcode::ArgSourceNames::shared);
    }

    /// [`Self::set_pending_call_arg_sources`] for a call site that keeps using
    /// the names itself: sharing one allocation instead of cloning the vector
    /// and every name in it.
    pub(crate) fn set_pending_call_arg_sources_shared(
        &mut self,
        sources: Option<std::sync::Arc<crate::opcode::ArgSourceNames>>,
    ) {
        self.call_arg_sources = sources;
    }

    /// Drop the pending call arg-source names without taking them: the shared
    /// list is released (a refcount decrement), where
    /// [`crate::runtime::dispatch_state::DispatchState::take_pending_call_arg_sources`] would copy it, every name
    /// included, whenever the call site's constant still shares it.
    // Cost: O(1).
    pub(crate) fn discard_pending_call_arg_sources(&mut self) {
        self.call_arg_sources = None;
    }

    pub(crate) fn pending_call_arg_sources(&self) -> Option<&Vec<Option<String>>> {
        self.call_arg_sources.as_deref().map(|sources| &**sources)
    }

    /// The shared container the caller's `index`-th positional argument names,
    /// when the pending call site passes a plain scalar variable that lives in
    /// a `ContainerRef` cell (a raw/aliased parameter, a captured lexical), so a
    /// native method that binds its argument can bind that container rather
    /// than a copy of its value.
    // Cost: O(1), one env probe.
    /// Whether positional argument `index` of the pending call was written as a
    /// plain scalar variable (`$x`), whose value then reached the callee out of
    /// that variable's Scalar.
    // Cost: O(1).
    pub(crate) fn arg_source_is_scalar_var(&self, index: usize) -> bool {
        self.pending_call_arg_sources()
            .and_then(|sources| sources.get(index))
            .and_then(Option::as_ref)
            .is_some_and(|name| !name.starts_with(['@', '%', '&']) && !name.contains('='))
    }

    /// A method wrapper (`&m.wrap(-> \SELF, |c { ... })`) is invoked with the
    /// invocant PREPENDED to the method's arguments, but the pending
    /// call-site arg-source names were recorded by the call opcode for the
    /// method's arguments only. Without a shift they are off by one against
    /// the wrapper's signature, and a sigilless/`is raw`/`is rw` parameter —
    /// which re-reads its value from the named source variable rather than
    /// from the argument slot — binds the wrong value: `$obj.m($x, 2)` bound
    /// the wrapper's `\SELF` to `$x` instead of `$obj` (OO::Monitors' lock
    /// wrapper then read `$!MONITR-lock` off a Bool).
    pub(crate) fn shift_arg_sources_for_wrap_invocant(&mut self) {
        if let Some(sources) = self.call_arg_sources.as_mut() {
            std::sync::Arc::make_mut(sources).insert(0, None);
        }
    }
}
