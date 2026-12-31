use super::*;

impl Interpreter {
    /// `CallMethodMut` dispatches that provably never look at the lexical
    /// environment, answered ahead of the general dispatch.
    ///
    /// Full method dispatch may capture the env into a closure or run an
    /// interpreter fallback that iterates it. Two dispatch shapes cannot reach
    /// any such consumer, and they are exactly the two a
    /// vendored `Test.rakumod` assertion makes (`$desc.Str`, `$output.say`):
    ///
    /// 1. **A pure native method on an immutable scalar receiver** (`Str`,
    ///    `Int`, `Num`, `Bool`) -- lifted into
    ///    [`Self::try_env_pure_scalar_native_dispatch`], which the plain
    ///    `CallMethod` opcode shares. Everything the general path would have
    ///    decided for such a receiver is decided identically there -- see that
    ///    function for the exclusions and for why no dedicated pre-probe branch
    ///    of either opcode is stolen.
    /// 2. **Text output to a native `IO::Handle`** (`print`/`put`/`say`/
    ///    `printf`/`print-nl` on an exact `IO::Handle` instance, no augmented
    ///    override). the `IO::Handle` row writes handle-table state
    ///    and renders its arguments; it neither captures nor iterates the
    ///    caller's env. A user subclass has a different class name and keeps
    ///    the full path (its `WRITE` override is what `try_user_io_handle_method`
    ///    routes to).
    ///
    /// Why this matters: the guard's flatten on a scoped env is a whole-scope
    /// map clone, and it also turns the enclosing routine's return merge and
    /// env drop from overlay-sized into scope-sized. Measured on the vendored
    /// `Test` assertion loop the guard and its consequences were ~7.5% of the
    /// per-assertion budget, with these two calls the only dispatches that
    /// paid it (vendor-real-test-module-flip (#7554), and the record of the
    /// wholesale relocation that did NOT pay in
    /// method-dispatch-flattens-the-env-on-every-call (#7563)).
    ///
    /// Returns `None` to continue with the general path unchanged.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn try_env_pure_mut_dispatch(
        &mut self,
        target: &Value,
        method: &str,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
        modifier: Option<&str>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if modifier.is_some() || quoted {
            return None;
        }
        if let Some(result) = self.try_env_pure_scalar_native_dispatch(
            "callmethodmut",
            target,
            method,
            method_sym,
            args,
            modifier,
            quoted,
        ) {
            return Some(result);
        }
        if let Some(result) =
            self.try_env_pure_type_object_defined(target, method, method_sym, args)
        {
            return Some(result);
        }
        if let ValueView::Instance { class_name, .. } = target.view()
            && class_name == crate::sym!("IO::Handle")
            && matches!(method, "print" | "put" | "say" | "printf" | "print-nl")
            && !self.has_user_method_sym("IO::Handle", method_sym)
            && self
                .builtin_method_wrap_chain("IO::Handle", method)
                .is_none()
        {
            // The row by shape, with the call's interned name: no interning
            // per call (`named_call_intern_budget`).
            let receiver = crate::builtins::method_table::Receiver::of(target)?;
            let id = crate::builtins::method_table::resolve(receiver, method_sym, args.len())?;
            if args.iter().any(Value::is_string_pair_value)
                || !crate::builtins::method_table::admits(id, args)
            {
                return None;
            }
            if let Err(error) = self.reify_text_args(target, args) {
                return Some(Err(error));
            }
            let result = crate::builtins::method_table::invoke_in(id, self, target, args)?;
            // Same bookkeeping as the general path's user-dispatch completion
            // this used to reach: the rendering may run user `gist` code, so
            // the dispatch is not assumed env-pure.
            self.dispatch.method_dispatch_pure = false;
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "user");
            return Some(result);
        }
        None
    }

    /// Case 3 of [`Self::try_env_pure_mut_dispatch`]: `.defined` on a type
    /// object -- an uninitialized typed variable or attribute
    /// (`has Str $.text; ... !$!text.defined`), the commonest shape a
    /// definedness test takes in OO code (#9494, Text::CSV's
    /// `CSV::Field.undefined`, once per parsed field).
    ///
    /// A type object is an immutable value, so the native answer cannot write
    /// anything back. The general path decides this receiver exactly so: it
    /// sets `skip_native` when the class (or, for a type object, an applicable
    /// candidate) declares its own `defined`, consults the lever-A augment
    /// gate, and otherwise lets `try_native_method` answer -- every other
    /// branch between its flatten guard and that probe is keyed on a method
    /// name other than `defined` or on a receiver kind other than `Package`.
    /// The `Nil` type object is left alone: the pre-dispatch Nil arm owns it.
    // Cost: O(1) on the memoized user-method probes.
    fn try_env_pure_type_object_defined(
        &mut self,
        target: &Value,
        method: &str,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Package(class_sym) = target.view() else {
            return None;
        };
        if method != "defined"
            || !args.is_empty()
            || target.is_nil()
            || class_sym == crate::sym!("Nil")
            || self.grammar_has_user_method_memo(class_sym, method_sym)
            || match self.package_has_applicable_user_method(target, method, args) {
                Ok(applies) => applies,
                Err(e) => return Some(Err(e)),
            }
            || self.native_lever_a_user_override_sym(target, method_sym)
        {
            return None;
        }
        let native_result = self.try_native_method(target, method_sym, args)?;
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
        Some(native_result)
    }

    /// Case 1 of [`Self::try_env_pure_mut_dispatch`], shared with the plain
    /// `CallMethod` opcode: **a pure native method on an immutable scalar
    /// receiver** (`Str`, `Int`, `Num`, `Bool`), answered ahead of either
    /// opcode's general dispatch.
    ///
    /// `try_native_method` is Rust over the value; an immutable receiver has no
    /// writeback, so none of the by-name or by-identity env scans the container
    /// mutators perform can be reached, and nothing between the guard and the
    /// native probe captures or iterates the env for such a receiver. Every
    /// decision the general path would have made for it is made identically
    /// here: the same `quoted`/modifier exclusions, the same junction-argument
    /// autothreading deferral, the same `native_lever_a_user_override` gate (an
    /// augmented `Str.uc` still wins), and the methods that own a dedicated
    /// branch on either path are left to it
    /// ([`crate::vm::vm_call_method_mut_prenative::dispatch_branches_before_native_probe`]). Both paths' remaining
    /// pre-probe branches are receiver-typed on values this arm never accepts
    /// (`Junction`, `LazyList`, `Failure`, `Package`, `Instance`, `Array`,
    /// `Regex`, `Proxy`), so none of them is stolen.
    ///
    /// `entry` is the dispatch-entry label the caller reports under
    /// (`"callmethod"` / `"callmethodmut"`).
    ///
    /// Returns `None` to continue with the general path unchanged.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn try_env_pure_scalar_native_dispatch(
        &mut self,
        entry: &str,
        target: &Value,
        method: &str,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
        modifier: Option<&str>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        // Tag-probed: `view()` of a lazy Match would materialize it.
        if modifier.is_some() || quoted || target.is_lazy_match_value() {
            return None;
        }
        if !is_pure_scalar_receiver(target) {
            return None;
        }
        if dispatch_branches_before_native_probe(method)
            || args.iter().any(Value::is_junction_value)
            || self.native_lever_a_user_override_sym(target, method_sym)
        {
            return None;
        }
        let native_result = self.try_native_method(target, method_sym, args)?;
        // Same bookkeeping as the general path's native completion: a
        // value-returning native on an immutable receiver is env-pure.
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome(entry, "native");
        Some(native_result)
    }

    /// `.elems` / `.end` on an `Array` or `Hash` value, and `.head` / `.tail`
    /// / `.list` without arguments on an `Array` value (the stack top),
    /// answered by the native method the general `CallMethodMut` /
    /// `CallMethod` path would reach for it. `.list` is the method an
    /// `@.attr` reading compiles to (`self.attr.list`): the full path probed
    /// a dozen receiver kinds before answering it (~13k instructions).
    ///
    /// Every branch between that opcode's top and its native probe is keyed on
    /// an argument, a modifier, a method name other than these four, or a
    /// receiver kind an `Array` is not -- except the lazy-list guard, which is
    /// why a lazy array (`my @a = 1..*`, whose count and end are not known) is
    /// left to it, and the shaped-array probe, which iterates a shaped array's
    /// leaves for `.head` / `.tail`. A user `^find_method` or an augmented
    /// `Array` method (lever A) also keeps the full path, as does a `.wrap`
    /// chain that can reach the receiver (#22385). The caller declines a call
    /// asked for a container (`my $x := @a.tail`, a `for` source), whose
    /// element container the full path hands out; otherwise none of these
    /// writes to its receiver, so the dispatch is env-pure.
    // Cost: O(1) to decide; the native method's own cost.
    pub(super) fn try_array_count_lane(
        &mut self,
        method: &str,
        method_sym: crate::symbol::Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        let list_view = method == "list";
        let end_read = list_view || matches!(method, "head" | "tail");
        if !(end_read || matches!(method, "elems" | "end")) {
            return None;
        }
        let target = self.stack.last()?;
        if target.is_seq_value() {
            return if end_read {
                None
            } else {
                self.list_view_count(method, method_sym)
            };
        }
        let plain_array = matches!(
            target.view(),
            ValueView::Array(_, kind) if !kind.is_lazy()
        );
        if end_read {
            if !plain_array || crate::runtime::utils::is_shaped_array(target) {
                return None;
            }
        } else if !plain_array && !matches!(target.view(), ValueView::Hash(_)) {
            return None;
        }
        // An `IterationBuffer` is one item to `.list` and `.end`
        // (`Interpreter::iteration_buffer_view_method`).
        if target.is_iteration_buffer_view() {
            return None;
        }
        // A wrapped built-in `elems` runs its wrapper on the full path (#22385).
        if self.types.wrap_chains_may_reach(target) {
            return None;
        }
        let target = target.clone();
        if self.native_lever_a_user_override_sym(&target, method_sym) {
            return None;
        }
        let native_result = if list_view {
            crate::builtins::method_table::positional_list(&target, &[])?
        } else {
            self.try_native_method(&target, method_sym, &[])?
        };
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "native");
        Some(native_result)
    }

    /// [`Self::try_array_count_lane`]'s `.elems` / `.end` on a List that still
    /// reads its elements from a Seq's core (`@a.map(...).List`): pull what is
    /// left, as the full path does (`consume_seq_for_call`), and run the
    /// native row. That path cost ~18k instructions per call, the receiver
    /// probes in between knowing only a stored List (#23156).
    // Cost: O(1) to decline or once the elements are read; else their pull.
    #[inline(never)]
    fn list_view_count(
        &mut self,
        method: &str,
        method_sym: crate::symbol::Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::value::SeqView;
        let target = self.stack.last()?;
        let ValueView::Seq(body) = target.view() else {
            return None;
        };
        if !matches!(body.view(), SeqView::List | SeqView::ItemList)
            || body.is_lazy()
            || self.types.wrap_chains_may_reach(target)
        {
            return None;
        }
        let target = target.clone();
        if self.native_lever_a_user_override_sym(&target, method_sym) {
            return None;
        }
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        let target = match self.consume_seq_for_call(target, method, &mut [], false) {
            Ok(target) => target,
            Err(e) => return Some(Err(e)),
        };
        let answer = self.try_native_method(&target, method_sym, &[])?;
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "list-view-count");
        Some(answer)
    }

    /// `Type.HOW` / `Type.WHAT` (unquoted, no arguments) on a type object or an
    /// instance. Rakudo compiles these two as macros, so no user method can
    /// stand between the call and the reflection answer; the general path
    /// reached the same `dispatch_how` / `dispatch_what` only after a native
    /// probe that misses and a dozen receiver gates (~38k instructions per
    /// call, `Red::Column.new` runs it nine times per construction).
    // Cost: O(1) to decide; `dispatch_how` / `dispatch_what`'s own cost.
    pub(super) fn try_mop_reflection_lane(
        &mut self,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "HOW" | "WHAT")
            || self.types.registry().method_name_ever_wrapped(method)
        {
            return None;
        }
        let target = self.stack.last()?;
        if !matches!(
            target.view(),
            ValueView::Package(_) | ValueView::Instance { .. }
        ) || self.types.find_method_for(target)
        {
            return None;
        }
        let target = target.clone();
        Some(if method == "HOW" {
            self.dispatch_how(&target, &[])
        } else {
            self.dispatch_what(&target, Vec::new())
        })
    }

    /// `$obj.^name` / `Type.^name` (unquoted, no arguments) on a plain
    /// built-in value or built-in type object, or on an instance or type
    /// object of an ordinary user class: the metaobject is the default
    /// `ClassHOW` (no EXPORTHOW / `new_type` metaclass in `class_how_values`)
    /// and no class on the MRO declares a `method ^name`, so the answer is
    /// `dispatch_caret_name`'s, which the general path reached only after the
    /// full probe chain (`shapeless_row` scans, `introspectable_name_listed`,
    /// ~60k instructions per call). Red's `Red::AST.WHICH` runs `self.^name`
    /// on every hash key and optimizer comparison (#17552).
    // Cost: O(1) amortized to decide (two hash probes, one memoized MRO
    // probe); `dispatch_caret_name`'s own O(1) for a hit.
    pub(super) fn try_caret_name_lane(
        &mut self,
        code: &CompiledCode,
        method: &str,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "name"
            || arity != 0
            || quoted
            || arg_sources_idx.is_some()
            || modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx))
                != Some("^")
        {
            return None;
        }
        let target = self.stack.last()?.clone();
        if !self.can_answer_builtin_caret_name(&target) {
            return None;
        }
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.stack.pop();
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "caret-name");
        Some(self.answer_builtin_caret_name(&target))
    }

    /// Whether a bare, zero-argument caret-name call can ask for the built-in
    /// reflection result directly. Shared by the opcode and internal calls.
    // Cost: O(1) amortized, plus a cold method or class lookup.
    pub(super) fn can_answer_builtin_caret_name(&mut self, target: &Value) -> bool {
        if self.accessor_ref().get() || self.types.registry().method_name_ever_wrapped("name") {
            return false;
        }
        // A plain built-in value names its type, which only `.^set_name` (the
        // interpreter's type state, read by `dispatch_caret_name`) renames
        // (#20195). An object, a mixin, a junction, a code object or a
        // container keeps the general entry.
        if !target.is_lazy_match_value() && caret_name_is_plain_value(target) {
            return true;
        }
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return false,
        };
        {
            let registry = self.types.registry();
            if registry.classes.contains_key(class.as_str()) {
                if registry.class_has_custom_how(class.as_str()) {
                    return false;
                }
            } else if !(matches!(target.view(), ValueView::Package(_))
                && Self::is_builtin_type(class.as_str()))
            {
                // A built-in type object (`42.WHAT`, `@a.of`) is named like
                // its values; any other unregistered package (a role, a
                // subset, an enum, a parameterization) keeps the general
                // entry.
                return false;
            }
        }
        !Self::is_metamodel_how(&class)
            && !self.is_metamodel_how_class(class.as_str())
            && !self.has_user_method_of(class, crate::sym!("^name"))
    }

    /// Answer a receiver admitted by `can_answer_builtin_caret_name`.
    // Cost: O(1) plus `dispatch_caret_name`'s.
    pub(super) fn answer_builtin_caret_name(
        &mut self,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        // A raw VM collection (`nqp::list_i`, an `IterationBuffer` view) names
        // its `BOOT*` type, as the general entry asks first.
        if let Some(answer) = crate::runtime::boot_collection::vm_collection_method(target, "^name")
        {
            return answer;
        }
        self.dispatch_caret_name(target)
    }

    /// `$obj.^m` / `Type.^m` (unquoted, no arguments) on a class whose
    /// metaobject is a user metaclass instance (`class_how_values`: an
    /// EXPORTHOW declarator such as Red's `model`, or `new_type`) that
    /// declares `m` itself. `.^m` is `$obj.HOW.m($obj)`, so the HOW's own
    /// compiled method is run directly with the receiver as its argument;
    /// the general path reached the same method only after the whole probe
    /// chain (~23k instructions per call; Red's `$model.^as`).
    // Cost: O(1) amortized to decide (hash probes and memoized MRO probes);
    // the HOW method's own cost for a hit.
    pub(super) fn try_custom_how_caret_lane(
        &mut self,
        code: &CompiledCode,
        method: &str,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0
            || quoted
            || arg_sources_idx.is_some()
            || self.accessor_ref().get()
            || modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx))
                != Some("^")
            || self.types.registry().method_name_ever_wrapped(method)
        {
            return None;
        }
        let target = self.stack.last()?.clone();
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return None,
        };
        let how = self
            .types
            .registry()
            .class_how_values
            .get(class.as_str())
            .cloned()?;
        let how_class = match how.view() {
            ValueView::Instance { class_name, .. } => class_name,
            _ => return None,
        };
        let method_sym = crate::symbol::Symbol::intern(method);
        let caret_sym = crate::symbol::Symbol::intern(&format!("^{method}"));
        if !self
            .types
            .registry()
            .classes
            .contains_key(how_class.as_str())
            || self.has_user_method_sym(class.as_str(), caret_sym)
            || !self.has_user_method_sym(how_class.as_str(), method_sym)
        {
            return None;
        }
        let result = self.try_dispatch_compiled_method_direct_as(
            how_class,
            &how,
            method,
            std::slice::from_ref(&target),
        )?;
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.stack.pop();
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "custom-how-caret");
        Some(result)
    }
}

/// Whether `target` is an immutable core scalar -- a `Str`, `Int`, `Num`,
/// `Bool` or `Rat` value, not an instance of a subclass -- so a
/// no-argument native method on it neither writes back to the variable
/// that held it nor depends on how it was reached. The receivers
/// [`crate::runtime::Interpreter::try_env_pure_scalar_native_dispatch`] answers.
// Cost: O(1).
pub(crate) fn is_pure_scalar_receiver(target: &Value) -> bool {
    !target.is_lazy_match_value()
        && matches!(
            target.view(),
            ValueView::Str(_)
                | ValueView::Int(_)
                | ValueView::Num(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
        )
}

/// Method names either `CallMethod` or `CallMethodMut` gives a dedicated
/// branch ahead of its general native probe that
/// can apply to a plain scalar receiver: the undeclared-type `.new` check on
/// a `Str`, `subst-mutate`, the `hyper`/`race` configuration form, the
/// xxx-KEY / BIND-POS / `add`/`remove` mutators (their `Nil`/type-object
/// arms), the `push`-family autovivification, `tree` (which first reads an
/// element that is a Seq nothing has read yet), `VAR` (which
/// `exec_call_method_op_impl` hard-codes into its `skip_native` seed), and
/// the Lock/Match/WHO arms (receiver-typed, listed for completeness). A call
/// to any of them keeps the full dispatch path so that branch still sees it.
///
/// The list is shared by both opcodes rather than split per opcode: it only
/// ever makes the gate MORE conservative, and a name that has a dedicated
/// branch on one path is not worth gating on the other.
pub(crate) fn dispatch_branches_before_native_probe(method: &str) -> bool {
    matches!(
        method,
        "new"
            | "VAR"
            | "WHO"
            | "protect"
            | "protect-or-queue-on-recursion"
            | "with-lock-hidden-from-recursion-check"
            | "make"
            | "subst-mutate"
            | "hyper"
            | "race"
            | "AT-KEY"
            | "ASSIGN-KEY"
            | "DELETE-KEY"
            | "BIND-KEY"
            | "BIND-POS"
            | "add"
            | "remove"
            | "push"
            | "unshift"
            | "append"
            | "prepend"
            | "tree"
    )
}

/// Whether `target` is a built-in value whose `.^name` nothing but its
/// type decides.
// Cost: O(1), one tag decode.
fn caret_name_is_plain_value(target: &Value) -> bool {
    matches!(
        target.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
            | ValueView::Array(..)
            | ValueView::Hash(..)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Seq(..)
            | ValueView::Slip(..)
            | ValueView::Version { .. }
    )
}
