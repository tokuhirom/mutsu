//! ADR-0067's argument producer for a callee with **no compile-time name**.
//!
//! `sub g($y is rw) { $y = 9 }; g($c.v)` was closed by the
//! returned-container-consumers slice, whose gate
//! (`OpCode::MarkRwArgRefContext`) keys on the callee's *name*. Two spellings
//! have no usable name, and both died with "expects a writable container"
//! where raku writes `9`:
//!
//! ```raku
//! class Sink { method take($y is rw) { $y = 9 } }
//! Sink.new.take($c.v);            # the invocant's class is not known at compile time
//! my $r = &g; $r($c.v);           # the callee is a runtime value
//! ```
//!
//! The ticket that recorded them proposed either a program-wide "any user
//! method declares a container-binding parameter" flag or a name-keyed method
//! index. Measured with `--dump-bytecode`, **neither is necessary**: every one
//! of these spellings pushes its callee *before* its arguments —
//!
//! ```text
//! $s.take($c.v)      GetBareWord/GetLocal(<$s>); CallMethodMut{"new"};   <- the invocant
//!                    GetLocal(<$c>); <marker>; CallMethodMut{"v"}; CallMethod{"take"}
//! $r($c.v)           GetLocal(<$r>);                                     <- the code object
//!                    GetLocal(<$c>); <marker>; CallMethodMut{"v"}; CallOnValue
//! ```
//!
//! — so at the instant the marker runs the real callee is already on the stack,
//! one slot below the argument being compiled plus one for each earlier
//! argument (each leaves exactly one value, named ones included; that count is
//! `RwArgCalleeMark::stack_offset`, which is why it is tracked separately from
//! the *signature* index `positional`, the one a named argument does not
//! consume). The gate therefore asks the **actual** callee's signature instead
//! of over-approximating over every routine that shares a name, which is both
//! exact and, for the code-value case, free: a `SubData` carries its own
//! `param_defs`.
//!
//! One pre-filter is still needed, and only for the method half: resolving a
//! method costs an MRO walk, so `Registry::container_binding_method_names`
//! (add-only, filled by the same writer that raises slice 3a's raw-invocant
//! flag) short-circuits it for every method name no such declaration uses. That
//! set is used as a *filter*, never as the answer.

use super::*;
use crate::opcode::{RwArgCallee, RwArgCalleeMark};
use crate::runtime::rw_arg_container::routine_binds_container_at;

impl Interpreter {
    /// The gate behind [`OpCode::MarkRwArgRefContextCallee`]: does the callee
    /// this marker points at bind its `positional`-th positional argument to
    /// the caller's container?
    pub(super) fn rw_arg_callee_binds_container(
        &mut self,
        code: &CompiledCode,
        mark: &RwArgCalleeMark,
    ) -> bool {
        let positional = mark.positional as usize;
        // The signature index alone, for the built-in callees below.
        let index = crate::runtime::rw_arg_container::split_positional(positional).0;
        let stack_offset = mark.stack_offset as usize;
        match &mark.callee {
            RwArgCallee::Method { name_idx } => {
                // `BIND-POS($i, $elem)` / `BIND-KEY($k, $elem)` bind their
                // second argument itself (rakudo's `\bindval` is raw): the
                // built-in storage methods keep the caller's element container,
                // whatever the invocant's class declares.
                if index == 1
                    && matches!(
                        crate::vm::vm_value_helpers::const_str(code, *name_idx),
                        "BIND-POS" | "BIND-KEY"
                    )
                {
                    return true;
                }
                // `Range.int-bounds($from is rw, $to is rw)` (a native row,
                // `range_int_bounds_rw`) writes both bounds into the caller's
                // containers: an element argument (`@arr[0]`) must arrive as
                // its container, not its value (#20855).
                if index <= 1
                    && crate::vm::vm_value_helpers::const_str(code, *name_idx) == "int-bounds"
                    && self
                        .rw_arg_callee_stack_value(stack_offset)
                        .is_some_and(|invocant| {
                            matches!(
                                invocant.deref_container().view(),
                                ValueView::Range(..)
                                    | ValueView::RangeExcl(..)
                                    | ValueView::RangeExclStart(..)
                                    | ValueView::RangeExclBoth(..)
                                    | ValueView::GenericRange { .. }
                            )
                        })
                {
                    return true;
                }
                // `Pair.new($key, @a[0])` keeps the element's container as its
                // value (rakudo's `\value` is raw).
                if index == 1
                    && code.const_sym(*name_idx) == crate::symbol::wk::new_method()
                    && self
                        .rw_arg_callee_stack_value(stack_offset)
                        .is_some_and(|invocant| {
                            invocant.package_symbol() == Some(crate::sym!("Pair"))
                        })
                    && !self.has_user_method_sym("Pair", crate::symbol::wk::new_method())
                {
                    return true;
                }
                // `Attribute.set_value($obj, @a[0])` binds the element's
                // container (rakudo's `Mu \value` is raw).
                if index == 1
                    && self.set_value_binds_container(code.const_sym(*name_idx), stack_offset)
                {
                    return true;
                }
                // The MRO walk below is the only expensive branch, and a
                // container-binding method parameter is rare; skip it whole
                // when no program-wide declaration could satisfy it. The filter
                // is asked BEFORE the stack read and the method-name allocation
                // for the reason slice 3a measured: most of that gate's cost was
                // the argument extraction, not the resolve.
                if !self
                    .types
                    .registry()
                    .container_binding_method_names
                    .contains(&code.const_sym(*name_idx))
                {
                    // ...but a spurious `false` would silently switch the
                    // feature off, so a debug build re-derives the slow answer
                    // and fails the `t/` suite if a future registration path
                    // ever bypasses `Registry::note_container_binding_methods`.
                    #[cfg(debug_assertions)]
                    if let Some(invocant) = self.rw_arg_callee_stack_value(stack_offset) {
                        let method = code.const_sym(*name_idx);
                        debug_assert!(
                            !self.method_binds_container_at(&invocant, method, positional),
                            "container_binding_method_names lacks {method:?}, which \
                             binds positional {positional} to a container -- \
                             a writer bypassed note_container_binding_methods"
                        );
                    }
                    return false;
                }
                let Some(invocant) = self.rw_arg_callee_stack_value(stack_offset) else {
                    return false;
                };
                // The interned name from the chunk's constant table: no
                // per-call copy or re-intern of the method name (#22593).
                self.method_binds_container_at(&invocant, code.const_sym(*name_idx), positional)
            }
            RwArgCallee::Code => {
                let Some(callee) = self.rw_arg_callee_stack_value(stack_offset) else {
                    return false;
                };
                self.code_value_takes_container_at(&callee, positional)
            }
            RwArgCallee::HyperMethod { name_idx } => {
                self.method_name_takes_containers(code.const_sym(*name_idx))
            }
            RwArgCallee::HyperDynamicMethod => {
                let Some(method) = self.rw_arg_callee_stack_value(stack_offset) else {
                    return false;
                };
                let method = method.into_deref();
                if let ValueView::Str(name) = method.view() {
                    return self.method_name_takes_containers(Symbol::intern(&name));
                }
                self.code_value_takes_container_at(&method, method_code_positional(positional))
            }
            RwArgCallee::DynamicMethod => {
                let Some(method) = self.rw_arg_callee_stack_value(stack_offset) else {
                    return false;
                };
                let method = method.into_deref();
                if let ValueView::Str(name) = method.view() {
                    let name = Symbol::intern(&name);
                    if index == 1 && self.set_value_binds_container(name, stack_offset + 1) {
                        return true;
                    }
                    return self
                        .rw_arg_callee_stack_value(stack_offset + 1)
                        .is_some_and(|on| self.method_binds_container_at(&on, name, positional));
                }
                self.code_value_takes_container_at(&method, method_code_positional(positional))
            }
            RwArgCallee::CodeVar {
                name_idx,
                upvalue,
                local_slot,
            } => {
                // The binding the call will read (`exec_call_on_code_var_op`).
                if let Some(callee) =
                    self.rw_arg_code_var_binding(code, *name_idx, *upvalue, *local_slot)
                {
                    return self.code_value_takes_container_at(&callee, positional);
                }
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                let callee = self.resolve_rw_arg_code_var(code, &name);
                // A `&g(...)` whose code variable resolves to a real code
                // object is answered exactly, like the `Code` arm. When it does
                // not (a routine declared after its use site, which is why the
                // named gate resolves at run time too), fall back to the
                // by-name registry question `MarkRwArgRefContext` asks.
                match callee {
                    Some(callee)
                        if runs_method_object(&callee)
                            || matches!(
                                callee.view(),
                                ValueView::Sub(_) | ValueView::Routine { .. }
                            ) =>
                    {
                        self.code_value_takes_container_at(&callee, positional)
                    }
                    _ => self.named_routine_binds_container_at(&name, positional),
                }
            }
            RwArgCallee::Named { name_idx } => {
                // The mirror image of the `CodeVar` arm's order: a named call
                // is overwhelmingly a registered routine, so the registry is
                // asked first and the code-variable resolution (an env walk)
                // is paid only for a name no routine is registered under —
                // `my &g = sub ($x is rw) { ... }; g(@a[0])`.
                let name = crate::vm::vm_value_helpers::const_str(code, *name_idx);
                let name_sym = code.const_sym(*name_idx);
                // The increment operators' core candidates take their operand
                // `is rw`: a call of one (a user candidate made `$x++` a
                // call) hands an element over as its location, which the
                // native increment writes when it takes the call.
                if crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(name)
                    .is_some()
                {
                    return index == 0;
                }
                // A frame-lexical routine (ADR-0113) is in no registry, so
                // both questions below miss it, and the code-variable
                // resolution then walked every registered routine's key on
                // every call (Digest::RIPEMD's `rotl($A[2], 10)`, #11686).
                // The call handler dispatches such a site to the chunk's own
                // routine first; ask that routine's signature, as it does.
                if let Some(def) = self.frame_lexical_call_def(code, *name_idx) {
                    return routine_binds_container_at(def, positional);
                }
                if let Some(answer) =
                    self.registered_routine_binds_container_at_sym(name, name_sym, positional)
                {
                    return answer;
                }
                if self.names_setting_routine(name, name_sym) {
                    return name == "pair" && index == 1
                        || crate::vm::vm_zip_rows::reads_columns(name);
                }
                let name = name.to_string();
                match self.resolve_rw_arg_code_var(code, &name) {
                    Some(callee) if matches!(callee.view(), ValueView::Sub(_)) => {
                        self.code_value_takes_container_at(&callee, positional)
                    }
                    // The core `pair($key, \value)` keeps the container.
                    _ if name == "pair" => index == 1,
                    // The rows of `zip(@a[0], 5)` hold the element's container.
                    _ if crate::vm::vm_zip_rows::reads_columns(&name) => true,
                    Some(callee) => self.code_value_takes_container_at(&callee, positional),
                    None => false,
                }
            }
        }
    }

    /// [`Self::rw_arg_callee_takes_container`] for `mark`'s own argument, a
    /// call without arguments whose container a `*@x` may show too
    /// ([`crate::opcode::RWARG_ACCESSOR`]).
    // Cost: as `rw_arg_callee_binds_container`.
    pub(super) fn rw_arg_callee_takes_accessor(
        &mut self,
        code: &CompiledCode,
        mark: &RwArgCalleeMark,
    ) -> bool {
        let accessor = RwArgCalleeMark {
            positional: crate::runtime::rw_arg_container::accessor_positional(mark.positional),
            stack_offset: mark.stack_offset,
            callee: mark.callee.clone(),
        };
        self.rw_arg_callee_takes_container(code, &accessor)
    }

    /// [`OpCode::IndexArgRef`]'s gate: the same question one stack slot deeper,
    /// plus the topic rule an explicit signature cannot express.
    ///
    /// The subscript's own target and index are still on the stack when this
    /// runs, so the callee sits one slot below where the accessor marker finds
    /// it. And a bare block declares no parameter at all yet still binds its
    /// implicit `$_` RAW to its argument (`my $b = { $_ = 9 }; $b(@a[0])` writes
    /// `@a`), which is why the signature question alone is not enough.
    pub(super) fn index_arg_callee_binds_container(
        &mut self,
        code: &CompiledCode,
        mark: &crate::opcode::IndexArgRefMark,
    ) -> bool {
        let deeper = crate::opcode::RwArgCalleeMark {
            positional: mark.mark.positional,
            stack_offset: mark.mark.stack_offset + 1,
            callee: mark.mark.callee.clone(),
        };
        self.rw_arg_callee_takes_container(code, &deeper)
    }

    /// [`Self::index_arg_callee_binds_container`] for a slice argument
    /// (`f(@a[1..*])`) of a callee that does not bind it raw: whether its
    /// parameter there writes the elements.
    // Cost: as `rw_arg_callee_binds_container`.
    pub(super) fn index_arg_callee_writes_elements(
        &mut self,
        code: &CompiledCode,
        mark: &crate::opcode::IndexArgRefMark,
    ) -> bool {
        if mark.mark.positional >= crate::opcode::RWARG_SLICE {
            return false;
        }
        let deeper = crate::opcode::RwArgCalleeMark {
            positional: mark.mark.positional + crate::opcode::RWARG_SLICE,
            stack_offset: mark.mark.stack_offset + 1,
            callee: mark.mark.callee.clone(),
        };
        self.rw_arg_callee_binds_container(code, &deeper)
    }

    /// Whether `mark`'s callee binds the argument, by its signature or as the
    /// topic of a bare block, to the caller's container.
    // Cost: as `rw_arg_callee_binds_container`.
    pub(super) fn rw_arg_callee_takes_container(
        &mut self,
        code: &CompiledCode,
        mark: &RwArgCalleeMark,
    ) -> bool {
        if self.rw_arg_callee_binds_container(code, mark) {
            return true;
        }
        if crate::runtime::rw_arg_container::split_positional(mark.positional as usize).0 != 0 {
            return false;
        }
        let callee = match &mark.callee {
            crate::opcode::RwArgCallee::Code => {
                self.rw_arg_callee_stack_value(mark.stack_offset as usize)
            }
            crate::opcode::RwArgCallee::CodeVar {
                name_idx,
                upvalue,
                local_slot,
            } => self
                .rw_arg_code_var_binding(code, *name_idx, *upvalue, *local_slot)
                .or_else(|| {
                    let name = crate::vm::vm_value_helpers::const_str(code, *name_idx).to_string();
                    self.resolve_rw_arg_code_var(code, &name)
                }),
            // A method never binds an argument to the topic, and neither does
            // a named routine (a bare block has no name to call it by).
            crate::opcode::RwArgCallee::Method { .. }
            | crate::opcode::RwArgCallee::DynamicMethod
            | crate::opcode::RwArgCallee::HyperMethod { .. }
            | crate::opcode::RwArgCallee::HyperDynamicMethod
            | crate::opcode::RwArgCallee::Named { .. } => None,
        };
        callee.is_some_and(|c| code_value_binds_topic_raw(&c))
    }

    /// Whether a call of `method` on the value `stack_offset` names is the
    /// built-in `Attribute.set_value`, which binds its second argument.
    // Cost: O(1) for another method name; O(m + r) for `set_value`, m =
    // receiver MRO, r = mixed-in roles.
    fn set_value_binds_container(&mut self, method: Symbol, stack_offset: usize) -> bool {
        method == crate::sym!("set_value")
            && self
                .rw_arg_callee_stack_value(stack_offset)
                .is_some_and(|on| self.attribute_meta_row_will_handle(&on.into_deref(), method))
    }

    /// The callee's stack slot for a marker whose argument sits `stack_offset`
    /// values above it. `None` rather than a panic when the stack is shorter
    /// than the layout implies — a producer that cannot find its callee must
    /// decline, never abort a program that is otherwise correct.
    pub(super) fn rw_arg_callee_stack_value(&self, stack_offset: usize) -> Option<Value> {
        let depth = stack_offset + 2;
        self.stack
            .len()
            .checked_sub(depth)
            .and_then(|idx| self.stack.get(idx))
            .cloned()
    }

    /// Whether any candidate reachable from `invocant`'s MRO under `method`
    /// binds its `positional`-th positional parameter to the caller's
    /// container.
    ///
    /// Deliberately a *candidate-set* question rather than `resolve_method`:
    /// the call's arguments are still being evaluated when this runs, so a
    /// typed `multi` candidate could not be selected yet. Over-approximating
    /// within the receiver's own MRO is the safe direction (the consumer is
    /// narrow — see this module's header).
    pub(super) fn method_binds_container_at(
        &mut self,
        invocant: &Value,
        name: Symbol,
        positional: usize,
    ) -> bool {
        let invocant = invocant.deref_container();
        let class_name = crate::runtime::raw_invocant::raw_invocant_class_name(&invocant);
        let mro = self.types.class_mro(&class_name);
        let registry = self.types.registry();
        mro.iter()
            .any(|owner| registry.any_method_binds_container_at(*owner, name, positional))
    }

    /// The code object the `&name(...)` site's own binding holds: its upvalue,
    /// its `&name` slot, or `self`'s attribute for `&!name(...)`. `None` for a
    /// site with none of them, and for a binding that is unset or holds no
    /// plain code object; the name answers then.
    // Cost: O(1).
    fn rw_arg_code_var_binding(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        upvalue: Option<u32>,
        local_slot: Option<u32>,
    ) -> Option<Value> {
        let callee = match (upvalue, local_slot) {
            (Some(index), _) => self.code_var_upvalue(code, index, name_idx)?,
            (None, Some(slot)) => self.locals.get(slot as usize)?.clone().into_deref(),
            (None, None) => self.own_code_attribute(code, name_idx)?.into_deref(),
        };
        matches!(callee.view(), ValueView::Sub(_)).then_some(callee)
    }

    /// The code a `&!name(...)` site calls: `self`'s private attribute, read
    /// from its own storage slot so a same-named `$!name` cannot answer for it
    /// (#17272). `None` for any other name, and for an attribute not set.
    // Cost: O(1), one attribute-cell read.
    pub(super) fn own_code_attribute(&self, code: &CompiledCode, name_idx: u32) -> Option<Value> {
        let attr = crate::vm::vm_value_helpers::const_str(code, name_idx).strip_prefix('!')?;
        if attr.is_empty() || crate::qualified::is_qualified_str(attr) {
            return None;
        }
        self.read_attr_cell_by_key(
            self.attr_access_self(code),
            None,
            Symbol::intern(attr),
            true,
            '&',
        )
        .filter(|callable| !callable.is_nil())
    }

    /// Resolve `&name` the way `exec_call_on_code_var_op` does: the env first,
    /// then this frame's own `&`-sigil local slot (which is how a `&`-sigil
    /// named parameter binds). `&!attr` is not asked here:
    /// [`Self::rw_arg_code_var_binding`] has read it already.
    fn resolve_rw_arg_code_var(&mut self, code: &CompiledCode, name: &str) -> Option<Value> {
        let target = loan_env!(self, resolve_code_var(name));
        if !target.is_nil() {
            return Some(target);
        }
        let slot = self.find_local_slot(code, &format!("&{name}"))?;
        self.locals.get(slot).filter(|v| !v.is_nil()).cloned()
    }

    /// `$m($n)` where `$m` is a method or a method object: replace each
    /// argument that a raw or rw parameter of the method (its invocant counts,
    /// as argument 0) takes from a variable by that variable's container.
    /// A method object runs with its invocant split off the arguments, where
    /// source names by position would be off by one, so those are dropped.
    // Cost: O(1) for any other callee; else O(a * p),
    // a = arguments, p = the method's parameters, plus one cell capture per such argument.
    pub(super) fn pass_containers_to_method_value(
        &mut self,
        code: &CompiledCode,
        callee: &Value,
        args: &mut [Value],
        arg_sources: &mut Option<Vec<Option<String>>>,
    ) {
        let sources = match callee.view() {
            ValueView::Sub(data)
                if data
                    .param_defs
                    .first()
                    .is_some_and(crate::runtime::raw_invocant::param_is_raw_invocant) =>
            {
                arg_sources.clone()
            }
            _ if runs_method_object(callee) => arg_sources.take(),
            _ => return,
        };
        let Some(sources) = sources else {
            return;
        };
        for (i, (arg, source)) in args.iter_mut().zip(sources).enumerate() {
            let Some(name) = source else {
                continue;
            };
            if arg.is_container_ref()
                || name.starts_with(['@', '%', '&'])
                || self.name_is_readonly_binding_for(&name, None)
                || !(self.code_value_takes_container_at(callee, i)
                    // A multi method's object: its candidates decide.
                    || i == 0 && self.types.found_method_raw_invocant_name(callee).is_some())
            {
                continue;
            }
            let slot = self
                .dispatch
                .call_arg_source_slots
                .get(&Symbol::intern(&name))
                .copied();
            if let Some(cell) = self.capture_lvalue_invocant_cell(code, &name, arg.clone(), slot) {
                *arg = cell;
            }
        }
    }

    /// [`Self::pass_containers_to_method_value`] for a call `&m($n)`, whose
    /// argument sources are shared with the call site: only a method object
    /// takes them over.
    // Cost: as `pass_containers_to_method_value`.
    pub(super) fn pass_containers_to_method_object(
        &mut self,
        code: &CompiledCode,
        callee: &Value,
        args: &mut [Value],
        arg_sources: &mut Option<std::sync::Arc<crate::opcode::ArgSourceNames>>,
    ) {
        if arg_sources.is_some() && runs_method_object(callee) {
            let sources = arg_sources.take();
            // The native arguments stay told: the candidates are picked by them.
            *arg_sources = sources
                .as_deref()
                .filter(|sources| !sources.natives().is_empty())
                .map(|sources| {
                    std::sync::Arc::new(crate::opcode::ArgSourceNames::with_natives(
                        Vec::new(),
                        sources.natives().to_vec(),
                    ))
                });
            let mut names = sources.map(|sources| (**sources).clone());
            self.pass_containers_to_method_value(code, callee, args, &mut names);
        }
    }

    /// [`code_value_binds_container_at`], also for a routine primed by
    /// `.assuming`, whose primers take the first places of the signature it
    /// calls, and for the object of a multi method, whose candidates decide.
    // Cost: as `code_value_binds_container_at`, plus O(p), p = primers; for a
    // name to dispatch by, O(c * p), c = its candidates.
    pub(super) fn code_value_takes_container_at(
        &mut self,
        callee: &Value,
        positional: usize,
    ) -> bool {
        if let ValueView::Sub(data) = callee.view()
            && !(data.assumed_positional.is_empty() && data.assumed_named.is_empty())
        {
            let positional = crate::runtime::assumed_args::place_after_primers(&data, positional);
            if let Some(object) = primed_method_object(&data) {
                return self.code_value_takes_container_at(&object, positional);
            }
            if let Some(ValueView::Str(name)) = data
                .env
                .get_sym(crate::sym!("__mutsu_routine_name"))
                .map(Value::view)
            {
                return self.named_routine_binds_container_at(&name, positional);
            }
            return sub_binds_container_at(&data, positional);
        }
        if code_value_binds_container_at(callee, positional) {
            return true;
        }
        let ValueView::Instance { attributes, .. } = callee.view() else {
            return false;
        };
        let attributes = attributes.as_map();
        let name_of = |key| match attributes.get(key).map(Value::view) {
            Some(ValueView::Str(name)) => Some(Symbol::intern(&name)),
            _ => None,
        };
        if !matches!(
            attributes
                .get(crate::sym!("is_dispatcher"))
                .map(Value::view),
            Some(ValueView::Bool(true))
        ) {
            drop(attributes);
            // `$object(...)` calls its `CALL-ME`.
            return self.method_binds_container_at(callee, crate::sym!("CALL-ME"), positional);
        }
        let (Some(owner), Some(method)) = (
            name_of(crate::sym!("__mutsu_lookup_class")),
            name_of(crate::sym!("__mutsu_lookup_method")),
        ) else {
            return false;
        };
        drop(attributes);
        // The invocant is argument 0 of the object's own call.
        let (index, _) = crate::runtime::rw_arg_container::split_positional(positional);
        index != 0
            && self.method_binds_container_at(
                &Value::package(owner),
                method,
                if index >= crate::opcode::RWARG_NAMED as usize {
                    positional
                } else {
                    positional - 1
                },
            )
    }
}

/// The method object that a routine primed by `.assuming` calls.
// Cost: O(1).
fn primed_method_object(data: &crate::value::SubData) -> Option<Value> {
    if data.assumed_positional.is_empty() && data.assumed_named.is_empty() {
        return None;
    }
    data.env
        .get_sym(crate::symbol::wk::assuming_callee_marker())
        .cloned()
}

/// Whether calling `callee` runs a method object, which takes its invocant as
/// argument 0.
// Cost: O(1).
fn runs_method_object(callee: &Value) -> bool {
    match callee.view() {
        ValueView::Instance { class_name, .. } => {
            crate::sym_in!(class_name, "Method" | "Submethod")
        }
        ValueView::Sub(data) => {
            primed_method_object(&data).is_some_and(|object| runs_method_object(&object))
        }
        _ => false,
    }
}

/// Whether a code value is a bare block whose implicit `$_` binds its sole
/// argument RAW — the topic half of the container question.
///
/// Mirrors the branch that actually performs that binding in
/// `call_compiled_closure_in_unit`: a bare block with no positional
/// parameter of its own, whose body does not read `@_` instead of `$_`.
fn code_value_binds_topic_raw(callee: &Value) -> bool {
    let callee = callee.deref_container();
    let ValueView::Sub(data) = callee.view() else {
        return false;
    };
    data.is_bare_block
        && data.param_defs.is_empty()
        && !data.params.iter().any(|p| p != "_" && !p.starts_with(':'))
        && !crate::method_signature_shared::auto_signature_uses(&data.body).0
}

/// Whether a code *value*'s own signature binds its `positional`-th
/// positional parameter to the caller's container. Reads `SubData`'s
/// `param_defs` directly, so this is exact and needs no registry lookup.
// Cost: O(c * p), c = captured multi candidates (1 for a plain code value), p = parameters.
fn code_value_binds_container_at(callee: &Value, positional: usize) -> bool {
    if let ValueView::Sub(data) = callee.view() {
        return sub_binds_container_at(&data, positional);
    }
    let callee = callee.deref_container();
    if let ValueView::Routine { package, name, .. } = callee.view()
        && crate::qualified::is_global_package(package)
    {
        // CORE's identity operators take raw operands. Their Routine
        // handles have no ParamDef, but still need the same element-cell
        // producer as a user routine with raw parameters.
        return positional < 2 && crate::sym_in!(name, "infix:<=:=>" | "infix:<!=:=>");
    }
    // `.^lookup` / `.^methods` hand back a `Method`/`Submethod` INSTANCE
    // whose `__mutsu_method_callable` attribute is the routine `CALL-ME`
    // actually runs (ADR-0019 Phase F box F1). Invoked as a CODE value, a
    // method takes its invocant as positional argument 0 --
    // `$obj.^lookup('m')($obj, $c.v)` passes it explicitly, and so does
    // `my $m = method (\SELF:) {...}; $m($n)` -- so its signature's invocant
    // parameter IS one of the arguments counted here.
    let callee = match callee.view() {
        ValueView::Instance { attributes, .. } => {
            match attributes
                .as_map()
                .get(crate::sym!("__mutsu_method_callable"))
                .cloned()
            {
                Some(inner) => inner,
                // Any other instance callable (a user class with
                // `CALL-ME`) is not a shape this producer reads.
                None => return false,
            }
        }
        _ => callee,
    };
    match callee.view() {
        ValueView::Sub(data) => sub_binds_container_at(&data, positional),
        _ => false,
    }
}

/// [`code_value_binds_container_at`] of a `Sub`: a method called as code takes
/// its invocant as positional argument 0.
// Cost: as `code_value_binds_container_at`.
fn sub_binds_container_at(data: &crate::value::SubData, positional: usize) -> bool {
    // A captured multi dispatcher (`my &h = &q`, a lexical proto returned
    // from a block) binds a container when any candidate it can pick does:
    // its arguments are still being evaluated, so the candidate set is
    // asked, as `method_binds_container_at` asks the MRO's.
    if let Some(ValueView::Array(candidates, _)) = data
        .env
        .get_sym(crate::symbol::wk::multi_dispatch_candidates())
        .map(Value::view)
    {
        return candidates
            .iter()
            .any(|c| code_value_binds_container_at(c, positional));
    }
    if positional == crate::opcode::RWARG_NAMED as usize
        && crate::runtime::rw_arg_container::named_binds_container(&data.param_defs)
    {
        return true;
    }
    let mut positionals = data.param_defs.iter().filter(|p| !p.named);
    crate::runtime::rw_arg_container::positional_binds_container_at(positionals.clone(), positional)
        || positionals
            .nth(crate::runtime::rw_arg_container::split_positional(positional).0)
            .is_some_and(crate::runtime::raw_invocant::param_is_raw_invocant)
        || data
            .compiled_code
            .as_ref()
            .is_some_and(|cc| cc.uses_capture)
}

/// The place that argument `positional` of `$o.$code(...)` takes in the
/// signature of the code, whose argument 0 is the invocant.
// Cost: O(1).
fn method_code_positional(positional: usize) -> usize {
    let index = crate::runtime::rw_arg_container::split_positional(positional).0;
    if index >= crate::opcode::RWARG_NAMED as usize {
        positional
    } else {
        positional + 1
    }
}
