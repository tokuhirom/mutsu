//! Sigilless (`\x`) positional parameters on the positional-light call path
//! (#17335, #17376).
//!
//! A sigilless parameter is implicitly raw: it binds the argument itself, so
//! for a caller variable it aliases that variable's container, and for a value
//! it is a read-only term. The general binder realizes the alias by name (an
//! env alias key plus an exit writeback); the light path instead reuses the
//! container transport ADR-0109 gave `is rw` parameters: the caller's variable
//! is promoted to a shared `ContainerRef` cell and the parameter's slot holds
//! that same cell, so every read and write goes through one container and no
//! writeback exists to forget. A value argument binds as a read-only term, with
//! the same `__mutsu_sigilless_readonly::` mark the general binder writes.
//!
//! Every argument shape this module cannot classify with certainty declines,
//! and the call keeps the general binder exactly as before.

use super::*;
use crate::param_code::ParamCode;

/// How one sigilless parameter binds its argument on the light path.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum LightSigillessBind {
    /// A value with no container behind it (a literal, a call result,
    /// `self`, a type object named by its own name, a read-only source): the
    /// parameter is a read-only term holding the value.
    Readonly,
    /// A native variable (`my int8 $s`), which has no Scalar (#25797), or an
    /// `@`/`%` variable whose aggregate a closure's cell holds: the parameter
    /// is a read-only term holding the value the variable has.
    NativeValue,
    /// The argument already is a shared cell (an element lvalue, or a caller
    /// variable an earlier light call promoted): bind that cell.
    Relay,
    /// A caller lexical whose slot already holds the shared cell an earlier
    /// promotion made: bind that cell (already named and constrained).
    RelayHeld(u32),
    /// A variable the calling code closes over (or finds in the environment):
    /// bind the cell its name has there, with the variable's declared type.
    RelayCaptured,
    /// A caller lexical still held as a plain value: promote its slot to a
    /// shared cell and bind the cell.
    Promote,
    /// The caller's env-held topic `$_` holding a plain, writable value: the
    /// parameter is that value itself (no box, so `v =:= v."name"()` holds,
    /// as the general binder's `bare_topic_value` rule keeps it), writable,
    /// and the call's exit writes a changed parameter back to the caller's
    /// `$_`, as the general binder's exit flush does through its
    /// `__mutsu_sigilless_alias::` chain (#19455).
    TopicValue,
}

/// What [`Interpreter::bind_light_sigilless_args`] bound: the writable
/// parameters, and among them the [`LightSigillessBind::TopicValue`] ones.
#[derive(Clone, Copy, Default)]
pub(super) struct LightSigillessBits {
    pub(super) writable: u64,
    pub(super) topic: u64,
    /// The caller's slot-closed topicalizer slot the topic parameters were
    /// read from (ADR-19613), or `None` for the env-held `$_`.
    pub(super) topic_slot: Option<u32>,
}

impl Interpreter {
    /// The per-call half of the gate: every sigilless positional parameter's
    /// argument has a bind this path performs ([`Self::light_sigilless_bind`]),
    /// and a promotion has the caller's code to find the variable's slot in.
    // Cost: O(p), p = parameters; O(1) for a routine without a sigilless one.
    pub(super) fn positional_light_sigilless_args_admitted(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
        caller_code: Option<&CompiledCode>,
    ) -> bool {
        if !cf.has_raw_positional_param {
            return true;
        }
        cf.param_defs.iter().enumerate().all(|(i, pd)| {
            if pd.named || !(pd.sigilless || pd.is_raw_scalar()) {
                return true;
            }
            // `|c` ends the signature and takes every argument left over.
            if pd.slurpy {
                return self.light_capture_args_admitted(
                    args.get(i..).unwrap_or_default(),
                    caller_code,
                    &cf.code,
                );
            }
            let Some(arg) = args.get(i) else {
                return true;
            };
            self.positional_container_bind(cf, pd, arg, caller_code)
                .is_some()
        })
    }

    /// [`Self::light_container_bind`] for the parameter `pd` of `cf`, where a
    /// `where` clause or the default of another parameter may write it (`sub f(\x, $b = x++)`).
    // Cost: as `light_container_bind`, plus O(p) for a topic that is an
    // element of a `.map`, p = parameters.
    fn positional_container_bind(
        &self,
        cf: &CompiledFunction,
        pd: &crate::ast::ParamDef,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
    ) -> Option<LightSigillessBind> {
        let bind = self.light_container_bind(pd, arg, caller_code, &cf.code)?;
        let promotes = bind == LightSigillessBind::TopicValue
            && arg.varref_slot() == Some(u32::MAX)
            && caller_code
                .or_else(|| self.running_code())
                .is_some_and(|code| self.topic_is_bound_element(code))
            && cf.param_defs.iter().any(|pd| {
                pd.code.chunks().is_some_and(|chunks| {
                    [&chunks.default_chunk, &chunks.where_chunk]
                        .into_iter()
                        .flatten()
                        .any(|chunk| chunk.code.stores_variables())
                })
            });
        Some(if promotes {
            LightSigillessBind::Promote
        } else {
            bind
        })
    }

    /// Classify one argument of a sigilless parameter the way the general
    /// binder would bind it (`binding_signature.rs`, the positional raw
    /// branch), or `None` for every shape whose binding needs that binder:
    /// a name-aliased sigilless source, a read-only binding cell, a
    /// multi-dimensional slice, a twigilled/dynamic/pseudo source, a
    /// variable that is not a local of `caller_code` at the slot its
    /// `WrapVarRef` site recorded (a promotion boxes exactly that slot; a
    /// captured outer variable has no slot to box), or a `:=`-aliased name.
    // Cost: O(1) env probes; O(n) for an Array argument, n = its elements.
    pub(super) fn light_sigilless_bind(
        &self,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
        callee: &CompiledCode,
    ) -> Option<LightSigillessBind> {
        // A plain value (the common argument) is told apart by tag probes,
        // without decoding it through `view()`.
        if !(arg.is_container_ref() || arg.is_hash_entry_ref_value() || arg.is_varref()) {
            return light_sigilless_plain_bind(arg);
        }
        match arg.view() {
            ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. } => {
                light_sigilless_cell_ok(arg).then_some(LightSigillessBind::Relay)
            }
            ValueView::VarRef {
                name, value, index, ..
            } => {
                if index.is_some() {
                    return None;
                }
                let source = name.as_str();
                // The frame's own fixtures (the invocant, `?CLASS`, `?ROLE`)
                // are values, never writable variables.
                if name.is_frame_fixture() {
                    return Some(LightSigillessBind::Readonly);
                }
                if source == "_" {
                    return self.light_sigilless_topic_bind(arg, value, caller_code, callee);
                }
                // The routine-reset magic, pseudo-packages, dynamics,
                // attributes, aggregates and qualified names each have their
                // own rule in the general binder.
                if source.is_empty()
                    || matches!(source, "!" | "/")
                    || source.starts_with(['?', '*', '@', '%', '&', '!', '.', '^', ':'])
                    || crate::qualified::is_qualified(name)
                {
                    return None;
                }
                let slot = arg.varref_slot()?;
                if slot == u32::MAX {
                    // A term for a type object is a value; a captured `$`
                    // variable may hold one (`my Int $s`).
                    if matches!(value.view(), ValueView::Package(package)
                        if crate::runtime::term_names::term_spelling(source).is_some()
                            || package_names_its_source(package.as_str(), source))
                    {
                        return Some(LightSigillessBind::Readonly);
                    }
                    caller_code?;
                    return self
                        .captured_light_cell(name, value)
                        .is_some()
                        .then_some(LightSigillessBind::RelayCaptured);
                }
                if let ValueView::Package(package) = value.view()
                    && package_names_its_source(package.as_str(), source)
                {
                    return Some(LightSigillessBind::Readonly);
                }
                if light_sigilless_array_is_slice(value) {
                    return None;
                }
                if self.name_is_readonly_binding_for(source, Some(name)) {
                    return Some(LightSigillessBind::Readonly);
                }
                // A name the general binder aliased by name (a caller's own
                // sigilless parameter, a `:=`-bound scalar): its root
                // container is elsewhere.
                if self.lexicals.sigilless_alias_seen
                    && self
                        .env()
                        .get_sym(
                            crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name),
                        )
                        .is_some()
                {
                    return None;
                }
                if value.is_container_ref() {
                    return light_sigilless_cell_ok(value).then_some(LightSigillessBind::Relay);
                }
                let code = caller_code?;
                if code.locals.get(slot as usize).map(String::as_str) != Some(source) {
                    return None;
                }
                let held = self.locals.get(slot as usize)?;
                if held.is_proxy_value() {
                    None
                } else if !held.is_container_ref() {
                    Some(LightSigillessBind::Promote)
                } else {
                    light_sigilless_cell_ok(held).then_some(LightSigillessBind::RelayHeld(slot))
                }
            }
            _ => light_sigilless_plain_bind(arg),
        }
    }

    /// The container of the captured scalar `name`, no local of the running
    /// frame, whose value `value` an argument carries. `None` when the name
    /// finds no such container, or one that holds something else (another
    /// variable of the name), or when the binding refuses assignments.
    /// [`Self::captured_light_cell`] is the narrower question of a light call,
    /// which has no use for the containers only the general binder takes.
    // Cost: O(d) env probe, d = scope depth.
    pub(crate) fn captured_argument_cell(&self, name: Symbol, value: &Value) -> Option<Value> {
        if !name.is_plain_user_lexical() || name.as_str().starts_with(['@', '%', '&', '\\']) {
            return None;
        }
        if self.name_is_readonly_binding_for(name.as_str(), Some(name)) {
            return None;
        }
        let bound = if value.is_container_ref() {
            value
        } else {
            self.env().get_sym(name).filter(|v| v.is_container_ref())?
        };
        if !light_sigilless_cell_ok(bound) {
            return None;
        }
        let held = bound.deref_container();
        (value.is_container_ref()
            || held.same_binding(value)
            || crate::vm::vm_method_dispatch::cheaply_unchanged(&held, value))
        .then(|| {
            let cell = Self::bound_container(bound.clone());
            name_captured_cell(&cell, name);
            cell
        })
    }

    /// Put the container of each argument that names a captured scalar
    /// ([`Self::captured_argument_cell`]) into the argument, where a parameter
    /// of `param_defs` takes containers. The general binder would find the
    /// variable by name, and write its final value back by name, where a
    /// routine between the variable and the running closure may have its own
    /// (#25873). `sources` names the variables of the named arguments. Must run
    /// while the caller's frame is current.
    // Cost: O(p * t) for a signature that takes no container, p = parameters,
    // t = traits of each; else O(p * t + a * p), a = arguments, plus an env
    // probe for each captured variable among them.
    pub(super) fn seat_captured_arguments(
        &self,
        param_defs: &[crate::ast::ParamDef],
        args: &mut [Value],
        sources: Option<&[Option<String>]>,
    ) {
        let takes_container =
            |pd: &crate::ast::ParamDef| pd.binds_caller_container() || pd.collects_containers();
        if !param_defs.iter().any(takes_container) {
            return;
        }
        let capture = param_defs.iter().any(|pd| pd.is_plain_capture());
        let captured_source = |at: usize| sources?.get(at)?.as_deref();
        let mut positional = param_defs
            .iter()
            .filter(|pd| !pd.named && !pd.is_invocant)
            .peekable();
        for (at, arg) in args.iter_mut().enumerate() {
            if let Some((key, value)) = arg.as_string_pair() {
                let named_container = param_defs.iter().any(|pd| {
                    pd.named && pd.binds_caller_container() && pd.name.as_str() == key.as_str()
                });
                if !(capture || named_container) || value.is_container_ref() {
                    continue;
                }
                let source = captured_source(at)
                    .and_then(|source| Symbol::lookup(source.split_once('=')?.1))
                    .filter(|sym| self.is_no_local_here(*sym));
                if let Some(cell) = source.and_then(|sym| self.captured_argument_cell(sym, value)) {
                    *arg = Value::pair(key.clone(), cell);
                }
                continue;
            }
            // A slurpy takes this argument and the ones after it.
            let taker = match positional.peek() {
                Some(pd) if pd.is_variadic() => Some(*pd),
                _ => positional.next(),
            };
            if taker.is_some_and(takes_container)
                && let Some(seated) = self.seated_captured_argument(arg, captured_source(at))
            {
                *arg = seated;
            }
        }
    }

    /// Whether the running code has no local named `sym`.
    // Cost: O(1).
    fn is_no_local_here(&self, sym: Symbol) -> bool {
        self.running_code()
            .is_some_and(|code| code.local_slots_of(sym).is_empty())
    }

    /// `arg` tagged with the container of the captured scalar `source`, as the
    /// site of a call by name does. The site of a call of a code value leaves
    /// that to [`Self::seat_captured_arguments`], which a multi does not reach.
    // Cost: O(1), plus an env probe for a captured variable the site did not tag.
    fn tagged_captured_argument(
        &self,
        code: &CompiledCode,
        arg: &Value,
        source: Option<&str>,
    ) -> Option<Value> {
        if arg.is_varref() {
            return None;
        }
        let name = Symbol::lookup(source?).filter(|sym| code.local_slots_of(*sym).is_empty())?;
        let cell = self.captured_argument_cell(name, arg)?;
        let declared = crate::value::VarRefDeclared::default();
        Some(Value::varref_resolved(name, cell, Some(u32::MAX), declared))
    }

    /// [`Self::tagged_captured_argument`] for the arguments on top of the stack.
    // Cost: O(a), a = arguments, plus an env probe for each captured variable
    // among them that the site did not tag.
    pub(super) fn tag_captured_stack_arguments(
        &mut self,
        code: &CompiledCode,
        arity: usize,
        arg_sources_idx: Option<u32>,
    ) {
        let Some(start) = self.stack.len().checked_sub(arity) else {
            return;
        };
        let Some(idx) =
            arg_sources_idx.filter(|_| !self.stack[start..].iter().all(Value::is_varref))
        else {
            return;
        };
        let Some(decode) = super::vm_call_helpers::decoded_arg_sources(code, idx) else {
            return;
        };
        for (at, source) in decode.names.iter().enumerate().take(arity) {
            let arg = &self.stack[start + at];
            if let Some(tagged) = self.tagged_captured_argument(code, arg, source.as_deref()) {
                self.stack[start + at] = tagged;
            }
        }
    }

    /// [`Self::tagged_captured_argument`] for the call of the code value
    /// `callee` that stands for a multi's candidates.
    // Cost: O(1) for another callee: one env probe; else O(a), a = arguments,
    // plus an env probe for each captured variable among them.
    pub(super) fn tag_captured_arguments_of_family(
        &self,
        code: &CompiledCode,
        callee: &Value,
        args: &mut [Value],
        sources: Option<&[Option<String>]>,
    ) {
        let (Some(sources), ValueView::Sub(data)) = (sources, callee.view()) else {
            return;
        };
        let candidates = crate::symbol::wk::multi_dispatch_candidates();
        if data.env.get_sym(candidates).is_none() {
            return;
        }
        for (arg, source) in args.iter_mut().zip(sources) {
            if let Some(tagged) = self.tagged_captured_argument(code, arg, source.as_deref()) {
                *arg = tagged;
            }
        }
    }

    /// `arg` with the captured scalar's container in place of its value. A
    /// call that passes the value alone names the variable in `source`.
    // Cost: as `captured_argument_cell`.
    fn seated_captured_argument(&self, arg: &Value, source: Option<&str>) -> Option<Value> {
        let (name, value, declared) = match arg.as_varref() {
            Some((name, value, None)) if arg.varref_slot() == Some(u32::MAX) => {
                (name, value, arg.varref_declared().unwrap_or_default())
            }
            Some(_) => return None,
            None => {
                let name = Symbol::lookup(source?).filter(|sym| self.is_no_local_here(*sym))?;
                (name, arg, crate::value::VarRefDeclared::default())
            }
        };
        if value.is_container_ref() {
            return None;
        }
        let cell = self.captured_argument_cell(name, value)?;
        Some(Value::varref_resolved(name, cell, Some(u32::MAX), declared))
    }

    /// Whether `arg` is a `$` variable of a native type.
    // Cost: O(1) for a `VarRef` its site resolved; else the type record's probe.
    pub(crate) fn is_native_variable_arg(&self, arg: &Value) -> bool {
        let Some((name, _, None)) = arg.as_varref() else {
            return false;
        };
        if name.as_str().starts_with(['@', '%', '&']) || name == crate::symbol::wk::topic() {
            return false;
        }
        self.varref_type_constraint_value(arg, name)
            .is_some_and(|declared| match declared.view() {
                ValueView::Str(ty) => {
                    crate::runtime::native_types::native_family(ty.as_str()).is_some()
                }
                _ => false,
            })
    }

    /// [`Self::light_sigilless_bind`] for a `$_` argument whose `WrapVarRef`
    /// carried `value`, or `None` for a shape the general binder keeps:
    ///
    /// * a topic held in a local slot (only an env-held topic, slot
    ///   `u32::MAX`, has the by-name writeback below);
    /// * a topic the general binder aliases by name already;
    /// * a Proxy or a hash-entry token;
    /// * a plain value that is not what the cell in the live `$_` binding
    ///   holds (the two would disagree about what the parameter aliases).
    ///
    /// A cell is bound as that cell, as the general binder's shared-cell rule
    /// does. A plain value in a read-only `$_` binding is a read-only term; in
    /// a writable one it is [`LightSigillessBind::TopicValue`].
    // Cost: O(1) env probes, plus [`Self::light_sigilless_cell_ok`] for a cell.
    fn light_sigilless_topic_bind(
        &self,
        arg: &Value,
        value: &Value,
        caller_code: Option<&CompiledCode>,
        callee: &CompiledCode,
    ) -> Option<LightSigillessBind> {
        let slot = arg.varref_slot()?;
        if slot != u32::MAX {
            // A slot-closed topicalizer's `$_` (ADR-19613) holding a plain
            // value is a writable topic value, as the env-held one is; its
            // exit writeback targets the slot. A cell in the slot is relayed.
            // (A read-only `for` topic's plain value never gets here: its
            // `WrapVarRef` passes the bare value.)
            let code = caller_code?;
            if !code
                .locals_sym
                .get(slot as usize)
                .is_some_and(|sym| crate::symbol::wk::is_topic_slot_sym(*sym))
                || value.is_proxy_value()
                || matches!(value.view(), ValueView::HashEntryRef { .. })
                || light_sigilless_array_is_slice(value)
            {
                return None;
            }
            if value.is_container_ref() {
                return light_sigilless_cell_ok(value).then_some(LightSigillessBind::Relay);
            }
            return Some(LightSigillessBind::TopicValue);
        }
        let topic = crate::symbol::wk::topic();
        if self.lexicals.sigilless_alias_seen
            && self
                .env()
                .get_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(topic))
                .is_some()
        {
            // `$_ := $x`: the topic is the container of `$x`.
            return self
                .captured_light_cell(topic, value)
                .is_some()
                .then_some(LightSigillessBind::RelayCaptured);
        }
        if value.is_proxy_value() || matches!(value.view(), ValueView::HashEntryRef { .. }) {
            return None;
        }
        if value.is_container_ref() {
            return light_sigilless_cell_ok(value).then_some(LightSigillessBind::Relay);
        }
        if light_sigilless_array_is_slice(value) {
            return None;
        }
        let bound_element = caller_code
            .or_else(|| self.running_code())
            .is_some_and(|code| self.topic_is_bound_element(code));
        if !bound_element
            && self
                .env()
                .get_sym(topic)
                .is_some_and(|live| live.is_container_ref())
        {
            // The element of a `.map` that is a container already: the tag
            // has its contents. One that is bound by value has none: a cell in
            // `$_` is the one that the blocks of the body share.
            return self
                .captured_light_cell(topic, value)
                .is_some()
                .then_some(LightSigillessBind::RelayCaptured);
        }
        Some(if self.name_is_readonly_binding_for("_", Some(topic)) {
            LightSigillessBind::Readonly
        } else if bound_element
            && (callee.hands_on_containers()
                || (callee.stores_variables() && self.topic_element_is_constrained()))
        {
            // An array's element a `.map` bound by value: a body that may
            // keep the parameter's container gets the element's own, which
            // also checks what is assigned to a typed one.
            LightSigillessBind::Promote
        } else {
            LightSigillessBind::TopicValue
        })
    }

    /// Replace the argument at `stack[pos]`, classified as `bind`, by what a
    /// raw parameter holds for it: the value itself or the shared cell.
    // Cost: O(1), plus one cell promotion for `Promote`.
    pub(super) fn bind_light_sigilless_arg(
        &mut self,
        pos: usize,
        bind: LightSigillessBind,
        caller_code: Option<&CompiledCode>,
    ) {
        let arg = std::mem::replace(&mut self.stack[pos], Value::NIL);
        self.stack[pos] = self.light_sigilless_binding(arg, bind, caller_code);
    }

    /// What a raw parameter holds for `arg`, classified as `bind`.
    // Cost: O(1), plus one cell promotion for `Promote`.
    pub(super) fn light_sigilless_binding(
        &mut self,
        arg: Value,
        bind: LightSigillessBind,
        caller_code: Option<&CompiledCode>,
    ) -> Value {
        match bind {
            LightSigillessBind::Readonly
            | LightSigillessBind::TopicValue
            | LightSigillessBind::Relay => crate::runtime::types::unwrap_varref_value(arg),
            LightSigillessBind::NativeValue => {
                crate::runtime::types::unwrap_varref_value(arg).deref_container()
            }
            LightSigillessBind::RelayHeld(slot) => self.locals[slot as usize].clone(),
            LightSigillessBind::RelayCaptured => {
                let Some((name, cell)) = arg.as_varref().and_then(|(name, value, _)| {
                    Some((name, self.captured_light_cell(name, value)?))
                }) else {
                    debug_assert!(false, "classified as captured without a cell");
                    return crate::runtime::types::unwrap_varref_value(arg);
                };
                // The topic's container is the element's, which has no name.
                if name == crate::symbol::wk::topic() {
                    return cell;
                }
                name_captured_cell(&cell, name);
                // A variable declared without a type has nothing to register.
                if self.varref_type_constraint_value(&arg, name).is_some() {
                    self.register_container_cell_constraint_for_name(&cell, name.as_str());
                }
                cell
            }
            LightSigillessBind::Promote => {
                let slot_hint = arg.varref_slot();
                let ValueView::VarRef { name, value, .. } = arg.view() else {
                    unreachable!("a promotion is only classified for a VarRef");
                };
                let name = name.resolve();
                let inner = (*value).clone();
                // The site of a routine's first call has no code at hand, and
                // the topic's element needs none.
                if caller_code.is_none() && name == "_" {
                    return self.capture_running_topic_element(inner);
                }
                let Some(caller_code) = caller_code else {
                    unreachable!("a promotion is only classified with the caller's code");
                };
                let cell = self.capture_rw_arg_cell(caller_code, &name, inner, slot_hint);
                self.register_slot_cell_constraint(caller_code, slot_hint, &cell, &name);
                cell
            }
        }
    }

    /// The container of the `$` variable `name` that is no local of the
    /// calling frame, whose tag carried `value`: the cell in the tag, else the
    /// one the name has in the environment, where the general binder finds it
    /// too. `None` for a variable without a cell, a read-only one, a name
    /// other than the topic that stands for another, and a name that has another value there.
    // Cost: O(1) env probes, plus the cells chained in front of the container.
    fn captured_light_cell(&self, name: Symbol, value: &Value) -> Option<Value> {
        let source = name.as_str();
        if source.starts_with('\\') {
            return None;
        }
        // The tag's own cell is the variable the code closes over, whatever a
        // calling routine calls by its name: only the cell is asked.
        let cell = if value.is_container_ref() {
            value.clone()
        } else {
            let held = self.env().get_sym(name)?;
            if !held.is_container_ref()
                || !held.deref_container().same_binding(value)
                || self.name_is_readonly_binding_for(source, Some(name))
                || (self.lexicals.sigilless_alias_seen
                    // The topic holds the container it was bound to.
                    && name != crate::symbol::wk::topic()
                    && self
                        .env()
                        .get_sym(
                            crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name),
                        )
                        .is_some())
            {
                return None;
            }
            Self::bound_container(held.clone())
        };
        let inner = cell.deref_container();
        (light_sigilless_cell_ok(&cell)
            && !cell.container_ref_is_itemized()
            && !inner.is_proxy_value()
            && !light_sigilless_array_is_slice(&inner))
        .then_some(cell)
    }

    /// Bind the sigilless arguments in `stack[args_base..]` in place, while
    /// the CALLER's frame is still current (a promotion indexes its locals).
    /// Returns the writable-parameter bit set for [`Self::mark_light_sigilless_param`],
    /// and the topic parameters [`Self::write_back_light_sigilless_topics`] serves.
    /// Admission ([`Self::positional_light_sigilless_args_admitted`]) already
    /// classified every argument, so a decline here is an internal error.
    // Cost: O(p), p = parameters, plus one cell promotion per promoted argument.
    pub(super) fn bind_light_sigilless_args(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        actual_count: usize,
        caller_code: Option<&CompiledCode>,
        func_name: &str,
    ) -> Result<LightSigillessBits, RuntimeError> {
        let mut writable = 0u64;
        let mut topic = 0u64;
        let mut topic_slot = None;
        for (param_idx, pd) in cf.param_defs.iter().enumerate().take(actual_count) {
            if pd.named || !(pd.sigilless || pd.is_raw_scalar()) {
                continue;
            }
            let pos = args_base + param_idx;
            let bind = self.positional_container_bind(cf, pd, &self.stack[pos], caller_code);
            match bind {
                Some(bind) => {
                    // A body that hands the topic's container on gets one. It
                    // is `$_` from here on, so what keeps it (`$kept := x`)
                    // and the loop around the caller share it; a topic in a
                    // slot takes the contents back at the exit.
                    let boxes =
                        bind == LightSigillessBind::TopicValue && cf.code.hands_on_containers();
                    if bind == LightSigillessBind::TopicValue {
                        topic_slot = self.stack[pos].varref_slot().filter(|s| *s != u32::MAX);
                        if !boxes || topic_slot.is_some() {
                            topic |= 1 << param_idx;
                        }
                    }
                    if !matches!(
                        bind,
                        LightSigillessBind::Readonly | LightSigillessBind::NativeValue
                    ) {
                        writable |= 1 << param_idx;
                    }
                    self.bind_light_sigilless_arg(pos, bind, caller_code);
                    if boxes {
                        let cell = std::mem::replace(&mut self.stack[pos], Value::NIL)
                            .into_container_ref();
                        if topic_slot.is_none() {
                            self.set_env_with_main_alias("_", cell.clone());
                        }
                        self.stack[pos] = cell;
                    }
                }
                None => {
                    return Err(RuntimeError::new(format!(
                        "internal error: '{func_name}' reached the light bind with a \
                         sigilless argument its admission did not classify"
                    )));
                }
            }
        }
        Ok(LightSigillessBits {
            writable,
            topic,
            topic_slot,
        })
    }

    /// The final values of the `topic` parameters (bits as
    /// [`LightSigillessBits::topic`]) that no longer hold what they were
    /// bound to, read from the callee frame at its exit (decontainerized).
    /// An unchanged parameter is left out here, so the common call, which
    /// writes nothing, allocates nothing.
    // Cost: O(p) over the topic parameters only, p = parameters (O(p * l),
    // l = the callee's local slots, when no precomputed slot applies);
    // nothing for a call without one.
    pub(super) fn light_sigilless_topic_finals(
        &self,
        cf: &CompiledFunction,
        topic: u64,
        bound: &[Value],
    ) -> Vec<Value> {
        let mut out = Vec::new();
        for (param_idx, pd) in cf.param_defs.iter().enumerate() {
            if topic & (1 << param_idx) == 0 {
                continue;
            }
            // The precomputed parameter slot when it is indexed like
            // `param_defs`; else the by-name search of the frame's locals.
            let slot = cf
                .param_local_slots
                .as_ref()
                .filter(|slots| slots.len() == cf.param_defs.len())
                .and_then(|slots| slots.get(param_idx).copied())
                .or_else(|| {
                    let storage = pd.storage_name();
                    cf.code.locals.iter().position(|n| *n == storage)
                });
            let Some(slot) = slot else {
                continue;
            };
            if let (Some(orig), Some(now)) = (bound.get(param_idx), self.locals.get(slot)) {
                let now = if now.is_container_ref() {
                    now.deref_container()
                } else {
                    now.clone()
                };
                // The same immediate or the same allocation is identical
                // without the structural comparison `values_identical` falls
                // back to for a value type (`Int`, `Str`, ...).
                // (A body that got a container may have written it under
                // another name: its contents always go back.)
                if !orig.is_container_ref()
                    && (orig.same_binding(&now)
                        || crate::value::identity::values_identical(orig, &now))
                {
                    continue;
                }
                out.push(now);
            }
        }
        out
    }

    /// The exit half of [`LightSigillessBind::TopicValue`]: with the caller's
    /// env current again, each changed parameter's final value (from
    /// [`Self::light_sigilless_topic_finals`]) is written to the caller's
    /// `$_`, as the general binder's exit flush writes the final slot value
    /// through the parameter's alias.
    // Cost: O(t) env writes, t = changed topic parameters.
    pub(super) fn write_back_light_sigilless_topics(
        &mut self,
        finals: Vec<Value>,
        topic_slot: Option<u32>,
    ) {
        for now in finals {
            match topic_slot {
                Some(slot) => self.locals[slot as usize] = now,
                None => {
                    let topic = self.env().get_sym(crate::symbol::wk::topic());
                    match topic.map(Value::view) {
                        // The cell that the blocks of the body share.
                        Some(ValueView::ContainerRef(cell)) => {
                            cell.store(now.clone());
                        }
                        _ => self.set_env_with_main_alias("_", now.clone()),
                    }
                    self.publish_topic_write(&now);
                }
            }
        }
    }

    /// Hide a by-name alias of the parameter's name an outer frame left
    /// visible: the parameter is bound by value or cell, not by name. Only a
    /// key someone can see needs the write, which would otherwise be the one
    /// that makes the frame's fresh overlay allocate (#19455).
    // Cost: O(1) env probes.
    #[inline]
    pub(super) fn unshadow_light_sigilless_alias(&mut self, storage_sym: Symbol) {
        if self.lexicals.sigilless_alias_seen {
            let alias_key =
                crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(storage_sym);
            if self.env().get_sym(alias_key).is_some() {
                self.env_mut().remove_sym(alias_key);
            }
        }
    }

    /// Record that the parameter `storage_sym` stands for the caller's
    /// aggregate variable `source` ([`typed_term_source`]).
    // Cost: O(1) env writes, plus O(h) reads, h = alias hops from `source`.
    pub(super) fn alias_light_term(&mut self, storage_sym: Symbol, source: Symbol) {
        // `my @a := @b`: the container is `@b`'s.
        let source = if self.lexicals.sigilless_alias_seen {
            Symbol::intern(&self.resolve_sigilless_alias_source_name(source.as_str()))
        } else {
            source
        };
        self.mark_light_sigilless_param(storage_sym, true);
        self.lexicals.sigilless_alias_seen = true;
        let key = crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(storage_sym);
        self.env_mut()
            .insert_sym_noting(key, Value::str(source.resolve()));
    }

    /// Record a light-bound sigilless parameter's mutability in the callee
    /// frame's env, as the general binder does: a read-only term gets the
    /// `__mutsu_sigilless_readonly::` mark, a writable one shadows any mark or
    /// by-name alias of the same name an outer frame left visible.
    // Cost: O(1) env writes.
    pub(super) fn mark_light_sigilless_param(&mut self, storage_sym: Symbol, writable: bool) {
        self.unshadow_light_sigilless_alias(storage_sym);
        if !writable {
            self.lexicals.sigilless_alias_seen = true;
            let readonly_key =
                crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(storage_sym);
            // The key's latches, from the name's symbol in hand
            // (`insert_sym_noting` would re-intern the name from the key).
            crate::env::note_sigilless_readonly_name(storage_sym);
            self.env_mut().insert_sym(readonly_key, Value::TRUE);
        } else if crate::env::sigilless_readonly_key_possible_for(storage_sym) {
            let readonly_key =
                crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(storage_sym);
            if self
                .env()
                .get_sym(readonly_key)
                .is_some_and(|mark| mark.truthy())
            {
                // A mark was found, so its latches are already raised.
                self.env_mut().insert_sym(readonly_key, Value::FALSE);
            }
        }
    }
}

/// Whether the sigilless parameter `pd` has a shape the positional-light
/// bind can serve: positional, mandatory, no trait, no `where`, no
/// sub-signature, and a non-native constraint the fast type check knows.
/// Native constraints keep the general binder (it unboxes and wraps).
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
pub(super) fn light_sigilless_param_ok(pd: &crate::ast::ParamDef) -> bool {
    pd.sigilless
        && !pd.named
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.onearg
        && !pd.is_invocant
        && !pd.optional_marker
        && pd.default.is_none()
        && pd.no_traits()
        && pd.where_constraint.is_none()
        && pd.sub_signature.is_none()
        && pd.outer_sub_signature.is_none()
        && pd.code_signature.is_none()
        && pd.literal_value.is_none()
        && pd.type_capture.is_none()
        && pd.type_constraint.as_deref().is_none_or(|tc| {
            !crate::runtime::native_types::is_native_int_type(tc)
                && !matches!(tc, "str" | "num" | "num32" | "num64")
        })
}

/// [`crate::runtime::Interpreter::light_sigilless_bind`] for an argument that is no cell, entry
/// token or `VarRef`: a read-only value, unless it is a slice lvalue.
// Cost: as `light_sigilless_array_is_slice`.
#[inline]
fn light_sigilless_plain_bind(arg: &Value) -> Option<LightSigillessBind> {
    // A Proxy is a container: the general binder aliases it.
    if light_sigilless_array_is_slice(arg) || arg.is_proxy_value() {
        return None;
    }
    Some(LightSigillessBind::Readonly)
}

/// Whether `value`, what an `@`/`%` variable holds, is an Array, List or Hash a
/// `\x` binds as it is. Not one with a declared element or key type: the refusal of
/// a store through the term names the caller's variable, which only the
/// general binder's alias record knows.
// Cost: O(1).
pub(super) fn is_untyped_aggregate(value: &Value) -> bool {
    is_plain_aggregate(value) && !is_typed_aggregate(value)
}

/// Whether the Array or Hash `value` has a declared element or key type.
// Cost: O(1).
pub(super) fn is_typed_aggregate(value: &Value) -> bool {
    let untyped = |value_type: &Option<String>, key_type: &Option<String>| {
        value_type
            .as_deref()
            .is_none_or(|ty| matches!(ty, "" | "Mu" | "Any"))
            && key_type.as_deref().is_none_or(str::is_empty)
    };
    // The cell of a captured variable holds the aggregate.
    let held;
    let value = if value.is_container_ref() {
        held = value.deref_container();
        &held
    } else {
        value
    };
    match value.view() {
        ValueView::Array(items, _) => !untyped(&items.value_type, &items.key_type),
        ValueView::Hash(map) => !untyped(&map.value_type, &map.key_type),
        _ => false,
    }
}

/// Whether `value` is an Array, List or Hash a `\x` binds as it is, whatever
/// its declared types.
// Cost: O(1).
fn is_plain_aggregate(value: &Value) -> bool {
    // The cell of a captured variable holds the aggregate.
    let held;
    let value = if value.is_container_ref() {
        held = value.deref_container();
        &held
    } else {
        value
    };
    match value.view() {
        // A List of containers binds element-wise, as a slice does.
        ValueView::Array(_, kind) => {
            !kind.is_itemized()
                && (kind.is_real_array()
                    || kind.is_shaped()
                    || !light_sigilless_array_is_slice(value))
        }
        ValueView::Hash(_) => !value.hash_is_itemized(),
        _ => false,
    }
}

/// Whether a `\x` of a call with named arguments binds `arg` as it is: a value
/// with no container behind it, or an `@`/`%` variable's own aggregate (a typed
/// one with a record of the variable's name, [`typed_term_source`]). A `$`
/// variable is no such argument: its cell has to be shared first.
// Cost: O(1), as `light_sigilless_array_is_slice`.
pub(super) fn light_term_value_arg(arg: &Value) -> bool {
    match arg.as_varref() {
        Some((name, value, index)) => {
            index.is_none() && name.as_str().starts_with(['@', '%']) && is_plain_aggregate(value)
        }
        None => {
            !(arg.is_container_ref() || arg.is_hash_entry_ref_value())
                && light_sigilless_plain_bind(arg).is_some()
        }
    }
}

/// The `@`/`%` variable whose typed aggregate `arg` carries: what the refusal
/// of a store through the term names (`expected Int`, "an element of @a"), so
/// the parameter keeps an alias record of it, as the general binder's does.
// Cost: O(1).
pub(super) fn typed_term_source(arg: &Value) -> Option<Symbol> {
    arg.as_varref()
        .filter(|(name, value, _)| {
            name.as_str().starts_with(['@', '%']) && is_typed_aggregate(value)
        })
        .map(|(name, ..)| name)
}

/// Give the container of the captured variable `name` its name, which `.VAR.name`
/// and the error messages of a store read, unless it has one.
// Cost: O(1).
fn name_captured_cell(cell: &Value, name: Symbol) {
    if matches!(cell.view(), ValueView::ContainerRef(c) if c.descriptor_name().is_none()) {
        crate::value::name_container_cell(cell, name.as_str());
    }
}

/// A cell that is not a read-only binding (`my $x := 5` holds one, and
/// only the general binder reports writes through it correctly).
// Cost: O(1) until a read-only binding cell exists; then O(c), c = cells
// on the binding chain (bounded).
pub(super) fn light_sigilless_cell_ok(cell: &Value) -> bool {
    // No read-only binding cell was ever made: nothing to walk.
    !crate::value::readonly_binding_cells_possible()
        || !matches!(
            crate::runtime::Interpreter::binding_chain_readonly_kind(cell),
            Some(Some(_))
        )
}

/// An Array the general binder treats as a multi-dimensional slice
/// lvalue (a list of element cells), which binds writable element-wise.
// Cost: O(1).
fn light_sigilless_array_is_slice(value: &Value) -> bool {
    value.as_array_data().is_some() && crate::runtime::types::is_multidim_slice_cells(value)
}

/// The general binder's `arg_is_source_type_object` test: the variable
/// spelled `source` holds the type object named by that same spelling
/// (`Foo` read as a term), which is a value rather than an lvalue.
// Cost: O(len(package)).
fn package_names_its_source(package: &str, source: &str) -> bool {
    package.strip_prefix(source).is_some_and(|suffix| {
        suffix.is_empty()
            || suffix
                .chars()
                .next()
                .is_some_and(|ch| !ch.is_ascii_alphanumeric() && ch != '_')
    }) || crate::qualified::ends_with_segments(package, source)
}
