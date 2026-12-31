use super::*;

pub(crate) use crate::opcode::arg_descriptor::CallArgKinds;
use crate::opcode::arg_descriptor::{arg_source_entry_is_slip, arg_source_entry_slip_source};
use crate::runtime::types::BARE_NAMED_SOURCE;
use crate::symbol::Symbol;

/// A call site's argument-source names, shared between the call op and the callee.
pub(super) type SharedArgNames = std::sync::Arc<crate::opcode::ArgSourceNames>;

impl Interpreter {
    /// Convert a named-flavour Pair into the positional flavour; a no-op for
    /// everything else (ADR-0021 I1/I4). The same normalization
    /// `OpCode::ContainerizePair` performs at a compiled call boundary,
    /// needed here too because a Slip's elements bypass the compiler
    /// entirely — `exec_make_slip_op` applies this to every element sourced
    /// from a genuinely positional container (Array/Seq/LazyList/Capture's
    /// positional lane).
    pub(crate) fn containerize_pair_item(item: Value) -> Value {
        match item.view() {
            ValueView::Pair(k, v) => Value::value_pair(Value::str(k.clone()), v.clone()),
            _ => item,
        }
    }

    /// [`Self::auto_fetch_proxy_args`] for a direct call of the named routine:
    /// a Proxy argument bound to a positional `is raw` / `is rw` parameter of
    /// the (single, non-multi) user sub of that name is left unfetched, so the
    /// binder installs the Proxy itself (ADR-0040 §9: the FETCH is decided at
    /// the parameter). Every other argument is FETCHed as before.
    // Cost: O(n) for the n arguments; the routine lookup runs only when some
    // argument is a Proxy.
    pub(crate) fn auto_fetch_proxy_args_for_callee(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        // A Proxy bound to a variable arrives tagged with its source
        // (`VarRef`), as `my $p := Proxy.new(...); f($p)` passes it (#18099).
        if !args.iter().any(|a| bound_proxy(a).is_some()) {
            return Ok(args);
        }
        let keeps: Vec<bool> = match self.resolve_function(name) {
            Some(def) if !self.has_multi_candidates(name) => {
                proxy_args_kept(&def.param_defs, args.len())
            }
            // The matching candidate decides: its binder FETCHes for a value
            // parameter.
            _ if self.has_multi_candidates(name) => (0..args.len())
                .map(|i| self.named_routine_binds_container_at(name, i))
                .collect(),
            _ => Vec::new(),
        };
        self.auto_fetch_proxy_args_except(&keeps, args)
    }

    /// [`Self::auto_fetch_proxy_args`] for a call of a routine with the
    /// parameters `param_defs`, as [`Self::auto_fetch_proxy_args_for_callee`].
    // Cost: O(n + p), n = arguments, p = parameters (read only when some
    // argument is a Proxy).
    pub(super) fn auto_fetch_proxy_args_for_params(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !args.iter().any(|a| bound_proxy(a).is_some()) {
            return Ok(args);
        }
        let keeps = proxy_args_kept(param_defs, args.len());
        self.auto_fetch_proxy_args_except(&keeps, args)
    }

    /// [`Self::auto_fetch_proxy_args`] for a call dispatched among the routine
    /// values `candidates`: a position some candidate binds as a container
    /// keeps its Proxy, and that candidate's binder decides.
    // Cost: O(c * (n + p)), c = candidates, n = arguments, p = parameters of
    // a candidate; plus the FETCHes.
    pub(super) fn auto_fetch_proxy_args_for_candidates(
        &mut self,
        candidates: &[Value],
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut keeps = vec![false; args.len()];
        for candidate in candidates {
            if let ValueView::Sub(data) = candidate.view() {
                let kept = proxy_args_kept(&data.param_defs, args.len());
                for (keep, kept) in keeps.iter_mut().zip(kept) {
                    *keep |= kept;
                }
            }
        }
        self.auto_fetch_proxy_args_except(&keeps, args)
    }

    /// FETCH every Proxy among `args` but those `keeps` flags.
    // Cost: O(n), n = arguments, plus the FETCHes.
    fn auto_fetch_proxy_args_except(
        &mut self,
        keeps: &[bool],
        mut args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        for (i, arg) in args.iter_mut().enumerate() {
            if keeps.get(i).copied().unwrap_or(false) && bound_proxy(arg).is_some() {
                continue;
            }
            // `.VAR` is the Proxy object itself, passed as the argument
            // (`f($q.VAR)`), not a container to read (#15893).
            if arg.is_proxy_var_object() {
                continue;
            }
            // A value parameter binds what the Proxy FETCHes, not the
            // variable that holds it.
            // Only a parameter the callee's own signature says binds a value
            // reads a Proxy out of the variable that holds it: an unresolved
            // callee (a lexical `my method` called as a sub) keeps it.
            if !arg.is_proxy_value()
                && i < keeps.len()
                && let Some(proxy) = bound_proxy(arg)
            {
                *arg = loan_env!(self, auto_fetch_proxy(&proxy))?;
                continue;
            }
            // `f($bag<a>)` of a `|c`: the Capture holds a container that
            // writes the weight.
            if let Some(cell) = super::vm_quanthash_weight_source::weight_cell_of_reference(arg) {
                *arg = cell;
                continue;
            }
            *arg = loan_env!(self, auto_fetch_proxy(arg))?;
        }
        Ok(args)
    }

    /// Auto-FETCH any Proxy values in function call arguments.
    pub(super) fn auto_fetch_proxy_args(
        &mut self,
        mut args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        for arg in &mut args {
            if arg.is_proxy_var_object() {
                continue;
            }
            *arg = loan_env!(self, auto_fetch_proxy(arg))?;
        }
        Ok(args)
    }

    /// Decode the per-argument-position rw-source names baked by
    /// `add_arg_sources_constant`. A `|EXPR` position (ADR-0054) is encoded
    /// there as `Value::TRUE` rather than a name -- it falls through the
    /// match below to `None` here, same as `NIL`; use
    /// [`crate::vm::vm_call_helpers::decode_arg_slip_positions`] to recover which positions those
    /// are.
    pub(super) fn decode_arg_sources(
        &mut self,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
    ) -> Option<Vec<Option<String>>> {
        self.decode_arg_sources_shared(code, arg_sources_idx)
            .map(|(names, _)| (**names).clone())
    }

    /// [`Self::decode_arg_sources`] sharing the call site's names: they are
    /// decoded once per site (`CompiledCode::arg_source_decode`) and handed
    /// out as one `Arc`, instead of allocating the vector and every name on
    /// each execution. The slot map is still repopulated per call.
    // Cost: O(s) for the s slotted sources, O(1) otherwise (the names are shared).
    /// Whether the site spreads an argument (`|@a`), without the per-call
    /// source list [`Self::decode_arg_sources_shared`] builds.
    // Cost: O(1) once the site is decoded.
    pub(super) fn arg_sources_spread(
        &self,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
    ) -> bool {
        arg_sources_idx
            .and_then(|idx| decoded_arg_sources(code, idx))
            .is_some_and(|decode| decode.has_slip)
    }

    pub(super) fn decode_arg_sources_shared(
        &mut self,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
    ) -> Option<(SharedArgNames, bool)> {
        let (mut names, has_slip) = self.decode_unmarked_arg_sources(code, arg_sources_idx)?;
        // `f(x => $_)` over values: the callee's frame hides the caller's
        // topic, so what it holds is asked here.
        let decode = decoded_arg_sources(code, arg_sources_idx?)?;
        for &(i, var) in &decode.named_maybe_bare {
            if var.with_str(|name| self.name_is_readonly_binding_for(name, Some(var))) {
                std::sync::Arc::make_mut(&mut names)[i] = Some(BARE_NAMED_SOURCE.to_string());
            }
        }
        Some((names, has_slip))
    }

    /// [`Self::decode_arg_sources_shared`] before the named arguments that hold
    /// no container are marked.
    // Cost: O(s) for the s slotted sources, O(1) otherwise (the names are shared).
    fn decode_unmarked_arg_sources(
        &mut self,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
    ) -> Option<(SharedArgNames, bool)> {
        // §1.4/§1.5: repopulate the companion `name -> slot` map for this call from
        // the `Pair(name, Int(slot))` arg-source entries. Cleared first so a call
        // with no slotted sources leaves it empty (no stale slot from a prior call).
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.call_slip_hashes.clear();
        let idx = arg_sources_idx?;
        let decode = decoded_arg_sources(code, idx)?; // A sigilless parameter the executing frame's record keeps as readonly
        // is a value, not a variable, exactly like a readonly term (filtered
        // above, at decode time): its source entry is dropped for this call
        // by the slot's bit, whichever binder bound the frame (#19455,
        // ADR-19693 D2). Only a call that passes one pays for the copy.
        let mut readonly_sources: Option<Vec<crate::symbol::Symbol>> = None;
        self.record_slip_hashes(&decode.slip_sources);
        for &(name, slot) in &decode.slots {
            if self.light_sigilless_slot_mark(code, slot as usize) == Some(true)
                || (name.as_str() == "_"
                    && self.name_is_readonly_binding_for(name.as_str(), Some(name)))
            {
                readonly_sources.get_or_insert_with(Vec::new).push(name);
                continue;
            }
            self.dispatch.call_arg_source_slots.insert(name, slot);
        }
        if let Some(readonly_sources) = readonly_sources {
            let filtered = |syms: &mut dyn Iterator<Item = crate::symbol::Symbol>| {
                let syms: Vec<crate::symbol::Symbol> = syms.collect();
                let names: Vec<Option<String>> = decode
                    .names
                    .iter()
                    .map(|name| {
                        name.clone()
                            .filter(|n| !syms.iter().any(|sym| sym.with_str(|s| s == n.as_str())))
                    })
                    .collect();
                std::sync::Arc::new(crate::opcode::ArgSourceNames::with_natives(
                    names,
                    decode.names.natives().to_vec(),
                ))
            };
            // Every slotted source readonly: the list is a function of the
            // site alone, kept on its decode (#18267).
            if readonly_sources.len() == decode.slots.len() {
                let names = decode
                    .names_without_slotted
                    .get_or_init(|| filtered(&mut decode.slots.iter().map(|&(name, _)| name)));
                return Some((std::sync::Arc::clone(names), decode.has_slip));
            }
            return Some((filtered(&mut readonly_sources.into_iter()), decode.has_slip));
        }
        Some((decode.names.clone(), decode.has_slip))
    }

    pub(super) fn normalize_call_args_for_target(
        &mut self,
        code: &CompiledCode,
        name: &str,
        name_sym: Symbol,
        raw_args: Vec<Value>,
    ) -> Vec<Value> {
        // The target keeps its `VarRef` tag, the operands are plain values. These
        // names are never user routines, so the registry probes below cannot
        // answer differently.
        if is_atomic_var_helper(name) {
            let mut args = raw_args;
            for arg in args.iter_mut().skip(1) {
                *arg = unwrap_var_ref_value(std::mem::replace(arg, Value::NIL));
            }
            return args;
        }
        let plain_args = self.plain_call_args(code, name_sym, raw_args.clone());
        // A core routine's name the main program redeclared (`sub make` in a
        // script) is hidden from every other compunit
        // (`runtime/main_unit_routines.rs`): a module's `make %hash` reaches
        // the builtin, which takes plain values. Keeping the `VarRef` here
        // made the builtin `make` store it as the `.ast` (App::RaCoCo).
        if self.module.is_main_shadowing_routine(name_sym) && !self.main_shadow_visible_here() {
            return plain_args;
        }
        // `fn_base_name_registered` is the cheap negative gate (#5574): when no
        // registry key carries this base name, `has_declared_function` and
        // `has_multi_function` (a full functions-map scan) cannot match, so a
        // builtin like `make` skips both. `has_proto` reads a separate map and
        // stays unguarded.
        //
        // `name_sym` is the callsite name's pre-interned `Symbol` (every caller
        // holds it via `CompiledCode::const_sym`), so these four predicates
        // read the cache key straight off it instead of re-hashing `name`
        // once each ([#8690](https://github.com/tokuhirom/mutsu/issues/8690)).
        if (self.fn_base_name_registered_sym(name, name_sym)
            && (self.has_declared_function_cached_sym(name, name_sym)
                || self.has_multi_function_cached_sym(name, name_sym)))
            || self.has_proto_cached_sym(name, name_sym)
            // A compunit-private routine has left the functions map for its
            // unit's own table (`runtime/unit_private_routines.rs`), so the
            // probes above miss it. It is still a user routine, and its raw
            // or `is rw` parameters still bind the caller's variable (#19897).
            || self.module.is_unit_scoped_routine_sym(name_sym)
        {
            raw_args
        } else {
            plain_args
        }
    }

    /// How many levels of a *built-in* type's MRO define `method`, for `.+`/`.*`
    /// all-candidates dispatch. mutsu implements a built-in method as one flat
    /// native handler, but Raku models it as a method object at each MRO level
    /// that defines it (e.g. `List.elems` AND `Any.elems`), so `<a b>.+elems`
    /// yields `(2, 2)` — one result per defining level, all from the same handler.
    /// Data-driven from the per-type method tables (`builtin_type_method_names`,
    /// the same lists `.^methods`/`.^can` use) intersected with the type's MRO —
    /// NOT a hard-coded per-method count. Returns 1 for a user `Instance` (its
    /// candidates come from the former per-level MRO walk) or when only one
    /// level (or none — caller keeps the single native result) defines it.
    pub(crate) fn builtin_mro_method_candidate_count(
        &mut self,
        target: &Value,
        method: &str,
    ) -> usize {
        if matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            return 1;
        }
        // ADR-0019 E1b: authoritative TypeId classifier chain (was
        // `value_type_name` + the `builtin_type_mro_chain` divergent MRO
        // table) — see `Interpreter::dispatch_mro` and
        // `todo/deep/adr0019-e1-typeid-receiver-owner.md`. `target` is
        // guaranteed non-Instance/non-Mixin by the early return above, so the
        // role-skip `dispatch_owner_chain` variant is unnecessary here — the
        // classifier's own chain (which still distinguishes List vs Array by
        // `ArrayKind`, same as the old `value_type_name`) is exactly right.
        let chain = self.dispatch_mro(target);
        let count = chain
            .iter()
            .filter(|t| {
                crate::builtins::builtin_type_methods::builtin_level_declares(t.as_str(), method)
            })
            .count();
        count.max(1)
    }

    pub(super) fn call_method_all_with_fallback(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
        skip_native: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        // A mixin's roles answer beside the value it wraps, and count by its
        // levels: `call_method_all_with_values` collects both.
        if !skip_native
            && !matches!(target.view(), ValueView::Mixin(..))
            && let Some(native_result) =
                self.try_wrapped_or_native_method(target, Symbol::intern(method), args)
        {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodallfallback", "native");
            let result = native_result?;
            // `.+`/`.*` on a built-in: emit one result per MRO level that defines
            // the method (all identical — same native handler). §2 builtin-MRO
            // all-candidates dispatch (roast S03-metaops/hyper.t 407-408).
            let count = self.builtin_mro_method_candidate_count(target, method);
            return Ok(vec![result; count]);
        }
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodallfallback", "user");
        loan_env!(
            self,
            call_method_all_with_values(target.clone(), method, args.to_vec())
        )
    }

    pub(super) fn call_method_mut_with_temp_target(
        &mut self,
        item: &Value,
        method: &str,
        args: Vec<Value>,
        slot: usize,
    ) -> Result<(Value, Value), RuntimeError> {
        let temp_name = format!("__mutsu_hyper_target_{slot}");
        self.env_mut().insert(temp_name.clone(), item.clone());
        let result = self.try_compiled_method_mut_or_interpret_sym(
            &temp_name,
            item.clone(),
            Symbol::intern(method),
            args,
        );
        let updated = self
            .env()
            .get(&temp_name)
            .cloned()
            .unwrap_or_else(|| item.clone());
        self.env_mut().remove(&temp_name);
        result.map(|value| (value, updated))
    }

    pub(super) fn call_method_all_with_temp_target(
        &mut self,
        item: &Value,
        method: &str,
        args: Vec<Value>,
        slot: usize,
    ) -> Result<(Vec<Value>, Value), RuntimeError> {
        let temp_name = format!("__mutsu_hyper_target_{slot}");
        self.env_mut().insert(temp_name.clone(), item.clone());
        let result = loan_env!(
            self,
            call_method_all_with_values(item.clone(), method, args)
        )?;
        let updated = self
            .env()
            .get(&temp_name)
            .cloned()
            .unwrap_or_else(|| item.clone());
        self.env_mut().remove(&temp_name);
        Ok((result, updated))
    }
}

/// Convert a positional-flavour Pair (`Str` key only — a named argument
/// always has a string name) into the named flavour; a no-op for
/// everything else. The reverse of `containerize_pair_item`, applied at
/// the two places ADR-0021 I4 mints a named argument from a slip: a bare
/// `|$pair` and each `|%h` entry.
pub(super) fn namify_pair_item(item: Value) -> Value {
    match item.view() {
        // A slipped Pair is a named argument whatever its key: Rakudo's
        // `Pair.Capture` names it by the key's string form, so
        // `|(1 => 2)` passes `:1(2)` and a Str-valued enum key
        // (`|(CSSObject::StyleSheet => …)`) passes `:stylesheet(…)`.
        ValueView::ValuePair(key, val) => match key.view() {
            ValueView::Str(name) => Value::pair(name.to_string(), val.clone()),
            _ => Value::pair(key.to_string_value(), val.clone()),
        },
        // A Pair carrying a role mixin (`$pair but R`, CSS::Grammar's
        // typed tokens) names its argument the same; the role plays no
        // part in an argument list (#14158).
        ValueView::Mixin(inner, _)
            if matches!(inner.view(), ValueView::ValuePair(..) | ValueView::Pair(..)) =>
        {
            namify_pair_item(inner.as_ref().clone())
        }
        _ => item,
    }
}

pub(super) fn append_slip_item(args: &mut Vec<Value>, item: &Value) {
    match item.view() {
        // A Capture that reached the argument list as an ELEMENT of a
        // slipped container is one argument, not an argument list: `|` was
        // applied to the container, not to the Capture. `f(|@a)` where
        // `@a[0]` is `\("x", :k<v>)` passes that Capture whole (XML's
        // `make-xml` relies on it: `craft($name, |@contents)` must hand
        // `craft-new` the Capture so its `$what ~~ Capture` arm recurses).
        // Only `|$capture` itself spreads, and `exec_make_slip_op` has
        // already replayed those lanes into the Slip's items by the time
        // this runs.
        //
        // Hash values inside a Slip are kept as single positional args.
        // Top-level `|%hash` flattening is handled by MakeSlip, which converts
        // a bare Hash into pairs before wrapping in a Slip. A Hash that is already
        // inside a Slip (e.g. from a Capture's positional list) should stay as-is.
        ValueView::Hash(_) => args.push(item.clone()),
        // Every other item's flavour was already finalized by
        // `exec_make_slip_op` when this Slip was built (positional
        // sources containerized, a bare Pair/Hash source promoted to
        // named) — trust it rather than reclassifying by value shape.
        _ => args.push(item.clone()),
    }
}

/// Does this call site carry a `|EXPR` argument-list interpolation?
///
/// ADR-0054 Slice 4: decided once from the compile-time descriptor
/// (`decode_arg_slip_positions`), not by probing the stack for
/// Slip-SHAPED values — a plain argument that merely evaluates to a
/// Slip (`f(@a.Slip)`) must stay eligible for the light-call / OTF
/// caches below. The light-call / OTF caches bind the *compiled* arity
/// directly against the stack, but a `|EXPR` argument spreads into the
/// argument list and so changes that arity. Spreading lives on the slow
/// dispatch path (`spread_call_args_by_syntax`), so a call carrying one
/// must skip those caches.
pub(super) fn stack_args_have_slip(code: &CompiledCode, arg_sources_idx: Option<u32>) -> bool {
    decode_arg_slip_positions(code, arg_sources_idx).is_some()
}

/// [`crate::opcode::arg_descriptor::stack_arg_kinds`].
// Cost: O(a), a = the call's compiled arguments.
#[inline]
pub(crate) fn stack_arg_kinds(code: &CompiledCode, arg_sources_idx: Option<u32>) -> CallArgKinds {
    crate::opcode::arg_descriptor::stack_arg_kinds(code, arg_sources_idx)
}

/// Spread a call's raw arguments by call-site syntax (ADR-0054 S1/S2),
/// not by a value's runtime Slip-shape: only a position the compiler
/// recorded as `|EXPR` (`decode_arg_slip_positions`) spreads. Every other
/// argument -- including one that merely evaluated to a Slip
/// (`f(@a.Slip)`) -- stays exactly one argument, matching Raku (a `Slip`
/// is an ordinary `List` subtype, not a request to spread). This
/// replaces the old runtime-value-shape inference (a Slip flattened
/// unconditionally, regardless of source syntax), which could not
/// distinguish `f(|@a)` from `f(@a.Slip)`.
///
/// `decoded_sources` (from `decode_arg_sources`, over the SAME
/// pre-flatten positions as `arg_sources_idx`) is expanded in lockstep
/// with the returned args, so the two never desync: a spread position
/// has no single traceable rw source, so every runtime argument it
/// expands into gets `None` there.
///
/// ADR-0054 Slice 4: this is the ONE mechanism every call op uses (the
/// statement-call opcodes that once had their own `slip_positions_idx`
/// constant are gone, #9462), which is why the per-position flattening
/// below has exactly one call site and is inlined rather than factored
/// into a separate `append_flattened_call_arg` helper.
/// Binding a Raku parameter hllizes a raw `VMArray`/`VMHash` argument into
/// the `List`/`Hash` over the same storage (ADR-12666). For the method-call
/// opcodes, whose callees bind through several tiers.
// Cost: O(a), a = arguments (one tag probe each); O(a) moves when one is raw.
pub(super) fn hllize_call_args(args: Vec<Value>) -> Vec<Value> {
    if args.iter().any(Value::needs_hllize_for_binding) {
        args.into_iter().map(Value::hllize_for_binding).collect()
    } else {
        args
    }
}

/// [`spread_call_args_by_syntax`] for a caller that keeps the names
/// shared: a call site with no `|` argument (the common one) hands the
/// shared names straight back.
pub(super) fn spread_call_args_by_syntax_shared(
    code: &CompiledCode,
    raw_args: Vec<Value>,
    arg_sources_idx: Option<u32>,
    decoded_sources: Option<(SharedArgNames, bool)>,
) -> (Vec<Value>, Option<SharedArgNames>) {
    let Some((names, true)) = decoded_sources else {
        return (raw_args, decoded_sources.map(|(names, _)| names));
    };
    let (args, sources) =
        spread_call_args_by_syntax(code, raw_args, arg_sources_idx, Some((**names).clone()));
    (args, sources.map(crate::opcode::ArgSourceNames::shared))
}

/// `args` with each `|slip` position the call site's descriptor marks
/// spread into its items, as [`spread_call_args_by_syntax`] spreads
/// them for a call site whose sources are not needed. Allocates only the
/// result.
// Cost: O(a + s), a = arguments, s = the spread items.
pub(super) fn spread_slip_args(
    code: &CompiledCode,
    arg_sources_idx: Option<u32>,
    args: &[Value],
) -> Vec<Value> {
    let descriptor = arg_sources_idx.and_then(|idx| match code.constants[idx as usize].view() {
        ValueView::Array(items, ..) => Some(items),
        _ => None,
    });
    let mut out = Vec::with_capacity(args.len() + 4);
    for (i, arg) in args.iter().enumerate() {
        let slip_at = descriptor
            .as_ref()
            .and_then(|items| items.get(i))
            .is_some_and(arg_source_entry_is_slip);
        match arg.view() {
            ValueView::Slip(items) if slip_at => {
                for item in items.iter() {
                    append_slip_item(&mut out, item);
                }
            }
            _ => out.push(arg.clone()),
        }
    }
    out
}

/// Which of the call site's `slip_sources` the slip at argument `position` is.
// Cost: O(s) once the site is decoded, s = its named slips.
fn slip_source_index(
    code: &CompiledCode,
    arg_sources_idx: Option<u32>,
    position: usize,
) -> Option<usize> {
    decoded_arg_sources(code, arg_sources_idx?)?
        .slip_sources
        .iter()
        .position(|(at, _, _)| *at == position)
}

// Cost: O(a + s), a = arguments, s = items of the slipped arguments.
pub(super) fn spread_call_args_by_syntax(
    code: &CompiledCode,
    raw_args: Vec<Value>,
    arg_sources_idx: Option<u32>,
    decoded_sources: Option<Vec<Option<String>>>,
) -> (Vec<Value>, Option<Vec<Option<String>>>) {
    let Some(slip_at) = decode_arg_slip_positions(code, arg_sources_idx) else {
        // No `|` argument recorded at this call site: nothing spreads.
        return (raw_args, decoded_sources);
    };
    // Size the result once: each slipped Slip contributes its items.
    let spread_len: usize = raw_args
        .iter()
        .enumerate()
        .map(|(i, arg)| match arg.view() {
            ValueView::Slip(items) if slip_at.contains(&i) => items.len(),
            _ => 1,
        })
        .sum();
    let mut args = Vec::with_capacity(spread_len);
    // The per-argument source names exist only when a non-slipped argument
    // names its source; a slipped item never does. Build them on demand so
    // the common `f(|@a)` allocates nothing for them.
    let mut sources: Option<Vec<Option<String>>> = None;
    for (i, arg) in raw_args.into_iter().enumerate() {
        if slip_at.contains(&i) {
            let first = args.len();
            match arg.view() {
                ValueView::Slip(items) => {
                    for item in items.iter() {
                        append_slip_item(&mut args, item);
                    }
                }
                _ => args.push(arg),
            }
            // A named argument out of `|%h` names the slip it came from, so
            // the bind can find its element (`vm_slip_hash_sources`).
            if let Some(n) = slip_source_index(code, arg_sources_idx, i)
                && args[first..].iter().any(Value::is_string_pair_value)
            {
                let sources = sources.get_or_insert_with(|| Vec::with_capacity(spread_len));
                sources.resize(first, None);
                sources.extend(args[first..].iter().map(|item| {
                    item.is_string_pair_value()
                        .then(|| crate::vm::vm_slip_hash_sources::slip_marker(n))
                }));
            }
            if let Some(sources) = sources.as_mut() {
                sources.resize(args.len(), None);
            }
        } else {
            let name = decoded_sources
                .as_ref()
                .and_then(|s| s.get(i))
                .cloned()
                .flatten();
            if name.is_some() && sources.is_none() {
                let mut fresh = Vec::with_capacity(spread_len);
                fresh.resize(args.len(), None);
                sources = Some(fresh);
            }
            args.push(arg);
            if let Some(sources) = sources.as_mut() {
                sources.push(name);
            }
        }
    }
    if let Some(sources) = sources.as_mut() {
        sources.resize(args.len(), None);
    }
    (args, sources)
}

/// Callees whose arguments are **containers by contract**, so the call-site
/// argument auto-FETCH (`auto_fetch_proxy_args`) must not run on them.
///
/// Two closed categories, and nothing else belongs here:
///
/// 1. The control-flow builtins that hand a value straight back out of the
///    routine (`return`/`return-rw`/`leave`) or into an exception
///    (`die`/`fail`). FETCHing there would decontainerize a `Proxy` a
///    routine deliberately returns.
/// 2. The compiler/parser lowerings of **lvalue, bind and container-
///    introspection syntax** (`__mutsu_*`). These are not user routines at
///    all: they are the desugaring of `$o.a = v`, `$o.a[0] = v`,
///    `$o.a[0]:delete`, `@a[0] := v` and `@a[0].VAR`, and each one is
///    *given* the container it is about to write through, install, or
///    describe. `@a[0] := $proxy` in particular must install the `Proxy`
///    itself — ADR-0040 §9 states that a `:=` bind is outside the store
///    boundary that FETCHes — so FETCHing its argument snapshotted the
///    value and the element stopped tracking; and `@a[0].VAR` must see
///    that installed `Proxy` to answer `Proxy` rather than `Scalar`.
///
/// A *user* routine's `is rw` / `is raw` parameter is deliberately NOT
/// handled here: whether an argument keeps its container is a property of
/// the parameter it binds to, not of the callee's name, and that decision
/// is made where the parameter is known (`bind_function_args_values`, the
/// `rw_shared_cell_key` arm).
pub(super) fn callee_takes_arg_containers(name: &str) -> bool {
    matches!(
        name,
        "return-rw"
            // rakudo: `nqp::decont` of a Proxy hands the container back
            // without running its FETCH (AttrX::Mooish's FETCH relies on it).
            | "nqp::decont"
            | "return"
            | "die"
            | "fail"
            | "leave"
            | crate::lvalue_call::ASSIGN_METHOD
            | "__mutsu_temp_method_save"
            | crate::lvalue_call::ASSIGN_CALLABLE
            | crate::lvalue_call::INDEX_ASSIGN_METHOD
            | crate::lvalue_call::INDEX_ASSIGN_METHOD_POS
            | "__mutsu_index_var_meta"
            | "__mutsu_anon_index_var_meta"
    )
}

/// [`crate::opcode::arg_descriptor::arg_sources_name_any`].
// Cost: O(a), a = arguments of the call site.
#[inline]
pub(crate) fn arg_sources_name_any(code: &CompiledCode, arg_sources_idx: Option<u32>) -> bool {
    crate::opcode::arg_descriptor::arg_sources_name_any(code, arg_sources_idx)
}

/// Decode the source half of an argument descriptor. Named arguments use
/// `[FALSE, source]` and native values `[TYPE, source]`, so this helper keeps their source name/slot visible
/// to rw writeback and container-sharing checks.
pub(super) fn decode_arg_source_entry(item: &Value) -> Option<(String, Option<u32>)> {
    match item.view() {
        ValueView::Str(name) => Some((name.to_string(), None)),
        ValueView::Pair(name, val) => {
            let slot = match val.view() {
                ValueView::Int(slot) if slot >= 0 => Some(slot as u32),
                _ => None,
            };
            Some((name.clone(), slot))
        }
        ValueView::Array(items, ..)
            if items.first().is_some_and(|marker| {
                matches!(marker.view(), ValueView::Bool(false) | ValueView::Str(_))
            }) =>
        {
            items.get(1).and_then(decode_arg_source_entry)
        }
        _ => None,
    }
}

/// Positions this call wrote as `|EXPR` (ADR-0054 S1/S2), decoded from the
/// same descriptor array `decode_arg_sources` reads (a `|` position is
/// encoded there as `Value::TRUE`, distinct from `NIL` / `Str(name)` /
/// `Pair(name, Int(slot))`). Positions are pre-flatten: they index the
/// compiled argument list, i.e. exactly the arity the call op carries,
/// before any position's value is spread into zero or more runtime
/// arguments. `None` when there is no descriptor or no `|` argument.
///
/// Inlined down to the `arg_sources_idx` test: a call site with no
/// argument-source table (the common one) answers `None` without a call,
/// and the constant-pool scan that builds the position vector stays
/// outlined.
#[inline]
pub(super) fn decode_arg_slip_positions(
    code: &CompiledCode,
    arg_sources_idx: Option<u32>,
) -> Option<Vec<usize>> {
    let idx = arg_sources_idx?;
    decode_arg_slip_positions_at(code, idx)
}

#[inline(never)]
fn decode_arg_slip_positions_at(code: &CompiledCode, idx: u32) -> Option<Vec<usize>> {
    let ValueView::Array(items, ..) = code.constants[idx as usize].view() else {
        return None;
    };
    // A call site with an argument-source table but no `|` argument (any
    // call passing a named variable) allocates nothing (#12526).
    if !items.iter().any(arg_source_entry_is_slip) {
        return None;
    }
    let positions: Vec<usize> = items
        .iter()
        .enumerate()
        .filter(|(_, item)| arg_source_entry_is_slip(item))
        .map(|(i, _)| i)
        .collect();
    if positions.is_empty() {
        None
    } else {
        Some(positions)
    }
}

#[inline]
pub(super) fn unwrap_var_ref_value(value: Value) -> Value {
    match value.as_varref() {
        Some((_, inner, _)) => inner.clone(),
        None => value,
    }
}

/// [`unwrap_var_ref_value`] for one argument of a call that reaches
/// a built-in, reaching into a named argument too. A call site that may
/// resolve to an imported routine (`LexImportCall`, e.g. after
/// `use NativeCall`) passes `:test($re)` as a `Pair` whose value is
/// `$re`'s captured container cell (`MakeNamedArg`'s write-through
/// capture, for an `is rw` named parameter). A built-in binds no `is rw`
/// named parameter, so it gets the plain value -- `dir(:test($re))`
/// smart-matched each entry against the cell and rejected all of them
/// (the Readline distribution's library probe).
// Cost: O(1).
pub(super) fn unwrap_var_ref_arg(value: Value) -> Value {
    if let ValueView::Pair(key, inner) = value.view()
        && (inner.is_container_ref() || inner.as_varref().is_some())
    {
        let plain = unwrap_var_ref_value(inner.clone()).deref_container();
        return Value::pair(key.to_string(), plain);
    }
    match value.as_varref() {
        Some((_, inner, _)) if inner.is_container_ref() => inner.clone().deref_container(),
        Some((_, inner, _)) => inner.clone(),
        None => value,
    }
}

/// The atomic scalar helpers (`__mutsu_atomic_*_var`, `__mutsu_cas_var`,
/// `__mutsu_cas_add_var`) take their target binding as the first argument.
/// The compiler tags it with the frame slot the call site reaches
/// (`Compiler::emit_atomic_target`), which is how a helper tells an inner
/// `my atomicint $y` from the outer `$y` it shadows (#12006).
// Cost: O(|name|).
fn is_atomic_var_helper(name: &str) -> bool {
    crate::symbol::is_atomic_var_helper_name(name)
}

/// Check if an error is a "method not found" error (as opposed to a
/// multi-dispatch failure or other runtime error). Used by .* to
/// suppress method-not-found but propagate dispatch failures.
pub(super) fn is_method_not_found_error(e: &RuntimeError) -> bool {
    e.is_method_not_found()
}

pub(super) fn rewrite_method_name(method_raw: &str, modifier: Option<&str>) -> String {
    match modifier {
        Some("^") => format!("^{}", method_raw),
        Some("!") => format!("!{}", method_raw),
        _ => method_raw.to_string(),
    }
}

/// The symbol of `name` as the dispatcher names it under `modifier`:
/// `!name` for a private call, `^name` for a meta call, `name` itself
/// otherwise. The prefixed spelling is built and interned once per
/// (modifier, name) and remembered, instead of a `format!` plus an intern
/// on every `self!helper(...)` call.
// Cost: O(1) expected after the first call for a (modifier, name).
pub(super) fn modified_method_sym(modifier: Option<&str>, name: Symbol) -> Symbol {
    let tag = match modifier {
        Some("^") => b'^',
        Some("!") => b'!',
        _ => return name,
    };
    thread_local! {
        static MODIFIED: std::cell::RefCell<rustc_hash::FxHashMap<(u8, Symbol), Symbol>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    MODIFIED.with(|cache| {
        if let Some(sym) = cache.borrow().get(&(tag, name)) {
            return *sym;
        }
        let sym = Symbol::intern(&format!("{}{}", tag as char, name.as_str()));
        cache.borrow_mut().insert((tag, name), sym);
        sym
    })
}

pub(super) fn rewrite_method_name_cow<'a>(
    method_raw: &'a str,
    modifier: Option<&str>,
) -> std::borrow::Cow<'a, str> {
    match modifier {
        Some("^") => std::borrow::Cow::Owned(format!("^{}", method_raw)),
        Some("!") => std::borrow::Cow::Owned(format!("!{}", method_raw)),
        _ => std::borrow::Cow::Borrowed(method_raw),
    }
}

/// The Proxy an argument carries: the argument itself, or the Proxy the
/// variable it was read from holds, tagged with its source (`VarRef`) or in
/// the variable's shared cell (`my $p := Proxy.new(...); f($p)`, #18099).
// Cost: O(1).
pub(super) fn bound_proxy(arg: &Value) -> Option<Value> {
    let inner = arg.unwrap_varref();
    if inner.is_proxy_value() {
        return Some(inner.clone());
    }
    if inner.is_container_ref() {
        let held = inner.deref_container();
        if held.is_proxy_value() {
            return Some(held);
        }
    }
    None
}

/// The `literal_native_args` mask of a call whose native arguments are noted
/// with its argument sources (`&name(...)`).
// Cost: O(n), n = native arguments of the call.
pub(super) fn native_args_mask(code: &CompiledCode, arg_sources_idx: Option<u32>) -> u32 {
    let Some(decode) = arg_sources_idx.and_then(|idx| decoded_arg_sources(code, idx)) else {
        return 0;
    };
    // A `|EXPR` argument moves the positions of the ones after it.
    if decode.has_slip {
        return 0;
    }
    crate::runtime::call_site::native_sources_mask(&decode.names)
}

/// The site's decoded argument-source list, decoded once per constant.
// Cost: O(1) once decoded; O(a) the first time, a = arguments.
pub(super) fn decoded_arg_sources(
    code: &CompiledCode,
    idx: u32,
) -> Option<std::borrow::Cow<'_, crate::opcode::ArgSourceDecode>> {
    code.arg_source_decode(idx as usize, || {
        let ValueView::Array(items, ..) = code.constants[idx as usize].view() else {
            return None;
        };
        let mut slots: Vec<(crate::symbol::Symbol, u32)> = Vec::new();
        let names: Vec<Option<String>> = items
            .iter()
            .map(|item| {
                decode_arg_source_entry(item)
                    // A readonly sigilless term is a value, not a variable
                    // a callee may alias or write back to (ADR-17376); its
                    // `WrapVarRef` passes the value for the same reason.
                    .filter(|(_, slot)| {
                        slot.is_none_or(|slot| !code.readonly_term_slot(slot as usize))
                    })
                    .map(|(name, slot)| {
                        if let Some(slot) = slot {
                            slots.push((crate::symbol::Symbol::intern(&name), slot));
                        }
                        name
                    })
            })
            .collect();
        let natives = items
            .iter()
            .enumerate()
            .filter_map(|(i, item)| {
                let native = crate::opcode::arg_descriptor::arg_source_native_type(item)?;
                Some((i as u32, native))
            })
            .collect();
        Some(crate::opcode::ArgSourceDecode {
            slots,
            has_slip: decode_arg_slip_positions_at(code, idx).is_some(),
            named_maybe_bare: names
                .iter()
                .enumerate()
                .filter_map(|(i, name)| {
                    let (_, var) = name.as_deref()?.split_once('=')?;
                    (var == "_" || var.starts_with('\\')).then(|| (i, Symbol::intern(var)))
                })
                .collect(),
            slip_sources: items
                .iter()
                .enumerate()
                .filter_map(|(i, item)| {
                    let source = arg_source_entry_slip_source(item)?;
                    decode_arg_source_entry(source).map(|(name, slot)| (i, name, slot))
                })
                .collect(),
            names: std::sync::Arc::new(crate::opcode::ArgSourceNames::with_natives(names, natives)),
            names_without_slotted: std::sync::OnceLock::new(),
        })
    })
}

/// Which of the `arity` positional arguments a routine with the parameters
/// `param_defs` takes as the container itself, so a Proxy there is not FETCHed.
// Cost: O(n + p), n = arguments, p = parameters.
fn proxy_args_kept(param_defs: &[crate::ast::ParamDef], arity: usize) -> Vec<bool> {
    let positional = param_defs.iter().filter(|p| !p.named);
    let mut flags: Vec<bool> = positional
        .clone()
        // A method's invocant (a `my method` called as a sub, `STORE SELF,
        // $v`) is the object itself, never read through.
        .map(|p| {
            (p.binds_caller_container() && !p.is_variadic()) || p.is_invocant || p.implicit_invocant
        })
        .collect();
    // A positional arg past the declared ones never binds a container
    // parameter -- except to a variadic `is raw` slurpy (`*@a is raw`,
    // `+@a is raw`), which keeps each element's container (a `Proxy` stays a
    // Proxy in the List).
    // So does a `|c`: the Capture holds the arguments' containers. The binder of
    // a `*@a` reads the Proxy itself, and gives the element a container because
    // of it.
    let raw_slurpy_at = positional.clone().position(|p| {
        (p.is_variadic() && !p.sigilless && p.traits.iter().any(|t| t == "raw"))
            || (p.slurpy
                && !p.onearg
                && (p.sigilless || (p.name.starts_with('@') && !p.double_slurpy)))
    });
    flags.resize(arity, false);
    if let Some(at) = raw_slurpy_at {
        for f in flags.iter_mut().skip(at) {
            *f = true;
        }
    }
    flags
}
