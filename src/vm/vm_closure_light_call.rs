//! The **light closure call** (#8335).
//!
//! `call_compiled_closure_in_unit` pays, on every call of every closure, for
//! what a closure body *might* do: it pushes a full call frame and a caller
//! frame, installs `&?BLOCK`, the callable id, `@_` and the parameters into a
//! fresh env overlay, force-installs the captured bindings a by-name read must
//! see, snapshots the free variables, and on return scans the overlay to write
//! the body's mutations back to the caller. For `-> $a { $a + 1 }` none of that
//! is observable, and it cost ~12k instructions a call against ~4k for the
//! same body as a named sub.
//!
//! This module runs such a body with only what it can observe. Whether a body
//! qualifies is a property of its bytecode, settled once per code object
//! ([`LightClosureShape::of`]): every op must come from a short list of ops
//! that read their operands from the stack, a local slot or the closure's
//! upvalue array and nothing else — no by-name read or write but those below,
//! no call, no other declaration, no control exception, no `$_`. Such a body
//! cannot reach the env overlay, the call frames or the caller's variables, so there is nothing
//! to install, snapshot or write back. What remains is what any value op can
//! still reach indirectly (a user `infix:<+>`, a `.Str` on an object): such a
//! callee runs on its own capture over the caller's env, as a callee of a
//! positional light call does — no frame of the closure's sits between them,
//! since the body has nothing of its own to put in one.
//!
//! The bodies are those of pointy blocks, of WhateverCodes (`* + 1`, whose
//! single `*` is the topic parameter `_`) and of placeholder blocks
//! (`{ $^a + $^b }`) (#13286).
//!
//! A bare word (`Less`, `Int`) is read through its site memo once a full
//! call has filled it, while that memo also holds on the caller's env
//! (`bare_word_memo_env_free`); a `&name(...)` call reaches a captured
//! `my &name` by upvalue; and a core type return spec (`--> Bool:D`) is
//! checked after the body as the full entry checks it.
//!
//! A captured `$` variable the body ends with (`{ $x }`), whose container is
//! handed out, or assigns (`{ $k++ }`, when its capture is the shared cell) is
//! used by name: such a body runs in an env tier of its own over the closure's
//! capture (`LightClosureShape::named_captures`, ADR-23784). So does one that
//! calls a routine by name. A bare block runs light when it is called without
//! an argument and does not mention `$_`.
//!
//! So does one that calls a method, unless every such call is answered by a
//! pure built-in row on an argument (`$s.chars`); see
//! `vm_closure_light_methods`.
//!
//! A `my` scalar the body declares is one more slot, when the slot is the
//! variable's only home (`LightClosureShape::params`, ADR-23196 C0). Such a
//! body runs in an env tier of its own, as a light routine call's does.
//!
//! The call itself is checked too ([`Interpreter::try_call_closure_light`]):
//! the arguments must bind as the light binds (`closure_light_bind`,
//! `closure_light_def_bind`) would bind them, and each bound value must be one
//! `GetLocal` reads straight out of its slot, without the by-name probes it
//! makes for a `Nil` or a container. Anything else declines, and the caller
//! takes the untyped entry.

use super::vm_closure_light_def_bind::{light_def_arg_is_object, light_def_arg_is_plain_value};
use super::vm_closure_light_spread::SpreadArgs;
use super::vm_spec_closure::ClosureSpec;
use super::*;
use crate::light_closure_shape::LightClosureShape;
use crate::opcode::inline_param_admission::InlineParamAdmission;
use crate::value::LightCallLegacy;
use std::borrow::Cow;

/// How a qualifying call's arguments bind (`try_call_closure_light`).
#[derive(Clone, Copy)]
pub(super) enum LightBind<'a> {
    /// A bare-identifier signature: `closure_light_bind`'s item binding.
    Legacy,
    /// A plain `ParamDef` signature: `closure_light_def_bind`'s.
    Def(&'a [crate::vm::LightDefParam]),
    /// `$^name` placeholders: the general binder's `ParamDef` path, which
    /// itemizes each as a plain `$x` (#13286).
    Placeholders,
    /// A single-`*` WhateverCode's topic parameter `_`, bound as the argument
    /// is (#13286).
    Topic,
}

/// A call `closure_light_admits` let through.
struct LightAdmission<'a> {
    bind: LightBind<'a>,
    /// The captured variables by upvalue index (`light_upvalues`).
    upvalues: Cow<'a, [Option<Value>]>,
    /// The closure has a return spec, to check on the way out.
    returns: bool,
    /// The call needs an env tier of its own that holds its parameters: the
    /// body calls a method that looks at names, or the caller holds a
    /// container under a parameter's name.
    needs_names: bool,
    /// A parameter has a `where` clause to run before the body.
    runs_wheres: bool,
    /// The parameters bound to the argument's container
    /// (`vm_closure_light_terms`).
    terms: u64,
}

/// Make `frame`, the env of a call of `data`, resolve a lexical through the
/// closure's capture ahead of the callers, as `call_compiled_closure_in_unit`
/// does. An argument's container is looked up with static links suppressed, so
/// the captured variables the body passes on are the frame's own entries.
// Cost: O(s), s = captured variables passed as containers or used by name.
fn link_closure_capture(
    frame: &mut crate::env::Env,
    data: &crate::value::SubData,
    shape: &LightClosureShape,
) {
    frame.set_capture_fallback(data.env.capture_view());
    frame.mark_outer_is_capture();
    for sym in shape
        .sourced_captures
        .iter()
        .chain(shape.named_captures.iter())
        .chain(shape.captured_receivers.iter())
    {
        if let Some(value) = data.env.get_sym(*sym) {
            frame.insert_sym(*sym, value.clone());
        }
    }
    // A bare block has a `$_` of its own, the enclosing one when it is called
    // without an argument; a callee's `CALLER::<$_>` finds it there. Its `$!`
    // is the enclosing scope's as well.
    if shape.bare {
        for sym in [crate::symbol::wk::topic(), crate::symbol::wk::error_var()] {
            if let Some(value) = data.env.get_sym(sym) {
                frame.insert_sym(sym, value.clone());
            }
        }
    }
}

/// Whether `arg` is a Pair handed over as a positional, which a `$` parameter
/// binds as it is.
// Cost: O(1).
fn is_positional_pair(arg: &Value) -> bool {
    !arg.is_varref() && matches!(arg.view(), ValueView::ValuePair(..))
}

/// `data` and its body, when the light call can run that body for the
/// arguments `args` as they lie on the stack.
// Cost: O(1) after the body's first call.
pub(super) fn light_closure_of(
    data: &crate::gc::Gc<crate::value::SubData>,
    args: &[Value],
) -> Option<(
    crate::gc::Gc<crate::value::SubData>,
    std::sync::Arc<CompiledCode>,
)> {
    let cc = data.compiled_code.as_ref()?;
    if let [arg] = args
        && super::vm_closure_topic_twin::takes_topic(data, cc)
        && !Interpreter::is_callsite_line_marker(arg)
    {
        // A warning about an undefined topic names the variable it is.
        let topic = arg.unwrap_varref();
        if topic.is_nil() || topic.is_package_value() {
            return None;
        }
        let twin = super::vm_closure_topic_twin::topic_call_code(data, cc)?;
        return Some((data.clone(), twin));
    }
    cc.light_closure_shape
        .get_or_init(|| LightClosureShape::of(cc))
        .as_ref()?;
    Some((data.clone(), cc.clone()))
}

impl Interpreter {
    /// Run the closure `data` light (see the module doc), or answer `None`
    /// with nothing changed when the body or the call does not qualify.
    /// `loop_item`: the caller is a loop, which runs a body that calls methods
    /// itself for less than a frame costs.
    // Cost: O(p + u), p = parameters, u = upvalues the body reads; plus the
    // body itself, and O(e) for the e elements a slurpy packs.
    pub(super) fn try_call_closure_light(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        args: &[Value],
        compiled_fns: &CompiledFns,
        loop_item: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let sources = self.dispatch.pending_call_arg_sources();
        let sources_any = sources.is_some_and(|sources| {
            sources.len() == args.len() && sources.iter().any(Option::is_some)
        });
        let how = (sources_any, loop_item, false);
        self.call_closure_light_with(data, cc, args, compiled_fns, how)
    }

    /// [`Self::try_call_closure_light`], told whether the call's site knows a
    /// variable among `args` (`sources_any`), and whether `args` has the
    /// primers of a `.assuming`-made closure in place (`primed`).
    // Cost: as `try_call_closure_light`.
    pub(super) fn call_closure_light_with(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        args: &[Value],
        compiled_fns: &CompiledFns,
        (sources_any, loop_item, primed): (bool, bool, bool),
    ) -> Option<Result<Value, RuntimeError>> {
        let shape = cc
            .light_closure_shape
            .get_or_init(|| LightClosureShape::of(cc));
        let shape = shape.as_ref()?;
        // Only a loop knows the container of the element it hands over.
        if shape.lists_topic && !loop_item {
            return None;
        }
        #[cfg(feature = "jit")]
        if loop_item
            && !matches!(cc.jit.leaf.cell.get(), Some(None))
            && let Some(answer) = self.try_cell_leaf(data, cc, shape, (args, true))
        {
            return Some(Ok(self.cell_leaf_item(cc, answer)));
        }
        let param_syms = data.param_name_syms();
        // A destructured argument (`.map(-> ($a, $b) {...})`) is taken apart
        // into one value per slot.
        let parts = param_syms.light_parts_params.as_ref();
        let spread = match parts {
            Some(parts) => Some(SpreadArgs::parts(parts, args)?),
            None => None,
        };
        // So are the arguments of a `|c` the body only computes with: the
        // loop does not say which container each is.
        let capture = param_syms
            .light_slurpy_params
            .as_ref()
            .filter(|slurpy| slurpy.capture && shape.computes_with_capture);
        let spread = match capture {
            Some(slurpy) => Some(SpreadArgs::capture_values(slurpy, args)?),
            None => spread,
        };
        // And those a `+@x` or `*@x` packs. Whether each came bare is the call
        // site's to know, so a `*@x` body that can observe it declines.
        let packed = param_syms
            .light_slurpy_params
            .as_ref()
            .filter(|slurpy| !slurpy.capture && (slurpy.onearg || !slurpy.exposed));
        let spread = match packed {
            Some(slurpy) => Some(SpreadArgs::slurp(self, slurpy, args, false)?),
            None => spread,
        };
        let laid_out = parts
            .map(|parts| &*parts.params)
            .or(capture.or(packed).map(|slurpy| &*slurpy.params));
        let args = spread.as_deref().unwrap_or(args);
        if loop_item && !shape.param_method_sites.is_empty() {
            self.note_light_method_rows(cc, shape, args);
        }
        let admitted = self.closure_light_admits(
            data,
            cc,
            shape,
            param_syms,
            (args, laid_out),
            // A call whose site knows a variable among the arguments hands over
            // their values; only a loop's items are the containers.
            (sources_any, loop_item || !sources_any, primed),
        )?;
        // A loop binds the parameters of a body that calls methods by name for
        // less than an env tier costs, but not those of a list of variables.
        // One with a `\x` has no such loop: its elements take the full call.
        if loop_item && admitted.needs_names && shape.list_items.is_empty() && admitted.terms == 0
            || laid_out
                .is_some_and(|params| params.iter().any(crate::vm::LightDefParam::aliases_arg))
        {
            return None;
        }
        let base = self.bind_closure_light(
            (admitted.bind, admitted.terms),
            args.len(),
            (cc.locals.len(), shape.first_param),
            |_, i| args[i].clone(),
        )?;
        Some(self.run_closure_light(data, cc, shape, &admitted, base, compiled_fns))
    }

    /// The `CallOnValue` door: the target is `stack[start - 1]` and the
    /// arguments `stack[start..]`. On `Some`, both are consumed; `None` leaves
    /// the stack as it was, for the ordinary value call. Running here, before
    /// the call site decodes its argument sources, is what spares a light call
    /// that decode: such a body binds no `is rw` parameter, so nothing reads
    /// them.
    // Cost: O(p + u + a), as `try_call_closure_light`, a = the call site's
    // argument descriptors plus the items a `|slip` argument spreads into.
    pub(super) fn try_value_call_closure_light(
        &mut self,
        code: &CompiledCode,
        start: usize,
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        let callee_at = start.checked_sub(1)?;
        let ValueView::Sub(data) = self.stack.get(callee_at)?.view() else {
            return None;
        };
        let (data, cc) = light_closure_of(&data, self.stack.get(start..)?)?;
        let site = (start, callee_at);
        self.call_closure_light_at(code, data, cc, site, arg_sources_idx, compiled_fns)
    }

    /// The `CallOnCodeVar` door: `callee` is what the site's `&name` binding
    /// holds, and the arguments are `stack[start..]`. As
    /// [`Self::try_value_call_closure_light`] otherwise.
    // Cost: as `try_value_call_closure_light`.
    pub(super) fn try_code_var_closure_light(
        &mut self,
        code: &CompiledCode,
        callee: &Value,
        start: usize,
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Sub(data) = callee.view() else {
            return None;
        };
        let (data, cc) = light_closure_of(&data, self.stack.get(start..)?)?;
        let site = (start, start);
        self.call_closure_light_at(code, data, cc, site, arg_sources_idx, compiled_fns)
    }

    /// Call the closure `data` with `stack[start..]`, leaving the stack at
    /// `keep` values.
    // Cost: as `try_value_call_closure_light`.
    pub(super) fn call_closure_light_at(
        &mut self,
        code: &CompiledCode,
        data: crate::gc::Gc<crate::value::SubData>,
        cc: std::sync::Arc<CompiledCode>,
        (start, keep): (usize, usize),
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        let shape = cc.light_closure_shape.get()?.as_ref()?;
        // The checks the value call makes on the way to the compiled closure
        // entry: a wrapped closure runs its wrappers, a multi's dispatcher
        // value dispatches, and an assignment through the call wants the
        // container the untyped entry hands back.
        // A parenthesized call without arguments (`f()`) carries the
        // callsite-line marker, which the general path strips.
        let marked = self.stack[start..]
            .last()
            .is_some_and(Self::is_callsite_line_marker);
        let end = self.stack.len() - usize::from(marked);
        let arity = end - start;
        if self.in_lvalue_assignment
            || data.is_decl_expr_thunk
            || self.has_wrap_chain(&data)
            || data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            || (arity > 0 && Self::sub_multi_method_dispatcher_name(&data).is_some())
        {
            return None;
        }
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        if !data.assumed_positional.is_empty() {
            if kinds.named || kinds.slip {
                return None;
            }
            let any = crate::vm::vm_call_helpers::arg_sources_name_any(code, arg_sources_idx);
            let result =
                self.try_primed_closure_light(&data, &cc, start..end, any, compiled_fns)?;
            self.stack.truncate(keep);
            return Some(result);
        }
        // A body that only computes on machine integers needs no frame.
        #[cfg(feature = "jit")]
        if !kinds.named
            && !matches!(cc.jit.leaf.int.get(), Some(None))
            && let Some(value) =
                self.try_int_leaf_closure(&data, &cc, shape, (&self.stack[start..end], kinds.slip))
        {
            self.stack.truncate(keep);
            return Some(Ok(value));
        }
        #[cfg(feature = "jit")]
        if !kinds.named
            && !kinds.slip
            && !matches!(cc.jit.leaf.cell.get(), Some(None))
            // `f($v)` of `{ $v = 5; $_ + 1 }` reads what it has written.
            && !(shape.topic_read_after_effect
                && (crate::vm::vm_call_helpers::arg_sources_name_any(code, arg_sources_idx)
                    || !self.stack[start..end]
                        .iter()
                        .all(super::vm_closure_topic_twin::topic_has_no_container)))
            && let Some(answer) =
                self.try_cell_leaf(&data, &cc, shape, (&self.stack[start..end], false))
        {
            self.stack.truncate(keep);
            return Some(Ok(answer.value));
        }
        let param_syms = data.param_name_syms();
        let fill = param_syms.light_fill_params.as_ref();
        if kinds.named && (fill.is_none() || kinds.slip) {
            return None;
        }
        // An argument spread, filled in, taken apart or packed goes into a
        // copy: the stack stays as it was until the call is admitted.
        let spread = SpreadArgs::lay_out(
            self,
            code,
            param_syms,
            (start, end),
            (kinds.slip, arg_sources_idx),
            shape.computes_with_capture,
        )?;
        let spread = match spread {
            Some(spread) => Some(spread),
            None => {
                let params = param_syms.light_call_params.as_deref();
                match super::vm_closure_light_terms::container_terms(params, shape) {
                    0 => None,
                    terms => {
                        Some(self.light_term_args(terms, code, (start, end), arg_sources_idx)?)
                    }
                }
            }
        };
        let laid_out = match (fill, &param_syms.light_parts_params) {
            (Some(fill), _) if !kinds.slip => Some(&*fill.params),
            (None, Some(parts)) => Some(&*parts.params),
            (None, None) => param_syms.light_slurpy_params.as_ref().map(|s| &*s.params),
            _ => None,
        };
        let sources_any = crate::vm::vm_call_helpers::arg_sources_name_any(code, arg_sources_idx);
        // `f($v)`: the list a body makes of its topic holds `$v`'s container.
        if shape.lists_topic
            && (sources_any
                || !self.stack[start..end]
                    .iter()
                    .all(super::vm_closure_topic_twin::topic_has_no_container))
        {
            return None;
        }
        if shape.topic_param
            && !self.topic_value_serves(&cc, shape, &self.stack[start].clone(), sources_any)
        {
            return None;
        }
        let mut admitted = self.closure_light_admits(
            &data,
            &cc,
            shape,
            param_syms,
            (
                spread.as_deref().unwrap_or(&self.stack[start..end]),
                laid_out,
            ),
            // Of a call laid out for another signature, which argument is a
            // variable is lost.
            (sources_any, laid_out.is_none() && !kinds.slip, false),
        )?;
        if super::vm_closure_topic_twin::callee_may_name_topic(shape) && !admitted.needs_names {
            if !self.light_params_can_be_named(&data, &cc) {
                return None;
            }
            admitted.needs_names = true;
        }
        if spread.is_some()
            && let LightBind::Def(params) = admitted.bind
            && params.iter().any(crate::vm::LightDefParam::aliases_arg)
        {
            return None;
        }
        let base = match &spread {
            Some(args) => self.bind_closure_light(
                (admitted.bind, admitted.terms),
                args.len(),
                (cc.locals.len(), shape.first_param),
                |_, i| args[i].clone(),
            )?,
            None => self.bind_closure_light(
                (admitted.bind, admitted.terms),
                arity,
                (cc.locals.len(), shape.first_param),
                |me, i| me.stack[start + i].clone(),
            )?,
        };
        self.stack.truncate(keep);
        drop(spread);
        // The closure entry's own unit switch (`call_compiled_closure_with_topic`)
        // and `use fatal` scope (`call_compiled_closure_at`).
        let unit = self.io.unit_of_source_sym(data.source_file);
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let mut guard = crate::vm::vm_call_state_guard::PragmaGuard::new(self);
        guard.module.fatal_mode = data.captured_fatal_mode;
        guard.module.lexical_fatal_mode = data.captured_fatal_mode;
        // The caller's topic is not where the `$_` this frame names came from
        // (`call_compiled_closure_with_topic`).
        let topic_source = (shape.topic_param && admitted.needs_names)
            .then(|| guard.topic_state.take_topic_source());
        let result = guard.run_closure_light(&data, &cc, shape, &admitted, base, compiled_fns);
        if let Some(saved) = topic_source {
            guard.topic_state.restore_topic_source(saved);
        }
        drop(guard);
        self.current_unit = saved_unit;
        Some(result)
    }

    /// Whether one of the `LexImportBuiltinOp` prefixes in the light body is
    /// live: an import set of the op's own chain binds a dispatcher for its
    /// operator, which the prefix would then run the op through. The same
    /// probe the prefix makes (`exec_lex_import_builtin_op_site`); false at
    /// once while no import set in the process binds an operator.
    // Cost: O(1) while no set binds an operator; else O(n * c), n = the
    // body's prefixed ops, c = the chain's import sets.
    fn light_body_has_live_operator_import(&self, cc: &CompiledCode) -> bool {
        if !crate::runtime::lexical_operator_import_flag::operator_import_possible()
            || self.module.lexical_imports.read().operator_sets.is_empty()
        {
            return false;
        }
        cc.ops.iter().any(|op| {
            let OpCode::LexImportBuiltinOp {
                chain_idx,
                name_idx,
            } = op
            else {
                return false;
            };
            // NativeCall's `[ ]` is a few routines over a `CArray`.
            if self
                .module
                .lex_import_site_takes_carrays_only(cc, *chain_idx, *name_idx)
            {
                return false;
            }
            cc.lexical_import_chains
                .get(*chain_idx as usize)
                .and_then(|chain| {
                    self.lexical_import_operator_binding(chain, cc.const_sym(*name_idx))
                })
                .is_some_and(|binding| {
                    matches!(
                        binding,
                        crate::runtime::lexical_imports::LexicalImport::Code(value)
                            if crate::runtime::lexical_imports::is_builtin_operator_dispatcher(&value)
                    )
                })
        })
    }

    /// Whether the call qualifies, and how its arguments bind. Reads only.
    /// `filled`: the signature `args` were laid out for (`SpreadArgs::fill`).
    /// `terms_bound`: the arguments of `\x` parameters are the containers.
    /// `primed`: `args` has the closure's positional primers in place.
    fn closure_light_admits<'p>(
        &self,
        data: &'p crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        param_syms: &'p crate::value::ParamNameSyms,
        (args, filled): (&[Value], Option<&'p [crate::vm::LightDefParam]>),
        (sources_any, terms_bound, primed): (bool, bool, bool),
    ) -> Option<LightAdmission<'p>> {
        // A light frame can't join a `start` task's chain of parkable frames
        // (`claim_task_root`), nor be the task's root frame, so an `await`
        // below it would hold the thread, and a `take` below it could not
        // suspend the pull.
        let park = &self.async_state.task_park;
        if park
            .root
            .as_ref()
            .is_some_and(|root| root.sub_id == data.id)
            || (!park.active.is_empty() && self.may_join_chain(&data.param_defs, cc, cc))
        {
            return None;
        }
        // Per-process latches the slot read and the upvalue read consult by
        // name once set, and the lvalue context a `GetLocal` serves a
        // container for.
        //
        // Whether a slot read has to look past the slot is a fact of the
        // variable's NAME, so only a closure one of whose own variables could be
        // such a variable declines, as `GetLocal`'s fast path decides
        // (#12120). Declining for the whole process sent every closure call in
        // a program that loaded a module with one `my atomicint` (Cro's
        // `$current-id`) through the general call, ~12x the cost (#9170).
        if (crate::local_read_names::any()
            && (cc
                .locals
                .iter()
                .any(|name| crate::local_read_names::possible(name))
                || cc
                    .upvalue_syms
                    .iter()
                    .any(|name| name.with_str(crate::local_read_names::possible))))
            || (shape.lex_import_ops && self.light_body_has_live_operator_import(cc))
            || !self.lexicals.escaping_our_lexical_names.is_empty()
            || !(primed || data.assumed_positional.is_empty())
            || !data.assumed_named.is_empty()
            || args.len() != shape.params as usize
            || (shape.bare && !(data.is_bare_block && args.is_empty()))
            || (shape.routine && !Self::light_routine_admits(data))
        {
            return None;
        }
        // A declared `my` lives in its slot alone only while nothing in the
        // process keeps something under its name (`env_free_decl_slot`).
        for slot in (0..cc.locals.len()).filter(|&s| shape.arg_of_slot(s as u32).is_none()) {
            if !self.env_free_name_checks(cc, &cc.locals[slot], slot, (false, false)) {
                return None;
            }
        }
        let needs_names = !self.light_method_rows_answer(cc, shape, args);
        if needs_names && shape.topic_param && !Self::topic_methods_stay_light(cc, shape) {
            return None;
        }
        if (shape.uses_capture_env() || needs_names) && !self.light_params_can_be_named(data, cc) {
            return None;
        }
        if shape.reads_self && !data.fixtures.as_ref().is_some_and(|f| f.invocant.is_some()) {
            return None;
        }
        // A variable the body uses by name must be in the capture, and one it
        // writes as the shared cell: a store to a captured value would have to
        // be copied back.
        if !shape.named_captures.iter().all(|sym| {
            data.env.get_sym(*sym).is_some_and(|v| {
                !v.is_proxy_value()
                    && (v.is_container_ref() || !shape.written_captures.contains(sym))
            })
        }) {
            return None;
        }
        if !shape
            .captured_receivers
            .iter()
            .all(|sym| data.env.get_sym(*sym).is_some_and(Value::is_container_ref))
        {
            return None;
        }
        let upvalues = self.light_upvalues(data, cc, shape)?;
        // A list the body makes of a captured variable holds its cell.
        if !shape.list_upvalues.iter().all(
            |&index| matches!(upvalues.get(index as usize), Some(Some(v)) if v.is_container_ref()),
        ) {
            return None;
        }
        // A `&name(...)` callee is called by index only when it is a plain
        // code value: a `multi` family's dispatcher is re-resolved by name.
        for &(index, name_idx) in shape.code_var_upvalues.iter() {
            let Some(Some(callee)) = upvalues.get(index as usize) else {
                return None;
            };
            let callee = callee.clone().into_deref();
            if !matches!(callee.view(), ValueView::Sub(_))
                || Self::is_family_dispatcher_of(
                    &callee,
                    crate::vm::vm_value_helpers::const_str(cc, name_idx),
                )
            {
                return None;
            }
        }
        if !(shape.lexical_calls.is_empty() || self.light_lexical_calls_resolve(shape)) {
            return None;
        }
        // A bare word reads its site memo, which must answer the same on the
        // caller's env as on the closure's own (`bare_word_memo_env_free`);
        // until the full entry has filled it, the call takes that entry.
        if !shape
            .bare_words
            .iter()
            .all(|&idx| self.bare_word_memo_env_free(cc, idx, &data.env))
        {
            return None;
        }
        // A `GetLocalDeferred` of a slot holding `Any` boxes the slot by name
        // (`exec_get_local_deferred_op`).
        if shape.deferred_slots != 0
            && args.iter().enumerate().any(|(i, arg)| {
                shape.deferred_slots & (1u64 << i) != 0 && arg.unwrap_varref().is_any_type_object()
            })
        {
            return None;
        }
        // A return spec (the block's own `--> Bool:D`, or one captured from
        // the enclosing routine) applies to the block's value: a core type
        // spec is checked after the light body as the untyped entry checks
        // it (`light_return_spec`); any other spec takes that entry.
        let returns = match data.env.get_sym(crate::symbol::well_known::return_type()) {
            Some(spec) if self.light_return_spec(spec).is_none() => return None,
            spec => spec.is_some(),
        };
        // A routine's placeholders share its `@_`, and its bare `$x` checks
        // the implicit `Any`: only a parameter's definition answers for it.
        let bind = if shape.topic_param {
            LightBind::Topic
        } else if param_syms.light_bindable && !shape.routine {
            LightBind::Legacy
        } else {
            match param_syms.light_call_legacy.filter(|_| !shape.routine) {
                Some(LightCallLegacy::Placeholders) => LightBind::Placeholders,
                Some(LightCallLegacy::Topic) if cc.is_whatever_code => LightBind::Topic,
                Some(LightCallLegacy::Topic) => return None,
                None => LightBind::Def(match filled {
                    Some(params) => params,
                    None => param_syms
                        .light_def_params
                        .as_deref()
                        .or(param_syms.light_call_params.as_deref())?,
                }),
            }
        };
        // The parameters are the frame, in order.
        let arity = match bind {
            _ if shape.topic_param => 1,
            LightBind::Def(params) => params.len(),
            _ => param_syms.params.len(),
        };
        if arity != args.len() {
            return None;
        }
        // The body runs on the caller's env overlay, so a container the caller
        // holds under a parameter's name (a `for @a` loop's `$_` cell, under a
        // WhateverCode's `_`; a caller's own `$n` handed to `-> $n`) is one this
        // frame's slot does not hold: the env/slot invariant `GetLocal` reads
        // the slot under (ADR-0097 §15) would not hold. Naming the parameters
        // in an env tier of the call's own hides it.
        let mut names_params = false;
        // A block's topic slot has a name of its own, which no env holds.
        for i in (0..arity).filter(|_| !shape.topic_param) {
            let sym = match bind {
                LightBind::Def(params) => params[i].sym(),
                _ => param_syms.params[i],
            };
            if cc.local_sym(i) != Some(sym) {
                return None;
            }
            if self.env().overlay_get_sym(sym).is_some_and(|v| {
                matches!(
                    v.view(),
                    ValueView::ContainerRef(_) | ValueView::Proxy { .. }
                )
            }) {
                // One the body stores into would leave the tier's entry behind.
                if shape.written_params & (1u64 << i) != 0
                    || !self.light_params_can_be_named(data, cc)
                {
                    return None;
                }
                names_params = true;
            }
        }
        if shape.written_params != 0 && !self.light_copies_take_stores(cc, shape, &bind) {
            return None;
        }
        let mut runs_wheres = false;
        let mut terms = 0;
        if let LightBind::Def(params) = bind {
            terms = super::vm_closure_light_terms::container_terms(Some(params), shape);
            if terms != 0 && !Self::light_terms_are_lean(cc, shape, terms) {
                if !self.light_params_can_be_named(data, cc) {
                    return None;
                }
                names_params = true;
            }
        }
        if let LightBind::Def(params) = bind
            && params.iter().any(crate::vm::LightDefParam::checked)
        {
            // A clause reads its variables by name, from the closure's scope.
            if !self.light_params_can_be_named(data, cc) {
                return None;
            }
            runs_wheres = true;
        }
        let admitted = match bind {
            // `closure_light_def_bind`'s argument gate, less its source-name
            // half for a plain parameter: a source hands a plain parameter
            // the caller variable's type constraint, which only an assignment
            // reads, and the body assigns nothing. An `is raw` parameter
            // aliases the variable itself, which a callee the body reaches
            // (a user `infix:<+>`) could write between two reads.
            // An instance or a type object binds as well when the parameter
            // checks no implicit `Any` (a block's), as `self` handed to a
            // pointy block does.
            LightBind::Def(params) => {
                let types = if params.iter().any(|p| p.user_type().is_some()) {
                    Some(self.light_closure_type_keys(data, cc)?)
                } else {
                    None
                };
                let value_params = shape.value_params;
                // An object's own code may store into the variable a `\a` is.
                if value_params.read_after_operator
                    && !upvalues
                        .iter()
                        .flatten()
                        .all(|v| light_def_arg_is_plain_value(&v.clone().deref_container()))
                {
                    return None;
                }
                params.iter().zip(args).enumerate().all(|(i, (p, a))| {
                    if i < 64 && terms & (1u64 << i) != 0 {
                        return terms_bound && self.light_term_admits(p, a, cc);
                    }
                    if p.sigilless() {
                        return value_params.slots & (1u64 << i) != 0
                            && light_def_arg_is_plain_value(a)
                            && p.nominal()
                                .is_none_or(|n| self.light_nominal_admits(n.name(), n.admits(a)));
                    }
                    if p.copy() && a.unwrap_varref().is_nil() {
                        return false;
                    }
                    // The parameters are the signature's, in order
                    // (`light_call_param`).
                    if p.user_type().is_some() {
                        return (light_def_arg_is_object(a) || light_def_arg_is_plain_value(a))
                            && types
                                .as_ref()
                                .and_then(|keys| keys.get(i)?.as_ref())
                                .is_some_and(|key| {
                                    self.light_nominal_arg_admitted(key, a)
                                        || key.inline.is_some_and(|inline| {
                                            super::vm_core_coercion::converts(
                                                inline,
                                                &super::vm_call_light::arg_binding_value(a),
                                            )
                                        })
                                });
                    }
                    if p.capture() {
                        return true;
                    }
                    if p.callable() {
                        return a.is_sub_value();
                    }
                    if let Some(sigil) = p.aggregate() {
                        return self.light_call_takes_aggregate(p, sigil, a);
                    }
                    p.nominal()
                        .is_none_or(|n| self.light_nominal_admits(n.name(), n.admits(a)))
                        && if p.implicit_any() {
                            light_def_arg_is_plain_value(a)
                                && !super::vm_call_light::light_arg_any_needs_lookup(a)
                        } else {
                            light_def_arg_is_plain_value(a)
                                || light_def_arg_is_object(a)
                                || is_positional_pair(a)
                        }
                }) && !(sources_any && params.iter().any(crate::vm::LightDefParam::aliases_arg))
            }
            // A placeholder takes the general binder's `ParamDef` path, as
            // a plain `$` parameter does above (a block's `Mu` parameter, so
            // a Junction binds whole and declines here only as a non-plain
            // value).
            LightBind::Placeholders => args
                .iter()
                .all(|a| light_def_arg_is_plain_value(a) || is_positional_pair(a)),
            // `closure_light_bind`'s. A Junction binds whole there as well.
            LightBind::Legacy => !args
                .iter()
                .any(|a| matches!(a.unwrap_varref().view(), ValueView::Pair(..))),
            // A WhateverCode's `_` is `Any`-typed: the full entry autothreads
            // a Junction over the call, which the light call does not do.
            LightBind::Topic => !args.iter().any(|a| {
                matches!(
                    a.unwrap_varref().view(),
                    ValueView::Pair(..) | ValueView::Junction { .. }
                )
            }),
        };
        admitted.then_some(LightAdmission {
            bind,
            upvalues,
            returns,
            needs_names: needs_names || names_params || runs_wheres,
            runs_wheres,
            terms,
        })
    }

    /// Whether the call may run in an env tier of its own over the closure's
    /// capture: the outer scope of these closures is not the capture alone
    /// (`call_compiled_closure_in_unit`).
    // Cost: O(1).
    fn light_params_can_be_named(&self, data: &crate::value::SubData, cc: &CompiledCode) -> bool {
        !(cc.static_name_lookup
            || data.env.is_activation_capture()
            || data.env.is_eval_unit_capture())
    }

    /// Whether each parameter the body stores into is an `is copy` one whose
    /// name nothing in the process keeps something under, so that the store
    /// stays in the slot, as a declared `my`'s does.
    // Cost: O(p) expected, p = the closure's parameters.
    fn light_copies_take_stores(
        &self,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        bind: &LightBind<'_>,
    ) -> bool {
        let LightBind::Def(params) = bind else {
            return false;
        };
        (0..params.len())
            .filter(|i| shape.written_params & (1u64 << i) != 0)
            .all(|i| {
                params[i].copy()
                    && self.env_free_name_checks(cc, &cc.locals[i], i, (false, false))
                    // A typed one's record is the call's own.
                    && (params[i].nominal().is_some()
                        || !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(
                            params[i].sym(),
                        ))
            })
    }

    /// Whether every frame-lexical call of the light body resolves without a
    /// name: this interpreter has derived the routine, and no wrapper is
    /// installed under its name (`exec_frame_lexical_call` steps aside for
    /// both, to the name-keyed dispatch, which the light frame's env would
    /// answer from the caller's scope instead of the closure's).
    // Cost: O(r), r = the body's frame-lexical callees (one hashed probe each,
    // plus the wrap table's read lock while any routine is wrapped).
    fn light_lexical_calls_resolve(&self, shape: &LightClosureShape) -> bool {
        let wrapped = self.dispatch.any_routine_wrapped();
        shape.lexical_calls.iter().all(|r| {
            // A routine that reads or writes a free variable resolves it
            // through the env of the frame calling it, and the light frame
            // has none of its own: `my sub twice { $p * 2 }` called from a
            // light closure would read whichever `$p` the caller's env holds.
            self.lexicals
                .frame_lexical_routines
                .get(r)
                .is_some_and(|target| {
                    target.cf.code.free_var_syms.is_empty()
                        && target.cf.code.free_var_writes.is_empty()
                        && target.cf.code.free_var_container_writes.is_empty()
                })
                && !(wrapped && self.routine_is_wrapped(r.name.as_str()))
        })
    }

    /// Open the closure's frame and bind the arguments into it. A value
    /// `GetLocal` would not read straight out of its slot declines (the frame
    /// is closed again), before anything else is touched.
    fn bind_closure_light(
        &mut self,
        (bind, terms): (LightBind<'_>, u64),
        arity: usize,
        (num_locals, first_param): (usize, u32),
        arg_at: impl Fn(&Self, usize) -> Value,
    ) -> Option<crate::runtime::locals::CallerFrame> {
        let base = self.locals.push_frame(num_locals);
        for i in 0..arity {
            let arg = arg_at(self, i);
            // A `\x` is the container, or the value, that it was given.
            if i < 64 && terms & (1u64 << i) != 0 {
                self.locals[first_param as usize + i] = arg;
                continue;
            }
            let val = match bind {
                LightBind::Def(params) if params[i].aggregate().is_some() => {
                    super::vm_light_aggregate_params::light_aggregate_value(arg)
                }
                LightBind::Def(params) => {
                    let arg = params[i]
                        .user_type()
                        .and_then(|name| name.with_str(InlineParamAdmission::of))
                        .and_then(|inline| {
                            super::vm_core_coercion::converted(
                                inline,
                                &super::vm_call_light::arg_binding_value(&arg),
                            )
                        })
                        .unwrap_or(arg);
                    let mode = match params[i].user_type() {
                        Some(name) if self.user_type_skips_item_wrap_sym(name) => {
                            crate::vm::ScalarParamBind::Decont
                        }
                        Some(_) => crate::vm::ScalarParamBind::Itemize,
                        None => params[i].bind(),
                    };
                    crate::vm::vm_scalar_param_bind::apply_scalar_param_bind(mode, arg)
                }
                LightBind::Placeholders => Self::itemize_scalar_store_value(arg),
                LightBind::Legacy => Self::itemize_scalar_store_value(
                    crate::runtime::types::unwrap_varref_value(arg).hllize_for_binding(),
                ),
                LightBind::Topic => {
                    crate::runtime::types::unwrap_varref_value(arg).hllize_for_binding()
                }
            };
            if !val.is_plain_local_read() {
                self.locals.pop_frame(base);
                return None;
            }
            self.locals[first_param as usize + i] = val;
        }
        Some(base)
    }

    fn run_closure_light(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        admitted: &LightAdmission<'_>,
        locals_base: crate::runtime::locals::CallerFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        // GC safepoint (§9.2a `call`): this path skips `push_call_frame`.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        // What the binders consume on every call, so a later writeback in the
        // caller's frame cannot pick this call's sources up.
        self.coherence.pending_rw_writeback_sources.clear();
        self.dispatch.discard_pending_call_arg_sources();
        self.dispatch.call_arg_source_slots.clear();

        // The specializing tier's body, when the closure has one (ADR-23196
        // C2): before there is a frame, or inside it for a body that calls.
        // A run it stopped continues in the frame below.
        let params = shape.params as usize;
        let upvalues = &admitted.upvalues;
        // One expression over the parameters and captures is left to the
        // bytecode JIT, which runs the whole body in this frame for less than
        // the tier's own entry costs.
        let tiered = !shape.routine
            // The tier takes its parameters from the leading slots.
            && shape.first_param == 0
            && shape.written_params == 0
            && !admitted.runs_wheres
            // Nor does it know a `\x` from a variable.
            && admitted.terms == 0
            && !shape.uses_capture_env()
            // Nor does it load what a `state` variable kept.
            && cc.state_locals.is_empty()
            && (shape.declares(cc)
                || !shape.lexical_calls.is_empty()
                || !shape.code_var_upvalues.is_empty());
        let spec = if tiered {
            self.try_closure_spec(data, cc, upvalues, params, compiled_fns, false)
        } else {
            ClosureSpec::Declined
        };
        let mut spec_resume = None;
        let mut spec_framed = false;
        match spec {
            ClosureSpec::Done(result) => {
                self.locals.pop_frame(locals_base);
                return self.check_light_return(data, cc, admitted.returns, result);
            }
            ClosureSpec::Stopped(resume) => spec_resume = Some(resume),
            ClosureSpec::NeedsFrame => spec_framed = true,
            ClosureSpec::Declined => {}
        }

        // A callee's `callframe(2)` counts this frame.
        let pushed_caller_frame = self.push_light_call_caller_frame(locals_base.base());
        // A body with a `my` gets what a light routine call gives its own
        // (`call_compiled_function_positional_light`): an env tier the
        // declaration's by-name clears stay in, a readonly scope that journals
        // the mark it lifts, and store marks apart from the caller's.
        // So does one that calls by name, over the closure's capture.
        let uses_capture_env = shape.uses_capture_env() || admitted.needs_names;
        // A routine owns its `$_`, `$/` and `$!`, which a callee can ask for.
        let owner = shape.routine && cc.has_calls;
        let declares = shape.declares(cc)
            || shape.written_params != 0
            || shape.boxes_slots
            || uses_capture_env
            || admitted.terms != 0
            || owner;
        let _mark_context_guard =
            declares.then(|| crate::vm::vm_call_state_guard::MarkContextGuard::new(self));
        let caller_env = declares.then(|| {
            let mut frame = crate::env::Env::scoped_child(self.env().clone());
            if shape.routine {
                frame.mark_owns_routine_state();
                frame.set_callable_id(data.id as i64);
            }
            if uses_capture_env {
                link_closure_capture(&mut frame, data, shape);
            }
            if admitted.needs_names {
                self.name_light_params(&mut frame, cc, shape);
            }
            std::mem::replace(self.env_mut(), frame)
        });
        // A routine the body calls by its name is the closure's own package's,
        // not a same-named one of the package calling the closure (#24034).
        let _pkg_guard = self.enter_closure_package(data);
        let _readonly_guard =
            declares.then(|| crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self));
        let making_frame = shape
            .makes_closures
            .then(|| self.enter_closure_making_frame(data, cc));
        // The names a closure around this call holds mean other variables here.
        let caller_names = (making_frame.is_none() && !self.frame_authoritative.is_empty())
            .then(|| std::mem::take(&mut self.frame_authoritative));
        if shape.makes_closures {
            self.install_closure_capture(data, cc);
            // The closures the body makes record it as the code around them,
            // and a `return` in one leaves the routine around it.
            crate::runtime::return_target::bind_block_ids(self.env_mut(), &data.env, data.id);
            self.env_mut().insert_sym(
                crate::symbol::wk::block_var(),
                Value::weak_sub(crate::gc::Gc::downgrade(data)),
            );
            let mut frame = std::mem::take(self.env_mut());
            self.name_light_params(&mut frame, cc, shape);
            *self.env_mut() = frame;
            self.mark_light_params_readonly(data, cc, shape);
        } else if uses_capture_env {
            self.lexicals
                .reconcile_captured_readonly(data.captured_readonly.as_ref(), cc);
            // A method that writes its invocant (`$p.push(1)` on an undefined
            // `$p`) finds the parameter by name and must see that it is
            // read-only.
            if admitted.needs_names {
                self.mark_light_params_readonly(data, cc, shape);
            }
        }
        if admitted.terms != 0 {
            self.mark_light_terms(cc, admitted.terms, uses_capture_env || shape.makes_closures);
        }
        if shape.written_params != 0 {
            for slot in (0..params).filter(|i| shape.written_params & (1u64 << i) != 0) {
                if let Some(sym) = cc.local_sym(slot) {
                    self.lexicals.unmark_readonly_sym(sym);
                }
            }
            self.record_light_copy_types(data, &admitted.bind);
        }

        let saved_line = self.cur_source_line;
        let saved_stack_depth = self.stack.len();
        // A closure the body makes captures through its frame's upvalues too.
        let saved_upvalues = (!shape.upvalues.is_empty() || shape.makes_closures)
            .then(|| std::mem::replace(&mut self.upvalues, upvalues.to_vec()));
        let routine_base = self.routine_stack_len();
        // The frame the full entry pushes: a pointy block's carries the
        // marker `&?ROUTINE` skips, a WhateverCode's its own name.
        if shape.routine {
            self.push_light_closure_routine_frame(data, cc);
        } else {
            let frame_name = if cc.is_pointy_block || shape.bare {
                crate::symbol::wk::pointy_block()
            } else {
                data.name
            };
            self.push_called_block_frame(
                data,
                frame_name,
                self.current_source_line(),
                self.executing_source_file_sym(),
                cc.is_whatever_code,
            );
        }
        self.attach_closure_fixtures(data);

        // Restore everything above on every exit, a Rust panic in the body
        // included (as the positional light call does).
        let state_scope = self.enter_closure_state(data, cc);
        let frame_caller_code = self.current_code;
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let entry_call_depth = self.call_frames.len();
        let mut unbound = None;
        let outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            if admitted.runs_wheres {
                self.run_light_closure_wheres(data, &admitted.bind, &mut unbound)?;
            }
            if spec_framed {
                match self.try_closure_spec(data, cc, upvalues, params, compiled_fns, true) {
                    ClosureSpec::Done(result) => {
                        self.stack.push(result?);
                        return Ok(());
                    }
                    ClosureSpec::Stopped(resume) => spec_resume = Some(resume),
                    ClosureSpec::NeedsFrame | ClosureSpec::Declined => {}
                }
            }
            let resumed = spec_resume.is_some();
            let mut ip = super::vm_spec_run::apply_spec_resume(self, cc, spec_resume.take());
            let polls = crate::vm::vm_poll::DispatchPolls::enter(cc);
            while ip < cc.ops.len() {
                let step = if ip == 0
                    && !resumed
                    && let Some(r) = crate::vm::vm_jit::try_enter(self, cc, compiled_fns, polls)
                {
                    ip = cc.ops.len();
                    r
                } else {
                    self.exec_one_ladder_polled(cc, &mut ip, compiled_fns, polls, entry_given_depth)
                };
                step?;
                if self.control.is_halted() {
                    break;
                }
            }
            Ok(())
        }));
        self.current_code = frame_caller_code;
        let mut failed = false;
        let result = match outcome {
            Ok(Ok(())) if self.stack.len() > saved_stack_depth => {
                Ok(self.stack.pop().unwrap_or(Value::NIL))
            }
            Ok(Ok(())) => Ok(Value::NIL),
            Ok(Err(e)) if shape.routine => {
                let exit = self.light_routine_exit(data, cc, e, routine_base);
                failed = exit.failed;
                exit.result
            }
            Ok(Err(e)) => Err(e),
            Err(payload) => {
                self.unwind_call_frames_to(entry_call_depth);
                if let Some(caller) = making_frame {
                    self.leave_closure_making_frame(*caller);
                } else if let Some(names) = caller_names {
                    self.frame_authoritative = names;
                }
                self.finish_closure_light_env(cc, caller_env);
                self.pop_light_call_caller_frame(pushed_caller_frame);
                self.finish_closure_light(
                    saved_stack_depth,
                    routine_base,
                    saved_upvalues,
                    locals_base,
                    saved_line,
                    entry_given_depth,
                );
                std::panic::resume_unwind(payload);
            }
        };
        if let Some(scope) = state_scope {
            self.sync_closure_state_locals(cc);
            drop(scope);
        }
        if let Some(caller) = making_frame {
            self.leave_closure_making_frame(*caller);
        } else if let Some(names) = caller_names {
            self.frame_authoritative = names;
        }
        self.finish_closure_light_env(cc, caller_env);
        self.pop_light_call_caller_frame(pushed_caller_frame);
        self.finish_closure_light(
            saved_stack_depth,
            routine_base,
            saved_upvalues,
            locals_base,
            saved_line,
            entry_given_depth,
        );
        if let Some(args) = unbound {
            return result.map_err(|e| self.light_closure_bind_error(e, data, &args));
        }
        self.check_light_return(data, cc, admitted.returns && !failed, result)
    }

    /// The value that the block `cc` answers whatever its native return type
    /// makes of it: `-> --> int { True }` checks the value and answers `True`,
    /// where a routine unboxes it. `None` for a routine, or another type.
    // Cost: O(1).
    pub(super) fn kept_by_block(
        cc: &CompiledCode,
        spec: Option<&str>,
        result: &Result<Value, RuntimeError>,
    ) -> Option<Value> {
        match result {
            Ok(value)
                if !cc.is_routine
                    && spec.is_some_and(crate::runtime::box_native::is_native_return_type) =>
            {
                Some(value.clone())
            }
            _ => None,
        }
    }

    /// Whether a call of the closure hands back the container its body ends
    /// in: a block does, and an `is rw` / `is raw` routine.
    // Cost: O(1).
    pub(super) fn closure_keeps_container(data: &crate::value::SubData, cc: &CompiledCode) -> bool {
        !cc.is_routine || data.is_rw || data.is_raw
    }

    /// The return spec `closure_light_admits` let through, checked as the
    /// untyped entry's finalizer checks it, once the caller's state is back.
    // Cost: O(1) without a spec (`returns` false); else an env probe and the
    // check.
    fn check_light_return(
        &mut self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        returns: bool,
        result: Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        // A signal on its way to another frame is no value of this one.
        if !returns || result.is_err() {
            return result;
        }
        match data.env.get_sym(crate::symbol::well_known::return_type()) {
            Some(spec) => match self.light_return_spec(spec) {
                Some(spec) => {
                    let keeps = Self::closure_keeps_container(data, cc);
                    let result = result.map(|v| Self::native_return_operand(v, Some(spec), keeps));
                    let kept = Self::kept_by_block(cc, Some(spec), &result);
                    let finished = self.finalize_return_with_known_spec(result, spec, false, None);
                    if !cc.is_routine {
                        return finished.map(|value| kept.unwrap_or(value));
                    }
                    self.with_returning_frame(finished, || {
                        super::vm_return_check_frame::ReturningRoutine::of_closure(data, cc)
                    })
                }
                None => result,
            },
            None => result,
        }
    }

    /// The return spec `spec` (the closure's `return_type` entry) when the
    /// light call can check it: a core type, optionally with a `:D`/`:U`
    /// smiley, which `resolve_return_spec_in` keeps as written. `None` for a
    /// definite return value, a user type, a capture or a coercion.
    // Cost: O(|spec|).
    fn light_return_spec<'v>(&self, spec: &'v Value) -> Option<&'v str> {
        let spec_str = spec.as_str()?;
        (crate::runtime::utils::is_known_type_constraint(crate::type_smiley::strip_type_smiley(
            spec_str,
        )) && !self.is_definite_return_spec(spec_str))
        .then_some(spec_str)
    }

    /// The `WrapVarRef; CaptureVarCell` that ends a light body whose value is
    /// one of its own `my` scalars (`my $x = $a + $b; $x`): put a fresh cell
    /// holding the value on the stack, which `CaptureVarCell` passes through.
    /// The general pair boxes the slot and publishes the cell under the
    /// variable's name, after asking every by-name table whether the name is
    /// an alias, a readonly binding or a `Proxy`. Here nothing runs after the
    /// pair, so neither the slot nor the name is read again, and the checks
    /// below settle that no table holds the name. An aggregate or an object is
    /// handed out as itself, not in a cell, so only an inert scalar is served.
    ///
    /// `false`, with nothing touched, for anything else.
    // Cost: O(1) expected (latch loads and hash-set probes).
    pub(super) fn hand_out_light_tail_scalar(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        slot: u32,
        upvalue: u32,
    ) -> bool {
        if slot == u32::MAX {
            return self.hand_out_captured_tail_scalar(code, name_idx, upvalue);
        }
        let slot = slot as usize;
        let sym = code.const_sym(name_idx);
        let Some(Some(shape)) = code.light_closure_shape.get() else {
            return false;
        };
        if ip + 2 != code.ops.len()
            || (shape.arg_of_slot(slot as u32).is_some()
                && shape.written_params & (1u64 << slot) == 0)
            || code.local_sym(slot) != Some(sym)
            || !self
                .locals
                .get(slot)
                .is_some_and(Value::is_inert_scalar_store_payload)
            || self.lexicals.readonly_kind_sym(sym).is_some()
            || !self.env_free_name_checks(code, &code.locals[slot], slot, (false, false))
        {
            return false;
        }
        let cell = self.stack.pop().unwrap_or(Value::NIL).into_container_ref();
        let cell = self.cell_of_captured_local(Some(code), slot, &code.locals[slot], cell);
        if let ValueView::ContainerRef(cell) = cell.view() {
            // The shape admits untyped declarations only, but a parameter that
            // is a typed copy has its record in the frame's env tier
            // (`record_light_copy_types`), and its container knows the type.
            let declared = (shape.arg_of_slot(slot as u32).is_some()
                && crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym))
            .then(|| self.declared_scalar_type(&code.locals[slot]))
            .flatten();
            match declared {
                Some(_) => self.seed_container_cell_constraint(&cell, &code.locals[slot], declared),
                None => cell.mark_declared_untyped(),
            }
        }
        crate::value::name_container_cell(&cell, sym.as_str());
        self.stack.push(cell);
        true
    }

    /// [`crate::opcode::OpCode::GetLocalAsPassValue`] for a plain value: put it
    /// on the stack in a container of its own and go on after the
    /// `WrapVarRef; CaptureVarCell` behind the op. `false`, with nothing
    /// touched, for any other value.
    // Cost: O(1).
    pub(super) fn hand_out_pass_value(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_idx: u32,
        ip: &mut usize,
    ) -> bool {
        let Some(value) = self
            .locals
            .get(slot as usize)
            .filter(|value| value.is_inert_scalar_store_payload())
        else {
            return false;
        };
        let cell = value.clone().into_container_ref();
        if let ValueView::ContainerRef(cell) = cell.view() {
            cell.mark_declared_untyped();
            cell.name_once(code.const_sym(name_idx));
        }
        self.stack.push(cell);
        *ip += 3;
        true
    }

    /// Drop the env tier a body with a `my` ran in, as `finish_light_env`
    /// drops a light routine call's: only a runtime-named write is carried on.
    // Cost: O(1); O(w), w = pending runtime-named writes, when there are any.
    fn finish_closure_light_env(&mut self, cc: &CompiledCode, caller_env: Option<crate::env::Env>) {
        let Some(caller_env) = caller_env else {
            return;
        };
        let carried = self.light_runtime_name_writes(|sym| cc.locals_sym.contains(&sym));
        *self.env_mut() = caller_env;
        self.restore_light_runtime_name_writes(carried);
    }

    fn finish_closure_light(
        &mut self,
        saved_stack_depth: usize,
        routine_base: usize,
        saved_upvalues: Option<Vec<Option<Value>>>,
        locals_base: crate::runtime::locals::CallerFrame,
        saved_line: i64,
        entry_given_depth: usize,
    ) {
        self.unwind_inline_given_scopes(entry_given_depth);
        self.stack.truncate(saved_stack_depth.min(self.stack.len()));
        self.truncate_routine_stack(routine_base);
        if let Some(upvalues) = saved_upvalues {
            self.upvalues = upvalues;
        }
        self.locals.pop_frame(locals_base);
        self.cur_source_line = saved_line;
    }
}
