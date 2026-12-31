//! Plain `@x`/`%x` positional parameters on the light call paths.
//!
//! The general binder (`bind_function_args_values`) binds such a parameter to
//! the caller's container and registers an exit-time writeback of the
//! parameter's final value to the caller's variable. Neither is needed for an
//! untyped `Array`/`Hash` argument: mutsu's containers are shared by
//! reference, and assignment to one (`@a = ...`, `%h = ...`), like `.push` or
//! an element store, mutates it in place, so binding the same container is the
//! whole of Raku's readonly-container semantics. The light paths therefore
//! bind that shape directly, and keep every other one on the general binder.
//! Measured on YAMLish's `concretize($schema, $namespaces, %anchors,
//! %callbacks)` methods, the full binder cost ~40k instructions per `%`
//! parameter per call (#12917).

use super::*;

impl Interpreter {
    /// Register the constraint a light-bound plain `@x`/`%x` parameter
    /// carries in the callee's scope, as the general binder does for it: the
    /// argument container's own element (and key) type when it has one
    /// (`my Int %h` passed to `sub f(%p)` keeps rejecting `%p = (a => 'x')`),
    /// and none otherwise, which shadows a same-named typed variable of an
    /// outer scope (`my Int %p` around `sub f(%p)` must not constrain it).
    /// Must run once the callee's env is in place.
    // Cost: O(1) for an untyped container; O(t) for a typed one, t = the
    // length of its type's spelling.
    pub(super) fn bind_light_aggregate_constraint(&mut self, name: &str, sym: Symbol, val: &Value) {
        let typed = self
            .types
            .container_type_metadata(val)
            .filter(|info| !info.value_type.is_empty())
            .map(|info| match info.key_type {
                Some(kt) => format!("{}{{{}}}", info.value_type, kt),
                None => info.value_type,
            });
        // No constraint to register, and no `__mutsu_type::` record under this
        // name anywhere to shadow: the binder's own early return for that case,
        // without resolving the name again (#12526).
        if typed.is_none() && !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym) {
            return;
        }
        // Registered without tagging: the bound container already carries this
        // constraint (it was read off it above), and the parameter is not in
        // the env yet, so tagging "the value named `name`" would tag whatever
        // a caller's frame binds under that name -- an instance's tag lives in
        // a process-wide side table, so `for @x -> @a { @a.push(...) }` in the
        // caller then checked its pushes against this argument's element type.
        match typed {
            Some(constraint) => self.set_var_type_constraint_decl(name, sym, &constraint),
            None => self.set_var_type_constraint_for(name, Some(sym), None),
        }
    }

    /// True when
    /// an array/hash *variable* argument is passed into a plain readonly scalar
    /// `$` param of a method. Raku binds the same mutable container, so such a
    /// call must take the slow `bind_function_args_values` path (which promotes
    /// the param to a shared cell and writes it back) instead of the slot-only
    /// fast path that detaches a copy. The alignment differs from the sub case:
    /// a method's `param_defs` include the invocant, but `args` do not — so we
    /// skip invocant (and named) params and align positional params to `args`
    /// by an independent counter.
    ///
    /// An untyped `Array`/`Hash` argument is the exception, as for a plain
    /// `@`/`%` parameter above: the fast binder binds the container itself,
    /// which every mutation through the parameter reaches in place.
    // Cost: O(p + a), p = parameters, a = arguments; one type-metadata probe
    // per container argument.
    pub(super) fn method_shares_container_into_scalar_param(
        &self,
        method_def: &crate::runtime::MethodDef,
        args: &[Value],
    ) -> bool {
        // Unlike the sub path, method-call arguments are NOT wrapped in varref
        // captures — the source variable name lives in the separate
        // `arg_sources` table (`set_pending_call_arg_sources`). So a plain
        // `Array`/`Hash` value paired with an `@`/`%` source name in that table
        // is the method-call equivalent of the sub path's varref container arg.
        let arg_sources = self.dispatch.pending_call_arg_sources();
        let mut arg_idx = 0usize;
        for pd in method_def.param_defs.iter() {
            if pd.is_invocant || pd.named {
                continue;
            }
            // Skip named (string-keyed Pair) arguments when aligning positional
            // params to args — the binder does not consume them positionally.
            // (Reached with Pair args now that the fast path accepts simple
            // named-param methods, S6.)
            while args
                .get(arg_idx)
                .is_some_and(|a| a.unwrap_varref().is_string_pair_value())
            {
                arg_idx += 1;
            }
            let Some(arg) = args.get(arg_idx) else {
                break;
            };
            let src = arg_sources
                .and_then(|s| s.get(arg_idx))
                .and_then(|n| n.as_ref());
            arg_idx += 1;
            let eligible_scalar_param =
                crate::vm::vm_call_eligibility::is_plain_scalar_param_name(&pd.name)
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && !pd.sigilless
                    && pd.no_traits()
                    && pd.sub_signature.is_none();
            if !eligible_scalar_param {
                continue;
            }
            // A varref capture carries its own `@`/`%` source name; a plain
            // container value needs the source name from `arg_sources`. Either
            // way the binder promotes the bound value to a shared cell.
            let varref_container = crate::vm::vm_call_eligibility::arg_is_container_value(arg);
            // An untyped `Array`/`Hash` with no element or key type is shared
            // by reference and mutated in place (`$n.push`, `$n<k> = v`), so
            // binding it as it is already is the sharing the promotion buys
            // (`vm_light_aggregate_params`); only a typed one, whose
            // constraint the binder carries over, still needs the binder.
            let sigil = match arg.view() {
                ValueView::Array(..) => Some('@'),
                ValueView::Hash(..) => Some('%'),
                _ => None,
            };
            let plain_container_with_source = sigil.is_some_and(|sigil| {
                src.is_some_and(|n| n.starts_with('@') || n.starts_with('%'))
                    && !(light_aggregate_arg_admitted(sigil, arg)
                        && !self.types.has_container_type_metadata(arg))
            });
            if varref_container || plain_container_with_source {
                return true;
            }
        }
        false
    }

    /// Replace the surplus arguments of a call to a routine with trailing
    /// slurpies ([`crate::opcode::FastParamCheck::light_trailing_slurpies`]),
    /// `stack[args_base..]`, by the containers the slurpies bind: one Array of
    /// the flattened surplus for `*@r`, an empty Hash for `*%o` (a call with a
    /// named argument never takes the light bind), and the Capture of all of
    /// them for `|c` (`vm_light_capture_param.rs`). Each is fresh, so the bind
    /// then treats it like a container passed to a plain `@r`/`%o`.
    ///
    /// [`positional_light_aggregate_args_admitted`] admitted the arguments.
    /// `bare_args` is the call site's `BareArgs::positional`.
    // Cost: O(e), e = elements of the packed Array.
    #[inline(never)]
    pub(super) fn pack_light_slurpies(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        bare_args: bool,
        caller_code: Option<&CompiledCode>,
    ) {
        let Some(first) = cf.param_defs.iter().position(|pd| pd.slurpy || pd.onearg) else {
            return;
        };
        let start = args_base + first;
        debug_assert!(
            start <= self.stack.len()
                && light_slurpy_args_admitted(&cf.param_defs[first], &self.stack[start..]),
            "a light bind was handed slurpy arguments its dispatch site did not check"
        );
        for pd in &cf.param_defs[first..] {
            if pd.sigilless {
                self.pack_light_capture(start, caller_code, &cf.code);
                return;
            }
            let container = if pd.name.starts_with('@') {
                let surplus = self.stack.split_off(start);
                if pd.onearg {
                    self.bind_onearg_slurpy(&surplus)
                } else {
                    self.bind_array_slurpy(&surplus, bare_args && pd.elems_exposed)
                }
            } else {
                Value::hash_bare_values(crate::value::ValueMap::default())
            };
            self.stack.push(container);
        }
    }

    /// A light-bound plain `@x`/`%x` carries its constraint in the callee's
    /// scope, which exists only once the frame's parameters are in its env:
    /// run after `insert_fast_param_values_by_name`.
    // Cost: O(b), b = light-bound aggregate parameters, plus
    // `bind_light_aggregate_constraint` for each.
    pub(super) fn finish_light_aggregate_binds(
        &mut self,
        param_values: &super::vm_param_values::ParamValues<'_>,
        binds: &[(usize, Option<String>)],
    ) {
        for (i, source) in binds {
            let (name, sym, ref val) = param_values[*i];
            let mut val = val.clone();
            self.bind_light_aggregate_constraint(name, sym, &val);
            val.name_attribute_container(source.as_deref());
        }
    }
}

/// Whether an `@x is copy` parameter
/// ([`crate::opcode::FastParamCheck::is_copied_array`]) can copy `arg` without
/// the general binder: a plain `Array`/`List` with no element type.
// Cost: O(1).
pub(super) fn copied_array_arg_admitted(arg: &Value) -> bool {
    light_aggregate_arg_admitted('@', arg)
        && arg
            .unwrap_varref()
            .as_array()
            .is_some_and(|(data, _)| data.value_type.is_none())
}

/// The Array an `@x is copy` parameter binds for an argument
/// [`copied_array_arg_admitted`] let through.
// Cost: O(n), n = elements; O(1) for an argument nothing else holds.
pub(super) fn copied_array_value(arg: Value) -> Value {
    crate::runtime::types::unwrap_varref_value(arg)
        .deitemize_for_sigil_bind()
        .into_param_copy('@')
}

/// Whether every plain `@x`/`%x` positional parameter
/// ([`crate::opcode::FastParamCheck::light_aggregate_sigil`]) receives, at
/// THIS call, an argument the light bind can take as it is: an
/// `Array`/`List` for `@`, a `Hash` for `%`. The light bind then
/// shares that container with the caller, which is all the general binder
/// achieves with its exit-time writeback, since assignment to a mutsu
/// `Array`/`Hash` stores in place.
///
/// Everything else declines to the general binder, unchanged: a `Seq`
/// (bound through `PositionalBindFailover`), a `Pair`/`Map`/`Set` or other
/// Associative, an object hash, a shaped or lazy array, a type object (an arity/type
/// error the binder reports), and a missing argument. A container that
/// carries element/key type metadata (`my Int @a`) is admitted: the light
/// bind registers its constraint under the parameter's name exactly as
/// the binder does ([`crate::runtime::Interpreter::bind_light_aggregate_constraint`]). Like
/// [`crate::vm::vm_call_eligibility::positional_light_rw_args_admitted`] it is re-derived per call,
/// because one routine is called with every shape; the flag check keeps a
/// routine with no such parameter free of it.
// Cost: O(k), k = plain `@`/`%` positional parameters.
#[inline]
pub(super) fn positional_light_aggregate_args_admitted(
    cf: &CompiledFunction,
    args: &[Value],
) -> bool {
    // Inlined down to this test, so a routine with no such parameter (the
    // `fib` hot path) pays one branch and no call.
    cf.aggregate_positional_params == 0 || aggregate_args_admitted_masked(cf, args)
}

/// The argument walk of [`positional_light_aggregate_args_admitted`].
// Cost: O(k), k = plain `@`/`%` positional parameters.
#[inline(never)]
fn aggregate_args_admitted_masked(cf: &CompiledFunction, args: &[Value]) -> bool {
    let mut mask = cf.aggregate_positional_params;
    while mask != 0 {
        let i = mask.trailing_zeros() as usize;
        mask &= mask - 1;
        // The slurpies end the signature.
        if cf.param_defs[i].slurpy || cf.param_defs[i].onearg {
            return Interpreter::positional_light_argc(args) >= i
                && light_slurpy_args_admitted(&cf.param_defs[i], &args[i..]);
        }
        let arg = args
            .get(i)
            .filter(|arg| !Interpreter::is_callsite_line_marker(arg));
        let Some(arg) = arg else {
            // The prologue evaluates the default of an omitted `@x = ...`.
            if cf.param_defs[i].default.is_some() {
                continue;
            }
            return false;
        };
        if !aggregate_arg_admitted_for(&cf.param_defs[i], arg) {
            return false;
        }
    }
    true
}

/// Whether `cf` has a `*@r` that binds differently when the call site passes
/// only bare values (`ParamDef::elems_exposed`, #23118). An entry that does
/// not know its call site's `BareArgs` leaves such a routine to the general
/// binder.
// Cost: O(1) without a `@`/`%` parameter, else O(p), p = parameters.
pub(crate) fn light_slurpy_needs_bare_args(cf: &CompiledFunction) -> bool {
    cf.aggregate_positional_params != 0
        && cf
            .param_defs
            .iter()
            .any(|pd| pd.slurpy && pd.elems_exposed && pd.name.starts_with('@'))
}

/// Whether [`crate::runtime::Interpreter::pack_light_slurpies`] may pack
/// `surplus`, the arguments from the first trailing slurpy `pd` on: only
/// values the method binder's slurpy lane flattens without running code
/// (`array_slurpy_args_light`). A `Pair` keeps the general binder, and so does
/// any surplus of a signature that has only a `*%o`. A `|c` is left to
/// `positional_light_sigilless_args_admitted`.
// Cost: O(s + e), s = surplus arguments, e = elements of their arrays.
fn light_slurpy_args_admitted(pd: &crate::ast::ParamDef, surplus: &[Value]) -> bool {
    // `|c` takes its arguments as a `\x` takes one: the sigilless admission
    // walks them (`light_capture_args_admitted`).
    if pd.sigilless {
        return true;
    }
    if pd.onearg {
        return crate::vm::vm_method_array_slurpy::onearg_slurpy_args_light(surplus);
    }
    let takes_positionals = pd.name.starts_with('@');
    surplus.iter().all(|arg| {
        Interpreter::is_callsite_line_marker(arg)
            || (takes_positionals && !arg.unwrap_varref().is_string_pair_value())
    }) && (!takes_positionals
        || crate::vm::vm_method_array_slurpy::array_slurpy_args_light(0, surplus))
}

/// [`positional_light_aggregate_args_admitted`] for a call of the named
/// light path (`call_compiled_function_light_spec`), whose arguments
/// interleave the positionals with named ones: in-band `Pair`s, the
/// out-of-band `named_spec` positions and the callsite-line marker are
/// skipped as its bind loop skips them. The surplus a plain `*@r` takes must
/// flatten without running code, as for [`light_slurpy_args_admitted`].
/// `term_admitted` judges the argument of a `\x`.
// Cost: O(1) for a routine without an `@`/`%`/`\x` positional or `*@r`, else
// `named_aggregate_args_walk`.
#[inline]
pub(super) fn named_light_aggregate_args_admitted(
    cf: &CompiledFunction,
    args: &[Value],
    named_spec: Option<&crate::opcode::NamedArgsSpec>,
    term_admitted: impl Fn(&crate::ast::ParamDef, &Value) -> bool,
) -> bool {
    (cf.aggregate_positional_params == 0
        && !cf.has_raw_positional_param
        && cf
            .named_call_plan
            .as_deref()
            .is_none_or(|plan| !plan.array_slurpy))
        || named_aggregate_args_walk(cf, args, named_spec, term_admitted)
}

/// The argument walk of [`named_light_aggregate_args_admitted`].
// Cost: O(a * s + e), a = arguments, s = the spec's entries, e = elements of
// the arrays a `*@r` flattens.
fn named_aggregate_args_walk(
    cf: &CompiledFunction,
    args: &[Value],
    named_spec: Option<&crate::opcode::NamedArgsSpec>,
    term_admitted: impl Fn(&crate::ast::ParamDef, &Value) -> bool,
) -> bool {
    let in_spec =
        |pos: usize| named_spec.is_some_and(|s| s.entries.iter().any(|e| e.pos as usize == pos));
    let mut positionals = args.iter().enumerate().filter(|(pos, arg)| {
        !in_spec(*pos)
            && !matches!(arg.unwrap_varref().view(), ValueView::Pair(..))
            && !Interpreter::is_callsite_line_marker(arg)
    });
    for (i, pd) in cf.param_defs.iter().enumerate() {
        // The named light path has no bind for a `+@r`, but it takes no routine
        // without a named parameter or `*%o` either: this answers for the
        // positional one.
        if pd.onearg {
            return i + 1 == cf.param_defs.len()
                && args.iter().all(|arg| {
                    Interpreter::is_callsite_line_marker(arg)
                        || !matches!(arg.unwrap_varref().view(), ValueView::Pair(..))
                })
                && crate::vm::vm_method_array_slurpy::onearg_slurpy_args_light(
                    args.get(i..).unwrap_or_default(),
                );
        }
        // A `**@r` keeps every argument whole, so none is refused.
        if pd.double_slurpy {
            return true;
        }
        // A `*%o` takes no positional (`vm_light_named_slurpy`).
        if pd.named || (pd.slurpy && !pd.name.starts_with('@')) {
            continue;
        }
        if pd.slurpy {
            return positionals.all(|(_, arg)| {
                crate::vm::vm_method_array_slurpy::array_slurpy_args_light(
                    0,
                    std::slice::from_ref(arg),
                )
            });
        }
        let arg = positionals.next();
        if pd.sigilless {
            if !arg.is_none_or(|(_, arg)| term_admitted(pd, arg)) {
                return false;
            }
            continue;
        }
        if i >= 64 || cf.aggregate_positional_params & (1u64 << i) == 0 {
            continue;
        }
        let admitted = match arg {
            Some((_, arg)) => aggregate_arg_admitted_for(pd, arg),
            // An omitted `@x = ...` binds no argument.
            None => pd.default.is_some(),
        };
        if !admitted {
            return false;
        }
    }
    true
}

/// A plain `:@x` / `:%x` / `:&x` parameter
/// ([`crate::opcode::FastParamCheck::plain_named_sigil`]), or an `Int :@x`
/// ([`crate::opcode::FastParamCheck::typed_named_aggregate`]). The
/// named light bind gives it the caller's container or code object, as
/// [`crate::opcode::FastParamCheck::light_aggregate_sigil`] parameters get
/// theirs, and an omitted one a container of the call's own (or `Callable`),
/// or its default, run by the prologue.
// Cost: O(1).
pub(super) fn is_light_named_aggregate(pd: &crate::ast::ParamDef) -> bool {
    crate::opcode::FastParamCheck::plain_named_sigil(pd).is_some()
        || crate::opcode::FastParamCheck::typed_named_aggregate(pd).is_some()
}

/// Whether every `:@x` / `:%x` / `:&x` parameter of a routine the named light
/// path serves is given, at THIS call, a container that path may share as it
/// is ([`light_aggregate_arg_admitted`]) or a code object, or is omitted (the
/// light bind raises the missing-argument error of a required one itself).
/// Only in-band `Pair`s are read: a call with out-of-band named values asks
/// [`spec_names_light_aggregate`] too.
// Cost: O(p), p = parameters, plus O(a) for each such parameter, a = arguments.
pub(super) fn light_named_aggregates_admitted(cf: &CompiledFunction, args: &[Value]) -> bool {
    cf.param_defs.iter().all(|pd| {
        if !pd.named {
            return true;
        }
        let Some(sigil) = pd
            .name
            .chars()
            .next()
            .filter(|c| matches!(c, '@' | '%' | '&'))
        else {
            return true;
        };
        let key = &pd.name[1..];
        args.iter()
            .rev()
            .find_map(|arg| match arg.unwrap_varref().view() {
                ValueView::Pair(k, v) if k.as_str() == key => Some(match sigil {
                    '&' => v.is_sub_value() || matches!(v.view(), ValueView::Routine { .. }),
                    _ => aggregate_arg_admitted_for(pd, v),
                }),
                _ => None,
            })
            // The container of an omitted `Int :@x` gets its element type from
            // the general binder.
            .unwrap_or(sigil == '&' || pd.type_constraint.is_none())
    })
}

/// Whether the out-of-band named values `spec` give one to a named
/// `@`/`%`/`&` parameter of `cf`.
// Cost: O(p * s), p = parameters, s = the spec's entries.
pub(super) fn spec_names_light_aggregate(
    cf: &CompiledFunction,
    spec: &crate::opcode::NamedArgsSpec,
) -> bool {
    cf.param_defs.iter().any(|pd| {
        pd.named
            && pd.name.starts_with(['@', '%', '&'])
            && spec.entries.iter().any(|e| e.key == pd.name[1..])
    })
}

/// Whether the `@x`/`%x` parameter `pd` may bind `arg` as it is: a container
/// of its kind and, for an `Int @x`
/// ([`crate::opcode::FastParamCheck::element_typed_aggregate`]), one declared
/// with that element type.
// Cost: O(t), t = the length of the element type's name.
pub(super) fn aggregate_arg_admitted_for(pd: &crate::ast::ParamDef, arg: &Value) -> bool {
    let sigil = if pd.name.starts_with('@') { '@' } else { '%' };
    light_aggregate_arg_admitted(sigil, arg)
        && crate::opcode::FastParamCheck::element_typed_aggregate(pd).is_none_or(|(_, element)| {
            let arg = arg.unwrap_varref();
            match arg.as_array() {
                Some((items, _)) => items.value_type.as_deref() == Some(element),
                None => arg
                    .as_hash()
                    .is_some_and(|items| items.value_type.as_deref() == Some(element)),
            }
        })
}

/// One argument of [`positional_light_aggregate_args_admitted`].
// Cost: O(1).
pub(super) fn light_aggregate_arg_admitted(sigil: char, arg: &Value) -> bool {
    // The node is read through the typed peeks (ADR-22594).
    let arg = arg.unwrap_varref();
    match sigil {
        // An `IterationBuffer` is not `Positional`: the binder refuses it.
        '@' => arg.as_array().is_some_and(|(_, kind)| {
            !arg.is_iteration_buffer_view()
                && matches!(
                    kind,
                    ArrayKind::Array | ArrayKind::List | ArrayKind::ItemArray | ArrayKind::ItemList
                )
        }),
        // An object hash (`my %h{Mu}`) keeps the binder: its keyed
        // stores are not in place, so the caller only sees them through
        // the binder's writeback (Cro's `%connection-state{$type}`).
        '%' => arg.as_hash().is_some_and(|map| map.key_type.is_none()),
        _ => false,
    }
}

impl Interpreter {
    /// Whether the light closure call binds `arg` to the plain `@x` or `%x`
    /// parameter `param`: an untyped container of the caller's, whose node the
    /// parameter shares, with no type of a same-named variable to shadow.
    // Cost: O(1).
    pub(super) fn light_call_takes_aggregate(
        &self,
        param: &crate::param_bind_shape::LightDefParam,
        sigil: char,
        arg: &Value,
    ) -> bool {
        let arg = arg.unwrap_varref();
        let untyped = match sigil {
            '@' => arg
                .as_array()
                .is_some_and(|(items, _)| !items.has_type_meta()),
            _ => arg.as_hash().is_some_and(|items| !items.has_type_meta()),
        };
        untyped
            && light_aggregate_arg_admitted(sigil, arg)
            && !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(param.sym())
    }
}

/// The value a plain `@x` or `%x` parameter binds for an admitted argument:
/// the caller's container, de-itemized and named as the general binder does.
// Cost: O(1).
pub(super) fn light_aggregate_value(arg: Value) -> Value {
    let source = arg
        .as_varref()
        .filter(|(_, _, index)| index.is_none())
        .map(|(name, _, _)| name);
    let mut val = crate::runtime::types::unwrap_varref_value(arg).deitemize_for_sigil_bind();
    val.name_attribute_container(source.map(|s| s.as_str()));
    val
}

/// Whether a container passed by name (`f(k => @a)`) into a plain readonly
/// scalar `$` named parameter is already shared by binding it as it is: an
/// untyped `Array`/`Hash` the light binder admits
/// ([`light_aggregate_arg_admitted`]) is the caller's own node, and an
/// in-place store through the parameter reaches the caller with no shared-cell
/// promotion or writeback (the binder skips both for the caller's own node,
/// ADR-19693 stage 4). Typed containers keep the full binder, which carries
/// their element constraint.
// Cost: O(1).
pub(super) fn named_container_arg_shared_as_is(val: &Value) -> bool {
    let (sigil, typed) = match val.view() {
        ValueView::Array(items, _) => ('@', items.has_type_meta()),
        ValueView::Hash(items) => ('%', items.has_type_meta()),
        _ => return false,
    };
    !typed && light_aggregate_arg_admitted(sigil, val)
}

/// The method-dispatch twin of
/// [`positional_light_aggregate_args_admitted`]: true when every
/// positional `@`/`%` parameter that would otherwise force the full binder
/// (`has_aliasable_container_params` in `call_compiled_method_in_unit`) is
/// a plain one ([`crate::opcode::FastParamCheck::light_aggregate_sigil`])
/// receiving an argument the fast binder may share as it is. A method's
/// `param_defs` include the invocant and its named parameters while `args`
/// hold neither, so positionals are aligned to the arguments by a counter
/// that skips named (string-keyed `Pair`) arguments, as the binder does. An
/// omitted one whose default the prologue evaluates has no argument to vet.
/// True for a method with no such parameter at all.
// Cost: O(p + a), p = parameters, a = arguments.
pub(super) fn method_aggregate_args_light(
    method_def: &crate::runtime::MethodDef,
    args: &[Value],
) -> bool {
    let mut arg_idx = 0usize;
    for (param_idx, pd) in method_def.param_defs.iter().enumerate() {
        if pd.is_invocant || pd.named || pd.slurpy || pd.double_slurpy {
            continue;
        }
        while args
            .get(arg_idx)
            .is_some_and(|a| a.unwrap_varref().is_string_pair_value())
        {
            arg_idx += 1;
        }
        let this_idx = arg_idx;
        arg_idx += 1;
        if !pd.name.starts_with(['@', '%']) {
            continue;
        }
        if crate::opcode::FastParamCheck::shared_aggregate_sigil(pd).is_none() {
            // A twigilled (`@!x`) or `is copy` parameter never forced the
            // full binder; every other shape still does.
            if pd.name[1..].starts_with(['!', '.']) || pd.traits.iter().any(|t| t == "copy") {
                continue;
            }
            return false;
        }
        match args.get(this_idx) {
            Some(arg) if aggregate_arg_admitted_for(pd, arg) => {}
            None if pd.default.is_some() && method_def.default_prologue(param_idx) => {}
            _ => return false,
        }
    }
    true
}

impl crate::runtime::dispatch_state::DispatchState {
    /// The argument a plain `@x`/`%x` method parameter
    /// ([`crate::opcode::FastParamCheck::light_aggregate_sigil`]) binds on
    /// the fast and lean frames: the caller's container itself, de-itemized
    /// like the general binder's `@`/`%` bind. Records the bind in `binds`
    /// (its index in the frame's parameter values, and the argument's source
    /// variable name) for [`crate::runtime::Interpreter::finish_light_aggregate_binds`].
    // Cost: O(1).
    pub(super) fn light_aggregate_param_value(
        &self,
        val: Value,
        arg_idx: usize,
        param_idx: usize,
        binds: &mut Vec<(usize, Option<String>)>,
    ) -> Value {
        let source = self
            .pending_call_arg_sources()
            .and_then(|sources| sources.get(arg_idx))
            .and_then(|name| name.clone());
        binds.push((param_idx, source));
        crate::runtime::types::unwrap_varref_value(val).deitemize_for_sigil_bind()
    }
}
