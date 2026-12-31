use crate::value::LiteralValueExt;
use super::*;

/// Does this legacy-path placeholder/signature param list contain a *plain
/// positional* param — a real signature name like `p` (from a pointy block
/// `-> $p {...}`), as opposed to a `$:name` named placeholder, a `^`-twigil
/// implicit placeholder (`$^a`/`@^x`/`%^h`/`&^cb`), or the `@_`/`%_` args
/// slots?
///
/// Pointy lambdas compile to `params: ["p"]` with an empty `param_defs`, so they
/// reach the legacy binding path. The topic `_` counts as such a name: it is the
/// one real positional parameter of a WhateverCode (`*.value`) and of a
/// `-> $_ { }` block, and it binds a positional pair value like any other.
/// When a positional pair value (`ValuePair(Str, _)`, produced by
/// `pair_as_positional` for `.first`/etc. over Hash/Pair elements) is passed,
/// it must bind to such a plain param positionally rather than be siphoned off
/// as a named argument.
/// Whether `value` is a slice lvalue: a list of shared `ContainerRef` cells,
/// one per selected leaf, that a subscript with a slice dimension produced for
/// a bind (`MultiDimIndexBindRef`, `f(@a[0, 2])`, #13786). A raw `\target`
/// bound to such a value is writable: a later `target = v` distributes the
/// RHS element-wise through the cells.
///
/// Every producer flags the list it makes ([`crate::value::Value::bound_slice_array`]),
/// so the flag alone answers, an empty selection included. The contents are
/// not a signal: an ordinary Array whose elements are all cells (every element
/// a `for` loop's rw topic has been bound to) is not a slice, and reading it as
/// one re-homed each such Array in a flagged copy on every bind -- a copy no
/// type-check memo could key, so JSON::Fast's `jsonify` took the full check
/// for every `nqp::istype` of every array it wrote after the first.
// Cost: O(1).
pub(crate) fn is_multidim_slice_cells(value: &crate::value::Value) -> bool {
    matches!(value.view(), crate::value::ValueView::Array(..)) && value.is_bound_slice()
}

/// A parameter as raku spells it in an error message. `ParamDef::name` carries
/// no sigil for a scalar (`x` for `$x`), so restore it; a name that already has
/// one (`@a`, `%h`, `&c`) is left alone.
pub(crate) fn param_display_name(pd: &crate::ast::ParamDef) -> String {
    // An aliased named parameter (`:degree(:$d)`) is named for the variable
    // it binds, as rakudo does (#22952).
    let pd = pd.alias_leaf();
    // An anonymous parameter (`$`, `$?`, `@?`, `%?`) carries a synthetic parser
    // placeholder as its name. Rakudo names it `<anon>` in a binding error, so
    // leaking `$__ANON_OPTIONAL__` / `$__ANON_STATE#` into the message would
    // both be wrong and expose an internal spelling. So does an invocant
    // written as its type alone (`method m(Int: )`), which is kept as `self`.
    if pd.name.is_empty()
        || pd.implicit_invocant
        || pd.is_literal()
        || crate::value::signature::is_anonymous_param_name(&pd.name)
    {
        return "<anon>".to_string();
    }
    // A sigilless parameter (`\x`, `+x`) is named bare, as rakudo does.
    if pd.name.starts_with(['$', '@', '%', '&']) || pd.sigilless {
        pd.name.clone()
    } else {
        format!("${}", pd.name)
    }
}

/// Rakudo's message for a required named parameter the call did not pass.
///
/// Rakudo has two binders and they word it differently. A signature with a
/// parameter answering three or more names (`:a(:b(:$x))`), or a coercion to
/// a type it captures (`::T $a, T() $b`), binds on the slow path, which reports the bound variable: "Required named argument
/// 'x' not passed". Every other signature reports the parameter's first
/// name: "Required named parameter 'degree' not passed" for
/// `:degree(:$d)!` (#22952).
// Cost: O(p·a), p = parameters, a = aliases per parameter.
pub(crate) fn missing_required_named_message(
    pd: &crate::ast::ParamDef,
    param_defs: &[crate::ast::ParamDef],
) -> String {
    let slow_binder = param_defs
        .iter()
        .any(|p| p.named && p.named_external_keys().len() >= 3)
        || super::signature::coerces_to_own_capture(param_defs);
    if slow_binder {
        // `:d($)` has no variable to name; the slow binder names the key.
        let leaf = pd.alias_leaf();
        let name = if leaf.name.is_empty()
            || crate::value::signature::is_anonymous_param_name(&leaf.name)
        {
            &pd.name
        } else {
            &leaf.name
        };
        return format!(
            "Required named argument '{}' not passed",
            name.trim_start_matches(['$', '@', '%', '&'])
        );
    }
    format!(
        "Required named parameter '{}' not passed",
        // `:$!x` binds the attribute, and is named by its bare name.
        pd.name.trim_start_matches(['@', '%', '&']).trim_start_matches([':', '!', '.'])
    )
}

/// The callee's pre-interned Symbol for parameter `idx`, when it handed one over
/// (see [`Interpreter::bind_function_args_values_with_syms`]). `None` means no
/// baked table, and the caller interns `pd.name` itself.
///
/// The table is index-parallel to `param_defs`, so the failure this guards
/// against is a *misalignment*: a parameter bound, marked readonly or cleared
/// under a neighbour's name. The `debug_assert_eq!` makes that loud in CI's
/// debug runs; `with_syms` drops a table whose length already disagrees.
fn baked_param_name_sym(baked: &[Symbol], idx: usize, pd: &ParamDef) -> Option<Symbol> {
    let sym = *baked.get(idx)?;
    // `lookup`, not `intern`: the assertion must not itself intern. `sym` can
    // only exist because someone interned `pd.name`, so a present entry is the
    // whole check -- and `Symbol::intern` here ran once per parameter per call
    // in every debug build, `cargo test` included, which is where the
    // `symbol::intern_calls()` budget tests take their debug calibration
    // (#7766).
    debug_assert_eq!(
        Symbol::lookup(&pd.storage_name()),
        Some(sym),
        "param_name_syms[{idx}] is not the symbol of param_defs[{idx}] ({:?})",
        pd.name,
    );
    Some(sym)
}

fn legacy_has_positional_placeholder(params: &[String]) -> bool {
    params.iter().any(|p| {
        p.starts_with('^') || p.starts_with("@^") || p.starts_with("%^") || p.starts_with("&^")
    })
}

fn legacy_has_named_placeholder(params: &[String]) -> bool {
    params.iter().any(|p| {
        p.starts_with(':') || p.starts_with("@:") || p.starts_with("%:") || p.starts_with("&:")
    })
}

fn legacy_has_plain_positional_param(params: &[String]) -> bool {
    params.iter().any(|p| {
        !p.starts_with(':')
            && !p.starts_with("@:")
            && !p.starts_with("%:")
            && !p.starts_with("&:")
            && !p.starts_with('^')
            && !p.starts_with("@^")
            && !p.starts_with("%^")
            && !p.starts_with("&^")
            && p != "@_"
            && p != "%_"
    })
}

/// What a callee's body does with the legacy argument containers, as far as
/// its caller can tell: whether it reads `@_` and `%_` (`None`: unknown), and
/// whether it is a block rather than a routine (see
/// `FunctionBindingOptions::is_block`).
#[derive(Clone, Default)]
pub(crate) struct CalleeArgsUsage {
    pub(crate) reads: Option<(bool, bool)>,
    pub(crate) is_block: bool,
    /// The caller's `$_` was marked read-only when the call was made (a
    /// `for` loop's topic over plain values), read before the callee's frame
    /// cleared the mark: an `is rw` parameter refuses the bare topic value a
    /// call site hands over for it (#20827).
    pub(crate) caller_topic_readonly: bool,
    /// The dispatch that chose this callee already ran its `where` clauses
    /// and subset predicates against these arguments (a multi winner, a
    /// deferral's matched candidate), so the bind trusts that verdict instead
    /// of running each predicate again (#8697, #10986). The call site's
    /// [`CallSite::skip_constraint_recheck`](crate::runtime::call_site::CallSite).
    pub(crate) skip_constraint_recheck: bool,
    /// Where the bind reads the caller's argument-source names from.
    pub(crate) arg_sources: ArgSourcesFrom,
    /// The arguments that are values without a container
    /// ([`StaticCallSite::bare_args`](crate::runtime::StaticCallSite)).
    pub(crate) bare_args: crate::opcode::BareArgs,
}

/// Put each value of a `*%x` that is in no container in a read-only cell, so
/// that the body cannot assign it, as rakudo binds a bare value (#23158).
// Cost: O(n), n = entries.
fn bare_named_values(items: &mut ValueMap) {
    for value in items.values_mut() {
        *value = Value::bound_element(std::mem::replace(value, Value::NIL));
    }
}

/// [`bare_named_values`] for the entries of an explicit `*%x`: every one when
/// the call passes `all` bare, else those that show it themselves. A container
/// yields its aggregate itemized, so a plain Array, List or Hash is in none
/// (`f(l => [1, 2])`, `f(:@l)`).
// Cost: O(n), n = entries.
pub(crate) fn bare_named_entries(items: &mut ValueMap, all: bool) {
    if all {
        return bare_named_values(items);
    }
    for value in items.values_mut() {
        let plain = match value.view() {
            ValueView::Array(_, kind) => !kind.is_itemized(),
            ValueView::Hash(_) => !value.hash_is_itemized(),
            _ => false,
        };
        if plain {
            *value = Value::bound_element(std::mem::replace(value, Value::NIL));
        }
    }
}

/// Where a bind reads the caller's argument-source names (the variable each
/// argument came from, for `is rw` / raw writeback and the capture's
/// containers), ADR-21711 E1.
#[derive(Clone, Default)]
pub(crate) enum ArgSourcesFrom {
    /// The pending names a call path published on the interpreter
    /// (`set_pending_call_arg_sources`), taken by the bind. Every path that
    /// does not yet hand them over in its `CallSite`.
    #[default]
    Pending,
    /// The call site's own names ([`CallSite::arg_sources`](
    /// crate::runtime::call_site::CallSite)), `None` when the call has none.
    Site(Option<std::sync::Arc<crate::opcode::ArgSourceNames>>),
}

struct FunctionBindingOptions<'a> {
    reads_args_array: Option<bool>,
    reads_args_hash: Option<bool>,
    param_name_syms: &'a [Symbol],
    params_syms: &'a [Symbol],
    bind_self_lexical: bool,
    /// The callee is a block, not a routine. A block owns an `@_` only when
    /// its signature declares one or its body reads it (the implicit `*@_`);
    /// otherwise the call writes none, and an `@_` its nested code reads is
    /// the enclosing routine's (#14024).
    is_block: bool,
    /// See [`CalleeArgsUsage::caller_topic_readonly`].
    caller_topic_readonly: bool,
    /// See [`CalleeArgsUsage::skip_constraint_recheck`].
    skip_constraint_recheck: bool,
    /// See [`CalleeArgsUsage::arg_sources`].
    arg_sources: ArgSourcesFrom,
    /// See [`CalleeArgsUsage::bare_args`].
    bare_args: crate::opcode::BareArgs,
}


/// Whether a call argument is a `Pair` once a `VarRef` wrapper is stripped. A
/// tag probe gates the `view()`: the binder asks this of every argument, and
/// viewing a lazy Match argument (a subst replacement block's `$/`) would
/// materialize it.
// Cost: O(1).
fn is_pair_arg(arg: &Value) -> bool {
    let unwrapped = unwrap_varref_value(arg.clone());
    unwrapped.is_any_pair_value() && matches!(unwrapped.view(), ValueView::Pair(..))
}

impl Interpreter {

    fn check_named_param_where_constraint(
        &mut self,
        pd: &ParamDef,
        binding_name: &str,
        omitted: bool,
    ) -> Result<(), RuntimeError> {
        let Some(where_expr) = &pd.where_constraint else {
            return Ok(());
        };
        // Read the value from the leaf variable for a rename param; fall back to
        // the param's own name for a plain named param.
        let bound_val = rename_leaf_value_name(pd)
            .and_then(|n| self.env.get(&n).cloned())
            .or_else(|| self.env.get(binding_name).cloned())
            .unwrap_or(Value::NIL);
        let saved_topic = self.env.get("_").cloned();
        self.env.insert("_".to_string(), bound_val.clone());
        // env_dirty substrate (docs/captured-outer-cell-sharing.md §10):
        // a `where { $t ~= 'a' }` clause can mutate a captured-outer caller
        // lexical by name. The write reaches env, but the owning caller slot is
        // refreshed only by the call site's blanket pull — a no-op once
        // env_dirty is removed. `eval_precompiled_block_value` records the
        // clause's compile-time `free_var_writes` into the retain-on-miss
        // caller-var writeback, drained at the call site.
        //
        // This used to diff `env` around the clause instead, which was unsound:
        // `Env::iter` walks only the innermost tier's overlay, so a nested call
        // that flattens the parent chain into it (`Env::scoped_child` past
        // `MAX_OVERLAY_DEPTH`) makes every inherited caller lexical look
        // brand-new. Each was then "written back" from its stale `env` value —
        // the declaration seed `Any`, because the slot is authoritative — wiping
        // every caller lexical declared before the call (PLAN 8.22).
        // A `where` block that itself throws (`where { ... or die 'msg' }`) must
        // propagate that exception verbatim rather than being flattened to a
        // generic "constraint not met" failure — `unwrap_or(false)` used to
        // swallow it here, discarding the custom message
        // (Net::Netmask's `dec2ip` sub, whose `where` clause dies with
        // "not in IPv4 range 0-4294967295"). The topic must still be restored
        // on the error path, so the `?` is deferred until after that restore.
        let ok = match where_expr.as_ref() {
            Expr::AnonSub { body, .. } => {
                let ph_keys = self.bind_where_placeholders(body, &bound_val);
                let r = self.eval_param_where_value(pd, true).and_then(|v| self.eval_truthy_result(&v));
                for k in ph_keys {
                    self.lexicals.unmark_readonly(&k);
                    self.env.remove(&k);
                }
                r
            }
            Expr::MethodCall { target, .. } if matches!(target.as_ref(), Expr::Var(name) if name == "_") => {
                self.eval_param_where_value(pd, true).and_then(|v| self.eval_truthy_result(&v))
            }
            _ => self
                .eval_param_where_value(pd, true)
                .and_then(|v| self.vm_try_smart_match(&bound_val, &v)),
        };
        if let Some(previous) = saved_topic {
            self.env.insert("_".to_string(), previous);
        } else {
            self.env.remove("_");
        }
        if !ok? {
            return Err(parameter_where_binding_error(
                pd,
                &bound_val,
                omitted,
                Some(&*self),
            ));
        }
        Ok(())
    }

    /// Evaluate a `where` constraint against an already-computed value,
    /// rather than looking the bound value up by name in `self.env` (the
    /// path `check_named_param_where_constraint` takes for an ordinary named
    /// parameter). A slurpy parameter's value is the collected hash/capture
    /// itself, not a single caller argument to look up.
    fn check_where_constraint_against_value(
        &mut self,
        pd: &ParamDef,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(where_expr) = &pd.where_constraint else {
            return Ok(());
        };
        let saved_topic = self.env.get("_").cloned();
        self.env.insert("_".to_string(), value.clone());
        // See `check_named_param_where_constraint`'s comment on this same
        // shape: a `where` block that throws must propagate that exception
        // rather than being flattened to a generic constraint failure.
        let ok = match where_expr.as_ref() {
            Expr::AnonSub { body, .. } => {
                let ph_keys = self.bind_where_placeholders(body, value);
                let r = self.eval_param_where_value(pd, true).and_then(|v| self.eval_truthy_result(&v));
                for k in ph_keys {
                    self.lexicals.unmark_readonly(&k);
                    self.env.remove(&k);
                }
                r
            }
            _ => self
                .eval_param_where_value(pd, true)
                .and_then(|v| self.vm_try_smart_match(value, &v)),
        };
        if let Some(previous) = saved_topic {
            self.env.insert("_".to_string(), previous);
        } else {
            self.env.remove("_");
        }
        if !ok? {
            return Err(parameter_where_binding_error(
                pd,
                value,
                false,
                Some(&*self),
            ));
        }
        Ok(())
    }

    /// One argument of a sigiled slurpy (`*@a`, `+@a`) as the Array stores it:
    /// read through its container, and a `Proxy` (the result of an `is rw`
    /// method call) is fetched, so a `where` clause on the slurpy and the body
    /// see the value and not the Proxy.
    /// The Proxy object itself (`$p.VAR`) is stored as it is.
    // Cost: O(1) plus the FETCH of a Proxy.
    pub(crate) fn slurpy_item(&mut self, value: Value) -> Result<Value, RuntimeError> {
        self.fetched_copy(read_slurpy_item(value))
    }

    /// [`Self::slurpy_item`] for a `+@a` or `**@a`, whose elements are assigned
    /// like those of an `[...]`: a `Nil` argument becomes `Any`, and a list is
    /// one item (`@a[0].raku` is `$(1, 2)`). A `*@a` keeps its `Nil`.
    // Cost: as `slurpy_item`.
    pub(crate) fn assigned_slurpy_item(&mut self, value: Value) -> Result<Value, RuntimeError> {
        Ok(assigned_item(self.slurpy_item(value)?))
    }

    /// Evaluate a positional parameter's `where` post-constraint against the
    /// value the parameter is about to bind.
    ///
    /// Rakudo runs the constraint on every binding path, not just the one that
    /// received an argument: an omitted optional binds its nominal type object
    /// (`Any`, or the declared type) and a defaulted parameter binds the
    /// evaluated default, and the constraint is tested against *that*. Skipping
    /// it for the omitted case let `sub f($x? where { $_ ~~ Int })` accept a
    /// bare `f()`, and -- because a `where` clause is a multi-dispatch
    /// discriminator -- silently widened candidate selection (#8089). So all
    /// three binder paths funnel through here.
    ///
    /// `skip` is `true` only when this bind is for the winning candidate of a
    /// value-dependent `multi` whose resolution just ran this exact predicate
    /// against this exact value, a few lines up in the same call
    /// ([#8697](https://github.com/tokuhirom/mutsu/issues/8697)) -- see
    /// `CallSite::skip_constraint_recheck`'s doc comment for why that verdict may be
    /// trusted instead of re-running the constraint.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn check_positional_param_where_constraint(
        &mut self,
        pd: &ParamDef,
        binding_name: &str,
        name_sym: Symbol,
        value: &Value,
        skip: bool,
        record_free_var_writes: bool,
        omitted: bool,
    ) -> Result<(), RuntimeError> {
        let Some(where_expr) = &pd.where_constraint else {
            return Ok(());
        };
        // A `where m/.../` of the winning multi candidate is re-run, though
        // resolution just ran it: the match sets `$/` for the candidate's body
        // (`$0`), and resolution ran it in a scope that discarded that. A regex
        // match has no side effects, so running it twice is unobservable.
        if skip && !pd.where_is_regex_match() {
            return Ok(());
        }
        let saved_param = if pd.name.is_empty() {
            None
        } else {
            self.env.get(binding_name).cloned()
        };
        if !pd.name.is_empty() {
            self.bind_param_value_sym(binding_name, name_sym, value.clone());
        }
        let saved_topic = self.env.get("_").cloned();
        self.env.insert("_".to_string(), value.clone());
        // See `check_named_param_where_constraint`'s comment on this same
        // shape: a `where` block that throws must propagate that exception
        // rather than being flattened to a generic constraint failure. Both
        // the topic and the shadowed param binding must still be restored on
        // the error path, so the `?` is deferred until after those restores.
        let ok = match where_expr.as_ref() {
            Expr::AnonSub { body, .. } => {
                let ph_keys = self.bind_where_placeholders(body, value);
                let r = self
                    .eval_param_where_value(pd, record_free_var_writes)
                    .and_then(|v| self.eval_truthy_result(&v));
                for k in ph_keys {
                    self.lexicals.unmark_readonly(&k);
                    self.env.remove(&k);
                }
                r
            }
            // Method calls on $_ (topic) in where constraints:
            // evaluate and check truthiness of the result, not smart-match.
            // `where .method: args` is equivalent to `where { .method: args }`.
            Expr::MethodCall { target, .. } if matches!(target.as_ref(), Expr::Var(name) if name == "_") => {
                self.eval_param_where_value(pd, record_free_var_writes)
                    .and_then(|v| self.eval_truthy_result(&v))
            }
            _ => self
                .eval_param_where_value(pd, record_free_var_writes)
                .and_then(|v| self.vm_try_smart_match(value, &v)),
        };
        if let Some(previous) = saved_topic {
            self.env.insert("_".to_string(), previous);
        } else {
            self.env.remove("_");
        }
        if !pd.name.is_empty() {
            if let Some(previous) = saved_param {
                self.env.insert(binding_name.to_string(), previous);
            } else {
                self.env.remove(binding_name);
            }
        }
        if !ok? {
            return Err(parameter_where_binding_error(
                pd,
                value,
                omitted,
                Some(&*self),
            ));
        }
        Ok(())
    }

    /// Bind placeholder parameters (e.g. `$^n`) referenced inside a
    /// `where { ... }` block to the single value under test. Returns the env
    /// keys inserted so the caller can remove them after the check. In a where
    /// clause there is exactly one value being tested, so every placeholder is
    /// bound to that candidate.
    fn bind_where_placeholders(&mut self, body: &[Stmt], candidate: &Value) -> Vec<String> {
        let mut keys = Vec::new();
        let read_phs = crate::ast::collect_placeholders(body);
        let write_phs = crate::ast::collect_where_assign_placeholders(body);
        for ph in read_phs.iter().chain(write_phs.iter()) {
            let key = ph
                .trim_start_matches(|c: char| "$@%&".contains(c))
                .to_string();
            if keys.contains(&key) {
                continue;
            }
            self.env.insert(key.clone(), candidate.clone());
            // A `where`-block parameter is read-only, so `where { $^x = ... }`
            // must die rather than silently accept the value.
            self.lexicals.mark_readonly(&key);
            keys.push(key);
        }
        keys
    }



    /// Coerce a value which composes `PositionalBindFailover` before checking
    /// an `@` parameter. Raku asks the value for an iterator and binds the
    /// resulting cached List; this is deliberately part of signature binding
    /// so it also applies to indirect calls and multi candidates.
    ///
    /// `PositionalBindFailover` requires (in the "throws if you call it and
    /// didn't override it" sense, not a compose-time MOP check) `cache` OR
    /// `iterator` -- a user class may implement either one. Calling
    /// `.iterator` unconditionally (as this used to) is wrong for a class
    /// that only implements `.cache`: mutsu's `PositionalBindFailover`, like
    /// rakudo's, does not synthesize a default `.iterator` in terms of
    /// `.cache`, so the call dispatched to whatever generic fallback resolves
    /// for an unknown method instead of the class's real data (#8456). So
    /// prefer the user-defined `.iterator` when the class actually declares
    /// one (own or inherited) and fall back to `.cache` otherwise. The real
    /// `Seq`/`HyperSeq`/`RaceSeq` builtins always have a genuine native
    /// `.iterator` and keep using it.
    pub(crate) fn coerce_positional_bind_failover(&mut self, value: Value) -> Result<Value, RuntimeError> {
        // A hyper or race sequence binds through `.cache`, as rakudo's binder
        // does, so the same HyperSeq binds again later (roast
        // S06-signature/passing-arrays.t).
        self.read_hyper_seq(&value, crate::value::HyperRead::Cache)?;
        if let Some(list) = crate::runtime::methods_hyper_seq_rows::hyper_seq_as_list(&value) {
            return Ok(list);
        }
        // A lazy sequence (`1, *+1 ... 4`) is cached as its List view, which
        // pulls what the callee reads.
        if let ValueView::LazyList(list) = value.view() {
            return Ok(Value::lazy_list(crate::gc::Gc::new(list.with_list_context())));
        }
        let has_own_iterator = match value.view() {
            ValueView::Seq(..) | ValueView::HyperSeq(..) | ValueView::RaceSeq(..) => true,
            ValueView::Instance { class_name, .. } => {
                self.types.class_has_user_method(class_name.as_str(), "iterator")
            }
            _ => false,
        };
        if !has_own_iterator {
            let cached = self.call_method_with_values(value, "cache", vec![])?;
            let items = crate::runtime::value_to_list(&cached);
            return Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                crate::value::ArrayKind::List,
            ));
        }
        let iterator = self.call_method_with_values(value, "iterator", vec![])?;
        let items = if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterator.view()
            && class_name == crate::sym!("Iterator")
        {
            if let Some(rest) = self.map_grep_stream_drain(&attributes) {
                rest?
            } else {
                self.iterator_remaining_items(&attributes.as_map())?
            }
        } else {
            let mut items = Vec::new();
            loop {
                let item = self.call_method_with_values(iterator.clone(), "pull-one", vec![])?;
                if item.is_iteration_end() {
                    break;
                }
                items.push(item);
            }
            items
        };
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
            crate::value::ArrayKind::List,
        ))
    }

    /// The refusal of `value` by the signature behind the colon of the
    /// parameter `pd` (`&c:(Int --> Str)`).
    // Cost: O(p), p = parameters of both signatures.
    fn signature_constraint_error(
        &mut self,
        pd: &ParamDef,
        params: &[ParamDef],
        returns: &Option<String>,
        value: &Value,
    ) -> RuntimeError {
        use crate::value::signature::{SigHome, make_signature_value, param_defs_to_sig_info};
        let info = param_defs_to_sig_info(params, returns.clone(), SigHome::Block);
        let expected = make_signature_value(info, None);
        let got = match self.call_method_with_values(value.clone(), "signature", Vec::new()) {
            Ok(signature) => signature,
            Err(err) => return err,
        };
        RuntimeError::typecheck_binding_parameter_signature(&param_display_name(pd), expected, got)
            .with_parameter_object(pd, Some(&*self))
    }



    /// §1.4/§1.5: record the compiler-baked caller slot for each rw-binding source
    /// into `pending_rw_writeback_slots`, so the rw-arg writeback drain hits the
    /// live inner-shadow slot. ONLY rw sources are recorded — a non-rw arg source
    /// must not leave a stale slot that a later same-named writeback would misuse.
    fn fold_rw_writeback_slots(
        &mut self,
        rw_bindings: &[(String, String)],
        arg_source_slots: &rustc_hash::FxHashMap<crate::symbol::Symbol, u32>,
    ) {
        if arg_source_slots.is_empty() {
            return;
        }
        for (_, source) in rw_bindings {
            if let Some(&slot) = arg_source_slots.get(&crate::symbol::Symbol::intern(source)) {
                let owner_depth = self.call_frames.len().saturating_sub(1);
                self.coherence.pending_rw_writeback_slots
                    .insert(source.clone(), slot, owner_depth);
            }
        }
    }

    /// Check a bound value against a parameter's declared type constraint
    /// (coercing/wrapping it as needed) and return the possibly-adjusted
    /// value, or a typed `X::TypeCheck::Binding::Parameter` error. Shared by
    /// the positional and named binding arms of `bind_function_args_values`
    /// so both get the same type/subset/coercion enforcement — a named
    /// `:$param` used to skip this entirely (see
    /// `todo/tickets/named-parameter-user-subset-type-not-enforced-at-
    /// binding.md`). `source_name`/`source_type_constraint` are only
    /// meaningful for the positional arm's typed-container diagnostics
    /// (`Array[Int] $x = @untyped`); pass `None` for a named param.
    ///
    /// `predicate_verified` is `true` only when multi dispatch has just
    /// matched this exact value against this parameter to pick the winning
    /// candidate (`CallSite::skip_constraint_recheck`): a user `subset`
    /// constraint is then trusted instead of running its predicate a second
    /// time (#10986).
    pub(crate) fn check_and_coerce_param_type(
        &mut self,
        pd: &ParamDef,
        mut value: Value,
        source_name: Option<&str>,
        source_type_constraint: Option<&str>,
        predicate_verified: bool,
        // The argument-type key already decided every nominal check of this
        // parameter (a keyed stage program picked the routine): the plain
        // `type_matches_value` below is not repeated. The coercion, `@`/`%`,
        // `&` and capture arms are unaffected.
        nominal_verified: bool,
    ) -> Result<Value, RuntimeError> {
        // A non-slurpy `@`-sigil parameter binds directly to a Positional
        // argument, ignoring any `$`-itemization the caller's variable
        // carried: `sub f(@x) {...}; my $r = (^5); f($r)` binds `@x` to the
        // Range's five elements, exactly as `f((^5))` would. Real Raku
        // itemizes a Range/Seq/List held in a scalar variable (so it will
        // not flatten in ordinary list context), but that itemization
        // belongs to the caller's variable, not to `@x`'s own binding — an
        // Array never needed this step because an Array is already
        // non-flattening and so is never Scalar-wrapped by assignment. Strip
        // it before the Seq/LazyList-specific handling below so those checks
        // see the bare value regardless of how it arrived (issue found via
        // Math::Polynomial::Chebyshev's `chebyshev-rec(Str, UInt, @x, %cheb)`
        // multi candidate, invoked with a Range read from a `$`-sigil param).
        if pd.name.starts_with('@')
            && !pd.slurpy
            && let ValueView::Scalar(inner) = value.view()
            && self.type_matches_value("Positional", inner)
        {
            value = (*inner).clone();
        }
        // A gather can be infinite even when `.is-lazy` is False. Its captured
        // values do not reveal whether the body will terminate, so binding it
        // to an @ parameter must keep the source pullable. A List-context view
        // lets a bounded index fetch only the prefix it needs.
        // A Seq's List view similarly shares its deferred SeqBody.
        // `bound_from_seq` keeps the caller's Seq so a failed constraint check
        // below reports (and carries in `.got`) the Seq the caller passed, not
        // the List view it was rebound to (#10921).
        let mut bound_from_seq: Option<Value> = None;
        let seq_list_array_context = if pd.name.starts_with('@') {
            if let ValueView::LazyList(list) = value.view()
                && (list.is_genuinely_lazy()
                    || list.is_from_gather()
                    || value_type_name(&value) == "Seq")
            {
                let list = list.with_list_context();
                bound_from_seq = Some(value.clone());
                value = Value::lazy_list(crate::gc::Gc::new(list));
                true
            } else if let ValueView::Seq(body) = value.view() {
                let body = std::sync::Arc::clone(&body);
                // Rakudo binds an `@` parameter through `.cache`: the Seq is
                // reified once and kept, so the callee may read it any number
                // of times instead of the first consuming method stealing it.
                body.mark_cache_requested();
                bound_from_seq = Some(value.clone());
                value = Value::seq_list_view(&body);
                true
            } else {
                false
            }
        } else {
            false
        };
        let is_builtin_seq = matches!(value.view(), ValueView::Seq(body) if !body.is_lazy());
        // Only an `@` parameter binds through `PositionalBindFailover`, so the
        // role check (a full type walk for an object argument) is asked of
        // those alone.
        // A `Positional`-typed parameter (`sub f(Positional $p)`) binds a
        // Seq through the same failover (rakudo#4864).
        let positional_typed = pd
            .type_constraint
            .as_deref()
            .is_some_and(super::binds_through_positional_failover);
        if (pd.name.starts_with('@') || positional_typed)
            && !seq_list_array_context
            && (is_builtin_seq || self.type_matches_value("PositionalBindFailover", &value))
            && (is_builtin_seq || !self.type_matches_value("Positional", &value))
        {
            // A plain Seq binds through `.cache`, as an `@` parameter does: it
            // is reified once and kept, so the same Seq binds again later.
            if positional_typed
                && let ValueView::Seq(body) = value.view()
                && !body.is_lazy()
            {
                let body = std::sync::Arc::clone(&body);
                body.mark_cache_requested();
                value = Value::seq_list_view(&body);
            } else {
                value = self.coerce_positional_bind_failover(value)?;
            }
        }
        // A `::T` capture records the argument's type under `T`; it is not a
        // nominal check. Done before the constraint block so `::T Foo:D $x`
        // binds the capture AND enforces `Foo:D` (#7984) — the two used to be
        // mutually exclusive arms of one chain because both lived in the same
        // `Option<String>`.
        if let Some(captured_name) = pd.captured_type_name() {
            self.bind_type_capture(captured_name, &value);
        }
        // A value parameter given a `Buf` element or a QuantHash weight by
        // reference (a multi call keeps it for the candidate that writes it)
        // binds what it reads (#23213).
        if !pd.binds_caller_container()
            && !pd.is_variadic()
            && let Some(read) = crate::vm::vm_element_reference::fetch_element_ref(&value)
        {
            value = read;
        }
        // The invocant of a `Proxy` subclass's `my method FETCH` is the proxy
        // itself: reading it for a check would run that FETCH again.
        if pd.is_invocant && value.deref_container().is_proxy_value() {
            return Ok(value);
        }
        // A `Proxy` argument is type-checked by what its FETCH answers
        // (`sub f(Str $s is raw)` accepts a Proxy over a Str). An `is rw` /
        // `is raw` parameter that must keep the caller's Proxy re-binds it from
        // the caller's cell below, so only the checked value is the fetched one.
        // `Mu` accepts the Proxy as it is, so its FETCH has nothing to decide
        // (and AttrX::Mooish's builder re-entering its own FETCH would hang).
        // A `@`/`%` parameter carries an implicit `Positional`/`Associative` check.
        // So does an untyped `$x` or `:$x`, which binds the value read here.
        if pd.type_constraint.as_deref().is_some_and(|tc| tc != "Mu")
            || pd.type_constraint.is_none()
                && !value.is_proxy_object()
                && !pd.binds_caller_container()
                && !pd.is_variadic()
                && !pd.is_invocant
                && !pd.is_does_target()
            || (pd.name.starts_with(['@', '%']) && !pd.slurpy)
        {
            if value.is_proxy_value() {
                value = self.auto_fetch_proxy(&value)?;
            } else {
                // An accessor route can hand the Proxy inside a container.
                let inner = value.deref_container();
                if inner.is_proxy_value() {
                    value = self.auto_fetch_proxy(&inner)?;
                }
            }
        }
        if !predicate_verified
            && !nominal_verified
            && let Some(err) = self.enum_param_mismatch(pd, &value)
        {
            return Err(err);
        }
        if let Some(constraint) = &pd.type_constraint
            && (!pd.is_type_only()
                || (self.is_resolvable_type(constraint)
                    && !self.type_only_enum_value_shadows_alias(pd, constraint)
                    && !self.names_value_constant(constraint)))
        {
            // The constraint is a name of the routine's own lexical scope, not
            // a read of the caller's argument sources: it follows the frame's
            // static link even though the binder runs with links suppressed,
            // so `sub g(Neg $x)` does not resolve a calling block's `my
            // subset Neg` (ADR-20766, #21848).
            let resolved_constraint = crate::env::with_static_links_honoured(|| {
                self.written_param_constraint(pd, constraint)
                    .unwrap_or_else(|| self.resolved_type_capture_name(constraint))
            });
            // A native parameter takes the native value an object boxes.
            if !pd.name.starts_with(['@', '%', '&'])
                && let Some(held) =
                    self.types.native_value_in_object(&resolved_constraint, &value)
            {
                value = held;
            }
            // For &-sigil parameters, the type constraint specifies the
            // callable's return type, not the type of the value itself.
            // e.g. `Callable &x` means Callable[Callable], `Int &x` means Callable[Int].
            if pd.name.starts_with('&') {
                self.check_callable_param_returns(pd, &resolved_constraint, &value)?;
            } else if crate::qualified::is_type_capture(&resolved_constraint) {
                // `::?CLASS` / `::?ROLE` / `::(expr)`: reported as a capture by
                // `captured_type_name` and already bound above. They are no
                // nominal check, so skip the arms below as they always have.
            } else if !pd.name.starts_with(['@', '%'])
                && let Some((target, source)) = parse_coercion_type(&resolved_constraint)
            {
                // Coercion type: check source type if specified, then coerce.
                let display = param_display_name(pd);
                value = self
                    .bind_coercion_param_value(
                        &display,
                        &resolved_constraint,
                        target,
                        source,
                        value,
                    )
                    .map_err(|e| match e {
                        CoercionBindError::TypeCheck(e) => {
                            e.with_parameter_object(pd, Some(&*self))
                        }
                        // What a coercion throws is the answer.
                        CoercionBindError::Coerce(e) | CoercionBindError::Impossible(e) => e,
                    })?;
            } else if pd.name.starts_with('@') || pd.name.starts_with('%') {
                let expected = self
                    .typed_container_param_expected(&pd.name, &resolved_constraint)
                    .unwrap_or_else(|| resolved_constraint.clone());
                if !self.typed_container_param_matches(
                    &pd.name,
                    &resolved_constraint,
                    &value,
                    source_name,
                    source_type_constraint,
                ) {
                    // An Associative expectation names the argument by its
                    // type alone (`typecheck_binding_parameter_failure`).
                    let err = self.typecheck_binding_parameter_failure(
                        &param_display_name(pd),
                        &expected,
                        bound_from_seq.as_ref().unwrap_or(&value),
                    );
                    return Err(err.with_parameter_object(pd, Some(&*self)));
                }
            } else if !(predicate_verified && self.types.constraint_is_user_subset(&resolved_constraint))
                && !nominal_verified
                // A subset's `where` that throws raises its exception. The
                // check reads the constraint name through the frame's static
                // link too (see `resolved_constraint`).
                && !crate::env::with_static_links_honoured(|| {
                    self.type_matches_value_checked(&resolved_constraint, &value)
                })?
            {
                return Err(self.nominal_param_mismatch_error(pd, &resolved_constraint, &value));
            } else {
                value = self
                    .try_coerce_value_for_constraint(&resolved_constraint, value)?;
            }
            if (resolved_constraint.starts_with("Associative[")
                || resolved_constraint.starts_with("Hash["))
                && matches!(value.view(), ValueView::Array(..))
            {
                let mut map = ValueMap::default();
                if let ValueView::Array(items, ..) = value.view() {
                    for item in items.iter() {
                        if let ValueView::Pair(k, v) = item.view() {
                            map.insert(k.clone(), v.clone());
                        }
                    }
                }
                value = Value::hash(map);
            }
        }
        Ok(value)
    }

    /// Bind a call's arguments to a signature. A parameter the source spelled
    /// `$self` keeps the sigil-less `ParamDef.name` — signature introspection
    /// re-adds the sigil, and a *named* parameter matches its argument `Pair` by
    /// that name — but binds the reserved [`crate::env::LEX_SELF`] key
    /// ([`ParamDef::storage_name`], ADR-0061), never the `self` term, which only
    /// the frame record answers.
    ///
    /// Gated on [`ParamDef::declares_self_lexical`], NOT on the bare name: a
    /// parser-synthesized anonymous invocant (`method () { ... }`,
    /// `method (Foo:D:)`) is also recorded under the name `self` and declares no
    /// lexical.
    pub(crate) fn bind_function_args_values(
        &mut self,
        param_defs: &[ParamDef],
        params: &[String],
        args: &[Value],
    ) -> Result<Vec<(String, String)>, RuntimeError> {
        self.bind_function_args_values_with_syms(
            param_defs,
            params,
            args,
            CalleeArgsUsage::default(),
            &[],
            &[],
        )
    }

    /// [`Interpreter::bind_function_args_values`] for a role's TYPE parameters.
    ///
    /// Binding them is not a call of the routine being dispatched, yet the
    /// binder consumes the pending argument-source names, which belong to the
    /// method call that is resolving the role (`P[Int].m(@a)`). They are put
    /// back, so the method's own sigilless parameter still sees the caller's
    /// variable (#16937).
    // Cost: O(a), a = pending argument-source names (copied out and back).
    pub(crate) fn bind_role_type_args_values(
        &mut self,
        param_defs: &[ParamDef],
        params: &[String],
        args: &[Value],
    ) -> Result<Vec<(String, String)>, RuntimeError> {
        let saved_sources = self.dispatch.take_pending_call_arg_sources();
        // A role's parameters are `Mu` parameters where a sub's are `Any`:
        // a bare `::T` takes any type object, `Mu` included (`R[Mu]`), and an
        // untyped `$x` / `:$x` left unsupplied reads `Mu` (rakudo:
        // `role R[:$x] { method m { $x.raku } }` answers `Mu`, #17765). Say
        // so for the role's parameters, which bind through the sub machinery.
        let widens = |pd: &ParamDef| {
            pd.type_constraint.is_none()
                && (pd.is_bare_type_capture()
                    || !pd.name.starts_with(['@', '%', '&'])
                        && !pd.slurpy
                        && !pd.double_slurpy
                        && pd.sub_signature.is_none())
        };
        let bound = if param_defs.iter().any(widens) {
            let widened: Vec<ParamDef> = param_defs
                .iter()
                .map(|pd| {
                    let mut pd = pd.clone();
                    if widens(&pd) {
                        pd.type_constraint = Some("Mu".to_string());
                    }
                    pd
                })
                .collect();
            self.bind_function_args_values(&widened, params, args)
        } else {
            self.bind_function_args_values(param_defs, params, args)
        };
        self.dispatch.set_pending_call_arg_sources(saved_sources);
        bound
    }

    /// [`Interpreter::bind_function_args_values`] plus whether the routine
    /// reads the legacy argument array `@_` and named argument hash `%_`.
    ///
    /// That decides whether a `^`-placeholder routine may be over-supplied with
    /// positionals — see [`crate::opcode::CompiledCode::reads_args_array`] and
    /// #7619. `None` means the caller cannot tell, and keeps the historical
    /// lenient behaviour. A `%_` read similarly allows surplus named args.
    pub(crate) fn bind_function_args_values_with_argspec(
        &mut self,
        param_defs: &[ParamDef],
        params: &[String],
        args: &[Value],
        reads_args_array: Option<bool>,
        reads_args_hash: Option<bool>,
    ) -> Result<Vec<(String, String)>, RuntimeError> {
        self.bind_function_args_values_with_syms(
            param_defs,
            params,
            args,
            CalleeArgsUsage {
                reads: reads_args_array.zip(reads_args_hash),
                is_block: false,
                caller_topic_readonly: false,
                skip_constraint_recheck: false,
                arg_sources: ArgSourcesFrom::Pending,
                bare_args: crate::opcode::BareArgs::NONE,
            },
            &[],
            &[],
        )
    }

    /// [`Interpreter::bind_function_args_values_with_argspec`] plus the callee's
    /// **pre-interned parameter names**.
    ///
    /// Binding a parameter names it several times — the value bind, the type
    /// constraint, the readonly mark — and every one of those wants a `Symbol`.
    /// A registered routine already has them:
    /// [`CompiledFunction::precompute_param_name_syms`](crate::opcode::CompiledFunction::precompute_param_name_syms)
    /// interns `param_defs[i].name` once at registration time. Handing that slice
    /// over takes the per-call cost to zero; the benchmark behind #7766 spent
    /// ~12 `Symbol::intern` calls per `Test::ok` assertion here, the single
    /// largest remaining bucket.
    ///
    /// `param_name_syms` is index-parallel to `param_defs`, or empty. A caller
    /// that builds `param_defs` by hand (a `FunctionDef`/`SubData` path, a
    /// synthesized signature) passes `&[]` and every name is interned lazily as
    /// before. A slice whose length does not match `param_defs` is treated as
    /// empty rather than trusted, so a stale vector cannot mis-key a binding.
    pub(crate) fn bind_function_args_values_with_syms(
        &mut self,
        param_defs: &[ParamDef],
        params: &[String],
        args: &[Value],
        usage: CalleeArgsUsage,
        param_name_syms: &[Symbol],
        params_syms: &[Symbol],
    ) -> Result<Vec<(String, String)>, RuntimeError> {
        let CalleeArgsUsage {
            reads: args_usage,
            is_block,
            caller_topic_readonly,
            skip_constraint_recheck,
            arg_sources,
            bare_args,
        } = usage;
        let bound = self.bind_function_args_values_inner(
            param_defs,
            params,
            args,
            FunctionBindingOptions {
                reads_args_array: args_usage.map(|usage| usage.0),
                reads_args_hash: args_usage.map(|usage| usage.1),
                param_name_syms,
                params_syms,
                bind_self_lexical: false,
                is_block,
                caller_topic_readonly,
                skip_constraint_recheck,
                arg_sources,
                bare_args,
            },
        );
        bound.map_err(|e| {
            // Rakudo counts the positionals before it checks any type or looks
            // for a required named argument.
            // A signature of placeholders was counted by the bind itself.
            if (is_parameter_type_error(&e) || is_missing_named(&e))
                && (!param_defs.is_empty() || params.is_empty())
                && let Some(surplus) = surplus_positional_error(param_defs, args, false)
            {
                return surplus;
            }
            self.with_parameter_complaint(param_defs, e)
        })
    }

    /// [`Self::bind_param_value_sym`] for the parameter `pd`. A method's
    /// implicit invocant has no env key: the frame record holds it
    /// ([`Self::install_function_invocant`], ADR-14843).
    fn bind_pd_value_sym(
        &mut self,
        pd: &ParamDef,
        binding_name: &str,
        name_sym: Symbol,
        value: Value,
    ) {
        if pd.is_implicit_invocant() && binding_name == "self" && pd.default.is_none() {
            return;
        }
        self.bind_param_value_sym(binding_name, name_sym, value);
    }

    /// Record whether the sigilless parameter `name_sym`, bound to its default,
    /// is `writable`: it is when the default gave a container. The marks of a
    /// name of the caller's go.
    // Cost: O(1).
    fn note_sigilless_default(&mut self, name_sym: Symbol, writable: bool) {
        use crate::runtime::runtime_var_meta as meta;
        self.lexicals.sigilless_alias_seen = true;
        self.env
            .remove_sym(meta::sigilless_alias_key_for_sym(name_sym));
        self.env.insert_sym_noting(
            meta::sigilless_readonly_key_for_sym(name_sym),
            Value::truth(!writable),
        );
    }

    /// Bind a method's explicit parameters while keeping its implicit
    /// invocant under the plain `self` binding. `param_name_syms` holds the
    /// interned storage names of `param_defs` (index-parallel, or empty; see
    /// [`Self::bind_function_args_values_with_syms`]). An ordinary parameter spelled
    /// `$self` is a separate lexical in a method and therefore uses the
    /// reserved [`crate::env::LEX_SELF`] key.
    ///
    /// `skip_constraint_recheck`: the dispatch already ran this winner's
    /// predicates against `args` ([`CalleeArgsUsage::skip_constraint_recheck`]).
    /// `caller_topic_readonly`: the caller's `$_` was read-only before the
    /// method cleared it ([`CalleeArgsUsage::caller_topic_readonly`]).
    pub(crate) fn bind_method_function_args_values(
        &mut self,
        param_defs: &[ParamDef],
        params: &[String],
        args: &[Value],
        param_name_syms: &[Symbol],
        (skip_constraint_recheck, caller_topic_readonly): (bool, bool),
    ) -> Result<Vec<(String, String)>, RuntimeError> {
        // Read before anything the bind runs can make another call.
        let bare_args = self.dispatch.call_site_bare_args;
        self.bind_function_args_values_inner(
            param_defs,
            params,
            args,
            FunctionBindingOptions {
                reads_args_array: None,
                reads_args_hash: None,
                param_name_syms,
                params_syms: &[],
                bind_self_lexical: true,
                is_block: false,
                caller_topic_readonly,
                skip_constraint_recheck,
                arg_sources: ArgSourcesFrom::Pending,
                bare_args,
            },
        )
    }

    fn bind_function_args_values_inner(
        &mut self,
        param_defs: &[ParamDef],
        params: &[String],
        args: &[Value],
        options: FunctionBindingOptions<'_>,
    ) -> Result<Vec<(String, String)>, RuntimeError> {
        // Recorded before `args` is shadowed by the single-argument-rule
        // expansion below (`let args = filtered_args.as_slice();`), so this is
        // THIS call's own raw positional arity — the shape `pending_call_arg_sources`
        // must match to legitimately describe THIS call. See its validation
        // where the pending sources are consumed, a few lines down.
        let raw_args_len = args.len();
        // The call's own arguments, before hllizing and the single-argument
        // rule reshape them: what a requested call capture records.
        let call_args = args;
        // A redispatch frame pushed for this very bind (a proto body's, a
        // method wrapper chain's): its `|` capture's containers become what
        // `{*}` / `callsame` redispatch with. One-shot, so a nested call's
        // bind never sees it.
        let capture_handoff = self.dispatch.capture_handoff.take();
        // The elements of a slipped `|%h` where a parameter binds containers.
        let slip_cells = if self.dispatch.call_slip_hashes.is_empty() {
            None
        } else {
            let sources = match &options.arg_sources {
                ArgSourcesFrom::Pending => self.dispatch.pending_call_arg_sources_handle(),
                ArgSourcesFrom::Site(sources) => sources.clone(),
            };
            self.args_with_slip_elements(param_defs, args, sources.as_deref().map(|sources| sources.as_slice()))
        };
        let args = slip_cells.as_deref().unwrap_or(args);
        // Binding a Raku parameter hllizes a raw `VMArray`/`VMHash` argument
        // into the `List`/`Hash` over the same storage (ADR-12666).
        let hllized: Vec<Value>;
        let args = if args.iter().any(Value::needs_hllize_for_binding) {
            hllized = args.iter().cloned().map(Value::hllize_for_binding).collect();
            hllized.as_slice()
        } else {
            args
        };
        // Same discipline: taken at entry, armed only by the winner's own call
        // (`call_compiled_closure_in_unit`).
        let nominal_verified = std::mem::take(&mut self.dispatch.pending_nominal_verified);
        let FunctionBindingOptions {
            reads_args_array,
            reads_args_hash,
            param_name_syms,
            params_syms,
            bind_self_lexical,
            is_block,
            skip_constraint_recheck,
            caller_topic_readonly,
            arg_sources: arg_sources_from,
            bare_args,
        } = options;
        let owns_args_array = !is_block
            || reads_args_array != Some(false)
            || params.iter().any(|p| p == "@_")
            || param_defs.iter().any(|pd| pd.name == "@_");
        // Index-parallel or nothing, exactly as for `param_name_syms` below:
        // the legacy path indexes this by the `params` position it is binding,
        // so a slice that does not describe THIS signature would bind a
        // placeholder under another one's name.
        let legacy_name_syms: &[Symbol] = if params_syms.len() == params.len() {
            params_syms
        } else {
            debug_assert!(
                params_syms.is_empty(),
                "params_syms ({}) is neither empty nor parallel to params ({})",
                params_syms.len(),
                params.len(),
            );
            &[]
        };
        // Index-parallel or nothing: a length mismatch means the slice does not
        // describe THIS signature (a caller that passed a sibling's vector, or a
        // `param_defs` mutated after the precompute), and indexing it would bind
        // a parameter under another one's name. Falling back to the lazy intern
        // keeps such a caller correct at the old cost.
        let baked_name_syms: &[Symbol] = if param_name_syms.len() == param_defs.len() {
            param_name_syms
        } else {
            debug_assert!(
                param_name_syms.is_empty(),
                "param_name_syms ({}) is neither empty nor parallel to param_defs ({})",
                param_name_syms.len(),
                param_defs.len(),
            );
            &[]
        };
        let filtered_args: Vec<Value> = args
            .iter()
            .filter(|arg| !is_internal_named_arg(&unwrap_varref_value((*arg).clone())))
            .cloned()
            .collect();
        let plain_args: Vec<Value> = filtered_args
            .iter()
            .cloned()
            .map(unwrap_varref_value)
            .collect();
        // Always set @_ for legacy Perl-style argument access.
        // Skip the insert when args are empty and @_ is already empty,
        // to avoid triggering Arc::make_mut deep clone on the CoW env.
        // `@_` is one of the fixed env keys EVERY compiled call writes, so its
        // symbol is pre-interned (`wk::positional_slurpy`) rather than re-hashed
        // per call (#7736).
        // Only the running frame's own `@_` counts: a caller's empty `@_` is
        // another routine's variable (ADR-12529 phase 3).
        let args_key = crate::symbol::wk::positional_slurpy();
        // A method of a class in a routine has the routine's `@_` in its
        // capture, a shared cell installed in the frame before this.
        let skip_at_underscore = !owns_args_array
            || self.env.get_sym_in_frame(args_key).is_some_and(|v| match v.view() {
                ValueView::Array(elems, _) => plain_args.is_empty() && elems.is_empty(),
                ValueView::ContainerRef(_) => !params.iter().any(|p| p == "@_"),
                _ => false,
            });
        if !skip_at_underscore {
            self.env
                .insert_sym(args_key, Value::real_array(plain_args.clone()));
        }
        // Single-argument rule: when exactly one positional arg is a Seq/List
        // and the function expects multiple positional params, flatten the Seq/List
        // into individual positional args.
        let filtered_args: Vec<Value> = {
            let positional_count = filtered_args
                .iter()
                .filter(|a| {
                    !is_pair_arg(a)
                })
                .count();
            let required_positional_count = param_defs
                .iter()
                .filter(|pd| {
                    !pd.named
                        && !pd.slurpy
                        && !pd.double_slurpy
                        && !pd.onearg
                        && !pd.optional_marker
                        && !pd.name.is_empty()
                        && !pd.name.starts_with(':')
                        && !pd.is_invocant
                        && pd.default.is_none()
                })
                .count();
            if positional_count == 1 && required_positional_count >= 2 {
                // Check if the single positional arg is a Seq or non-itemized Array/List
                let single_pos = filtered_args.iter().find(|a| {
                    !is_pair_arg(a)
                });
                let named_args: Vec<Value> = filtered_args
                    .iter()
                    .filter(|a| {
                        is_pair_arg(a)
                    })
                    .cloned()
                    .collect();
                if let Some(single) = single_pos {
                    let unwrapped = unwrap_varref_value(single.clone());
                    match unwrapped.view() {
                        ValueView::Seq(items) => {
                            let mut expanded = items.to_vec();
                            expanded.extend(named_args);
                            expanded
                        }
                        // A bare `@array` argument is a SINGLE Positional in Raku;
                        // it does NOT auto-flatten to fill several scalar params
                        // (`sub f($x,$y,$z){}; f(@a)` is a too-few-arguments error —
                        // only `f(|@a)` flattens). So an Array is left intact here;
                        // an itemized Slip also supplies just one argument
                        // (the receiver of Slip.tree, for example).
                        ValueView::Slip(items) if !unwrapped.slip_is_itemized() => {
                            let mut expanded = items.to_vec();
                            expanded.extend(named_args);
                            expanded
                        }
                        _ => filtered_args,
                    }
                } else {
                    filtered_args
                }
            } else {
                filtered_args
            }
        };
        let args = filtered_args.as_slice();
        // A native/interpreter-carrier builtin (e.g. `reduce`, `EVAL`) that
        // peeks `pending_call_arg_sources` for ITS OWN args (`tail`'s rw-alias
        // check, `classify`'s writeback) keeps it installed for the whole
        // duration of its call — including any NESTED closure/sub invocation
        // it makes internally (`reduce`'s callback block, called once per
        // item). Such a nested call's own args have nothing to do with the
        // outer call's recorded source names, so a length mismatch against
        // THIS call's own raw arity proves the vector is stale (left over
        // from that outer call) rather than genuinely describing this one —
        // discard it instead of binding a same-named outer variable's type
        // constraint (or rw-alias) onto an unrelated parameter here (#8614:
        // `reduce -> blob32 $b, $i {...}, $M, |^3` bound the untyped `$i`
        // to `blob32`, `reduce`'s own second argument `$M`'s type, because
        // `dispatch_func_call_inner`'s interpreter-carrier fallback sets
        // `pending_call_arg_sources` to `reduce`'s own 5-element arg list
        // before calling `reduce`, and only clears it once `reduce` --
        // including every one of its nested block calls -- has returned).
        let arg_sources = match arg_sources_from {
            ArgSourcesFrom::Pending => self.dispatch.take_pending_call_arg_sources_shared(),
            ArgSourcesFrom::Site(sources) => sources,
        }
        .filter(|sources| sources.len() == raw_args_len)
        .map(|sources| super::readonly_reflection::sources_naming_containers(sources, call_args));
        // §1.4/§1.5: snapshot the compiler-baked arg-source slots NOW (before any
        // default-expression evaluation makes a nested call that would clobber the
        // shared field). Folded into `pending_rw_writeback_slots` at return time for
        // ONLY the actual rw-binding sources (see `fold_rw_writeback_slots`) — a
        // non-rw source must NOT be recorded, or its stale slot would be picked up
        // by an unrelated later writeback of the same name in this frame.
        let arg_source_slots = std::mem::take(&mut self.dispatch.call_arg_source_slots);
        let mut rw_bindings = Vec::new();
        self.fill_call_capture(
            call_args,
            arg_sources.as_deref().map(|sources| sources.as_slice()),
            &arg_source_slots,
            &mut rw_bindings,
        );
        // `@`/`%` params whose argument came from a named caller container but
        // which take no `rw_bindings` entry (supplied *named* container params
        // don't register an exit writeback) — recorded solely so the
        // container-descriptor `.name` pass at the end can report the caller's
        // name instead of "element".
        let mut container_param_sources: Vec<(String, String)> = Vec::new();
        let mut raw_nonlvalue_params: Vec<String> = Vec::new();
        // `$` parameters bound raw to an Array/Hash: they alias the caller's
        // aggregate (a `does` reblesses it), but assignment to the name is
        // refused like a non-lvalue's (#20838).
        let mut raw_aggregate_params: Vec<String> = Vec::new();
        // An invocant parameter that captures its type (`::T $self:`) binds
        // the capture to the invocant. Only such a signature asks for `self`:
        // any other routine's probe found the caller's `self` (ADR-12529
        // phase 3). Both are fixed per-call method-entry keys with
        // pre-interned symbols (#7736).
        let invocant_captures = param_defs.iter().filter_map(|pd| {
            pd.is_invocant
                .then(|| pd.captured_type_name())
                .flatten()
        });
        let mut invocant_captures = invocant_captures.peekable();
        if invocant_captures.peek().is_some()
            && let Some(invocant_value) = self
                .frame_fixture_value(crate::symbol::wk::self_())
                .or_else(|| self.frame_fixture_value(crate::symbol::wk::class_decl()))
        {
            for captured_name in invocant_captures {
                self.bind_type_capture(captured_name, &invocant_value);
            }
        }
        if param_defs.is_empty() {
            if params.is_empty() {
                // No param_defs and no placeholder params -- nothing to bind.
                // Argument rejection (for named subs with empty signature) is handled
                // by callers that set `empty_sig` on FunctionDef / CompiledFunction.
                self.fold_rw_writeback_slots(&rw_bindings, &arg_source_slots);
                return Ok(rw_bindings);
            }
            // Legacy path: bind positional placeholders ($^a, $^b) by position,
            // and named placeholders ($:name) by matching Pair arg keys.
            //
            // A `ValuePair(Str, _)` is normally a colonpair passed positionally
            // that should feed a `$:name` named placeholder. But a pointy block
            // `-> $p {...}` reaches this path with a plain positional param (and
            // no named placeholders), and `.first`/`.sort`/etc. pass Hash/Pair
            // elements as `ValuePair(Str, _)` via `pair_as_positional`: those
            // must bind to `$p` positionally. So when the param list has a plain
            // positional name, treat `ValuePair(Str, _)` as positional (and not
            // as a named arg) — otherwise the pair is dropped and `$p` is unbound.
            // Likewise for positional placeholders (`sub f { $^x.key }`) when no
            // `$:name` placeholder exists to receive a colonpair: a Pair held in a
            // variable is then an ordinary positional (`f($pair)`).
            let promote_valuepair_positional = legacy_has_plain_positional_param(params)
                || (legacy_has_positional_placeholder(params)
                    && !legacy_has_named_placeholder(params));
            let positional_args: Vec<Value> = plain_args
                .iter()
                // Tag probes first here and below: `view()` would
                // materialize a lazy Match argument (a subst block's `$/`).
                .filter(|a| !a.is_any_pair_value() || match a.view() {
                    ValueView::Pair(..) => false,
                    ValueView::ValuePair(key, _) if matches!(key.view(), ValueView::Str(..)) => {
                        promote_valuepair_positional
                    }
                    _ => true,
                })
                .cloned()
                .collect();
            let named_args: Vec<(String, Value)> = plain_args
                .iter()
                .filter_map(|a| {
                    if !a.is_any_pair_value() {
                        return None;
                    }
                    if let ValueView::Pair(key, val) = a.view() {
                        Some((key.clone(), val.clone()))
                    } else if let ValueView::ValuePair(key, val) = a.view() {
                        if promote_valuepair_positional {
                            return None;
                        }
                        if let ValueView::Str(name) = key.view() {
                            Some((name.to_string(), val.clone()))
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                })
                .collect();
            let mut consumed_named: rustc_hash::FxHashSet<String> =
                rustc_hash::FxHashSet::default();
            // Used only for the "too few positionals" message below (Raku's
            // wording, not this legacy binder's own). A "too many" check is
            // deliberately NOT added here: a `^`-twigil placeholder sub whose
            // body also references bare `@_`/`%_` legitimately accepts more
            // positionals than its placeholders alone (leftovers flow into
            // `@_`, see the unconditional insert below) -- e.g.
            // `sub f { [@_[0], @^arr.elems] }` -- and nothing in `params`
            // distinguishes that shape from one that should reject extras
            // (todo/tickets/template-mojo-residual-failures.md discusses the
            // one-sided fix that was tried and reverted here: it required
            // reserving a synthetic `params` entry, which leaks into the
            // ~80 other call sites that read a Sub's raw `params`, e.g.
            // multi-dispatch candidate arity matching in
            // `methods_signature_candidates.rs`).
            let required_positional_count = params
                .iter()
                .filter(|p| {
                    let named_key = p
                        .strip_prefix(':')
                        .or_else(|| p.strip_prefix("@:"))
                        .or_else(|| p.strip_prefix("%:"))
                        .or_else(|| p.strip_prefix("&:"));
                    named_key.is_none()
                })
                .count();
            // A params list made ENTIRELY of plain (non-placeholder, non-named)
            // identifiers is the shape a bare pointy block (`-> $a { }`,
            // compiled via `Expr::Lambda`) or a non-mutating WhateverCode
            // (`*+1`) takes: every REAL identifier requires exactly one
            // positional argument, with no `@_`/`%_` overflow to catch a
            // short call (that combination is rejected at compile time --
            // see the "too many" check below). Computed before the bind loop
            // so a short call can reject up front, atomically, rather than
            // partially binding the params the caller did supply and leaving
            // the trailing one(s) unbound for the body to read as an
            // undeclared variable (#8353).
            //
            // Checked against `arity_positional_count`, NOT `positional_args`:
            // `positional_args` leaves out a `ValuePair` whenever the params
            // carry no plain positional name to promote it to (a `$:name`-only
            // placeholder list), and counting it as "0 positionals supplied"
            // there would be a false "too few". `arity_positional_count`
            // counts anything that is not a genuinely-named `Pair`, so a truly
            // empty call (`(* + 1)()`) still correctly reports "too few" while
            // a `.sort(-*.value)`-style Pair-element call does not
            // (`t/routines/closure/whatevercode-pair-arg-arity.t`). A bare
            // WhateverCode's `["_"]` and a `-> $_` block DO promote: their `_`
            // is a real positional parameter, and a positional Pair handed to
            // one by a caller that does not also topicalize it (a Supply
            // callback, #8825) must still bind to it.
            let arity_positional_count = plain_args
                .iter()
                .filter(|a| !(a.is_any_pair_value() && matches!(a.view(), ValueView::Pair(..))))
                .count();
            let has_placeholder = |p: &String| {
                p.starts_with('^')
                    || p.starts_with("@^")
                    || p.starts_with("%^")
                    || p.starts_with("&^")
            };
            let has_named_placeholder = |p: &String| {
                p.starts_with(':')
                    || p.starts_with("@:")
                    || p.starts_with("%:")
                    || p.starts_with("&:")
            };
            let all_plain_positional = params
                .iter()
                .all(|p| !has_placeholder(p) && !has_named_placeholder(p));
            if all_plain_positional && arity_positional_count < required_positional_count {
                return Err(RuntimeError::new(format!(
                    "Too few positionals passed; expected {} argument{} but got {}",
                    required_positional_count,
                    if required_positional_count == 1 {
                        ""
                    } else {
                        "s"
                    },
                    arity_positional_count
                )));
            }
            // A placeholder routine rejects a surplus too, before it looks for
            // its named ones -- UNLESS its body reads a bare `@_`, which is
            // where the leftovers go. Measured against rakudo (#7619, #24325):
            //
            //   sub a { $^x }              f(1,2,3)  dies, "expected 1 argument but got 3"
            //   sub b { $^x; @_.elems }    f(1,2,3)  answers 2 -- the surplus IS `@_`
            //   sub c { $:x }              f(1)      dies, "expected 0 arguments but got 1"
            //   sub d { $^x; %_.elems }    f(1,2,3)  dies -- `%_` does NOT buy it
            //
            // A caller that cannot tell `a` from `b` passes `None` and stays
            // lenient.
            if !all_plain_positional
                && reads_args_array == Some(false)
                && positional_args.len() > required_positional_count
            {
                return Err(RuntimeError::new(super::arity_message::too_many_positionals(
                    required_positional_count,
                    required_positional_count,
                    positional_args.len(),
                )));
            }
            let mut positional_idx = 0usize;
            for (param_idx, param) in params.iter().enumerate() {
                // The pre-interned name for this `params` slot, when the caller
                // supplied one (#8302); `None` falls back to the lazy intern.
                let param_sym = legacy_name_syms.get(param_idx).copied();
                // Named placeholder: $:f, @:f, %:f -- match by Pair key
                let named_key = param
                    .strip_prefix(':')
                    .or_else(|| param.strip_prefix("@:"))
                    .or_else(|| param.strip_prefix("%:"))
                    .or_else(|| param.strip_prefix("&:"));
                if let Some(key) = named_key {
                    // Use rfind so the rightmost named argument wins
                    if let Some((_, val)) = named_args.iter().rfind(|(k, _)| k == key) {
                        match param_sym {
                            Some(sym) => self.bind_param_value_sym(param, sym, val.clone()),
                            None => self.bind_param_value(param, val.clone()),
                        }
                        // Also bind the bare :key for GetArrayVar/GetHashVar fallback
                        self.env.insert(format!(":{}", key), val.clone());
                        consumed_named.insert(key.to_string());
                    } else {
                        // A named placeholder is a required parameter.
                        return Err(RuntimeError::typed_msg(
                            "X::AdHoc",
                            format!("Required named parameter '{key}' not passed"),
                        ));
                    }
                } else if positional_idx < positional_args.len() {
                    let value = positional_args[positional_idx].clone();
                    if param.starts_with("&^") && !self.type_matches_value("Callable", &value) {
                        return Err(self.typecheck_binding_parameter_failure(
                            &param.replacen('^', "", 1),
                            "Callable",
                            &value,
                        ));
                    }
                    if param.starts_with("@^") && !self.type_matches_value("Positional", &value) {
                        return Err(self.typecheck_binding_parameter_failure(
                            &param.replacen('^', "", 1),
                            "Positional",
                            &value,
                        ));
                    }
                    if param.starts_with("%^") && !self.type_matches_value("Associative", &value) {
                        return Err(self.typecheck_binding_parameter_failure(
                            &param.replacen('^', "", 1),
                            "Associative",
                            &value,
                        ));
                    }
                    // Legacy-path plain `$` params (pointy blocks whose defs
                    // did not survive, placeholders `$^a`) are item bindings
                    // too; aggregate/callable/sigilless params bind raw. The
                    // topic name "_" is excluded inside the helper.
                    let value = if !param.starts_with(['@', '%', '&', '\\']) {
                        // A slipped element may arrive as its container
                        // (`f(|@a)`); a read-only parameter takes its value.
                        let value = if param == "_" { value } else { value.into_deref() };
                        Self::itemize_scalar_store(param, value)
                    } else if param.starts_with('%') {
                        // A `%`-sigil placeholder (`%^o`) decontainerizes on
                        // bind like every other `%` parameter.
                        value.deitemize_for_sigil_bind()
                    } else {
                        value
                    };
                    match param_sym {
                        // A method's injected invocant is the frame record's.
                        Some(_) | None
                            if param == "self"
                                && !crate::ast::param_names_declare_self_lexical(params) => {}
                        // An ordinary `$self` parameter is the reserved lexical.
                        Some(_) | None if param == "self" => {
                            self.bind_param_value(crate::env::LEX_SELF, value)
                        }
                        Some(sym) => self.bind_param_value_sym(param, sym, value),
                        None => self.bind_param_value(param, value),
                    }
                    positional_idx += 1;
                } else if param.starts_with('^')
                    || param.starts_with("@^")
                    || param.starts_with("%^")
                    || param.starts_with("&^")
                {
                    return Err(RuntimeError::new(format!(
                        "Too few positionals passed; expected {} argument{} but got {}",
                        required_positional_count,
                        if required_positional_count == 1 {
                            ""
                        } else {
                            "s"
                        },
                        positional_args.len()
                    )));
                }
            }
            // `all_plain_positional` always rejects a surplus too (that shape
            // only arises from an explicit single-param pointy block or a
            // non-mutating WhateverCode, neither of which can coexist with a
            // body `@_`/`%_` read -- Raku rejects that combination at compile
            // time with `X::Signature::Placeholder`, so it is never
            // ambiguous); computed above, before the bind loop, alongside the
            // "too few" check for the same shape.
            //
            if all_plain_positional
                && positional_idx < positional_args.len()
            {
                return Err(RuntimeError::new(format!(
                    // Rakudo says "1 argument", not "1 arguments"; the
                    // same `argument{}` shape the "too few" arm above uses.
                    "Too many positionals passed; expected {} argument{} but got {}",
                    required_positional_count,
                    if required_positional_count == 1 {
                        ""
                    } else {
                        "s"
                    },
                    positional_args.len()
                )));
            }
            // Pre-interned key (#7736 / #8302): this is the legacy binding path
            // EVERY pointy-block and placeholder call takes, so a by-name insert
            // re-hashed `"@_"` -- and allocated a `String` for it -- per call.
            if owns_args_array {
                self.env.insert_sym(
                    crate::symbol::wk::positional_slurpy(),
                    Value::real_array(if bare_args.positional
                        && crate::runtime::callback_containers::all_bare_scalars(
                            &positional_args[positional_idx..],
                        ) {
                        positional_args[positional_idx..]
                            .iter()
                            .cloned()
                            .map(Value::bound_element)
                            .collect()
                    } else {
                        positional_args[positional_idx..].to_vec()
                    }),
                );
            }
            // An implicit placeholder signature has a named slurpy only when
            // its body reads `%_`. A named placeholder consumes its own key,
            // but does not accept other names by itself.
            if !named_args.is_empty()
                && reads_args_hash == Some(false)
                && !params.iter().any(|p| p == "%_")
                // A ValuePair is a positional Pair value (for example an
                // element passed to a WhateverCode by `.sort`), even though
                // the legacy named-placeholder binder can match its key.
                && let Some(key) = plain_args
                    .iter()
                    .filter_map(|arg| match arg.view() {
                        ValueView::Pair(key, _) => Some(key),
                        _ => None,
                    })
                    .find(|key| !consumed_named.contains(*key))
            {
                return Err(RuntimeError::new(format!(
                    "Unexpected named argument '{}' passed",
                    key
                )));
            }
            // Insert %_ if explicitly listed in params, if named placeholders
            // ($:Name) are present, or if the sub uses any `^`-twigil placeholder.
            // WhateverCode closures use this legacy path with params like ["_"]
            // (no `^`), and must NOT overwrite the caller's %_ hash.
            if params
                .iter()
                .any(|p| p == "%_" || p.starts_with(':') || p.contains('^'))
            {
                let mut leftover_named = ValueMap::default();
                for (key, val) in named_args {
                    if !consumed_named.contains(&key) {
                        leftover_named.insert(key, val);
                    }
                }
                if bare_args.named {
                    bare_named_values(&mut leftover_named);
                }
                self.env
                    .insert("%_".to_string(), Value::hash_bare_values(leftover_named));
            }
            self.fold_rw_writeback_slots(&rw_bindings, &arg_source_slots);
            return Ok(rw_bindings);
        }
        // The set of explicit named parameter keys, so that a slurpy
        // (`*%rest`, `*@`, `**@`) can exclude args already bound to named
        // params. Only the slurpy arms read it, so it is built on first use:
        // an ordinary named call (`foo(:color($_))`) built the set -- one
        // `String` per key plus the alias keys of every rename -- on every
        // call to throw it away (#7573).
        // Cost: O(1) until first read; then O(n + a), n = named params,
        // a = their nested alias keys.
        let explicit_named_keys = std::cell::LazyCell::new(|| -> rustc_hash::FxHashSet<String> {
            param_defs
            .iter()
            .filter(|pd| (pd.named || pd.name.starts_with(':')) && !pd.slurpy)
            .flat_map(|pd| {
                let name = if pd.name.starts_with(':') {
                    &pd.name[1..]
                } else if let Some(rest) = pd
                    .name
                    .strip_prefix("@:")
                    .or_else(|| pd.name.strip_prefix("%:"))
                    .or_else(|| pd.name.strip_prefix("&:"))
                {
                    rest
                } else if pd.named {
                    let after_sigil = pd
                        .name
                        .strip_prefix('@')
                        .or_else(|| pd.name.strip_prefix('%'))
                        .or_else(|| pd.name.strip_prefix('&'))
                        .unwrap_or(&pd.name);
                    after_sigil
                        .strip_prefix('!')
                        .or_else(|| after_sigil.strip_prefix('.'))
                        .or_else(|| after_sigil.strip_prefix('*'))
                        .unwrap_or(after_sigil)
                } else {
                    &pd.name
                };
                // A nested alias chain (`:variety(:style(...))`) makes every
                // level's name a valid caller key, so exclude them all from the
                // slurpy `*%rest` capture too.
                let mut keys = vec![name.to_string()];
                if pd.named_alias
                    && let Some(sub_params) = &pd.sub_signature
                {
                    keys.extend(collect_nested_named_alias_keys(sub_params));
                }
                keys
            })
            .collect()
        });
        // The number of positionals is settled before any of them is bound: no
        // type check, coercion or `where` clause runs for a call whose count
        // cannot fit (#23833).
        if let Some(err) = surplus_positional_error(param_defs, &plain_args, bind_self_lexical) {
            return Err(self.name_generic_routine(param_defs, err));
        }
        if lacks_required_positional(param_defs, args) {
            let err = missing_positional_error(param_defs, args, bind_self_lexical);
            return Err(self.name_generic_routine(param_defs, err));
        }
        let mut positional_idx = 0usize;
        for (param_idx, pd) in param_defs.iter().enumerate() {
            let storage_name = pd.storage_name();
            let binding_name = if pd.declares_self_lexical() {
                crate::env::LEX_SELF
            } else {
                storage_name.as_ref()
            };
            // One Symbol per parameter for the whole per-parameter path below
            // (value bind, type constraint, readonly mark), instead of one per
            // helper (#7736). Served from the callee's registration-time
            // `param_name_syms` when the caller had one, so a compiled routine
            // interns nothing at all here (#7766); otherwise interned lazily, so
            // an arm that never names the parameter still interns nothing.
            let pd_name_cell = std::cell::OnceCell::new();
            let pd_name_sym = || {
                if binding_name == storage_name {
                    baked_param_name_sym(baked_name_syms, param_idx, pd).unwrap_or_else(|| {
                        *pd_name_cell.get_or_init(|| Symbol::intern(binding_name))
                    })
                } else {
                    Symbol::intern(binding_name)
                }
            };
            if pd.onearg {
                // +@ (single-argument rule slurpy): if exactly one remaining positional
                // arg is Iterable (Array, List, etc.), use its elements directly.
                // Otherwise, collect remaining args like *@ (flattening slurpy).
                let remaining_positional: Vec<_> = args[positional_idx..]
                    .iter()
                    .filter(|a| {
                        !is_pair_arg(a)
                    })
                    .cloned()
                    .collect();
                // Type preservation under the single-argument rule for a single
                // `Seq` argument (Rakudo): a sigilless `+a` keeps the Seq as a Seq
                // (`a.WHAT === Seq`); an array `+@a` exposes it as a re-iterable
                // List (`@a.WHAT === List`). Captured before `items` consumes the
                // borrow; `None` for every other shape (→ plain Array as before).
                let single_seq = if remaining_positional.len() == 1 {
                    match unwrap_varref_value(remaining_positional[0].clone()).view() {
                        // A List view (`$seq.list`) is a List argument.
                        ValueView::Seq(arr)
                            if pd.sigilless
                                || !matches!(
                                    arr.view(),
                                    crate::value::SeqView::List | crate::value::SeqView::ItemList
                                ) =>
                        {
                            Some(arr.clone())
                        }
                        _ => None,
                    }
                } else {
                    None
                };
                let single_lazy = if remaining_positional.len() == 1 {
                    let single = unwrap_varref_value(remaining_positional[0].clone());
                    super::slurpy_lazy::deferred_onearg(pd, &single)
                } else {
                    None
                };
                if let Some(lazy_value) = single_lazy {
                    positional_idx = args.len();
                    if !pd.name.is_empty() {
                        if pd.sigilless {
                            self.lexicals.sigilless_alias_seen = true;
                            self.env
                                .insert_sym_noting(crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(pd_name_sym()), Value::TRUE);
                            self.env.remove_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym()));
                            self.bind_param_value_sym(
                                binding_name,
                                pd_name_sym(),
                                lazy_value.clone(),
                            );
                        } else {
                            let key = array_key(&pd.name);
                            self.bind_param_value(&key, lazy_value.clone());
                            self.bind_param_type_constraint(&key, self.param_container_type(pd).as_deref());
                        }
                    }
                    self.check_where_constraint_against_value(pd, &lazy_value)?;
                    if let Some(sub_params) = &pd.sub_signature {
                        self.bind_param_parts(pd, sub_params, &lazy_value)?;
                    }
                    continue;
                }
                // `+@a is raw`, `is rw` and `+a` alias the caller's scalar containers
                // like `*@a is raw` does: each element that names a plain caller
                // variable (or already is a cell, `$ = 1`) binds as that
                // variable's shared cell, written back at return.
                let raw_alias = !pd.name.is_empty() && pd.collects_containers();
                let raw_alias_key = if pd.sigilless {
                    binding_name.to_string()
                } else {
 array_key(&pd.name)
 };
                let remaining_idx: Vec<usize> = (positional_idx..args.len())
                    .filter(|i| {
                        !matches!(
                            unwrap_varref_value(args[*i].clone()).view(),
                            ValueView::Pair(..)
                        )
                    })
                    .collect();
                let items = if remaining_positional.len() == 1 {
                    let single = unwrap_varref_value(remaining_positional[0].clone());
                    // A bare Array/Hash subclass instance holds the argument
                    // list; another iterable object is one element (#23220).
                    let single = Self::bare_subclass_storage(&single).unwrap_or(single);
                    // ADR-0058: a lone `.map`/`.grep` argument is a Seq whose
                    // callback has not run, and the `Seq` arm below reads its
                    // elements through pure code, which cannot pull -- so
                    // `sub f(+@a) { @a }; f((1,2,3).map({$_}))` collected the
                    // empty seed and answered `()`. Tag-probed, so this is one
                    // relaxed check for every other argument shape.
                    self.pulling_for_binding(|vm| vm.reify_map_grep_seq(&single))?;
                    self.read_hyper_seq(&single, crate::value::HyperRead::Iterator)?;
                    // A plain gather is read whole here too (ADR-11678).
                    self.pulling_for_binding(|vm| vm.reify_gather_seq(&single))?;
                    // The `gather` / sequence-operator twin of the `.map`/`.grep`
                    // reification above: a finite LazyList is an iterable single
                    // argument, so it becomes the argument LIST rather than one
                    // element of it. A genuinely lazy one never gets here -- the
                    // `single_lazy` branch above binds it whole and `continue`s.
                    let forced = match single.view() {
                        ValueView::LazyList(ll) if !ll.is_genuinely_lazy() => {
                            Some(self.pulling_for_binding(|vm| vm.force_lazy_list_vm(&ll))?)
                        }
                        _ => None,
                    };
                    if let Some(values) = forced {
                        values
                    } else {
                        match single.view() {
                            ValueView::Array(arr, kind) if !kind.is_itemized() => {
                                // An array source (`f(@arr)` to `+@a is raw`): each
                                // element binds `@arr[idx]`'s own container,
                                // promoted in place, as for `*@a is raw`. The
                                // body writes that container, so nothing is
                                // written back by name (ADR-19693 D1).
                                let source_is_variable = raw_alias
                                    && (indexed_varref_from_value(&remaining_positional[0])
                                        .is_some()
                                        || arg_sources
                                            .as_ref()
                                            .and_then(|names| names.get(remaining_idx[0]))
                                            .is_some_and(Option::is_some));
                                if source_is_variable {
                                    (0..arr.len())
                                        .filter_map(|idx| single.array_slot_ref(idx, true))
                                        .collect()
                                } else {
                                    arr.to_vec()
                                }
                            }
                            ValueView::Slip(arr) => arr.to_vec(),
                            // An itemized List is one element, also one that
                            // reads a Seq (`$s.list`); a Seq is the list.
                            ValueView::Seq(body)
                                if matches!(body.view(), crate::value::SeqView::ItemList) =>
                            {
                                vec![single.clone()]
                            }
                            ValueView::Seq(arr)
                            | ValueView::HyperSeq(arr)
                            | ValueView::RaceSeq(arr) => arr.to_vec(),
                            ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. } => {
                                // A single iterable argument is used as the argument
                                // list: a finite range flattens to its elements.
                                let mut items = Vec::new();
                                flatten_into_slurpy(std::slice::from_ref(&single), &mut items);
                                items
                            }
                            // A bare Hash is the list of its pairs.
                            ValueView::Hash(_) if !single.hash_is_itemized() => {
                                let mut items = Vec::new();
                                flatten_into_slurpy(std::slice::from_ref(&single), &mut items);
                                items
                            }
                            _ if raw_alias => {
                                let arg_source = arg_sources
                                    .as_ref()
                                    .and_then(|names| names.get(remaining_idx[0]))
                                    .and_then(|n| n.as_ref());
                                let source_slot = Self::arg_source_slot(
                                    &remaining_positional[0],
                                    arg_source.map(String::as_str),
                                    &arg_source_slots,
                                );
                                vec![self.capture_positional_container(
                                    &remaining_positional[0],
                                    crate::runtime::types::CaptureSource {
                                        name: arg_source,
                                        slot: source_slot,
                                    },
                                    Some(&raw_alias_key),
                                    0,
                                    &mut rw_bindings,
                                    param_defs,
                                )]
                            }
                            _ => vec![single.clone()],
                        }
                    }
                } else {
                    // Multiple top-level args: the single-argument rule does NOT
                    // flatten them — each top-level argument becomes one element
                    // (e.g. `f(1..3, 4)` is a 2-element list, the range is not
                    // expanded). Only Slips flatten, since slips always flatten.
                    let mut items = Vec::new();
                    for (k, raw_val) in remaining_positional.into_iter().enumerate() {
                        let val = unwrap_varref_value(raw_val.clone());
                        match val.view() {
                            ValueView::Pair(..) => {} // skip named args
                            ValueView::Slip(arr) => {
                                flatten_into_slurpy(&arr, &mut items);
                            }
                            _ if raw_alias => {
                                let arg_source = arg_sources
                                    .as_ref()
                                    .and_then(|names| names.get(remaining_idx[k]))
                                    .and_then(|n| n.as_ref());
                                let elem_idx = items.len();
                                let source_slot = Self::arg_source_slot(
                                    &raw_val,
                                    arg_source.map(String::as_str),
                                    &arg_source_slots,
                                );
                                items.push(self.capture_positional_container(
                                    &raw_val,
                                    crate::runtime::types::CaptureSource {
                                        name: arg_source,
                                        slot: source_slot,
                                    },
                                    Some(&raw_alias_key),
                                    elem_idx,
                                    &mut rw_bindings,
                                    param_defs,
                                ));
                            }
                            _ => {
                                items.push(val.clone());
                            }
                        }
                    }
                    items
                };
                positional_idx = args.len(); // consume all remaining args
                let slurpy_value = if let Some(seq_body) = &single_seq {
                    if pd.sigilless {
                        // `+a` binding a lone Seq: keep it a Seq (same body —
                        // preserves reification/consumption identity).
                        Value::seq_body(seq_body.clone())
                    } else if pd.traits.iter().any(|t| t == "copy") {
                        // `+@a is copy` owns an Array whatever it was given.
                        Value::array(items).into_param_copy('@')
                    } else {
                        // `+@a` binding a lone Seq: a re-iterable List.
                        Value::array(items)
                    }
                } else if pd.sigilless {
                    // A *sigilless* single-argument-rule slurpy (`+a`) is not a
                    // container declaration: rakudo binds the collected
                    // arguments as a `List`, never an `Array` (`sub z(+a) { a }`
                    // → `z("x").^name` is "List"). Element identity is preserved
                    // (no itemization), which is what makes `-> +l { l }(@x)[0]
                    // =:= @x[0]` True.
                    Value::array(items)
                } else if pd.traits.iter().any(|t| t == "raw" || t == "rw") {
                    // `+@a is raw` / `is rw` deliberately alias the caller's
                    // element containers, so their cells pass straight through.
                    // Rakudo binds a `List`, not an `Array`, for these.
                    Value::array(items)
                } else {
                    // A sigiled `+@a` binds an `Array`, and — exactly like `*@a`
                    // — each element is a fresh binding rather than an alias of
                    // the caller's element container: reading through any
                    // `ContainerRef` cell here is what keeps `-> +@l { @l }(@x)[0]
                    // =:= @x[0]` False (rakudo).
                    Value::real_array(
                        items
                            .into_iter()
                            .map(|v| self.assigned_slurpy_item(v))
                            .collect::<Result<_, _>>()?,
                    )
                };
                // `Int() +x` coerces the collected list as one value: `f("a", 4)`
                // binds 2. A plain type (`Int +x`) is not checked, as in rakudo.
                let slurpy_value = match pd.type_constraint.as_deref() {
                    Some(constraint)
                        if pd.sigilless && super::coercion::is_coercion_constraint(constraint) =>
                    {
                        self.try_coerce_value_for_constraint(constraint, slurpy_value)?
                    }
                    _ => slurpy_value,
                };
                if pd.sigilless {
                    // Sigilless single-argument rule slurpy (`+foo`): bind a
                    // read-only List under the bare name, with no `@` sigil.
                    if !pd.name.is_empty() {
                        self.lexicals.sigilless_alias_seen = true;
                        self.env
                            .insert_sym_noting(crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(pd_name_sym()), Value::TRUE);
                        self.env.remove_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym()));
                        self.bind_param_value_sym(
                            binding_name,
                            pd_name_sym(),
                            slurpy_value.clone(),
                        );
                    }
                } else if !pd.name.is_empty() {
                    let key = array_key(&pd.name);
                    let assigned = self.attributive_param_value(&key, slurpy_value.clone())?;
                    self.bind_param_value(&key, assigned);
                    self.bind_param_type_constraint(&key, self.param_container_type(pd).as_deref());
                }
                // `+@a where ...` / `+a where ...` (WhereList): the constraint
                // sees the collected list, as for a `*@a` slurpy.
                self.check_where_constraint_against_value(pd, &slurpy_value)?;
                if let Some(sub_params) = &pd.sub_signature {
                    self.bind_param_parts(pd, sub_params, &slurpy_value)?;
                }
            } else if pd.slurpy {
                let is_hash_slurpy = pd.name.starts_with('%');
                if pd.sigilless {
                    // |c -- capture parameter: preserve positional and named parts.
                    // Collect remaining positional args from positional_idx onwards,
                    // and also collect any Pair (named) args from the ENTIRE arg list
                    // that were not consumed by explicit named parameters.
                    let mut positional = Vec::new();
                    let mut named = ValueMap::default();
                    // First, collect remaining args from positional_idx. A
                    // positional read from a caller variable keeps that
                    // variable's container (#11295, `capture_param_containers`).
                    let capture_key = (!pd.name.is_empty()).then_some(binding_name);
                    let mut handoff_cells: Vec<(usize, Value)> = Vec::new();
                    for (arg_idx, raw_arg) in args.iter().enumerate().skip(positional_idx) {
                        let arg = unwrap_varref_value(raw_arg.clone());
                        if let ValueView::Pair(key, val) = arg.view() {
                            if !explicit_named_keys.contains(key) {
                                let arg_source = arg_sources
                                    .as_ref()
                                    .and_then(|names| names.get(arg_idx))
                                    .and_then(|n| n.as_ref());
                                let kept = self.capture_named_container(
                                    key,
                                    val,
                                    arg_source,
                                    capture_key,
                                    &mut rw_bindings,
                                    param_defs,
                                );
                                named.insert(key.clone(), kept);
                            }
                        } else {
                            let arg_source = arg_sources
                                .as_ref()
                                .and_then(|names| names.get(arg_idx))
                                .and_then(|n| n.as_ref());
                            let elem_idx = positional.len();
                            let source_slot = Self::arg_source_slot(
                                raw_arg,
                                arg_source.map(String::as_str),
                                &arg_source_slots,
                            );
                            let kept = self.capture_positional_container(
                                raw_arg,
                                crate::runtime::types::CaptureSource {
                                    name: arg_source,
                                    slot: source_slot,
                                },
                                capture_key,
                                elem_idx,
                                &mut rw_bindings,
                                param_defs,
                            );
                            if capture_handoff.is_some()
                                && kept.is_container_ref()
                                && (!arg.is_container_ref()
                                    || raw_arg.varref_slot() == Some(u32::MAX))
                            {
                                handoff_cells.push((arg_idx, kept.clone()));
                            }
                            positional.push(kept);
                        }
                    }
                    if let Some(token) = capture_handoff
                        && !handoff_cells.is_empty()
                        && args.len() == call_args.len()
                    {
                        self.dispatch.hand_capture_containers(token, call_args, handoff_cells);
                    }
                    // Also collect Pair args that were skipped before positional_idx
                    // (e.g., named args that appeared between positional args)
                    for arg in args[..positional_idx].iter().cloned() {
                        let arg = unwrap_varref_value(arg);
                        if let ValueView::Pair(key, val) = arg.view()
                            && !explicit_named_keys.contains(key)
                        {
                            named.insert(key.clone(), val.clone());
                        }
                    }
                    let capture_value = Value::capture(positional, named);
                    if !pd.name.is_empty() {
                        self.bind_param_value_sym(
                            binding_name,
                            pd_name_sym(),
                            capture_value.clone(),
                        );
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                        // A Capture is a value: `c = 5` has nothing to store
                        // into, as for a `\x` bound to a value.
                        self.lexicals.sigilless_alias_seen = true;
                        self.env.insert_sym_noting(
                            crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(
                                pd_name_sym(),
                            ),
                            Value::TRUE,
                        );
                    }
                    if let Some(sub_params) = &pd.sub_signature {
                        self.bind_param_parts(pd, sub_params, &capture_value)?;
                    }
                    // Enforce a `where` constraint on the capture parameter
                    // (`sub f(|c where { c.elems == 1 })`). The capture is bound
                    // under `pd.name`; evaluate the predicate with that name (and
                    // `$_`) set to the capture value.
                    if let Some(where_expr) = &pd.where_constraint {
                        let saved_topic = self.env.get("_").cloned();
                        self.env.insert("_".to_string(), capture_value.clone());
                        // See `check_named_param_where_constraint`'s comment
                        // on this same shape: a `where` block that throws
                        // must propagate that exception rather than being
                        // flattened to a generic constraint failure.
                        let ok = match where_expr.as_ref() {
                            Expr::AnonSub { body, .. } => {
                                let ph_keys = self.bind_where_placeholders(body, &capture_value);
                                let r = self.eval_param_where_value(pd, false).and_then(|v| self.eval_truthy_result(&v));
                                for k in ph_keys {
                                    self.lexicals.unmark_readonly(&k);
                                    self.env.remove(&k);
                                }
                                r
                            }
                            _ => self
                                .eval_param_where_value(pd, false)
                                .and_then(|v| self.vm_try_smart_match(&capture_value, &v)),
                        };
                        if let Some(previous) = saved_topic {
                            self.env.insert("_".to_string(), previous);
                        } else {
                            self.env.remove("_");
                        }
                        if !ok? {
                            return Err(parameter_where_binding_error(
                                pd,
                                &capture_value,
                                false,
                                Some(&*self),
                            ));
                        }
                    }
                } else if is_hash_slurpy {
                    // *%hash -- collect Pair arguments into a hash,
                    // excluding args already bound to explicit named parameters.
                    let mut hash_items = ValueMap::default();
                    // A named argument read from a caller variable (`:k($v)`)
                    // keeps that variable's container, so `|%h` hands an
                    // `is raw` / `is rw` named parameter the caller's own
                    // cell (#16181; same mechanism as the `|c` capture).
                    let capture_key = (!pd.name.is_empty()).then_some(binding_name);
                    for (arg_idx, arg) in args.iter().enumerate() {
                        let arg = unwrap_varref_value(arg.clone());
                        if let ValueView::Pair(k, v) = arg.view()
                            && !explicit_named_keys.contains(k)
                        {
                            let arg_source = arg_sources
                                .as_ref()
                                .and_then(|names| names.get(arg_idx))
                                .and_then(|n| n.as_ref());
                            let kept = self.capture_named_container(
                                k,
                                v,
                                arg_source,
                                capture_key,
                                &mut rw_bindings,
                                param_defs,
                            );
                            // The topic of a loop over values, a sigilless
                            // term: a variable that holds no container.
                            let kept = if pd.elems_exposed
                                && !kept.is_container_ref()
                                && arg_source.is_some_and(|source| {
                                    self.named_source_is_readonly(source)
                                }) {
                                Value::bound_element(kept)
                            } else {
                                kept
                            };
                            hash_items.insert(k.clone(), kept);
                        }
                    }
                    if pd.elems_exposed {
                        bare_named_entries(&mut hash_items, bare_args.named);
                    }
                    let mut slurpy_value = Value::hash_bare_values(hash_items);
                    // `*%h is copy` owns a fresh Hash of element containers,
                    // like any other `%` copy (`Value::into_param_copy`).
                    if pd.traits.iter().any(|t| t == "copy") {
                        slurpy_value = slurpy_value.into_param_copy('%');
                    }
                    if !pd.name.is_empty() {
                        self.bind_param_value_sym(
                            binding_name,
                            pd_name_sym(),
                            slurpy_value.clone(),
                        );
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                    }
                    // Enforce a `where` constraint on the slurpy hash itself
                    // (`sub f(*%v where { not $_.keys })`), the same way the
                    // sigilless capture (`|c where {...}`) branch above does.
                    // This was previously skipped entirely: `*%hash` binding
                    // has no counterpart to the named-param loop's `!pd.slurpy`
                    // filter that routes an explicit `:$x where ...` through
                    // `check_named_param_where_constraint`, so a `*%`
                    // where-clause never ran and every argument shape matched
                    // (found via App::ShowPath's `License::SPDX`, whose
                    // `multi method new(*%v where { not $_.keys })`
                    // zero-args-only candidate was wrongly selected for
                    // every call, recursively re-parsing its own bundled
                    // resource file).
                    self.check_where_constraint_against_value(pd, &slurpy_value)?;
                    // `*%h (:$a)` unpacks the collected hash against its
                    // sub-signature, so an empty `*%_ ()` rejects any named arg.
                    if let Some(sub_params) = &pd.sub_signature {
                        if sub_params.is_empty()
                            && let ValueView::Hash(h) = slurpy_value.view()
                            && !h.is_empty()
                        {
                            return Err(RuntimeError::typecheck_binding_parameter(
                                &param_display_name(pd),
                                "an empty signature",
                                "named arguments",
                                None,
                            ));
                        }
                        self.bind_param_parts(pd, sub_params, &slurpy_value)?;
                    }
                } else if pd.double_slurpy {
                    // **@ (non-flattening slurpy): keep each argument as-is, skip Pairs
                    let mut items = Vec::new();
                    let raw_key = (!pd.name.is_empty() && pd.collects_containers())
                        .then(|| array_key(&pd.name));
                    while positional_idx < args.len() {
                        let raw_arg = &args[positional_idx];
                        let val = unwrap_varref_value(raw_arg.clone());
                        if let ValueView::Slip(slipped) = val.view() {
                            // A Slip slips into the list even here: `**@`
                            // keeps each other argument whole, but a Slip is
                            // exactly the value that asks to be flattened into
                            // its surroundings (`f((1, 2).Slip, 3)` binds
                            // `[1, 2, 3]`).
                            items.extend(slipped.iter().cloned());
                        } else if let Some(key) = &raw_key
                            && !val.is_string_pair_value()
                        {
                            // `**@a is raw` aliases a caller's scalar, as
                            // `+@a is raw` does.
                            let source = arg_sources
                                .as_ref()
                                .and_then(|names| names.get(positional_idx))
                                .and_then(|name| name.as_ref());
                            let slot = Self::arg_source_slot(
                                raw_arg,
                                source.map(String::as_str),
                                &arg_source_slots,
                            );
                            let at = items.len();
                            items.push(self.capture_positional_container(
                                raw_arg,
                                crate::runtime::types::CaptureSource { name: source, slot },
                                Some(key),
                                at,
                                &mut rw_bindings,
                                param_defs,
                            ));
                        } else if !val.is_string_pair_value() {
                            items.push(val);
                        }
                        positional_idx += 1;
                    }
                    if !pd.name.is_empty() {
                        let key = array_key(&pd.name);
                        // A sigiled `**@` slurpy is an Array in Raku. Keep the
                        // real Array kind here, while preserving the raw
                        // binding through the common parameter bookkeeping.
                        // `**@x is raw` binds the un-itemized List instead:
                        // rakudo's `sub f(**@x is raw) { @x.raku }; f(())` is
                        // `((),)`, whose `()` a later `*@` slurpy flattens
                        // away (Hash::Agnostic's `new(**@values is raw)`).
                        let slurpy_value = if pd.traits.iter().any(|t| t == "raw") {
                            Value::array(items)
                        } else {
                            Value::real_array(
                                items
                                    .into_iter()
                                    .map(|v| self.fetched_copy(v).map(assigned_item))
                                    .collect::<Result<_, _>>()?,
                            )
                        };
                        let assigned = self.attributive_param_value(&key, slurpy_value.clone())?;
                        self.bind_param_value(&key, assigned);
                        self.env.insert(key.clone(), slurpy_value.clone());
                        self.bind_param_type_constraint(&key, self.param_container_type(pd).as_deref());
                    }
                } else if !pd.name.starts_with('@') {
                    // *$x -- slurpy scalar: captures what would otherwise be the
                    // next element of the variadic array (S06 "List parameters").
                    // It consumes a single positional argument; named (Pair) args
                    // are skipped so they fall through to a *%_ slurpy. With no
                    // positional left it binds an undefined value (slurpy is
                    // always optional).
                    let mut value = Value::NIL;
                    while positional_idx < args.len() {
                        let raw_arg = args[positional_idx].clone();
                        positional_idx += 1;
                        let arg = unwrap_varref_value(raw_arg);
                        if arg.is_string_pair_value() {
                            // Named arg -- leave for *%_ slurpy; keep scanning.
                            continue;
                        }
                        value = arg;
                        break;
                    }
                    if !pd.name.is_empty() {
                        let assigned = self.attributive_param_value(binding_name, value.clone())?;
                        self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                    }
                } else {
                    let mut items = Vec::new();
                    // Indices into `items` of genuinely lazy arguments (an
                    // infinite `...` sequence, a lazy pipe, an unbounded Range,
                    // slipped with `|` or passed as is): the slurpy keeps them
                    // as lazy parts of its own sequence, as Rakudo's lazy `*@`
                    // does (`g(0, (1, 3 ... *))` reads `0, 1, 3, ...`), instead
                    // of one nested element (#10888).
                    let mut lazy_slots: Vec<usize> = Vec::new();
                    // `*@v is raw` / `*@v is rw`: each caller argument is aliased,
                    // so a body mutation of `@v[i]` (or `for @v { $_++ }`) flows
                    // back to the i-th caller source. Build the slurpy with the
                    // plain (deref'd) element values — wrapping them in varref
                    // captures would break plain reads of `@v[i]` — and record a
                    // per-element writeback in `rw_bindings` (keyed by the slurpy
                    // env name + element index) that `apply_rw_bindings_to_env`
                    // distributes back to each source at return.
                    let is_alias_slurpy =
                        pd.traits.iter().any(|t| t == "raw" || t == "rw") && !pd.name.is_empty();
                    let slurpy_key = array_key(&pd.name);
                    // Single lazy source to a `*@` slurpy: bind the slurpy
                    // directly to the lazy list (kept lazy — `.is-lazy` True,
                    // reify-on-index) rather than flattening it, which would hang
                    // on an infinite source or (below) drop it in as a capped
                    // prefix. Matches Rakudo's `sub f(*@x){}; f(1..Inf)` → @x lazy.
                    // Only for the plain (non-alias) `*@` case with exactly one
                    // remaining positional argument. (lazy-arrays.md L4)
                    let single_lazy_value: Option<Value> = if !is_alias_slurpy
                        && !args[positional_idx..]
                            .iter()
                            .any(super::slurpy_lazy::is_scalar_held_lazy)
                    {
                        let rest: Vec<Value> = args[positional_idx..]
                            .iter()
                            .map(|a| unwrap_varref_value(a.clone()))
                            .filter(|a| !a.is_string_pair_value())
                            .collect();
                        match rest.as_slice() {
                            [only] => {
                                if let ValueView::LazyList(ll) = only.view()
                                    && ll.is_genuinely_lazy()
                                {
                                    // The slurpy is an Array whose lazy
                                    // tail is the list (ADR-19760).
                                    Some(Value::lazy_tailed_array_of(
                                        crate::value::LazyList::clone(&ll),
                                    ))
                                } else {
                                    // A bare infinite range (`f(1..Inf)` / `f(1..*)`)
                                    // also stays lazy, as the reify-on-index array
                                    // `my @a = 1..*` produces, and so does an
                                    // `Array` with a lazy tail (#23268).
                                    super::slurpy_lazy::lazy_slurpy_part(only)
                                        .map(Value::lazy_tailed_array)
                                }
                            }
                            _ => None,
                        }
                    } else {
                        None
                    };
                    if let Some(slurpy_value) = single_lazy_value {
                        if !pd.name.is_empty() {
                            self.bind_param_value(&slurpy_key, slurpy_value.clone());
                            self.bind_param_type_constraint(
                                &slurpy_key,
                                self.param_container_type(pd).as_deref(),
                            );
                        }
                        if let Some(sub_params) = &pd.sub_signature {
                            self.bind_param_parts(pd, sub_params, &slurpy_value)?;
                        }
                        positional_idx = args.len();
                        continue;
                    }
                    // ADR-0058: a `.map`/`.grep`/`gather` argument is a Seq whose
                    // callback has not run, and the flatten below reads its
                    // elements through pure code, which cannot pull -- so
                    // `sub f(*@a) { @a }; f((1,2,3).grep({$_}))` collected
                    // ADR-0034's empty seed and answered `()`. This is the `*@`
                    // twin of the `+@` reification above; step 3b added the `+@`
                    // one and left this arm to the still-eager `.grep`, which is
                    // why deferring `grep` regressed it. Tag-probed, so every
                    // other argument shape pays one relaxed check. A genuinely
                    // lazy source never reaches here -- the `single_lazy_value`
                    // branch above binds it lazily and `continue`s.
                    // An itemized Seq (`f($s)`) is one element, unread.
                    for arg in args[positional_idx..]
                        .iter()
                        .filter(|arg| !arg.unwrap_varref().is_item_seq())
                    {
                        self.pulling_for_binding(|vm| vm.reify_map_grep_seq(arg))?;
                        if matches!(
                            arg.view(),
                            ValueView::HyperSeq(_) | ValueView::RaceSeq(_)
                        ) {
                            self.read_hyper_seq(arg, crate::value::HyperRead::Cache)?;
                        }
                        self.pulling_for_binding(|vm| vm.reify_gather_seq(arg))?;
                        self.pulling_for_binding(|vm| {
 vm.pull_nested_slurpy_seqs(arg.unwrap_varref(), true)
 })?;
                    }
                    while positional_idx < args.len() {
                        let raw_arg = args[positional_idx].clone();
                        // The source name comes from the varref capture the caller
                        // wraps lvalue arguments in (`WrapVarRef`); fall back to the
                        // `arg_sources` table for paths that pass plain values.
                        let varref = indexed_varref_from_value(&raw_arg);
                        let arg_source = arg_sources
                            .as_ref()
                            .and_then(|names| names.get(positional_idx))
                            .and_then(|n| n.as_ref())
                            .cloned();
                        if is_alias_slurpy
                            && let Some(source_name) =
                                varref.as_ref().map(|(n, _, _)| n.clone()).or(arg_source)
                            && !matches!(
                                unwrap_varref_value(raw_arg.clone()).view(),
                                ValueView::Pair(..)
                            )
                            // `%h` is the list of its pairs, which hold the
                            // containers of its elements.
                            && !(source_name.starts_with('%')
                                && matches!(
                                    unwrap_varref_value(raw_arg.clone()).view(),
                                    ValueView::Hash(_)
                                ))
                        {
                            let source_value = match &varref {
                                Some((_, v, _)) => v.clone(),
                                None => raw_arg.clone(),
                            };
                            let source_index = varref.as_ref().and_then(|(_, _, i)| *i);
                            if !pd.double_slurpy
                                && let Some(part) =
                                    super::slurpy_lazy::lazy_slurpy_part(&source_value)
                            {
                                lazy_slots.push(items.len());
                                items.push(part);
                            } else if !pd.double_slurpy
                                && let ValueView::Array(arr, kind) = source_value.view()
                                && !kind.is_itemized()
                            {
                                // An array source (`incr(@arr)`): each element of
                                // `@arr` becomes a slurpy element bound to
                                // `@arr[idx]`'s own container, promoted in place.
                                // The body writes that container, so nothing is
                                // written back by name (ADR-19693 D1).
                                let source_array = source_value.clone();
                                items.extend(
                                    (0..arr.len())
                                        .filter_map(|idx| source_array.array_slot_ref(idx, true)),
                                );
                            } else if source_index.is_none()
                                && !source_value.is_container_ref()
                                && !matches!(source_value.view(), ValueView::Proxy { .. })
                                && let Some(cell) =
                                    self.caller_slot_rw_cell(
                                        &source_name,
                                        &raw_arg,
                                        Self::arg_source_slot(
                                            &raw_arg,
                                            Some(&source_name),
                                            &arg_source_slots,
                                        ),
                                    )
                            {
                                // A caller local the call-frame record names:
                                // the element is the caller's own slot, promoted
                                // in place, and nothing is written back by name
                                // (ADR-19693 D1, stage 4). Of a variable that a
                                // closure binds it is the container bound now.
                                items.push(Self::bound_container(cell));
                            } else if source_index.is_none()
                                && source_value.is_container_ref()
                                && raw_arg.varref_slot() == Some(u32::MAX)
                                && source_name != "_"
                            {
                                // The container of a variable the calling
                                // closure captured: the body writes it, and the
                                // name may be another variable's (#25873).
                                items.push(source_value);
                            } else {
                                // A scalar source (`incr($a, $b)`) or an indexed
                                // element passed by reference (`incr(@a[0])`).
                                rw_bindings.push((
                                    encode_slurpy_rw_param(&slurpy_key, items.len(), source_index),
                                    source_name,
                                ));
                                // A `Proxy` mediates its own FETCH/STORE; a cell
                                // around it would take a plain write instead.
                                items.push(if source_value.is_container_ref()
                                    || matches!(source_value.view(), ValueView::Proxy { .. })
                                {
                                    source_value
                                } else {
                                    Value::container_ref(crate::gc::Gc::new(
                                        crate::value::ContainerCell::new(source_value),
                                    ))
                                });
                            }
                            positional_idx += 1;
                            continue;
                        }
                        // *@ (flattening slurpy): recursively flatten list args
                        // but preserve itemized Arrays ($[...] / .item) as single values.
                        // Skip Pair values -- they are named args for *%_ or will be rejected.
                        // `flatten_into_slurpy` takes RAW (un-pre-unwrapped) arguments --
                        // hand it the whole `arg`, not its extracted elements, matching
                        // every other call site (`sprintf`, `catdir`, ...).
                        let arg = unwrap_varref_value(raw_arg);
                        // A `$`-variable holds its value as ONE item, so a
                        // Seq / Range / finite gather read from one is not
                        // flattened by a `*@` slurpy (`my $s = (1,2).map(*);
                        // f($s)` binds one element, as `my $l = (1,2)` already
                        // does through its itemized List kind). The producer
                        // of a deferred Seq still has to run before the
                        // element is read.
                        if !is_alias_slurpy
                            && varref
                                .as_ref()
                                .is_some_and(|(name, _, _)| super::slurpy_lazy::names_a_scalar(name))
                            && matches!(
                                arg.view(),
                                ValueView::Seq(..)
                                    | ValueView::Range(..)
                                    | ValueView::RangeExcl(..)
                                    | ValueView::RangeExclStart(..)
                                    | ValueView::RangeExclBoth(..)
                                    | ValueView::GenericRange { .. }
                                    | ValueView::LazyList(_)
                                    | ValueView::Array(_, crate::value::ArrayKind::Lazy)
                            )
                        {
                            self.pulling_for_binding(|vm| vm.reify_map_grep_seq(&arg))?;
                            self.pulling_for_binding(|vm| vm.reify_gather_seq(&arg))?;
                            items.push(arg);
                            positional_idx += 1;
                            continue;
                        }
                        // A `gather` / sequence-operator argument is a LazyList,
                        // not a `Seq` body, so it matched none of the iterable
                        // arms below and arrived as ONE slurpy element holding
                        // the whole sequence. Only a genuinely lazy one may stay
                        // whole -- and the single-argument case never reaches
                        // here, the `single_lazy_value` branch above binds it
                        // lazily and `continue`s -- so a finite lazy source is
                        // forced through the VM and flattened like any other
                        // list. Forcing needs the VM (a gather body is user
                        // code), which is why `flatten_into_slurpy`, a pure
                        // function, cannot do it itself.
                        let forced = match arg.view() {
                            ValueView::LazyList(ll) if !ll.is_genuinely_lazy() => {
                                Some(self.pulling_for_binding(|vm| vm.force_lazy_list_vm(&ll))?)
                            }
                            _ => None,
                        };
                        if let Some(values) = forced {
                            flatten_into_slurpy(&values, &mut items);
                            positional_idx += 1;
                            continue;
                        }
                        if super::slurpy_lazy::collect_lazy_slurpy_arg(
                                &arg,
                                &mut items,
                                &mut lazy_slots,
                            )
                        {
                            positional_idx += 1;
                            continue;
                        }
                        match arg.view() {
                            ValueView::Pair(..) => {
                                // Named arg -- leave for *%_ slurpy or post-loop check
                            }
                            ValueView::Array(..)
                            | ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                            | ValueView::Seq(..)
                            | ValueView::HyperSeq(..)
                            | ValueView::RaceSeq(..)
                            | ValueView::Slip(..) => {
                                flatten_into_slurpy(std::slice::from_ref(&arg), &mut items);
                            }
                            // A non-itemized Hash/Map flattens into its Pairs.
                            ValueView::Hash(..) if !arg.hash_is_itemized() => {
                                flatten_into_slurpy(std::slice::from_ref(&arg), &mut items);
                            }
                            // So does a bare object that iterates (#23220).
                            ValueView::Instance { .. } => {
                                match self.iterable_instance_list(&arg)? {
                                    Some(list) => {
                                        flatten_into_slurpy(&[list], &mut items);
                                    }
                                    None => items.push(arg.clone()),
                                }
                            }
                            _ => {
                                items.push(arg.clone());
                            }
                        }
                        positional_idx += 1;
                    }
                    // A plain `*@a` binds each element as a fresh binding, not
                    // as an alias of the caller's element container: read
                    // through any `ContainerRef` cell that a prior `=:=` (or a
                    // `:=` bind) promoted in the source array, so the slurpy's
                    // elements are never container-identical to the caller's.
                    // `*@a is raw` / `is rw` deliberately DO alias, and record
                    // that through `rw_bindings` — leave those items alone.
                    let slurpy_value = if is_alias_slurpy && !lazy_slots.is_empty() {
                        Self::lazy_list_context(Self::lazy_literal_with_slipped_tail(
                            items,
                            &lazy_slots,
                            false,
                        ))
                    } else if is_alias_slurpy {
                        // Rakudo binds a `List` (not an `Array`) for `*@a is raw`.
                        Value::array(items)
                    } else if !lazy_slots.is_empty() {
                        Self::lazy_literal_with_slipped_tail(
                            items.into_iter().map(Value::into_deref).collect(),
                            &lazy_slots,
                            true,
                        )
                    } else if bare_args.positional
                        && pd.elems_exposed
                        && crate::runtime::callback_containers::all_bare_scalars(call_args)
                    {
                        // No argument has a container, and the body may
                        // observe that (#23118).
                        Value::real_array(
                            items
                                .into_iter()
                                .map(|v| self.slurpy_item(v).map(Value::bound_element))
                                .collect::<Result<_, _>>()?,
                        )
                    } else {
                        Value::real_array(
                            items
                                .into_iter()
                                .map(|v| self.slurpy_item(v))
                                .collect::<Result<_, _>>()?,
                        )
                    };
                    if !pd.name.is_empty() {
                        let key = array_key(&pd.name);
                        let assigned = self.attributive_param_value(&key, slurpy_value.clone())?;
                        self.bind_param_value(&key, assigned);
                        self.bind_param_type_constraint(&key, self.param_container_type(pd).as_deref());
                    }
                    // Check where constraint for slurpy params
                    if let Some(where_expr) = &pd.where_constraint {
                        let saved_topic = self.env.get("_").cloned();
                        self.env.insert("_".to_string(), slurpy_value.clone());
                        // See `check_named_param_where_constraint`'s comment
                        // on this same shape: a `where` block that throws
                        // must propagate that exception rather than being
                        // flattened to a generic constraint failure.
                        let ok = match where_expr.as_ref() {
                            Expr::AnonSub { body, .. } => {
                                let ph_keys = self.bind_where_placeholders(body, &slurpy_value);
                                let r = self.eval_param_where_value(pd, false).and_then(|v| self.eval_truthy_result(&v));
                                for k in ph_keys {
                                    self.lexicals.unmark_readonly(&k);
                                    self.env.remove(&k);
                                }
                                r
                            }
                            _ => self
                                .eval_param_where_value(pd, false)
                                .and_then(|v| self.vm_try_smart_match(&slurpy_value, &v)),
                        };
                        if let Some(previous) = saved_topic {
                            self.env.insert("_".to_string(), previous);
                        } else {
                            self.env.remove("_");
                        }
                        if !ok? {
                            return Err(parameter_where_binding_error(
                                pd,
                                &slurpy_value,
                                false,
                                Some(&*self),
                            ));
                        }
                    }
                    // Unpack sub-signature from the slurpy array (e.g., *[$a, $b, $c])
                    if let Some(sub_params) = &pd.sub_signature {
                        self.bind_param_parts(pd, sub_params, &slurpy_value)?;
                    }
                }
            } else if pd.named || pd.name.starts_with(':') {
                // Look for a matching named argument (Pair) in args
                let match_key = if pd.name.starts_with(':') {
                    &pd.name[1..]
                } else if let Some(rest) = pd
                    .name
                    .strip_prefix("@:")
                    .or_else(|| pd.name.strip_prefix("%:"))
                    .or_else(|| pd.name.strip_prefix("&:"))
                {
                    rest
                } else if pd.named && crate::ast::is_anonymous_param_name(&pd.name) {
                    // `:$` answers to the empty name (`'' => v` out of a hash).
                    ""
                } else if pd.named {
                    // Named params like :@l, :%h or :&c have name "@l", "%h" or
                    // "&c"; strip the sigil to match the Pair key "l", "h", "c".
                    // Also strip twigil prefixes: :$!x has name "!x", :$.x has name ".x",
                    // :@!types has name "@!types" -- match against Pair key "types".
                    // First strip sigil (@, %, &), then strip twigil (!, .).
                    let after_sigil = pd
                        .name
                        .strip_prefix('@')
                        .or_else(|| pd.name.strip_prefix('%'))
                        .or_else(|| pd.name.strip_prefix('&'))
                        .unwrap_or(&pd.name);
                    after_sigil
                        .strip_prefix('!')
                        .or_else(|| after_sigil.strip_prefix('.'))
                        .or_else(|| after_sigil.strip_prefix('*'))
                        .unwrap_or(after_sigil)
                } else {
                    &pd.name
                };
                let mut found = false;
                let mut where_checked = false;
                // Iterate in reverse so that the rightmost named argument wins
                // when the same key is provided multiple times.
                for (arg_idx, raw_arg) in args.iter().enumerate().rev() {
                    let arg = unwrap_varref_value(raw_arg.clone());
                    if let ValueView::Pair(key, val) = arg.view()
                        && key == match_key
                    {
                        if let Some((sig_params, sig_ret)) = &pd.code_signature
                            && !code_signature_matches_value(self, sig_params, sig_ret, val)
                        {
                            return Err(self.signature_constraint_error(pd, sig_params, sig_ret, val));
                        }
                        // Slice 2d (named follow-up): an `@`/`%` *variable* passed by
                        // name to a plain readonly scalar `$` named param binds the
                        // same mutable container in Raku (`sub f(:$n){ $n.push }`
                        // mutates the caller's `@a`), exactly like the positional
                        // case. The source variable name is encoded "key=source" in
                        // `arg_sources` (`positional_arg_source_name`). Promote the
                        // bound value to a shared `ContainerRef` cell and register the
                        // exit-time rw writeback. Only `=` rebinding stays forbidden
                        // (named scalar params are readonly). A `$`-scalar source
                        // (`:$n` shorthand over `my $n = @a`) is excluded — it shares
                        // by reference already, like the positional scalar source.
                        let mut bound_value = unwrap_varref_value(val.clone());
                        // Only an rw/raw parameter aliases the supplied Scalar.
                        // Ordinary and copy parameters bind its current value;
                        // retaining the argument cell would make their local
                        // stores (or a returned value) reach the caller.
                        if !pd.binds_caller_container() {
                            bound_value = bound_value.into_deref();
                        }
                        // A named `%`-sigil parameter decontainerizes exactly
                        // like the positional one (`sub f(:%o)` bound from
                        // `f(o => %outer<a>)` is `{:b(1)}`, not `${:b(1)}`).
                        if pd.name.starts_with('%') && !pd.slurpy && !pd.double_slurpy {
                            bound_value = bound_value.deitemize_for_sigil_bind();
                        }
                        // Supplied `@`/`%` named param bound from a caller
                        // container variable: record the source for the
                        // container-descriptor `.name` pass at the end.
                        if (pd.name.starts_with('@') || pd.name.starts_with('%'))
                            && !pd.name[1..].starts_with(['!', '.'])
                            && let Some(source_name) = arg_sources
                                .as_ref()
                                .and_then(|names| names.get(arg_idx))
                                .and_then(|n| n.as_ref())
                                .and_then(|encoded| {
                                    encoded.split_once('=').map(|(_, s)| s.to_string())
                                })
                                .or_else(|| {
                                    varref_from_value(val).map(|(name, _)| name.to_string())
                                })
                                .filter(|s| s.starts_with('@') || s.starts_with('%'))
                        {
                            container_param_sources.push((pd.name.clone(), source_name));
                        }
                        // A named param's declared type constraint (built-in,
                        // user class, or user `subset`) must be enforced here
                        // too — this used to be positional-only (see
                        // todo/tickets/named-parameter-user-subset-type-not-
                        // enforced-at-binding.md), so `sub f(Int :$x!) {};
                        // f(x => "no")` silently bound the mismatched Str.
                        // Checked against the raw passed value, before any
                        // container-sharing/rw promotion below.
                        bound_value = self.check_and_coerce_param_type(
                            &named_alias_type_check_param(pd),
                            bound_value,
                            None,
                            None,
                            skip_constraint_recheck,
                            false,
                        )?;
                        // A native parameter unboxes its argument, whose type
                        // object it cannot hold.
                        if !pd.name.starts_with(['@', '%', '&'])
                            && let Some(constraint) = &pd.type_constraint
                        {
                            if let Some(refused) = self
                                .types
                                .native_store_unbox_refusal(constraint, &bound_value)
                            {
                                return Err(refused);
                            }
                            bound_value =
                                wrap_native_int_for_binding(self, constraint, bound_value)?;
                        }
                        // An untyped `:@x` is implicitly `Positional`, as its
                        // positional counterpart is: `f(:x(Mu))` and `f(:x(5))`
                        // fail to bind instead of leaving `@x` a scalar.
                        if pd.type_constraint.is_none()
                            && pd.name.starts_with('@')
                            && !pd.slurpy
                            && !self.type_matches_value("Positional", &bound_value)
                        {
                            return Err(self
                                .typecheck_binding_parameter_failure(
                                    &param_display_name(pd),
                                    "Positional",
                                    &bound_value,
                                )
                                .with_parameter_object(pd, Some(&*self)));
                        }
                        // An untyped `:&x` is implicitly `Callable`, as its
                        // positional counterpart is: `f(e => {})` (an empty
                        // Hash) and `f(e => 42)` fail to bind.
                        if pd.type_constraint.is_none()
                            && pd.name.starts_with('&')
                            && !pd.slurpy
                            && !self.type_matches_value("Callable", &bound_value)
                        {
                            return Err(self
                                .typecheck_binding_parameter_failure(
                                    &param_display_name(pd),
                                    "Callable",
                                    &bound_value,
                                )
                                .with_parameter_object(pd, Some(&*self)));
                        }
                        // An untyped routine `:$x` is implicitly `Any`, as
                        // its positional counterpart is (#10878).
                        if crate::opcode::FastParamCheck::implicitly_any(pd)
                            && !self.light_arg_is_any(&bound_value)
                        {
                            return Err(self
                                .typecheck_binding_parameter_failure(
                                    &param_display_name(pd),
                                    "Any",
                                    &bound_value,
                                )
                                .with_parameter_object(pd, Some(&*self)));
                        }
                        // A named hash parameter (`:%params`) collects the
                        // entries nested in its named argument into a Hash.
                        // The call `f(:params(query => 'value'))` arrives here
                        // as the Pair `query => 'value'`; binding that Pair
                        // directly leaves `%params` as a Pair, so later
                        // mutations or hash iteration lose the named-hash
                        // semantics. A real Hash is already in the desired
                        // form (for example `f(:params(%options))`).
                        if pd.name == "%"
                            || (pd.name.starts_with('%')
                                && pd.traits.iter().any(|trait_name| trait_name == "copy"))
                        {
                            let entries = match bound_value.view() {
                                ValueView::Pair(key, value) => {
                                    let mut entries = ValueMap::default();
                                    entries.insert(key.clone(), value.clone());
                                    Some(entries)
                                }
                                ValueView::ValuePair(key, value) => {
                                    let mut entries = ValueMap::default();
                                    entries.insert(key.to_string_value(), value.clone());
                                    Some(entries)
                                }
                                ValueView::Array(items, _) => {
                                    let mut entries = ValueMap::default();
                                    for item in items.iter() {
                                        match item.view() {
                                            ValueView::Pair(key, value) => {
                                                entries.insert(key.clone(), value.clone());
                                            }
                                            ValueView::ValuePair(key, value) => {
                                                entries
                                                    .insert(key.to_string_value(), value.clone());
                                            }
                                            _ => {}
                                        }
                                    }
                                    Some(entries)
                                }
                                ValueView::Seq(items) => {
                                    let mut entries = ValueMap::default();
                                    for item in items.iter() {
                                        match item.view() {
                                            ValueView::Pair(key, value) => {
                                                entries.insert(key.clone(), value.clone());
                                            }
                                            ValueView::ValuePair(key, value) => {
                                                entries
                                                    .insert(key.to_string_value(), value.clone());
                                            }
                                            _ => {}
                                        }
                                    }
                                    Some(entries)
                                }
                                _ => None,
                            };
                            if let Some(entries) = entries {
                                bound_value = Value::hash_bare_values(entries);
                            }
                        }
                        // An untyped `:%x` is implicitly `Associative`; checked
                        // once a lone Pair has been collected into a Hash above.
                        if pd.type_constraint.is_none()
                            && pd.name.starts_with('%')
                            && !pd.slurpy
                            && !pd.double_slurpy
                            && !self.type_matches_value("Associative", &bound_value)
                        {
                            return Err(self
                                .typecheck_binding_parameter_failure(
                                    &param_display_name(pd),
                                    "Associative",
                                    &bound_value,
                                )
                                .with_parameter_object(pd, Some(&*self)));
                        }
                        if bound_value.is_hash_entry_ref_value() {
                            bound_value = if pd.binds_caller_container() {
                                // An element that does not exist yet: the first
                                // write creates it.
                                bound_value.into_container_ref()
                            } else {
                                bound_value.hash_entry_read()
                            };
                        }
                        // Named `is copy` container param: own a distinct
                        // container, exactly like the positional arm — and give
                        // the fresh copy the "element" descriptor name (rakudo:
                        // `sub g(:@kh is copy)` bound to `@x` reports "element").
                        if (pd.name.starts_with('@') || pd.name.starts_with('%'))
                            && !pd.name[1..].starts_with(['!', '.'])
                            && pd.traits.iter().any(|t| t == "copy")
                        {
                            bound_value = self.param_container_copy(&pd.name, bound_value)?;
                            bound_value.stamp_descriptor_name("element");
                        } else if pd.traits.iter().any(|t| t == "copy") {
                            bound_value = self.read_copy(bound_value)?;
                        }
                        if self.named_scalar_container_share_eligible(pd)
                            && !pd.type_constraint.as_deref().is_some_and(is_coercion_constraint)
                            && matches!(
                                bound_value.view(),
                                ValueView::Array(..) | ValueView::Hash(..)
                            )
                            // ADR-19693 stage 4: the caller's own node needs
                            // neither a cell nor a writeback (see the
                            // positional arm).
                            && !crate::value::identity::same_aggregate_node(
                                &bound_value,
                                &unwrap_varref_value(val.clone()).deref_container(),
                            )
                            && let Some(source_name) = arg_sources
                                .as_ref()
                                .and_then(|names| names.get(arg_idx))
                                .and_then(|n| n.as_ref())
                                .and_then(|encoded| {
                                    encoded.split_once('=').map(|(_, s)| s.to_string())
                                })
                                .filter(|s| s.starts_with('@') || s.starts_with('%'))
                        {
                            bound_value = Value::container_ref_itemized(crate::gc::Gc::new(
                                crate::value::ContainerCell::new(bound_value),
                            ));
                            rw_bindings.push((storage_name.to_string(), source_name));
                        }
                        // A named `is rw`/`is raw` scalar param aliases the
                        // caller's variable through a shared `ContainerRef`
                        // cell, exactly like the positional arm (raku requires
                        // such a param to be non-optional, and rejects a
                        // non-writable argument at bind time). The caller
                        // source arrives as the "key=source" encoding in
                        // `arg_sources`, or as a VarRef wrapper on the Pair's
                        // value.
                        let named_is_rw = pd.traits.iter().any(|t| t == "rw");
                        let named_is_raw = pd.traits.iter().any(|t| t == "raw");
                        let named_plain_scalar = pd.sub_signature.is_none()
                            && pd.name != "_"
                            && pd
                                .name
                                .as_bytes()
                                .first()
                                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
                        if (named_is_rw || named_is_raw) && named_plain_scalar {
                            let source_name = arg_sources
                                .as_ref()
                                .and_then(|names| names.get(arg_idx))
                                .and_then(|n| n.as_ref())
                                .and_then(|encoded| {
                                    encoded.split_once('=').map(|(_, s)| s.to_string())
                                })
                                .or_else(|| {
                                    varref_from_value(raw_arg)
                                        .map(|(name, _)| name)
                                        .or_else(|| varref_from_value(val).map(|(name, _)| name))
                                })
                                .filter(|s| {
                                    // A sigilless source is named by its term
                                    // key (`\c`, ADR-12441).
                                    crate::runtime::term_names::term_spelling(s)
                                        .unwrap_or(s)
                                        .as_bytes()
                                        .first()
                                        .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
                                });
                            if named_is_rw
                                && source_name
                                    .as_deref()
                                    .is_some_and(|name| self.name_is_readonly_binding(name))
                            {
                                return Err(crate::runtime::utils::parameter_rw_not_container(
                                    &param_display_name(pd),
                                    &bound_value,
                                ));
                            }
                            if let Some(src) = source_name.filter(|_| !bound_value.is_container_ref()) {
                                rw_bindings.push((storage_name.to_string(), src.clone()));
                                let descriptor = src.clone();
                                let existing = self
                                    .env
                                    .get(&src)
                                    .filter(|v| matches!(v.view(), ValueView::ContainerRef(_)))
                                    .cloned();
                                bound_value = match existing {
                                    Some(cell) => cell,
                                    None => {
                                        let fresh = !matches!(
                                            bound_value.view(),
                                            ValueView::ContainerRef(_)
                                        );
                                        let cell = if fresh {
                                            Value::container_ref(crate::gc::Gc::new(
                                                crate::value::ContainerCell::new(bound_value),
                                            ))
                                        } else {
                                            bound_value
                                        };
                                        // As in the positional arm (#12007).
                                        if fresh {
                                            let root = self.resolve_alias_root(&src);
                                            self.mark_fresh_cell_declared_untyped(&cell, &root);
                                            self.carry_caller_descriptor(&cell, &root, None, raw_arg);
                                        }
                                        self.env.insert(src, cell.clone());
                                        cell
                                    }
                                };
                                // As in the positional arm: the parameter is
                                // the caller's container (#11196).
                                crate::value::name_container_cell(&bound_value, &descriptor);
                                bound_value = Self::bound_container(bound_value);
                            } else if match bound_value.view() {
                                ValueView::ContainerRef(cell) => {
                                    !(named_is_rw && cell.is_readonly())
                                }
                                ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => true,
                                _ => false,
                            } {
                                // A bare cell IS a writable lvalue (mirrors the
                                // positional arm's deepmap/hyper case), unless
                                // it is read-only (#20137). So is an element
                                // that the first write creates, or a `Proxy`.
                            } else if named_is_rw {
                                // The nominal type is checked before the
                                // container requirement (`Str:D $k is rw` given
                                // `123` is the type error).
                                if pd.type_constraint.is_some() {
                                    self.check_and_coerce_param_type(
                                        pd,
                                        bound_value.clone(),
                                        None,
                                        None,
                                        false,
                                        false,
                                    )?;
                                }
                                return Err(crate::runtime::utils::parameter_rw_not_container(
                                    &param_display_name(pd),
                                    &bound_value,
                                ));
                            } else if named_is_raw && !bound_value.is_proxy_value() {
                                // A raw named parameter receiving a literal is
                                // bound directly to that value, not to a fresh
                                // Scalar container. Keep the binding kind so
                                // `.VAR` reports the value's type.
                                raw_nonlvalue_params.push(storage_name.to_string());
                            }
                        }
                        // A named alias param `:min(:$minutes)` names a caller key
                        // only; its OWN name (`min`) is NOT a body variable
                        // (raku: `min` in the body resolves to the outer
                        // routine/constant, not the argument). Named variable
                        // parameters such as `:$value ($item)` bind both the
                        // outer value and the destructured leaves. The parser's
                        // `named_alias` flag distinguishes these forms.
                        if let Some(sub_params) = &pd.sub_signature {
                            // A named variable with a sub-signature, such as
                            // `:$foo [$first, *@rest]`, is a real destructuring
                            // signature. The parser records the distinct
                            // `:foo($value)` alias form in `named_alias`; use that
                            // source-level distinction instead of the parameter's
                            // sigil here. Treating a variable destructure as an
                            // alias binds every inner scalar to the whole value
                            // and skips the inner slurpy entirely.
                            if !pd.named_alias {
                                self.bind_param_value_sym(
                                    binding_name,
                                    pd_name_sym(),
                                    bound_value.clone(),
                                );
                                self.bind_param_type_constraint_sym(
                                    binding_name,
                                    pd_name_sym(),
                                    self.param_container_type(pd).as_deref(),
                                );
                                // The value is taken apart once its own `where`
                                // accepted it.
                                if pd.where_constraint.is_some()
                                    && !(skip_constraint_recheck && !pd.where_is_regex_match())
                                {
                                    self.check_named_param_where_constraint(
                                        pd,
                                        binding_name,
                                        false,
                                    )?;
                                    where_checked = true;
                                }
                                self.bind_param_parts(pd, sub_params, &bound_value)?;
                            } else {
                                bind_named_rename_sub_signature(self, sub_params, val, &pd.traits)?;
                            }
                        } else {
                            // Named `$` params are item bindings too (raku:
                            // `f(v => [1,2])` binds `$v` as `$[1, 2]`); rw
                            // cells pass through untouched.
                            let bound_value = self.itemize_plain_scalar_param(pd, bound_value.clone());
                            let assigned = self.attributive_param_value(binding_name, bound_value)?;
                            self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                            self.bind_param_type_constraint_sym(
                                binding_name,
                                pd_name_sym(),
                                self.param_container_type(pd).as_deref(),
                            );
                        }
                        // `:x($r) (Str $a, Int $b)` / `:rule(%) (:$kw!)`: the
                        // trailing sub-signature destructures the named
                        // argument's value, beside the alias binding above.
                        if let Some(outer) = &pd.outer_sub_signature {
                            self.bind_param_parts(pd, outer, &bound_value)?;
                        }
                        found = true;
                        break;
                    }
                }
                // Alias matching: for :a(:$b), also accept b => val. A nested
                // chain (`:variety(:style(:sort($x)))`) lets the caller use any
                // level's name, so match against every alias key down the chain.
                if !found
                    && pd.named_alias
                    && let Some(sub_params) = &pd.sub_signature
                {
                    let alias_keys = collect_nested_named_alias_keys(sub_params);
                    'alias: for inner_key in &alias_keys {
                        for arg in args.iter().rev() {
                            let arg = unwrap_varref_value(arg.clone());
                            if let ValueView::Pair(key, inner_val) = arg.view()
                                && key == inner_key.as_str()
                            {
                                // Like the primary match, only an rw/raw
                                // parameter aliases a supplied Scalar; any other
                                // binds its value, so `vector => $seq` reaches
                                // `:v(:@vector)` as the Seq, not an item of it.
                                let mut inner_val = unwrap_varref_value(inner_val.clone());
                                if !pd.binds_caller_container() {
                                    inner_val = inner_val.into_deref();
                                }
                                // The alias's declared type applies whichever
                                // of its names the caller used: `Int :l(:$level)`
                                // rejects `level => "foo"` as it does `l => "foo"`.
                                let inner_val = self.check_and_coerce_param_type(
                                        &named_alias_type_check_param(pd),
                                        inner_val,
                                        None,
                                        None,
                                        skip_constraint_recheck,
                                        false,
                                    )?;
                                // Rename param: bind only the leaf variable, not
                                // the param's own name (see the primary-match
                                // branch above).
                                bind_named_rename_sub_signature(
                                    self, sub_params, &inner_val, &pd.traits,
                                )?;
                                found = true;
                                break 'alias;
                            }
                        }
                    }
                }
                let mut default_checked = false;
                if !found && let Some(default_expr) = &pd.default {
                    let value = match self.take_matched_default(pd, skip_constraint_recheck) {
                        Some(value) => {
                            default_checked = true;
                            value
                        }
                        None => self.eval_param_default(pd, default_expr)?,
                    };
                    let value = self.checked_default_param_value(pd, value)?;
                    if pd.binds_default_container() {
                        let writable = super::is_default_container(&value);
                        if pd.sigilless {
                            self.note_sigilless_default(pd_name_sym(), writable);
                        } else if !writable {
                            raw_nonlvalue_params.push(pd.name.clone());
                        }
                    }
                    // A `$` parameter's default is an item binding, like a
                    // supplied argument -- after any coercion (`List() :$a =
                    // []` binds `$()`), so it is one subscript key, not a slice.
                    let value = self.itemize_plain_scalar_param(pd, value);
                    let mut value = if pd.captured_type_name().is_some() {
                        self.normalize_type_capture_value(value)
                    } else {
                        value
                    };
                    // A default bound to an `@`/`%` parameter follows the
                    // same copy semantics as a supplied named argument. In
                    // particular, `:@units is copy = %Units{$set}` must
                    // receive an independent mutable Array, or a callee that
                    // normalizes its elements mutates the package-global
                    // default and the next call sees corrupted units.
                    if (pd.name.starts_with('@') || pd.name.starts_with('%'))
                        && pd.traits.iter().any(|trait_name| trait_name == "copy")
                    {
                        value = self.param_container_copy(&pd.name, value)?;
                        value.stamp_descriptor_name("element");
                    } else if pd.traits.iter().any(|t| t == "copy") {
                        value = self.read_copy(value)?;
                    }
                    if let Some((sig_params, sig_ret)) = &pd.code_signature
                        && !code_signature_matches_value(self, sig_params, sig_ret, &value)
                    {
                        return Err(self.signature_constraint_error(pd, sig_params, sig_ret, &value));
                    }
                    // A named alias param `:min(:$minutes)` binds only its leaf
                    // variable (below); its own name is a caller key, not a body
                    // variable. A named variable with a destructuring
                    // sub-signature binds the outer parameter too.
                    let is_rename = pd.named_alias;
                    if let Some(captured_name) = pd.captured_type_name() {
                        self.bind_type_capture(captured_name, &value);
                        if !pd.name.is_empty() && !is_rename {
                            let assigned = self.attributive_param_value(binding_name, value.clone())?;
                            self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                            self.bind_param_type_constraint_sym(
                                binding_name,
                                pd_name_sym(),
                                self.param_container_type(pd).as_deref(),
                            );
                        }
                    } else if !pd.name.is_empty() && !is_rename {
                        let assigned = self.attributive_param_value(binding_name, value.clone())?;
                        self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                    }
                    // For renamed named params like :foo($y) = $x, also bind the
                    // sub-signature variable ($y) to the default value.
                    if let Some(parts) = pd.omitted_parts() {
                        self.bind_param_parts(pd, parts, &value)?;
                    }
                    if let Some(sub_params) = pd.sub_signature.as_ref().filter(|_| pd.named_alias) {
                        bind_named_rename_sub_signature(self, sub_params, &value, &pd.traits)?;
                    }
                } else if !found && pd.required {
                    // Rakudo checks the positional arity before it looks for a
                    // required named parameter, so a surplus positional wins.
                    if let Some(err) = surplus_positional_error(param_defs, &plain_args, bind_self_lexical) {
                        return Err(err);
                    }
                    // A missing required named parameter is a runtime X::AdHoc in
                    // Raku (not the compile-time arity X::TypeCheck::Argument that
                    // a missing positional yields). Carry the typed exception so it
                    // surfaces as X::AdHoc instead of the bare "Exception" default.
                    return Err(RuntimeError::typed_msg(
                        "X::AdHoc",
                        missing_required_named_message(pd, param_defs),
                    ));
                } else if !found && !pd.name.is_empty() {
                    // An unsupplied optional named param binds its default (the
                    // signature default expr, or the type object). It must do so
                    // even when `self.env` ALREADY holds a value under the param
                    // name: the callee's env is an overlay over the caller's, so a
                    // caller's same-named named arg (`outer(:section)` calling
                    // `inner()` whose `:$section` is unsupplied) is visible here and
                    // would otherwise LEAK into the callee (Template::Mustache's
                    // recursive `get(:section)` -> `format` -> `get(:encode)` had
                    // the inner `$section` read the outer True). The one legitimate
                    // pre-population is a BUILD/TWEAK submethod, whose attribute
                    // bindings live under twigil'd keys (`$!x`/`!x`), not the bare
                    // param name — so binding the default here does not disturb them.
                    let value = self.omitted_optional_param_value(pd);
                    self.check_omitted_optional_value(pd, &value)?;
                    if omitted_raw_is_value(pd) {
                        raw_nonlvalue_params.push(pd.name.clone());
                    }
                    // A named alias binds only its leaf variable (below); skip
                    // binding the parameter's own name in that form.
                    if !pd.named_alias {
                        let assigned = self.attributive_omitted_value(binding_name, value.clone())?;
                        self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                    }
                    // A `:color(:$colour)` alias chain declares its inner
                    // variable(s); bind them to the same unsupplied default so
                    // the body's `$colour` read finds an (undefined) value
                    // instead of throwing "not declared".
                    if let Some(parts) = pd.omitted_parts() {
                        self.bind_param_parts(pd, parts, &Value::real_array(Vec::new()))?;
                    }
                    if pd.named_alias {
                        self.bind_omitted_alias(pd, &value)?;
                    }
                }
                // Check the where constraint against the *bound* value, whether it
                // came from the supplied argument, the parameter default, or the
                // type-object fallback for an unsupplied optional named param. Raku
                // checks `:version($) where .so` even with no `--version` (the topic
                // is then the `Bool` type object, so `.so` is False and the candidate
                // is rejected) -- gating this on `found` skipped that case.
                //
                // Resolution already ran the clause of the winning multi
                // candidate on the value the parameter binds (a default only
                // when this is the value that match computed):
                // `skip_constraint_recheck`,
                // as in `check_positional_param_where_constraint` (a `/regex/`
                // clause is re-run for its `$/`).
                let verified = where_checked
                    || (found || default_checked || pd.default.is_none())
                        && skip_constraint_recheck
                        && !pd.where_is_regex_match();
                if pd.where_constraint.is_some() && !verified {
                    let omitted = !found && pd.default.is_none();
                    self.check_named_param_where_constraint(pd, binding_name, omitted)?;
                }
            } else if pd.is_capture_subsignature()
                && let Some(sub_params) = &pd.sub_signature
            {
                // An anonymous capture `|(...)` consumes ALL remaining arguments
                // (positional and named) and binds them via its subsignature.
                // This must happen even when no arguments remain, so that an
                // empty capture `|()` binds successfully against a 0-arity call.
                let capture = sub_signature_target_from_remaining_args(&args[positional_idx..]);
                self.bind_param_parts(pd, sub_params, &capture)?;
                positional_idx = args.len();
                continue;
            } else if pd.is_parens()
                && let Some(sub_params) = &pd.sub_signature
            {
                // A plain destructuring parameter `($a, $b)` consumes exactly
                // ONE positional argument and binds that argument's elements
                // via the subsignature — later parameters keep their own
                // arguments (`sub f( ($c, $s), $x )`, the reduce-with-
                // destructuring shape). Named-flavour Pairs (ADR-0021: a
                // call-site `a => 1` / `:a(1)`) are named arguments and never
                // the destructure target; a positional-flavour `ValuePair`
                // (hash iteration, `.pairs`) is an ordinary positional, so
                // `-> (:$suffix) { }` over a Hash still destructures it.
                let mut target_idx = positional_idx;
                while target_idx < args.len()
                    && matches!(
                        unwrap_varref_value(args[target_idx].clone()).view(),
                        ValueView::Pair(..)
                    )
                {
                    target_idx += 1;
                }
                if target_idx < args.len() {
                    // The parameter's own type, `::T` capture and `where`
                    // apply to the whole argument before it is taken apart
                    // (`::T (Int $x)`, `Str ($x)`, #23068).
                    let arg = self.check_and_coerce_param_type(
                        pd,
                        unwrap_varref_value(args[target_idx].clone()),
                        None,
                        None,
                        skip_constraint_recheck,
                        false,
                    )?;
                    self.check_positional_param_where_constraint(
                        pd,
                        binding_name,
                        pd_name_sym(),
                        &arg,
                        skip_constraint_recheck,
                        false,
                        false,
                    )?;
                    self.bind_param_parts(pd, sub_params, &arg)?;
                    positional_idx = target_idx + 1;
                } else if let Some(default_expr) = &pd.default {
                    let value = match self.take_matched_default(pd, skip_constraint_recheck) {
                        Some(value) => value,
                        None => self.eval_param_default(pd, default_expr)?,
                    };
                    let value = self.checked_default_param_value(pd, value)?;
                    self.check_positional_param_where_constraint(
                        pd,
                        binding_name,
                        pd_name_sym(),
                        &value,
                        skip_constraint_recheck,
                        false,
                        false,
                    )?;
                    self.bind_param_parts(pd, sub_params, &value)?;
                } else if pd.optional_marker {
                    let value = self.omitted_optional_param_value(pd);
                    self.bind_param_parts(pd, sub_params, &value)?;
                } else {
                    return Err(RuntimeError::new(format!(
                        "Too few positionals passed; expected {} arguments but got {}",
                        param_defs.len(),
                        args.len()
                    )));
                }
                continue;
            } else {
                // Positional param -- skip over Pair entries (named args)
                while positional_idx < args.len()
                    && matches!(
                        unwrap_varref_value(args[positional_idx].clone()).view(),
                        ValueView::Pair(..)
                    )
                {
                    positional_idx += 1;
                }
                if positional_idx < args.len() {
                    let is_rw = pd.traits.iter().any(|t| t == "rw");
                    // A sigilless `\p` is implicitly raw in Raku, so it takes the
                    // same container-aliasing path as `is raw` — see
                    // [`ParamDef::binds_caller_container`].
                    // So is an invocant bound here, as an argument: a method
                    // called as a code value.
                    let is_raw = !is_rw
                        && (pd.binds_caller_container()
                            || crate::runtime::raw_invocant::param_is_raw_invocant(pd));
                    // Caller source name a scalar `is rw`/`is raw` param should
                    // alias through a shared cell (set below when eligible).
                    let mut rw_shared_cell_key: Option<String> = None;
                    // The caller slot the parameter binds as a cell, when the
                    // call-frame record verifiably describes it (ADR-19693 D1,
                    // stage 3a; `caller_slot_promote`). Such a parameter has
                    // no exit writeback.
                    let mut rw_caller_slot: Option<u32> = None;
                    // The missing element the caller's variable is bound to (#24468).
                    let mut rw_missing_element: Option<Value> = None;
                    // A slot-closed topic can already be the source element's
                    // cell while env `_` still names an older iteration.
                    let mut caller_topic_cell: Option<Value> = None;
                    // An rw/raw/sigilless parameter whose writeback root is an
                    // `@`/`%` variable: dropped after the bind when the
                    // parameter holds that variable's own node (ADR-19693
                    // stage 4).
                    let mut raw_aggregate_root = false;
                    // The dynamic variable (`*OUT`) a scalar `is rw`/`is raw`
                    // param aliases, which takes no shared cell here.
                    let mut dynamic_source: Option<String> = None;
                    let arg_source_name = varref_from_value(&args[positional_idx])
                        .map(|(source_name, _)| source_name)
                        .or_else(|| {
                            arg_sources
                                .as_ref()
                                .and_then(|names| names.get(positional_idx))
                                .and_then(|name| name.as_ref())
                                .cloned()
                        })
                        // `self` is the caller's invocant, not a writable variable:
                        // aliasing a raw `\p` to it makes the callee's own `self`
                        // resolve to the caller's.
                        .filter(|name| name != "self");
                    let arg_is_container_ref = matches!(
                        args[positional_idx].unwrap_varref().view(),
                        ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
                    );
                    let arg_is_multidim_slice =
                        is_multidim_slice_cells(args[positional_idx].unwrap_varref());
                    let arg_is_source_type_object = match (
                        arg_source_name.as_deref(),
                        args[positional_idx].unwrap_varref().view(),
                    ) {
                        (Some(source_name), ValueView::Package(package)) => {
                            // A term of an outer frame; a captured `$` variable
                            // may hold a type object too (`my Int $s`).
                            (args[positional_idx].varref_slot() == Some(u32::MAX)
                                && crate::runtime::term_names::term_spelling(source_name)
                                    .is_some())
                                || {
                                let package_name = package.as_str();
                                package_name
                                    .strip_prefix(source_name)
                                    .is_some_and(|suffix| {
                                        suffix.is_empty()
                                            || suffix.chars().next().is_some_and(|ch| {
                                                !ch.is_ascii_alphanumeric() && ch != '_'
                                            })
                                    })
                                    || crate::qualified::ends_with_segments(
                                        package_name,
                                        source_name,
                                    )
                            }
                        }
                        _ => false,
                    };
                    // An implicit sigilless/raw parameter is writable only when
                    // its argument is a real caller variable. A type object is
                    // a value, not an lvalue; treating its source spelling as a
                    // writeback target lets a nested callee's same-named local
                    // clobber the caller (JSON::Unmarshal's
                    // `maybe-nominalize(type)` exposed this).
                    // A coercion-typed parameter (`Num() \y`) binds the coerced
                    // value, a fresh one rather than the caller's container, so
                    // there is no variable to alias.
                    // So is a read-only `for` topic over plain values, handed
                    // over bare by its `WrapVarRef` site (see the `is rw`
                    // refusal below).
                    let arg_is_readonly_topic = caller_topic_readonly
                        && !arg_is_container_ref
                        && arg_source_name.as_deref() == Some("_")
                        && !args[positional_idx].is_varref()
                        && !args[positional_idx].is_proxy_value();
                    let implicit_raw_veto = is_raw
                        && !pd.traits.iter().any(|t| t == "raw")
                        && (arg_is_readonly_topic
                            || (!arg_is_container_ref
                            && !arg_is_multidim_slice
                            && !args[positional_idx].is_proxy_value()
                            && arg_source_name.is_none())
                            || arg_is_source_type_object
                            || pd.type_constraint.as_deref().is_some_and(is_coercion_constraint));
                    // An explicit `is raw` parameter also cannot write through
                    // a sigilless readonly source.  Such a source denotes a
                    // value rather than a caller container; allowing the raw
                    // writeback makes a nested call replace the caller's
                    // type-object selector (for example `my \\type = Person`
                    // passed through JSON::Unmarshal's `$obj is raw`). Nor
                    // through a read-only topic.
                    // An argument that arrives as a container says itself
                    // whether it is read-only: the mark under its name can be
                    // that of a calling routine's variable (#25620).
                    let arg_is_writable_cell = matches!(
                        args[positional_idx].unwrap_varref().view(),
                        ValueView::ContainerRef(cell) if !cell.is_readonly()
                    );
                    // A native variable has no Scalar: a raw parameter binds
                    // the value it holds (#25797).
                    let arg_is_native_variable = is_raw
                        && arg_source_name
                            .as_deref()
                            .is_some_and(|name| !name.starts_with(['@', '%', '&']))
                        && !matches!(
                            indexed_varref_from_value(&args[positional_idx]),
                            Some((_, _, Some(_)))
                        )
                        && args[positional_idx]
                            .unwrap_varref()
                            .deref_container()
                            .is_scalar_leaf()
                        && self.native_source_type(args, Some(positional_idx)).is_some();
                    let raw_readonly_source = is_raw
                        && (arg_is_native_variable
                            || arg_is_readonly_topic
                            || Self::is_aggregate_name_of_a_value(&args[positional_idx])
                            || !arg_is_writable_cell
                                && arg_source_name
                                    .as_deref()
                                    .is_some_and(|name| self.name_is_readonly_binding(name)));
                    // A coercion-typed `is rw` / `is raw` parameter whose
                    // variable argument the coercion converts (`Int() $b is rw`
                    // given a Str variable) binds the coerced value, immutable,
                    // not the caller's container: the caller's variable keeps its
                    // value (rakudo). An argument that already has the target type
                    // still aliases the variable.
                    let coerced_from_variable = (is_rw || is_raw)
                        && (arg_is_container_ref || arg_source_name.is_some())
                        && pd
                            .type_constraint
                            .as_deref()
                            .and_then(parse_coercion_type)
                            .is_some_and(|(target, _)| {
                                let arg = unwrap_varref_value(args[positional_idx].clone())
                                    .deref_container();
                                !self.type_matches_value(target, &arg)
                            });
                    // A `$` parameter bound raw to an Array/Hash (`r(@n)` for
                    // `$x is raw`) is bound to the aggregate itself, which is
                    // no Scalar container: assigning to the parameter is
                    // "Cannot assign to an immutable value", and an `is rw`
                    // parameter refuses it (rakudo), while element stores and
                    // method calls still reach the aggregate (#20838).
                    let scalar_param_bound_to_aggregate = (is_rw || is_raw)
                        && !pd.sigilless
                        && !pd.name.starts_with(['@', '%', '&'])
                        && Self::is_sigilless_assignable_aggregate(
                            &args[positional_idx].unwrap_varref().deref_container(),
                        );
                    if scalar_param_bound_to_aggregate && is_rw {
                        return Err(crate::runtime::utils::parameter_rw_not_container(
                            &param_display_name(pd),
                            &args[positional_idx],
                        ));
                    }
                    if scalar_param_bound_to_aggregate {
                        raw_aggregate_params.push(storage_name.to_string());
                    }
                    if coerced_from_variable {
                        raw_nonlvalue_params.push(storage_name.to_string());
                    } else if is_rw || (is_raw && !implicit_raw_veto && !raw_readonly_source) {
                        // A `$x is raw` parameter that took a literal is bound to
                        // the value itself (`Immutable`, no Scalar behind it);
                        // forwarding it to an `is rw` parameter hands over no
                        // container, so a multi candidate with `is rw` must not
                        // match (PDF::COS::Coercer's `$obj is rw` candidates).
                        // So is a sigilless term bound to a plain value (`my
                        // \h = $map<a>`), marked readonly by its bind (#17677).
                        // So is a variable bound to a read-only cell (`my $v :=
                        // s(1)` of a parameter returned bare, #20137).
                        if is_rw
                            && arg_source_name.as_deref().is_some_and(|name| {
                                self.name_is_readonly_binding(name)
                                    || self.env.get(name).is_some_and(|v| {
                                        matches!(v.view(), ValueView::ContainerRef(c) if c.is_readonly())
                                    })
                            })
                            && !arg_is_container_ref
                        {
                            return Err(crate::runtime::utils::parameter_rw_not_container(
                                &param_display_name(pd),
                                &args[positional_idx],
                            ));
                        }
                        // A read-only `for` topic over plain values (`for (1, 2)
                        // { try r($_) }`) is handed over bare by its `WrapVarRef`
                        // site (`for_topic_slot_is_readonly_value`,
                        // `env_topic_is_readonly_value`): the topic IS the value,
                        // with no container to alias, so an `is rw` parameter
                        // refuses it as `.&r` does (ADR-19693 D2, #20827). A
                        // writable topic always arrives as a `VarRef` or a cell.
                        if is_rw
                            && !arg_is_container_ref
                            && caller_topic_readonly
                            && arg_source_name.as_deref() == Some("_")
                            && !args[positional_idx].is_varref()
                            && !matches!(args[positional_idx].view(), ValueView::Proxy { .. })
                        {
                            return Err(crate::runtime::utils::parameter_rw_not_container(
                                &param_display_name(pd),
                                &args[positional_idx],
                            ));
                        }
                        let source_name = arg_sources
                            .as_ref()
                            .and_then(|names| names.get(positional_idx))
                            .and_then(|name| name.as_ref())
                            .cloned()
                            .or_else(|| {
                                varref_from_value(&args[positional_idx]).map(|(name, _)| name)
                            });
                        // A resolved lvalue already carries its authoritative
                        // container. Re-resolving its spelling through the
                        // callee env can select a same-named caller lexical;
                        // that container also needs no by-name exit writeback.
                        if let Some(source_name) = source_name.filter(|_| !arg_is_container_ref) {
                            if source_name == "_" {
                                caller_topic_cell = arg_source_slots
                                    .get(&crate::symbol::wk::topic())
                                    .copied()
                                    .and_then(|slot| self.caller_topic_slot_cell(slot))
                                    .or_else(|| self.capture_caller_topic_element());
                            }
                            // Write back to the root of a sigilless alias chain.
                            // The argument may itself be a `\name` parameter in
                            // the caller. Using the immediate source name here
                            // would let a nested method's same-named parameter
                            // replace that intermediate binding instead of
                            // updating the caller's original container (e.g.
                            // `inner(\container)` calling `Replace.replace(container)`).
                            let writeback_source =
                                self.resolve_sigilless_alias_source_name(&source_name);
                            // A sigilless term relaying an aggregate it was
                            // bound to (`sub o(\h) { i(h) }` given `@a`) holds
                            // that very node too; the node check below decides.
                            raw_aggregate_root = writeback_source.starts_with(['@', '%'])
                                || writeback_source
                                    .starts_with(crate::runtime::term_names::TERM_PREFIX);
                            // Preserve the caller slot even when the compiler did not attach
                            // an arg-source descriptor (for example a raw parameter reached
                            // through a multi candidate). Nested calls can report the same
                            // source name while this frame is still active; keeping the first
                            // slot lets the writeback drain retain that source until its owner
                            // frame returns instead of applying it to a same-named callee local.
                            if let Some(slot) = args[positional_idx]
                                .varref_slot()
                                .filter(|slot| *slot != u32::MAX)
                            {
                                let owner_depth = self.call_frames.len().saturating_sub(1);
                                self.coherence.pending_rw_writeback_slots.insert_if_absent(
                                    source_name.clone(),
                                    slot,
                                    owner_depth,
                                );
                                if writeback_source != source_name {
                                    self.coherence.pending_rw_writeback_slots.insert_if_absent(
                                        writeback_source.clone(),
                                        slot,
                                        owner_depth,
                                    );
                                }
                            }
                            if !implicit_raw_veto
                                && !raw_readonly_source
                                && caller_topic_cell.is_none()
                            {
                                rw_bindings.push((storage_name.to_string(), writeback_source.clone()));
                            }
                            // ...and to the IMMEDIATE source as well, when the
                            // two differ. A method call does not chain envs: its
                            // writeback merges only into the frame that called
                            // it, where the chain's root is not a key at all, so
                            // the root-only write landed on a phantom entry. The
                            // intermediate frame then reached its own exit with
                            // its `\c` still holding the pre-call value and
                            // clobbered the root with it — `method go(\c) {
                            // Inner.go(c) }` lost the callee's write entirely.
                            // Updating the caller's own alias binding as well
                            // lets each frame's writeback compose into the next,
                            // which is how the chained-env sub path already
                            // reaches the root. This is `Crane.add/set/remove
                            // (container, ..., :in-place)` at the root path:
                            // `Crane` is a chain of class methods forwarding one
                            // `\container`.
                            if !implicit_raw_veto
                                && !raw_readonly_source
                                && writeback_source != source_name
                                && caller_topic_cell.is_none()
                            {
                                rw_bindings.push((storage_name.to_string(), source_name.clone()));
                            }
                            // A plain scalar param aliasing a plain scalar caller
                            // variable binds through a shared `ContainerRef` cell
                            // (installed after type checks, below): the caller's
                            // variable, this param, and any rw param the value is
                            // relayed to (a wrap chain's callsame, a proto's `{*}`
                            // redispatch) then observe one container, as Raku
                            // specifies. Element-indexed sources (`f(@a[0])`)
                            // keep the exit copy-back: their storage is an array
                            // slot, not an env entry a cell can replace.
                            // A `$_` parameter qualifies only with an explicit
                            // `is rw` / `is raw` (the single-`*` WhateverCode's
                            // placeholder is `$_ is raw`, #19693); an implicit
                            // topic parameter is not an alias.
                            let raw_topic_param =
                                pd.name == "_" && !pd.traits.iter().any(|t| t == "rw");
                            let param_is_plain_scalar = (pd.name != "_" || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
                                && pd
                                    .name
                                    .as_bytes()
                                    .first()
                                    .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
                            // A sigilless source is named by its term key
                            // (`\c`, ADR-12441).
                            let source_is_plain_scalar = source_name
                                .strip_prefix(crate::runtime::term_names::TERM_PREFIX)
                                .unwrap_or(&source_name)
                                .as_bytes()
                                .first()
                                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
                            let source_is_indexed = matches!(
                                indexed_varref_from_value(&args[positional_idx]),
                                Some((_, _, Some(_)))
                            );
                            // An IMPLICITLY raw (sigilless) parameter additionally
                            // requires the argument to be a variable the compiler
                            // resolved to a slot. `Expr::BareWord` arg sources are
                            // recorded verbatim by
                            // `Compiler::positional_arg_source_name`, so a class or
                            // type name reaches here looking exactly like a
                            // sigilless variable — and installing the shared cell
                            // under that name shadowed the CLASS with a
                            // `ContainerRef` for the rest of the program:
                            // `sub is-coerced(Any $v, Mu \target, ...)` called as
                            // `is-coerced $v1, C1, ...` (roast
                            // S12-coercion/coercion-methods.t) made every later
                            // `C1(Any)` coercion fail with "no acceptable coercion
                            // method found". The `WrapVarRef` site distinguishes
                            // them: a real slot for `g($z)` / `g(p)`, the
                            // `u32::MAX` "known NOT a local of this frame" sentinel
                            // for `g(C1)`. Method arguments do not currently carry
                            // that tag, so also veto an untagged type object. A
                            // qualified type name otherwise gets mistaken for a
                            // writable sigilless variable and is replaced in the
                            // environment by a `ContainerRef`; the next use then
                            // cannot follow the imported type alias. Explicit
                            // `is rw` / `is raw` are untouched.
                            // `\v` bound to the topic `$_` of a `for`/`map` over
                            // plain values (`for %h.keys { f($_) }`) aliases no
                            // Scalar: the topic IS the value. Boxing it here
                            // would make `v =:= v."name"()` False where rakudo
                            // says True (DB::Xoos' `gen-quote`).
                            let bare_topic_value = pd.sigilless
                                && source_name == "_"
                                && caller_topic_cell.is_none()
                                && !self
                                    .env
                                    .get("_")
                                    .is_some_and(|v| matches!(v.view(), ValueView::ContainerRef(_)));
                            // The cell and the sigilless alias are keyed by the
                            // caller's name in this frame's env; another parameter
                            // of this very signature spelled the same (`f(Str $a,
                            // Int $b is rw)` called as `f("x", $a)`) would be
                            // replaced by the cell and written through the alias.
                            // The value still flows back through the rw writeback;
                            // only the shared-cell aliasing is lost.
                            let source_names_other_param = param_defs.iter().any(|other| {
                                other.name != pd.name
                                    && other.storage_name().as_ref() == source_name.as_str()
                            });
                            if param_is_plain_scalar
                                && !bare_topic_value
                                && source_is_plain_scalar
                                && !source_is_indexed
                                && !implicit_raw_veto
                                && !raw_readonly_source
                            {
                                // A `$` parameter bound to a caller local the
                                // record names binds that slot's cell, so the
                                // by-name writeback queued above is dropped.
                                // A term or dynamic source and the topic keep
                                // the name route.
                                let caller_slot = if caller_topic_cell.is_none()
                                    && source_name != "_"
                                    && !source_name.starts_with('*')
                                    // A method argument carries no `VarRef` slot;
                                    // the call site's slot map names it.
                                    && let Some(slot) = args[positional_idx].varref_slot().or_else(|| {
                                        arg_source_slots
                                            .get(&crate::symbol::Symbol::intern(&source_name))
                                            .copied()
                                    })
                                    // A sigilless term is bound only through
                                    // a cell its slot already holds.
                                    && if source_name
                                        .starts_with(crate::runtime::term_names::TERM_PREFIX)
                                    {
                                        self.caller_slot_holds_cell(
                                            &source_name,
                                            slot,
                                            &args[positional_idx],
                                        )
                                    } else {
                                        self.caller_slot_promotable(
                                            &source_name,
                                            slot,
                                            &args[positional_idx],
                                        )
                                    }
                                {
                                    Some(slot)
                                } else {
                                    None
                                };
                                // A source spelled like another parameter keeps
                                // the by-name route unless its slot is bound:
                                // the slot's cell goes into this frame under
                                // the parameter's own name only.
                                let token_slot = args[positional_idx].varref_slot().or_else(|| {
                                    arg_source_slots
                                        .get(&crate::symbol::Symbol::intern(&source_name))
                                        .copied()
                                });
                                if caller_slot.is_none()
                                    && let Some(token) = token_slot.and_then(|slot| {
                                        self.caller_slot_token(
                                            &source_name,
                                            slot,
                                            &args[positional_idx],
                                        )
                                    })
                                {
                                    rw_missing_element = Some(token);
                                    rw_bindings.retain(|(param, _)| param != storage_name.as_ref());
                                } else if let Some(slot) = caller_slot {
                                    rw_shared_cell_key = Some(source_name.clone());
                                    rw_caller_slot = Some(slot);
                                    rw_bindings.retain(|(param, _)| param != storage_name.as_ref());
                                    let owner_depth = self.call_frames.len().saturating_sub(1);
                                    let root = self.resolve_sigilless_alias_source_name(&source_name);
                                    self.coherence.pending_rw_writeback_slots.remove(&source_name, owner_depth);
                                    self.coherence.pending_rw_writeback_slots.remove(&root, owner_depth);
                                } else if !source_names_other_param && !raw_topic_param {
                                    // A raw `$_` binds only a promoted caller
                                    // slot; otherwise it keeps the by-name
                                    // route, since a fresh cell under the
                                    // caller's name would land in an env tier
                                    // the caller's slot does not mirror.
                                    rw_shared_cell_key = Some(source_name.clone());
                                }
                            }
                            if param_is_plain_scalar && source_name.starts_with('*') {
                                dynamic_source = Some(source_name.clone());
                            }
                            // Set up a sigilless alias so that subsequent `:=`
                            // bindings (e.g. `$a := $arg`) can transitively
                            // resolve through the `is rw` parameter to the
                            // caller's variable.
                            if !source_names_other_param {
                                let alias_key = crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym());
                                self.env
                                    .insert_sym_noting(alias_key, Value::str(source_name));
                                self.lexicals.sigilless_alias_seen = true;
                            }
                        } else if match args[positional_idx].unwrap_varref().view() {
                            // A read-only cell (a routine's plain parameter
                            // returned bare, #17094) is no lvalue for `is rw`
                            // (#20137); `is raw` binds it as it is.
                            ValueView::ContainerRef(cell) => !(is_rw && cell.is_readonly()),
                            ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => true,
                            _ => false,
                        } {
                            // A `Proxy` (an `is rw` method's result) is likewise a
                            // writable lvalue: FETCH/STORE are the container.
                            // A bare `ContainerRef` cell (e.g. the leaf container
                            // `deepmap`/hyper passes by reference) IS a writable
                            // lvalue even without a source variable name: the raw
                            // param binds the shared cell and mutations through it
                            // (`*++`, `*--`) write to the source slot. Keep it
                            // mutable (do NOT mark readonly). So is the deferred
                            // vivification token a subscript argument past the
                            // end / at a missing key arrives as (`$r(@a[5])`,
                            // ADR-0059 Slice 3): the first write creates the
                            // element. The parameter is that container, not the
                            // variable a caller's parameter of the same name
                            // stands for (`f($t<a>)` in `sub f($t is raw)`).
                            if self.lexicals.sigilless_alias_seen {
                                self.env.remove_sym(
                                    crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym()),
                                );
                            }
                        } else if is_rw {
                            // As for the named parameter: the type error wins.
                            if pd.type_constraint.is_some() {
                                self.check_and_coerce_param_type(
                                    pd,
                                    args[positional_idx].clone(),
                                    None,
                                    None,
                                    false,
                                    false,
                                )?;
                            }
                            return Err(crate::runtime::utils::parameter_rw_not_container(
                                &param_display_name(pd),
                                &args[positional_idx],
                            ));
                        } else {
                            // is raw with non-lvalue: param stays readonly
                            // (not added to rw_bindings, will be marked readonly below)
                            raw_nonlvalue_params.push(storage_name.to_string());
                        }
                    } else if implicit_raw_veto || raw_readonly_source {
                        raw_nonlvalue_params.push(storage_name.to_string());
                    }
                    let mut raw_arg = args[positional_idx].clone();
                    if arg_is_native_variable {
                        raw_arg = raw_arg.unwrap_varref().deref_container();
                    }
                    // An element container that came with a slip whose other
                    // items an `is rw` parameter takes (`f(|@a)`): a parameter
                    // that binds values gets the value (#23190).
                    if raw_arg.is_container_ref()
                        && pd.binds_scalar_value()
                    {
                        raw_arg = raw_arg.into_deref();
                    }
                    // So does a variable bound to a missing element (#24468).
                    if pd.binds_scalar_value()
                        && raw_arg.unwrap_varref().is_hash_entry_ref_value()
                    {
                        raw_arg = raw_arg.unwrap_varref().hash_entry_read();
                    }
                    let source_name = arg_source_name;
                    // Plain positional `@`/`%` params bind the caller's container
                    // by alias (Raku readonly-container semantics): element
                    // assignment, `.push`, `splice`, and whole-container `=`
                    // assignment all propagate to the caller, while `is copy`
                    // copies and `:=` rebinding is forbidden. mutsu reaches this
                    // by routing the param through the same writeback machinery
                    // `is rw`/`is raw` use: at return `apply_rw_bindings_to_env`
                    // writes the param's final container value back to the
                    // caller's variable. Scalar `$` params remain readonly.
                    let is_copy = pd.traits.iter().any(|t| t == "copy");
                    let alias_plain_container = !is_rw
                        && !is_raw
                        && !is_copy
                        && !pd.slurpy
                        && !pd.double_slurpy
                        && !pd.onearg
                        && !pd.is_invocant
                        && pd.sub_signature.is_none()
                        && (pd.name.starts_with('@') || pd.name.starts_with('%'))
                        // Exclude attribute-binding twigil params (@!x, %.y, ...).
                        && !pd.name[1..].starts_with(['!', '.']);
                    // Only a `@`/`%` source variable needs the writeback: a
                    // `$` source (`my $q = (1,2); f($q)`) holds its List/Array
                    // by reference already, and writing the param back would
                    // replace the caller's itemized value with the bare one
                    // (`$q` then flattened as a hash-slice key afterwards).
                    //
                    // ADR-19693 stage 4: when the parameter ends up holding the
                    // caller's own Array/Hash node, nothing is written back by
                    // name: every mutation, including a whole-aggregate `=`
                    // (SetLocal's in-place `Array.STORE`/`Hash.STORE`), lands in
                    // that shared node. Decided after the bind, below; only a
                    // coerced or copied value still takes the name writeback.
                    let mut alias_writeback_source = if alias_plain_container
                        && let Some(source_name) = &source_name
                        && source_name.starts_with(['@', '%'])
                    {
                        Some(source_name.clone())
                    } else {
                        None
                    };
                    // ADR-14144: a readonly scalar parameter the body applies
                    // `does` to hands the composed `Mixin` back to the caller's
                    // container at return, as Rakudo's rebless of the shared
                    // object does. `$v = ...` stays an X::Assignment::RO.
                    if pd.is_does_target()
                        && !is_rw
                        && !is_raw
                        && !is_copy
                        && !alias_plain_container
                        && let Some(source_name) = &source_name
                    {
                        rw_bindings.push((storage_name.to_string(), source_name.clone()));
                    }
                    // Slice 2d: a readonly scalar `$` param receiving an array/hash
                    // *variable* argument binds the same (mutable) container in
                    // Raku — `$n.push` / `$n[0]=` / `my @a := @$n` all mutate one
                    // container shared with the caller's `@z` (only `$n = …`
                    // rebinding is forbidden). Promote the bound value to a shared
                    // `ContainerRef` cell (below, after type coercion) and register
                    // the writeback so the final value reaches the caller. This
                    // replaces the statement-order-fragile env_dirty copy-back that
                    // previously made `$n.push` propagate only by luck.
                    let scalar_container_share = !is_rw
                        && !is_raw
                        && !is_copy
                        && !pd.slurpy
                        && !pd.double_slurpy
                        && !pd.onearg
                        && !pd.is_invocant
                        && !pd.sigilless
                        && pd.sub_signature.is_none()
                        // A container a coercion built is the parameter's own.
                        && !pd.type_constraint.as_deref().is_some_and(is_coercion_constraint)
                        // Plain `$` scalar param: stored sigil-less (`$n` -> "n"),
                        // unlike `@`/`%`/`&` which keep their sigil. Exclude the
                        // twigil/dynamic forms (`!x`/`.x`/`*x`) and `$_`.
                        && pd.name != "_"
                        && pd
                            .name
                            .as_bytes()
                            .first()
                            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
                        && source_name.is_some()
                        && matches!(
                            unwrap_varref_value(raw_arg.clone()).view(),
                            ValueView::Array(..) | ValueView::Hash(..)
                        );
                    // `is copy` detaches into the parameter's own container, so the
                    // caller's container constraint never applies to it (a caller
                    // variable that merely shares the parameter's name, as in a
                    // recursive multi, must not retype the copy).
                    let source_type_constraint = source_name
                        .as_deref()
                        .filter(|_| !is_copy)
                        .and_then(|source_name| {
                            // A container argument carries its element/key type
                            // EMBEDDED in the value (tagged at its typed
                            // declaration's assignment) — read it from there. The
                            // name-keyed store used to be scope-blind: a module
                            // method's own `my CSV::Field @f` left a global "@f"
                            // entry behind, and consulting it here retyped an
                            // UNTYPED caller array that merely shared the name
                            // (Text::CSV 46_eol_si: script `@f` rendered as
                            // `Array[CSV::Field].new(...)` after one getline call).
                            // The global map is gone (ADR-0042 slice 3), but
                            // reading the container is still the right source: it
                            // is the only one an argument bound under a DIFFERENT
                            // name has.
                            if source_name.starts_with('@') || source_name.starts_with('%') {
                                let val = unwrap_varref_value(raw_arg.clone());
                                return self
                                    .types.container_type_metadata(&val)
                                    .filter(|info| !info.value_type.is_empty())
                                    .map(|info| match info.key_type {
                                        Some(kt) => format!("{}{{{}}}", info.value_type, kt),
                                        None => info.value_type,
                                    });
                            }
                            // A `VarRef` carries what its `WrapVarRef` site
                            // resolved in the source variable's own frame; this
                            // runs in the callee's (ADR-13757).
                            if let Some(crate::value::VarRefDeclared::Resolved(declared)) =
                                raw_arg.varref_declared()
                            {
                                return declared.and_then(|tc| match tc.view() {
                                    ValueView::Str(tc) => Some(tc.as_str().to_owned()),
                                    _ => None,
                                });
                            }
                            // No typed lexical has ever been declared: neither
                            // spelling can have an entry, so skip the interning
                            // entirely (the same gate `var_type_constraint` applies).
                            if !crate::runtime::runtime_var_meta::env_type_constraint_seen() {
                                return None;
                            }
                            // The caller's own baked slot writes no record
                            // (ADR-21148 stage 2).
                            if let Some(baked) = self.caller_baked_scalar_type(source_name) {
                                return Some(baked);
                            }
                            // The sigil-stripped retry is skipped when the source
                            // name carries no sigil: the two spellings are then the
                            // same string, so the second probe re-hashed the name to
                            // reach the same (already-missed) key (#7736).
                            let source_sym = Symbol::intern(source_name);
                            self.var_type_constraint_sym(source_sym).or_else(|| {
                                let bare = source_name.trim_start_matches(['$', '@', '%', '&']);
                                (bare.len() != source_name.len())
                                    .then(|| self.var_type_constraint(bare))
                                    .flatten()
                            })
                        });
                    // The SOURCE variable's constraint wins, and for a sigilless
                    // parameter it is the only one that applies: `\c` is a raw
                    // alias, so a write through it lands in the caller's
                    // container and is checked against that container's `of`,
                    // never against the alias's own declared type. See
                    // [`crate::ast::ParamDef::assignment_type_constraint`].
                    // `Cow`, so the parameter's own declared type — the case
                    // that actually fires on a typed signature — is borrowed
                    // straight out of the `ParamDef` instead of copied per
                    // bind (#8898). Only the source variable's constraint,
                    // which is read out of the env, is owned.
                    let bound_type_constraint: Option<std::borrow::Cow<'_, str>> =
                        source_type_constraint
                            .clone()
                            .map(std::borrow::Cow::Owned)
                            .or_else(|| self.param_container_type(pd));
                    let mut value = unwrap_varref_value(raw_arg.clone());
                    // A `%`-sigil parameter binds the Associative itself, never
                    // an itemized holder of one: `sub f(%h) {…}; f(%outer<a>)`
                    // sees `{:b(1)}` where the stored element reads `${:b(1)}`.
                    // Before the implicit-Associative check below, and before
                    // `is copy` detaches — a detached copy of the wrapper would
                    // still be a wrapper.
                    if pd.name.starts_with('%') && !pd.slurpy && !pd.double_slurpy {
                        value = value.deitemize_for_sigil_bind();
                    }
                    // A role mixin over an itemized Array (`$x = [1,2,3] but R`)
                    // binds to an `@` parameter as the Array, so `for @p` and
                    // `@p.elems` iterate its elements (plain itemized Arrays
                    // are decontainerized on read; the mixin wrapper hides
                    // the itemization from that read). The same holds for an
                    // itemized Array handed over without a variable holder (a
                    // method result such as `%h.AT-KEY('a')`, or an element of
                    // a Map subclass built over shared storage): its elements
                    // become the parameter's elements, not one element holding
                    // the Array (#16357).
                    if pd.name.starts_with('@') && !pd.slurpy && !pd.double_slurpy {
                        value = value.deitemize_for_sigil_bind();
                    }
                    // Check the argument before `is copy` removes its container type.
                    value = self.check_and_coerce_param_type(
                        pd,
                        value,
                        source_name.as_deref(),
                        source_type_constraint.as_deref(),
                        skip_constraint_recheck,
                        nominal_verified,
                    )?;
                    // Container identity (§3): an `is copy` container param owns
                    // a DISTINCT container. Mutations now write through the
                    // shared backing node (no COW detach), so the copy must
                    // detach HERE or `@b.push` inside the sub would reach the
                    // caller's `@a`.
                    if is_copy {
                        // A sigilless parameter (`\value`) records an env-level
                        // alias to its caller so assignments propagate through the
                        // raw binding. An `is copy` parameter with the same bare
                        // name must start a new, detached binding instead. Leaving
                        // the inherited alias or readonly marker in this call frame
                        // makes a compiled store to the copy follow the caller's
                        // alias chain (or reject the store outright), which can
                        // reach an immutable literal through an intermediate plain
                        // scalar parameter.
                        //
                        // Both keys are only ever written by a sigilless
                        // parameter binding, every one of which latches
                        // `sigilless_alias_seen`; until one has run there is
                        // nothing to remove, and the two `format!`s plus their
                        // interning removes were a fixed cost on every `is copy`
                        // parameter of every call.
                        if self.lexicals.sigilless_alias_seen {
                            self.env
                                .remove_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym()));
                            self.env
                                .remove_sym(crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(pd_name_sym()));
                        }
                        // An itemized holder (`$(1,2)` read from a `$`-variable
                        // or an Array element) copies its Positional, not the
                        // Scalar wrapper -- the List reification below must
                        // see the List.
                        if pd.name.starts_with('@') && !pd.slurpy {
                            value = value.deitemize_for_sigil_bind();
                        }
                        // An argument that is a caller's container (a list
                        // element `.map` hands over) must not stay shared.
                        if value.is_container_ref() {
                            value = value.deref_container();
                        }
                        value = self.read_copy(value)?;
                        // A `@`-sigil copy is a fresh, mutable, untyped Array
                        // whatever the argument was (`param_container_copy`).
                        // A `$` copy gets a fresh Scalar around the SAME Array or
                        // Hash, as rakudo does: `sub f($x is copy) { $x.push(9) }`
                        // reaches the caller's array (#15649).
                        if pd.name.starts_with('@') || pd.name.starts_with('%') {
                            value = self.param_container_copy(&pd.name, value)?;
                        }
                        // The copy is a fresh container: its descriptor name is
                        // "element" in rakudo, not the source variable's name the
                        // detach clone inherited (`sub f(:@kh is copy)` bound to
                        // `@x` reports "element", never "@x").
                        if pd.name.starts_with('@') || pd.name.starts_with('%') {
                            value.stamp_descriptor_name("element");
                        }
                    }
                    // An attributive array parameter is the attribute's list
                    // assignment, which takes the elements of a Seq.
                    if (pd.name.starts_with("@!") || pd.name.starts_with("@."))
                        && matches!(value.view(), ValueView::Seq(_))
                    {
                        value = self.own_seq_for_store(value, '@')?;
                        if let ValueView::Seq(body) = value.view()
                            && !body.is_lazy()
                        {
                            let body = std::sync::Arc::clone(&body);
                            value = Value::real_array(self.pulling_for_binding(|vm| vm.reify_seq_body(&body))?);
                        }
                    }
                    // A sigiled parameter (`$obj`) is a fresh binding of the
                    // bare name `obj` in this frame, so the readonly marker a
                    // caller's sigilless `\obj` left in the inherited env
                    // names a different variable. Left in place, a write to
                    // `$obj is rw` died with "Cannot modify an immutable"
                    // (#13207: PDF's `sub (\obj) is rw` accessor around
                    // `coerce-to($obj is rw, ...)`). `is copy` cleared it
                    // above already.
                    if !pd.sigilless && self.lexicals.sigilless_alias_seen {
                        self.env
                            .remove_sym(crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(pd_name_sym()));
                    }
                    if pd.sigilless {
                        // Every arm below writes at least one of the two
                        // sigilless meta keys; the latch is what lets an
                        // `is copy` binding skip removing them when none can
                        // exist (see there).
                        self.lexicals.sigilless_alias_seen = true;
                        let alias_key = crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym());
                        let readonly_key = crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(pd_name_sym());
                        if implicit_raw_veto || raw_readonly_source {
                            // A type object or sigilless-readonly source is a
                            // value, not a writable source for a raw parameter.
                            // Do not leave alias metadata behind: method calls in
                            // the callee would otherwise report the source name as
                            // a caller write even though no writable lvalue was
                            // supplied.
                            self.env.remove_sym(alias_key);
                            self.env.insert_sym_noting(readonly_key, Value::TRUE);
                        } else if matches!(
                            value.view(),
                            // A Proxy (a `Buf` element or a QuantHash weight,
                            // #23213) is a container too.
                            ValueView::ContainerRef(_)
                                | ValueView::HashEntryRef { .. }
                                | ValueView::Proxy { .. }
                        ) || is_multidim_slice_cells(&value)
                        {
                            // A multi-dimensional subscript lvalue (`@a[0;1;2]`)
                            // arrives as a shared `ContainerRef` cell aliasing the
                            // real array/hash element (single scalar leaf), or — for
                            // a subscript with a slice dimension (`@a[0;0;(0,1,2)]`,
                            // `@a[*;0;0]`) — as a plain list whose elements are all
                            // shared `ContainerRef` cells (one per selected leaf).
                            // Bind the raw `\target` param to it as a writable,
                            // anonymous alias so a later `target = v` writes through
                            // to the underlying container (distributing element-wise
                            // for the slice case) and is visible immediately.
                            self.env.remove_sym(alias_key);
                            self.env.insert_sym_noting(readonly_key, Value::FALSE);
                            // Mark a genuine multi-dim slice lvalue so the assign
                            // ops know to distribute a whole-value assignment
                            // through its cells. "Elements are all cells" alone is
                            // NOT a safe trigger — `.grep`'s rw-topic promotion can
                            // also leave a cell-list in an unrelated scalar, which
                            // must keep plain replace semantics (roast
                            // S03-operators/assign.t `$x = $x.grep(...)`).
                            if is_multidim_slice_cells(&value) {
                                value = value.with_bound_slice_flag();
                            }
                        } else if let Some((source_name, inner)) = varref_from_value(&raw_arg) {
                            let resolved_source =
                                self.resolve_sigilless_alias_source_name(&source_name);
                            if let Some(crate::value::VarRefDeclared::Resolved(Some(declared))) =
                                raw_arg.varref_declared()
                            {
                                self.alias_param_declared_type(
                                    &storage_name,
                                    &resolved_source,
                                    &declared,
                                );
                            }
                            value = inner;
                            self.env
                                .insert_sym_noting(alias_key, Value::str(resolved_source));
                            self.env.insert_sym_noting(readonly_key, Value::FALSE);
                            self.lexicals.sigilless_alias_seen = true;
                        } else if let Some(source_name) = arg_sources
                            .as_ref()
                            .and_then(|names| names.get(positional_idx))
                            .and_then(|name| name.as_ref())
                            .cloned()
                        {
                            // Compile-time pseudo-variables (?CLASS, ?ROLE, ?PACKAGE, etc.)
                            // should NOT be re-resolved from the callee's env because the
                            // env may have already overwritten them (e.g., ?CLASS is set to
                            // the method's owner class). Use the argument value as-is.
                            //
                            // The per-routine magic names are the same hazard and were
                            // missing: this frame has ALREADY reset `$_` to Any and `$!`
                            // to Nil, and rebound `@_`/`%_` to its own arguments, before
                            // binding runs. So `f($_)` into a sigilless `\x` re-read the
                            // callee's freshly-blanked `_` and bound the Any type object
                            // — a plain `$x` param, which does not re-read, got the real
                            // value (`method m (K:D: Int \ch)` called as `$k.m($_)`).
                            //
                            // The re-read is for the *alias* only: `value` keeps
                            // whatever the VM evaluated at the callsite. Replacing
                            // it with the env entry made the parameter observe a
                            // STALE copy of the caller's variable whenever the
                            // live value lived in the caller's local slot and env
                            // still held the declaration-time one — `my Positional
                            // $a = <foo bar>; Mod::C.m($a)` bound the `Positional`
                            // type object to `\c`. The two named exceptions below
                            // were the same bug reached from other directions.
                            let is_compile_time_pseudo = source_name.starts_with('?');
                            let is_routine_reset_magic =
                                matches!(source_name.as_str(), "_" | "!" | "@_" | "%_");
                            let resolved_source =
                                self.resolve_sigilless_alias_source_name(&source_name);
                            // The caller's topic (`.&g`, a code-object call
                            // that passes `$_` by name only) is still a
                            // writable source once the binding above queued
                            // its exit writeback: the parameter keeps its own
                            // cell and copies back to the caller's `$_`, with
                            // no alias (the callee's `_` is its own topic).
                            // So is a slot-closed topic whose cell the
                            // parameter binds, with no writeback at all.
                            let topic_writeback = (source_name == "_"
                                && caller_topic_cell.is_some())
                                || rw_bindings
                                .iter()
                                .any(|(param, _)| *param == storage_name)
                                && (source_name == "_"
                                    // An `@`/`%` source is a named variable even when the
                                    // caller's local slot is not in the env yet (the first
                                    // call passing it on); it keeps its alias below so
                                    // `.VAR` of the parameter reflects the aggregate (#16937).
                                    || (!resolved_source.starts_with(['@', '%'])
                                        && self.env.get(&resolved_source).is_none()));
                            if topic_writeback {
                                self.env.remove_sym(alias_key);
                                self.env.insert_sym_noting(readonly_key, Value::FALSE);
                            } else if is_compile_time_pseudo || is_routine_reset_magic {
                                self.env.remove_sym(alias_key);
                                self.env.insert_sym_noting(readonly_key, Value::TRUE);
                            } else if self.env.get(&resolved_source).is_some()
                                || resolved_source.starts_with(['@', '%'])
                            {
                                self.env
                                    .insert_sym_noting(alias_key, Value::str(resolved_source));
                                self.env.insert_sym_noting(readonly_key, Value::FALSE);
                                self.lexicals.sigilless_alias_seen = true;
                            } else {
                                self.env.remove_sym(alias_key);
                                self.env.insert_sym_noting(readonly_key, Value::TRUE);
                            }
                        } else {
                            self.env.remove_sym(alias_key);
                            self.env.insert_sym_noting(readonly_key, Value::TRUE);
                        }
                    }
                    // A literal-value parameter (`sub f("a") {}`, `-> 'about' {}`)
                    // constrains the argument to equal that literal exactly, not
                    // merely share its type -- the type_constraint check above
                    // (inferred from the literal's own type when none is written)
                    // only got us this far. Multi-dispatch candidate selection
                    // already filters non-matching literal candidates before a
                    // winning candidate reaches this binder (see
                    // `args_matching.rs`), so this only fires for a genuinely
                    // unmatched literal: a direct (non-multi) call or a pointy
                    // block/closure, both of which reach here with no prior check.
                    if let Some(lit) = &pd.literal_value
                        && &value != lit
                    {
                        return Err(crate::runtime::utils::typecheck_binding_parameter_literal(
                            &lit.to_value(),
                            &value,
                        ));
                    }
                    // Wrap native integer values for sub parameter binding (overflow wrapping)
                    if let Some(constraint) = &pd.type_constraint {
                        if let Some(refused) =
                            self.types.native_store_unbox_refusal(constraint, &value)
                        {
                            return Err(refused);
                        }
                        value = wrap_native_int_for_binding(self, constraint, value)?;
                    }
                    // Untyped routine $ parameters default to Any, which
                    // rejects Junction (a direct subtype of Mu, not Any).
                    // A block parameter defaults to Mu and accepts it.
                    // Skip when a where constraint is present: the where clause
                    // handles the type checking, and junctions should be passed
                    // through to the where clause for proper checking.
                    // The invocant that a method literal did not write
                    // (`method { ... }`) is a `Mu`.
                    if pd.type_constraint.is_none()
                        && pd.where_constraint.is_none()
                        && !pd.block_param
                        && !pd.is_implicit_invocant()
                        && !pd.name.starts_with('@')
                        && !pd.name.starts_with('%')
                        && !pd.name.starts_with('&')
                        && !pd.slurpy
                        && !self.type_matches_value("Any", &value)
                    {
                        return Err(self
                            .typecheck_binding_parameter_failure(
                                &param_display_name(pd),
                                "Any",
                                &value,
                            )
                            .with_parameter_object(pd, Some(&*self)));
                    }
                    // Implicit Positional constraint: untyped @-sigiled parameters
                    // require the argument to be Positional (Array, List, etc.).
                    if pd.type_constraint.is_none()
                        && pd.name.starts_with('@')
                        && !pd.slurpy
                        && !self.type_matches_value("Positional", &value)
                    {
                        return Err(self
                            .typecheck_binding_parameter_failure(
                                &param_display_name(pd),
                                "Positional",
                                &value,
                            )
                            .with_parameter_object(pd, Some(&*self)));
                    }
                    // Implicit Associative constraint: untyped %-sigiled parameters
                    // require the argument to be Associative (Hash, Map, etc.).
                    if pd.type_constraint.is_none()
                        && pd.name.starts_with('%')
                        && !pd.slurpy
                        && !self.type_matches_value("Associative", &value)
                    {
                        return Err(self
                            .typecheck_binding_parameter_failure(
                                &param_display_name(pd),
                                "Associative",
                                &value,
                            )
                            .with_parameter_object(pd, Some(&*self)));
                    }
                    // Implicit Callable constraint: untyped &-sigiled parameters
                    // require the argument to be Callable (Sub, Block, etc.).
                    if pd.type_constraint.is_none()
                        && pd.name.starts_with('&')
                        && !pd.slurpy
                        && !self.type_matches_value("Callable", &value)
                    {
                        return Err(self
                            .typecheck_binding_parameter_failure(
                                &param_display_name(pd),
                                "Callable",
                                &value,
                            )
                            .with_parameter_object(pd, Some(&*self)));
                    }
                    if let Some((sig_params, sig_ret)) = &pd.code_signature
                        && !code_signature_matches_value(self, sig_params, sig_ret, &value)
                    {
                        return Err(self.signature_constraint_error(pd, sig_params, sig_ret, &value));
                    }
                    self.check_positional_param_where_constraint(
                        pd,
                        binding_name,
                        pd_name_sym(),
                        &value,
                        skip_constraint_recheck,
                        false,
                        false,
                    )?;
                    // Resolve type capture prefixes (e.g., `::T` → `Int`) so
                    // that the stored variable type constraint uses the
                    // concrete captured type name, not the raw `::T` token.
                    // Through the `try_` form, so a plain constraint (`Int`,
                    // `str`) with nothing to resolve keeps the borrow it
                    // arrived with instead of being copied to be compared and
                    // dropped -- the same split #8815 made on the type-check
                    // path, for the same reason.
                    let bound_type_constraint = bound_type_constraint.map(|tc| {
                        if let Some(captured_name) = crate::qualified::type_capture_name(&tc) {
                            std::borrow::Cow::Owned(self.resolved_type_capture_name(captured_name))
                        } else {
                            match self.try_resolved_type_capture_name(&tc) {
                                Some(resolved) => std::borrow::Cow::Owned(resolved),
                                None => tc,
                            }
                        }
                    });
                    if !pd.name.is_empty()
                        && !pd.is_type_only()
                        && !pd.is_bare_type_capture()
                    {
                        if pd.name.starts_with('%')
                            && let ValueView::Array(items, ..) = value.view()
                        {
                            let mut map = ValueMap::default();
                            for item in items.iter() {
                                if let ValueView::Pair(k, v) = item.view() {
                                    map.insert(k.clone(), v.clone());
                                }
                            }
                            self.bind_param_value_sym(
                                binding_name,
                                pd_name_sym(),
                                Value::hash(map),
                            );
                            self.bind_param_type_constraint_sym(
                                binding_name,
                                pd_name_sym(),
                                bound_type_constraint.as_deref(),
                            );
                            if let Some(sub_params) = &pd.sub_signature {
                                let target =
                                    self.env.get(binding_name).cloned().unwrap_or(Value::NIL);
                                self.bind_param_parts(pd, sub_params, &target)?;
                            }
                            // A fresh Hash built from pairs: not the caller's node.
                            if let Some(source_name) = alias_writeback_source.take() {
                                rw_bindings.push((storage_name.to_string(), source_name));
                            }
                            positional_idx += 1;
                            continue;
                        }
                        // Shape constraint check for array parameters
                        if let Some(shape_exprs) = &pd.shape_constraints {
                            self.check_shape_constraint(pd, &value, shape_exprs, args)?;
                        }
                        // Slice 2d: wrap a scalar-param array/hash in a shared cell
                        // so in-sub mutations (incl. `my @a := @$n`) propagate to
                        // the caller via the rw-writeback at return. Only an `@`/`%`
                        // source variable needs this: the fast paths copy the array
                        // out of the `@`-variable and detach it. A `$`-scalar source
                        // (`my $aref = [0]; f($aref)`) already shares the array by
                        // reference, so promoting it would wrongly turn `$aref` into
                        // a cell and break `$aref[0]++` (S06 named-parameters 68-69).
                        if scalar_container_share
                            && matches!(value.view(), ValueView::Array(..) | ValueView::Hash(..))
                            && let Some(source_name) = &source_name
                            && (source_name.starts_with('@') || source_name.starts_with('%'))
                            // ADR-19693 stage 4: a parameter that already holds
                            // the caller's own node shares every mutation, and
                            // a `$` parameter cannot replace it.
                            && !crate::value::identity::same_aggregate_node(
                                &value,
                                &unwrap_varref_value(raw_arg.clone()).deref_container(),
                            )
                        {
                            value = Value::container_ref_itemized(crate::gc::Gc::new(
                                crate::value::ContainerCell::new(value),
                            ));
                            rw_bindings.push((storage_name.to_string(), source_name.clone()));
                        }
                        // rw shared-cell binding: a scalar `is rw`/`is raw`
                        // parameter aliases the CALLER's container, so bind it to
                        // a shared `ContainerRef` cell rather than a value copy.
                        // Reuse the caller's live cell when its variable already
                        // holds one (an outer rw param's alias, a boxed captured
                        // lexical); otherwise box the (type-checked, coerced)
                        // value and install the cell under the caller's source
                        // name so the exit writeback and the call-site slot
                        // resync hand the caller the SAME cell. Body writes go
                        // through the cell, so every alias — wrapper param,
                        // callsame'd original's param, caller variable — observes
                        // one write (the wrap-chain relay no longer depends on
                        // same-name env-merge coincidence).
                        let had_cell_key = rw_shared_cell_key.is_some();
                        // The caller's own slot, promoted in place: the
                        // parameter is that container, and nothing goes into
                        // this frame's env under the caller's name.
                        if let Some(slot) = rw_caller_slot.take()
                            && let Some(cell_key) = rw_shared_cell_key.as_deref()
                            && let Some(cell) =
                                self.caller_slot_promote(cell_key, slot, &args[positional_idx])
                        {
                            crate::value::name_container_cell(&cell, cell_key);
                            value = Self::bound_container(cell);
                            rw_shared_cell_key = None;
                            // The parameter holds the caller's container, so
                            // a later `:=` from it binds that container. An
                            // alias to the caller's name would send it to a
                            // by-name lookup that this frame cannot answer.
                            self.env.remove_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym()));
                            // A sigilless parameter bound here is writable:
                            // the arms above may have marked it read-only for
                            // want of an env entry under the caller's name,
                            // and a nested call relaying it would then bind
                            // a read-only value (#19897).
                            if pd.sigilless {
                                self.env.insert_sym_noting(
                                    crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(pd_name_sym()),
                                    Value::FALSE,
                                );
                            }
                        }
                        if let Some(token) = rw_missing_element.take() {
                            value = token;
                            self.env.remove_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(pd_name_sym()));
                        }
                        if let Some(cell_key) = rw_shared_cell_key.take() {
                            let descriptor = cell_key.clone();
                            // ADR-0040 §9 states the `Proxy` boundary from the
                            // store side: a `Proxy` is FETCHed when it lands
                            // INSIDE a container. An `is rw`/`is raw` parameter
                            // is the other side of that boundary — it BINDS the
                            // caller's container, it does not store into one —
                            // so when the caller's variable holds a `Proxy` the
                            // parameter must bind that `Proxy`. Boxing the
                            // (already argument-FETCHed) value into a fresh cell
                            // instead did two wrong things at once: the body's
                            // `$x = 42` wrote the cell rather than firing the
                            // `Proxy`'s `STORE` (a silently dropped write), and
                            // installing that cell under the caller's name
                            // REPLACED the caller's `Proxy` binding with a plain
                            // container (`$p.VAR.^name` went `Proxy` -> `Scalar`).
                            // Deciding this here — from the container the
                            // parameter binds — is what the callee-name-keyed
                            // `skip_proxy_fetch` list at the call site cannot do.
                            // The caller's binding of the name lives in the caller's
                            // own frame: a same-named cell of an OLDER frame on the
                            // chain is another variable (ADR-12529, #16177).
                            let cell_key_sym = Symbol::intern(&cell_key);
                            if let Some(proxy) = self
                                .env
                                .get_sym_in_caller_frame(cell_key_sym)
                                .filter(|v| matches!(v.view(), ValueView::Proxy { .. }))
                                .cloned()
                            {
                                // The Proxy is the caller's container: the
                                // body's writes fire its STORE, so there is
                                // nothing to write back by name at exit.
                                rw_bindings.retain(|(param, _)| param != storage_name.as_ref());
                                value = proxy;
                            } else {
                                // A slot-closed `for` topic keeps the element's
                                // cell in its caller slot, not under env `_`.
                                // The call-site descriptor names that slot;
                                // use it before a same-named outer env binding.
                                let existing = caller_topic_cell.clone().or_else(|| {
                                        self.env
                                            .get_sym_in_caller_frame(cell_key_sym)
                                            .filter(|v| {
                                                matches!(v.view(), ValueView::ContainerRef(_))
                                            })
                                            .cloned()
                                    });
                                // A free variable of the calling code (the
                                // compiler proved it is not one of its locals)
                                // lives only in that captured cell: the
                                // parameter binds it, so there is no slot to
                                // resync and nothing to write back by name.
                                // An upvalue read hands the value over with
                                // no `VarRef` at all; its by-name descriptor
                                // carries no slot either (ADR-19693 D1's
                                // `Captured` source).
                                let source_has_no_slot = match args[positional_idx].varref_slot() {
                                    Some(slot) => slot == u32::MAX,
                                    None => !arg_source_slots.contains_key(&cell_key_sym),
                                };
                                if existing.is_some()
                                    && caller_topic_cell.is_none()
                                    && source_has_no_slot
                                {
                                    rw_bindings.retain(|(param, _)| param != storage_name.as_ref());
                                }
                                value = match existing {
                                    Some(cell) => cell,
                                    // A sigilless caller variable (`my \hit = ...`)
                                    // owns no Scalar: unless it already holds a
                                    // cell, binding the parameter to it must not
                                    // mint one and install it under the caller's
                                    // name -- a later `=:=` on the parameter would
                                    // compare a container Rakudo does not have
                                    // (Monad's `absent(hit)`, racing with threads).
                                    None if cell_key.starts_with(crate::runtime::term_names::TERM_PREFIX)
                                        && !value.is_container_ref() =>
                                    {
                                        value
                                    }
                                    None => {
                                        let fresh = !matches!(value.view(), ValueView::ContainerRef(_));
                                        let cell = if fresh {
                                            Value::container_ref(crate::gc::Gc::new(
                                                crate::value::ContainerCell::new(value),
                                            ))
                                        } else {
                                            value
                                        };
                                        // A cell minted here for a caller variable
                                        // that never had one (a free variable a
                                        // closure only reads, an unpromoted local)
                                        // tells an integer atomic that the variable
                                        // was untyped (#12007).
                                        if fresh {
                                            let root = self.resolve_alias_root(&cell_key);
                                            self.mark_fresh_cell_declared_untyped(&cell, &root);
                                            let arg = &args[positional_idx];
                                            let slot = Self::arg_source_slot(arg, Some(&root), &arg_source_slots);
                                            self.carry_caller_descriptor(&cell, &root, slot, arg);
                                        }
                                        self.env.insert(cell_key, cell.clone());
                                        cell
                                    }
                                };
                                // The parameter IS the caller's container,
                                // whose descriptor names the caller's variable
                                // (`$x.VAR.name` is `$a`, #11196).
                                crate::value::name_container_cell(&value, &descriptor);
                                // Not the cell its closures share the binding
                                // through, which a `:=` of the parameter
                                // would rebind.
                                value = Self::bound_container(value);
                            }
                        }
                        // Plain `$` params are item bindings (raku: `f([1,2])`
                        // binds `$v` as `$[1, 2]`); rw/raw cells and sigilless
                        // params pass through untouched (a ContainerRef has no
                        // Array view, so the itemize helper is a no-op on it).
                        // An `is rw`/`is raw` parameter handed a bare `Proxy`
                        // (a container-returning routine's result such as
                        // `Attribute.get_value`, no caller variable to alias)
                        // binds that Proxy, not the value the type check
                        // FETCHed from it: `$p = ...` in the body must fire its
                        // STORE (RedX::HashedPassword's `deflate(Str $p is raw)`).
                        let value = if (is_rw || is_raw) && !had_cell_key {
                            let proxy = unwrap_varref_value(args[positional_idx].clone());
                            let proxy = if proxy.is_proxy_value() {
                                proxy
                            } else {
                                proxy.deref_container()
                            };
                            if proxy.is_proxy_value() { proxy } else { value }
                        } else {
                            value
                        };
                        let value = self.itemize_plain_scalar_param(pd, value);
                        // A dynamic variable is not boxed into a shared cell
                        // here, but the parameter still aliases its container,
                        // whose descriptor names it (`.VAR.name`, #11196; Tee's
                        // `Tee($file, my $*OUT)` keys on it).
                        // The parameter's own cell carries that name; the
                        // caller's variable is untouched (writes reach it
                        // through the rw writeback, as before) -- installing a
                        // cell under the dynamic name would leak past `temp`.
                        let value = match dynamic_source.take() {
                            Some(src) if !value.is_proxy_value() => {
                                let cell = if value.is_container_ref() {
                                    value
                                } else {
                                    value.into_container_ref()
                                };
                                crate::value::name_container_cell(&cell, &format!("${src}"));
                                cell
                            }
                            _ => value,
                        };
                        let assigned = self.attributive_param_value(binding_name, value)?;
                        self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                        // Judged on what the bind actually stored: it may still
                        // re-home the value (an object hash's key type).
                        // A body that applies `does` to the parameter
                        // reblesses it into a new Mixin value: that one still
                        // reaches the caller through the writeback (ADR-14144).
                        if alias_writeback_source.is_some()
                            && !pd.is_does_target()
                            && self.env.get(binding_name).is_some_and(|bound| {
                                crate::value::identity::same_aggregate_node(
                                    bound,
                                    &unwrap_varref_value(raw_arg.clone()).deref_container(),
                                )
                            })
                        {
                            alias_writeback_source = None;
                        }
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            bound_type_constraint.as_deref(),
                        );
                    }
                    if let Some(source_name) = alias_writeback_source {
                        rw_bindings.push((storage_name.to_string(), source_name));
                    }
                    // The rw/raw/sigilless twin: a parameter holding its root
                    // `@`/`%` variable's own node shares every store, `v = LIST`
                    // included (`@a.STORE(LIST)` in place), so its writeback
                    // entries are dropped.
                    if raw_aggregate_root
                        && !pd.is_does_target()
                        && self.env.get(storage_name.as_ref()).is_some_and(|bound| {
                            crate::value::identity::same_aggregate_node(
                                bound,
                                &unwrap_varref_value(raw_arg.clone()).deref_container(),
                            )
                        })
                    {
                        rw_bindings.retain(|(param, _)| param != storage_name.as_ref());
                    }
                    if let Some(sub_params) = &pd.sub_signature {
                        let target = self
                            .env
                            .get(storage_name.as_ref())
                            .cloned()
                            .unwrap_or_else(|| args[positional_idx].clone());
                        self.bind_param_parts(pd, sub_params, &target)?;
                    }
                    positional_idx += 1;
                } else if let Some(default_expr) = &pd.default {
                    let value = match self.take_matched_default(pd, skip_constraint_recheck) {
                        Some(value) => value,
                        None => self.eval_param_default(pd, default_expr)?,
                    };
                    let mut value = self.checked_default_param_value(pd, value)?;
                    if pd.binds_default_container() {
                        let writable = super::is_default_container(&value);
                        if pd.sigilless {
                            self.note_sigilless_default(pd_name_sym(), writable);
                        } else if !writable {
                            raw_nonlvalue_params.push(pd.name.clone());
                        }
                    }
                    if pd.traits.iter().any(|t| t == "copy") {
                        value = self.param_container_copy(&pd.name, value)?;
                    }
                    // `sub f($x where { ... } = 3)`: the post-constraint applies
                    // to the default too (rakudo rejects the reverse spelling,
                    // `$x = 3 where { ... }`, at compile time).
                    self.check_positional_param_where_constraint(
                        pd,
                        binding_name,
                        pd_name_sym(),
                        &value,
                        skip_constraint_recheck,
                        false,
                        false,
                    )?;
                    if let Some(captured_name) = pd.captured_type_name() {
                        self.bind_type_capture(captured_name, &value);
                    }
                    if !pd.name.is_empty() && !pd.is_bare_type_capture() {
                        // A `$` parameter's default is an item binding, like a
                        // supplied argument: `sub f($a = [])` binds `$[]`, a
                        // single subscript key rather than a slice.
                        let value = self.itemize_plain_scalar_param(pd, value);
                        let assigned = self.attributive_param_value(binding_name, value)?;
                        self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                    }
                    if let Some(sub_params) = &pd.sub_signature {
                        let target = self.env.get(binding_name).cloned().unwrap_or(Value::NIL);
                        self.bind_param_parts(pd, sub_params, &target)?;
                    }
                } else if !pd.optional_marker && !pd.name.is_empty() {
                    // Positional parameter with no default and no `?` marker is required.
                    return Err(missing_positional_error(param_defs, args, bind_self_lexical));
                } else if pd.optional_marker || !pd.name.is_empty() {
                    // Optional parameters use typed empties/type objects when omitted.
                    let value = self.omitted_optional_param_value(pd);
                    self.check_omitted_optional_value(pd, &value)?;
                    if omitted_raw_is_value(pd) {
                        raw_nonlvalue_params.push(pd.name.clone());
                    }
                    // An omitted optional still runs its `where` post-constraint,
                    // against the type object it would bind (#8089). An anonymous
                    // optional (`$? where { $*KERNEL.bits == 64 }`) binds nothing
                    // but is checked all the same -- that is its whole purpose.
                    self.check_positional_param_where_constraint(
                        pd,
                        binding_name,
                        pd_name_sym(),
                        &value,
                        skip_constraint_recheck,
                        false,
                        true,
                    )?;
                    if let Some(captured_name) = pd.captured_type_name() {
                        self.bind_type_capture(captured_name, &value);
                    }
                    if !pd.name.is_empty() {
                        let assigned = self.attributive_omitted_value(binding_name, value)?;
                        self.bind_pd_value_sym(pd, binding_name, pd_name_sym(), assigned);
                        self.bind_param_type_constraint_sym(
                            binding_name,
                            pd_name_sym(),
                            self.param_container_type(pd).as_deref(),
                        );
                    }
                    if let Some(parts) = &pd.sub_signature {
                        self.bind_param_parts(pd, parts, &Value::real_array(Vec::new()))?;
                    }
                }
            }
        }
        // Check for unexpected named arguments when no hash/capture slurpy is present
        let has_hash_slurpy = param_defs
            .iter()
            .any(|pd| pd.slurpy && (pd.name.starts_with('%') || (pd.sigilless && !pd.onearg)));
        // Only skip for positional sub-signatures (unpacking dispatch), not named renaming
        let has_positional_sub_sig = param_defs
            .iter()
            .any(|pd| !pd.named && pd.sub_signature.is_some());
        if !has_hash_slurpy && !has_positional_sub_sig {
            for arg in plain_args.iter() {
                let arg = unwrap_varref_value(arg.clone());
                if let ValueView::Pair(key, _) = arg.view() {
                    // Check if this named arg was consumed by a named param or colon placeholder
                    let consumed = param_defs.iter().any(|pd| {
                        if named_param_consumes_key(pd, key.as_str()) {
                            return true;
                        }
                        // Also check inner named aliases from sub-signatures,
                        // descending a nested alias chain (`:variety(:style(...))`)
                        // so a caller key at any level is recognized.
                        if pd.named_alias
                            && let Some(sub_params) = &pd.sub_signature
                            && nested_named_alias_has_key(sub_params, key.as_str())
                        {
                            return true;
                        }
                        false
                    });
                    if !consumed {
                        return Err(RuntimeError::new(format!(
                            "Unexpected named argument '{}' passed",
                            key
                        )));
                    }
                }
                // Note: ValuePair is a positional pair (e.g. from parenthesized (:a(3))),
                // so it's NOT treated as a named argument.
            }
        }
        // Mark parameters as readonly unless they have `is rw`, `is copy`, or `is raw` traits.
        // Sigilless params (\x) are always writable (they are raw aliases).
        // For `is raw` with non-lvalue args, also mark readonly.
        for (param_idx, pd) in param_defs.iter().enumerate() {
            if pd.name.is_empty() || pd.is_type_only() || pd.is_parens() {
                continue;
            }
            if pd.sigilless {
                continue; // Sigilless params are raw aliases, always writable
            }
            // Attribute-binding params ($!attr, $.attr, and the `&!code`
            // spelling, which keeps its sigil in the name) are always writable.
            if pd.name.starts_with('!')
                || pd.name.starts_with('.')
                || pd.name.starts_with("&!")
                || pd.name.starts_with("&.")
            {
                continue;
            }
            let has_mutable_trait = pd
                .traits
                .iter()
                .any(|t| t == "rw" || t == "copy" || t == "raw");
            // Plain `@`/`%` params are NOT readonly the way `$` params are: the
            // bound container is writable (element/whole-container assignment and
            // `.push` are allowed and propagate to the caller); only `:=`
            // rebinding is forbidden. So keep `$` scalar params readonly but let
            // array/hash params through. (`@!attr`/`%.attr` twigil params are
            // attribute binds, already skipped above.)
            let is_container_param = pd.name.starts_with('@') || pd.name.starts_with('%');
            if !is_container_param {
                let binding_name = if pd.declares_self_lexical() {
                    crate::env::LEX_SELF
                } else {
                    pd.name.as_str()
                };
                // One Symbol for both arms below (#7736), from the callee's baked
                // table when there is one (#7766).
                let pd_name_sym = if binding_name == pd.name {
                    baked_param_name_sym(baked_name_syms, param_idx, pd)
                        .unwrap_or_else(|| Symbol::intern(binding_name))
                } else {
                    Symbol::intern(binding_name)
                };
                if raw_nonlvalue_params.contains(&pd.name)
                    || raw_aggregate_params.contains(&pd.name)
                {
                    self.lexicals.mark_readonly_sym_with(pd_name_sym, ReadonlyKind::Immutable);
                } else if !has_mutable_trait {
                    self.lexicals.mark_readonly_sym_with(
                        pd_name_sym,
                        crate::vm::vm_scalar_param_bind::readonly_kind_for_bind(
                            self.resolve_param_bind(crate::vm::vm_scalar_param_bind::scalar_param_bind(pd), pd),
                        ),
                    );
                } else {
                    // Writable `is copy`/`is rw`/`is raw` scalar param: the
                    // readonly set is keyed by bare name and shared across frames,
                    // so a caller's same-named readonly param (e.g. an outer `$d`)
                    // would otherwise leak in and make this writable param appear
                    // readonly. Drop the mark; the surrounding call path restores
                    // the caller's readonly state via `restore_readonly_vars`.
                    self.lexicals.unmark_readonly_sym(pd_name_sym);
                }
            } else if !self.lexicals.readonly_vars.borrow().is_empty() {
                // The same leak for a fresh, writable `@`/`%` param: an outer
                // same-named immutable binding (`my @names is List` in a
                // module or role body) made `sub EXPORT(*@names) { @names ||=
                // ... }` silently unassignable. Journaled, so the frame's exit
                // restores the outer mark. A sigilled `@`/`%` name is its own
                // storage name, so the callee's baked symbol is the key.
                match baked_param_name_sym(baked_name_syms, param_idx, pd) {
                    Some(sym) if !pd.declares_self_lexical() => {
                        self.lexicals.unmark_readonly_sym(sym)
                    }
                    _ => self.lexicals.unmark_readonly(&pd.name),
                }
            }
        }
        // Rakudo's container-descriptor `.name` for `@`/`%` parameters
        // (`@kh.VAR.name`) is the name of the container the param aliases: the
        // caller's `my @x` (named by its declaration), an attribute (named
        // here, see `Value::name_attribute_container`), or "element" for every
        // unnamed one (unsupplied default, literal argument, slurpy, `is copy`).
        // Text::CSV's `method CSV` gates its whole out/headers defaulting on
        // `@kh.VAR.name ne "element"` (its rakudo#2483 workaround). The name
        // lives on the container, so the `.VAR` reflector reads it there.
        for (param_idx, pd) in param_defs.iter().enumerate() {
            if !(pd.name.starts_with('@') || pd.name.starts_with('%'))
                || pd.name[1..].starts_with(['!', '.'])
            {
                continue;
            }
            let is_copy = pd.traits.iter().any(|t| t == "copy");
            let source = (!is_copy)
                .then(|| {
                    rw_bindings
                        .iter()
                        .chain(container_param_sources.iter())
                        .find_map(|(name, src)| {
                            (name == &pd.name && (src.starts_with('@') || src.starts_with('%')))
                                .then(|| src.clone())
                        })
                })
                .flatten();
            // A sigilled `@`/`%` name is its own storage name, so the callee's
            // baked symbol is the env key.
            let name_sym = match baked_param_name_sym(baked_name_syms, param_idx, pd) {
                Some(sym) if !pd.sigilless => sym,
                _ => Symbol::intern(&pd.name),
            };
            if let Some(bound) = self.env.get_mut_sym(name_sym) {
                bound.name_attribute_container(source.as_deref());
            }
        }
        self.fold_rw_writeback_slots(&rw_bindings, &arg_source_slots);
        Ok(rw_bindings)
    }
}

/// Whether the omitted `$` parameter `pd`, which has no default, is an `is raw`
/// one: it binds a bare type object, with no container behind it, and is
/// read-only.
// Cost: O(t), t = traits.
fn omitted_raw_is_value(pd: &ParamDef) -> bool {
    pd.traits.iter().any(|t| t == "raw")
        && !pd.name.starts_with(['@', '%', '&'])
}

/// Evaluate a named parameter's `where` constraint against its currently
/// bound value (already stored in `env` under its binding key). The constraint is
/// checked whether the value was supplied, defaulted, or fell back to the
/// type object for an unsupplied optional named param.
/// The name the parameter's value is actually stored under. For a plain
/// named param that is `pd.name`; for a rename param (`:min(:$minutes)`,
/// `:version($)`) the value lives under the innermost leaf variable
/// (`minutes`, `__ANON_STATE#`) because the alias/param names are
/// caller-facing keys only and are never bound as body variables.
pub(super) fn rename_leaf_value_name(pd: &ParamDef) -> Option<String> {
    if !pd.named_alias {
        return None;
    }
    let mut sub = pd.sub_signature.as_ref()?;
    loop {
        let child = sub.first()?;
        match &child.sub_signature {
            Some(next) => sub = next,
            None => return Some(child.name.clone()),
        }
    }
}

/// Build the runtime error used when an anonymous `where` predicate does
/// not accept its bound value. Keep this in the binder rather than in the
/// call-site formatter: the binder still has the actual value needed for
/// Raku's `got TYPE (gist)` text.
/// `omitted` marks an unpassed optional whose implicit default was what
/// the constraint rejected; Rakudo then explains that in the message.
fn parameter_where_binding_error(
    pd: &ParamDef,
    value: &Value,
    omitted: bool,
    interp: Option<&Interpreter>,
) -> RuntimeError {
    let err = crate::runtime::utils::typecheck_binding_parameter_where(
        &param_display_name(pd),
        value,
    )
    .with_parameter_object(pd, interp.map(|i| i as _));
    if omitted {
        err.with_omitted_optional_note()
    } else {
        err
    }
}

/// Whether `err` says that an argument does not fit its parameter's type.
// Cost: O(1).
fn is_parameter_type_error(err: &RuntimeError) -> bool {
    err.exception.as_deref().is_some_and(|ex| {
        matches!(ex.view(), ValueView::Instance { class_name, .. }
            if crate::sym_in!(
                class_name,
                "X::TypeCheck::Binding::Parameter" | "X::Parameter::InvalidConcreteness"
            ))
    })
}

/// Whether `err` is the bind's complaint about a required named parameter.
// Cost: O(1).
fn is_missing_named(err: &RuntimeError) -> bool {
    err.message.starts_with("Required named parameter")
}

/// Whether `pd` takes one positional argument, which the call must pass.
// Cost: O(1).
fn takes_required_positional(pd: &ParamDef) -> bool {
    takes_one_positional(pd) && pd.default.is_none() && !pd.optional_marker
}

/// Whether `pd` takes at most one positional argument.
// Cost: O(1).
fn takes_one_positional(pd: &ParamDef) -> bool {
    !pd.named && !pd.slurpy && !pd.double_slurpy && !pd.onearg && !pd.name.starts_with(':')
}

/// Whether `args` end before the last required positional parameter.
// Cost: O(p + a), p = parameters, a = arguments.
fn lacks_required_positional(param_defs: &[ParamDef], args: &[Value]) -> bool {
    let needed = param_defs
        .iter()
        .filter(|pd| takes_one_positional(pd))
        .enumerate()
        .filter(|(_, pd)| {
            takes_required_positional(pd) && !pd.name.is_empty() && !pd.is_capture_subsignature()
        })
        .last()
        .map_or(0, |(i, _)| i + 1);
    needed > 0 && args.iter().filter(|a| !is_pair_arg(a)).count() < needed
}

/// The "Too few positionals" error for a call whose `args` do not reach every
/// required positional parameter.
// Cost: O(p + a), p = parameters, a = arguments.
fn missing_positional_error(
    param_defs: &[ParamDef],
    args: &[Value],
    is_method: bool,
) -> RuntimeError {
    // A method's count includes its invocant (#14565).
    let invocant = usize::from(is_method);
    let total = param_defs.iter().filter(|p| takes_one_positional(p)).count();
    let required = param_defs.iter().filter(|p| takes_required_positional(p)).count();
    let got = args.iter().filter(|a| !is_pair_arg(a)).count();
    // A positional slurpy lifts the upper bound.
    let unbounded = param_defs
        .iter()
        .any(|p| p.onearg || (p.slurpy && (!p.name.starts_with('%') || p.sigilless)));
    RuntimeError::new(super::arity_message::too_few_positionals(
        required + invocant,
        (!unbounded).then_some(total + invocant),
        got + invocant,
    ))
}

/// The "Too many positionals" error for a call that passes more positional
/// arguments than the signature takes, when no slurpy or positional
/// sub-signature can absorb them.
// Cost: O(p + a), p = parameters, a = arguments.
pub(crate) fn surplus_positional_error(
    param_defs: &[ParamDef],
    plain_args: &[Value],
    is_method: bool,
) -> Option<RuntimeError> {
    let has_array_slurpy = param_defs
        .iter()
        .any(|pd| pd.onearg || (pd.slurpy && (!pd.name.starts_with('%') || pd.sigilless)));
    let has_capture_sub_sig = param_defs
        .iter()
        .any(|pd| !pd.named && pd.is_capture_subsignature());
    if has_array_slurpy || has_capture_sub_sig {
        return None;
    }
    let positional_param_count = param_defs
        .iter()
        .filter(|pd| !pd.named && !pd.slurpy && !pd.onearg)
        .count();
    let positional_arg_count = plain_args
        .iter()
        .filter(|a| !is_pair_arg(a))
        .count();
    (positional_arg_count > positional_param_count).then(|| {
        // A method's count includes its invocant (#14565).
        let invocant = usize::from(is_method);
        let expected = positional_param_count + invocant;
        let required = param_defs
            .iter()
            .filter(|pd| {
                !pd.named
                    && !pd.slurpy
                    && !pd.onearg
                    && pd.default.is_none()
                    && !pd.optional_marker
            })
            .count();
        RuntimeError::new(super::arity_message::too_many_positionals(
            required + invocant,
            expected,
            positional_arg_count + invocant,
        ))
    })
}

/// Whether the parameter `pd` takes the named argument `key`: a named
/// parameter of that name, bare or behind a sigil/twigil (`:@l` is `@l`,
/// `:@*A` answers to `A`), or a colon placeholder of any sigil (`$:key`, `@:key`).
/// Compared by prefix, so checking a call's named arguments allocates
/// nothing (it used to build eight candidate names per parameter).
// Cost: O(len(name)).
fn named_param_consumes_key(pd: &ParamDef, key: &str) -> bool {
    let name = pd.name.as_str();
    if key.is_empty() {
        return pd.named && crate::ast::is_anonymous_param_name(name);
    }
    [":", "@:", "%:", "&:"]
        .iter()
        .any(|prefix| name.strip_prefix(prefix) == Some(key))
        || (pd.named && crate::ast::named_param_external_key(name) == key)
}

/// The parameter a named argument's declared type is checked as. A named
/// alias `Int :f(:@foo)` is named for its sigil-less key (`f`) while its
/// sigil lives on the alias, so its type is checked as the `@foo` the body
/// binds (the element type of a Positional), not against the whole value
/// (#21287). Every other parameter is checked as itself.
// Cost: O(1), plus one ParamDef clone for an aliased `@`/`%` named parameter.
fn named_alias_type_check_param(pd: &ParamDef) -> std::borrow::Cow<'_, ParamDef> {
    let alias = pd.sigil_carrying_name();
    if alias != pd.name && alias.starts_with(['@', '%']) {
        let mut checked = pd.clone();
        checked.name = alias.to_string();
        return std::borrow::Cow::Owned(checked);
    }
    std::borrow::Cow::Borrowed(pd)
}

/// The key of the array parameter `name`, which may be written without its sigil.
// Cost: O(|name|).
fn array_key(name: &str) -> String {
    if name.starts_with('@') {
        name.to_string()
    } else {
        format!("@{name}")
    }
}

/// [`Interpreter::slurpy_item`] of an argument that holds no `Proxy`.
// Cost: O(1).
pub(crate) fn read_slurpy_item(value: Value) -> Value {
    if value.is_hash_entry_ref_value() {
        value.hash_entry_read()
    } else {
        value.into_deref()
    }
}

/// `value` as the element of a `+@a` or `**@a`
/// ([`Interpreter::assigned_slurpy_item`]).
// Cost: O(1).
fn assigned_item(value: Value) -> Value {
    if value.is_nil() {
        return Value::package(crate::sym!("Any"));
    }
    value.itemize_for_element_store()
}

/// [`Interpreter::assigned_slurpy_item`] of an argument that holds no `Proxy`.
// Cost: O(1).
pub(crate) fn read_assigned_slurpy_item(value: Value) -> Value {
    assigned_item(read_slurpy_item(value))
}
