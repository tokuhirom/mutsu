use super::*;
use crate::env::Env;
use crate::runtime::map_grep_plan::{InlineLoopKind, MapGrepPlanSlot, holds_element_containers};
use crate::runtime::resolution_grep_loop::{LoopFeed, LoopSource};
use crate::value::{PullOut, SubData};
use crate::core_ext::MapGrepPlanSlotMapGrepPlanExt;
use crate::core_ext::MapGrepPlanSlotSourceExt;

/// A matcher callback runs in a nested register scope, but a regex match is
/// visible through the caller's routine-scoped `$/.`  The shared env mirror is
/// not enough when that variable has a compiled local slot, so refresh the
/// current bytecode frame's match slots after publishing the value.
pub(crate) fn writeback_current_match_locals(vm: &mut Interpreter) {
    if vm.current_code == 0 {
        return;
    }
    // SAFETY: current_code is maintained by the VM as the address of the live
    // ancestor CompiledCode for the synchronous call tree.
    let code = unsafe { &*(vm.current_code as *const CompiledCode) };
    vm.writeback_match_locals(code, &std::collections::HashSet::new());
}

/// The set a frame vouches for so a closure created inside it inherits
/// authoritative (overwrite) capture (runtime transitive vouching — see
/// `Interpreter::frame_authoritative`): the block's own `authoritative_free_vars`
/// plus the inherited-authoritative names it carries in `authoritative_captures`.
/// Both are never-written by construction, so propagating them is always sound —
/// unlike loop `owned_captures`, which may be concurrently-mutated shared cells
/// and are deliberately NOT included (a reader thread would freeze a stale
/// snapshot — `roast/S17-lowlevel/lock.t`'s condition-variable busy-wait). Set on
/// `vm.frame_authoritative` before each inline map/grep iteration; the inline fast
/// path re-compiles the block body, so the fresh copy would otherwise lack the
/// enclosing frame's compile-time `propagate_authoritative_down`.
pub(crate) fn frame_authoritative_set(
    cc: &CompiledCode,
    authoritative_captures: &[crate::symbol::Symbol],
    own_cell_captures: &[crate::symbol::Symbol],
) -> Vec<crate::symbol::Symbol> {
    let mut fa = cc.authoritative_free_vars.clone();
    fa.extend(authoritative_captures.iter().copied());
    // Live cells owned by an enclosing routine: vouched only against the
    // package-body `my` store, see `SubData::own_cell_captures`.
    fa.extend(own_cell_captures.iter().copied());
    fa
}

/// Does this callable's `$_` stay at the caller's topic instead of being
/// topicalized to the element a map/grep/first loop is visiting?
///
/// Any block with an explicit signature binds the element to its parameters,
/// NOT to `$_`; its `$_` is a lexical reference to the enclosing topic. This
/// covers pointy blocks (`-> $c { $c eq $_ }` — the CookieJar uniqueness-check
/// shape), placeholder blocks (`{ $^x ~ $_ }`), and a WhateverCode whose body
/// references `$_` (`*.new($_)` compiles its `*` to a synthetic `__wc_N`
/// param; S02 "no scoping issues when using topic variables":
/// `do { $_ = 42; (Int).map(*.new($_)) }` -> `Int.new(42)`). All verified
/// against rakudo: `for "o" { <a b>.map(-> $c { $c ~ $_ }) }` is
/// `("ao", "bo")`.
///
/// Only a block whose parameter IS the implicit `_` topicalizes the element —
/// a bare `{ $_ }` block, or a plain `*.abs` WhateverCode (no `$_` in the
/// body), which keeps `_` as its placeholder param.
pub(crate) fn block_keeps_outer_topic(data: &SubData) -> bool {
    !data.params.is_empty() && !data.params.iter().any(|p| p == "_")
}

/// Whether the block's body declares a named `sub`. Each call of the block
/// makes a fresh closure for it, and a sibling closure that escapes the call
/// must keep calling the routine of ITS call. The batched inline loops run
/// every element in one scope, where the name resolves to the last element's
/// routine, so such a block takes the full per-element call path (#22081).
/// So does one that declares an enum, in a nested block too: its keys mean
/// that enum only after the declaration, on every call.
// Cost: O(n + d), n = top-level statements of the body, d = declarations in its
// code.
pub(crate) fn sub_declares_named_routines(data: &SubData) -> bool {
    crate::compiler::Compiler::stmts_declare_named_routines(&data.body)
        || data.compiled_code.as_ref().is_some_and(|code| {
            code.stmt_pool
                .iter()
                .any(|s| matches!(s, crate::ast::Stmt::EnumDecl { .. }))
        })
}

/// Whether the block declares what it returns (`-> $x --> Str { ... }`). The
/// value of each call is checked, coerced or replaced (`--> 5`) as the call
/// ends, which the inline loops, running the body alone, do not do.
// Cost: O(1) avg.
pub(crate) fn sub_declares_return(data: &SubData) -> bool {
    data.env
        .get_sym(crate::symbol::well_known::return_type())
        .is_some()
}

/// Whether the block's own bytecode reads `&?BLOCK`, or it (or a closure nested
/// in it) reads `&?ROUTINE`. The batched inline loops run the body without the
/// call machinery that installs the `&?BLOCK` self-reference and the frame
/// `&?ROUTINE` is answered from, so such a block must take the full
/// per-element call path. So does one that names a scope around it
/// (`OUTER::<$x>`): the loops compile the body again, away from its scopes.
// Cost: O(n), n = opcodes in the block body (a nested closure has its own code).
pub(crate) fn sub_reads_block_var(data: &SubData) -> bool {
    let Some(cc) = data.compiled_code.as_ref() else {
        return false;
    };
    cc.reads_routine_magical
        || cc.names_enclosing_scope
        // The routine `samewith` means is pushed by the call as well.
        || cc.uses_samewith
        || cc.ops.iter().any(|op| {
        crate::opcode::CompiledCode::op_code_var_read_const_idx(op).is_some_and(|idx| {
            matches!(
                cc.constants.get(idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if s.as_str() == "?BLOCK"
            )
        })
    })
}

/// A carrier Sub delegates its behaviour through env markers instead of its
/// own body: an `.assuming` routine wrapper (`__mutsu_routine_name`), a
/// composed callable (`__mutsu_compose_left`/`right`), or the multi-candidate
/// dispatcher built by `resolve_code_var` for a proto-less `&some-multi`
/// (`__mutsu_multi_dispatch_candidates`). Its `data.body` is empty, so any
/// fast path that compiles the body inline would silently evaluate to the
/// topic; such Subs must always go through `call_sub_value`, which resolves
/// the markers.
// Cost: O(1), five env probes by pre-interned key.
pub(crate) fn sub_is_call_carrier(data: &SubData) -> bool {
    use crate::symbol::wk;
    debug_assert_eq!(
        wk::identity_callable_marker().as_str(),
        crate::runtime::utils::IDENTITY_CALLABLE_MARKER
    );
    data.env.contains_key_sym(wk::routine_name_marker())
        || data.env.contains_key_sym(wk::compose_left_marker())
        || data.env.contains_key_sym(wk::identity_callable_marker())
        || data.env.contains_key_sym(wk::multi_dispatch_candidates())
        || data.env.contains_key_sym(wk::assuming_callee_marker())
}

/// Whether a map/grep callback is a routine (`sub`), whose `return` ends that
/// call with the returned value. The inline fast path runs the body as a bare
/// block, so such a callback has to take the real call path. A WhateverCode
/// cannot contain `return`, and a placeholder block (`{ $^x.value }`) is a
/// Block even though its compile flags `is_routine`. A body-less routine Sub
/// (plan-derived, ADR-0019 C6e-3) carries only bytecode, which only the call
/// path dispatches.
// Cost: O(b), b = statements of the body (the placeholder scan).
pub(crate) fn callback_is_routine(data: &SubData) -> bool {
    (!data.is_bare_block
        && data.compiled_code.as_ref().is_some_and(|cc| cc.is_routine)
        && !sub_is_whatever_code(data)
        && crate::ast::collect_placeholders_shallow(&data.body).is_empty())
        || (data.body.is_empty() && data.compiled_routine.is_some())
}

/// Whether `data` is tagged as a WhateverCode (`__mutsu_callable_type`).
// Cost: O(1).
pub(crate) fn sub_is_whatever_code(data: &SubData) -> bool {
    matches!(
        data.env.get_sym(crate::symbol::wk::callable_type()).map(Value::view),
        Some(ValueView::Str(kind)) if kind.as_str() == "WhateverCode"
    )
}

/// Bind `$_`/`_` for one iteration of a batched map/grep/first loop.
///
/// For a `$_`-referencing WhateverCode the topic is held at `outer_topic` for
/// every iteration (re-set, so a prior iteration's tail value cannot leak into
/// the next one's `$_`); otherwise the element is the topic.
/// See [`block_keeps_outer_topic`].
pub(crate) fn bind_loop_topic(
    env: &mut Env,
    item: &Value,
    keeps_outer_topic: bool,
    outer_topic: &Option<Value>,
) {
    let underscore = crate::symbol::wk::topic();
    let dollar_topic = crate::symbol::wk::topic_sigiled();
    if keeps_outer_topic {
        match outer_topic {
            Some(t) => {
                env.insert_sym(underscore, t.clone());
                env.insert_sym(dollar_topic, t.clone());
            }
            None => {
                env.remove_sym(underscore);
                env.remove_sym(dollar_topic);
            }
        }
    } else {
        env.insert_sym(underscore, item.clone());
        env.insert_sym(dollar_topic, item.clone());
    }
}

/// A callback parameter with no declaration that binds a value of its own: a
/// `$x`, and not the `_` of a WhateverCode, which is the element itself.
// Cost: O(1).
fn names_scalar_param(name: &str) -> bool {
    name != "_" && !name.starts_with(['@', '%', '&', '\\'])
}

/// Whether a parameter that takes `item` itself gets a value it cannot write.
// Cost: O(1).
fn binds_as_value(item: &Value) -> bool {
    item.is_readonly_cell()
        || !(item.is_container_ref()
            || item.is_proxy_value()
            // An element that does not exist yet: the write creates it.
            || item.is_hash_entry_ref_value())
}

/// Refuse to bind an item without a container to an `is rw` parameter: an
/// element bound to a bare value (#23158), and with `refuse_plain` any item
/// that is not a container.
// Cost: O(1) for an item that is neither; O(t) otherwise, t = traits of the
// parameter.
pub(crate) fn check_rw_loop_param(
    pd: &crate::ast::ParamDef,
    item: &Value,
    refuse_plain: bool,
) -> Result<(), RuntimeError> {
    if !(item.is_readonly_cell() || refuse_plain && binds_as_value(item))
        || pd.name.starts_with(['@', '%', '&'])
        || !pd.traits.iter().any(|t| t == "rw")
    {
        return Ok(());
    }
    Err(crate::runtime::utils::parameter_rw_not_container(
        &crate::runtime::types::param_display_name(pd),
        &item.deref_container(),
    ))
}

/// Whether `data`'s inline-loop body is compiled with a local slot for `$_`
/// (`Compiler::seed_topic_local`): an implicit-topic block (no parameters)
/// whose body cannot observe its topic's container. Whether the loop then
/// seeds the slot instead of binding `_` in the env is decided from the
/// compiled code ([`super::map_grep_plan::InlineLoopPlan::topic_slot`]).
// Cost: O(n), n = AST nodes of the body.
pub(crate) fn topic_slot_candidate(data: &SubData) -> bool {
    implicit_topic_block(data)
        && crate::compiler::for_topic_alias::topic_alias_unobservable(&data.body)
}

/// Whether `data` is an implicit-topic block ending in a Pair that cannot
/// observe its topic's container once the Pair's value is copied
/// (`{ $_[0] => $_ }` filling a hash, #23857). Its loop then runs a body of its
/// own, whose topic is a slot and whose Pair takes the plain value.
// Cost: O(n), n = AST nodes of the body.
pub(crate) fn copied_pair_topic_block(data: &SubData) -> bool {
    implicit_topic_block(data)
        && !block_keeps_outer_topic(data)
        && crate::compiler::for_topic_alias::copied_pair_topic_unobservable(&data.body)
}

/// Whether `data`'s only parameter is the topic itself: no parameters at all
/// (`{ $_ * 2 }`), or a single plain `$_` -- what a WhateverCode (`* * 2`)
/// is built with -- untyped, with no default, `where`, trait or
/// sub-signature, and nothing supplied by `.assuming`. Binding the element as
/// the topic is then the whole bind.
// Cost: O(1).
pub(crate) fn implicit_topic_block(data: &SubData) -> bool {
    match data.params.as_slice() {
        [] => true,
        [only] => {
            only == "_"
                && data.assumed_positional.is_empty()
                && data.assumed_named.is_empty()
                && data.param_defs.first().is_none_or(|pd| {
                    pd.type_constraint.is_none()
                        && pd.default.is_none()
                        && pd.where_constraint.is_none()
                        && pd.traits.is_empty()
                        && pd.sub_signature.is_none()
                        && pd.outer_sub_signature.is_none()
                        && !pd.slurpy
                        && !pd.named
                })
        }
        _ => false,
    }
}

/// The topic a loop with an unobservable topic
/// ([`super::map_grep_plan::InlineLoopPlan::topic_unobservable`]) binds for
/// `item`: the plain value of a `:=`/element cell, or the item itself when it
/// is no cell or its cell holds something a read still has to resolve (a
/// `Proxy`, a nested cell, a lazy thunk, `Nil`, a deferred hash entry), which the ordinary read path owns.
/// A type object keeps its cell, whose name a warning about it gives.
// Cost: O(1) (one cell lock and a value clone).
pub(crate) fn unobservable_topic(item: &Value) -> Value {
    if !item.is_container_ref() {
        return item.clone();
    }
    let value = item.deref_container();
    if value.is_proxy_value()
        || value.is_container_ref()
        || value.is_lazy_thunk_value()
        || value.is_package_value()
        || matches!(value.view(), ValueView::Nil | ValueView::HashEntryRef { .. })
    {
        item.clone()
    } else {
        value
    }
}

/// Set the topic's read-only marking for one iteration of a map/grep loop.
///
/// raku binds a callback's implicit `$_` to the source ELEMENT, so `$_ = ...`
/// is legal exactly when that element has a container behind it:
/// `(1, 2).map({ $_ = 5 })` throws X::AdHoc "Cannot assign to an immutable
/// value" while `@a.map({ $_ = 5 })` writes through. `immutable_topic` is the
/// COMPILE-TIME verdict for this callback (`CompiledCode::immutable_topic`,
/// decided from the receiver's syntax by
/// `Compiler::for_iterable_yields_bare_items`) rather than a runtime test on
/// the element: a real `Array`'s elements are stored bare in mutsu, so
/// "is this item a container" would also reject `@a.list.map({ $_ = 5 })`,
/// `@a[0..1].map(...)` and `@a.Seq.map(...)`, which raku accepts.
///
/// The marking is set in BOTH directions: `readonly_vars` is keyed by bare
/// name, so a writable topic must also CLEAR a mark an enclosing construct
/// (an outer `for 1, 2`, an outer map over a literal) left on `$_`.
///
/// Callers must already hold a `ReadonlyFrameGuard`: these loops run the body
/// through `run_reuse` without `push_call_frame`, so without an open readonly
/// scope the mark would skip the undo journal and leak permanently (see the
/// guard's own comment at each call site).
///
/// `per_element` ([`super::map_grep_plan::InlineLoopPlan::topic_per_element`])
/// decides from the element just bound to `$_` instead: a container element of
/// a `List` (`($x, $y).map(&f)`) or a `Proxy` is writable, a bare one is not
/// (#16949).
// Cost: O(1).
pub(crate) fn set_loop_topic_readonly(vm: &mut Interpreter, immutable_topic: bool, per_element: bool) {
    let topic = vm.env().get_sym(crate::symbol::wk::topic());
    let immutable_topic = immutable_topic
        || (per_element && !topic.is_some_and(|v| v.is_container_ref() || v.is_proxy_value()))
        || (crate::value::readonly_cells_possible()
            && topic.is_some_and(Value::is_immutable_element));
    if immutable_topic {
        vm.lexicals.mark_readonly_sym_with(
            crate::symbol::wk::topic(),
            crate::ast::ReadonlyKind::Immutable,
        );
    } else {
        vm.lexicals.unmark_readonly_topic();
    }
}

/// Convert a `CallArg` to an `Expr` for expression-level call compilation,
/// preserving named (`k => v`) and slip (`|v`) args. Mirrors the compiler's
/// `call_args_to_expr_args`.
fn call_arg_to_expr(arg: &crate::ast::CallArg) -> crate::ast::Expr {
    use crate::ast::{CallArg, Expr};
    use crate::token_kind::TokenKind;
    match arg {
        CallArg::Positional(e) | CallArg::Invocant(e) => e.clone(),
        CallArg::Named {
            name,
            value: Some(e), ..
        } => Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(name.clone()))),
            op: TokenKind::FatArrow,
            right: Box::new(e.clone()), form: Default::default(),
        },
        CallArg::Named { name, value: None, .. } => Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(name.clone()))),
            op: TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)), form: Default::default(),
        },
        CallArg::Slip(e) => Expr::Unary {
            op: TokenKind::Pipe,
            expr: Box::new(e.clone()), word: false,
        },
    }
}

/// What a `.first` scan takes its items from.
#[derive(Default)]
pub(crate) struct FirstSource<'a> {
    /// The items are the values of a collection with no element containers.
    pub(crate) bare_values: bool,
    /// The source is one plain value (`MapGrepPlanSlot::one_value_source`).
    pub(crate) one_value: bool,
    /// The receiver and the chunk's starting index in it.
    pub(crate) elements: Option<(&'a Value, usize)>,
}

/// Whether the body only answers the container of `$_`: `{ $_ }`, compiled as
/// `|($_,)` for a list that holds its items' containers.
// Cost: O(1).
fn answers_topic_container(code: &CompiledCode) -> bool {
    use crate::opcode::OpCode;
    matches!(
        code.ops.as_slice(),
        [
            OpCode::GetGlobal(read, _),
            OpCode::WrapVarRef { name_idx, .. },
            OpCode::MakeArray(1),
            OpCode::MakeListSlip(0),
        ] if code.const_sym(*read) == crate::symbol::wk::topic()
            && code.const_sym(*name_idx) == crate::symbol::wk::topic()
    )
}

/// Whether `item` is the container of an element that holds one plain value.
// Cost: O(1).
fn is_plain_element_cell(item: &Value) -> bool {
    item.is_container_ref() && !item.is_readonly_cell() && item.with_deref(Value::is_scalar_leaf)
}

/// Append one map-block result to `result`, flattening a `Slip`. A lazy-tail
/// Slip stays whole, one Slip element for `settle_map_slip_markers` to read
/// as its lazy tail (#14295).
// Cost: O(1) (O(k) for a Slip, k = its elements).
pub(crate) fn push_map_value(result: &mut Vec<Value>, val: Value) {
    // A missing hash entry is still writable (#25331). Keep its deferred
    // token in a cell so a read sees the default and only a store inserts it.
    let val = if val.is_hash_entry_ref_value() {
        val.into_container_ref()
    } else if val.is_container_ref()
        && val.with_deref(|v| match v.view() {
            ValueView::Slip(_) => true,
            ValueView::Package(name) => name == crate::sym!("Slip"),
            _ => false,
        })
    {
        // A block that answers a variable: the Slip it holds is spread, and the
        // type object `Slip` is taken out of the variable.
        val.deref_container()
    } else {
        val
    };
    match val.view() {
        ValueView::Slip(_) if val.is_lazy_tail_slip() => result.push(val),
        ValueView::Slip(elems) => result.extend(elems.iter().cloned()),
        _ => result.push(val),
    }
}

/// Normalize the last non-`SetLine` statement of a `.map`/`.grep` block `body`
/// so the re-compiled block leaves its value on the stack (otherwise the map/grep
/// result wrongly falls back to the topic `$_`). These statement shapes compile as
/// value-discarding statements and need rewriting into their expression form:
///
/// - a bare `Stmt::Call` carrying named/slip args (`f(k => v)`) → `Stmt::Expr(Call)`
/// - a plain `Stmt::Assign` to an already-declared variable (`$x = 9`) →
///   `Stmt::Expr(AssignExpr)`, so `(1, 2, 3).map({ $x = 9 })` yields the assigned
///   value, not the topic. Using the assignment *expression* keeps the normal
///   store (readonly / type-constraint checks) intact.
/// - a loop or a `die`, which has no value → a `Nil` after it
pub(super) fn normalize_tail_stmt_for_value(body: &[crate::ast::Stmt]) -> Vec<crate::ast::Stmt> {
    use crate::ast::{AssignOp, Expr, PhaserKind, Stmt};
    let Some(last_idx) = crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers)
    else {
        return body.to_vec();
    };
    match &body[last_idx] {
        Stmt::Call { name, args, .. } => {
            let expr_args = args.iter().map(call_arg_to_expr).collect();
            let mut out = body.to_vec();
            out[last_idx] = Stmt::Expr(Expr::Call {
                name: *name,
                args: expr_args, listop: false,
            });
            out
        }
        // A plain assignment to an existing variable; compound ops desugar the
        // operator into the RHS, so `op` is always `Assign` here. A `Feed`-RHS
        // assignment (`@x = SOURCE ==> SINK`) is left alone — it has its own
        // sink-context statement lowering.
        Stmt::Assign {
            name,
            expr,
            op: AssignOp::Assign,
            target_is_sigilless,
        } if !matches!(expr, Expr::Feed { .. }) => {
            let mut out = body.to_vec();
            out[last_idx] = Stmt::Expr(Expr::AssignExpr {
                // `AssignExpr` spells a sigil-less target by its term key
                // (ADR-12441); a plain name there is a `$` scalar.
                name: if *target_is_sigilless {
                    crate::runtime::term_names::bareword_target_key(name)
                } else {
                    name.clone()
                },
                expr: Box::new(expr.clone()),
                is_bind: false,
            });
            out
        }
        // A loop or a loop phaser has no value, nor has a `die` that a
        // `.resume` completes: the block answers Nil.
        Stmt::For { .. }
        | Stmt::Die(_)
        | Stmt::While { .. }
        | Stmt::Loop { .. }
        | Stmt::Use { .. }
        | Stmt::Phaser {
            kind: PhaserKind::Next | PhaserKind::Last,
            ..
        } => {
            let mut out = body.to_vec();
            out.push(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL)));
            out
        }
        _ => body.to_vec(),
    }
}

/// Whether a captured lexical must OVERWRITE the same-named binding the
/// consuming frame happens to hold, rather than yielding to it.
///
/// The map/grep loops merge the block's captured env into the running frame
/// with caller priority by default; this is the exception list, and it is
/// shared by the plain and the rw loops (`eval_map_over_items` /
/// `eval_map_over_items_rw_into`) so they cannot drift apart. See the long comment
/// at the plain loop's merge for the reasoning: a shared `ContainerRef` cell
/// is the single source of truth for its lexical, and a value captured for one
/// of the block's own FREE VARIABLES is lexical by definition, so the binding
/// it names is the one at the block's creation site — never a same-named
/// lexical live in whatever frame is doing the consuming. A dynamic variable
/// (`$*x`) keeps caller priority; it is dynamic-scope by design.
pub(crate) fn capture_wins_over_caller(
    free_vars: Option<&rustc_hash::FxHashSet<crate::symbol::Symbol>>,
    k: &crate::symbol::Symbol,
    v: &Value,
) -> bool {
    let is_dynamic = k.with_str(|s| s.trim_start_matches(['$', '@', '%', '&']).starts_with('*'));
    !is_dynamic
        && (matches!(v.view(), ValueView::ContainerRef(_))
            || free_vars.is_some_and(|free| free.contains(k)))
}


impl Interpreter {
    /// What parameter `idx` of the callback `data` binds for `item`: the value
    /// itemized for a read-only `$` parameter, the item itself for any other.
    // Cost: O(1).
    pub(super) fn loop_param_value(&self, data: &SubData, idx: usize, item: Value) -> Value {
        match (data.param_defs.get(idx), data.params.get(idx)) {
            (Some(pd), _) => self.itemize_plain_scalar_param(pd, item),
            (None, Some(name)) if names_scalar_param(name) => {
                Self::itemize_loop_param(name, item)
            }
            _ => item,
        }
    }

    /// Run one call of an inlined map/grep/first callback body.
    ///
    /// A `sub` declared in the callback is lexical to that one call: with
    /// `declares_routines` the routine registry is put back afterwards, so the
    /// next call (or another callback declaring a same-named routine) is not a
    /// redeclaration.
    ///
    /// `seed` starts the body's topic slot (`InlineLoopPlan::topic_slot`) and
    /// `params` its slot-bound parameters (`InlineLoopPlan::param_slots`).
    // Cost: the body, plus O(1) for the registry snapshot when `declares_routines`.
    pub(super) fn run_loop_body_seeded(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
        declares_routines: bool,
        seed: Option<(usize, Value)>,
        params: &mut Vec<(usize, Value)>,
    ) -> Result<(), RuntimeError> {
        let snapshot = declares_routines.then(|| self.snapshot_routine_registry());
        let result = self.run_reuse_seeded(code, compiled_fns, seed, params);
        if let Some(snapshot) = snapshot {
            self.restore_routine_registry(snapshot);
        }
        result
    }

    /// Compile a map/grep/`.first` callback's tail-normalized body for the
    /// inline-loop fast path, reusing a cached compile when this exact
    /// closure literal was already compiled at this lexical nesting. See
    /// `Interpreter::map_grep_compile_cache`'s doc comment for why the
    /// `data.compiled_code` `Arc` pointer is a sound, free cache key. A block
    /// with no `compiled_code` (an `EVAL`-built block, or another dynamic
    /// construction) always compiles fresh — safe, just uncached.
    ///
    /// The body is tail-normalized (`normalize_tail_stmt_for_value`) only on a
    /// miss: the normalization clones the whole body AST, which a cache hit
    /// never looks at. `copied_pairs`: [`copied_pair_topic_block`] holds and the
    /// loop's reader copies the Pairs.
    // Cost: O(1) on a hit; one body compile otherwise.
    pub(super) fn compile_loop_block_cached(
        &mut self,
        data: &SubData,
        copied_pairs: bool,
        appends_value: bool,
    ) -> (
        std::sync::Arc<crate::opcode::CompiledCode>,
        std::sync::Arc<crate::opcode::CompiledFns>,
    ) {
        // ADR-0050: where a `return` in the callback goes is fixed by where the
        // block was written, so ask its origin chunk; only a block with no
        // `CompiledCode` falls back to sampling the stack.
        let lexically_in_routine = data.compiled_code.as_deref().map_or_else(
            || !self.routine_stack.is_empty(),
            |origin| origin.lexically_in_routine || origin.is_routine,
        );
        let key = data.compiled_code.as_ref().map(|cc| MapGrepCacheKey {
            origin: cc.clone(),
            lexically_in_routine,
            copied_pairs,
            appends_value,
        });
        if let Some(key) = &key
            && let Some((code, fns)) = self.caches.map_grep_compile_cache.get(key)
        {
            return (code.clone(), fns.clone());
        }
        // The recompiled body belongs to the unit the block was written in
        // (its origin chunk's), not to the unit whose code happens to run the
        // map: a module routine's `.map({ to-json $_ })` pulled from the
        // script must still resolve `to-json` as the module imported it.
        let _unit_file = crate::unit_source_file::UnitSourceFileGuard::enter(
            data.compiled_code
                .as_deref()
                .and_then(|origin| origin.source_file)
                .or_else(crate::unit_source_file::current),
        );
        let mut compiler = crate::compiler::Compiler::new();
        // The block's own chunk was compiled among its scopes, so it knows
        // which of its variables hide one of theirs.
        match data.compiled_code.as_deref() {
            Some(origin) => {
                let mut hidden: Vec<String> = origin
                    .hiding_block_slots
                    .iter()
                    .filter_map(|&slot| origin.locals.get(slot as usize).cloned())
                    .collect();
                // An `EVAL` in the block sees the variables around it. Those
                // of the block itself are found when it is compiled.
                let around = origin.eval_reachable_scopes().flat_map(|scope| &scope.names);
                hidden.extend(around.filter(|name| !origin.locals.contains(name)).cloned());
                hidden.sort_unstable();
                hidden.dedup();
                compiler.seed_outside_eval_names(&hidden);
            }
            None => compiler.set_detached_from_scopes(),
        }
        compiler.lexically_in_routine = lexically_in_routine;
        compiler.seed_prebound_placeholders(&data.params);
        compiler.seed_inline_callback_params(
            &data.params,
            data.params.is_empty() || sub_is_whatever_code(data),
        );
        compiler.seed_prebound_amp_params(&data.params);
        let written_readonly_params = compiler.seed_readonly_callback_params(
            &data.params,
            &data.param_defs,
            data.compiled_code
                .as_deref()
                .is_some_and(|origin| origin.pointy_alias_param),
            &data.body,
        );
        compiler.compile_as_block_body();
        compiler.block_ends_in_loop = matches!(
            data.body.last(),
            Some(Stmt::For { .. } | Stmt::While { .. } | Stmt::Loop { .. })
        );
        // Inline map/grep/first loops consume the callback result from the
        // stack. Keep the unit tail there, including an output statement's
        // True result, instead of replacing the loop's bound topic.
        compiler.unit_tail_on_stack = true;
        if copied_pairs {
            compiler.seed_copied_pairs();
        }
        if copied_pairs || topic_slot_candidate(data) {
            compiler.seed_topic_local();
        } else if super::map_grep_param_slots::slot_bindable_params(data) {
            compiler.seed_param_locals(&data.params);
        }
        if data
            .compiled_code
            .as_deref()
            .is_some_and(|origin| origin.immutable_topic)
        {
            compiler.seed_bare_topic();
        }
        if let Some(origin) = data.compiled_code.as_deref() {
            compiler.seed_fatalize_calls(origin.fatalize_calls);
            compiler.seed_state_keys_from(origin);
            compiler.seed_match_var_revision(origin);
            compiler.seed_amp_shadowed_calls_from(origin);
            // The `&`-lexicals the block was written under: a closure nested
            // in the recompiled body must still capture a callee named after
            // one (`-> $n { func $n }` inside `.map({ ... })`, #12384).
            compiler.seed_outer_code_var_names(origin.outer_code_var_names.iter().cloned());
            compiler.seed_enclosing_terms_from(origin);
            compiler.seed_written_types_from(origin);
            compiler.seed_enclosing_variables_from(origin);
            compiler.seed_native_views_from(origin);
            compiler.seed_lexical_import_chain_from(origin);
            // The package the block was written in, as its own closure
            // compile saw it: `$?PACKAGE` in the body, and the package
            // `CLIENT::` tells the block by (#18845).
            if let Some(package) = origin.package {
                compiler.enclosing_package = Some(package.as_str().to_string());
            }
        }
        let normalized_body = normalize_tail_stmt_for_value(&data.body);
        // The body is compiled as a top-level chunk, where a bare LEAVE /
        // KEEP / UNDO statement compiles to nothing: those phasers are driven
        // by the enclosing block's scope. Each call of the callback is one
        // run of its block, so compile a phaser-bearing body as that block
        // (`do { ... }`), whose scope fires the phasers on every exit --
        // normal, `next`, `last` or an exception -- and whose value is the
        // body's value. The body's `FIRST` phasers stay outside that block:
        // they belong to the callback's code object (once per clone, behind
        // `OpCode::FirstPhaser`), while an inlined `do` block is a fresh
        // clone on every entry and would run them on every call (#18024).
        // A body that declares a lexical type (`my class Inner`) is compiled
        // as that block too: its scope exit takes the type's name out of
        // scope after each call, where the top-level chunk left it bound
        // in the enclosing scope (#18178). So is one with a `$/` of its own,
        // one whose `temp` or `let` each call takes back, and one with a `use`,
        // which is in force in the block only.
        let normalized_body =
            if crate::compiler::Compiler::has_block_leave_worthy_phasers(&normalized_body)
                || crate::compiler::Compiler::stmts_declare_lexical_types(&normalized_body)
                || crate::compiler::Compiler::saves_variables(&normalized_body)
                || crate::compiler::Compiler::opens_import_region(&normalized_body)
                || compiler.needs_own_match_var(&normalized_body)
            {
                let (mut stmts, body): (Vec<_>, Vec<_>) =
                    normalized_body.into_iter().partition(|s| {
                        matches!(
                            s,
                            crate::ast::Stmt::Phaser {
                                kind: crate::ast::PhaserKind::First,
                                ..
                            }
                        )
                    });
                compiler.body_is_do_block = true;
                stmts.push(crate::ast::Stmt::Expr(crate::ast::Expr::DoBlock {
                    body,
                    label: None,
                    origin: crate::ast::DoBlockOrigin::SourceBlock,
                }));
                stmts
            } else {
                normalized_body
            };
        // A block whose last statement is a plain subscript hands back the
        // element's container (`.map({ %h<a> })` yields bindable element
        // containers, #16919), as `rw_tail` compiles it for an `is rw` routine.
        compiler.compile_tail_subscript_as_container();
        compiler.compile_tail_local_var_as_container(&normalized_body);
        // A block without a statement (`{;}`) answers Nil, not its argument.
        let mut normalized_body = normalized_body;
        if crate::ast::last_value_stmt_index(&normalized_body, crate::ast::TailSkip::Markers)
            .is_none()
        {
            normalized_body.push(crate::ast::Stmt::Expr(crate::ast::Expr::Literal(
                crate::ast::Literal::NIL,
            )));
        }
        // The loop binds the parameters without marking them; a write to a
        // read-only one is refused by the mark. It ends with the read-only
        // scope the loop opens for each run.
        for name in written_readonly_params {
            normalized_body.insert(
                0,
                crate::ast::Stmt::MarkReadonly(name, crate::ast::ReadonlyKind::Alias),
            );
        }
        let (mut code, mut fns) = compiler.compile(&normalized_body);
        code.lexically_in_routine = lexically_in_routine;
        if appends_value {
            code.note_tail_items();
        }
        if let Some(origin) = data.compiled_code.as_deref() {
            crate::compiler::frame_lexical_inherit::inherit_frame_lexical_routines(
                &mut code, &mut fns, origin,
            );
            crate::compiler::frame_lexical_inherit::bind_origin_code_var_upvalues(
                &mut code, origin,
            );
            code.package = origin.package;
            code.body_block_free = origin.body_block_free.clone();
            code.routine_scoped_free = origin.routine_scoped_free.clone();
            // A closure the body creates freezes the callback's read-only
            // `&` parameters, as one created by a call of the callback does.
            code.readonly_code_params = origin.readonly_code_params.clone();
        }
        let code = std::sync::Arc::new(code);
        let fns = std::sync::Arc::new(fns);
        if let Some(key) = key {
            self.caches
                .map_grep_compile_cache
                .insert(key, (code.clone(), fns.clone()));
        }
        (code, fns)
    }



    pub(crate) fn eval_map_over_items(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.eval_map_over_items_planned(func, list_items, &mut MapGrepPlanSlot::default())
    }

    /// [`Self::eval_map_over_items`] with the callback's loop plan kept in
    /// `slot` across calls — a deferred `.map` pulled a chunk at a time reuses
    /// it on every pull (see `runtime/map_grep_plan.rs`).
    // Cost: one callback call per element (per `arity` elements for a
    // multi-parameter block).
    pub(crate) fn eval_map_over_items_planned(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
        slot: &mut MapGrepPlanSlot,
    ) -> Result<Value, RuntimeError> {
        let mut out = PullOut::default();
        self.eval_map_over_items_into(func, list_items, slot, &mut out)?;
        Ok(Self::map_produced_value(out.produced))
    }

    /// [`Self::eval_map_over_items_planned`] into `out`: each element the
    /// callback produces is pushed as it is produced, and `out.consumed` counts
    /// the source elements taken, the one in flight included. When the
    /// callback dies the caller still holds both, so a deferred `.map` keeps
    /// them and resumes after the failing element (#12048, #12401).
    // Cost: one callback call per element (per `arity` elements for a
    // multi-parameter block).
    pub(crate) fn eval_map_over_items_into(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        self.eval_map_loop(func, LoopSource::list(list_items), slot, out)
    }

    /// [`Self::eval_map_over_items_into`] over the source elements `feed`
    /// reads, stopping once the callback has produced `feed.limit` elements:
    /// one loop run (one env merge, one register reset) for a whole prefix
    /// pull, and no copy of the source it does not reach. The pull advances by
    /// `out.consumed`.
    // Cost: one callback call per source element (per `arity` elements for a
    // multi-parameter block) consumed, up to the `limit`-th element produced.
    pub(crate) fn eval_map_over_feed_into(
        &mut self,
        func: Option<Value>,
        feed: LoopFeed<'_>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        self.eval_map_loop(func, LoopSource::fed(feed), slot, out)
    }

    /// How many elements one call of the `.map`/`.grep` callback `func` takes:
    /// its positional parameters, one for a slurpy callable and for a value
    /// that is none.
    // Cost: as `map_group_size` for a block, as `routine_group` for a routine.
    pub(crate) fn callback_group(&mut self, func: Option<&Value>, is_grep: bool) -> usize {
        let group = crate::vm::map_group_size(func, is_grep);
        match func {
            Some(func) if group == 1 => self.routine_group(func),
            _ => group,
        }
    }

    /// [`Self::callback_group`] of a `Sub` in the loops that call it.
    // Cost: as `routine_group`.
    pub(super) fn sub_group(&mut self, data: &crate::gc::Gc<SubData>) -> usize {
        let arity = crate::runtime::map_grep_plan::inline_loop_arity(data);
        if arity > 1 {
            return arity;
        }
        self.routine_group(&Value::sub_value(data.clone()))
    }

    /// [`Self::callback_group`] of a routine handle (`&infix:<+>`, `&atan2`)
    /// or a multi's dispatcher, whose proto says it; one for any other
    /// callback.
    // Cost: O(1) unless `func` is one of the two, then O(p) for its p parameters,
    // O(c * p) for a multi with c candidates.
    pub(crate) fn routine_group(&mut self, func: &Value) -> usize {
        let proto_says = match func.view() {
            ValueView::Routine { is_regex, .. } => !is_regex,
            ValueView::Sub(data) => data
                .env
                .contains_key_sym(crate::symbol::wk::multi_dispatch_candidates()),
            _ => false,
        };
        if !proto_says {
            return 1;
        }
        // `(|)` asks for no particular number.
        if matches!(func.view(), ValueView::Sub(data) if self.is_dispatcher_without_proto(&data)) {
            return 1;
        }
        let count = self.code_arity_count(func, crate::runtime::ArityCount::Count);
        match count.and_then(Result::ok).as_ref().map(Value::view) {
            Some(ValueView::Int(count)) => usize::try_from(count).unwrap_or(1).max(1),
            _ => 1,
        }
    }

    /// The map loop: over the elements `src` holds or reads. The produced
    /// elements go into `out.produced` and the source elements taken are
    /// counted in `out.consumed`, both as the loop goes (#12401).
    // Cost: see the callers.
    pub(crate) fn eval_map_loop(
        &mut self,
        func: Option<Value>,
        mut src: LoopSource<'_>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
    ) -> Result<(), RuntimeError> {
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        src.open_end = slot.chunk_open;
        src.reads_values = out.reads_values;
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::calling(func.as_ref());
        if let Some(ValueView::Sub(data)) = func.as_ref().map(Value::view) {
            // A plan in `slot` means an earlier chunk of this same Seq already
            // classified the callback as inline-loop material: the checks
            // below are a pure function of the callback.
            let cached_plan = self.cached_inline_loop_plan(&data, InlineLoopKind::Map, slot);
            let requires_full_binding = cached_plan.is_none()
                && (data.param_defs.iter().any(|pd| {
                    pd.named
                        || pd.slurpy
                        || pd.sigilless
                        || pd.optional_marker
                        || pd.default.is_some()
                        || pd.type_constraint.is_some()
                        || pd.where_constraint.is_some()
                        || pd.sub_signature.is_some()
                        || pd.outer_sub_signature.is_some()
                        // The binder refuses an element that is no code value.
                        || pd.name.starts_with('&')
                        || pd.code_signature.is_some()
                        || pd.shape_constraints.is_some()
                        // `-> @x is copy`: the binder makes the copy; the
                        // inline loop would bind the source element itself
                        // (#18151).
                        || pd.traits.iter().any(|t| t == "copy")
                }) || !data.assumed_positional.is_empty()
                    || !data.assumed_named.is_empty()
                    || sub_reads_block_var(&data)
                    || super::callback_containers::hands_out_capture(&data)
                    || sub_declares_named_routines(&data)
                    || sub_declares_return(&data));
            // A routine callback (`map $f, @xs` / `@xs.map($f)` where `$f` is a
            // `sub`) must run through the real call path so a `return` in its
            // body ends THAT call with the returned value (routine semantics).
            // The inline fast path below runs the body as a bare block, so the
            // return signal would escape the map VM and surface as
            // X::ControlFlow::Return (99problems-21-to-30.t P23 `$compress`).
            // A WhateverCode is expression-shaped (it cannot contain `return`)
            // and needs the fast path's outer-topic handling for its `$_`.
            let is_routine_callback = cached_plan.is_none()
                && ((!data.is_bare_block
                    && data.compiled_code.as_ref().is_some_and(|cc| cc.is_routine)
                    && !sub_is_whatever_code(&data)
                    // A placeholder block (`{ $^x.value }`) is a Block, not a
                    // Routine, even though its compile path currently flags
                    // is_routine (it compiles as a named-anon-sub body). It must
                    // stay on the fast path: the general call machinery binds a
                    // Pair element as a NAMED argument, leaving the placeholder
                    // positional unbound (t/map-native-pairs.t).
                    && crate::ast::collect_placeholders_shallow(&data.body).is_empty())
                    // A body-less routine Sub (plan-derived, ADR-0019 C6e-3)
                    // carries only bytecode; the AST fast path would classify its
                    // empty body as a passthrough, so it must take the real call
                    // path, which dispatches `compiled_routine`.
                    || (data.body.is_empty() && data.compiled_routine.is_some()));
            if requires_full_binding || is_routine_callback {
                // `map` batches the source by the block's `.count` (the number of
                // positional parameters it will bind): a multi-positional block
                // such as `-> \a, \b { }` consumes a chunk of that many elements
                // per call. A slurpy parameter makes `.count` infinite, so the
                // batch falls back to the required-positional arity (min 1). The
                // previous code always passed a single element here, so sigilless
                // / typed / defaulted multi-param blocks were mis-called with one
                // argument (`Too few positionals passed`).
                let assumed = data.assumed_positional.len();
                let positional: Vec<&crate::ast::ParamDef> = data
                    .param_defs
                    .iter()
                    .filter(|pd| !pd.named && !pd.is_invocant)
                    .collect();
                let batch = if positional.is_empty() {
                    data.params.len().saturating_sub(assumed).max(1)
                } else if positional
                    .iter()
                    .any(|pd| pd.slurpy || pd.is_capture_subsignature())
                {
                    positional
                        .iter()
                        .filter(|pd| {
                            !pd.slurpy
                                && !pd.optional_marker
                                && pd.default.is_none()
                                && !pd.is_capture_subsignature()
                        })
                        .count()
                        .saturating_sub(assumed)
                        .max(1)
                } else {
                    positional.len().saturating_sub(assumed).max(1)
                };
                let mut i = 0usize;
                if !is_routine_callback && crate::vm::signature_block_runs_light(&data) {
                    match self.light_map_front(&data, batch, &mut src, slot, out, None)? {
                        Some(at) => i = at,
                        None => return Ok(()),
                    }
                }
                // The callback's `FIRST` runs in its own body, on the first call of
                // this clone (#17945); the slot only records that the loop started.
                slot.take_first_phaser(src.has(1));
                let mut by_last = false;
                while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
                    src.has(i + batch);
                    let end = (i + batch).min(src.buf.len());
                    out.consumed = consumed_base + end;
                    let chunk: Vec<Value> = src.buf[i..end].to_vec();
                    // A short final chunk of a required-arity block raises
                    // "Too few positionals" (matching raku); an optional trailing
                    // parameter binds the missing slot to its default / `Any`.
                    slot.last_call_args = Some(chunk.clone());
                    let callable = Value::sub_value(data.clone());
                    // A block with its own parameters runs its compiled body
                    // as any closure call does (see the rw twin of this loop).
                    let bare = super::callback_containers::bare_chunk(slot.immutable_source || slot.range_source, &chunk);
                    let kept = callable.clone();
                    let called = if !data.assumed_positional.is_empty()
                        || !data.assumed_named.is_empty()
                        || super::resolution_map_grep::block_keeps_outer_topic(&data)
                        || super::callback_containers::hands_out_capture(&data)
                    {
                        self.with_bare_call(bare, |vm| vm.vm_call_on_value(callable, chunk, None))
                    } else {
                        self.with_bare_call(bare, |vm| vm.call_sub_value(callable, chunk))
                    };
                    let called =
                        called.map(|v| super::callback_containers::kept_result(&kept, v));
                    // `next`/`last` in a signature-bearing block (a destructuring
                    // `-> (:$key, :$value) { next if ... }`) ends this item/the map,
                    // as in the inline loop below; `next VALUE` / `last VALUE`
                    // contribute the value.
                    let value = match called {
                        Ok(value) => value,
                        Err(e) if e.is_own_redo() => continue,
                        Err(e) if e.is_own_next() => {
                            if let Some(val) = e.return_value {
                                push_map_value(&mut out.produced, val);
                            }
                            i = end;
                            continue;
                        }
                        Err(e) if e.is_own_last() => {
                            self.async_state.map_grep_last_depth =
                                Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                            if let Some(val) = e.return_value {
                                push_map_value(&mut out.produced, val);
                            }
                            by_last = true;
                            break;
                        }
                        Err(e) => return Err(e),
                    };
                    let value = self.reify_finite_pipe_value(value)?;
                    push_map_value(&mut out.produced, value);
                    i = end;
                }
                // A LAST phaser in a signature-bearing map block runs with the
                // final chunk bound (`call_block_loop_phasers`).
                if slot.last_call_args.is_some()
                    && slot.take_last_phaser(by_last || src.ran_out(&mut out.produced, produced_base, i))
                    && let Some(last_args) = slot.last_call_args.take()
                {
                    self.call_block_loop_phasers(&data, crate::ast::PhaserKind::Last, last_args)?;
                }
                return Ok(());
            }
            // Account for assumed positional args (from .assuming).
            let arity = self.sub_group(&data);
            // Carrier Subs (.assuming wrapper, composed callable, multi-candidate
            // dispatcher) — delegate to call_sub_value which resolves the markers.
            if cached_plan.is_none() && sub_is_call_carrier(&data) {
                let mut i = 0usize;
                while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
                    if arity > 1 && !src.has(i + arity) {
                        return Err(RuntimeError::too_few_elements(arity, src.buf.len() - i));
                    }
                    let chunk: Vec<Value> = if arity == 1 {
                        vec![src.buf[i].clone()]
                    } else {
                        src.buf[i..i + arity].to_vec()
                    };
                    out.consumed = consumed_base + i + arity;
                    let bare = super::callback_containers::bare_chunk(slot.immutable_source || slot.range_source, &chunk);
                    let value = self.call_until_no_redo(|vm| {
                        vm.with_bare_call(bare, |vm| {
                            vm.call_sub_value(Value::sub_value(data.clone()), chunk.clone())
                        })
                    })?;
                    let value = self.reify_finite_pipe_value(value)?;
                    push_map_value(&mut out.produced, value);
                    i += arity;
                }
                return Ok(());
            }

            let front = self.light_map_front(&data, arity, &mut src, slot, out, None)?;
            let Some(start) = front else {
                return Ok(());
            };

            // Compile once, reuse VM for every iteration (and reuse a cached
            // compile across repeated calls to this same closure literal —
            // see `compile_loop_block_cached`). `return` inside this block
            // should propagate up to the lexically enclosing routine (if
            // any); `compile_loop_block_cached` marks the compiler as
            // lexically nested in a routine whenever one is currently on the
            // dynamic call stack. The plan also holds the capture merge's
            // classification, so a deferred map pulled one element at a time
            // pays none of this per element (`runtime/map_grep_plan.rs`).
            let plan = match cached_plan {
                Some(plan) => plan,
                None => self.inline_loop_plan(&data, InlineLoopKind::Map, slot),
            };
            // An item that comes without a container is a value here: the
            // elements of an Array are written by `eval_map_over_items_rw_into`.
            // An `is rw` parameter refuses it, `$x is raw` cannot be assigned.
            let has_trait = |pd: &crate::ast::ParamDef, name: &str| {
                pd.traits.iter().any(|t| t == name)
            };
            let refuse_bare_rw = data.param_defs.iter().any(|pd| has_trait(pd, "rw"));
            let raw_params: Vec<usize> = data
                .param_defs
                .iter()
                .enumerate()
                .filter(|(_, pd)| {
                    has_trait(pd, "raw") && !pd.name.starts_with(['@', '%', '&'])
                })
                .map(|(at, _)| at)
                .collect();
            let (code, compiled_fns) = (&plan.code, &plan.fns);
            let declares_routines = crate::compiler::Compiler::stmts_declare_routines(&data.body);
            // Save/restore only temporary bindings introduced by map itself.
            // Captured lexical vars (in data.env) must keep mutations done inside
            // the mapper block (e.g. `{ $a++ }`).
            let saved = self.enter_inline_loop_env(&data, &plan);

            let is_whatever_code = plan.keeps_outer_topic;
            let outer_topic = self.env.get_sym(crate::symbol::wk::topic()).cloned();
            // The compiler saw this callback written directly against a source
            // that provably yields bare items (`(1, 2).map({ $_ = 5 })`), so
            // its implicit topic has no container to assign into -- see
            // `CompiledCode::immutable_topic` and `set_loop_topic_readonly`.
            let immutable_topic = plan.immutable_topic;
            let topic_per_element = plan.topic_per_element;
            let topic_unobservable = plan.topic_unobservable && arity == 1;
            let lean_readonly = topic_unobservable && implicit_topic_block(&data);
            let topic_slot = plan.topic_slot.filter(|_| topic_unobservable);
            let topic_env_free = topic_slot.is_some()
                && plan.topic_env_free
                && crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0;

            // CP-3 collapse: run the map loop with fresh execution registers
            // (replaces the `mem::take(self)` + `VM::new` sub-VM, reusing one
            // register scope across all iterations). The closure returns the
            // loop's Result; `with_nested_registers` restores the outer registers
            // and flags env_dirty. The temporary-binding env restore (`saved`) is
            // hoisted to after the call — it ran on every old exit path.
            // Runtime transitive vouching: see `frame_authoritative_set`.
            let block_authoritative = &plan.block_authoritative;
            // ADR-0027: this block's own loop-frozen owned captures, seeded
            // per iteration alongside `block_authoritative` — see
            // `Interpreter::frame_owned`.
            let block_owned = &data.owned_captures;
            let produced = &mut out.produced;
            let consumed = &mut out.consumed;
            let loop_result: Result<(), RuntimeError> = self.with_nested_registers(|vm| {
                // Scope this block's `state` variables to the closure instance
                // (`$n@<ip>#c{id}`): the body was re-compiled fresh above, so
                // the compile-time `$var@<ip>` key alone is IDENTICAL for two
                // distinct blocks (ip restarts at 0) and their state would
                // collide (`@a ==> map({ state $n ... })` twice — PLAN §8.14).
                // load/sync/init all resolve through `scoped_state_key`, so
                // within-map persistence across items is unaffected.
                vm.lexicals.state_scope_id.set(Some(vm.callable_state_scope(&data)));
                // The fresh chunk's block-declared routine calls read the
                // closure's own upvalues (`bind_origin_code_var_upvalues`).
                vm.upvalues = data.upvalues.clone();
                // The callback's `FIRST` runs in its own body, on the first call of
                // this clone (#17945); the slot only records that the loop started.
                vm.topic_state.topic_owner = slot.topic_owner.clone();
                vm.topic_state.copied_pair_body = if slot.pair_values_copied {
                    std::ptr::from_ref::<CompiledCode>(code) as usize
                } else {
                    0
                };
                slot.take_first_phaser(src.has(1));
                // A `NEXT` phaser fires after every iteration, including one
                // ended by `next` (not by `last`).
                let has_next_phaser = data.body.iter().any(|s| {
                    matches!(s, crate::ast::Stmt::Phaser { kind: crate::ast::PhaserKind::Next, .. })
                });
                // A closed integer body runs natively for a plain `Int`
                // element (`vm_map_kernel`); anything else runs the body.
                let mut kernel = topic_slot
                    .filter(|_| topic_env_free && arity == 1 && !has_next_phaser)
                    .and_then(|slot| {
                        crate::vm::vm_map_kernel::MapKernel::for_callback(code, slot, src.expected_len(), false)
                    });
                let mut light = (topic_slot.is_none() && !has_next_phaser)
                    .then(|| vm.light_item_block(&data, code, arity))
                    .flatten();
                // `f(@a.map({ $_ }))` answers the elements' containers as they are.
                let answers_item = arity == 1
                    && !is_whatever_code
                    && !immutable_topic
                    && !has_next_phaser
                    && implicit_topic_block(&data)
                    && answers_topic_container(code);
                let mut i = start;
                let mut by_last = false;
                // Parameters the body reads only through its slots (#22907):
                // seeded there instead of bound in the env by name.
                let param_slots = plan.param_slots.as_deref();
                let mut param_seeds: Vec<(usize, Value)> = Vec::new();
                while !src.satisfied(produced, produced_base) && src.has(i + 1) {
                    if arity > 1 && !src.has(i + arity) {
                        return Err(RuntimeError::too_few_elements(arity, src.buf.len() - i));
                    }
                    // The source elements consumed, the one in flight
                    // included: if the callback dies, the Seq resumes after it
                    // (#12048).
                    *consumed = consumed_base + (i + arity).min(src.buf.len());
                    if answers_item && is_plain_element_cell(&src.buf[i]) {
                        push_map_value(produced, src.buf[i].clone());
                        i += 1;
                        continue;
                    }
                    if let Some(k) = kernel.as_mut()
                        && let Some(val) = k.call(&unobservable_topic(&src.buf[i]))
                    {
                        push_map_value(produced, val);
                        i += arity;
                        continue;
                    }
                    if let Some(block) = light.as_mut()
                        && let Some(last) =
                            vm.light_map_item(block, &src.buf[i..i + arity], produced)
                    {
                        by_last = last?;
                        if by_last {
                            break;
                        }
                        i += arity;
                        continue;
                    }
                    vm.frame_authoritative = block_authoritative.clone();
                    vm.frame_owned = block_owned.clone();
                    let mut seed_topic: Option<Value> = None;
                    {
                        let assumed_count = data.assumed_positional.len();
                        // Bind assumed positional args first
                        for (idx, val) in data.assumed_positional.iter().enumerate() {
                            if let Some(&p) = plan.param_syms.get(idx) {
                                vm.env_mut().insert_sym_noting(p, val.clone());
                            }
                        }
                        if arity == 1 {
                            let item = src.buf[i].clone();
                            if let Some(p) = data.params.get(assumed_count) {
                                // A `-> $v` map param is an item binding — see
                                // `itemize_plain_scalar_param`. The topic bind
                                // below stays raw (implicit `$_` does not
                                // itemize in raku).
                                let bound = match data.param_defs.get(assumed_count) {
                                    Some(pd) => {
                                        vm.check_amp_loop_param(pd, &item)?;
                                        check_rw_loop_param(pd, &item, refuse_bare_rw)?;
                                        vm.itemize_plain_scalar_param(pd, item.clone())
                                    }
                                    None if names_scalar_param(p) => {
                                        Self::itemize_loop_param(p, item.clone())
                                    }
                                    None => item.clone(),
                                };
                                // An env-free body reads its topic -- which
                                // this `$_` parameter is -- from its slot.
                                if let Some(slots) = param_slots {
                                    param_seeds.push((slots[0], bound));
                                } else if !topic_env_free {
                                    vm.env_mut()
                                        .insert_sym_noting(plan.param_syms[assumed_count], bound);
                                }
                            }
                            if topic_unobservable {
                                let topic = unobservable_topic(&item);
                                if !topic_env_free {
                                    bind_loop_topic(vm.env_mut(), &topic, false, &outer_topic);
                                }
                                // The body reads its topic slot, if it has one.
                                seed_topic = topic_slot.map(|_| topic);
                            } else {
                                bind_loop_topic(
                                    vm.env_mut(),
                                    &item,
                                    is_whatever_code,
                                    &outer_topic,
                                );
                            }
                        } else {
                            // The topic is the first element; a `$_` parameter among the
                            // block's own is bound after it and wins.
                            bind_loop_topic(
                                vm.env_mut(),
                                &src.buf[i],
                                is_whatever_code,
                                &outer_topic,
                            );
                            for (idx, p) in data.params.iter().skip(assumed_count).enumerate() {
                                if i + idx < src.buf.len() {
                                    let item = src.buf[i + idx].clone();
                                    let bound = match data.param_defs.get(assumed_count + idx) {
                                        Some(pd) => {
                                            vm.check_amp_loop_param(pd, &item)?;
                                            check_rw_loop_param(pd, &item, refuse_bare_rw)?;
                                            vm.itemize_plain_scalar_param(pd, item)
                                        }
                                        None if names_scalar_param(p) => {
                                            Self::itemize_loop_param(p, item)
                                        }
                                        None => item,
                                    };
                                    if let Some(slots) = param_slots {
                                        param_seeds.push((slots[idx], bound));
                                    } else {
                                        vm.env_mut().insert_sym_noting(
                                            plan.param_syms[assumed_count + idx],
                                            bound,
                                        );
                                    }
                                }
                            }
                        }
                    }
                    let saved_when_matched = vm.topic_state.when_matched();
                    // This loop binds the block's params directly into `env`
                    // (above) instead of going through the normal call
                    // machinery (`bind_function_args_values`/`push_call_frame`),
                    // so `readonly_frames` is never incremented here. A
                    // compiled body that marks itself readonly at runtime --
                    // e.g. a single-param pointy block's `Stmt::MarkReadonly`
                    // prologue (`compiler/expr_closure.rs`) -- would otherwise
                    // mark `readonly_vars` with `readonly_frames == 0`, which
                    // skips the undo journal entirely (see
                    // `mark_readonly_sym_with`) and leaks the mark PERMANENTLY
                    // into every later, unrelated same-named lexical in the
                    // program (see the sibling fix + comment in
                    // `resolution_map_grep_rw.rs`).
                    //
                    // A body that cannot write its topic and binds no
                    // parameter marks nothing, so it opens no scope (#19323).
                    let _readonly_guard = (!lean_readonly).then(|| {
                        let guard = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(vm);
                        vm.lexicals.enter_loop_params(&data.params, &plan.param_syms);
                        set_loop_topic_readonly(vm, immutable_topic, topic_per_element);
                        for &at in &raw_params {
                            if src.buf.get(i + at).is_some_and(binds_as_value) {
                                vm.lexicals.mark_readonly_sym_with(
                                    plan.param_syms[at],
                                    crate::ast::ReadonlyKind::Immutable,
                                );
                            }
                        }
                        guard
                    });
                    let seed = topic_slot.zip(seed_topic.clone());
                    // A short last group leaves a parameter unseeded.
                    if param_seeds.len() < param_slots.map_or(0, <[usize]>::len) {
                        vm.param_seeds_from_env(&plan, &mut param_seeds);
                    }
                    let run = vm.run_loop_body_seeded(
                        code,
                        compiled_fns,
                        declares_routines,
                        seed,
                        &mut param_seeds,
                    );
                    param_seeds.clear();
                    match run {
                        Ok(()) => {
                            let val = vm
                                .take_last_stack_value()
                                .or_else(|| seed_topic.clone())
                                .or_else(|| vm.env().get_sym(crate::symbol::wk::topic()).cloned())
                                .unwrap_or(Value::NIL);
                            // A callback that returns a finite lazy `.map`/`.grep`
                            // pipe (e.g. `{ gather {...}.grep(...) }`) must reify
                            // it here — the result array's static readers (`.flat`,
                            // `for`) can't run the VM to force a nested pipe.
                            let val = vm.reify_finite_pipe_value(val)?;
                            push_map_value(produced, val);
                        }
                        // The same elements once more.
                        Err(e) if e.is_own_redo() => continue,
                        // v6.e `next VALUE` / `last VALUE`: the value is the
                        // item's contribution to the map's result.
                        Err(e) if e.is_own_next() => {
                            if let Some(val) = e.return_value {
                                push_map_value(produced, val);
                            }
                        }
                        Err(e) if e.is_own_last() => {
                            vm.async_state.map_grep_last_depth =
                                Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                            if let Some(val) = e.return_value {
                                push_map_value(produced, val);
                            }
                            by_last = true;
                            break;
                        }
                        Err(e) if e.is_succeed() => {
                            // A matched `when`/`default` inside the block escapes
                            // as a succeed signal instead of returning normally
                            // through `run_reuse` — absorb it here the same way
                            // a closure call boundary does
                            // (`vm_closure_dispatch.rs`), and reset the
                            // when-matched flag so an enclosing `given` does not
                            // see a stale match from this item.
                            vm.topic_state.set_when_matched(saved_when_matched);
                            let val = e.return_value.unwrap_or(Value::NIL);
                            let val = vm.reify_finite_pipe_value(val)?;
                            push_map_value(produced, val);
                        }
                        Err(mut e) => {
                            // A `return` inside the map block targets the routine
                            // that lexically encloses the block. Stamp the signal
                            // with that routine's callable id (captured in the
                            // closure env) so propagation/out-of-dynamic-scope
                            // detection works when the map is forced lazily after
                            // the enclosing routine has exited.
                            // A `fail` leaves the same routine.
                            crate::runtime::return_target::stamp_exit_target(&mut e, &data.env);
                            return Err(e);
                        }
                    }
                    drop(_readonly_guard);
                    if has_next_phaser {
                        match vm.run_block_loop_phasers(&data, crate::ast::PhaserKind::Next) {
                            Err(e) if e.is_own_last() => {
                                vm.async_state.map_grep_last_depth =
                                    Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                                by_last = true;
                                break;
                            }
                            run => run?,
                        }
                    }
                    i += arity;
                }

                // Run LAST phasers after the map loop completes (natural end or
                // `last`), best-effort.
                if i > 0 {
                    slot.last_call_args = Some(src.buf[i.saturating_sub(arity)..i].to_vec());
                }
                if slot.take_last_phaser(by_last || src.ran_out(produced, produced_base, i)) {
                    // A pull that ran no iteration has no parameters bound
                    // left in the env: `LAST` binds the final call's.
                    match slot.last_call_args.take() {
                        Some(args) if i == 0 => {
                            let _ = vm.call_block_loop_phasers(
                                &data,
                                crate::ast::PhaserKind::Last,
                                args,
                            );
                        }
                        _ => {
                            let _ = vm.run_block_loop_phasers(&data, crate::ast::PhaserKind::Last);
                        }
                    }
                }

                Ok(())
            });

            // Restore original values (was done on every exit of the old loop).
            let written = loop_result.is_ok().then_some((&**code, &data.params[..]));
            self.leave_inline_loop_env(saved, written);
            return loop_result;
        }
        if let Some(func) = func {
            // A callable of several parameters takes its elements a group at a
            // time, as a Block does: a role mixed into one (`-> $a, $b {...}
            // but R`), and a routine by its proto (`.map(&infix:<+>)`). A
            // short final group raises "Too few positionals" from the call, or
            // leaves an optional parameter unbound, as on rakudo.
            let arity = match func.view() {
                ValueView::Mixin(..) => crate::vm::callback_positionals(&func).max(1),
                _ => self.routine_group(&func),
            };
            if arity > 1 {
                let mut i = 0usize;
                while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
                    src.has(i + arity);
                    let end = (i + arity).min(src.buf.len());
                    let chunk: Vec<Value> = src.buf[i..end].to_vec();
                    i = end;
                    out.consumed = consumed_base + i;
                    let value = self.call_until_no_redo(|vm| {
                        vm.vm_call_on_value(func.clone(), chunk.clone(), None)
                    })?;
                    let value = super::callback_containers::kept_result(&func, value);
                    let value = self.reify_finite_pipe_value(value)?;
                    push_map_value(&mut out.produced, value);
                }
                return Ok(());
            }
            let mut i = 0usize;
            while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
                let item = src.buf[i].clone();
                i += 1;
                out.consumed = consumed_base + i;
                // A mixin reaching this loop composes its own `CALL-ME`
                // (`loop_callback` unwraps any other): call it as a callable.
                let as_callable = matches!(func.view(), ValueView::Mixin(..))
                    || matches!(func.view(), ValueView::Sub(data)
                        if !data.assumed_positional.is_empty() || !data.assumed_named.is_empty());
                let value = self.call_until_no_redo(|vm| {
                    let args = vec![item.clone()];
                    if as_callable {
                        vm.vm_call_on_value(func.clone(), args, None)
                    } else {
                        vm.call_sub_value(func.clone(), args)
                    }
                })?;
                let value = super::callback_containers::kept_result(&func, value);
                let value = self.reify_finite_pipe_value(value)?;
                push_map_value(&mut out.produced, value);
            }
            return Ok(());
        }
        let mut i = 0usize;
        while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
            out.produced.push(src.buf[i].clone());
            i += 1;
        }
        out.consumed = consumed_base + i;
        Ok(())
    }

    /// Like `eval_map_over_items` but writes back `$_` mutations to the source
    /// list elements, implementing Raku's rw binding semantics for map.
    /// Uses the same VM fast path as `eval_map_over_items` but checks for
    /// `__mutsu_rw_map_topic__` after each iteration to capture mutations.
    pub(crate) fn eval_grep_over_items(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let (result, _, _) = self.eval_grep_over_items_with_mutated(func, list_items)?;
        Ok(result)
    }

    /// [`Self::eval_grep_over_items`] plus the source index each matched value came
    /// from, for the `:k`/`:kv`/`:p` adverbs. `None` when the grep consumed the
    /// source in multi-element chunks (see
    /// [`Self::eval_grep_over_items_with_mutated`]).
    pub(super) fn eval_grep_over_items_indexed(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
    ) -> Result<(Value, Option<Vec<usize>>), RuntimeError> {
        let (result, _, indices) = self.eval_grep_over_items_with_mutated(func, list_items)?;
        Ok((result, indices))
    }

    /// [`Self::eval_grep_over_items_indexed`] for an adverbed grep, which
    /// hands even a callback of several parameters one element per call.
    // Cost: one callback call per element.
    pub(super) fn eval_grep_one_by_one(
        &mut self,
        func: Option<Value>,
        list_items: Vec<Value>,
    ) -> Result<(Value, Option<Vec<usize>>), RuntimeError> {
        let callback = match &func {
            Some(callback) if self.callback_group(func.as_ref(), true) > 1 => callback.clone(),
            // `.grep(/x/, :k)` asks `ACCEPTS`, which searches the elements of a
            // list; a plain `.grep(/x/)` searches its text.
            Some(regex) if Self::is_regex_like_value(regex) => {
                let regex = regex.clone();
                return self.grep_one_by_one(list_items, |vm, item| {
                    vm.try_match_element(item, &regex)
                });
            }
            _ => return self.eval_grep_over_items_indexed(func, list_items),
        };
        self.grep_one_by_one(list_items, |vm, item| {
            let verdict = vm.call_until_no_redo(|vm| {
                vm.vm_call_on_value(callback.clone(), vec![item.clone()], None)
            })?;
            vm.eval_predicate_truthy(&verdict)
        })
    }

    /// The elements `test` accepts, with their indices.
    // Cost: one `test` per element.
    fn grep_one_by_one(
        &mut self,
        list_items: Vec<Value>,
        mut test: impl FnMut(&mut Self, &Value) -> Result<bool, RuntimeError>,
    ) -> Result<(Value, Option<Vec<usize>>), RuntimeError> {
        let mut found = Vec::new();
        let mut indices = Vec::new();
        for (i, item) in list_items.into_iter().enumerate() {
            if test(self, &item)? {
                found.push(item);
                indices.push(i);
            }
        }
        Ok((Value::array(found), Some(indices)))
    }

    pub(super) fn find_first_match_over_items(
        &mut self,
        func: Option<Value>,
        list_items: &[Value],
        from_end: bool,
    ) -> Result<Option<(usize, Value)>, RuntimeError> {
        self.find_first_match_over_items_in(func, list_items, from_end, &FirstSource::default())
    }

    /// [`Self::find_first_match_over_items`] for items that are the values
    /// of a collection with no element containers (`source.bare_values`: a `Map`'s
    /// or a bare-valued hash's `.values`), whose matcher topic is decided per
    /// element, as for an immutable `List` (#19839).
    // Cost: as `find_first_match_over_items`.
    pub(super) fn find_first_match_over_items_in(
        &mut self,
        func: Option<Value>,
        list_items: &[Value],
        from_end: bool,
        source: &FirstSource<'_>,
    ) -> Result<Option<(usize, Value)>, RuntimeError> {
        // Look through a role-mixed callable the same way `.map`/`.grep` do
        // -- see `todo/tickets/map-rejects-role-mixed-sub-as-callable.md`.
        let func = func.map(Self::unwrap_callable_mixin);
        if let Some(func_ref) = func.as_ref()
            && let Some(res) =
                self.try_first_match_batched_in(func_ref, list_items, from_end, source)
        {
            return res;
        }
        let mut matcher = InterpFirstMatcher(self);
        find_first_match_generic(&mut matcher, func.as_ref(), list_items, from_end)
    }

    /// Batched `.first` over a `Sub` matcher: one compile + closure-env setup,
    /// then a bare `run_reuse` per element with an early exit on the first
    /// match — the same setup-once shape as `eval_grep_over_items_with_mutated`.
    /// The per-element full call machinery (`call_sub_value` /
    /// `call_compiled_closure`: call frame, scoped overlay, captured-env merge,
    /// `&?BLOCK` construction, full binder) costs ~25x more per element, which
    /// made `.first(*.contains(...))` the single hottest line of zef's
    /// Ecosystems populate.
    ///
    /// Returns `None` when the matcher needs the full per-element machinery
    /// (destructuring sub-signature, composed callable, `.assuming` partials,
    /// multi-param blocks), so the caller falls back unchanged.
    /// `source.bare_values`: the items are the values of a collection with no
    /// element containers (see `find_first_match_over_items_in`).
    pub(crate) fn try_first_match_batched_in(
        &mut self,
        func: &Value,
        list_items: &[Value],
        from_end: bool,
        source: &FirstSource<'_>,
    ) -> Option<Result<Option<(usize, Value)>, RuntimeError>> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let ValueView::Sub(data) = func.view() else {
            return None;
        };
        if list_items.is_empty() {
            return Some(Ok(None));
        }
        let data = data.clone();
        if data
            .param_defs
            .iter()
            .any(|pd| {
                pd.sub_signature.is_some()
                    || pd.outer_sub_signature.is_some()
                    // The binder makes the list or Capture.
                    || pd.slurpy
                    || pd.double_slurpy
                    // The binder checks the element.
                    || pd.type_constraint.is_some()
                    || pd.where_constraint.is_some()
                    // The binder makes the copy, as for `.map`.
                    || pd.traits.iter().any(|t| t == "copy")
            })
        {
            return None;
        }
        if !data.assumed_positional.is_empty() || !data.assumed_named.is_empty() {
            return None;
        }
        if sub_is_call_carrier(&data)
            || sub_reads_block_var(&data)
            || sub_declares_named_routines(&data)
            || sub_declares_return(&data)
        {
            return None;
        }
        // A body-less routine Sub (plan-derived, ADR-0019 C6e-3) has nothing
        // for the compile-once path to compile — generic path calls its
        // bytecode.
        if data.body.is_empty() && data.compiled_routine.is_some() {
            return None;
        }
        // A multi-param matcher block would take element tuples; `.first` has
        // no chunking semantics — keep it on the per-element generic path.
        if data.params.len() > 1 {
            return None;
        }

        // Compile once (mirrors grep: the tail statement is normalized so the
        // last expression lands on the stack as the predicate value), reusing
        // a cached compile across repeated calls to this same closure literal,
        // and merge the captured env with caller priority, exactly as the
        // map/grep loops do (`enter_inline_loop_env`).
        let plan = self.inline_loop_plan(
            &data,
            InlineLoopKind::First,
            &mut MapGrepPlanSlot {
                one_value_source: source.one_value,
                array_source: source
                    .elements
                    .is_some_and(|(receiver, _)| holds_element_containers(receiver)),
                ..MapGrepPlanSlot::for_source(source.bare_values)
            },
        );
        let (code, compiled_fns) = (&plan.code, &plan.fns);
        let declares_routines = crate::compiler::Compiler::stmts_declare_routines(&data.body);
        let saved = self.enter_inline_loop_env(&data, &plan);

        let keeps_outer_topic = plan.keeps_outer_topic;
        let outer_topic = self.env.get_sym(crate::symbol::wk::topic()).cloned();
        // Same compile-time verdict the map/grep loops use: the matcher was
        // written directly against a source that provably yields bare items
        // (`(1, 2).first({ $_ = 5 })`), so its implicit topic has no container
        // to assign into -- see `CompiledCode::immutable_topic` and
        // `set_loop_topic_readonly`. `@a.first({ $_ = 5 })` is unaffected: `@a`
        // is not a provably-bare receiver, and this scan already binds the
        // element CONTAINERS for it.
        let immutable_topic = plan.immutable_topic;
            let topic_per_element = plan.topic_per_element;

        let mut found: Option<(usize, Value)> = None;
        // A matcher closure may execute a regex.  Keep the resulting Match
        // outside the nested matcher scope so the caller's dynamic `$/` can be
        // restored after the eager scan completes.
        let mut matched_regex: Option<Value> = None;
        let loop_result: Result<(), RuntimeError> = self.with_nested_registers(|vm| {
            // Scope `state` variables to the closure instance (see
            // `eval_map_over_items`).
            vm.lexicals.state_scope_id.set(Some(vm.callable_state_scope(&data)));
            vm.topic_state.set_topic_source_var(None);
            vm.frame_authoritative = plan.block_authoritative.clone();
            vm.topic_state.topic_owner = source.elements.and_then(|(a, _)| crate::vm::vm_map_grep_pull::array_topic_owner(a));
            let mut array_topic = crate::vm::vm_element_operand_name::ArrayTopic::default();
            let len = list_items.len();
            for scan in 0..len {
                let idx = if from_end { len - 1 - scan } else { scan };
                let item = &list_items[idx];
                array_topic.bind(vm, source.elements.map(|(a, start)| (a, start + idx)), item);
                // A Hash-sourced `Pair` element binds positionally (same as
                // the generic path's `pair_as_positional`).
                let call_item = crate::runtime::utils::pair_as_positional(item);
                'body_redo: loop {
                    if let Some(p) = data.params.first() {
                        // `-> $v` grep/first param: item binding, like map.
                        let bound = match data.param_defs.first() {
                            Some(pd) => {
                                check_rw_loop_param(pd, &call_item, false)?;
                                vm.itemize_plain_scalar_param(pd, call_item.clone())
                            }
                            None if names_scalar_param(p) => {
                                Self::itemize_loop_param(p, call_item.clone())
                            }
                            None => call_item.clone(),
                        };
                        vm.env_mut().insert_sym_noting(plan.param_syms[0], bound);
                    }
                    bind_loop_topic(vm.env_mut(), &call_item, keeps_outer_topic, &outer_topic);
                    let saved_when_matched = vm.topic_state.when_matched();
                    // This loop binds params directly into `env` instead of
                    // going through the call machinery, so `readonly_frames` is
                    // never incremented here; without an open readonly scope the
                    // topic mark would skip the undo journal and leak
                    // permanently (see the sibling comment in the grep loop).
                    let _readonly_guard =
                        crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(vm);
                    vm.lexicals.enter_loop_params(&data.params, &plan.param_syms);
                    set_loop_topic_readonly(vm, immutable_topic, topic_per_element);
                    let mut param_seeds = Vec::new();
                    vm.param_seeds_from_env(&plan, &mut param_seeds);
                    match vm.run_loop_body_seeded(
                        code,
                        compiled_fns,
                        declares_routines,
                        None,
                        &mut param_seeds,
                    ) {
                        Ok(()) => {
                            let pred = vm
                                .take_last_stack_value()
                                .or_else(|| vm.env().get_sym(crate::symbol::wk::topic()).cloned())
                                .unwrap_or(Value::NIL);
                            // A regex used as the predicate leaves its match
                            // in the dynamically scoped `$/`, even though
                            // `.first` returns the original element.  The
                            // callback runs in a nested VM scope; propagate
                            // that match to the caller before the scope is
                            // restored.  HTTP::Tiny uses this to extract the
                            // multipart boundary from a header with
                            // `.first: { /.../ }`.
                            if pred.is_match_instance() {
                                matched_regex = Some(pred.clone());
                                vm.env_mut()
                                    .insert_sym(crate::symbol::wk::match_var(), pred.clone());
                                // The caller may have a compiled local slot for
                                // $/.  The ordinary match opcode writes that slot
                                // directly; this nested matcher only updates the
                                // shared env, so leave the same pending marker
                                // used by call-boundary local reconciliation.
                                vm.coherence.pending_local_updates
                                    .push(("/".to_string(), pred.clone()));
                            }
                            if vm.first_predicate_verdict(&pred, item)? {
                                found = Some((idx, item.clone()));
                            }
                            break 'body_redo;
                        }
                        Err(e) if e.is_own_redo() => continue 'body_redo,
                        // `next` skips the element; `last` stops the scan and
                        // returns the CURRENT element as the match (Rakudo
                        // behaviour, mirrored from `find_first_match_generic`).
                        Err(e) if e.is_own_next() => break 'body_redo,
                        Err(e) if e.is_own_last() => {
                            found = Some((idx, item.clone()));
                            return Ok(());
                        }
                        // A matched `when`/`default` escapes as a succeed
                        // signal instead of returning normally — its value is
                        // the predicate result, same as the `Ok` arm.
                        Err(e) if e.is_succeed() => {
                            vm.topic_state.set_when_matched(saved_when_matched);
                            let pred = e.return_value.unwrap_or(Value::NIL);
                            if pred.is_match_instance() {
                                matched_regex = Some(pred.clone());
                                vm.env_mut()
                                    .insert_sym(crate::symbol::wk::match_var(), pred.clone());
                                vm.coherence.pending_local_updates
                                    .push(("/".to_string(), pred.clone()));
                            }
                            if vm.first_predicate_verdict(&pred, item)? {
                                found = Some((idx, item.clone()));
                            }
                            break 'body_redo;
                        }
                        Err(mut e) if e.is_return() => {
                            // A pointy `sub` matcher is itself a routine, so
                            // the return belongs to this callback and is its
                            // predicate result. A normal closure call catches
                            // that signal at the callback boundary; consume it
                            // here because this path runs the body inline.
                            if data.compiled_code.as_ref().is_some_and(|cc| cc.is_routine)
                                && e.return_target().is_none_or(|target| target.routine == data.id)
                            {
                                let pred = e.return_value.unwrap_or(Value::NIL);
                                if vm.first_predicate_verdict(&pred, item)? {
                                    found = Some((idx, item.clone()));
                                }
                                break 'body_redo;
                            }
                            // A `return` inside the first matcher targets the
                            // callback routine, not the routine containing the
                            // `.first` call. The batched path runs the body
                            // inline, so stamp the signal with the callback's
                            // callable id before it leaves this loop; the
                            // ordinary closure-call path does this at its
                            // call boundary.
                            if e.return_target().is_none()
                                && let Some(target) =
                                    crate::runtime::return_target::return_target_in_env(&data.env)
                            {
                                e.set_return_target(Some(target));
                            }
                            return Err(e);
                        }
                        Err(e) => return Err(e),
                    }
                }
                if found.is_some() {
                    return Ok(());
                }
            }
            Ok(())
        });

        // The matcher block may mutate a captured-outer lexical (`.first({
        // $count++; ... })` — S32-list/first-kv.t "matcher got only executed
        // once"). Its `$count++` landed in the shared `env` during the loop,
        // but the caller's stale `locals` slot must be refreshed on return:
        // the free-var writes are queued for the CallMethod op to drain.
        let written = loop_result.is_ok().then_some((&**code, &data.params[..]));
        self.leave_inline_loop_env(saved, written);
        if let Some(matched) = matched_regex {
            self.env_mut()
                .insert_sym(crate::symbol::wk::match_var(), matched);
            writeback_current_match_locals(self);
        }
        match loop_result {
            Ok(()) => Some(Ok(found)),
            Err(e) => Some(Err(e)),
        }
    }
}

/// Engine-agnostic matcher for `.first` / `first`: decides whether a single
/// element matches the pattern. The only engine-specific part is invoking a
/// `Sub` matcher block (the genuine Category-B fork); `smart_match` for non-block
/// patterns is the interpreter's single shared implementation. Implemented for
/// both the interpreter ([`InterpFirstMatcher`]) and the VM (`VmFirstMatcher`),
/// so the iteration / `:end` / `pair_as_positional` logic lives once in
/// [`find_first_match_generic`].
pub(crate) trait FirstMatcher {
    fn item_matches(&mut self, pattern: &Value, item: &Value) -> Result<bool, RuntimeError>;
}

/// [`FirstMatcher`] backed by the tree-walking interpreter.
pub(crate) struct InterpFirstMatcher<'a>(pub(crate) &'a mut Interpreter);

impl FirstMatcher for InterpFirstMatcher<'_> {
    fn item_matches(&mut self, pattern: &Value, item: &Value) -> Result<bool, RuntimeError> {
        if matches!(pattern.view(), ValueView::Sub(_)) {
            // Pass the element positionally: a Hash-sourced `Pair` would
            // otherwise bind as a named arg, leaving the block with zero
            // positionals (`%h.first({ .value > 1 })`).
            let call_item = crate::runtime::utils::pair_as_positional(item);
            let pred = self.0.call_until_no_redo(|vm| {
                vm.call_sub_value(pattern.clone(), vec![call_item.clone()])
            })?;
            if pred.is_match_instance() {
                self.0
                    .env_mut()
                    .insert_sym(crate::symbol::wk::match_var(), pred.clone());
                self.0
                    .coherence.pending_local_updates
                    .push(("/".to_string(), pred.clone()));
                writeback_current_match_locals(self.0);
            }
            self.0.first_predicate_verdict(&pred, item)
        } else {
            self.0.match_element_text(item, pattern)
        }
    }
}

/// Shared `.first` / `first` scan: return the first (or, with `from_end`, last)
/// `(index, value)` whose element matches `pattern` (or any element when
/// `pattern` is `None`). Engines supply matching through `matcher`.
pub(crate) fn find_first_match_generic(
    matcher: &mut dyn FirstMatcher,
    pattern: Option<&Value>,
    list_items: &[Value],
    from_end: bool,
) -> Result<Option<(usize, Value)>, RuntimeError> {
    // This construct handles `next`/`last`/`redo`, so a loop-control
    // statement raised anywhere in its dynamic extent has somewhere to go
    // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
    // would convert the signal into a thrown `X::ControlFlow` and silently
    // break this loop.
    let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
    if list_items.is_empty() {
        return Ok(None);
    }
    let len = list_items.len();
    for idx in 0..len {
        let actual_idx = if from_end { len - 1 - idx } else { idx };
        let item = list_items[actual_idx].clone();
        let matched = match pattern {
            // A block matcher may run `next`/`last` (loop control). `next` skips
            // the current element (treat as non-matching); `last` stops the scan
            // and returns the CURRENT element as the match (Rakudo behaviour, e.g.
            // `(5,1,2).first({ last if $_ == 1; $_ > 10 })` returns 1).
            Some(p) => match matcher.item_matches(p, &item) {
                Ok(m) => m,
                Err(e) if e.is_own_next() => false,
                Err(e) if e.is_own_last() => return Ok(Some((actual_idx, item))),
                Err(e) => return Err(e),
            },
            None => true,
        };
        if matched {
            return Ok(Some((actual_idx, item)));
        }
    }
    Ok(None)
}
