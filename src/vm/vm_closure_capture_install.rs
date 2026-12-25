//! What a closure's call sees of the scope that created it: the captured env as
//! a tier of the call's frame, and the names that must beat the caller's.

use super::*;
use crate::runtime::scope_stack::ScopeFrame;

/// The creating-frame state of a caller, put aside while a closure's body that
/// makes closures runs on the light call: what `VmCallFrame` keeps of it for
/// the full call. Creating a closure asks it which captures are fresh for each
/// iteration of a loop and which names the frame vouches for.
pub(super) struct ClosureMakingFrame {
    loop_local_vars: ScopeFrame,
    loop_local_saved_env: ScopeFrame,
    block_declared_vars: ScopeFrame,
    active_loop_param_names: ScopeFrame,
    active_loop_rw_param_names: ScopeFrame,
    authoritative: Vec<Symbol>,
    owned: Vec<Symbol>,
}

impl Interpreter {
    /// Give the frame of `data`'s body its own [`ClosureMakingFrame`] state,
    /// and answer the caller's.
    // Cost: O(a), a = the names the closure vouches for.
    pub(super) fn enter_closure_making_frame(
        &mut self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
    ) -> Box<ClosureMakingFrame> {
        let authoritative = crate::runtime::resolution_map_grep::frame_authoritative_set(
            cc,
            &data.authoritative_captures,
            &data.own_cell_captures,
        );
        Box::new(ClosureMakingFrame {
            loop_local_vars: self.topic_state.loop_local_vars.push_frame(),
            loop_local_saved_env: self.topic_state.loop_local_saved_env.push_frame(),
            block_declared_vars: self.lexicals.block_declared_vars.push_frame(),
            active_loop_param_names: self.topic_state.active_loop_param_names.push_frame(),
            active_loop_rw_param_names: self.topic_state.active_loop_rw_param_names.push_frame(),
            authoritative: std::mem::replace(&mut self.frame_authoritative, authoritative),
            owned: std::mem::replace(&mut self.frame_owned, data.owned_captures.clone()),
        })
    }

    /// Give the caller back what [`Self::enter_closure_making_frame`] put aside.
    // Cost: O(1) plus the scopes an abandoned body left open.
    pub(super) fn leave_closure_making_frame(&mut self, caller: Box<ClosureMakingFrame>) {
        let caller = *caller;
        self.topic_state
            .loop_local_vars
            .pop_frame(caller.loop_local_vars);
        self.topic_state
            .loop_local_saved_env
            .pop_frame(caller.loop_local_saved_env);
        self.lexicals
            .block_declared_vars
            .pop_frame(caller.block_declared_vars);
        self.topic_state
            .active_loop_param_names
            .pop_frame(caller.active_loop_param_names);
        self.topic_state
            .active_loop_rw_param_names
            .pop_frame(caller.active_loop_rw_param_names);
        self.frame_authoritative = caller.authoritative;
        self.frame_owned = caller.owned;
    }

    /// Make the current env, a frame's fresh overlay over the caller's, answer
    /// lexicals as `data`'s creation scope did.
    // Cost: O(c), c = the plain lexicals and shared cells of the capture, plus
    // the body's authoritative and owned captures.
    pub(super) fn install_closure_capture(
        &mut self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
    ) {
        // Install the captured env as a TIER below this frame's whole chain
        // (ADR-0092): `overlay -> caller chain -> GLOBAL_BASE -> capture`.
        //
        // That is precedence-identical to the per-key `entry_or_insert_sym_with`
        // merge this replaces — its default was "don't overwrite anything
        // already visible", so the caller chain and the base already beat every
        // captured name — but it is one `Arc` bump instead of ~31 chain-walking
        // `contains_key_sym` probes per call, which #8019 measured inserting
        // *nothing*: the capture had been filtered out of the very chain it was
        // then compared against. Worth ~1 000 instructions per closure call
        // over the ~12-entry capture a `use Test` leaves after #8079 moved the
        // built-in dynamics into a per-interpreter base tier; ADR-0092 §7.5
        // records what that nets out to once the tier's own cost is paid.
        //
        // The block below is now only the OVERWRITE exceptions, which still
        // have to land in the overlay (above the chain, not below it).
        let capture_tier = data.env.capture_view();
        self.env_mut()
            .set_capture_fallback(std::sync::Arc::clone(&capture_tier));
        // A reflective closure's frame skips its callers for a lexical
        // (ADR-12529 phase 3, `env::static_link`). Created at program scope,
        // the live program scope is its outer; created in a call frame, its
        // capture (that frame's scope) answers first.
        // A named sub's code object taken in its declaring activation
        // (#12692) links the same way, its capture (that activation's cells)
        // first wherever it was taken.
        let activation_capture = data.env.is_activation_capture();
        // Created in an `EVAL`'d unit's mainline: the capture is that unit's
        // outermost scope, ahead of the program scope (ADR-12529 A1 (c)).
        let eval_unit = data.env.is_eval_unit_capture();
        if cc.static_name_lookup || activation_capture {
            let program_scope = data.env.is_program_scope_capture();
            let capture_first = activation_capture || eval_unit || !program_scope;
            // Created at program scope inside a nested block: that block's
            // lexicals still answer from the capture (#13595).
            let capture_names = (program_scope && !capture_first)
                .then(|| data.env.program_scope_block_names())
                .flatten();
            self.env_mut().link_static_outer_to_unit(
                capture_first,
                activation_capture,
                capture_names,
            );
        } else {
            // Every other closure resolves a lexical through its capture and
            // the program scope before its callers, which still answer a name
            // neither binds (#18175, `Env::mark_outer_is_capture`).
            self.env_mut().mark_outer_is_capture();
        }
        // EXCEPTION: a `ContainerRef` captured value is a *shared container cell*
        // (box-on-capture, lever C Slice 2). It is the single source of truth for
        // that lexical, so it must OVERWRITE any stale plain value the caller env
        // currently holds (e.g. a later loop iteration's slot re-injection) — the
        // don't-overwrite default would otherwise hide this closure's own cell.
        //
        // This walks `Tier::container_ref_keys`'s memoized subset rather than
        // every entry: `ContainerRef`-ness is a property of each value, not of
        // its key, so it cannot ride the key-set `capture_candidates` memo, but
        // it needs no invalidation of its own either — see that memo's own doc
        // comment for why. Ablated, this scan alone was ~1.5-2% of a closure
        // call over a `use Test` capture (#7565).
        for k in capture_tier.container_ref_keys() {
            // Superset index: look the key up rather than assume it is still
            // present or still bound to a `ContainerRef` (defensive only —
            // `container_ref_keys`'s doc comment is why this tier can never
            // actually go stale in practice).
            // A routine owns its `$_`, `$/` and `$!`: the cell a block shares
            // with the scope that created this routine is not its own.
            if cc.is_routine && k.is_routine_owned() {
                continue;
            }
            let Some(v) = capture_tier.get(&k) else {
                continue;
            };
            if !v.is_container_ref() {
                continue;
            }
            // But a *dynamic* variable (`$*x`) is dynamic-scope: its live value
            // is whatever the current dynamic frame set (e.g. `indir` binds
            // `$*CWD` for its block), NOT the cell the escaping closure captured
            // from its creator. Overwriting here clobbers that dynamic binding
            // (indir.t: `start indir :!d, $p, { ...; $*CWD = 42 }` read the
            // creator's `my $*CWD` instead of the indir-set path). Dynamics are
            // already excluded from `authoritative_free_vars` below for the same
            // reason; do the same for the box-on-capture cell — don't overwrite,
            // so the live dynamic binding stands.
            // A dynamic keeps the don't-overwrite default, which the
            // fallback tier installed above already implements: it provides
            // the captured cell only when no live dynamic frame has one.
            if !k.is_dynamic_var_env_key() {
                // The overwrite only matters when the env resolves `k` to
                // something else: when the frame already answers with this
                // very cell (the common case for an `our` or outer lexical
                // the caller shares with the closure), the insert changes
                // nothing a read can see, and cost ~1.5k Ir per captured
                // cell per call (#7565).
                // `cur` can be the `$/` Match a subst publishes per
                // occurrence: the tag probe keeps it from being materialized.
                let already_this_cell = self.env().get_sym(k).is_some_and(|cur| {
                    cur.is_container_ref()
                        && matches!(
                            (cur.view(), v.view()),
                            (ValueView::ContainerRef(a), ValueView::ContainerRef(b))
                                if crate::gc::Gc::ptr_eq(&a, &b)
                        )
                });
                if !already_this_cell {
                    self.env_mut().insert_sym(k, v.clone());
                }
            }
        }
        // `$_` (the topic) and `$!` (the last error) are LEXICAL in a
        // block: a block lexically captures them from its creation
        // scope and must see those values when called from another
        // routine. The don't-overwrite default (`entry_or_insert_sym`,
        // which checks the chain-walking `contains_key_sym`) hides
        // them because the caller (a `sub`) already reset its OWN
        // `$_`/`$!` before calling this block, so the closure's
        // freshly-empty overlay sees the CALLER's fresh reset via the
        // parent chain and treats that as "already present" — losing
        // the closure's own captured value entirely:
        //
        //     given 42 { my &b = { say $_ }; call-block(&b) }
        //     sub f(&code) { my $d=1; try { code(); $d=0 } }
        //     try { 1+1 }; f { $!.message }   # dies-ok's own shape
        //
        // Without this, `$_`/`$!` inside the block are the callee
        // routine's fresh `Any`/`Nil` instead of the creation scope's
        // real values — `f { $!.message }` above silently returned
        // `Nil` instead of dying, since `Nil.message` doesn't raise
        // the way `Any.message` does (`t/exception-methods.t`).
        // Routines reset both explicitly (`$_` at the `is_routine &&
        // !param` guard in `call_compiled_function_named_inner`; `$!`
        // just below in this function), so this overwrite is safe for
        // non-routine blocks only. Two well-known keys, so this is a
        // direct lookup each rather than a fold into the scan above (#7565).
        if !cc.is_routine {
            for k in [crate::symbol::wk::topic(), crate::symbol::wk::error_var()] {
                if let Some(v) = capture_tier.get(&k) {
                    self.env_mut().insert_sym(k, v.clone());
                }
            }
        }
        // A closure's free variables are lexically bound in its captured env, so an
        // *authoritative* capture must OVERWRITE whatever the caller env happens to
        // hold under the same name. The frame env is a scoped child of the
        // *caller's* env, so without this a caller lexical that merely shares a
        // name shadows the closure's own binding — lexical scoping degrading into
        // dynamic scoping. It bites whenever one closure calls another built by a
        // sibling invocation of the same factory (both frames declare `$me`), e.g.
        // a grammar-actions AST of nested closures: the callee re-read the caller's
        // `@args`, which holds the callee itself, and recursed until the Rust stack
        // blew (roast integration/99problems-41-to-50.t P46).
        //
        // Only `authoritative_free_vars` — plain lexicals the creating frame
        // declares and never mutates after capture — can be installed this way. A
        // capture the creator DOES mutate has a possibly-stale snapshot (mutsu
        // captures by value), so its live value must keep coming from the shared
        // `ContainerRef` cell or, when the escape analysis left it unboxed, the env
        // chain: `my $s = 0; for 1..3 { @cb.push({ $s }) }; $s = 42` must still see
        // 42. Dynamics, the topic, `self` and `__mutsu_*` metadata are excluded for
        // the same reason — they are resolved against the live caller by design.
        for sym in &cc.authoritative_free_vars {
            if let Some(val) = data.env.get_sym(*sym).cloned() {
                self.env_mut().insert_sym(*sym, val);
            }
        }
        // ADR-0055 slice 2: the whole plain-lexical capture beats a same-named
        // binding of the caller (not for a closure whose outer is the live
        // program scope, which reads names through the static link).
        if !(cc.static_name_lookup && data.env.is_program_scope_capture()) {
            let keys: Vec<(Symbol, Value)> =
                capture_tier.collect_unshared(|k| k.with_str(crate::env::is_plain_user_lexical));
            for (k, v) in keys {
                if cc.is_routine && k.is_routine_owned() {
                    continue;
                }
                // A named routine's capture is taken when the routine is
                // registered, before a file-scope `my %h` / `my @a` declared
                // after it has run; the aggregate it holds is then whichever
                // same-named one was visible at that point (another compunit's
                // `%seen{Hash}` for a module's `my %seen{Any}`, #12907). An
                // aggregate is a shared container the live binding already
                // reaches, so a routine keeps that rather than the snapshot.
                if cc.is_routine && k.with_str(|n| n.starts_with(['@', '%'])) {
                    continue;
                }
                self.env_mut().insert_sym(k, v);
            }
        }
        // An enum key this closure read is lexical to the scope that declared it,
        // so the captured binding beats a same-named key the caller sees (a
        // routine's `enum M2 <Normal>` against the caller's `Volume::Normal`).
        if crate::runtime::enum_bare_names::enum_bare_keys_in_use() {
            for key in cc.free_enum_bare_keys() {
                if let Some(val) = data.env.get_sym(*key).cloned() {
                    self.env_mut().insert_sym(*key, val);
                }
            }
        }
        // Runtime transitive vouching (see `SubData::authoritative_captures` and
        // `Interpreter::frame_authoritative`): free vars this closure inherited as
        // authoritative from its creating frame. Same overwrite-install as
        // `authoritative_free_vars` above — a never-written, lexically-authoritative
        // value that a same-named caller lexical must not shadow.
        // `data.authoritative_captures` is installed like `authoritative_free_vars`
        // above. #14573's ablation found the whole-capture loop does NOT subsume
        // it: removing this install fails
        // `t/concurrency/supply/supply-block-reinstantiated.t`,
        // `supply-block-captured-lexical.t`,
        // `supply-whenever-container-parameter-capture.t` and
        // `whenever-callback-recompile-semantics.t` -- a `supply`/`whenever`
        // callback runs in a frame whose `Env` the whole-capture loop does not
        // reach.
        for sym in &data.authoritative_captures {
            if let Some(val) = data.env.get_sym(*sym).cloned() {
                self.env_mut().insert_sym(*sym, val);
            }
        }
        // Per-iteration loop captures (Raku fresh-binding semantics): these free
        // variables were declared in an enclosing loop body when this closure was
        // created, so each iteration's closure froze a distinct value in its
        // captured `data.env` (copy-on-write). Overwrite the caller's current
        // value with this closure's own captured value, so calling the closure
        // *after* the loop reads its iteration's value rather than the loop's
        // final value (which the don't-overwrite merge + dual-store slot
        // re-injection would otherwise leak in). Applied *before* the
        // per-instance-state override below so a mutating loop closure's
        // accumulated state still wins on later calls. See PLAN.md lever C.
        for sym in &data.owned_captures {
            if let Some(val) = data.env.get_sym(*sym).cloned() {
                self.env_mut().insert_sym(*sym, val);
            }
        }
        // `readonly_vars` is keyed by bare name and follows the CALLER's frames,
        // so a readonly parameter of whoever calls this closure must not decide
        // whether its own captured `$x` may be assigned: restore the readonly
        // state those variables had where the closure was created. The call
        // frame pushed above journals the change, so the caller's marks come
        // back on return (#10389).
        self.lexicals
            .reconcile_captured_readonly(data.captured_readonly.as_ref(), cc);
    }
}
