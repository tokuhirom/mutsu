//! A capture-free WhateverCode literal passed straight to a built-in
//! `.map`/`.grep`/`.first` is built once per site (ADR-22833 Amendment 2, B2).
//!
//! `@a.map(* ~ "x")` built a fresh closure on every evaluation: about 2.5k
//! instructions to build and 1.3k to drop, for a value that is the same every
//! time when the body reads nothing through its environment
//! (`CompiledCode::capture_free_closure`). The site may reuse the closure it
//! built before when no code can tell the two apart:
//!
//! * the `MakeLambda` is a WhateverCode whose value is the sole positional
//!   argument of the `CallMethod`/`CallMethodMut` that follows it (only a
//!   `ContainerizePair` in between, which leaves a code object alone), with
//!   no modifier, quoted name, named or rw-source argument;
//! * the receiver, already on the stack below, is a built-in `Array`, `List`,
//!   `Seq` or `Range` value, and nothing can replace the built-in method for
//!   it: no user `^find_method`, no wrap chain, no user override, `augment`
//!   or mixin of the method, no row-skipping declaration;
//! * the closure was built at this site under the same package and `fatal`
//!   mode.
//!
//! A built-in `.map`/`.grep` keeps the callback only inside its `MapGrep`
//! Seq and `.first` only for the call, so no user code receives the closure
//! to store, wrap, mix into or compare. Two Seqs alive at once may share it:
//! a capture-free closure holds no state, so the calls cannot interfere.
//! `MUTSU_MAP_PLAN_SHARE=off` turns the reuse off.

use super::*;

/// The closures built at reusing sites, by the address of the closure
/// literal's compiled body. Each entry holds that body, so the address stays
/// its own while the entry lives.
#[derive(Default)]
pub(crate) struct SiteWhateverClosures {
    entries: rustc_hash::FxHashMap<usize, SiteWhatever>,
}

struct SiteWhatever {
    closure: Value,
    package: crate::symbol::Symbol,
    fatal: bool,
}

/// Sites remembered at once; past this the table starts over.
const MAX_SITES: usize = 256;

/// Whether the reuse is on: `MUTSU_MAP_PLAN_SHARE=off` turns it off.
// Cost: O(1) after the first call.
fn reuse_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_MAP_PLAN_SHARE").map_or(true, |v| v != "off"))
}

/// The method the WhateverCode at `ip` is the sole argument of, if the ops
/// after it are a plain one-argument built-in-collection call.
// Cost: O(1).
fn consuming_call(code: &CompiledCode, ip: usize) -> Option<u32> {
    let mut next = ip + 1;
    if matches!(code.ops.get(next), Some(OpCode::ContainerizePair)) {
        next += 1;
    }
    match code.ops.get(next)? {
        OpCode::CallMethod {
            name_idx,
            arity: 1,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } => Some(*name_idx),
        OpCode::CallMethodMut {
            name_idx,
            arity: 1,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } => Some(*name_idx),
        _ => None,
    }
}

impl Interpreter {
    /// Push the closure the `MakeLambda` at `ip` would build, reusing the
    /// one this site built before when nothing can tell them apart (see the
    /// module doc). `false`: nothing was pushed, and the caller builds it.
    // Cost: O(1) to decline or reuse (hash probes); O(m * c) for the
    // override query, m = MRO depth, c = candidates per level.
    pub(super) fn try_reuse_site_whatever(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        idx: u32,
        cc_idx: Option<u32>,
    ) -> Result<bool, RuntimeError> {
        if !reuse_enabled() {
            return Ok(false);
        }
        let Some(cc_idx) = cc_idx else {
            return Ok(false);
        };
        let Some(body) = code.closure_compiled_codes.get(cc_idx as usize) else {
            return Ok(false);
        };
        if !body.capture_free_closure() {
            return Ok(false);
        }
        let Some(name_idx) = consuming_call(code, ip) else {
            return Ok(false);
        };
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !matches!(name, "map" | "grep" | "first") {
            return Ok(false);
        }
        let Some(crate::ast::Stmt::SubDecl {
            param_defs,
            return_type: None,
            custom_traits,
            ..
        }) = code.stmt_pool.get(idx as usize)
        else {
            return Ok(false);
        };
        if !custom_traits.is_empty()
            || !param_defs.iter().all(|pd| {
                pd.type_constraint.is_none()
                    && pd.where_constraint.is_none()
                    && pd.default.is_none()
                    && pd.sub_signature.is_none()
                    && pd.outer_sub_signature.is_none()
                    && pd.traits.is_empty()
            })
        {
            return Ok(false);
        }
        let Some(receiver) = self.stack.last().cloned() else {
            return Ok(false);
        };
        let builtin_receiver = match receiver.view() {
            ValueView::Array(_, kind) => !matches!(kind, crate::value::ArrayKind::Shaped),
            ValueView::Seq(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..) => true,
            _ => false,
        };
        if !builtin_receiver
            || self.accessor_ref().get()
            || crate::runtime::find_method_intercept::any_user_find_method()
            || self.types.registry().has_any_method_wrap_chains()
            || self.types.wrap_chains_may_reach(&receiver)
        {
            return Ok(false);
        }
        let method_sym = code.const_sym(name_idx);
        if self.native_lever_a_user_override_sym(&receiver, method_sym)
            || self.call_skips_rows(&receiver, method_sym, &[])?
        {
            return Ok(false);
        }
        let key = std::sync::Arc::as_ptr(body) as usize;
        let package = self.lexical_closure_package_sym();
        let fatal = self.module.lexical_fatal_mode;
        if let Some(hit) = self.caches.site_whatever_closures.entries.get(&key)
            && hit.package == package
            && hit.fatal == fatal
        {
            let closure = hit.closure.clone();
            #[cfg(debug_assertions)]
            debug_check_reused_whatever(&closure);
            // Counted as a creation, as a fresh build would be: a routine
            // registry restore gate reads this counter.
            self.closures_created += 1;
            self.lexicals
                .note_frame_lexical_closure_body(code, idx, &Some(body.clone()));
            crate::vm::vm_stats::record_dispatch_entry_outcome("makelambda", "site-reuse");
            self.stack.push(closure);
            return Ok(true);
        }
        self.exec_make_lambda_op(code, idx, Some(cc_idx), true)?;
        let Some(closure) = self.stack.last().cloned() else {
            return Ok(true);
        };
        let table = &mut self.caches.site_whatever_closures.entries;
        if table.len() >= MAX_SITES {
            table.clear();
        }
        table.insert(
            key,
            SiteWhatever {
                closure,
                package,
                fatal,
            },
        );
        Ok(true)
    }
}

/// A reused closure's env holds only the WhateverCode type marker: anything
/// else would be state a second user could observe.
// Cost: O(e), e = env entries (debug builds only).
#[cfg(debug_assertions)]
fn debug_check_reused_whatever(closure: &Value) {
    let ValueView::Sub(data) = closure.view() else {
        panic!("ADR-22833 B2: a reused site closure is not a Sub");
    };
    let marker = crate::symbol::well_known::callable_type();
    assert!(
        data.env.keys().all(|sym| *sym == marker),
        "ADR-22833 B2: a reused site closure carries env entries"
    );
    assert!(
        data.assumed_positional.is_empty() && data.assumed_named.is_empty(),
        "ADR-22833 B2: a reused site closure has assumed arguments"
    );
}
