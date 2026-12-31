//! The method-call site inline cache (`vm_method_site_ic`) for a call on a
//! type object (`P.make`, `self.helper` inside a method called as `P.m`),
//! and on a role's, which runs on the role's pun (#17228).
//!
//! The plain-method lane has planned such calls since #7573, keyed apart from
//! the same call on an instance by `type_object_marker`, but the site cache
//! only answered instances: a `CallMethodMut` on a type object walked every
//! probe up to the lane, and a `CallMethod` (which has no such lane) resolved
//! the method anew on every call.
//!
//! # Why a type object's entry may answer
//!
//! A type object carries nothing but its class, so whatever the skipped
//! probes decide is a function of the class, the method name and the argument
//! keys, as it is for an instance. The entry is recorded at the same points
//! as an instance's: by the lane that just replayed the plan, or by the
//! dispatch tail that every probe declined to answer. Its key is the site
//! with [`TYPE_OBJECT_SITE`] set, so `P.m` and `P.new.m` at one site (which a
//! `:U` / `:D` multi tells apart) never read each other's entry, and a reader
//! that looks up instances by `ip` (a JIT arm, a loop kernel) never sees one.
//!
//! A role's type object is not planned itself: the call puns the role. The
//! two pun memos (`role_default_pun_memo_hit`, `param_role_pun_memo_get`)
//! hold the class a call of this name was re-dispatched to under the current
//! registry; a hit puts that class's type object on the stack, as the
//! re-dispatch does, and answers from its entry.

use super::vm_method_call_plan::type_object_marker;
use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;

/// Set in the `ip` half of a site's key for a type-object receiver. A chunk
/// never has 2^31 ops.
const TYPE_OBJECT_SITE: u32 = 1 << 31;

/// The key of `site` for a type-object receiver.
// Cost: O(1).
#[inline]
pub(super) fn type_object_site(site: (usize, u32)) -> (usize, u32) {
    (site.0, site.1 | TYPE_OBJECT_SITE)
}

impl Interpreter {
    /// Answer the call of `method` at `code.ops[ip]` on a type object from
    /// its site's entry. `None`: no entry applies, and nothing was changed.
    // Cost: O(1) to refuse; a hit as `run_method_site_ic_plan`, plus, for a
    // role, a pun memo probe (`param_role_pun_memo_get`).
    pub(super) fn try_type_object_site_ic(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        site: (usize, u32),
        method: Symbol,
        arity: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let receiver = &self.stack[target_idx];
        if receiver.is_lazy_match_value() {
            return None;
        }
        let key = type_object_site(site);
        let (class, pun) = match receiver.view() {
            ValueView::Package(name) if self.has_type_object_entry(key, name) => (name, false),
            ValueView::Package(name) => (self.role_default_pun_memo_hit(name, method)?, true),
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => (
                self.param_role_pun_memo_get(base_name, type_args, method)?,
                true,
            ),
            ValueView::Mixin(inner, _) if inner.is_package_value() => {
                return self.try_mixin_type_object_site(code, ip, key, method, arity);
            }
            ValueView::Mixin(..) => return self.try_value_mixin_site(code, ip, method, arity),
            _ => return None,
        };
        let (action, write_generation) = self.method_site_ic_entry(key, class, method)?;
        let plan = match action {
            MethodSiteIcAction::Plan { arg_keys, plan } => (arg_keys, plan),
            MethodSiteIcAction::Unplanned => {
                // Nothing to replay, and nothing to decide again.
                self.caches.method_site_ic_site = None;
                return None;
            }
            _ => return None,
        };
        if !self
            .types
            .method_site_ic_plan_current(class, method, write_generation)
        {
            return None;
        }
        let role =
            pun.then(|| std::mem::replace(&mut self.stack[target_idx], Value::package(class)));
        let hit = self.run_method_site_ic_plan(code, ip, method, &plan.0, &plan.1);
        if hit.is_some() {
            self.caches.method_site_ic_site = None;
        } else if let Some(role) = role {
            self.stack[target_idx] = role;
        }
        hit
    }

    /// Whether the type-object site `key` holds an entry for `class`.
    // Cost: O(1).
    fn has_type_object_entry(&self, key: (usize, u32), class: Symbol) -> bool {
        self.caches
            .method_site_ic
            .contains_key(&(key.0, key.1, class))
    }

    /// [`Self::install_method_site_ic`] for a call the armed site made on the
    /// type object of `class`.
    // Cost: as `install_method_site_ic`.
    pub(super) fn install_type_object_site_ic(
        &mut self,
        class: Symbol,
        method: Symbol,
        arity: usize,
        action: MethodSiteIcAction,
    ) {
        let Some(arm) = self.caches.method_site_ic_site.as_mut() else {
            return;
        };
        arm.key = type_object_site(arm.key);
        self.install_method_site_ic(class, method, arity, action);
    }

    /// The plain-method lane (either gate) answered the armed site's call on
    /// a type object with `plan` under `lane_keys`: record it for the site.
    // Cost: O(a) to copy the argument keys, a = arguments; once per site,
    // class and registry generation.
    pub(super) fn note_type_object_lane_plan(
        &mut self,
        (class, method): (Symbol, Symbol),
        lane_keys: &[Symbol],
        arity: usize,
        plan: &std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>,
    ) {
        if self.caches.method_site_ic_site.is_none() {
            return;
        }
        // The lane's own marker is not an argument's key.
        let arg_keys: std::sync::Arc<[Symbol]> = lane_keys
            .iter()
            .copied()
            .filter(|key| *key != type_object_marker())
            .collect();
        self.install_type_object_site_ic(
            class,
            method,
            arity,
            MethodSiteIcAction::Plan {
                arg_keys,
                plan: std::sync::Arc::clone(plan),
            },
        );
    }

    /// Put the pun class of a role type object at `stack[receiver_idx]` in
    /// its place, when a call of `method` on it was re-dispatched there
    /// before (`role_default_pun_memo_hit`): the lanes in front of that
    /// re-dispatch then see the class whose method runs.
    // Cost: O(1).
    pub(super) fn pun_memoized_role_receiver(&mut self, receiver_idx: usize, method: Symbol) {
        if self.caches.role_default_pun_memo.is_empty()
            || !self.stack[receiver_idx].is_package_value()
        {
            return;
        }
        let ValueView::Package(role) = self.stack[receiver_idx].view() else {
            return;
        };
        if let Some(pun) = self.role_default_pun_memo_hit(role, method) {
            self.stack[receiver_idx] = Value::package(pun);
        }
    }
}
