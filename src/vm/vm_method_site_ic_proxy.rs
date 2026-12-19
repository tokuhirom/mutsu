//! The method-site inline cache for a `Proxy` subclass's `.VAR` object
//! (#14855).
//!
//! `$p.VAR.is-set` on `class P is Proxy` (AttrX::Mooish's `AttrProxy` asks
//! about eight such questions per lazy build) is a call of P's own method
//! with the Proxy as the invocant. The full `CallMethod` path reaches it only
//! at `try_proxy_subclass_var_method`, deep in the compiled-method dispatch,
//! after the whole probe chain in front of it has declined the receiver: a
//! third of the call's cost.
//!
//! The site cache classifies such a receiver by its subclass, as it does an
//! ordinary instance by its class (ADR-21132 D5: receiver classification
//! before the lookup). A site whose call `try_proxy_subclass_var_method`
//! answered records a [`MethodSiteIcAction::ProxyVar`] entry for the
//! subclass; the next call there with the `.VAR` object of a Proxy of that
//! subclass goes straight to `try_proxy_subclass_var_method`, which re-checks
//! its own guards (a public accessor of that name, a wrap chain, a user
//! `^find_method`, the method still being the subclass's) on every call and
//! declines to the full path when one fails.
//!
//! The entry answers only a `CallMethod` site (a receiver that is a value,
//! never a variable the call could write back to) whose arguments are plain
//! values: a `Junction` must autothread, a lazy `Seq` must be reified, and a
//! `|` spread changes the argument count, all on the full path.

use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;

/// The subclass of a `Proxy` subclass's `.VAR` object, or `None` for any
/// other value.
// Cost: O(1): a tag probe, then one view decode for a Proxy.
#[inline]
pub(super) fn proxy_var_object_class(value: &Value) -> Option<Symbol> {
    if !value.is_proxy_value() {
        return None;
    }
    match value.view() {
        ValueView::Proxy {
            subclass: Some((class, _)),
            var_object: true,
            ..
        } => Some(*class),
        _ => None,
    }
}

/// The class the site cache keys `receiver` under, and whether it is a
/// Proxy subclass's `.VAR` object; `None` for a receiver it never answers.
// Cost: as [`proxy_var_object_class`].
#[inline]
pub(super) fn site_ic_receiver_class(receiver: &Value) -> Option<(Symbol, bool)> {
    match receiver.as_instance() {
        Some(crate::value::InstancePeek { class_name, .. }) => Some((class_name, false)),
        None => proxy_var_object_class(receiver).map(|class| (class, true)),
    }
}

/// The instance an itemized or element container `receiver` holds, when a
/// call of `method` on it runs on that instance: not `.VAR` (which asks for
/// the container) and not a method a raw-invocant routine may bind through
/// the container (ADR-0067).
// Cost: O(1): a tag probe and, for an element container, one cell read.
pub(super) fn site_ic_contained_instance(receiver: &Value, method: Symbol) -> Option<Value> {
    let inner = match receiver.view() {
        ValueView::Scalar(inner) => inner.clone(),
        ValueView::ContainerRef(_) => receiver.deref_container(),
        _ => return None,
    };
    if !inner.is_instance_value()
        || super::vm_receiver_classify::reflects_container(method.as_str())
        || crate::runtime::raw_invocant::raw_invocant_method_possible_for(method)
    {
        return None;
    }
    Some(inner)
}

impl Interpreter {
    /// `try_proxy_subclass_var_method` is about to answer a call of `method`
    /// with `arity` arguments on the `.VAR` object of a `class` Proxy:
    /// record it for the armed `CallMethod` site, if any.
    // Cost: O(1); a record clones nothing but the entry.
    pub(super) fn note_proxy_var_site(&mut self, class: Symbol, method: Symbol, arity: usize) {
        if !self
            .caches
            .method_site_ic_site
            .is_some_and(|arm| arm.call_method && arm.method == method && arm.arity == arity)
        {
            return;
        }
        if !self.method_site_ic_gates_clear()
            || self.types.registry().method_sym_ever_wrapped(method)
        {
            self.caches.method_site_ic_site = None;
            return;
        }
        self.install_method_site_ic(class, method, arity, MethodSiteIcAction::ProxyVar);
    }

    /// Replay a `ProxyVar` entry for the `CallMethod` at `code.ops[ip]`:
    /// the receiver and its `arity` arguments are on the stack. `None`
    /// leaves the stack as it was, for the full path.
    // Cost: O(a) to move the arguments, a = arguments, plus the method call.
    pub(super) fn run_method_site_ic_proxy(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        method: Symbol,
        arity: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethod {
            arg_sources_idx, ..
        } = code.ops[ip]
        else {
            return None;
        };
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let mut decoded = None;
        if arity > 0 {
            if !self.stack[target_idx + 1..]
                .iter()
                .all(|a| a.is_plain_argument() && !a.is_varref() && !a.needs_hllize_for_binding())
            {
                return None;
            }
            decoded = self.decode_arg_sources_shared(code, arg_sources_idx);
            if decoded.as_ref().is_some_and(|(_, spread)| *spread) {
                return None;
            }
        }
        let args = self.stack.split_off(target_idx + 1);
        let target = self.stack.pop()?;
        self.sync_source_line(code, ip);
        if arity == 0 {
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
        } else {
            self.dispatch
                .set_pending_call_arg_sources_shared(decoded.map(|(names, _)| names));
        }
        let Some(result) = self.try_proxy_subclass_var_method(&target, method, &args) else {
            self.dispatch.set_pending_call_arg_sources(None);
            self.stack.push(target);
            self.stack.extend(args);
            return None;
        };
        self.dispatch.set_pending_call_arg_sources(None);
        match result {
            Ok(value) => {
                self.stack.push(value);
                self.drain_and_reconcile_after_cached_call(code);
                Some(Ok(()))
            }
            Err(e) => Some(Err(e)),
        }
    }
}
