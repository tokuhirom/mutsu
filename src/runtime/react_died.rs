//! Helpers for wrapping errors in `X::React::Died` when a `react` block
//! encounters an unhandled exception from a supply.

use super::react_whenever::ReactSubscription;
use super::*;
use crate::meta_ns::MetaNs;
use crate::runtime::native_methods::take_supply_channel;
use crate::symbol::Symbol;
use crate::value::AttrMap;

impl Interpreter {
    /// Rethrow a `react` block's death the way rakudo does: the original
    /// exception with the `X::React::Died` role mixed in, so `.message`,
    /// `.Str` and type checks (`~~ X::AdHoc`) still see the original, and
    /// only `.gist` explains it (see `wrapper_role_gist`). The role's
    /// `react-backtrace` records where the react block was when it died.
    ///
    /// A `return` signal is not an exception: a `whenever` body is a block, so
    /// its `return` leaves the routine enclosing the `react` and passes through
    /// untouched. So does its `fail`.
    pub(crate) fn wrap_react_died(&mut self, inner: RuntimeError) -> RuntimeError {
        if inner.is_return() || self.is_fail_to_live_routine(&inner) {
            return inner;
        }
        // A broken promise's bare reason (`$p.break('nope')`) arrives as the
        // payload itself; rakudo dies with it as an `X::AdHoc`.
        let ex = match inner.exception.as_deref() {
            Some(ex) if crate::runtime::promise_errors::is_exception_object(ex) => ex.clone(),
            Some(payload) => self.as_exception_value(payload.clone()),
            None => inner.exception_value(),
        };
        let ex = with_error_backtrace(ex, &inner);
        let role = Value::package(Symbol::intern(
            crate::runtime::wrapper_role_gist::REACT_DIED_ROLE,
        ));
        let Ok(mixed) = self.eval_does_values(ex, role) else {
            return inner;
        };
        let mixed = match mixed.view() {
            ValueView::Mixin(base, mixins) => {
                let mut mixins = (**mixins).clone();
                mixins.insert(
                    MetaNs::Attr
                        .owned_key_for_str(crate::runtime::wrapper_role_gist::REACT_BACKTRACE_ATTR),
                    self.build_backtrace_value(),
                );
                Value::mixin_with_state(base.as_ref().clone(), mixins)
            }
            _ => mixed,
        };
        // An uncaught one reports its gist, as rakudo's top-level handler does.
        let gist = match self.wrapper_role_gist(&mixed) {
            Some(Ok(g)) => g.to_string_value(),
            _ => inner.message.to_string(),
        };
        let mut err = RuntimeError::new(gist);
        err.exception = Some(Box::new(mixed));
        // The error that unwinds is a NEW one, so the verdict a `CATCH` that
        // already ran inline at the `die` stamped on `inner` (ADR-0072) has to
        // be carried over, or the region owning that `CATCH` would run it again
        // (#16054).
        err.set_catch_inline_verdict(inner.catch_inline_verdict());
        err
    }


    /// Rethrow a `react` block's death as `X::React::Died` unless the
    /// exception already carries the role (a nested react).
    pub(crate) fn wrap_react_died_if_needed(&mut self, err: RuntimeError) -> RuntimeError {
        if let Some(ref ex) = err.exception
            && let ValueView::Mixin(_, mixins) = ex.as_ref().view()
            && mixins.contains_key(
                &MetaNs::Role.owned_key_for_str(crate::runtime::wrapper_role_gist::REACT_DIED_ROLE),
            )
        {
            return err;
        }
        self.wrap_react_died(err)
    }

    /// Deliver an on-demand `supply { ... }` body failure to the subscribing
    /// `whenever`'s `QUIT` phasers before it is allowed to become an
    /// `X::React::Died` (issue #8185).
    ///
    /// raku hands an exception thrown inside a supply block to that supply's
    /// consumer as a *quit*; only an unhandled one dies the enclosing `react`.
    /// `err` is the body's failure — a `die`, or a Rust panic the VM boundary
    /// has already converted into a catchable `X::AdHoc` ("Internal error:
    /// ..."), so a mutsu bug in a supply worker reaches `QUIT` instead of
    /// vanishing with the worker.
    ///
    /// Returns `Ok(true)` when a `QUIT` phaser consumed the failure (the caller
    /// retires the subscription and keeps the react alive) and `Ok(false)` when
    /// it did not (the caller dies the react as before). A control signal of the
    /// `QUIT` phaser, such as the `done` a phaser body commonly ends with,
    /// propagates to the caller.
    ///
    /// The subscribing `whenever`'s own body may have died while the supply
    /// emitted to it. That is no quit of its source: its phasers do not see it.
    /// An exception a phaser throws, or passes on because nothing in it
    /// matched, takes the place of `err`.
    // Cost: O(q) plus the phasers, q = `quit_callbacks`.
    pub(crate) fn deliver_supply_body_quit(
        &mut self,
        quit_callbacks: &[Value],
        err: &mut RuntimeError,
    ) -> Result<bool, RuntimeError> {
        if err.take_from_downstream_tap() || quit_callbacks.is_empty() {
            return Ok(false);
        }
        let reason = err
            .exception
            .as_deref()
            .cloned()
            .unwrap_or_else(|| Value::str(err.message.to_string()));
        for quit_cb in quit_callbacks {
            if let Err(thrown) = self.call_whenever_quit_phaser(quit_cb.clone(), reason.clone()) {
                if thrown.control.is_some() {
                    return Err(thrown);
                }
                *err = thrown;
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Check if a value is a subscription registration from `whenever` inside `supply`.
    pub(crate) fn is_supply_subscription_registration(value: &Value) -> bool {
        if let ValueView::Array(items, ..) = value.view()
            && items.len() >= 2
        {
            matches!(
                items[0].view(),
                ValueView::Instance { class_name, .. }
                    if crate::value::supply_class::is_supply_class(class_name)
                        || class_name == crate::sym!("Supplier")
                        || class_name == crate::sym!("Supplier::Preserving")
            ) || matches!(
                items[0].view(),
                ValueView::Promise(_) | ValueView::Channel(_)
            )
        } else {
            false
        }
    }

    /// Convert a subscription registration Value into a ReactSubscription.
    /// Used when `supply { whenever ... { ... } }` creates inner subscriptions
    /// that need to be processed by the outer react's event loop.
    pub(crate) fn value_to_react_subscription(
        &mut self,
        sub_val: &Value,
    ) -> Option<ReactSubscription> {
        let ValueView::Array(items, ..) = sub_val.view() else {
            return None;
        };
        if items.len() < 2 {
            return None;
        }
        let source = &items[0];
        let callback = items[1].clone();
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = source.view()
        {
            if class_name != crate::sym!("Supply") {
                return None;
            }
            crate::runtime::builtins_system_async::rearm_signal_supply(&(attributes).as_map());
            // `map`/`grep` stages over a stream the drive loop reads itself
            // (`Supply.interval(...).map(...)`) run as stages of the stream's
            // own subscription, as at the react's top level (#21808).
            let staged = Self::wrap_proc_derived_stages(
                &attributes.as_map(),
                callback.clone(),
                items
                    .get(2)
                    .and_then(react_value_array_items)
                    .unwrap_or_default(),
            );
            let root_attrs = staged
                .as_ref()
                .map(|(root, _, _)| root.clone())
                .unwrap_or_else(|| (*attributes.as_map()).clone());
            let supply_id = self.resolve_supply_channel_id_for_react(&root_attrs);
            let is_lines = root_attrs.get("is_lines").is_some_and(Value::truthy);
            let line_chomp = root_attrs.get("line_chomp").is_none_or(Value::truthy);
            let head_limit = extract_supply_head_limit(&(attributes).as_map())
                .or_else(|| extract_supply_head_limit(&root_attrs));
            if let Some(sid) = supply_id
                && let Some(rx) = take_supply_channel(sid)
            {
                let (callback, staged_lasts) = match staged {
                    Some((_, cb, lasts)) => (cb, Some(lasts)),
                    None => (callback, None),
                };
                let last_cbs = staged_lasts.unwrap_or_else(|| {
                    items
                        .get(2)
                        .and_then(react_value_array_items)
                        .unwrap_or_default()
                });
                let quit_cbs = items
                    .get(3)
                    .and_then(react_value_array_items)
                    .unwrap_or_default();
                return Some(ReactSubscription {
                    receiver: Some(rx),
                    close_callbacks: extract_supply_on_close_cbs(&root_attrs),
                    last_callbacks: last_cbs,
                    quit_callbacks: quit_cbs,
                    is_lines,
                    line_chomp,
                    head_limit,
                    ..ReactSubscription::new(callback)
                });
            }
            // A `Channel.Supply` carries the channel itself: it is drained from
            // the loop as one more consumer of the queue, exactly as the
            // top-level subscription builder does (`build_react_subscriptions`).
            // Without this a `supply { whenever $x.Supply.Channel.Supply { ... } }`
            // body's inner subscription was dropped here and replayed as a finite
            // source, so nothing it was fed afterwards arrived (#16026).
            if let Some(ValueView::Channel(ch)) = attributes.as_map().get(crate::sym!("channel")).map(Value::view)
            {
                let last_cbs = items
                    .get(2)
                    .and_then(react_value_array_items)
                    .unwrap_or_default();
                let quit_cbs = items
                    .get(3)
                    .and_then(react_value_array_items)
                    .unwrap_or_default();
                return Some(ReactSubscription {
                    channel: Some(ch.clone()),
                    close_callbacks: extract_supply_on_close_cbs(&(attributes).as_map()),
                    last_callbacks: last_cbs,
                    quit_callbacks: quit_cbs,
                    is_lines,
                    head_limit,
                    ..ReactSubscription::new(callback)
                });
            }
            if let Some(ValueView::Int(sid)) =
                attributes.as_map().get(crate::sym!("supplier_id")).map(Value::view)
            {
                let last_cbs = items
                    .get(2)
                    .and_then(react_value_array_items)
                    .unwrap_or_default();
                let quit_cbs = items
                    .get(3)
                    .and_then(react_value_array_items)
                    .unwrap_or_default();
                return Some(ReactSubscription {
                    supplier_id: Some(sid as u64),
                    close_callbacks: extract_supply_on_close_cbs(&(attributes).as_map()),
                    last_callbacks: last_cbs,
                    quit_callbacks: quit_cbs,
                    is_lines,
                    head_limit,
                    ..ReactSubscription::new(callback)
                });
            }
        }
        None
    }

    // Helpers that duplicate subtest.rs private helpers (to avoid
    // visibility issues).




    fn resolve_supply_channel_id_for_react(&self, attributes: &AttrMap) -> Option<u64> {
        if let Some(ValueView::Int(parent_id)) = attributes.get("parent_supply_id").map(Value::view)
        {
            return Some(parent_id as u64);
        }
        if let Some(ValueView::Int(id)) = attributes.get("supply_id").map(Value::view) {
            return Some(id as u64);
        }
        None
    }
}

/// `ex` with the backtrace `err` carries, unless the exception instance
/// already has one of its own.
fn with_error_backtrace(ex: Value, err: &RuntimeError) -> Value {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = ex.view()
    else {
        return ex;
    };
    if attributes.contains_key("backtrace") {
        return ex;
    }
    let Some(text) = err.backtrace().filter(|t| !t.is_empty()) else {
        return ex;
    };
    let mut attrs = attributes.as_map().clone();
    attrs.insert(
        "backtrace".to_string(),
        crate::runtime::Interpreter::backtrace_value_from_string_with_runtime(text, true),
    );
    Value::make_instance(class_name, attrs)
}

pub(super) fn extract_supply_head_limit(attributes: &AttrMap) -> Option<usize> {
    if let Some(ValueView::Int(n)) = attributes.get("head_limit").map(Value::view) {
        Some(n as usize)
    } else {
        None
    }
}

fn extract_supply_on_close_cbs(attributes: &AttrMap) -> Vec<Value> {
    if let Some(ValueView::Array(callbacks, ..)) =
        attributes.get("on_close_callbacks").map(Value::view)
    {
        callbacks.to_vec()
    } else {
        Vec::new()
    }
}

fn react_value_array_items(value: &Value) -> Option<Vec<Value>> {
    if let ValueView::Array(items, ..) = value.view() {
        Some(items.to_vec())
    } else {
        None
    }
}
