//! Native constructors: concurrency family (lifted from `dispatch_new_unallocated`).

use super::CtorCall;
use crate::runtime::*;
use crate::value::ValueView;

impl Interpreter {
    /// `Promise`.
    pub(super) fn ctor_promise(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path
            // (`try_native_builtin_construct`).
            let explicit = crate::runtime::call_helpers::named_value(&args, "scheduler");
            Ok(Value::promise(
                self.new_bound_promise(crate::sym!("Promise"), explicit),
            ))
    }

    /// `Channel`.
    pub(super) fn ctor_channel(
        &mut self,
        _c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared with the VM's native fast path
            // (`try_native_builtin_construct`).
            Ok(Value::channel(SharedChannel::new()))
    }

    // A Supply is constructed directly only over a `Tappable` (rakudo's
    // `Supply.new(Tappable)`); anything else throws X::Supply::New. Live
    // supplies come from a Supplier, on-demand ones from `Supply.on-demand` /
    // `supply { }`. Internal builders (1.Supply, Supplier.Supply, Proc
    // streams, ...) assemble their Supply instances directly.
    /// `Supply`.
    // Cost: O(1).
    pub(super) fn ctor_supply(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.supply_from_tappable(&args)
    }

    /// `Supplier`, `Supplier::Preserving`.
    pub(super) fn ctor_supplier(
        &mut self,
        c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
        // Shared with the VM's native fast path
        // (`try_native_builtin_construct`).
        let mut attrs = AttrMap::new();
        Self::seed_supplier_state(&mut attrs, class_name.as_str() == "Supplier::Preserving");
        Ok(Value::make_instance(*class_name, attrs))
    }

    /// The state a supplier keeps in its attributes: what it emitted, whether
    /// it is done, the id its taps are registered under and, for a
    /// `Supplier::Preserving`, the flag that makes its supplies replay. Seeds
    /// only the keys `attrs` lacks, so an instance of a user subclass keeps an
    /// attribute it declares under the same name.
    // Cost: O(1).
    pub(crate) fn seed_supplier_state(attrs: &mut AttrMap, preserving: bool) {
        if !attrs.contains_key("done") {
            attrs.insert("done", Value::FALSE);
        }
        let supplier_id = super::native_methods::next_supplier_id();
        attrs.insert("supplier_id", Value::int(supplier_id as i64));
        if preserving {
            attrs.insert("preserving", Value::TRUE);
        } else {
            super::native_methods::state::supplier_mark_plain(supplier_id);
        }
    }

    /// `ThreadPoolScheduler`, `CurrentThreadScheduler`, `Tap`.
    pub(super) fn ctor_threadpoolscheduler(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut attrs = HashMap::new();
        let threads = |name: &str| {
            crate::runtime::call_helpers::named_value(&args, name)
                .filter(crate::runtime::types::value_is_defined)
                // `*` and `Inf`: as many as it takes.
                .map(|v| match crate::runtime::to_float_value(&v) {
                    _ if matches!(v.view(), ValueView::Whatever) => f64::INFINITY,
                    Some(number) => number,
                    None => 0.0,
                })
        };
        if let Some(most) = threads("max_threads") {
            let initial = threads("initial_threads").unwrap_or(0.0);
            if initial > most {
                return Err(RuntimeError::new(format!(
                    "Initial thread pool threads ({initial}) must be less than or equal to maximum threads ({most})"
                )));
            }
            let most = if most.is_finite() { Value::int(most as i64) } else { Value::num(most) };
            attrs.insert(MAX_THREADS.to_string(), most);
        }
        Ok(Value::make_instance(c.class_name, attrs))
    }

    /// `Tap.new(&on-close?)`: a Tap whose `.close` calls `&on-close`, as
    /// a user `Tappable` answers for its subscription (#16888).
    // Cost: O(1).
    pub(super) fn ctor_tap(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut attrs = HashMap::new();
        if let Some(on_close) = args
            .iter()
            .find(|a| !matches!(a.view(), ValueView::Pair(..)))
        {
            if !self.type_matches_value("Callable", on_close) {
                return Err(crate::runtime::methods_object_dispatch_new::constructor_positional_error(
                    c.class_name.as_str(),
                ));
            }
            attrs.insert(TAP_ON_CLOSE.to_string(), on_close.clone());
        }
        Ok(Value::make_instance(c.class_name, attrs))
    }

    /// `Cancellation`.
    pub(super) fn ctor_cancellation(
        &mut self,
        _c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            Ok(Self::cancellation_instance())
    }

    /// `FakeScheduler`.
    pub(super) fn ctor_fakescheduler(
        &mut self,
        _c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared single implementation with the VM's native fast path.
            Ok(crate::runtime::methods_object_native_ctors_misc::build_native_fakescheduler_value())
    }

    /// `Thread`.
    pub(super) fn ctor_thread(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            // `Thread.new(:&code!, :$app_lifetime = False, :$name = '<anon>')`
            // creates the thread WITHOUT starting it -- `.run` does that.
            // The id is allocated here, not at `.run`: rakudo reports a
            // real `.id` on a not-yet-started Thread.
            let mut code = None;
            let mut thread_name = "<anon>".to_string();
            let mut app_lifetime = false;
            for arg in &args {
                match arg.view() {
                    ValueView::Pair(k, v) => match k.as_str() {
                        "code" => code = Some(v.clone()),
                        "name" => thread_name = v.to_string_value(),
                        "app_lifetime" => app_lifetime = v.truthy(),
                        _ => {}
                    },
                    _ => {
                        return Err(
                            crate::runtime::methods_object_dispatch_new::constructor_positional_error(
                                class_name.as_str(),
                            ),
                        );
                    }
                }
            }
            let Some(code) = code else {
                return Err(RuntimeError::new(
                    "Required named parameter 'code' not passed",
                ));
            };
            Ok(Self::new_thread_object(
                *class_name,
                code,
                thread_name,
                app_lifetime,
            ))
    }

    /// `Lock::ConditionVariable`, which only `Lock.condition` makes.
    // Cost: O(1).
    pub(super) fn ctor_lock_conditionvariable(
        &mut self,
        _c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        Err(RuntimeError::typed_msg(
            "X::Lock::ConditionVariable::New",
            "Cannot directly create a ConditionVariable; use the 'condition' method on a lock",
        ))
    }

    /// `Lock`, `Lock::Async`, `Lock::Soft`.
    pub(super) fn ctor_lock(
        &mut self,
        c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            // Shared with the VM's native fast path
            // (`try_native_builtin_construct`).
            let mut attrs = HashMap::new();
            let lock_id = super::native_methods::next_lock_id() as i64;
            attrs.insert("lock-id".to_string(), Value::int(lock_id));
            if class_name.as_str() == "Lock::Async" {
                attrs.insert("async".to_string(), Value::TRUE);
            }
            Ok(Value::make_instance(*class_name, attrs))
    }
}

/// The attribute holding a `Tap.new` block, run by every `.close`.
pub(crate) const TAP_ON_CLOSE: &str = "on_close";

/// The attribute of a `ThreadPoolScheduler` made with `:max_threads`.
pub(crate) const MAX_THREADS: &str = "max_threads";
