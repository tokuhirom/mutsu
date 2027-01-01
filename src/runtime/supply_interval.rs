//! `Supply.interval($seconds, $delay?, :$scheduler)`: a supply that ticks
//! `0, 1, 2, ...` every `$seconds` (ADR-11276 §9.196, a class-method row).

use super::*;
use crate::value::HostValueExt;
use std::collections::HashMap;

impl Interpreter {
    /// `Supply.interval`: driven by the scheduler a `:scheduler` (or a user
    /// `$*SCHEDULER`) names, else by the process-wide shared interval timer.
    // Cost: O(1) to build the supply; each tick is O(1).
    pub(crate) fn dispatch_supply_interval(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let seconds = args.first().map_or(1.0, |value| {
            if let Some(i) = value.as_int() {
                i as f64
            } else if let Some(n) = value.as_num() {
                n
            } else {
                value.to_string_value().parse::<f64>().unwrap_or(1.0)
            }
        });
        let period_secs = if seconds.is_finite() && seconds > 0.0 {
            seconds
        } else {
            0.001 // minimum timer resolution
        };
        // Second argument: initial delay before first emission (default 0)
        let initial_delay = args.get(1).map_or(0.0, |value| {
            if let Some(i) = value.as_int() {
                i as f64
            } else if let Some(n) = value.as_num() {
                n
            } else {
                value.to_string_value().parse::<f64>().unwrap_or(0.0)
            }
        });
        let initial_delay = if initial_delay.is_finite() && initial_delay >= 0.0 {
            initial_delay
        } else {
            0.0
        };

        // Check for :scheduler named argument
        // An explicit `:scheduler` wins. Otherwise, Rakudo uses a
        // user-defined dynamic `$*SCHEDULER`; built-in schedulers keep
        // the shared timer path used below.
        // A `CurrentThreadScheduler` cannot honour `:every`, so ticking
        // through it makes the tap die exactly as Rakudo's does.
        let scheduler = crate::runtime::call_helpers::named_value(args, "scheduler")
            .or_else(|| self.user_scheduler())
            .or_else(|| self.current_thread_scheduler());

        if let Some(sched) = scheduler {
            // The scheduler is handed what the caller wrote: an own clock adds
            // it to its `Instant`, and a Num there would round the time.
            let given = |at: usize, or: i64| {
                crate::runtime::call_helpers::positional_value(args, at)
                    .map_or(Value::int(or), Value::deref_container)
            };
            return Ok(Self::make_scheduler_interval(
                sched,
                given(0, 1),
                given(1, 0),
            ));
        }

        let supply_id = super::native_methods::next_supply_id();
        // The channel only marks the supply as backed by events: each consumer
        // gets one of its own.
        let (_, rx) = super::native_methods::supply_channel::supply_event_channel();
        if let Ok(mut map) = super::native_methods::supply_channel_map_pub().lock() {
            map.insert(supply_id, rx);
        }

        // Ticks are driven by the process-wide shared interval timer
        // (one deadline-heap thread), not a sleep-loop thread per
        // interval instance. Each consumer has its own entry, counting from
        // 0, made when it subscribes; it dies when the receiver drops.
        // A refused timer driver thread is a catchable X::AdHoc
        // (#9401).
        if let Err(e) = super::native_methods::interval_timer::declare_interval(
            supply_id,
            std::time::Duration::from_secs_f64(period_secs),
            std::time::Duration::from_secs_f64(initial_delay),
        ) {
            super::native_methods::discard_supply_channel(supply_id);
            return Err(crate::runtime::builtins_system::refused_thread_error(e));
        }

        let mut attrs = HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("supply_id".to_string(), Value::int(supply_id as i64));
        attrs.insert("live".to_string(), Value::FALSE);
        Ok(Value::make_instance(crate::sym!("Supply"), attrs))
    }

    /// The attribute marking an interval that a scheduler drives.
    pub(crate) const SCHEDULER_INTERVAL_KEY: &'static str = "scheduler_interval";

    /// An interval whose clock `scheduler` owns: a per-tap recipe (ADR-18443)
    /// whose producer, [`Self::start_scheduler_interval`], cues this tap's own
    /// ticks. Rakudo's `Supply.interval` is a `Tappable` that does the same.
    // Cost: O(1).
    fn make_scheduler_interval(scheduler: Value, every: Value, delay: Value) -> Value {
        let mut producer_attrs = HashMap::new();
        producer_attrs.insert("scheduler".to_string(), scheduler);
        producer_attrs.insert("every".to_string(), every);
        producer_attrs.insert("in".to_string(), delay);
        let producer = super::native_methods::native_method_shim(
            Value::make_instance(crate::sym!("__SupplyDerive"), producer_attrs),
            "__mutsu_interval_start",
            true,
        );
        let mut attrs = HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("live".to_string(), Value::FALSE);
        attrs.insert("on_demand_callback".to_string(), producer);
        attrs.insert("derived_on_demand".to_string(), Value::TRUE);
        attrs.insert(Self::LIVE_RECIPE_KEY.to_string(), Value::TRUE);
        attrs.insert(Self::SCHEDULER_INTERVAL_KEY.to_string(), Value::TRUE);
        Value::make_instance(crate::sym!("Supply"), attrs)
    }

    /// One tap of a scheduler-driven interval: hand the scheduler a block that
    /// ticks `emitter`, through its ordinary `.cue(&code, :every, :in)`, and
    /// call `cancel` on what it returned when the tap is over, however it ends.
    // Cost: O(1) plus the scheduler's `.cue`.
    pub(in crate::runtime) fn start_scheduler_interval(
        &mut self,
        attributes: &crate::value::AttrMap,
        emitter: Value,
    ) -> Result<Value, RuntimeError> {
        let given = |name: &str| attributes.get(name).cloned().unwrap_or(Value::NIL);
        let args = vec![
            interval_tick_block(emitter.clone()),
            Value::pair("every".to_string(), given("every")),
            Value::pair("in".to_string(), given("in")),
        ];
        let mut cancellation = self.call_method_with_values(given("scheduler"), "cue", args)?;
        // `Nil` answers any method with itself; rakudo keeps what `cue` returned
        // in a variable, where it is an `Any` that has no `cancel`.
        if cancellation.is_nil() {
            cancellation = Value::package(crate::sym!("Any"));
        }
        if let ValueView::Instance { attributes, .. } = emitter.view()
            && let Some(id) = super::native_methods::supplier_id_from_attrs(&attributes.as_map())
        {
            super::native_methods::register_supplier_close_callback(
                id,
                super::native_methods::native_method_shim(cancellation, "cancel", false),
            );
        }
        Ok(Value::NIL)
    }
}

/// The block a scheduler runs for each tick of an interval that emits into
/// `supplier`. It is synthesized rather than parsed: its body is a call to the
/// internal `__mutsu_interval_tick` method on the supplier, so the scheduler
/// holds an ordinary first-class `Callable` it can store and invoke whenever
/// its clock says to.
// Cost: O(1).
fn interval_tick_block(supplier: Value) -> Value {
    let body = vec![crate::ast::Stmt::Expr(crate::ast::Expr::MethodCall {
        target: Box::new(crate::ast::Expr::Host(crate::ast::HostValue::new(supplier))),
        name: crate::sym!("__mutsu_interval_tick"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    })];
    Value::sub_value(crate::gc::Gc::new(crate::value::SubData {
        body: std::sync::Arc::new(body),
        is_bare_block: true,
        ..crate::value::SubData::empty(crate::sym!("GLOBAL"), crate::sym!(""))
    }))
}

/// The ticks each interval still has to emit while one of its ticks is
/// emitting, by supplier id. An interval that is not emitting has no entry.
fn waiting_ticks() -> std::sync::MutexGuard<'static, HashMap<u64, u64>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, u64>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(Default::default)
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// The right to emit the ticks of one scheduler-driven interval.
pub(in crate::runtime) struct TickTurn(u64);

impl TickTurn {
    /// Start a tick of the interval that emits into `supplier_id`. `None` when
    /// one is emitting already, on this thread or another: it emits this one
    /// too.
    // Cost: O(1) expected.
    pub(in crate::runtime) fn take(supplier_id: u64) -> Option<Self> {
        match waiting_ticks().entry(supplier_id) {
            std::collections::hash_map::Entry::Occupied(mut waiting) => {
                *waiting.get_mut() += 1;
                None
            }
            std::collections::hash_map::Entry::Vacant(free) => {
                free.insert(0);
                Some(Self(supplier_id))
            }
        }
    }

    /// The turn again when another tick came in meanwhile, to be emitted next.
    // Cost: O(1) expected.
    pub(in crate::runtime) fn again(self) -> Option<Self> {
        let mut map = waiting_ticks();
        if let Some(waiting) = map.get_mut(&self.0).filter(|waiting| **waiting > 0) {
            *waiting -= 1;
            drop(map);
            return Some(self);
        }
        // Ended under the lock that found nothing waiting, so that no tick can
        // come in between and be lost.
        map.remove(&self.0);
        drop(map);
        std::mem::forget(self);
        None
    }
}

impl Drop for TickTurn {
    /// The interval is over, or a tick panicked: what waits is dropped.
    // Cost: O(1) expected.
    fn drop(&mut self) {
        waiting_ticks().remove(&self.0);
    }
}
