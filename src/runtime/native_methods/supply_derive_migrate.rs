//! `Supply.migrate`: the values of the newest Supply its source emitted.
//!
//! rakudo defines it as
//!
//! ```raku
//! supply {
//!     my $current;
//!     whenever self -> \inner {
//!         X::Supply::Migrate::Needs.new.throw unless inner ~~ Supply;
//!         $current.close if $current;
//!         $current = do whenever inner -> \value { emit(value) }
//!     }
//! }
//! ```
//!
//! So every tap taps the source for itself, a new inner supply closes the tap
//! on the one before, and the migration is done once the source and the
//! current inner supply both are. The producer and the forwarders are shims of
//! `__SupplyDeriveMulti`, the class of the stages that tap several supplies.

use super::native_shim::native_method_shim;
use super::supply_derive_multi::{CLASS, next_state_id, state_id};
use crate::runtime::*;
use crate::symbol::Symbol;
use crate::value::{AttrMap, ValueView};

/// One tap's state.
struct MigrateTap {
    /// Counts the inner supplies; what an older one still delivers is dropped.
    generation: i64,
    /// The tap on the current inner supply, once made.
    current: Option<Value>,
    inner_open: bool,
    source_done: bool,
    /// An inner supply was left before it was done. rakudo's `whenever`
    /// block keeps counting a tap that was closed rather than done, so such
    /// a migration never completes.
    left_open: bool,
}

fn taps() -> &'static std::sync::Mutex<HashMap<u64, MigrateTap>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, MigrateTap>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// Run `f` on the state of a tap that is still open.
fn with_tap<T>(id: u64, f: impl FnOnce(&mut MigrateTap) -> T) -> Option<T> {
    taps().lock().ok()?.get_mut(&id).map(f)
}

/// Keep every value the GC must see: the taps on the inner supplies.
// Cost: O(t), t = open migrations.
pub(in crate::runtime) fn visit_migrate_roots(visitor: &mut dyn crate::gc::RootVisitor) {
    if let Ok(map) = taps().lock() {
        map.values().filter_map(|tap| tap.current.as_ref()).for_each(|v| visitor.visit_value(v));
    }
}

fn generation(attributes: &AttrMap) -> i64 {
    attributes.get("index").and_then(Value::as_int).unwrap_or(0)
}

/// The `tap` arguments of a forwarder `fwd` with these method names.
fn forwarder_args(fwd: Value, emit: &str, done: &str) -> Vec<Value> {
    vec![
        native_method_shim(fwd.clone(), emit, true),
        Value::pair("done".to_string(), native_method_shim(fwd.clone(), done, false)),
        Value::pair("quit".to_string(), native_method_shim(fwd, "__mutsu_migrate_quit", true)),
    ]
}

impl Interpreter {
    /// `$source.migrate`.
    // Cost: O(1).
    pub(in crate::runtime) fn make_migrate_supply(source: Value) -> Value {
        let live = matches!(source.view(), ValueView::Instance { attributes, .. }
            if Self::stage_is_live_recipe(&attributes.as_map()));
        let mut producer_attrs = HashMap::new();
        producer_attrs.insert("source".to_string(), source.clone());
        let producer = native_method_shim(
            Value::make_instance(Symbol::intern(CLASS), producer_attrs),
            "__mutsu_migrate_start",
            true,
        );
        let mut attrs = HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("live".to_string(), Value::FALSE);
        attrs.insert("on_demand_callback".to_string(), producer);
        attrs.insert("derived_on_demand".to_string(), Value::TRUE);
        attrs.insert("derive_source".to_string(), source);
        attrs.insert("derive_mode".to_string(), Value::str("migrate".to_string()));
        let stage = Value::make_instance(crate::sym!("Supply"), attrs);
        if live { Self::mark_live_recipe(stage) } else { stage }
    }

    pub(super) fn native_supply_migrate(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        arg: Value,
    ) -> Result<Value, RuntimeError> {
        if method == "__mutsu_migrate_start" {
            return self.migrate_start(attributes, arg);
        }
        let Some(id) = state_id(attributes) else {
            return Ok(Value::NIL);
        };
        let emitter = attributes.get("emitter").cloned().unwrap_or(Value::NIL);
        match method {
            // Cost: O(1) plus closing the old inner tap and making the new one.
            "__mutsu_migrate_switch" => self.migrate_switch(id, arg, emitter),
            // Cost: O(1) plus the delivery.
            "__mutsu_migrate_emit" => {
                if with_tap(id, |tap| tap.generation) == Some(generation(attributes)) {
                    self.call_method_with_values(emitter, "emit", vec![arg])?;
                }
                Ok(Value::NIL)
            }
            // Cost: O(1), plus the completion.
            "__mutsu_migrate_inner_done" => {
                let finished = with_tap(id, |tap| {
                    if tap.generation == generation(attributes) {
                        tap.inner_open = false;
                        tap.current = None;
                    }
                    tap.source_done && !tap.inner_open && !tap.left_open
                });
                self.migrate_finish_if(finished, id, &emitter)
            }
            // Cost: O(1), plus the completion.
            "__mutsu_migrate_source_done" => {
                let finished = with_tap(id, |tap| {
                    tap.source_done = true;
                    !tap.inner_open && !tap.left_open
                });
                self.migrate_finish_if(finished, id, &emitter)
            }
            // Cost: O(1) plus closing the taps.
            "__mutsu_migrate_quit" => {
                // An inner supply already switched away from cannot quit it;
                // the source's own forwarder carries no generation.
                let stale = attributes.contains_key("index")
                    && with_tap(id, |tap| tap.generation) != Some(generation(attributes));
                if !stale {
                    self.migrate_quit(id, arg, &emitter)?;
                }
                Ok(Value::NIL)
            }
            // Cost: O(1) plus closing the taps.
            "__mutsu_migrate_close" => {
                self.migrate_close_inner(id)?;
                if let Some(tap) = attributes.get("source_tap").cloned() {
                    self.call_method_with_values(tap, "close", vec![])?;
                }
                Ok(Value::NIL)
            }
            _ => Err(RuntimeError::new(format!(
                "No native method '{method}' on '{CLASS}'"
            ))),
        }
    }

    /// The migration was tapped: tap its source, and make closing the tap
    /// close the source's and the current inner supply's.
    fn migrate_start(&mut self, attributes: &AttrMap, emitter: Value) -> Result<Value, RuntimeError> {
        let source = attributes.get("source").cloned().unwrap_or(Value::NIL);
        let id = next_state_id();
        if let Ok(mut map) = taps().lock() {
            map.insert(
                id,
                MigrateTap { generation: 0, current: None, inner_open: false, source_done: false, left_open: false },
            );
        }
        let mut fwd_attrs = HashMap::new();
        fwd_attrs.insert("state_id".to_string(), Value::int(id as i64));
        fwd_attrs.insert("emitter".to_string(), emitter.clone());
        let fwd = Value::make_instance(Symbol::intern(CLASS), fwd_attrs);
        let source_tap = self.call_method_with_values(
            source,
            "tap",
            forwarder_args(fwd, "__mutsu_migrate_switch", "__mutsu_migrate_source_done"),
        )?;
        let mut close_attrs = HashMap::new();
        close_attrs.insert("state_id".to_string(), Value::int(id as i64));
        close_attrs.insert("source_tap".to_string(), source_tap);
        let closer = native_method_shim(
            Value::make_instance(Symbol::intern(CLASS), close_attrs),
            "__mutsu_migrate_close",
            false,
        );
        // Finished while the source was being tapped: release it now.
        if with_tap(id, |_| ()).is_none() {
            self.call_sub_value(closer, vec![])?;
        } else if let ValueView::Instance { attributes: em, .. } = emitter.view()
            && let Some(sid) = em.as_map().get(crate::sym!("supplier_id")).and_then(Value::as_int)
        {
            super::state_supplier::register_supplier_close_callback(sid as u64, closer);
        }
        Ok(Value::NIL)
    }

    /// The source emitted `inner`: leave the current inner supply for it.
    fn migrate_switch(&mut self, id: u64, inner: Value, emitter: Value) -> Result<Value, RuntimeError> {
        let is_supply = matches!(inner.view(), ValueView::Instance { class_name, .. }
            if crate::value::supply_class::is_supply_class(class_name));
        if !is_supply {
            let message = ".migrate needs Supplies to be emitted";
            let mut ex_attrs = HashMap::new();
            ex_attrs.insert("message".to_string(), Value::str(message.to_string()));
            let ex = Value::make_instance(crate::sym!("X::Supply::Migrate::Needs"), ex_attrs);
            // A tap with no `quit` handler throws at the emit that caused it.
            let heard = matches!(emitter.view(), ValueView::Instance { attributes, .. }
                if attributes
                    .as_map()
                    .get(crate::sym!("supplier_id"))
                    .and_then(Value::as_int)
                    .is_some_and(|sid| super::state_supplier::supplier_has_quit_handler(sid as u64)));
            self.migrate_quit(id, ex.clone(), &emitter)?;
            if heard {
                return Ok(Value::NIL);
            }
            let mut err = RuntimeError::new(message);
            err.exception = Some(Box::new(ex));
            return Err(err);
        }
        let Some((generation, old)) = with_tap(id, |tap| {
            tap.generation += 1;
            tap.left_open |= tap.inner_open;
            tap.inner_open = true;
            (tap.generation, tap.current.take())
        }) else {
            return Ok(Value::NIL);
        };
        if let Some(old) = old {
            self.call_method_with_values(old, "close", vec![])?;
        }
        let mut fwd_attrs = HashMap::new();
        fwd_attrs.insert("state_id".to_string(), Value::int(id as i64));
        fwd_attrs.insert("index".to_string(), Value::int(generation));
        fwd_attrs.insert("emitter".to_string(), emitter);
        let fwd = Value::make_instance(Symbol::intern(CLASS), fwd_attrs);
        let made = self.call_method_with_values(
            inner,
            "tap",
            forwarder_args(fwd, "__mutsu_migrate_emit", "__mutsu_migrate_inner_done"),
        )?;
        // The inner supply may have been left, or finished, while it was
        // being tapped.
        let stale = with_tap(id, |tap| {
            if tap.generation == generation && tap.inner_open {
                tap.current = Some(made.clone());
                false
            } else {
                tap.generation != generation
            }
        });
        if stale.unwrap_or(true) {
            self.call_method_with_values(made, "close", vec![])?;
        }
        Ok(Value::NIL)
    }

    /// Retire the tap's state and close its tap on the inner supply. `false`
    /// if it was retired before.
    fn migrate_close_inner(&mut self, id: u64) -> Result<bool, RuntimeError> {
        let Some(tap) = taps().lock().ok().and_then(|mut map| map.remove(&id)) else {
            return Ok(false);
        };
        if let Some(inner) = tap.current {
            self.call_method_with_values(inner, "close", vec![])?;
        }
        Ok(true)
    }

    fn migrate_finish_if(
        &mut self,
        finished: Option<bool>,
        id: u64,
        emitter: &Value,
    ) -> Result<Value, RuntimeError> {
        if finished == Some(true) && self.migrate_close_inner(id)? {
            self.call_method_with_values(emitter.clone(), "done", vec![])?;
            self.multi_release(emitter)?;
        }
        Ok(Value::NIL)
    }

    fn migrate_quit(&mut self, id: u64, reason: Value, emitter: &Value) -> Result<(), RuntimeError> {
        if self.migrate_close_inner(id)? {
            self.call_method_with_values(emitter.clone(), "quit", vec![reason])?;
            self.multi_release(emitter)?;
        }
        Ok(())
    }
}
