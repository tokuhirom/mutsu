//! Tapping a live per-tap recipe (ADR-18443).
//!
//! A combinator over a live source returns a recipe: a derived on-demand
//! Supply (`__SupplyDerive`, marked `live_recipe`) whose producer taps its
//! source. Tapping it allocates the recipe's own output supplier, registers
//! the subscriber's tap on it, and only then runs the producer -- which taps
//! the stage below, recursively down to the live source. A value the source
//! emits on another thread while the chain is being built therefore reaches
//! the subscriber exactly once: there is no setup window in which the stage
//! has a source tap but no subscriber. Closing the subscriber's tap runs the
//! close callbacks the producer registered on the output supplier, which
//! close the tap it made on the stage below.

use super::*;
use crate::value::{AttrMap, ValueView};

impl Interpreter {
    /// `tap` / `act` of a live per-tap recipe with `attributes`.
    // Cost: O(d), d = stages in the recipe, plus each stage's source tap.
    pub(crate) fn tap_live_recipe(
        &mut self,
        attributes: &AttrMap,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        use crate::runtime::native_methods::next_supplier_id;
        let out_sid = next_supplier_id();
        let mut out_attrs = HashMap::new();
        out_attrs.insert("values".to_string(), Value::array(Vec::new()));
        out_attrs.insert("taps".to_string(), Value::array(Vec::new()));
        out_attrs.insert("supplier_id".to_string(), Value::int(out_sid as i64));
        out_attrs.insert("live".to_string(), Value::TRUE);
        // `delayed` / `schedule-on` over a recipe mark the recipe itself;
        // the subscriber's tap on this tap's own output honors the mark, so
        // each tap delays (or schedules) its own instance of the chain.
        for key in ["delay_seconds", "scheduler"] {
            if let Some(mark) = attributes.get(key) {
                out_attrs.insert(key.to_string(), mark.clone());
            }
        }
        let out = Value::make_instance(crate::sym!("Supply"), out_attrs);
        let tap = self.call_method_with_values(out, method, args)?;
        let mut emitter_attrs = HashMap::new();
        emitter_attrs.insert("done".to_string(), Value::FALSE);
        emitter_attrs.insert("supplier_id".to_string(), Value::int(out_sid as i64));
        let emitter = Value::make_instance(crate::sym!("Supplier"), emitter_attrs);
        let producer = attributes.get("on_demand_callback").cloned().unwrap_or(Value::NIL);
        self.call_sub_value(producer, vec![emitter])?;
        // `Tap.close` runs the output supplier's close callbacks: the
        // producer's release of the stage below.
        let ValueView::Instance { class_name, attributes: tap_attrs, .. } = tap.view() else {
            return Ok(tap);
        };
        let mut handle: HashMap<String, Value> = tap_attrs
            .as_map()
            .iter()
            .map(|(k, v)| (k.to_string(), v.clone()))
            .collect();
        handle.insert("close_supplier_id".to_string(), Value::int(out_sid as i64));
        // The recipe's own `.on-close` callbacks run after those below it.
        if let Some(callbacks) = attributes.get("on_close_callbacks") {
            handle.insert(
                crate::runtime::native_ctor::TAP_ON_CLOSE.to_string(),
                callbacks.clone(),
            );
        }
        Ok(Value::make_instance(class_name, handle))
    }

    /// Instantiate a live per-tap recipe (ADR-18443) for one consumer that
    /// only knows a live source by its supplier (a react `whenever`, a
    /// combinator not converted to a recipe yet): tap the recipe -- the one
    /// instantiation path every tap takes -- with forwarders into a fresh
    /// supplier, and answer a Supply over that supplier. Its
    /// `on_close_callbacks` close the tap, which releases every stage below;
    /// a react runs them when the `whenever` or the react ends.
    /// `for_react`: the instance keeps what a preserving root replayed into
    /// it at tap time until the react's drive loop subscribes.
    // Cost: O(d), d = stages in the recipe, plus the recipe's own tap.
    pub(crate) fn instantiate_live_recipe(
        &mut self,
        recipe: &Value,
        for_react: bool,
    ) -> Result<Value, RuntimeError> {
        use crate::runtime::native_methods::{
            native_method_shim, next_supplier_id, supplier_keep_until_subscribed,
        };
        let out_sid = next_supplier_id();
        if for_react {
            supplier_keep_until_subscribed(out_sid);
        }
        // Asked before the tap, which takes a socket's channel away.
        let keeps_backlog = for_react
            && (recipe_starts_when_tapped(recipe)
                || live_recipe_root(recipe).is_some_and(|root| root.contains_key("preserving")));
        let tap = self.tap_supply_into(recipe, out_sid)?;
        let mut attrs = HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("supplier_id".to_string(), Value::int(out_sid as i64));
        // A react subscribes to the instance as to any live supplier.
        attrs.insert("live".to_string(), Value::truth(for_react || live_recipe_is_live(recipe)));
        // What a preserving root replays to the recipe's tap is the backlog
        // of this instance too, until the react subscribes; so is what an
        // event channel had ready.
        if keeps_backlog {
            attrs.insert("preserving".to_string(), Value::TRUE);
        }
        let mut closers = vec![native_method_shim(tap, "close", false)];
        if let ValueView::Instance { attributes, .. } = recipe.view() {
            closers.extend(Self::extract_supply_on_close_callbacks(&attributes.as_map()));
        }
        attrs.insert("on_close_callbacks".to_string(), Value::array(closers));
        Ok(Value::make_instance(crate::sym!("Supply"), attrs))
    }

    /// Whether a react drive loop subscribes to `supply` through an instance
    /// of its own ([`Self::instantiate_live_recipe`]): it is a live per-tap
    /// recipe, and not stages over an event channel, which the loop runs itself.
    // Cost: O(d), d = stages in the recipe.
    pub(crate) fn is_live_recipe_for_react(supply: &Value) -> bool {
        matches!(supply.view(), ValueView::Instance { attributes, .. }
            if attributes.as_map().contains_key(Self::LIVE_RECIPE_KEY)
                && Self::wrap_proc_derived_stages(&attributes.as_map(), Value::NIL, Vec::new())
                    .is_none())
    }

    /// Tap `supply` with forwarders that emit, finish and quit the supplier
    /// `out_sid`; answer the tap.
    // Cost: O(1) plus the supply's own tap.
    pub(crate) fn tap_supply_into(&mut self, supply: &Value, out_sid: u64) -> Result<Value, RuntimeError> {
        use crate::runtime::native_methods::native_method_shim;
        let mut supplier_attrs = HashMap::new();
        supplier_attrs.insert("done".to_string(), Value::FALSE);
        supplier_attrs.insert("supplier_id".to_string(), Value::int(out_sid as i64));
        let supplier = Value::make_instance(crate::sym!("Supplier"), supplier_attrs);
        self.call_method_with_values(
            supply.clone(),
            "tap",
            vec![
                native_method_shim(supplier.clone(), "emit", true),
                Value::pair(
                    "done".to_string(),
                    native_method_shim(supplier.clone(), "done", false),
                ),
                Value::pair("quit".to_string(), native_method_shim(supplier, "quit", true)),
            ],
        )
    }





}

/// Whether the live per-tap recipe `supply` ultimately reads an event channel:
/// the output of a `Proc::Async`, which it must tap before the process starts,
/// a socket's or a timer's.
// Cost: O(d), d = stages in the recipe.
pub(crate) fn recipe_reads_channel(supply: &Value) -> bool {
    live_recipe_root(supply)
        .is_some_and(|root| crate::runtime::Interpreter::reads_event_channel(&root))
}

/// Whether the live per-tap recipe `supply` ultimately reads a source that is
/// for this tap alone and may emit on another thread before the tap returns: an
/// event channel, or an interval a scheduler drives.
// Cost: O(d), d = stages in the recipe.
pub(crate) fn recipe_starts_when_tapped(supply: &Value) -> bool {
    recipe_reads_channel(supply)
        || live_recipe_root(supply).is_some_and(|root| {
            root.contains_key(crate::runtime::Interpreter::SCHEDULER_INTERVAL_KEY)
        })
}

/// The attributes of the source a live per-tap recipe ultimately taps: the
/// recipe's own when it taps none, as an interval a scheduler drives.
// Cost: O(d), d = stages in the recipe.
fn live_recipe_root(supply: &Value) -> Option<crate::value::AttrMap> {
    let mut cur = supply.clone();
    loop {
        let ValueView::Instance { attributes, .. } = cur.view() else {
            return None;
        };
        let attrs = attributes.as_map();
        if !attrs.contains_key(crate::runtime::Interpreter::LIVE_RECIPE_KEY) {
            return Some((*attrs).clone());
        }
        let Some(next) = attrs.get("derive_source").cloned() else {
            return Some((*attrs).clone());
        };
        drop(attrs);
        cur = next;
    }
}

/// `.live` of a live per-tap recipe: walk its stages down to the live
/// source; a `head` stage on the way makes it not live.
// Cost: O(d), d = stages in the recipe.
pub(crate) fn live_recipe_is_live(supply: &Value) -> bool {
    let mut cur = supply.clone();
    loop {
        let ValueView::Instance { attributes, .. } = cur.view() else {
            return false;
        };
        let attrs = attributes.as_map();
        if !attrs.contains_key(crate::runtime::Interpreter::LIVE_RECIPE_KEY) {
            return attrs.get("live").is_some_and(Value::truthy);
        }
        if attrs
            .get("derive_mode")
            .is_some_and(|m| !matches!(m.to_string_value().as_str(), "map" | "grep" | "do"))
        {
            return false;
        }
        let Some(next) = attrs.get("derive_source").cloned() else {
            return false;
        };
        drop(attrs);
        cur = next;
    }
}

/// The supply among the arguments `args` of `Supply.merge` and its like when
/// it is the only one, options aside.
// Cost: O(a), a = arguments, those of a list included.
pub(crate) fn sole_supply(args: &[Value]) -> Option<Value> {
    let mut flat = Vec::with_capacity(args.len());
    super::types::flatten_into_slurpy(args, &mut flat);
    flat.retain(|arg| !matches!(arg.view(), ValueView::Pair(..)));
    let [only] = flat.as_slice() else {
        return None;
    };
    matches!(only.view(), ValueView::Instance { class_name, .. }
        if crate::value::supply_class::is_supply_class(class_name))
    .then(|| only.clone())
}

/// `merge` / `zip` / `zip-latest` (`kind`) over `sources` plus the
/// named `:with` / `:initial` in `args`, as a per-tap recipe
/// (ADR-18443), when a source is live, a recipe, on demand or backed by a native
/// event channel. `None` otherwise, and for anything but
/// Supply instances, which the eager paths report.
// Cost: O(n), n = the arguments.
pub(crate) fn multi_source_recipe(kind: &str, args: &[Value]) -> Option<Value> {
    let mut flat = Vec::with_capacity(args.len());
    super::types::flatten_into_slurpy(args, &mut flat);
    let mut with_fn = None;
    let mut initial = None;
    let mut sources = Vec::with_capacity(flat.len());
    for arg in flat {
        match arg.view() {
            ValueView::Pair(key, value) if key == "with" => with_fn = Some(value.clone()),
            ValueView::Pair(key, value) if key == "initial" => {
                if let ValueView::Array(items, ..) = value.view() {
                    initial = Some(items.to_vec());
                }
            }
            ValueView::Instance { class_name, .. }
                if crate::value::supply_class::is_supply_class(class_name) =>
            {
                sources.push(arg.clone())
            }
            _ => return None,
        }
    }
    let mut any_live = false;
    let mut any_cold = false;
    for source in &sources {
        let ValueView::Instance { attributes, .. } = source.view() else {
            return None;
        };
        let attrs = attributes.as_map();
        if !crate::runtime::Interpreter::reads_event_channel(&attrs)
            && attrs.contains_key("supply_id")
        {
            return None;
        }
        any_live |= crate::runtime::Interpreter::stage_is_live_recipe(&attrs);
        // A `supply { }` or `Supply.on-demand` has no values until its tap.
        any_cold |= attrs.contains_key("on_demand_callback");
    }
    (any_live || any_cold)
        .then(|| crate::runtime::Interpreter::make_multi_source_recipe(kind, sources, with_fn, initial, any_live))
}
