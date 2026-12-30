//! The one implementation behind `Supply`'s rows (ADR-11276 §9.130,
//! `method_table/instances/supply.rs`): each method of a `Supply` instance
//! goes to the routine that answered it by name before, so a call reaches the
//! same answer whatever the receiver is (a variable, a temporary) and from
//! whichever dispatch entry. The subscribing methods (`tap`, `act`,
//! `on-close`) commit through the instance's shared cell, as every native
//! mutating method does.

use super::*;

/// A method of `Supply`, as its rows name it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SupplyOp {
    Map,
    Grep,
    First,
    Reduce,
    Produce,
    Elems,
    Min,
    Max,
    Minmax,
    Grab,
    Skip,
    Live,
    Collate,
    Delayed,
    Tap,
    Act,
    OnClose,
    Serialize,
    Sanitize,
    Merge,
    Zip,
    ZipLatest,
    Rotor,
    Squish,
    Sort,
    Head,
    Flat,
    Batch,
    Throttle,
    Comb,
    Words,
    Wait,
    Stable,
    Rotate,
    Share,
    Migrate,
    Encode,
    Decode,
    Tail,
    Split,
    Reverse,
    Repeated,
    Unique,
    Do,
    Promise,
    ScheduleOn,
    Lines,
    Classify,
    Categorize,
    Channel,
    Supply,
    Serial,
    Flatmap,
    Values,
    Slice,
}

impl SupplyOp {
    /// The method's name, for the routines that take it.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        match self {
            SupplyOp::Map => "map",
            SupplyOp::Grep => "grep",
            SupplyOp::First => "first",
            SupplyOp::Reduce => "reduce",
            SupplyOp::Produce => "produce",
            SupplyOp::Elems => "elems",
            SupplyOp::Min => "min",
            SupplyOp::Max => "max",
            SupplyOp::Minmax => "minmax",
            SupplyOp::Grab => "grab",
            SupplyOp::Skip => "skip",
            SupplyOp::Live => "live",
            SupplyOp::Collate => "collate",
            SupplyOp::Delayed => "delayed",
            SupplyOp::Tap => "tap",
            SupplyOp::Act => "act",
            SupplyOp::OnClose => "on-close",
            SupplyOp::Serialize => "serialize",
            SupplyOp::Sanitize => "sanitize",
            SupplyOp::Merge => "merge",
            SupplyOp::Zip => "zip",
            SupplyOp::ZipLatest => "zip-latest",
            SupplyOp::Rotor => "rotor",
            SupplyOp::Squish => "squish",
            SupplyOp::Sort => "sort",
            SupplyOp::Head => "head",
            SupplyOp::Flat => "flat",
            SupplyOp::Batch => "batch",
            SupplyOp::Throttle => "throttle",
            SupplyOp::Comb => "comb",
            SupplyOp::Words => "words",
            SupplyOp::Wait => "wait",
            SupplyOp::Stable => "stable",
            SupplyOp::Rotate => "rotate",
            SupplyOp::Share => "share",
            SupplyOp::Migrate => "migrate",
            SupplyOp::Encode => "encode",
            SupplyOp::Decode => "decode",
            SupplyOp::Tail => "tail",
            SupplyOp::Split => "split",
            SupplyOp::Reverse => "reverse",
            SupplyOp::Repeated => "repeated",
            SupplyOp::Unique => "unique",
            SupplyOp::Do => "do",
            SupplyOp::Promise => "Promise",
            SupplyOp::ScheduleOn => "schedule-on",
            SupplyOp::Lines => "lines",
            SupplyOp::Classify => "classify",
            SupplyOp::Categorize => "categorize",
            SupplyOp::Channel => "Channel",
            SupplyOp::Supply => "Supply",
            SupplyOp::Serial => "serial",
            SupplyOp::Flatmap => "flatmap",
            SupplyOp::Values => "values",
            SupplyOp::Slice => "slice",
        }
    }
}

impl SupplyOp {
    /// Whether the op emits only once its source is done, from everything
    /// it emitted (rakudo's `LAST { emit ... }` combinators).
    // Cost: O(1).
    pub(crate) fn collects_all(self) -> bool {
        matches!(
            self,
            SupplyOp::Sort
                | SupplyOp::Reverse
                | SupplyOp::Rotate
                | SupplyOp::Collate
                | SupplyOp::Grab
        )
    }

    /// The combination kind of `merge` / `zip` / `zip-latest`.
    // Cost: O(1).
    fn multi_source_kind(self) -> Option<&'static str> {
        match self {
            SupplyOp::Merge => Some("merge"),
            SupplyOp::Zip => Some("zip"),
            SupplyOp::ZipLatest => Some("zip-latest"),
            _ => None,
        }
    }

    /// Whether the op handles a live per-tap recipe (ADR-18443) as it is:
    /// tapping it, stacking another per-tap stage on it, or sharing it.
    // Cost: O(1).
    fn knows_live_recipes(self) -> bool {
        matches!(
            self,
            SupplyOp::Tap
                | SupplyOp::Act
                | SupplyOp::OnClose
                | SupplyOp::Promise
                | SupplyOp::Map
                | SupplyOp::Grep
                | SupplyOp::Do
                | SupplyOp::Head
                | SupplyOp::Lines
                | SupplyOp::Reduce
                | SupplyOp::Unique
                | SupplyOp::Squish
                | SupplyOp::Batch
                | SupplyOp::Tail
                | SupplyOp::Produce
                | SupplyOp::Elems
                | SupplyOp::Words
                | SupplyOp::Channel
                | SupplyOp::Flat
                | SupplyOp::Classify
                | SupplyOp::Categorize
                | SupplyOp::Merge
                | SupplyOp::Zip
                | SupplyOp::ZipLatest
                | SupplyOp::Share
                | SupplyOp::Supply
                | SupplyOp::Live
                | SupplyOp::Serialize
                | SupplyOp::Sanitize
                | SupplyOp::Skip
                | SupplyOp::Min
                | SupplyOp::Max
                | SupplyOp::Minmax
                | SupplyOp::Rotor
                | SupplyOp::Comb
                | SupplyOp::Split
                | SupplyOp::Encode
                | SupplyOp::Decode
                | SupplyOp::Repeated
                | SupplyOp::Delayed
                | SupplyOp::ScheduleOn
                | SupplyOp::Stable
                | SupplyOp::Migrate
                | SupplyOp::Throttle
        )
    }
}

impl Interpreter {
    /// Run `op` on `target`, a `Supply` instance (or, for the class methods
    /// `merge`, `zip` and `zip-latest`, the `Supply` type object). `None` for
    /// any other receiver.
    // Cost: the routine's own.
    pub(crate) fn supply_call(
        &mut self,
        target: &Value,
        op: SupplyOp,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let attributes = match target.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::supply_class::is_supply_class(class_name) => attributes,
            ValueView::Package(name) if name == crate::sym!("Supply") => {
                // One supply has nothing to be combined with: it is the answer.
                if op.multi_source_kind().is_some()
                    && let Some(only) = crate::runtime::supply_live_recipe::sole_supply(&args)
                {
                    return Some(Ok(only));
                }
                // Over a live source the combination is a per-tap recipe
                // (ADR-18443).
                if let Some(kind) = op.multi_source_kind()
                    && let Some(recipe) = crate::runtime::supply_live_recipe::multi_source_recipe(kind, &args)
                {
                    return Some(Ok(recipe));
                }
                return match op {
                    SupplyOp::Merge => Some(self.dispatch_supply_merge(&args)),
                    SupplyOp::Zip => Some(self.dispatch_supply_zip_class(&args)),
                    SupplyOp::ZipLatest => Some(self.dispatch_supply_zip_latest_class(&args)),
                    // `grab` is an instance method; the type object refuses it.
                    SupplyOp::Grab => self.dispatch_grab_method(target.clone(), args),
                    _ => None,
                };
            }
            _ => return None,
        };
        match op {
            SupplyOp::Serial => {
                let unsanitized = attributes.as_map().contains_key(crate::sym!("unsanitized"));
                return Some(Ok(Value::truth(!unsanitized)));
            }
            // `Any.flatmap` is `self.map(&block).flat`, and both are supplies.
            SupplyOp::Flatmap => {
                return match self.supply_call(target, SupplyOp::Map, args)? {
                    Ok(mapped) => self.supply_call(&mapped, SupplyOp::Flat, Vec::new()),
                    err => Some(err),
                };
            }
            SupplyOp::Values => return self.supply_materialize(target, false),
            SupplyOp::Slice => {
                return match self.supply_materialize(target, false)? {
                    Ok(values) => Some(self.call_method_with_values(values, "slice", args)),
                    err => Some(err),
                };
            }
            // These wrap an unsanitized supply in one that is serialized.
            SupplyOp::Serialize | SupplyOp::Sanitize | SupplyOp::OnClose | SupplyOp::ScheduleOn
                if attributes.as_map().contains_key(crate::sym!("unsanitized")) =>
            {
                let mut attrs = attributes.as_map().clone();
                attrs.remove(crate::sym!("unsanitized"));
                let serialized = Value::make_instance(crate::sym!("Supply"), attrs);
                return self.supply_call(&serialized, op, args);
            }
            _ => {}
        }
        // `tap(&emit = -> $ { })`, `map(&mapper)`.
        let callable = match op {
            SupplyOp::Tap => Some("&emit"),
            SupplyOp::Map => Some("&mapper"),
            _ => None,
        };
        if let Some(param) = callable
            && let Some(code) = args.iter().find(|a| !matches!(a.view(), ValueView::Pair(..)))
            && let Err(e) = self.bind_callable_param(param, code)
        {
            return Some(Err(e));
        }
        if op == SupplyOp::Skip
            && let Some(number) = args.first()
            && self.type_matches_value("Code", number)
        {
            return Some(Err(self.typecheck_binding_parameter_failure("$number", "Int(Cool)", number)));
        }
        if let Some(answer) = self.supply_head_tail_of_whatever(target, op, &args) {
            return Some(answer);
        }
        // `.comb($matcher, $limit)` and `.split($needle, $limit)` are the first
        // `$limit` pieces.
        if matches!(op, SupplyOp::Comb | SupplyOp::Split) {
            let is_positional = |arg: &Value| !matches!(arg.view(), ValueView::Pair(..));
            let mut places = (0..args.len()).filter(|&at| is_positional(&args[at]));
            if let Some(at) = places.nth(1) {
                let mut args = args;
                let limit = args.remove(at);
                return match self.supply_call(target, op, args)? {
                    Ok(pieces) => self.supply_call(&pieces, SupplyOp::Head, vec![limit]),
                    err => Some(err),
                };
            }
        }
        // A combinator that needs every value first (`sort`, `reverse`, ...)
        // over a live source is a per-tap recipe that collects (ADR-18443).
        if op.collects_all() && Self::stage_is_live_recipe(&attributes.as_map()) {
            let mut params = Vec::with_capacity(args.len() + 1);
            params.push(Value::str(op.name().to_string()));
            params.extend(args);
            return Some(Ok(Self::make_on_demand_buffer_supply(
                target.clone(),
                "collect",
                Value::array(params),
            )));
        }
        // A per-value combinator (`skip`, `min`, `rotor`, `repeated`, ...)
        // over a live source is a per-tap recipe with its own state
        // (ADR-18443, #18579).
        if Self::stage_is_live_recipe(&attributes.as_map())
            && let Some(recipe) = self.per_value_recipe(target, op.name(), &args)
        {
            return Some(recipe);
        }
        // A `Supply.interval` ticks for each consumer, this channel included.
        if op == SupplyOp::Channel
            && attributes
                .as_map()
                .get("supply_id")
                .and_then(Value::as_int)
                .is_some_and(|id| crate::runtime::native_methods::interval_timer::is_interval(id as u64))
        {
            return Some(self.supply_tap_into_channel(target, true).map(Value::channel));
        }
        if op == SupplyOp::Migrate {
            return Some(Ok(Self::make_migrate_supply(target.clone())));
        }
        // Over an on-demand source or an event channel the same stage taps it
        // per tap of its own; nothing has been emitted yet to fold over.
        if matches!(
            op,
            SupplyOp::Skip
                | SupplyOp::Min
                | SupplyOp::Max
                | SupplyOp::Rotor
                | SupplyOp::Comb
                | SupplyOp::Split
        ) && Self::source_is_tapped_per_tap(&attributes.as_map())
            && let Some(stage) = self.per_value_recipe(target, op.name(), &args)
        {
            return Some(stage.map(Self::unmark_live_recipe));
        }
        // `encode` and `decode` run their method on a value when it is emitted.
        if matches!(op, SupplyOp::Encode | SupplyOp::Decode)
            && let Some(stage) = self.per_value_recipe(target, op.name(), &args)
        {
            return Some(stage.map(Self::unmark_live_recipe));
        }
        if let Some(stage) = self.finite_source_stage(target, &attributes.as_map(), op, &args) {
            return Some(stage);
        }
        // With no other supply there is nothing to combine: the invocant
        // itself is the answer.
        if op.multi_source_kind().is_some()
            && args.iter().all(|arg| matches!(arg.view(), ValueView::Pair(..)))
        {
            return Some(Ok(target.clone()));
        }
        // `$a.merge($b)` / `.zip` / `.zip-latest` over a live source is a
        // per-tap recipe over the invocant and the arguments (ADR-18443).
        if let Some(kind) = op.multi_source_kind() {
            let mut all = Vec::with_capacity(args.len() + 1);
            all.push(target.clone());
            all.extend(args.iter().cloned());
            if let Some(recipe) = crate::runtime::supply_live_recipe::multi_source_recipe(kind, &all) {
                return Some(Ok(recipe));
            }
        }
        // ADR-18443: a live stage is a per-tap recipe. The combinators not
        // converted yet only know a live source by its supplier, so they get
        // the recipe instantiated once, when they are called.
        // TODO: make every combinator a per-tap recipe (ADR-18443 slice 3)
        // and drop this; it keeps one shared instance of the chain below
        // such a combinator, which rakudo would not.
        if attributes.as_map().contains_key(Self::LIVE_RECIPE_KEY) && !op.knows_live_recipes() {
            let live = match self.instantiate_live_recipe(target, false) {
                Ok(live) => live,
                Err(err) => return Some(Err(err)),
            };
            return self.supply_call(&live, op, args);
        }
        let target = target.clone();
        Some(match op {
            SupplyOp::Map => self.dispatch_supply_map(&target, &attributes.as_map(), &args),
            SupplyOp::Grep => self.dispatch_grep_method(target, args)?,
            SupplyOp::First => self.dispatch_first(target, &args),
            SupplyOp::Reduce => match args.first() {
                Some(callable) => {
                    let callable = callable.clone();
                    self.dispatch_supply_reduce(target, &attributes.to_map(), callable)
                }
                None => Err(RuntimeError::new("reduce expects a callable")),
            },
            SupplyOp::Elems => self.dispatch_supply_elems(&attributes.as_map(), &args),
            SupplyOp::Min | SupplyOp::Max => {
                self.dispatch_supply_running_extrema(target, op.name(), &args)
            }
            // A mapper is a transform; the running `minmax` of the values
            // themselves is the native supply's.
            SupplyOp::Minmax if args.is_empty() => {
                self.native_supply(&attributes.as_map(), op.name(), args)
            }
            SupplyOp::Minmax => self.dispatch_minmax_method(target, op.name(), args)?,
            SupplyOp::Grab => self.dispatch_supply_grab(&attributes.as_map(), &args),
            SupplyOp::Skip => self.dispatch_supply_skip(&attributes.as_map(), &args),
            // A per-tap recipe (ADR-18443) answers as the eager stage did:
            // `map`/`grep`/`do` keep their source's liveness, `head` is not
            // live.
            SupplyOp::Live if attributes.as_map().contains_key(Self::LIVE_RECIPE_KEY) => {
                Ok(Value::truth(crate::runtime::supply_live_recipe::live_recipe_is_live(&target)))
            }
            SupplyOp::Live => self.native_supply(&attributes.as_map(), op.name(), Vec::new()),
            SupplyOp::Collate => self.dispatch_collate(target),
            // `.delayed(0)` (or less) is the supply itself.
            SupplyOp::Delayed if args.first().is_some_and(|delay| delay.to_f64() <= 0.0) => {
                Ok(target)
            }
            // A live per-tap recipe (ADR-18443): the subscriber's tap goes on
            // first, then the stages below it are instantiated.
            SupplyOp::Tap | SupplyOp::Act
                if attributes.as_map().contains_key(Self::LIVE_RECIPE_KEY) =>
            {
                self.tap_live_recipe(&attributes.as_map(), op.name(), args)
            }
            SupplyOp::Tap | SupplyOp::Act | SupplyOp::OnClose => {
                self.call_native_instance_method_mut_in_place(&attributes, "Supply", op.name(), args)
            }
            // A synchronous supply is already serial and sane, and any supply
            // is its own `.Supply`.
            SupplyOp::Serialize | SupplyOp::Sanitize | SupplyOp::Supply => Ok(target),
            _ => self.dispatch_supply_transform(target, op.name(), &args),
        })
    }

    /// `Supply.list` / `.Array`: a materialized supply's values (the pure
    /// `listify`), else a live, channel-backed supply (an `IO::Socket::Async`
    /// read stream) drained until the producer signals done, else the values
    /// the stateful path collects (an on-demand supply runs its body). Only
    /// this entry point blocks: the combinators stay lazy on a live source,
    /// or `Supply.interval(.1).map({ … })` would wait out a stream that never
    /// ends. `None` for anything but a `Supply` instance.
    // Cost: O(e), e = values the supply emits until done.
    pub(crate) fn supply_materialize(
        &mut self,
        target: &Value,
        want_array: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !crate::value::supply_class::is_supply_class(class_name) {
            return None;
        }
        if let Some(result) = crate::builtins::method_table::supply::listify(target, want_array) {
            return Some(result);
        }
        let attrs = attributes.as_map();
        if !want_array && supply_lists_lazily(&attrs) {
            return Some(self.supply_lazy_values(target, false));
        }
        if attrs.contains_key("proc_output") || attrs.contains_key(Self::LIVE_RECIPE_KEY) {
            let items = self.supply_lazy_values(target, false).and_then(|list| match list.view() {
                ValueView::LazyList(values) => self.force_lazy_list_vm(&values),
                _ => Ok(vec![list.clone()]),
            });
            return Some(items.map(|items| {
                crate::runtime::utils::itemize_real_array_elements(Value::real_array(items))
            }));
        }
        if !want_array && let Some(list) = supply_native_lazy_values(&attrs, false) {
            return Some(Ok(list));
        }
        if let Some(sid) = attrs.get("supply_id").and_then(Value::as_int)
            && let Some(rx) = crate::runtime::native_methods::take_supply_channel(sid as u64)
        {
            let mut items = Vec::new();
            while let Ok(crate::runtime::native_methods::SupplyEvent::Emit(value)) = rx.recv() {
                items.push(value);
            }
            return Some(Ok(Value::array(items)));
        }
        // A supply derived from a channel-backed live one (`Supply.interval(..)
        // .head(N)`, `.grep`, `.map`) has no channel or values of its own, and
        // the values of a `Supplier`'s supply are still to come: tap it
        // and collect what it emits until it is done.
        if attrs.contains_key("parent_supply_id")
            || crate::runtime::native_methods::supplier_id_from_attrs(&attrs).is_some()
        {
            return Some(self.supply_collect_values(target, true).map(|items| {
                if want_array {
                    crate::runtime::utils::itemize_real_array_elements(Value::real_array(items))
                } else {
                    Value::array(items)
                }
            }));
        }
        Some(self.supply_list_values(&attrs, true).map(Value::array))
    }


    /// `Supply.list` / `.Seq` (Rakudo: "taps the Supply it is called on, and
    /// returns a lazy list that will be reified as the Supply emits values"):
    /// tap `supply` with collector shims that feed a channel, and answer the
    /// channel's lazy list. Each element is pulled as it is emitted, so
    /// `for $supply.list { last if ... }` ends without waiting for the
    /// supply to be done (a `whenever Supply.interval(60)` in the block
    /// never is); `done` ends the list and a `quit` is thrown once the values
    /// emitted before it have been read. A list abandoned early leaves the
    /// tap open, as on Rakudo.
    // Cost: O(1) plus the synchronous part of the tap; O(1) per pulled element.
    pub(crate) fn supply_lazy_values(
        &mut self,
        supply: &Value,
        seq: bool,
    ) -> Result<Value, RuntimeError> {
        let ch = self.supply_tap_into_channel(supply, false)?;
        let mut ll = crate::value::LazyList::new_cat_pull(
            Value::channel(ch),
            crate::value::CatPullMode::ChannelReceive,
        );
        ll.list_context = !seq;
        Ok(Value::lazy_list(crate::gc::Gc::new(ll)))
    }

    /// Tap `supply` with collector shims that feed a fresh channel: emit
    /// sends, done closes, quit fails it (Rakudo's `Supply.Channel`).
    /// `received` says that the program gets the channel, not a list.
    // Cost: O(1) plus the synchronous part of the tap.
    pub(crate) fn supply_tap_into_channel(
        &mut self,
        supply: &Value,
        received: bool,
    ) -> Result<crate::value::SharedChannel, RuntimeError> {
        let ch = crate::value::SharedChannel::new();
        let collector_id =
            crate::runtime::native_methods::register_supply_channel_collector(ch.clone(), received);
        let emit_shim = Self::build_supply_collector_shim(collector_id, "emit");
        let done_shim = Self::build_supply_collector_shim(collector_id, "done");
        let quit_shim = Self::build_supply_collector_shim(collector_id, "quit");
        if let Err(err) = self.tap_to_the_end(supply, emit_shim, done_shim, quit_shim) {
            crate::runtime::native_methods::unregister_supply_collector(collector_id);
            return Err(err);
        }
        Ok(ch)
    }

}

impl Interpreter {
    /// Tap `supply` with handlers of the runtime's own, which see its values
    /// without the program awaiting anything else. A `Proc::Async` stream that
    /// already runs is read from its channel: an ordinary tap made that late is
    /// served when the program awaits the process.
    // Cost: O(1) plus the synchronous part of the tap.
    pub(crate) fn tap_to_the_end(
        &mut self,
        supply: &Value,
        emit: Value,
        done: Value,
        quit: Value,
    ) -> Result<(), RuntimeError> {
        if let ValueView::Instance { attributes, .. } = supply.view()
            && attributes.as_map().contains_key(crate::sym!("proc_output"))
        {
            let attrs = attributes.as_map();
            let is_lines = attrs.get("is_lines").is_some_and(Value::truthy);
            let stream = if is_lines { "parent_supply_id" } else { "supply_id" };
            let line_chomp = attrs.get("line_chomp").is_none_or(Value::truthy);
            if let Some(sid) = attrs.get(stream).and_then(Value::as_int)
                && let Some(rx) = crate::runtime::native_methods::take_supply_channel(sid as u64)
            {
                crate::runtime::native_methods::ActLoop {
                    done_cb: Some(done),
                    quit_cb: Some(quit),
                    is_lines,
                    line_chomp,
                    ..crate::runtime::native_methods::ActLoop::new(self.fork_for_callback(), emit)
                }
                .start(rx, None);
                return Ok(());
            }
        }
        self.call_method_with_values(
            supply.clone(),
            "tap",
            vec![
                emit,
                Value::pair("done".to_string(), done),
                Value::pair("quit".to_string(), quit),
            ],
        )
        .map(drop)
    }
}

/// Whether `.list` / `.Seq` of a supply with these attributes taps it
/// and pulls lazily ([`crate::runtime::Interpreter::supply_lazy_values`]): an on-demand
/// `supply { }` block, a supply derived from a live one
/// (`Supply.interval(1).map(...)`), a `Supplier`'s supply, whose values come
/// after the list is made, and an output stream of a `Proc::Async`. A static supply (`Supply.from-list`) is
/// answered from its stored values by `listify` before this is asked.
/// A supply backed directly by a native event channel (`supply_id`) is not
/// tapped: its `.tap` does not report `done` for every source (the read
/// stream of an already closed socket), so its lazy list pulls the channel
/// itself ([`supply_native_lazy_values`]).
// Cost: O(1).
pub(crate) fn supply_lists_lazily(attrs: &crate::value::AttrMap) -> bool {
    attrs.contains_key("proc_output")
        || (attrs.contains_key("on_demand_callback")
            || attrs.contains_key("parent_supply_id")
            || crate::runtime::native_methods::supplier_id_from_attrs(attrs).is_some())
}

/// `.list` / `.Seq` of a supply backed directly by a native event channel
/// (`supply_id`: `Supply.interval`, an `IO::Socket::Async` read stream):
/// subscribe to the channel and answer a lazy list that pulls one event
/// per element (`CatPullMode::SupplyReceive`), ending at the stream's
/// done. The eager drain this replaces never returned for a supply that is
/// never done (`Supply.interval(1).list`, #17428). `None` when the supply
/// has no such channel.
// Cost: O(1); O(1) per pulled element plus the wait for it.
pub(crate) fn supply_native_lazy_values(
    attrs: &crate::value::AttrMap,
    seq: bool,
) -> Option<Value> {
    let sid = attrs.get("supply_id").and_then(Value::as_int)?;
    // TODO: a competing-consumer stream (an `IO::Socket::Async` read
    // Supply) keeps the eager drain: pulled lazily, two listener taps that
    // each `append` their connection's `.list` intermittently wait forever
    // for events that never reach the receiver
    // (`roast/S32-io/IO-Socket-Async.t`, the two-listener block), a race
    // not yet understood. Such a stream ends with its connection, so the
    // drain returns; the lazy form is what Rakudo does.
    if crate::runtime::native_methods::supply_channel_is_exclusive(sid as u64) {
        return None;
    }
    let rx = crate::runtime::native_methods::take_supply_channel(sid as u64)?;
    let pull_id = crate::runtime::native_methods::register_supply_pull(rx);
    let mut ll = crate::value::LazyList::new_cat_pull(
        Value::int(pull_id as i64),
        crate::value::CatPullMode::SupplyReceive,
    );
    ll.list_context = !seq;
    Some(Value::lazy_list(crate::gc::Gc::new(ll)))
}
