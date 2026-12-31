//! The receiver-normalization step every dispatch entry runs before it asks
//! the method table (ADR-11276 §2.4, #14080).
//!
//! A method call reads its invocant through a few receiver states the rows do
//! not see: a `Scalar` container (or an itemized `Array`/`Hash`) is
//! transparent except for the methods that observe the container itself, a
//! hash-like receiver and a `Match` answer `Any`'s `self.list.METHOD` methods
//! on their list, a member of a `my Array enum` answers its base value's
//! collection methods, and an instance of a user `Channel` subclass coerces
//! the channel it carries. Each entry used to spell these steps itself (the
//! VM's `try_native_method`, the by-name `call_method_with_values`, and the
//! prologues of the 0- and 1-argument cascades), and the copies drifted.
//! [`step`] decides them once; an entry only acts on the answer, through its
//! own recursion and its own renderer.
//!
//! [`step`] is pure. The checks that need the interpreter -- a user method of
//! the receiver's own class that overrides `Any`'s list method, and the `Cool`
//! methods of a user `IO::Path` subclass, which read the class's MRO -- are
//! [`step_in`]'s.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, SeqView, Value, ValueView};

/// What a receiver state means for one call.
pub(crate) enum Step {
    /// Ask the call of this receiver instead.
    Redirect(Value, Why),
    /// The call's answer, which needs no row (`.VAR` of a container, a
    /// `Channel` subclass's list coercion, a `Match`'s `.List`).
    Answer(Result<Value, RuntimeError>),
    /// `.raku` (or `.item`/`.self`, or `.VAR` of an itemized aggregate) of a
    /// `$`-container: the container itself is the receiver, which the entry
    /// answers with its own renderer or descriptor.
    Itself,
}

/// Why a receiver is redirected.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Why {
    /// A container's value: every method but the container's own reads it.
    Decont,
    /// `Any`'s `self.list.METHOD` (a hash-like receiver's pairs, a `Match`'s
    /// positional captures): a method the receiver's own class declares wins.
    SelfList,
    /// Another value standing in for the receiver (an enum member's base
    /// value, a user `IO::Path` subclass's path).
    Delegate,
}

/// The methods of a `$`-container that observe the container itself.
// Cost: O(1).
pub(crate) fn observes_container(method: &str) -> bool {
    matches!(method, "raku" | "perl" | "item" | "self")
}

/// The receiver step for `method` called on `target` with `argc` positional
/// arguments, or `None` when `target` is read as it stands.
// Cost: O(1) tag probes for a receiver in no such state; O(e) to build a
// hash-like receiver's pairs (e = entries) or a Match's positional list.
pub(crate) fn step(target: &Value, method: &str, argc: usize) -> Option<Step> {
    // A lazy Match is no container: only [`claims`]' methods step it, and a
    // `view()` here would materialize it on every native method call (#12917).
    if target.is_lazy_match_value() && !claims(target, method) {
        return None;
    }
    match target.view() {
        ValueView::Scalar(inner) => {
            // The item's container, as a `.VAR` view: it answers `.^name`
            // `Scalar` and the container's own `.of` (`Mu`; an item has no
            // declared type) instead of the `Scalar` type object (#18349).
            if method == "VAR" {
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(inner.clone()));
                return Some(Step::Answer(Ok(Value::container_view(cell))));
            }
            if observes_container(method) && method != "item" && method != "self" {
                return Some(Step::Itself);
            }
            // A scalar shared with an array/hash variable is
            // `Scalar(ContainerRef(cell))`: every ordinary method reads
            // through the cell (`$shared.push` reaches the backing container).
            let inner = if inner.is_container_ref() {
                inner.deref_container()
            } else {
                inner.clone()
            };
            Some(Step::Redirect(inner, Why::Decont))
        }
        // An itemized Array/List is a `Scalar` container too: the kind flip
        // keeps the same backing data, so a mutator still writes through.
        ValueView::Array(items, kind) if kind.is_itemized() => {
            // `.VAR` of an itemized aggregate is the container's own question:
            // the VM's variable descriptor answers it where the call came from
            // a variable, and the by-name entry answers `Scalar` otherwise.
            if method == "VAR" || observes_container(method) {
                return Some(Step::Itself);
            }
            Some(Step::Redirect(
                Value::array_with_kind(items.clone(), kind.decontainerize()),
                Why::Decont,
            ))
        }
        // The Hash half: its itemization is a flag on the same `HashData`
        // (ADR-0040), cleared over the same `Gc` (#10744).
        ValueView::Hash(_) if target.hash_is_itemized() => {
            if method == "VAR" || observes_container(method) {
                return Some(Step::Itself);
            }
            Some(Step::Redirect(
                target.clone().with_hash_itemized(false),
                Why::Decont,
            ))
        }
        // A `$`-held `Seq` (an `ItemSeq`/`ItemList` handle) is a `Scalar`
        // container too: a method's invocant is the same sequence's bare
        // handle, so `$s.Seq` answers a bare `Seq` (rakudo's `self` is
        // decontainerized, ADR-21448 D2). `.raku`/`.perl` render the
        // container and `.VAR` reflects it, so those read the handle as is.
        ValueView::Seq(body)
            if matches!(body.view(), SeqView::ItemSeq | SeqView::ItemList)
                && !matches!(method, "raku" | "perl" | "VAR") =>
        {
            let bare = if body.view() == SeqView::ItemSeq {
                body.as_bare_seq_view()
            } else {
                body.as_list_view()
            };
            Some(Step::Redirect(Value::seq_body(bare), Why::Decont))
        }
        _ => list_step(target, method, argc),
    }
}

/// Whether `value` is a `Supply` instance. A `Match` is asked first, whose
/// view would build its capture map.
// Cost: O(1).
pub(crate) fn is_supply(value: &Value) -> bool {
    !value.is_match_instance()
        && matches!(value.view(), ValueView::Instance { class_name, .. }
        if crate::value::supply_class::is_supply_class(class_name))
}

/// `Any`'s methods that read `self.list` or `self.iterator` and that `Supply`
/// does not declare itself.
// Cost: O(1), one string match.
fn is_supply_list_method(method: &str) -> bool {
    matches!(
        method,
        "join"
            | "end"
            | "keys"
            | "kv"
            | "pairs"
            | "antipairs"
            | "invert"
            | "minpairs"
            | "maxpairs"
            | "sum"
            | "deepmap"
            | "duckmap"
            | "nodemap"
            | "toggle"
            | "hash"
            | "Hash"
            | "Map"
            | "Slip"
            | "cache"
            | "eager"
            | "are"
            | "any"
            | "all"
            | "one"
            | "none"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "combinations"
            | "permutations"
            | "pairup"
            | "pick"
            | "roll"
    )
}

/// The same for `Channel`, which declares none of the combinators either.
/// `reduce` and `produce` read the channel as one item.
// Cost: O(1), two string matches.
fn is_channel_list_method(method: &str) -> bool {
    is_supply_list_method(method)
        || matches!(
            method,
            "sort"
                | "reverse"
                | "min"
                | "max"
                | "minmax"
                | "unique"
                | "repeated"
                | "squish"
                | "head"
                | "tail"
                | "skip"
                | "first"
                | "grep"
                | "map"
                | "flat"
                | "rotor"
                | "batch"
                | "classify"
                | "categorize"
                | "rotate"
        )
}

/// The methods of a channel's list that receive only as far as they need.
// Cost: O(1), one string match.
fn reads_on_demand(method: &str) -> bool {
    matches!(
        method,
        "first" | "map" | "grep" | "skip" | "flat" | "cache" | "rotor" | "batch" | "pairup"
    )
}

/// Whether `target` is a `Supply` or a `Channel` that answers `method` on the
/// list of what it emits or receives.
// Cost: O(1).
fn reads_own_list(target: &Value, method: &str) -> bool {
    if !is_channel_list_method(method) || target.is_match_instance() {
        return false;
    }
    match target.view() {
        ValueView::Channel(_) => is_channel_list_method(method),
        ValueView::Instance { .. } if is_supply_list_method(method) => is_supply(target),
        _ => false,
    }
}

/// The steps of a receiver that is no container.
// Cost: as [`step`].
fn list_step(target: &Value, method: &str, argc: usize) -> Option<Step> {
    // `Hash`/`Map` and the QuantHashes inherit `reverse`/`unique`/`squish`/...
    // from `Any`, which defines each as `self.list.METHOD` (#10758).
    if let Some(pairs) = crate::runtime::utils::hashlike_receiver_as_pairs_list(target, method) {
        return Some(Step::Redirect(pairs, Why::SelfList));
    }
    // A `Match` answers them on its positional captures (§9.98); `List` and
    // `Hash` are that list or map itself.
    if let Some(list) = target.match_list_receiver(method) {
        if argc == 0 && crate::value::match_view::match_list_answers_itself(method) {
            return Some(Step::Answer(Ok(list)));
        }
        return Some(Step::Redirect(list, Why::SelfList));
    }
    if let Some(base) = Interpreter::enum_aggregate_base(target, method) {
        return Some(Step::Redirect(base, Why::Delegate));
    }
    if let Some(elements) = elements_behind(target, method) {
        return Some(Step::Redirect(elements, Why::Delegate));
    }
    if let Some(answer) = enum_member_answer(target, method, argc) {
        return Some(answer);
    }
    if is_unbounded_range_method(target, method, argc) {
        return unbounded_range_answer(target, method).map(Step::Answer);
    }
    // A `Channel` subclass's list coercions read its channel (#13634).
    Interpreter::channel_subclass_coercion(target, method).map(Step::Answer)
}

/// `Any`'s list methods a `Uni` answers on its codepoints and has no row for.
// Cost: O(1), one string match.
fn is_uni_list_method(method: &str) -> bool {
    matches!(
        method,
        "eager" | "Seq" | "Slip" | "end" | "max" | "min" | "reverse" | "squish"
    )
}

/// The methods a `Stash`, which is a `Hash`, answers on its symbols and has
/// no arm for: the list methods, the truth and the count of its entries.
// Cost: O(1), one string match.
fn is_stash_map_method(method: &str) -> bool {
    matches!(
        method,
        "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "Set"
            | "SetHash"
            | "List"
            | "Seq"
            | "Slip"
            | "antipairs"
            | "invert"
            | "eager"
            | "end"
            | "first"
            | "flat"
            | "fmt"
            | "join"
            | "max"
            | "min"
            | "sort"
            | "squish"
            | "unique"
            | "Bool"
            | "so"
            | "not"
            | "Complex"
            | "FatRat"
            | "Num"
            | "Rat"
            | "Real"
            | "UInt"
            | "abs"
            | "ceiling"
            | "floor"
            | "round"
            | "sign"
            | "sqrt"
            | "truncate"
            | "exp"
            | "log"
            | "log10"
            | "log2"
    )
}

/// Whether `target` is a package's `Stash` (a `PseudoStash` lists a frame's
/// symbols by its own rules).
// Cost: O(1).
fn is_stash(target: &Value) -> bool {
    !target.is_match_instance()
        && matches!(target.view(), ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("Stash"))
}

/// The elements `target` answers `method` on: a `Uni`'s codepoints, a
/// `Stash`'s symbols.
// Cost: O(1) to decline; O(e) otherwise, e = codepoints, or symbols copied.
fn elements_behind(target: &Value, method: &str) -> Option<Value> {
    match target.view() {
        ValueView::Uni(uni) if is_uni_list_method(method) => Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(
                uni.codepoints()
                    .into_iter()
                    .map(|code| Value::int(i64::from(code)))
                    .collect(),
            )),
            crate::value::ArrayKind::List,
        )),
        ValueView::Instance { attributes, .. }
            if is_stash_map_method(method) && is_stash(target) =>
        {
            let symbols = attributes.as_map().get(crate::sym!("symbols")).cloned();
            Some(symbols.unwrap_or_else(|| Value::hash(crate::value::ValueMap::default())))
        }
        _ => None,
    }
}

/// The `Cool` methods an enum's member answers on one of its two sides: its
/// `Version` is read from its name, and the character methods read a number as
/// a codepoint.
// Cost: O(n) for `Version`, n = chars of the name; else O(1).
fn enum_member_answer(target: &Value, method: &str, argc: usize) -> Option<Step> {
    let ValueView::Enum { value, .. } = target.view() else {
        return None;
    };
    match method {
        "Version" if argc == 0 => Some(Step::Answer(Ok(Value::version_from_str(
            &target.to_string_value(),
        )))),
        "uniname" | "uniprop" | "unival" => {
            let number = value.to_value();
            matches!(number.view(), ValueView::Int(_))
                .then_some(Step::Redirect(number, Why::Delegate))
        }
        _ => None,
    }
}

/// Whether `target` is a range without an end and `method` one of the list
/// methods that must not walk it.
// Cost: O(1).
fn is_unbounded_range_method(target: &Value, method: &str, argc: usize) -> bool {
    argc == 0
        && matches!(
            method,
            "values" | "cache" | "tree" | "flat" | "are" | "collate"
        )
        && target.is_range()
        && crate::runtime::unbounded_range::first(target).is_some()
}

/// What an endless range answers for a method of
/// [`is_unbounded_range_method`]: a lazy list, or the refusal of one that has
/// to see every element.
// Cost: O(1); the elements are produced on demand.
fn unbounded_range_answer(target: &Value, method: &str) -> Option<Result<Value, RuntimeError>> {
    match method {
        "are" => Some(Err(RuntimeError::cannot_lazy_action("infer type on"))),
        "collate" => Some(Err(RuntimeError::cannot_lazy_action("sort"))),
        "values" | "cache" => {
            crate::builtins::method_table::collections::range::listify(target, false)
        }
        _ => {
            let list = crate::runtime::unbounded_range::lazy_list(target)?;
            Some(Ok(Value::lazy_list(crate::gc::Gc::new(list))))
        }
    }
}

/// Whether [`step`] takes `method` on `target` away from the receiver as it
/// stands (a redirect or an answer of its own), without building the
/// redirected receiver: the table's entry declines such a call, so the entry
/// that asked it runs the step instead and no row answers the receiver as
/// one item (`\(1, 2).unique` reads the capture's list).
// Cost: O(1) tag probes and short name scans; a `Backtrace` copies its frames.
pub(crate) fn claims(target: &Value, method: &str) -> bool {
    // A lazy Match is asked by its tag: `view()` would materialize it, and
    // its accessors (`from`, `to`, `Str`, ...) are the grammar engine's hot
    // calls.
    if target.is_lazy_match_value() {
        return method == "Hash" || crate::value::match_view::is_capture_list_method(method);
    }
    match target.view() {
        ValueView::Scalar(_) => !matches!(method, "raku" | "perl"),
        ValueView::Array(_, kind) if kind.is_itemized() => {
            method != "VAR" && !observes_container(method)
        }
        ValueView::Hash(_) if target.hash_is_itemized() => {
            method != "VAR" && !observes_container(method)
        }
        ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            crate::runtime::utils::is_hashlike_any_list_method(method)
        }
        ValueView::Capture { .. } => {
            method == "Hash" || crate::value::match_view::is_capture_list_method(method)
        }
        ValueView::Enum { .. } => {
            Interpreter::enum_aggregate_base(target, method).is_some()
                || enum_member_answer(target, method, 0).is_some()
        }
        ValueView::Channel(_) => reads_own_list(target, method),
        ValueView::Uni(_) => is_uni_list_method(method),
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => is_unbounded_range_method(target, method, 0),
        ValueView::Instance { .. } => {
            reads_own_list(target, method)
                || (is_stash_map_method(method) && is_stash(target))
                || target.match_list_receiver(method).is_some()
                || (crate::builtins::method_table::CHANNEL_LIST_COERCIONS.contains(&method)
                    && crate::builtins::method_table::promise_channel_receiver_of(target)
                        .is_some_and(|r| matches!(r.view(), ValueView::Channel(_))))
        }
        _ => target.is_match_instance() && target.match_list_receiver(method).is_some(),
    }
}

/// [`step`], with the checks that need the interpreter: a `self.list` redirect
/// yields to a method the receiver's own class (an `augment`, a grammar)
/// declares, and a `Cool` method of a user `IO::Path` subclass reads its path
/// (#12149).
// Cost: as [`step`], plus a memoized method probe for a `self.list` redirect
// and, for an instance, `io_path_subclass_cool_receiver`'s.
pub(crate) fn step_in(
    interp: &mut Interpreter,
    target: &Value,
    method: &str,
    argc: usize,
) -> Option<Step> {
    if let Some(path) = interp.io_path_subclass_cool_receiver(target, method) {
        return Some(Step::Redirect(path, Why::Delegate));
    }
    // `Junction.Bool` (and `Mu.so`/`Mu.not` through it) collapses the
    // junction through each eigenstate's own `Bool`, a user method included,
    // which only the interpreter can call (#17513). So does `Mu.so` through
    // the `Bool` of a role mixed into the receiver.
    if argc == 0
        && matches!(method, "Bool" | "so" | "not")
        && (matches!(target.view(), ValueView::Junction { .. })
            || (method != "Bool" && interp.types.mixin_composes_method(target, "Bool")))
    {
        let negate = method == "not";
        return Some(Step::Answer(
            interp
                .eval_truthy_result(target)
                .map(|truth| Value::truth(truth != negate)),
        ));
    }
    if reads_own_list(target, method)
        && !interp.has_user_method(crate::runtime::utils::value_type_name(target), method)
    {
        return Some(
            match interp.call_method_with_values(target.clone(), "list", Vec::new()) {
                // A supply ends before its values are a list; a channel's
                // list receives on demand.
                Ok(list) => match list.view() {
                    ValueView::LazyList(lazy) if is_supply(target) || !reads_on_demand(method) => {
                        // `head` receives the one value it answers.
                        let items = if method == "head" && argc == 0 {
                            interp.force_lazy_list_vm_n(&lazy, 1)
                        } else {
                            interp.force_lazy_list_bridge(&lazy)
                        };
                        match items {
                            Ok(items) => Step::Redirect(Value::array(items), Why::SelfList),
                            Err(err) => Step::Answer(Err(err)),
                        }
                    }
                    _ => Step::Redirect(list, Why::SelfList),
                },
                Err(err) => Step::Answer(Err(err)),
            },
        );
    }
    match step(target, method, argc)? {
        Step::Redirect(_, Why::SelfList) | Step::Answer(_)
            if self_list_overridden(interp, target, method) =>
        {
            None
        }
        step => Some(step),
    }
}

/// Whether the receiver's own class declares `method`, which then wins over
/// `Any`'s `self.list.METHOD`.
// Cost: one memoized method probe.
fn self_list_overridden(interp: &mut Interpreter, target: &Value, method: &str) -> bool {
    if target.is_match_instance() {
        return interp.has_user_method(target.match_dispatch_class(), method);
    }
    matches!(
        target.view(),
        ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
    ) && interp.has_user_method(crate::runtime::utils::value_type_name(target), method)
}

/// Whether only the general (by-name) entry, `call_method_with_values`,
/// answers `method` on `target`: a receiver state the rows and the pure
/// cascades cannot read, so a native entry declines the call before it asks
/// either. The states (ADR-11276 slice 5, #11276):
///
/// - a `Proxy`, which the general entry FETCHes (its identity methods are the
///   container's own);
/// - a receiver whose elements live behind an iterator the rows cannot pull:
///   an `IterationBuffer`, a user instance or a role mixin with its own
///   `iterator` (and no method of this name), for the iteration methods;
/// - an `is Range`/`is Seq` subclass instance with its own `iterator` or
///   `list`, for the list methods those answer;
/// - a lazy source a `map`/`grep` turns into a pipeline stage;
/// - `pick`/`roll` of an enum type object (or its name), whose values only the
///   enum registry knows;
/// - `.raku` of a typed or `Map`-declared `Hash`, which names its type.
// Cost: O(1) name and tag probes; for an instance or mixin with an iteration
// name, two memoized method probes; for a typed `Hash.raku`, one metadata
// lookup.
pub(crate) fn general_entry_owns(
    interp: &mut Interpreter,
    target: &Value,
    method: &str,
    argc: usize,
) -> bool {
    if target.is_proxy_value() {
        return !matches!(
            method,
            "VAR" | "WHAT" | "WHICH" | "WHERE" | "HOW" | "WHY" | "REPR" | "DEFINITE"
        );
    }
    if interp.buf_own_list_reads(target, method) {
        return true;
    }
    // An `is Range`/`is Seq` subclass with its own `iterator` lists through
    // it (#15361), and one with its own `list` reads `join`/`Array`/... from
    // it (#16022): the instance dispatch (`own_iteration_view`) answers.
    if interp.payload_instance_lists_own_iterator(target, method)
        || interp.payload_instance_reads_own_list(target, method)
        || interp.quanthash_own_list_source(target, method).is_some()
    {
        return true;
    }
    if matches!(
        method,
        "grep" | "map" | "first" | "sort" | "head" | "tail" | "flat"
    ) && iterates_elsewhere(interp, target, method)
    {
        return true;
    }
    if matches!(method, "map" | "grep")
        && target.is_lazy_list_value()
        && Interpreter::is_lazy_pipe_source(target)
    {
        return true;
    }
    if matches!(method, "pick" | "roll") && argc <= 1 {
        return match target.view() {
            ValueView::Package(name) => interp
                .types
                .registry()
                .enum_types
                .contains_key(name.as_str()),
            ValueView::Str(name) => interp
                .types
                .registry()
                .enum_types
                .contains_key(name.as_str()),
            _ => false,
        };
    }
    method == "raku"
        && argc == 0
        && !target.is_lazy_match_value()
        && matches!(target.view(), ValueView::Hash(_))
        && interp.types.has_container_type_metadata(target)
}

/// Whether `target`'s elements are pulled through an iterator the rows cannot
/// run for `method`.
// Cost: O(1) tag probes, plus two memoized method probes for an instance or
// a mixin.
fn iterates_elsewhere(interp: &mut Interpreter, target: &Value, method: &str) -> bool {
    if crate::runtime::nqp_ops_list::is_iteration_buffer(target) {
        return true;
    }
    match target.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if !attributes.contains_key(crate::symbol::wk::array_storage())
            && !attributes.contains_key(crate::symbol::wk::hash_storage()) =>
        {
            interp.has_user_method(class_name.as_str(), "iterator")
                && !interp.has_user_method(class_name.as_str(), method)
        }
        ValueView::Mixin(..) => {
            interp.types.mixin_composes_method(target, "iterator")
                && !interp.types.mixin_composes_method(target, method)
        }
        _ => false,
    }
}

/// What a `but`-mixed value means for one 0-argument call.
pub(crate) enum MixinStep {
    /// The interpreter answers (a role mixin that must deep-copy its cell, or
    /// declares `of`/`keyof`; a plain allomorph's own row).
    Decline,
    /// The mixin's override, or the call answered on the wrapped value with the
    /// mixin put back.
    Answer(Result<Value, RuntimeError>),
    /// Ask the call of the wrapped value.
    Delegate(Value),
}

/// The step for `method` called with no argument on a `but`-mixed value, or
/// `None` when `target` is none. The order is Rakudo's: a plain allomorph's row
/// first (it is the table's), then what the mixin overrides (`Bool`, `Str`,
/// the stringifying methods, a mixin key named after the method), then the
/// wrapped value's own method. A role mixin's rows came before this step, at
/// the entries (`mixin_role_owners_of`).
// Cost: O(k) for the k mixin keys scanned by name; a delegated or cloned call
// adds the wrapped value's own cost.
pub(crate) fn mixin_step(target: &Value, method_sym: Symbol) -> Option<MixinStep> {
    use crate::builtins::methods_0arg::{native_method_0arg, raku_repr};
    if !target.is_mixin_value() {
        return None;
    }
    let ValueView::Mixin(inner, mixins) = target.view() else {
        return None;
    };
    let method = method_sym.as_str();
    let has_role = || mixins.keys().any(|k| k.starts_with("__mutsu_role__"));
    // A plain allomorph's method with a row is the row's (§9.101).
    if crate::builtins::method_table::allomorph::answers(target, method_sym, &[]) {
        return Some(MixinStep::Decline);
    }
    if method == "Bool"
        && let Some(bool_val) = mixins.get("Bool")
    {
        return Some(MixinStep::Answer(Ok(bool_val.clone())));
    }
    if (method == "Str" || method == "~")
        && let Some(str_val) = mixins.get("Str")
    {
        return Some(MixinStep::Answer(Ok(str_val.clone())));
    }
    // A Bool with a mixed-in Bool override and no `Str` or role mixin
    // (`True but False`) is that Bool for every method, as in Rakudo (`.Str`,
    // `.Int`, `.not` and `.raku` all follow the effective truth, §9.111).
    if matches!(inner.as_ref().view(), ValueView::Bool(_))
        && mixins.get("Str").is_none()
        && !has_role()
        && let Some(ValueView::Bool(b)) = mixins.get("Bool").map(Value::view)
    {
        return Some(MixinStep::Delegate(Value::truth(b)));
    }
    // An allomorph gists as its preserved source string (`<1e3>.gist` is
    // `1e3`). A `Str` mixed into another value (`5 but "x"`) is what `.gist`
    // and `.raku` answer only where the value's own method calls `.Str`.
    if matches!(method, "gist" | "raku")
        && let Some(str_val) = mixins.get("Str")
        && matches!(str_val.view(), ValueView::Str(_))
    {
        let allomorph = crate::value::types::allomorph_type_name(inner, mixins).is_some();
        if method == "gist" && (allomorph || super::gist_str::gist_is_its_str(inner)) {
            // `Allomorph.gist` is the text it was written with, also
            // under a string mixed into it.
            let text = if allomorph {
                crate::value::types::allomorph_text(mixins).unwrap_or(str_val)
            } else {
                str_val
            };
            return Some(MixinStep::Answer(Ok(text.clone())));
        }
        if method == "raku"
            && !allomorph
            && let Some(text) = super::gist_str::raku_of_str(inner, &str_val.to_string_value())
        {
            return Some(MixinStep::Answer(Ok(Value::str(text))));
        }
    }
    // A `Rat` with anything mixed in writes its fraction (`(1.5 but 3).raku`
    // is `<3/2>`); a role may declare its own `raku`.
    if method == "raku"
        && !has_role()
        && matches!(inner.view(), ValueView::Rat(..))
        && crate::value::types::allomorph_type_name(inner, mixins).is_none()
        && let Some(text) = super::gist_str::raku_of_str(inner, "")
    {
        return Some(MixinStep::Answer(Ok(Value::str(text))));
    }
    // An allomorph's `wordcase` reads the Str part but keeps the allomorph
    // type; its other string methods are `Str`'s and `Cool`'s rows on the Str
    // part (§9.101).
    if method == "wordcase"
        && let Some(str_val) = mixins.get("Str")
    {
        let wordcased = crate::builtins::unicode::wordcase_str(&str_val.to_string_value());
        return Some(MixinStep::Answer(Ok(
            crate::value::types::allomorph_wordcase_result(inner, wordcased),
        )));
    }
    // The value as an item, or as a list of one, keeps what is mixed in
    // (`Interpreter::mixed_scalar_as_item`).
    if crate::value::types::allomorph_type_name(inner, mixins).is_none()
        && crate::sym_in!(
            method_sym,
            "self"
                | "item"
                | "head"
                | "tail"
                | "min"
                | "max"
                | "pick"
                | "roll"
                | "tree"
                | "WHICH"
                | "Slip"
                | "cache"
                | "reverse"
                | "sort"
                | "unique"
                | "values"
        )
        && (inner.is_builtin_scalar() || matches!(inner.view(), ValueView::Enum { .. }))
    {
        return Some(MixinStep::Decline);
    }
    // A role mixed into a value whose `gist` is its `Str` may declare `Str`:
    // the interpreter's mixin dispatch asks the mixin's `Str` (§9.237).
    if has_role()
        && (method == "gist" && super::gist_str::gist_is_its_str(inner)
            || method == "raku"
                && crate::value::types::allomorph_type_name(inner, mixins).is_none()
                && super::gist_str::raku_of_str(inner, "").is_some())
    {
        return Some(MixinStep::Decline);
    }
    // An enum value names the composed type in its source form (`E+{R}::a`).
    if method == "raku"
        && let ValueView::Enum { key, .. } = inner.view()
        && crate::value::role_mixin_suffix(mixins).is_some()
    {
        let type_name = crate::value::what_type_name(target);
        return Some(MixinStep::Answer(Ok(Value::str(
            raku_repr::enum_raku_repr(&type_name, key.as_str()),
        ))));
    }
    // An allomorph with something mixed in names the composed type in its
    // identity and its source form (`IntStr+{R}.new(5, "5")`).
    if crate::value::types::allomorph_type_name(inner, mixins).is_some() {
        let own = match method {
            "WHICH" => super::scalars::allomorph_own::which(target, &[]),
            "raku" => super::scalars::allomorph_own::raku(target, &[]),
            _ => None,
        };
        if let Some(answer) = own {
            return Some(MixinStep::Answer(answer));
        }
    }
    // A role mixed into a type object (`(Int but R).Str`) is still a type
    // object, whose string-context warning names the composed type; only the
    // interpreter's mixin dispatch knows that name (#20654).
    if matches!(method, "Str" | "Stringy")
        && has_role()
        && matches!(
            inner.as_ref().view(),
            ValueView::Package(_) | ValueView::Nil
        )
    {
        return Some(MixinStep::Decline);
    }
    // What `.WHY` answers without documentation says so.
    if method == "gist"
        && let Some(text) = crate::runtime::why_suggestion::suggestion_text(mixins)
    {
        return Some(MixinStep::Answer(Ok(text.clone())));
    }
    // A Set/Bag/Mix names its own type in `.raku` and `.gist`, so a `but`-mixed
    // one names the role with it (`Set+{R}.new("a")`, `Set+{R}(a)`); only the
    // wrapper knows the mixed name.
    if matches!(method, "raku" | "gist") && crate::value::role_mixin_suffix(mixins).is_some() {
        // An object element renders through its own `gist`, which only the
        // interpreter can call (`dispatch_mixin_method_call`).
        if method == "gist" && crate::runtime::Interpreter::quanthash_needs_element_dispatch(inner)
        {
            return Some(MixinStep::Decline);
        }
        let type_name = crate::value::what_type_name(target);
        let rendered = if method == "gist" {
            crate::runtime::utils::setbagmix_gist_named(inner, Some(&type_name))
        } else {
            raku_repr::setbagmix_raku_named(inner, Some(&type_name))
        };
        if let Some(rendered) = rendered {
            return Some(MixinStep::Answer(Ok(Value::str(rendered))));
        }
        // So does a `Map` (`Map+{R}.new((a => 1))`), whose `.raku` may need the
        // interpreter (`dispatch_mixin_method_call`).
        if method == "raku" && crate::runtime::Interpreter::is_map(inner) {
            return Some(MixinStep::Decline);
        }
        if crate::runtime::Interpreter::is_map(inner)
            && let Some(Ok(text)) =
                crate::builtins::methods_0arg::native_method_0arg(inner, method_sym)
            && let Some(rest) = text.to_string_value().strip_prefix("Map")
        {
            let suffix = crate::value::role_mixin_suffix(mixins).unwrap_or_default();
            return Some(MixinStep::Answer(Ok(Value::str(format!(
                "Map{suffix}{rest}"
            )))));
        }
    }
    // A type object (`Any but role Meows {...}`) names its composed type in
    // `.gist`/`.raku`, as a Set/Bag/Mix does above; it has no user-class
    // dispatch below it to retarget the name.
    if matches!(method, "raku" | "gist")
        && matches!(inner.view(), ValueView::Package(_))
        && crate::value::role_mixin_suffix(mixins).is_some()
    {
        // The interpreter can honor an inherited gist method on the composed
        // receiver before it falls back to its short type name.
        if method == "gist" {
            return Some(MixinStep::Decline);
        }
        // A type object renamed by `.^set_name` renders by that name.
        let composed = mixins
            .type_name()
            .map(|name| name.to_string())
            .unwrap_or_else(|| crate::value::what_type_name(target));
        return Some(MixinStep::Answer(Ok(Value::str(composed))));
    }
    // A `but`-mixed type object has its own identity, keyed like the composed
    // class of its instances (`T.WHICH eq T.make(1).WHAT.WHICH`, #17206).
    if method == "WHICH"
        && matches!(inner.view(), ValueView::Package(_) | ValueView::Nil)
        && crate::value::role_mixin_suffix(mixins).is_some()
    {
        return Some(MixinStep::Answer(Ok(
            crate::builtins::methods_0arg::which::which_of(target),
        )));
    }
    // `^name` is deliberately not answered here (ADR-0060): a rename can live
    // on the composition-keyed shared `.WHAT` node, which needs the interpreter.
    //
    // `.clone` of a mixed-in value keeps the mixin (`(5 but False).clone` stays
    // `Int+{...}`; a Match, modelled as a string carrying its match state as a
    // mixin, stays a Match): clone the inner and put the mixins back. A role
    // mixin or an `:attr(val)` override needs the interpreter-backed clone so
    // the role's private cell is deep-copied.
    if method == "clone" {
        if mixins
            .keys()
            .any(|k| k.starts_with("__mutsu_role__") || k.starts_with("__mutsu_attr__"))
        {
            return Some(MixinStep::Decline);
        }
        let inner_clone = match native_method_0arg(inner, method_sym) {
            Some(Ok(v)) => v,
            Some(Err(e)) => return Some(MixinStep::Answer(Err(e))),
            None => inner.as_ref().clone(),
        };
        return Some(MixinStep::Answer(Ok(Value::mixin_with_state(
            inner_clone,
            mixins.as_ref().clone(),
        ))));
    }
    // A role mixed in may parameterize the element or key type
    // (`%h but Associative[Int, Int]`) or declare `of` itself: the
    // interpreter's mixin dispatch reads the composition (§9.86).
    if matches!(method, "of" | "keyof") && has_role() {
        return Some(MixinStep::Decline);
    }
    // A mixin key named after the method: `True but [1, 2]` answers `.Array`.
    if let Some(mixin_val) = mixins.get(method) {
        return Some(MixinStep::Answer(Ok(mixin_val.clone())));
    }
    // A coercion to a type the wrapped value already is returns the value
    // itself in Rakudo (`method Int(Int:D:) { self }`), so the mixin survives
    // it: `(5 but R).Int` still does `R`, and `(5 but "five").Int` still
    // stringifies as `five`.
    if crate::value::mixin_identity::keeps_mixin_through(inner, mixins, method) {
        return Some(MixinStep::Answer(Ok(target.clone())));
    }
    if crate::value::mixin_identity::makes_mixin_like(inner, mixins, method)
        && let Some(Ok(number)) = native_method_0arg(inner, method_sym)
        && matches!(number.view(), ValueView::Rat(..) | ValueView::BigRat(..))
    {
        return Some(MixinStep::Answer(Ok(Value::mixin_with_state(
            number,
            mixins.as_ref().clone(),
        ))));
    }
    // `.flat` runs on the whole mixin: `flat_val` flattens through a container
    // inner while preserving a non-container inner's composition.
    if method == "flat" {
        let mut result = Vec::new();
        crate::builtins::flat_val(
            &crate::builtins::deitemize_flat_operand(target),
            &mut result,
            true,
        );
        return Some(MixinStep::Answer(Ok(Value::seq(result))));
    }
    // A role mixin over a SCALAR is itself the single element of its
    // `.list`/`.List`/`.Array` (`(5 but R).list[0].r`); only an aggregate's
    // mixin folds into its elements.
    if matches!(method, "list" | "List" | "Array") {
        let result = native_method_0arg(inner, method_sym);
        if let Some(Ok(res)) = &result
            && let ValueView::Array(items, kind) = res.view()
            && items.len() == 1
            && items
                .iter()
                .next()
                .is_some_and(|e| e.deref_container() == *inner.as_ref())
        {
            return Some(MixinStep::Answer(Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(vec![target.clone()])),
                kind,
            ))));
        }
        return Some(match result {
            Some(answer) => MixinStep::Answer(answer),
            None => MixinStep::Decline,
        });
    }
    // A collection's `raku` row needs the interpreter (a typed container names
    // its type); a mixed-in one renders its own source form, the `$` of an
    // itemized inner included.
    if method == "raku"
        && matches!(
            inner.as_ref().view(),
            ValueView::Array(..) | ValueView::Seq(_) | ValueView::Hash(..) | ValueView::Pair(..)
        )
    {
        return Some(
            match crate::builtins::method_table::collection_render_names::raku(inner, &[]) {
                Some(answer) => MixinStep::Answer(answer),
                None => MixinStep::Decline,
            },
        );
    }
    // The string methods of `<0x1F> but R` read its string half.
    Some(MixinStep::Delegate(
        crate::value::types::allomorph_under_mixin(target)
            .unwrap_or_else(|| inner.as_ref().clone()),
    ))
}
