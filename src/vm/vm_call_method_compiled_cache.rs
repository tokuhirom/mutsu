use super::vm_method_call_plan::MethodFastHints;
use super::*;
use crate::runtime::CallSite;
use crate::runtime::where_plan_cache::CandidateShape;
use crate::vm::vm_method_call_attrs::CallAttrs;

/// Cache-key stand-in for the parser's synthetic test-assertion callsite-line
/// marker. Deliberately the marker's own reserved key name: it can never
/// collide with a `value_type_name`, and it keeps "marker present" and "marker
/// absent" in distinct cache buckets.
const CALLSITE_LINE_MARKER_KEY: &str = "__mutsu_test_callsite_line";

/// Reserved key marking a named argument in a multi cache key. It is followed
/// by the argument's name and then by the key of its value, so a named
/// argument can never be read as a positional one.
const NAMED_ARG_KEY: &str = "__mutsu_named_arg__";

/// Cache-key marker appended after an argument's type key when that argument is
/// not concrete (`value_is_concrete` is false -- the bit a smiley tests). A `:D`/`:U` smiley candidate set
/// dispatches on exactly that bit on top of the type, so a key that carries it
/// stays a function of the winner — which is what lets
/// `multi_dispatch_type_cacheable` / `func_multi_dispatch_type_cacheable` admit
/// smiley candidates instead of refusing the whole name. Emitted only for the
/// undefined case, so the common (defined) key shape is unchanged; the name is
/// reserved and can never collide with a type name or a `value_type_name`.
const UNDEFINED_ARG_KEY: &str = "__mutsu_key_undefined";

/// Cache-key marker introducing the *declared type* of a `VarRef` argument's
/// source variable. Without the marker a declared-type key would be
/// indistinguishable from the value key of an additional argument
/// (`f($x)` with `my Int $x` vs `f(1, 2)` would both key as `[Int, Int]`), and
/// the two calls have different arities and therefore different winners.
const DECLARED_TYPE_KEY: &str = "__mutsu_key_declared_type";
/// The literal-provenance twin of `DECLARED_TYPE_KEY`: a reserved marker so a
/// literal argument's synthetic native type can never be mistaken for the
/// value key of an extra argument.
const LITERAL_NATIVE_KEY: &str = "__mutsu_key_literal_native";

/// Cache-key marker introducing an enum VALUE argument's `(enum type, member)`
/// pair. An enum member refines within one `value_type_name` -- `Less` and
/// `More` are both `Order` -- so `multi f(Less)` and `multi f(More)` need
/// distinct buckets.
const ENUM_MEMBER_KEY: &str = "__mutsu_key_enum_member";

/// Cache-key marker introducing the governing owner of a `proto method`'s
/// `{*}` redispatch: the candidate set stops at that class, so the same
/// `(class, method, argument types)` resolves differently per boundary.
const PROTO_BOUNDARY_KEY: &str = "__mutsu_key_proto_boundary";

/// The reserved marker names above, plus the three native type names a literal
/// argument keys as, interned ONCE per process instead of on every use.
///
/// `multi_arg_type_keys` runs on every multi call — twice, since the callsite
/// resolution and `resolve_function_multi_cached` each build the key — and
/// emitted up to three of these per argument. Each was a `Symbol::intern` of a
/// compile-time constant: a thread-local borrow plus a hash of a ~25-byte
/// string, for an answer that can never change. Measured on a 200 000-iteration
/// `multi sub m(Mu $c, $d = '')` loop, `multi_arg_type_keys` interned 12 names
/// per call, 8 of them from this fixed set (#7573).
mod key_syms {
    use crate::symbol::Symbol;

    macro_rules! key_sym {
        ($($f:ident => $s:expr;)*) => {$(
            #[inline(always)]
            pub(super) fn $f() -> Symbol {
                static CELL: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
                *CELL.get_or_init(|| Symbol::intern($s))
            }
        )*};
    }

    key_sym! {
        callsite_line_marker => super::CALLSITE_LINE_MARKER_KEY;
        named_arg => super::NAMED_ARG_KEY;
        undefined_arg => super::UNDEFINED_ARG_KEY;
        declared_type => super::DECLARED_TYPE_KEY;
        literal_native => super::LITERAL_NATIVE_KEY;
        enum_member => super::ENUM_MEMBER_KEY;
        proto_boundary => super::PROTO_BOUNDARY_KEY;
        native_int => "int";
        native_uint => "uint";
        native_num => "num";
        native_str => "str";
        // A NUL cannot occur in a Raku type name, so the marker never reads
        // as the key of an argument.
        proxy_arg => "\u{0}proxy-arg";
        typed_array => "\u{0}typed-array";
        // The argument is written as a literal: a native parameter takes it
        // although it is a boxed value.
        literal_arg => "\u{0}literal-arg";
    }
}

/// Whether a named (`Pair`) argument may be keyed by
/// [`Interpreter::multi_arg_type_keys_impl`].
#[derive(Clone, Copy, PartialEq, Eq)]
enum NamedArgs {
    /// Refuse the whole call: no key (the function-side caches).
    Refuse,
    /// Key a top-level named argument by name and value key.
    Key,
    /// Keying the value of a named argument: positional rules, no call-site
    /// literal mask (that mask indexes the call's own positionals), and no
    /// nested named argument.
    KeyedValue,
    /// [`NamedArgs::Key`] for the plain-method lane, which also keys a
    /// positional `Proxy` -- by a marker, never by what its FETCH answers
    /// (#18321). Only the lane may: no probe of the stretch it skips reads a
    /// Proxy argument's value (`vm_call_method_plain_lane`), while a multi
    /// candidate set dispatches on that value.
    LaneKey,
}

impl Interpreter {
    pub(crate) fn refresh_method_caches_for_generation(&mut self) {
        let generation = self.types.registry().method_generation;
        if self.caches.method_cache_generation == generation {
            return;
        }
        self.caches.method_cache_generation = generation;
        self.caches.method_resolve_cache.clear();
        self.caches.last_method_resolve = None;
        self.caches.fast_method_cache.clear();
        self.caches.plain_method_lane.clear();
        self.caches.plain_method_lane_candidate = None;
        self.caches.accessor_lane.clear();
        self.caches.method_site_ic.clear();
        self.caches.method_site_ic_site = None;
        self.caches.rw_accessor_constraint.clear();
        self.caches.ctor_lane.clear();
        self.caches.bless_lane.clear();
        self.caches.user_new_lane.clear();
        self.caches.ctor_lane_candidate = None;
        self.caches.native_ctor_plan_cache.clear();
        self.caches.native_ctor_plan_builtin.clear();
        self.caches.multi_resolve_cache.clear();
        self.caches.multi_type_cacheable.clear();
        self.caches.where_plan_cache.clear();
        self.caches.where_plan_cacheable.clear();
        self.caches.method_int_checks.clear();
        self.caches.native_lever_a_override_cache.clear();
        self.caches.resolved_seq_cache.clear();
        self.caches.dispatch_multi_candidate.clear();
        self.caches.classhow_lookup_cache.clear();
        self.caches.classhow_can_cache.clear();
        self.caches.fallback_sites.clear();
        self.caches.type_answers.clear();
        self.caches.deferral_site_needs.clear();
        self.caches.deferral_chains.clear();
        self.caches.metamodel_how_class.clear();
        self.caches.nominal_param_defs.clear();
        self.caches.builtin_method_reached.clear();
        self.caches.builtin_method_from_mu.clear();
        self.caches.clear_private_zeroarg_method_cache();
    }

    /// Try compiled method fast path; fall back to interpreter.
    ///
    /// Wrapper that preserves the caller's env `self`: the inner dispatch can run
    /// an interpreted instance method, which binds `self` in env without the
    /// save/restore that `call_method_with_values` performs. Without this, a bare
    /// stringification (`"$obj"` → `StringConcat` → this) leaves the caller's
    /// `self` pointing at `$obj`, breaking a later `self` read in an enclosing
    /// nested sub (which resolves `self` from env via `GetSelfOrNoSelf`).
    /// Build the per-argument key for the sound multi-resolution caches.
    ///
    /// Each argument contributes its runtime type, plus the two other
    /// properties dispatch can read: its *definedness* (a `:D`/`:U` smiley
    /// candidate tests exactly that) and, for a `VarRef`, the *declared type*
    /// of the variable it came from. Both are emitted behind reserved markers
    /// so they cannot be confused with an ordinary type key.
    ///
    /// Returns `None` (do not cache) for an argument whose contribution to
    /// dispatch cannot be reduced to those: a `Junction` (which autothreads), a
    /// container or `Capture`, and a genuine named/positional `Pair` — the
    /// internal callsite-line marker excepted, since it is filtered out before
    /// binding and no signature can declare it.
    pub(crate) fn multi_arg_type_keys(
        &mut self,
        args: &[Value],
    ) -> Option<Vec<crate::symbol::Symbol>> {
        self.multi_arg_type_keys_at(args, &CallSite::none())
    }

    /// [`Self::multi_arg_type_keys`] for the call at `site` (ADR-21711 E1),
    /// whose literal and native arguments key apart from a plain value's.
    // Cost: O(a), a = arguments (one type-key intern each).
    pub(crate) fn multi_arg_type_keys_at(
        &mut self,
        args: &[Value],
        site: &CallSite,
    ) -> Option<Vec<crate::symbol::Symbol>> {
        // A variable argument keys its declared type behind a marker too
        // (three symbols), and a hot call site passes variables: sized for
        // that, so the key is built without a reallocation (#22600).
        let mut keys = Vec::with_capacity(args.len() * 3);
        self.multi_arg_type_keys_impl(args, &mut keys, NamedArgs::Refuse, site.literal_native_args)
            .then_some(keys)
    }

    /// [`Self::multi_arg_type_keys`] into a caller-owned (reusable) buffer,
    /// for a call whose named arguments are keyed by name and value type ([`NamedArgs::Key`]) instead of refusing
    /// the call: the plain-method lane's key.
    // Cost: O(a), a = arguments (one type-key intern each).
    pub(crate) fn multi_arg_type_keys_into_with_named(
        &mut self,
        args: &[Value],
        keys: &mut Vec<crate::symbol::Symbol>,
    ) -> bool {
        self.multi_arg_type_keys_impl(args, keys, NamedArgs::LaneKey, 0)
    }

    /// [`Self::multi_arg_type_keys`] for a METHOD candidate set, which keys a
    /// named argument by its name and its value's type key instead of
    /// refusing the whole call (see [`NamedArgs::Key`]).
    // Cost: O(a), a = arguments (one type-key intern each).
    pub(crate) fn multi_arg_type_keys_with_named(
        &mut self,
        args: &[Value],
    ) -> Option<Vec<crate::symbol::Symbol>> {
        self.multi_arg_type_keys_with_named_at(args, &CallSite::none())
    }

    /// [`Self::multi_arg_type_keys_with_named`] for the call at `site`
    /// (ADR-21711 E1), as [`Self::multi_arg_type_keys_at`].
    // Cost: O(a), a = arguments (one type-key intern each).
    pub(crate) fn multi_arg_type_keys_with_named_at(
        &mut self,
        args: &[Value],
        site: &CallSite,
    ) -> Option<Vec<crate::symbol::Symbol>> {
        let mut keys = Vec::with_capacity(args.len() * 3 + 2);
        self.multi_arg_type_keys_impl(args, &mut keys, NamedArgs::Key, site.literal_native_args)
            .then_some(keys)
    }

    /// Push the whole key [`Self::multi_arg_type_keys_impl`] gives `arg` when
    /// it is a plain value: an instance, a type object, a built-in scalar
    /// (unless `scalar_may_be_native`: a native one keys its native type as
    /// well), an Array/List that is no native `array`, or a Hash of no more
    /// than an element and a key type. `false`, with nothing pushed, for
    /// anything else, a lazy `Match` included.
    // Cost: O(1), read from the tag and the node's header; one intern per
    // element or key type of a typed container.
    #[inline]
    fn push_plain_arg_key(arg: &Value, scalar_may_be_native: bool, keys: &mut Vec<Symbol>) -> bool {
        if let Some(class) = arg.plain_instance_class() {
            keys.push(class);
            return true;
        }
        // The type-key statistics below count these kinds.
        if crate::vm::vm_stats::enabled() {
            return false;
        }
        if let Some(scalar) = arg.builtin_scalar_type() {
            if !scalar_may_be_native {
                keys.push(scalar);
            }
            return !scalar_may_be_native;
        }
        if let Some(name) = arg.package_symbol() {
            keys.push(name);
            keys.push(key_syms::undefined_arg());
            return true;
        }
        if let Some((data, kind)) = arg.as_array() {
            if data.composition.is_composed()
                || data
                    .declared_type
                    .as_deref()
                    .is_some_and(|d| d.starts_with("array"))
                || arg.is_iteration_buffer_view()
            {
                return false;
            }
            if let Some(of) = data.value_type.as_deref() {
                keys.push(key_syms::typed_array());
                keys.push(Symbol::intern(of));
            }
            keys.push(if kind.is_real_array() {
                crate::sym!("Array")
            } else {
                crate::sym!("List")
            });
            return true;
        }
        let Some(data) = arg.as_hash() else {
            return false;
        };
        // A `Map` or a pad's `PseudoStash` is a Hash node declared as such.
        if data.composition.is_composed() || data.declared_type.is_some() {
            return false;
        }
        for of in [data.value_type.as_deref(), data.key_type.as_deref()]
            .into_iter()
            .flatten()
        {
            keys.push(key_syms::typed_array());
            keys.push(Symbol::intern(of));
        }
        keys.push(crate::sym!("Hash"));
        true
    }

    /// Whether the call recorded a variable as the source of its argument
    /// `pos_idx`.
    // Cost: O(1).
    #[inline]
    fn call_arg_from_variable(&self, pos_idx: usize) -> bool {
        self.dispatch
            .call_arg_sources
            .as_ref()
            .is_some_and(|sources| {
                sources.get(pos_idx).is_some_and(Option::is_some)
                    || sources.native_type(pos_idx).is_some()
            })
    }

    fn multi_arg_type_keys_impl(
        &mut self,
        args: &[Value],
        keys: &mut Vec<crate::symbol::Symbol>,
        named: NamedArgs,
        literal_native_args: u32,
    ) -> bool {
        for (pos_idx, raw) in args.iter().enumerate() {
            let literal_native = pos_idx < 32
                && named != NamedArgs::KeyedValue
                && literal_native_args & (1 << pos_idx) != 0;
            // Only a call of two arguments takes a literal for a native one.
            if args.len() == 2 && crate::opcode::marks_literal(literal_native_args, pos_idx) {
                keys.push(key_syms::literal_arg());
            }
            // The common arguments, answered from their tag. A scalar whose
            // call recorded which variable it came from may be a captured
            // native one, which keys its declared type below. A lane reads its
            // key before the sources are at hand, and holds no plan for a
            // method whose winner depends on them (`install_method_call_plan`).
            let from_variable = named != NamedArgs::LaneKey && self.call_arg_from_variable(pos_idx);
            if Self::push_plain_arg_key(raw, literal_native || from_variable, keys) {
                continue;
            }
            // A named argument (`:$merge-clones`, `key => $c` in call
            // position) selects candidates by its NAME (which named
            // parameter or slurpy takes it) and by its value's type and
            // definedness against that parameter's constraint. Both are in
            // the key: the marker, the name, then the value's own key. Any
            // other thing a named parameter could look at (`where`, a
            // literal, a subset, a coercion, `is rw`, a sub-signature) makes
            // the candidate set value-dependent, which
            // `method_candidate_shape` already refuses wholesale. A value
            // that is itself a pair is not keyed.
            if matches!(named, NamedArgs::Key | NamedArgs::LaneKey)
                && let Some((name, value)) = raw.as_string_pair()
                && !Self::is_callsite_line_key(name)
            {
                keys.push(key_syms::named_arg());
                keys.push(Symbol::intern(name.as_str()));
                // The recursion's own first step, without the call.
                if Self::push_plain_arg_key(value, self.call_arg_from_variable(0), keys) {
                    continue;
                }
                if !self.multi_arg_type_keys_impl(
                    std::slice::from_ref(value),
                    keys,
                    NamedArgs::KeyedValue,
                    0,
                ) {
                    return false;
                }
                continue;
            }
            // A lazy Match keys by its class, as its materialized `Instance`
            // would, read on its tag: each `view()` below would materialize
            // it (#12917).
            if let Some(class) = raw.match_lazy_class_sym() {
                keys.push(class);
                continue;
            }
            // A `VarRef` (a variable passed as an argument) dispatches on the
            // *source variable's declared type* as well as on the value's own
            // type: `unwrap_varref_for_dispatch` feeds that declared type into
            // `candidate_type_distance`, so `my int $y` and `my $x` holding the
            // same `Int` can pick different candidates (roast
            // S06-multi/by-trait.t). Key BOTH, behind a reserved marker so a
            // declared-type key can never be mistaken for the value key of an
            // extra argument. The only other thing a `VarRef` argument decides
            // is whether an `is rw` parameter accepts it, and a candidate set
            // containing an `is rw` parameter is already refused wholesale by
            // `func_multi_dispatch_type_cacheable` / `multi_dispatch_type_cacheable`.
            //
            // Refusing to key a `VarRef` at all — which is what this did before
            // — meant every assertion that passes a *variable*
            // (`is $got, $expected, "..."`, `is-deeply @a, @b, "..."`, i.e. most
            // of roast) re-ran the whole candidate walk on every call.
            //
            // The value inside is borrowed: cloning every argument just to
            // look at it made a named-argument `Pair` take a refcount round
            // trip that lands in the GC candidate buffer on drop.
            let from_varref = match raw.is_varref().then(|| raw.view()) {
                Some(ValueView::VarRef { name, value, .. }) => {
                    // The symbol is at hand and the env's own `Str` is borrowed,
                    // so a typed variable argument costs no re-intern of its
                    // name and no copy of its constraint per call.
                    if let Some(tc) = self.varref_type_constraint_value(raw, name)
                        && let ValueView::Str(tc) = tc.view()
                    {
                        keys.push(key_syms::declared_type());
                        keys.push(crate::symbol::Symbol::intern(tc.as_str()));
                    }
                    Some(value)
                }
                _ => None,
            };
            let a: &Value = from_varref.unwrap_or(raw);
            // Most arguments behind a variable are plain values too.
            if from_varref.is_some() && Self::push_plain_arg_key(a, literal_native, keys) {
                continue;
            }
            // A `ContainerRef` argument (a variable boxed into a shared cell,
            // e.g. one a closure captured) type-checks by its CONTENTS
            // (`args_match_param_types_inner`), exactly like the plain value,
            // so it keys by its contents too. The one thing only a container
            // can do -- satisfy an `is rw` parameter -- never reaches this key:
            // a candidate set with an `is rw` parameter is refused wholesale by
            // `multi_dispatch_type_cacheable` / `func_multi_dispatch_type_cacheable`.
            // Refusing to key it made a Text::CSV field push (`$!csv-row.push:
            // $f` with `$f` captured by the parser's `keep` closure) re-run the
            // whole candidate walk on every call (#9494).
            // A native-typed cell dispatches as the native variable it is the
            // container of (ADR-15309), so it is keyed behind the same
            // declared-type marker a native `VarRef` gets.
            if let Some(native) = a.native_container_type() {
                keys.push(key_syms::declared_type());
                keys.push(crate::symbol::Symbol::intern(&native));
            }
            let contents: Option<Value> = a.is_container_ref().then(|| a.deref_container());
            let a: &Value = contents.as_ref().unwrap_or(a);
            if contents.is_some() && Self::push_plain_arg_key(a, literal_native, keys) {
                continue;
            }
            // The call-site mask also describes declared-native variables.
            // A light frame may omit their env type record, leaving a VarRef
            // with no declared constraint; its native bit must still differ
            // from an untyped VarRef's key, or either can reuse the other's
            // winner (#13776). Key the mask after unwrapping every argument.
            if literal_native
                && let Some(native) = match a.view() {
                    ValueView::Int(_)
                        if crate::opcode::marks_unsigned_native(literal_native_args, pos_idx) =>
                    {
                        Some(key_syms::native_uint())
                    }
                    ValueView::Int(_) => Some(key_syms::native_int()),
                    ValueView::Num(_) => Some(key_syms::native_num()),
                    ValueView::Str(_) => Some(key_syms::native_str()),
                    _ => None,
                }
            {
                keys.push(key_syms::literal_native());
                keys.push(native);
            }
            // A captured native variable arrives as its bare value, and only
            // its name tells the matcher it is a `uint` or an `int`
            // (`native_source_type`), which pick different candidates.
            if from_varref.is_none()
                && contents.is_none()
                && matches!(
                    a.view(),
                    ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_)
                )
                && from_variable
                && let Some(source) = self.native_source_type(args, Some(pos_idx))
            {
                keys.push(key_syms::declared_type());
                keys.push(crate::symbol::Symbol::intern(&source));
            }
            // A native `array[T]` is held in the `Array` representation but is
            // a different type (`array` is not a `List`), so it keys by its own
            // declared type: `(List:D $a)` and `(array:D $a)` must not share a
            // cached winner (PDF::Grammar::Test's `json-eqv`).
            let native_array_key = match a.as_array() {
                Some((data, _)) => data
                    .declared_type
                    .as_deref()
                    .filter(|d| *d == "array" || d.starts_with("array["))
                    .map(crate::symbol::Symbol::intern),
                _ => None,
            };
            // A typed Array (`my Pair @a`, `Array[Pair].new`) binds a
            // `Pair @kv` parameter by its element type, which its `Array`
            // key does not carry: `(Pair @kv)` and `(Array[Pair] @m)` must
            // not share a cached winner (Text::LTSV's `stringify`).
            if native_array_key.is_none()
                && let Some((data, _)) = a.as_array()
                && let Some(of) = data.value_type.as_deref()
            {
                keys.push(key_syms::typed_array());
                keys.push(crate::symbol::Symbol::intern(of));
            }
            // So does a typed Hash: `(Hash[Int] $h)` and `(Hash $h)` (#23085).
            // The `Hash` key that follows tells it from an Array.
            if let Some(data) = a.as_hash() {
                for of in [data.value_type.as_deref(), data.key_type.as_deref()]
                    .into_iter()
                    .flatten()
                {
                    keys.push(key_syms::typed_array());
                    keys.push(crate::symbol::Symbol::intern(of));
                }
            }
            // The plain-method lane keys a positional Proxy as such: its
            // FETCH answer may change between calls, and nothing the lane
            // skips reads it (see `NamedArgs::LaneKey`).
            if named == NamedArgs::LaneKey && a.is_proxy_value() {
                keys.push(key_syms::proxy_arg());
                continue;
            }
            // A variable keeps holding the plain Array/Hash node `does`
            // composed roles onto (ADR-20967 §3.2): it keys by the node's
            // composed view, as it dispatches, never as the plain kind.
            let composed: Option<Value> = crate::runtime::Interpreter::aggregate_current_view(a);
            let a: &Value = composed.as_ref().unwrap_or(a);
            // A plain instance, the common argument, keys by its class read
            // from the header (the `Instance` arm below) and is always
            // concrete: no general view (ADR-22594).
            if native_array_key.is_none()
                && let Some(class_name) = a.plain_instance_class()
            {
                keys.push(class_name);
                continue;
            }
            // A plain Array/List keys by its type name (the `_` arm below),
            // read from the tag (ADR-22594).
            let array_key = if native_array_key.is_none()
                && !a.is_iteration_buffer_view()
                && !crate::vm::vm_stats::enabled()
            {
                a.as_array().map(|(_, kind)| {
                    if kind.is_real_array() {
                        crate::sym!("Array")
                    } else {
                        crate::sym!("List")
                    }
                })
            } else {
                None
            };
            let key = if let Some(key) = array_key {
                key
            } else {
                match a.view() {
                _ if let Some(native) = native_array_key => native,
                ValueView::Instance { class_name, .. } => class_name,
                // A bare type object (`Int`, `Foo`, ...) must key on its OWN
                // name, not the generic `value_type_name` fallback below,
                // which collapses every type object to the literal string
                // "Package" regardless of which type it names — see
                // `todo/tickets/multi-arg-type-keys-package-collision.md`.
                ValueView::Package(name) => name,
                // An enum VALUE is its own dispatch identity, for the same
                // reason a type object is: `multi f(Less)` and `multi f(More)`
                // are distinct candidates that both see a `value_type_name` of
                // `Order`, so keying on the type alone hands the second call
                // the first one's winner (`t/anonymous-any-multi-dispatch.t`
                // "anonymous enum-value parameter still rejects peers"). Key on
                // `Type::Member`, which is unique and never a plain type name.
                ValueView::Enum {
                    enum_type, key: k, ..
                } => {
                    // Two symbols behind a reserved marker rather than one
                    // interned `"Type::Member"` string: no per-call `format!`,
                    // and no way for the pair to be read as the plain type name
                    // of some other argument.
                    keys.push(key_syms::enum_member());
                    keys.push(enum_type);
                    k
                }
                // The synthetic callsite-line marker the parser appends to every
                // test-assertion call (`ok 1, "x"` -> `..., "__mutsu_test_callsite_line" => 3`)
                // is a mutsu-internal diagnostic carrier, not a dispatch
                // participant: `bind_function_args_values` filters it out before
                // binding, and no signature can declare it (the name is reserved).
                // Keying it as a constant marker — rather than refusing to key the
                // whole call, as the general `Pair` arm below does — is what lets
                // the sound multi cache serve the vendored upstream `Test`, whose
                // `multi sub ok(Mu $cond, $desc = '')` otherwise paid a full
                // candidate walk on EVERY assertion. Only the marker's *name* is
                // keyed; its line-number value cannot select a candidate, because
                // any candidate that inspects a value at all (`where` / literal /
                // subset / smiley / coercion) makes the whole name un-cacheable in
                // `func_multi_dispatch_type_cacheable` before this key is used.
                _ if Self::is_callsite_line_marker(a) => {
                    key_syms::callsite_line_marker()
                }
                // A role mixed into a class instance or type object (a typed
                // `CArray`) dispatches on its class and the roles composed in:
                // one symbol per composition node names both (#16373).
                ValueView::Mixin(inner, mixins) => {
                    match self.caches.mixin_composition_key_sym(inner, mixins) {
                        Some(sym) => sym,
                        None => return false,
                    }
                }
                ValueView::Junction { .. }
                | ValueView::Scalar(_)
                | ValueView::ContainerRef(_)
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
                // A `Proxy` dispatches on what its FETCH answers, which can
                // change between calls: no cacheable key.
                | ValueView::Proxy { .. }
                // A `VarRef` nested inside a `VarRef` is not a shape the
                // unwrap above produces; refuse it rather than guess.
                | ValueView::VarRef { .. } => return false,
                // A Capture argument is a plain positional value of the class
                // `Capture`: no binder flattens it (only a call-site `|`
                // does, which the callers refuse before keying), and a
                // candidate that could look inside it (a sub-signature) makes
                // the whole set value-dependent and uncached. AttrX::Mooish
                // hands `\( :builder )` to `store-with-cb` on every lazy
                // build, which this used to send down the uncached dispatch
                // (#17335).
                ValueView::Capture { .. } => {
                    static CAPTURE: std::sync::OnceLock<crate::symbol::Symbol> =
                        std::sync::OnceLock::new();
                    *CAPTURE.get_or_init(|| crate::sym!("Capture"))
                }
                _ => {
                    // The scalar types every numeric/string call passes are
                    // interned once per process, not hashed per argument, and
                    // their name is not even derived.
                    let wk = crate::type_id::well_known_types();
                    let scalar = match a.view() {
                        ValueView::Int(_) | ValueView::BigInt(_) => Some(wk.int.symbol()),
                        ValueView::Num(_) => Some(wk.num.symbol()),
                        ValueView::Str(_) => Some(wk.str_.symbol()),
                        ValueView::Bool(_) => Some(wk.bool_.symbol()),
                        _ => None,
                    };
                    // ADR-0019 E1a shadow probe (zero behavior change): see
                    // `todo/deep/adr0019-e1-typeid-receiver-owner.md`. Only
                    // asked when the stats it feeds are on.
                    match scalar {
                        Some(sym) if !crate::vm::vm_stats::enabled() => sym,
                        _ => {
                            let name = crate::runtime::utils::value_type_name(a);
                            self.shadow_check_owner("multi_arg_type_keys", a, name);
                            scalar.unwrap_or_else(|| crate::symbol::Symbol::intern_static(name))
                        }
                    }
                }
                }
            };
            keys.push(key);
            // Definedness is the one *value* property a type-keyed candidate set
            // is still allowed to depend on (`Mu:D` / `Mu:U`), and the type key
            // alone does not carry it: a type object `Int` and the instance `42`
            // both key as `Int`, and an empty `Slip` keys the same as a full one.
            // Append the marker so those land in different buckets. Cheap and
            // side-effect free -- `value_is_concrete` is a pure view match, and
            // the views it would have to lock through were unwrapped
            // (`ContainerRef`) or already returned `None` (`Mixin`) above.
            if !crate::runtime::types::value_is_concrete(a) {
                keys.push(key_syms::undefined_arg());
            }
        }
        true
    }

    /// Whether one candidate parameter's type constraint makes the enclosing
    /// multi's winner depend on an argument's *value* rather than on the
    /// `(type, definedness)` pair the resolve caches key on. Shared by the
    /// method-side [`Self::multi_dispatch_type_cacheable`] and the
    /// function-side `func_multi_dispatch_type_cacheable`, which must agree:
    /// they gate the same kind of cache over the same key shape.
    ///
    /// A trailing `:D`/`:U`/`:_` smiley is **not** value-dependent: the smiley
    /// tests exactly `value_is_concrete`, and [`Self::multi_arg_type_keys`]
    /// carries that bit in the key ([`UNDEFINED_ARG_KEY`]). This is what lets
    /// the vendored upstream `Test`'s smiley-split assertions
    /// (`multi sub is(Mu $got, Mu:U $expected, …)` /
    /// `multi sub is(Mu $got, Mu:D $expected, …)`, and the four `is-deeply`
    /// candidates) be cached at all — before it, one smiley anywhere in the
    /// candidate set made every call re-run the whole candidate walk.
    /// Everything else that reads a value stays value-dependent: a coercion
    /// (`Int(Str)`), an enum-value or otherwise `::`-qualified refinement (a
    /// qualified name that declares a class or role is nominal, not one), the
    /// value-refining numeric pseudo-types, and a subset (an implicit `where`).
    pub(crate) fn type_constraint_is_value_dependent(&self, tc: &str) -> bool {
        let (base, _smiley) = crate::runtime::types::strip_type_smiley(tc);
        // The name of a declared class or role is nominal whatever it spells:
        // a parameterized role's pun (`R\0default[Any,:cmp(infix:<cmp>)]`,
        // what `::?CLASS` is substituted with in such a role's candidates)
        // carries the `(` and `:` of its arguments, which the coercion and
        // enum-value tests below would otherwise read as a refinement. That
        // kept every multi method of a role with a named parameter out of the
        // resolution caches (Concurrent::PriorityQueue's `push`, #15786).
        if base.contains(['(', ':']) {
            let registry = self.types.registry();
            if registry.classes.contains_key(base) || registry.roles.contains_key(base) {
                return false;
            }
        }
        // A `Int:D()` coercion-with-smiley keeps its `(` here, so it is still
        // caught: only the trailing smiley is peeled.
        if base.contains('(') {
            return true;
        }
        // A `::`-qualified name is a refinement when it names an enum value
        // (`Order::Less`), but a plain nominal type when it names a declared
        // class or role (`CSV::Field`) -- as nominal as an unqualified one.
        // Treating every qualified name as value-dependent kept every multi
        // over a module's own classes out of the resolution caches: Text::CSV's
        // three `CSV::Row.push` candidates re-ran the whole candidate walk on
        // every field pushed (#9494).
        // `::?CLASS` / `::?ROLE` (`multi method WHICH(::?CLASS:D:)`) name the
        // candidate's own class (the composing class, for a role method): a
        // fixed nominal type for a given receiver class, which is part of
        // every resolution cache key.
        if matches!(base, "::?CLASS" | "::?ROLE") {
            return false;
        }
        if base.contains(':') {
            let registry = self.types.registry();
            if !(registry.classes.contains_key(base) || registry.roles.contains_key(base)) {
                return true;
            }
        }
        if matches!(base, "Inf" | "NaN" | "-Inf" | "UInt") {
            return true;
        }
        let root = base.split(['[', ' ']).next().unwrap_or(base);
        if self.types.registry().subsets.contains_key(root)
            || self.types.core_type_name_is_imported(root)
            || self.types.core_type_name_is_imported(tc)
        {
            return true;
        }
        // A `constant` bound to a value and written where a type goes
        // (`constant G = Point.new(...); multi f(G)`) is a definite-value
        // constraint: every `Point` shares one type key, but only `G` binds.
        // A type alias (`constant HANDLE = uint32`) binds a type object and
        // stays nominal, whatever shape the type object has (a class with a
        // `^parameterize`, a mixin type such as upstream NativeCall's
        // `CArray`).
        !crate::runtime::utils::is_known_type_constraint(base)
            && self
                .type_name_binding(base)
                .is_some_and(|bound| crate::runtime::types::value_is_concrete(&bound))
    }

    /// Whether a `(class, method)` is a MULTI whose dispatch is purely type+arity
    /// based — i.e. the resolved candidate is a function of the receiver class +
    /// method + positional arg types, so it is safe to cache in
    /// `multi_resolve_cache`. False for non-multi methods (the existing
    /// `method_resolve_cache` handles those) and for any multi with a value-/
    /// identity-dependent candidate (`where` / literal / subset / `:D`/`:U` smiley /
    /// coercion). Memoized per `(class, method)`.
    pub(crate) fn multi_dispatch_type_cacheable(
        &mut self,
        class_sym: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        class_name: &str,
        method_name: &str,
    ) -> bool {
        if let Some(&c) = self
            .caches
            .multi_type_cacheable
            .get(&(class_sym, method_sym))
        {
            return c;
        }
        let (any_multi, value_dependent) = self.method_candidate_shape(class_name, method_name);
        let cacheable = any_multi && !value_dependent;
        self.caches
            .multi_type_cacheable
            .insert((class_sym, method_sym), cacheable);
        cacheable
    }

    /// `(any candidate is a multi, any candidate is value-dependent)` over
    /// every candidate named `method_name` in `class_name`'s MRO, public and
    /// private alike. "Value-dependent" is everything that lets a candidate's
    /// match depend on more than the argument type keys
    /// [`Self::multi_arg_type_keys`] produces: a `where`/literal/subset
    /// constraint, a code or capture sub-signature, a constrained `&` param,
    /// an `is rw` param. Uncached; the callers memoize their own verdict.
    // Cost: O(m * c * p), m = MRO length, c = candidates per class, p = params.
    pub(crate) fn method_candidate_shape(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> (bool, bool) {
        let shape = self.method_candidate_shape_split(class_name, method_name);
        (shape.any_multi, shape.value_dependent || shape.multi_where)
    }

    /// Whether a method parameter's match depends on more than the argument's
    /// type key.
    // Cost: O(t) plus one type-constraint classification, t = traits.
    pub(crate) fn method_param_reads_value(&self, pd: &crate::ast::ParamDef) -> bool {
        if pd.where_constraint.is_some() || pd.literal_value.is_some() {
            return true;
        }
        // A code-signature callback (`&cb:(Int)`) or capture
        // subsignature (`|c($a, $b)`) dispatches on the argument's
        // signature/shape, not its `value_type_name`. The sub-signature of a
        // named alias (`:d(:$directed)`) destructures nothing: it is one more
        // name for the same argument, so its parameters decide.
        if pd.code_signature.is_some() {
            return true;
        }
        if let Some(sub) = &pd.sub_signature
            && !(pd.named_alias && !sub.iter().any(|p| self.method_param_reads_value(p)))
        {
            return true;
        }
        // A CONSTRAINED `&`-sigil parameter dispatches on the
        // passed routine's declared RETURN type — see the matching
        // note in `func_multi_dispatch_type_cacheable`.
        if pd.name.starts_with('&') && pd.type_constraint.is_some() {
            return true;
        }
        // An `is rw` candidate matches only a writable-lvalue
        // argument — a property of the call site, not of the arg's
        // type — so `m($var)` and `m("lit")` need different winners
        // under one type key (Text::IO::String's `new (Str $s! is
        // rw)` / `new (Str $s!)` pair).
        if pd.traits.iter().any(|t| t == "rw") {
            return true;
        }
        // So is whether the argument of `@a is item` is in a `Scalar`.
        if pd.prefers_item() {
            return true;
        }
        if let Some(tc) = &pd.type_constraint
            && self.type_constraint_is_value_dependent(tc)
        {
            return true;
        }
        false
    }

    /// [`Self::method_candidate_shape`] with a `where` clause of a `multi`
    /// candidate reported apart (`multi_where`) from
    /// every other value dependence (`value_dependent`): the former is what
    /// `where_plan_cache` replays (#22467).
    // Cost: O(m * c * p), m = MRO length, c = candidates per class, p = params.
    pub(crate) fn method_candidate_shape_split(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> CandidateShape {
        let mro = self.types.class_mro(class_name);
        let mut any_multi = false;
        let mut multi_where = false;
        let mut value_dependent = false;
        let mut multi_native = false;
        'outer: for cn in mro.iter() {
            // ADR-0019 F4a: `Registry::method_entries` (and thus the plain
            // `get_method_overloads`) has no row at all for a role that is
            // never `.new`-punned, so an un-punned role's own MRO slot always
            // came back empty here even though `class_mro` can list the role
            // by name directly (common in role-heavy diamond compositions).
            // Missing a role-only candidate can only make this cacheability
            // gate UNDER-report: a `where`/literal/rw/signature-shaped
            // candidate that lives only on the role would be invisible, so
            // `value_dependent` could wrongly stay `false` and the type-keyed
            // multi cache would then memoize a resolution that is not
            // actually type-deterministic. The role fallback closes that gap;
            // it cannot remove information the plain lookup already found, so
            // it can only push `any_multi`/`value_dependent` from false to
            // true, never the reverse. Winner selection itself
            // (`resolve_via_sequence_cache`) is untouched by this box's rule.
            let Some(overloads) = self
                .types
                .registry()
                .get_method_overloads_with_role_fallback(cn.as_str(), method_name)
            else {
                continue;
            };
            for def in &overloads {
                if def.is_multi {
                    any_multi = true;
                    multi_native |= crate::runtime::has_native_positional_param(&self.types, def);
                }
                for pd in def.param_defs.iter() {
                    if pd.where_constraint.is_some() || pd.literal_value.is_some() {
                        // Only a `where` clause of a multi candidate is
                        // checked lazily (`resolution_lazy_where`), through
                        // the hook that records it; a literal parameter is
                        // decided in the candidate's ordinary match.
                        if def.is_multi && pd.literal_value.is_none() {
                            multi_where = true;
                            continue;
                        }
                        value_dependent = true;
                        break 'outer;
                    }
                    if self.method_param_reads_value(pd) {
                        value_dependent = true;
                        break 'outer;
                    }
                }
            }
        }
        CandidateShape {
            any_multi,
            multi_where,
            value_dependent,
            multi_native,
        }
    }

    /// True when `target`'s intrinsic native type (or an ancestor in its MRO,
    /// e.g. `List` for `Array`) carries a user-declared/augmented method of this
    /// name. Guards the "lever A" pure-value native probes (`.sort`/`.map`/
    /// `.first`/the QuantHash/Map/Hash/IO/encode-decode coercions) in
    /// `try_compiled_method_or_interpret_inner` / `try_compiled_method_mut_or_interpret_sym`:
    /// those probes run for plain `Array`/`List`/`Hash`/`Str`/... values, not
    /// `Instance` receivers, so the `has_user_method` gate the Instance branch
    /// already applies earlier in the same functions never covers them. Without
    /// this guard a legal `augment class Array { method sort {...} }` (legal
    /// because `Array` itself does not declare `sort` — no redeclaration error,
    /// unlike `augment class Str { method uc {...} }`) was silently shadowed by
    /// the native fast path. See `t/augment-native-lever-a-methods.t`.
    ///
    /// Memoized on `(type name, method)` — the answer is a pure function of the
    /// registry shape, so it only changes when the registry generation does, and
    /// [`Self::refresh_method_caches_for_generation`] clears the memo alongside
    /// the other method caches. This gate sits on EVERY native method call, and
    /// uncached it re-walked the receiver's whole MRO (`Int` -> `Cool` -> `Any`
    /// -> `Mu`) asking `user_method_overloads` at each level, just to re-derive
    /// "no, nobody augmented `Int`".
    ///
    /// Prefer [`Self::native_lever_a_user_override_sym`] wherever the method
    /// name is already an interned `Symbol` (both compiled dispatch entries
    /// hold one): this `&str` form has to intern it to build the key, and the
    /// gate is hot enough that the intern showed up on its own — 10 calls per
    /// construction on `benchmarks/bench-ctor.raku` (issue #7568 round 7).
    pub(crate) fn native_lever_a_user_override(&mut self, target: &Value, method: &str) -> bool {
        self.native_lever_a_user_override_sym(target, crate::symbol::Symbol::intern(method))
    }

    /// An `augment`ed `multi` joins the built-in method's candidates and is
    /// ranked with them. A candidate that is only a capture or slurpies
    /// (`multi method map(|c)`) ranks after every candidate with a positional
    /// parameter, and a receiver whose MRO has a built-in one, so such an
    /// augmentation wins no call of its own (#12751). It stays reachable
    /// through the built-in's `nextsame` / `callsame`.
    ///
    /// Approximation: "the built-in has a positional candidate" is "the
    /// receiver's MRO has a built-in method of that name", because the row
    /// table has no signatures. The shapes only the built-in's own catch-all
    /// accepts (`map()` is ambiguous in Rakudo, `grep()` picks the user
    /// candidate) therefore answer the built-in's error.
    // Cost: O(m * c), m = MRO depth, c = candidates per level.
    pub(crate) fn user_override_outranked_by_builtin(
        &mut self,
        type_name: &str,
        method: &str,
    ) -> bool {
        self.user_candidates_all_outranked_by_builtin(type_name, method)
    }

    /// Resolve a method, consulting the sound multi-resolution cache for a
    /// type+arity-deterministic multi (avoids the per-call MRO/specificity walk).
    /// Non-multi / uncacheable / un-keyable calls resolve fresh (the non-multi
    /// caches live at the call sites). An AMBIGUOUS multi resolution is never
    /// cached — it must re-raise `X::Multi::Ambiguous` on every call (a cache hit
    /// would not set `dispatch_ambiguous`).
    pub(crate) fn resolve_method_cached(
        &mut self,
        cn: &str,
        method: &str,
        class_sym: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
        target: &Value,
    ) -> Result<
        Option<(
            crate::symbol::Symbol,
            std::sync::Arc<crate::runtime::MethodDef>,
        )>,
        RuntimeError,
    > {
        self.refresh_method_caches_for_generation();
        // A role type object answers the names rakudo keeps on `Mu` from
        // `Mu`, never from the role's own method (#18062).
        if matches!(target.view(), ValueView::Package(_))
            && crate::runtime::role_type_object_keeps_mu_method(method)
            && !self.types.registry().classes.contains_key(cn)
            && self.types.is_role(cn)
        {
            return Ok(None);
        }
        // Non-multi resolution depends only on (class, method) — not on arg
        // types/values — so it can be memoized. This mirrors the cache hierarchy
        // already used by the interpret path (`vm_call_method_compiled_interpret`);
        // without it the compiled-mut hot path re-ran the full MRO/specificity
        // walk in `resolve_method_with_owner_invocant` on *every* call to a plain
        // (non-multi) method. Both caches are invalidated together at every
        // registry/type/module mutation site (see `method_resolve_cache.clear()`
        // / `last_method_resolve = None`).

        // 1. Monomorphic inline cache: single-entry check before any HashMap.
        if let Some((cc, cm, co, ref cd)) = self.caches.last_method_resolve
            && cc == class_sym
            && cm == method_sym
            && !cd.is_multi
        {
            return Ok(Some((co, cd.clone())));
        }
        // 2. Non-multi HashMap cache. A cached `None` says the class has no
        // candidate of this name at all (step 4 records one only then), which
        // no argument list can change (#18282).
        if let Some(hit) = self
            .caches
            .method_resolve_cache
            .get(&(class_sym, method_sym))
            .cloned()
        {
            match hit {
                None => return Ok(None),
                Some((owner, ref def)) if !def.is_multi => {
                    self.caches.last_method_resolve =
                        Some((class_sym, method_sym, owner, def.clone()));
                    return Ok(hit);
                }
                Some(_) => {}
            }
        }
        // 3. Sound multi-method resolution cache (type+arity deterministic,
        // but for integer comparisons whose outcomes join the key).
        if let Some(mut arg_keys) = self.multi_arg_type_keys_with_named(args)
            && (self.multi_dispatch_type_cacheable(class_sym, method_sym, cn, method)
                || self.push_int_check_outcomes(class_sym, method_sym, args, &mut arg_keys))
        {
            // The INVOCANT's definedness is part of the dispatch too: an
            // invocant smiley (`multi method gist(Cook:U:)` /
            // `(Cook:D:)`) selects on exactly it, and `class_sym` is the same
            // for a type object and an instance. `multi_arg_type_keys` only
            // sees the argument list, so carry the receiver's bit here — the
            // arg keys are a `Vec`, so a leading marker is unambiguous.
            // Without it, `Cook.gist` and `Cook.new.gist` share one bucket and
            // the second is served the first's candidate
            // (`t/multi-method-invocant-definedness.t`).
            if !crate::runtime::types::value_is_concrete(target) {
                arg_keys.insert(0, key_syms::undefined_arg());
            }
            let mkey = (class_sym, method_sym, arg_keys);
            if let Some(hit) = self.caches.multi_resolve_cache.get(&mkey) {
                return Ok(hit.clone());
            }
            // ADR-0019 E3: resolve via the cached candidate sequence instead
            // of a live per-call MRO walk. See
            // adr0019-e2-e4-resolver-core (#7540) design decision 5.
            let resolved = self.resolve_via_sequence_cache(cn, method_sym, args, target)?;
            let resolved_arc = resolved.map(|(o, d)| (o, std::sync::Arc::new(d)));
            if !self.dispatch.dispatch_ambiguous {
                self.caches
                    .multi_resolve_cache
                    .insert(mkey, resolved_arc.clone());
            }
            return Ok(resolved_arc);
        }
        // 3b. A multi that is type-deterministic but for the `where` clauses
        // of its multi candidates: replay the recorded `where` walk (#22467).
        if self.multi_dispatch_where_plan_cacheable(class_sym, method_sym, cn, method)
            && let Some(mkey) = self.where_plan_key(class_sym, method_sym, args, target)
        {
            let resolved = self.resolve_via_where_plan(cn, method_sym, mkey, args, target)?;
            // Settled here, where the clauses ran: a caller that goes on to
            // the by-name dispatch would run them again (#23833).
            if resolved.is_none()
                && let Some(refusal) = self.refused_by_every_candidate(cn, method, args, target)
            {
                return Err(refusal);
            }
            return Ok(resolved);
        }
        // 4. Resolve fresh; cache the result when it is non-multi.
        // ADR-0019 E3: resolve via the cached candidate sequence instead of a
        // live per-call MRO walk. See
        // adr0019-e2-e4-resolver-core (#7540) design decision 5.
        let resolved = self.resolve_via_sequence_cache(cn, method_sym, args, target)?;
        let resolved_arc = resolved.map(|(o, d)| (o, std::sync::Arc::new(d)));
        // A miss is cached only when the class has no candidate of this name:
        // a multi set whose candidates merely did not bind THESE arguments may
        // still answer another call.
        let cacheable = match &resolved_arc {
            Some((_, def)) => !def.is_multi,
            None => self.caches.method_sequence_is_empty(cn, method_sym),
        };
        if cacheable {
            self.caches
                .method_resolve_cache
                .insert((class_sym, method_sym), resolved_arc.clone());
            if let Some((owner, ref def)) = resolved_arc {
                self.caches.last_method_resolve = Some((class_sym, method_sym, owner, def.clone()));
            }
        }
        Ok(resolved_arc)
    }

    /// The `where` plan key (`where_plan_cache`) of a call of `method_sym`
    /// on `target` with `args`: the receiver class, the method, the
    /// argument type keys and the receiver's definedness, as for
    /// `multi_resolve_cache`.
    // Cost: O(a), a = arguments.
    pub(crate) fn where_plan_key(
        &mut self,
        class_sym: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
        target: &Value,
    ) -> Option<crate::runtime::where_plan_cache::PlanKey> {
        let mut arg_keys = self.multi_arg_type_keys_with_named(args)?;
        if !crate::runtime::types::value_is_concrete(target) {
            arg_keys.insert(0, key_syms::undefined_arg());
        }
        Some((class_sym, method_sym, arg_keys))
    }

    /// [`Self::resolve_method_within_boundary`] for a `proto method`'s `{*}`
    /// redispatch, memoized like [`Self::resolve_method_cached`]: for a multi
    /// whose dispatch is a function of the argument types
    /// ([`Self::multi_dispatch_type_cacheable`]) the winner is cached under
    /// `(class, method, [boundary marker, boundary owner, receiver
    /// definedness bit, argument type keys])`, so the pairwise candidate
    /// ranking runs once per type tuple instead of on every call (#14868). An
    /// ambiguous resolution is never cached: it must re-raise on every call.
    // Cost: O(a) for a cache hit, a = arguments; a miss is one
    // `resolve_method_within_boundary`.
    pub(crate) fn resolve_proto_redispatch_cached(
        &mut self,
        class_name: &str,
        method: &str,
        args: &[Value],
        invocant: &Value,
        boundary_owner: crate::symbol::Symbol,
    ) -> Result<
        Option<(
            crate::symbol::Symbol,
            std::sync::Arc<crate::runtime::MethodDef>,
        )>,
        RuntimeError,
    > {
        self.refresh_method_caches_for_generation();
        let class_sym = crate::symbol::Symbol::intern(class_name);
        let method_sym = crate::symbol::Symbol::intern(method);
        if let Some(mut arg_keys) = self.multi_arg_type_keys_with_named(args)
            && (self.multi_dispatch_type_cacheable(class_sym, method_sym, class_name, method)
                || self.push_int_check_outcomes(class_sym, method_sym, args, &mut arg_keys))
        {
            arg_keys.insert(0, boundary_owner);
            if !crate::runtime::types::value_is_concrete(invocant) {
                arg_keys.insert(0, key_syms::undefined_arg());
            }
            arg_keys.insert(0, key_syms::proto_boundary());
            let mkey = (class_sym, method_sym, arg_keys);
            if let Some(hit) = self.caches.multi_resolve_cache.get(&mkey) {
                self.dispatch.dispatch_ambiguous = false;
                return Ok(hit.clone());
            }
            let resolved = self
                .resolve_method_within_boundary(
                    class_name,
                    method,
                    args,
                    Some(invocant),
                    Some(boundary_owner),
                )?
                .map(|(owner, def)| (owner, std::sync::Arc::new(def)));
            // The caller runs the cached `Arc` itself, so the def's lazily
            // filled memos (`MethodDefSyms`: interned names, binder shapes,
            // frame plan) are built once, not on a fresh clone per call.
            if !self.dispatch.dispatch_ambiguous {
                self.caches
                    .multi_resolve_cache
                    .insert(mkey, resolved.clone());
            }
            return Ok(resolved);
        }
        Ok(self
            .resolve_method_within_boundary(
                class_name,
                method,
                args,
                Some(invocant),
                Some(boundary_owner),
            )?
            .map(|(owner, def)| (owner, std::sync::Arc::new(def))))
    }

    /// Compile a resolved user method's body on demand when it lacks bytecode,
    /// then dispatch as bytecode instead of through the interpreter bridge.
    /// Almost all user methods are already compiled at class registration
    /// (`compile_class_methods`); the gap this closes is methods inserted after
    /// that pass without their own bytecode — notably `.^add_multi_method`
    /// (which hardcodes `compiled_code = None`) and any future such site.
    /// (`.^add_method` already carries the method literal's compiled code.)
    /// Populates `compiled_code` in the canonical registry (idempotent) and
    /// re-resolves so the returned def carries the bytecode. Returns `None`
    /// when the owner is not a user class/role (native receiver) or the body
    /// stays uncompilable, preserving the interpreter fallback. Ledger §1.
    pub(crate) fn populate_uncompiled_method(
        &mut self,
        cn: &str,
        owner_class: &str,
        method: &str,
        args: &[Value],
        target: &Value,
    ) -> Result<
        Option<(
            crate::symbol::Symbol,
            std::sync::Arc<crate::runtime::MethodDef>,
        )>,
        RuntimeError,
    > {
        // Both compile passes are no-ops if the name is absent from the
        // respective registry, so calling both safely covers class- and
        // role-owned methods. Neither re-enters user code (pure compilation),
        // so the registry re-entrancy discipline (②) is respected.
        self.compile_class_methods(owner_class);
        self.compile_role_methods(owner_class);
        let Some((owner, def)) = loan_env!(
            self,
            resolve_method_with_owner_invocant(cn, method, args, target)
        )?
        else {
            return Ok(None);
        };
        if def.compiled_code.is_some() {
            Ok(Some((owner, std::sync::Arc::new(def))))
        } else {
            Ok(None)
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(crate) fn dispatch_compiled_method(
        &mut self,
        class_sym: crate::symbol::Symbol,
        owner_class: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        method_def: &std::sync::Arc<crate::runtime::MethodDef>,
        cc: &std::sync::Arc<CompiledCode>,
        target: Value,
        args: Vec<Value>,
        can_skip_merge: Option<bool>,
        skip_constraint_recheck: bool,
    ) -> Result<Value, RuntimeError> {
        let cn: &str = class_sym.as_str();
        // A `Proxy` subclass instance (`class AP is Proxy { has $!x }`) is
        // `self` itself, while its attributes live in the cell the Proxy
        // carries: run the method against that cell (#14259).
        if let ValueView::Proxy {
            subclass: Some((_, attrs_cell)),
            ..
        } = target.view()
        {
            let attrs_cell = attrs_cell.clone();
            return self.dispatch_compiled_method_with_attrs_cell(
                class_sym,
                owner_class,
                method_sym,
                method_def,
                cc,
                target,
                &attrs_cell,
                args,
                skip_constraint_recheck,
            );
        }
        let target_id = match target.view() {
            ValueView::Instance { id, .. } => Some(id),
            _ => None,
        };
        let attrs_cell = match target.view() {
            ValueView::Instance { attributes, .. } => Some(attributes.clone()),
            _ => None,
        };
        // No whole-map `to_map()` snapshot here: the fast path reads attributes
        // through the live cell, and the slow path materializes its own map.
        let empty_fns = CompiledFns::default();
        // A `sub` declared inside this method's body compiles into
        // `method_def.compiled_fns`; without it, the nested routine's compiled
        // key can never resolve at call time (ADR-0019 C6e-3c).
        let fns_ref = method_def.compiled_fns.as_deref().unwrap_or(&empty_fns);
        let method_result = if let Some(csm) = can_skip_merge {
            // A `CallMethod` site may replay this call's plan from now on
            // (`vm_method_site_ic`).
            self.note_call_method_site_plan(owner_class, method_sym, method_def, &target, &args);
            // The real receiver, never its type object: a deferral candidate
            // constrained `(A:D:)` / `(Str:D:)` must see a DEFINED invocant.
            let invocant_for_dispatch = target.clone();
            let pushed_dispatch = loan_env!(
                self,
                push_method_dispatch_frame_sym(
                    class_sym,
                    method_sym,
                    &args,
                    invocant_for_dispatch,
                    Some((owner_class, method_def))
                )
            )?;
            let result = self.call_compiled_method_fast(
                cn,
                owner_class,
                method_sym,
                method_def,
                cc,
                args,
                target,
                fns_ref,
                MethodFastHints::unplanned(csm).trusting(skip_constraint_recheck),
            );
            if pushed_dispatch {
                self.dispatch.pop_method_dispatch();
            }
            self.dispatch.pop_method_samewith_context();
            result
        } else {
            // The real receiver, never its type object: a deferral candidate
            // constrained `(A:D:)` / `(Str:D:)` must see a DEFINED invocant.
            let invocant_for_dispatch = target.clone();
            let pushed_dispatch = loan_env!(
                self,
                push_method_dispatch_frame_sym(
                    class_sym,
                    method_sym,
                    &args,
                    invocant_for_dispatch,
                    Some((owner_class, method_def))
                )
            )?;
            let invocant = Some(target);
            let result = self.call_compiled_method(
                cn,
                owner_class,
                method_sym,
                method_def,
                cc,
                attrs_cell
                    .as_ref()
                    .map_or(CallAttrs::Empty, CallAttrs::Cell),
                args,
                invocant,
                fns_ref,
                skip_constraint_recheck,
            );
            if pushed_dispatch {
                self.dispatch.pop_method_dispatch();
            }
            self.dispatch.pop_method_samewith_context();
            result
        };
        let (result, reconciled) = method_result?;
        if let Some(id) = target_id {
            // Commit only a `:=`-adjusted snapshot: an unadjusted one equals the
            // cell and the whole-map write would race with concurrent cell-CAS
            // from another thread (lost updates).
            if let (Some(m), Some(cell)) = (&reconciled, &attrs_cell) {
                cell.commit_attrs(m.clone());
            }
            if result.is_proxy_value()
                && !self.in_lvalue_assignment
                && !Self::method_is_rw_capable(method_def)
                && matches!(result.view(), ValueView::Proxy { .. })
            {
                // Without a `:=` adjustment the returned map is absent —
                // re-snapshot the live cell for the proxy fetcher.
                let proxy_attrs = match (&reconciled, &attrs_cell) {
                    (Some(m), _) => m.clone(),
                    (None, Some(cell)) => cell.to_map(),
                    (None, None) => AttrMap::new(),
                };
                return loan_env!(self, proxy_fetch(&result, None, cn, &proxy_attrs, id));
            }
        }
        Ok(result)
    }

    /// Variant of [`Self::dispatch_compiled_method`] for callers whose bound
    /// `self`/invocant carries no attribute cell of its own — e.g. a role-mixin
    /// wrapper (`ValueView::Mixin`), whose real attribute storage lives on a
    /// DIFFERENT value (the mixin's `inner` instance) — but where `self` must
    /// still be the wrapper itself so a nested `self.foo` inside the method
    /// redispatches through the mixin's role overrides. `attrs_cell` supplies
    /// the actual attribute storage to read from and commit mutations back
    /// onto; `target` is the value bound as `self`.
    ///
    /// Always takes the slow (`call_compiled_method`) path, never the fast
    /// (`call_compiled_method_fast`) one: the fast path's live-cell
    /// optimization reads attributes directly off `self`'s own `ValueView`,
    /// which requires `self` to literally be `ValueView::Instance` — not true
    /// here by construction, so there is no live cell for it to find. This is
    /// an acceptable trade for a cold path (role-mixin class-method dispatch),
    /// matching ADR-0019 F6's box note that the general-call-dispatch family's
    /// mixin fallback "needs a new helper shape" rather than reusing
    /// `try_dispatch_compiled_method_direct`/`_as` as-is (those would silently
    /// derive an empty attribute map from the wrapper and drop mutations).
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn dispatch_compiled_method_with_attrs_cell(
        &mut self,
        class_sym: crate::symbol::Symbol,
        owner_class: crate::symbol::Symbol,
        method_sym: crate::symbol::Symbol,
        method_def: &std::sync::Arc<crate::runtime::MethodDef>,
        cc: &std::sync::Arc<CompiledCode>,
        target: Value,
        attrs_cell: &crate::gc::Gc<crate::value::InstanceAttrs>,
        args: Vec<Value>,
        skip_constraint_recheck: bool,
    ) -> Result<Value, RuntimeError> {
        let empty_fns = CompiledFns::default();
        let fns_ref = method_def.compiled_fns.as_deref().unwrap_or(&empty_fns);
        let pushed_dispatch = loan_env!(
            self,
            push_method_dispatch_frame_sym(
                class_sym,
                method_sym,
                &args,
                target.clone(),
                Some((owner_class, method_def))
            )
        )?;
        let invocant = Some(target);
        let result = self.call_compiled_method(
            class_sym.as_str(),
            owner_class,
            method_sym,
            method_def,
            cc,
            CallAttrs::Cell(attrs_cell),
            args,
            invocant,
            fns_ref,
            skip_constraint_recheck,
        );
        if pushed_dispatch {
            self.dispatch.pop_method_dispatch();
        }
        self.dispatch.pop_method_samewith_context();
        let (result, reconciled) = result?;
        // Same "only commit a `:=`-adjusted snapshot" reasoning as
        // `dispatch_compiled_method`: an unadjusted result equals the cell
        // already, so a whole-map write would race with concurrent cell-CAS.
        if let Some(m) = &reconciled {
            attrs_cell.commit_attrs(m.clone());
        }
        Ok(result)
    }

    /// Pre-compute and cache fast dispatch eligibility for a method.
    pub(crate) fn try_populate_fast_cache(
        &mut self,
        cache_key: (crate::symbol::Symbol, crate::symbol::Symbol),
        receiver_class: &str,
        owner_class: crate::symbol::Symbol,
        method_def: &std::sync::Arc<crate::runtime::MethodDef>,
        cc: &std::sync::Arc<CompiledCode>,
    ) {
        // A CStruct/CUnion keeps its fields in native memory, which C may
        // change between calls: every entry re-reads them into the cell
        // (`seed_cstruct_fields_for_method`), which the cached fast call
        // skips -- a method reading `$!field` saw the first call's value
        // (#20178). The plain-method lane excludes these classes too.
        if self.cstruct_class_name(receiver_class).is_some() {
            return;
        }
        // An `is rw` or explicit `is raw` parameter binds the argument's own
        // container, which only the full binder realizes (the shared-cell
        // lookup in `bind_function_args_values`); the fast path binds a copy,
        // so every cached call after the first dropped the callee's writes
        // (#13207: `self!coercer.coerce($a)` relaying an `is raw` `$a`). The
        // implicit-raw sigilless form is excluded below for the same reason.
        let has_rw_params = method_def
            .param_defs
            .iter()
            .any(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"));
        if has_rw_params {
            return;
        }
        // `::T $:` binds `T` as `::T $x` does (below).
        let has_invocant_constraint = method_def.param_defs.iter().any(|pd| {
            pd.is_invocant && (pd.type_constraint.is_some() || pd.captured_type_name().is_some())
        });
        let has_complex_params = method_def.param_defs.iter().any(|pd| {
            if pd.is_invocant {
                return false;
            }
            if pd.slurpy && pd.name == "%_" {
                return false;
            }
            // An attributive parameter (`$!x`/`@!a`) binds straight to an
            // attribute, i.e. it mutates `self` — so it is not read-only and
            // must take the full path (which mirrors it into the shared
            // cell and writes it back; see the matching gate in
            // `call_compiled_method`, vm_method_dispatch.rs). Caching this
            // method as fast-dispatchable would make every call after the
            // first silently drop the attribute write.
            if Self::attr_twigil_base(&pd.name).is_some() {
                return true;
            }
            pd.slurpy
                || pd.double_slurpy
                // `+@x` collects its arguments; the fast binder would bind the
                // one argument itself.
                || pd.onearg
                || pd.named
                || pd.where_constraint.is_some()
                || pd.literal_value.is_some()
                || pd.sub_signature.is_some()
                || pd.outer_sub_signature.is_some()
                || pd.code_signature.is_some()
                // `::T $x` also binds `T`, which only the full binder does:
                // every cached call after the first answered no type for it.
                || pd.captured_type_name().is_some()
                // A sigilless raw-capture parameter (`\x`) binds the
                // ARGUMENT'S OWN CONTAINER, not a copy -- the callee sees
                // (and can rebind into, e.g. `$!attr := x`) the caller's
                // live container. Confirmed by direct repro (#8880 PR
                // follow-up): a constructor `method new (\v) { self.bless
                // !SET-SELF: v }` with `method !SET-SELF (\v) { $!x := v;
                // self }`, called repeatedly on a bareword/type-object
                // receiver (always `CallMethodMut`), loses the alias from
                // the second (cached) call onward -- the built instance's
                // `$!x` stops tracking the caller's variable. Whatever in
                // `call_compiled_method_fast`'s param binding drops this is
                // unfixed; exclude the shape from the fast cache instead of
                // trying to make the fast path handle it.
                || pd.sigilless
                || pd
                    .type_constraint
                    .as_ref()
                    .is_some_and(|tc| tc.contains('('))
                // A typed `@`/`%` parameter (`Argument @arg`) checks its
                // argument's element type, which only the full binder does:
                // the fast binder checked the whole Array against `Argument`
                // and every cached call after the first died (Getopt::Kinoko).
                || (pd.type_constraint.is_some() && pd.name.starts_with(['@', '%']))
        });
        let has_role_bindings = method_def.role_param_bindings.is_some()
            || self
                .types
                .class_role_param_bindings(owner_class.as_str())
                .is_some()
            || self
                .types
                .class_role_param_bindings(receiver_class)
                .is_some();
        if has_invocant_constraint || has_complex_params || has_role_bindings {
            return;
        }
        let positional_count = method_def
            .param_defs
            .iter()
            .filter(|pd| !pd.is_invocant && !pd.slurpy && !pd.double_slurpy && !pd.named)
            .count();
        let required_positional_count = method_def
            .param_defs
            .iter()
            .filter(|pd| {
                !pd.is_invocant
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && !pd.named
                    && !pd.optional_marker
                    && pd.default.is_none()
            })
            .count();
        // Also gate on `cc.has_calls`: a body that invokes a CLOSURE
        // (`$f()` — `CallOnValue`/`CallOnCodeVar`) or a CallDefined can
        // write a dynamic var / captured-outer lexical / global into this frame's
        // env (those call ops are NOT in `has_env_writes`). Skipping the merge would
        // drop that write — e.g. `method go { my $f = { $*x = 1 }; $f() }`. #3658.
        let can_skip_merge = !cc.has_env_writes && !cc.has_calls;
        let has_defaults = method_def
            .param_defs
            .iter()
            .any(|pd| !pd.is_invocant && pd.default.is_some());
        self.caches.fast_method_cache.insert(
            cache_key,
            super::FastMethodCacheEntry {
                owner_class,
                method_def: method_def.clone(),
                compiled_code: cc.clone(),
                can_skip_merge,
                positional_count,
                required_positional_count,
                has_defaults,
            },
        );
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// [`crate::runtime::Interpreter::native_lever_a_user_override`] for a caller that already holds
    /// the method name interned.
    ///
    /// The memo's *type* half is keyed by the ADDRESS of the type name rather
    /// than by an interned `Symbol` for it. [`value_type_name`] returns a
    /// `&'static str` — a string literal, or `RakuAstClass::printed_name`'s —
    /// so the same address always denotes the same text, which is all a cache
    /// key has to guarantee. (The converse does not hold: two equal `&'static
    /// str`s could in principle live at different addresses and take two
    /// entries. Both entries then answer identically, so that costs a slot, not
    /// correctness.) Keying this way is what lets the gate run with no
    /// interning at all: a `Symbol::intern` is a thread-local round trip plus a
    /// string hash and a `memcmp`, and this ran twice per call.
    ///
    /// [`value_type_name`]: crate::runtime::utils::value_type_name
    /// True while a deferral out of an augmentation of `target`'s type runs
    /// the builtin `method_sym` on this very receiver (`native_base_bypass`,
    /// #10198): every "did user code augment this?" gate must answer no.
    pub(crate) fn native_base_bypass_hit(
        &self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
    ) -> bool {
        self.native_base_bypass.is_some_and(|(ty, sym, bits)| {
            sym == method_sym
                && bits == target.nanbox_bits()
                && ty == crate::runtime::utils::value_type_name(target).as_ptr() as usize
        })
    }
}

#[cfg(test)]
mod multi_arg_type_keys_tests {
    use super::*;

    fn interp() -> Interpreter {
        Interpreter::new()
    }

    #[test]
    fn distinct_type_object_args_key_distinctly() {
        // Regression for todo/tickets/multi-arg-type-keys-package-collision.md:
        // every bare type-object argument used to fall through to the generic
        // `value_type_name` arm, which reports the literal string "Package"
        // for ALL type objects regardless of which type they name. That
        // collapsed e.g. `f(Int)` and `f(Str)` to the same multi-dispatch
        // cache key.
        let mut i = interp();
        let int_key = i
            .multi_arg_type_keys(&[Value::package(crate::sym!("Int"))])
            .unwrap();
        let str_key = i
            .multi_arg_type_keys(&[Value::package(crate::sym!("Str"))])
            .unwrap();
        assert_ne!(int_key, str_key);
        assert_eq!(int_key[0].as_str(), "Int");
        assert_eq!(str_key[0].as_str(), "Str");
    }
}
