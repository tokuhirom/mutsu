use super::*;
use crate::symbol::Symbol;

impl Interpreter {






    /// A declared subclass inherits the positional constructor of ObjAt or
    /// ValueObjAt, unless it supplies its own `new`.
    // Cost: O(m + a), m = MRO entries, a = arguments.
    pub(crate) fn try_native_objat_subclass_construct(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let name = class_name.resolve();
        if !self.types.user_declared_classes.contains(&name)
            || self.has_user_method(&name, "new")
            || !self
                .types.class_mro(&name)
                .iter()
                .any(|parent| crate::sym_in!(*parent, "ObjAt" | "ValueObjAt"))
        {
            return None;
        }
        Some(build_native_objat_value(class_name, args).inspect(|value| {
            if let ValueView::Instance { attributes, .. } = value.view() {
                attributes.insert(crate::value::OBJAT_SUBCLASS_MARKER, Value::TRUE);
            }
        }))
    }

    /// VM-native construction for `Failure.new($exception?)` — pure data assembly
    /// reading only VM-owned state: the explicit exception argument (or `$!` from
    /// env when omitted, or the `X::AdHoc("Failed")` default), wrapped into an
    /// `X::AdHoc` if it is not already an `Exception`/`X::`/`CX::` (checked via the
    /// MRO read `mro_readonly`). No FS / process / user code. The interpreter's
    /// `dispatch_new_and_constructors` arm calls the same helper, so the native
    /// path is byte-identical (the VM and interpreter are one struct, so `self.env`
    /// — and thus `$!` — is identical at the call site).
    /// `Seq.new(|args)`: its one candidate with an argument takes a defined
    /// `Iterator`, and `*%_` the named arguments.
    // Cost: O(a), a = arguments, plus one type check.
    pub(crate) fn native_seq_new(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let positional: Vec<Value> = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .cloned()
            .collect();
        // A class of the program may iterate by duck typing.
        let iterates = match positional.as_slice() {
            [] => true,
            [iterator] => match iterator.deref_container().view() {
                ValueView::Instance { .. } | ValueView::Mixin(..) => true,
                ValueView::Package(_) | ValueView::Nil => false,
                _ => self.type_matches_value("Iterator", iterator),
            },
            _ => false,
        };
        if !iterates {
            let seq = Value::package(crate::sym!("Seq"));
            return Err(super::methods_signature_errors::builtin_method_no_match(
                &seq, "new", args,
            ));
        }
        Ok(self.try_native_seq_construct(&positional))
    }

    /// VM-native construction for `Seq.new($iterator?)`. Construction reads and
    /// writes only VM-owned state: a `PredictiveIterator` argument is stashed in
    /// the `predictive_seq_iters` carrier table, any other iterator
    /// (built-in or user-defined `does Iterator`) is registered as a deferred
    /// (lazy) iterator keyed off the new Seq's own Arc — pulled only when the Seq
    /// is consumed — and the no-arg form yields a pre-consumed Seq. No FS / process / user
    /// code — pulling from the iterator happens later, on consumption. The
    /// interpreter's `dispatch_new` arm delegates here, so the native VM fast
    /// path is byte-identical (one struct, one `self`).
    pub(crate) fn try_native_seq_construct(&mut self, args: &[Value]) -> Value {
        // Seq.new(iterator)
        if let Some(iterator) = args.first() {
            if matches!(iterator.view(), ValueView::Instance { .. })
                && self.type_matches_value("PredictiveIterator", iterator)
            {
                // Deferred like any other iterator — the stash below only
                // adds the `count-only` shortcut. It used to be an EMPTY
                // eager Seq, which made a `does PredictiveIterator` class
                // unusable as a Seq's source: `Seq.new(It.new(3)).list` was
                // `()` where `does Iterator` gave the three elements, and
                // `String::Utils`'s `ngram` (whose NGrams iterator does the
                // predictive role) returned nothing at all.
                let seq = Value::seq_deferred(crate::value::SeqSource::Iterator(iterator.clone()));
                if let ValueView::Seq(items) = seq.view() {
                    // Store off the scoped env so the association
                    // survives sub/block returns (see field docs).
                    self.types.record_predictive_seq_iter(&items, iterator.clone());
                }
                return seq;
            }
            // Every iterator — mutsu's built-in `Iterator` included — is pulled
            // on demand from its CURRENT cursor. Copying a built-in iterator's
            // whole `items` array here replayed the elements an earlier
            // `pull-one`/`skip-one` had already consumed (#10845), and decoupled
            // the Seq from the iterator it was given.
            //
            // Store the iterator without pulling eagerly. Raku's
            // Seq.new(iterator) creates a lazy Seq; pulling happens only
            // when the Seq is actually consumed/iterated (ADR-0034).
            let body = crate::value::SeqBody::deferred(crate::value::SeqSource::Iterator(
                iterator.clone(),
            ));
            // A Seq's `is-lazy` is its iterator's, so `say` renders an
            // infinite one as `(...)` instead of pulling forever.
            if matches!(iterator.view(), ValueView::Instance { class_name, attributes, .. }
                if class_name == crate::sym!("Iterator") && attributes.contains_key("is_lazy"))
            {
                body.mark_lazy();
            }
            return Value::seq_body(body);
        }
        // Seq.new() with no args creates a pre-consumed Seq.
        // This matches Raku: Seq.new() has no iterator, so it's
        // immediately consumed. This is what .raku returns for
        // consumed Seqs ("Seq.new()") so the EVAL roundtrip works.
        Value::seq_deferred(crate::value::SeqSource::Taken)
    }

    /// `Failure.new` with two or more payloads takes rakudo's
    /// `|cap (*@msg)` candidate: the exception is
    /// `X::AdHoc.from-slurpy(|cap)`, whose message concatenates every
    /// payload (#18984).
    // Cost: O(n), n = total length of the payloads' stringifications.
    pub(crate) fn build_native_failure_value(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // The message is made of the positional arguments; a named one is for
        // an attribute of a subclass, or for nothing.
        let positional: Vec<Value> = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            // An attribute may arrive as its container (`Failure.new($!fault)`).
            .map(Value::deref_container)
            .collect();
        let args = positional.as_slice();
        if args.len() >= 2 {
            let exception = self.dispatch_adhoc_from_slurpy(args)?;
            return Ok(self.failure_wrapping(exception, Self::build_backtrace_value_of_caller));
        }
        let default_exception = || {
            let mut attrs = HashMap::new();
            // `Failure.new` with no explicit exception defaults to X::AdHoc in
            // Raku, not the abstract base Exception.
            attrs.insert("message".to_string(), Value::str("Failed".to_string()));
            Value::make_instance(crate::sym!("X::AdHoc"), attrs)
        };
        let raw_exception = args
            .first()
            .cloned()
            .filter(|v| !v.is_nil())
            .or_else(|| self.env.get("!").map(Value::deref_container).filter(|v| !v.is_nil()))
            .unwrap_or_else(default_exception);
        // Wrap non-Exception values in X::AdHoc (Raku behavior).
        let wrap_adhoc = |raw: Value| {
            let mut attrs = HashMap::new();
            // An object payload's message is its `Str`, computed when read
            // (#19083); a value's is its text.
            if !matches!(raw.view(), ValueView::Instance { .. } | ValueView::Package(_)) {
                attrs.insert("message".to_string(), Value::str(raw.to_string_value()));
            }
            attrs.insert("payload".to_string(), raw.clone());
            Value::make_instance(crate::sym!("X::AdHoc"), attrs)
        };
        let is_exception = if let ValueView::Instance { class_name, .. } = raw_exception.view() {
            let cn = class_name.resolve();
            !raw_exception.is_match_instance()
                && (raw_exception.instance_is_exception_by_name()
                    || self
                        .types.mro_readonly(&cn)
                        .iter()
                        .any(|p| p == "Exception" || p.starts_with("X::") || p.starts_with("CX::")))
        } else {
            false
        };
        let exception = if is_exception {
            raw_exception
        } else {
            wrap_adhoc(raw_exception)
        };
        Ok(self.failure_wrapping(exception, Self::build_backtrace_value_of_caller))
    }

    /// An unhandled `Failure` carrying `exception`. An exception that was
    /// never thrown has no backtrace, so the Failure records where it was
    /// created, as rakudo's `Failure.new` does (#18987).
    // Cost: O(s), s = routine-stack depth, for an unthrown exception; else O(1).
    pub(crate) fn failure_wrapping(
        &self,
        exception: Value,
        created_at: impl FnOnce(&Self) -> Value,
    ) -> Value {
        let mut attrs = HashMap::new();
        let thrown = matches!(exception.view(), ValueView::Instance { attributes, .. }
            if attributes.as_map().contains_key(crate::sym!("backtrace")));
        if !thrown {
            attrs.insert(
                Self::FAILURE_ORIGIN_BACKTRACE_ATTR.to_string(),
                created_at(self),
            );
        }
        attrs.insert("exception".to_string(), exception);
        attrs.insert("handled".to_string(), Value::FALSE);
        Value::make_instance(crate::sym!("Failure"), attrs)
    }
}

pub(crate) fn build_native_strdistance_value(args: &[Value]) -> Value {
    let mut before = String::new();
    let mut after = String::new();
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view() {
            match key.as_str() {
                "before" => before = value.to_string_value(),
                "after" => after = value.to_string_value(),
                _ => {}
            }
        }
    }
    let mut attrs = HashMap::new();
    attrs.insert("before".to_string(), Value::str(before));
    attrs.insert("after".to_string(), Value::str(after));
    Value::make_instance(crate::sym!("StrDistance"), attrs)
}

/// VM-native construction for `FakeScheduler.new` — pure data: a fresh
/// process-global scheduler id seeded at virtual time 0.0. `next_fake_scheduler_id`
/// / `fake_scheduler_init` only touch a process-global table (no env / registry /
/// user code), so the VM builds it directly, byte-identical to the interpreter.
pub(crate) fn build_native_fakescheduler_value() -> Value {
    let sched_id = super::native_methods::next_fake_scheduler_id();
    super::native_methods::fake_scheduler_init(sched_id, 0.0);
    let mut attrs = HashMap::new();
    attrs.insert("scheduler_id".to_string(), Value::int(sched_id as i64));
    Value::make_instance(crate::sym!("FakeScheduler"), attrs)
}

/// VM-native construction for `Proxy.new(:FETCH(...), :STORE(...))` — pure data
/// assembly that wraps the (already-evaluated) FETCH/STORE callables.
pub(crate) fn build_native_proxy_value(args: &[Value]) -> Value {
    let mut fetcher = Value::NIL;
    let mut storer = Value::NIL;
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view() {
            match key.as_str() {
                "FETCH" => fetcher = value.deref_container(),
                "STORE" => storer = value.deref_container(),
                _ => {}
            }
        }
    }
    Value::proxy_parts(fetcher, storer, None, false)
}

/// VM-native construction for `Match.new(:orig, :from, :pos|:to, :list, :hash)` —
/// pure data assembly: the matched substring is sliced out of `orig[from..to]`
/// and the positional/named captures stored as instance attributes.
pub(crate) fn build_native_match_value(args: &[Value]) -> Value {
    let mut orig = String::new();
    let mut from: i64 = 0;
    let mut to: Option<i64> = None;
    let mut list = Value::array(Vec::new());
    let mut hash = Value::hash(ValueMap::default());
    let mut pos = None;
    let mut made = None;
    for arg in args {
        if let ValueView::Pair(key, value) = arg.view() {
            match key.as_str() {
                "orig" => orig = value.to_string_value(),
                "from" => from = to_int(value),
                "pos" => pos = Some(to_int(value)),
                "to" => to = Some(to_int(value)),
                "made" => made = Some(value.clone()),
                "list" => list = value.clone(),
                "hash" => hash = value.clone(),
                _ => {}
            }
        }
    }
    let to = to.or(pos).unwrap_or(0);
    // Compute matched string from orig[from..to]
    let matched: String = orig
        .chars()
        .skip(usize::try_from(from).unwrap_or(0))
        .take(usize::try_from(to - from).unwrap_or(0))
        .collect();
    let mut attrs = HashMap::new();
    attrs.insert("str".to_string(), Value::str(matched));
    attrs.insert("from".to_string(), Value::int(from));
    attrs.insert("to".to_string(), Value::int(to));
    attrs.insert("orig".to_string(), Value::str(orig));
    if let Some(pos) = pos {
        attrs.insert("pos".to_string(), Value::int(pos));
        // A cursor that failed to match.
        if pos < 0 {
            attrs.insert("__failed_match__".to_string(), Value::TRUE);
        }
    }
    if let Some(made) = made {
        attrs.insert("ast".to_string(), made);
    }
    // Convert list to positional captures
    if let ValueView::Array(items, ..) = list.view() {
        attrs.insert("list".to_string(), Value::array(items.to_vec()));
    } else {
        attrs.insert("list".to_string(), Value::array(Vec::new()));
    }
    // Convert hash (Map) to named captures
    if let ValueView::Hash(map) = hash.view() {
        // The named-capture store is internal (`.hash` always presents it
        // as a `Map`), so the argument's own container type (`:hash(Map.new(
        // ...))` from a `.raku` round trip) must not ride along: a parsed
        // Match's store is a plain hash, and `eqv` compares the two.
        let mut data = map.as_ref().clone();
        data.value_type = None;
        data.declared_type = None;
        attrs.insert("named".to_string(), Value::hash_bare_values(data));
    } else {
        attrs.insert(
            "named".to_string(),
            Value::hash_bare_values(ValueMap::default()),
        );
    }
    Value::make_instance(crate::sym!("Match"), attrs)
}

/// VM-native construction for an allomorph type (`IntStr`/`NumStr`/`RatStr`/
/// `ComplexStr`) — `.new(numeric, string)` is pure data assembly: the inner
/// numeric value (unwrapped from an allomorphic `Mixin` argument) is mixed
/// with a `Str` override carrying the string form. No env / registry / user
/// code. The interpreter's `dispatch_new_and_constructors` arm calls the same
/// helper, so the native path is byte-identical.
pub(crate) fn build_native_allomorph_value(
    type_name: &str,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    if args.len() < 2 {
        return Err(RuntimeError::new(format!(
            "{}.new requires two arguments (numeric, string)",
            type_name
        )));
    }
    // Unwrap allomorphic (Mixin) arguments to get the inner numeric value.
    // An `is raw` argument arrives as its container; the allomorph holds
    // the value.
    let first = args[0].deref_container();
    let numeric = match first.view() {
        ValueView::Mixin(inner, _) => (**inner).clone(),
        _ => first.clone(),
    };
    let string = args[1].deref_container().to_string_value();
    let mut mixins = ValueMap::default();
    mixins.insert("Str".to_string(), Value::str(string));
    Ok(Value::mixin(numeric, mixins))
}

/// VM-native construction for `ObjAt`/`ValueObjAt` — `.new(which)` is pure
/// data assembly: the first positional argument's stringification is stored
/// as the `WHICH` attribute. A missing positional is the same arity error the
/// interpreter raises. Shared with the interpreter's
/// `dispatch_new_and_constructors` arm so the native path is byte-identical.
pub(crate) fn build_native_objat_value(
    class_name: Symbol,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let positional = args
        .iter()
        .find(|a| !matches!(a.view(), ValueView::Pair(_, _) | ValueView::ValuePair(_, _)));
    match positional {
        Some(val) => {
            let mut attrs = HashMap::new();
            attrs.insert("WHICH".to_string(), Value::str(val.to_string_value()));
            Ok(Value::make_instance(class_name, attrs))
        }
        None => Err(RuntimeError::new(
            "Too few positionals passed; expected 2 arguments but got 1".to_string(),
        )),
    }
}
