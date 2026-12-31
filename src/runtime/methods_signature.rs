use crate::value::HostValueExt;
use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// The refusal of a hash made of the one object `value`, which is shown as
    /// its own `.raku`.
    // Cost: one `.raku` of `value`.
    pub(crate) fn odd_object_error(&mut self, value: &Value) -> RuntimeError {
        match self.call_method_with_values(value.clone(), "raku", Vec::new()) {
            Ok(shown) if matches!(value.view(), ValueView::Instance { .. }) => {
                crate::builtins::map_hash_coerce::odd_number_error_showing(1, &shown.to_string_value())
            }
            _ => crate::builtins::map_hash_coerce::odd_number_error(1, Some(value)),
        }
    }

    /// The hash one eigenstate of a junction makes when it is stored in one.
    // Cost: O(n), n = items of the eigenstate.
    fn junction_eigenstate_hash(&mut self, eigenstate: Value) -> Result<Value, RuntimeError> {
        match crate::builtins::map_hash_coerce::hash_coercion_odd_error(&eigenstate) {
            Some(odd) => Err(odd),
            None => self.coerce_object_to_hash(eigenstate),
        }
    }

    /// Coerce a value bound to a `%`-sigil target (variable or attribute) to a
    /// Hash, list-contextualizing a non-Hash object the way Raku's `Hash.STORE`
    /// does. An object with a custom `.iterator`/`.list` (e.g. delegated via
    /// `handles <iterator list>`) contributes its pairs, so `my %h = $obj` /
    /// `has %.x` bound to such an object materializes those pairs into the hash
    /// instead of degrading to a single stringified key.
    ///
    /// A plain object without a custom list interface has `.list` == `(self,)`,
    /// one key without a value, which is refused. `Match` keeps its dedicated `%(...)` handling
    /// in `coerce_to_hash`.
    pub(crate) fn coerce_object_to_hash(&mut self, value: Value) -> Result<Value, RuntimeError> {
        let value = value.into_descalarized();
        // `%hash = map { ... }, @items` is eager in Raku, even when the map
        // itself is represented by a deferred Seq.  The ordinary assignment
        // path reifies this before coercion; state-variable initialization
        // reaches this helper directly, so do the same here or the empty
        // deferred seed is stored in the hash.
        let _ = self.reify_map_grep_seq(&value);
        match value.view() {
            // A role mixed into a value does not change what it holds: the
            // wrapped hash gives its entries, a list its items, and a plain
            // value or an allomorph (`<8>`) is one key without a value.
            ValueView::Mixin(inner, _) => {
                return match inner.view() {
                    ValueView::Hash(_) => {
                        Ok(crate::runtime::utils::coerce_to_hash(inner.as_ref().clone()))
                    }
                    ValueView::Array(..)
                    | ValueView::Seq(_)
                    | ValueView::Slip(_)
                    | ValueView::LazyList(_)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
                    | ValueView::Set(..)
                    | ValueView::Bag(..)
                    | ValueView::Mix(..)
                    | ValueView::Instance { .. } => self.coerce_object_to_hash(inner.as_ref().clone()),
                    _ => Err(self.odd_object_error(&value)),
                };
            }
            // Each eigenstate is stored in turn, so the last one stays.
            ValueView::Junction { values, .. } => {
                let mut stored = Value::hash(crate::value::ValueMap::default());
                for eigenstate in values.iter() {
                    stored = self.junction_eigenstate_hash(eigenstate.clone())?;
                }
                return Ok(stored);
            }
            ValueView::Whatever | ValueView::HyperWhatever => {
                return Err(self.odd_object_error(&value));
            }
            _ => {}
        }
        // A user class that is `Iterable` through its own `iterator`
        // contributes what that iterator yields, a `list` of its own or not:
        // Rakudo's `STORE` pulls from `iterator`, and `Any.list` would answer
        // `(self,)`, so the object would become one bogus key. A lazy
        // iterator is left alone (draining it would not terminate).
        // The user `iterator` is reached through
        // `try_compiled_method_or_interpret`, the compiled-method route.
        if let ValueView::Instance { class_name, .. } = value.view()
            && !value.is_match_instance()
        {
            let cn = class_name.resolve();
            if self.has_user_method(&cn, "iterator")
                && let Ok(iterator) =
                    self.try_compiled_method_or_interpret(value.clone(), "iterator", Vec::new())
                && matches!(self.is_lazy_user_iterator(&iterator), Ok(false))
                && let Ok((items, _)) = self.drive_iterator_value_items(iterator)
            {
                return hash_of_items(Value::real_array(
                    items.into_iter().map(Self::containerize_pair_item).collect(),
                ));
            }
        }
        if let ValueView::Instance { .. } = value.view()
            && !value.is_match_instance()
        {
            return match self.call_method_with_values(value.clone(), "list", Vec::new()) {
                // Its list is the object itself: a key without a value.
                Ok(listed)
                    if matches!(listed.view(), ValueView::Array(items, ..)
                        if items.len() == 1
                            && matches!(items[0].deref_container().view(), ValueView::Instance { .. })) =>
                {
                    Err(self.odd_object_error(&value))
                }
                Ok(listed) => hash_of_items(listed),
                Err(error) if crate::runtime::types::is_failure_value(&value) => Err(error),
                Err(_) => Err(self.odd_object_error(&value)),
            };
        }
        // A lazy sequence (e.g. `%h = gather { take ... }` or `%h = ....map(...)`)
        // must be reified before it can be split into key/value pairs. Without
        // forcing, `coerce_to_hash` falls to its `_` arm and stringifies the whole
        // unreified LazyList into a single bogus key. Force it into an eager Seq
        // first, matching Raku (assignment to a `%` container is eager).
        if let ValueView::LazyList(ll) = value.view()
            && let Ok(items) = self.force_lazy_list(&ll)
        {
            return hash_of_items(Value::seq(items));
        }
        if matches!(
            value.view(),
            ValueView::Package(_)
                | ValueView::Version { .. }
                | ValueView::Promise(_)
                | ValueView::Channel(_)
                | ValueView::Complex(..)
                | ValueView::Enum { .. }
        ) || crate::builtins::map_hash_coerce::is_code_or_regex(&value)
        {
            return Err(self.odd_object_error(&value));
        }
        hash_of_items(value)
    }
}

/// The hash the items of `items` make; refused when the last key has no value.
// Cost: O(n), n = items.
fn hash_of_items(items: Value) -> Result<Value, RuntimeError> {
    let odd = match items.view() {
        // Read where the hash is built.
        ValueView::Seq(seq) if seq.has_deferred_source() => None,
        _ => crate::builtins::map_hash_coerce::hash_coercion_odd_error(&items),
    };
    match odd {
        Some(odd) => Err(odd),
        None => Ok(crate::runtime::utils::coerce_to_hash(items)),
    }
}

/// [`coerce_attr_value_by_sigil`] for a
/// value **supplied by the caller** (`C.new(x => @src)`, `self.bless(|%args)`).
///
/// An `@`/`%` attribute IS a container and the object owns it: Raku assigns
/// the supplied list's elements INTO the attribute's own container, so a
/// later mutation through the attribute (`$o.x.push(9)`, `$o.x = (…)`,
/// `$o.h<k> = …`) can never reach the caller's `@src`. Sharing the supplied
/// `Gc` made every one of those write straight through to it.
///
/// Only the *provided-argument* sites use this; a default expression
/// (`has @.x = 1,2`) is re-evaluated per instance and is already the
/// object's own container.
pub(crate) fn coerce_provided_attr_value_by_sigil(val: Value, sigil: char) -> Value {
    // The assignment iterates a Seq, which consumes it (an itemized one is an
    // element of an `@` attribute, and a `%` attribute iterates that too). Its
    // elements were pulled when the arguments were passed.
    if val.is_seq_value()
        && let ValueView::Seq(body) = val.view()
        && match body.view() {
            crate::value::SeqView::Seq => matches!(sigil, '@' | '%'),
            crate::value::SeqView::ItemSeq => sigil == '%',
            _ => false,
        }
    {
        body.consume_pulled();
    }
    let coerced = coerce_attr_value_by_sigil(val, sigil);
    if matches!(sigil, '@' | '%')
        && let Some(owned) = coerced.detached_container_copy()
    {
        owned.note_vivified();
        return owned;
    }
    coerced
}

/// An `Array[Str]` stored into an `@` attribute is copied into the
/// attribute's own container: the source's element-type tag does not
/// travel with it (`has @.c` holds a plain `Array`). A typed attribute
/// re-tags the container afterwards (`finalize_typed_container_attr`).
fn strip_array_type_meta(val: Value) -> Value {
    // A shaped array was built for the attribute (`shaped_attr_value`).
    if let ValueView::Array(arc, kind) = val.view()
        && !kind.is_shaped()
        && (arc.value_type.is_some() || arc.key_type.is_some() || arc.declared_type.is_some())
    {
        let mut data = (**arc).clone();
        data.value_type = None;
        data.key_type = None;
        data.declared_type = None;
        return Value::array_with_kind(crate::gc::Gc::new(data), kind);
    }
    val
}

/// Coerce a value based on attribute sigil: @ → Array, % → Hash
pub(crate) fn coerce_attr_value_by_sigil(val: Value, sigil: char) -> Value {
    match sigil {
        // Raku assigns to an `@`-sigil attribute exactly the way `my @a = …`
        // assigns, so this arm asks the ONE list-assignment rule
        // (`coerce_to_array`) rather than re-deriving a partial copy of it:
        // `Positional`/iterable values flatten, a `Hash` flattens to its
        // pairs, `Nil` becomes `[Any]`, and a plain scalar or type object
        // becomes a one-element `Array`. The hand-written arms this replaces
        // covered `Array`/`Range`/`Seq` but fell through with `val.clone()`
        // for everything else, so `C.new(a => 5)` stored a bare `Int` in an
        // `@` attribute and `has @.w = 1..3` (whose parse-time wrap this
        // change also drops) stored the Range as one element.
        // `has @.a = lazy 1..4`: an Array that takes its elements as they are read.
        '@' if let Some(array) = crate::runtime::utils::stored_lazy_array(&val) => array,
        '@' => match val.view() {
            // A genuinely deferred `Seq` (`Seq.new($iterator)`,
            // `IO::Handle.lines`, `(1..Inf).map(…)`) passes through
            // unmaterialized: this function has no `&mut Interpreter` to
            // force one with, and an infinite source must not be reified
            // here. The first read still consumes it correctly; only a
            // repeat read stays wrong, exactly as before.
            ValueView::Seq(items) if items.has_deferred_source() => val.clone(),
            _ => strip_array_type_meta(crate::runtime::utils::coerce_to_array(val)),
        },
        '%' => match val.view() {
            // A `$`-held hash (`${...}`, or `$h` from `my $h = {...}`)
            // handed to a `%` attribute is bound like a `%`-sigil
            // parameter: peel the item holder, then store the Hash itself
            // (rakudo: `C.new(pm => ${a=>1}).pm.raku` is `{:a(1)}`).
            // Left wrapped, `%!pm{$k} = $v` replaced the whole hash
            // (CSS::Module's `has Hash %.property-metadata`).
            ValueView::Scalar(_) | ValueView::ContainerRef(_) => {
                coerce_attr_value_by_sigil(val.clone().deitemize_for_sigil_bind(), '%')
            }
            // A `%` attribute owns a Hash container.  If the value came
            // from a nested element of another Hash (JSON decoding is a
            // common example), it may still carry that scalar holder's
            // itemization flag; retain the Hash data but make the
            // attribute itself iterable as `%attr`, not as `$attr`.
            ValueView::Hash(hash) if hash.declared_type.as_deref() == Some("Map") => {
                // `Map` uses HashData internally but `%` initialization is
                // Hash.STORE into the attribute's own plain Hash. Keep the
                // entries and discard Map's immutable container tag.
                Value::hash(hash.map.clone()).own_element_containers()
            }
            ValueView::Hash(_) => val.clone().with_hash_itemized(false).own_element_containers(),
            ValueView::Pair(k, v) => {
                // A single Pair coerces to a one-element hash, which holds the
                // value and not the variable the pair was made with.
                let mut map = ValueMap::default();
                map.insert(k.clone(), v.clone());
                Value::hash(map).own_element_containers()
            }
            // A general-key Pair (`500 => "x"` builds ValuePair, not the
            // interned-Str-key Pair variant) coerces like `my %h = 500 => "x"`:
            // the shared list-to-hash rule keeps the original key object,
            // so an object-hash attribute (`has %.h{Int}`) still sees an
            // `Int` key instead of the string "500".
            ValueView::ValuePair(..) => crate::runtime::utils::coerce_to_hash(val.clone()),
            // A list coerces to a Hash exactly like `my %h = list`: Pairs
            // flatten, bare elements pair up `key => value`, and an *empty*
            // list yields an empty Hash (previously a no-pair / empty list
            // was kept as an Array, so `%!attr<k>` then died "does not
            // support associative indexing" — surfaced by HTTP::MediaType's
            // `has %.parameters` when a media type carried no parameters).
            // An odd non-pair count raku-throws "Odd number of elements";
            // `coerce_attr_value_by_sigil` cannot throw, so keep the raw
            // value on that error and let a later type check report it.
            ValueView::Array(arr, _) => {
                match crate::runtime::utils::build_hash_from_items(arr.to_vec()) {
                    Ok(h) => h,
                    Err(_) => val.clone(),
                }
            }
            ValueView::Slip(items) => {
                match crate::runtime::utils::build_hash_from_items(items.to_vec()) {
                    Ok(h) => h,
                    Err(_) => val.clone(),
                }
            }
            ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                match crate::runtime::utils::build_hash_from_items(items.to_vec()) {
                    Ok(h) => h,
                    Err(_) => val.clone(),
                }
            }
            // `h => 1..4` is `h => (1, 2, 3, 4)`.
            _ => match crate::runtime::utils::finite_range_list(&val) {
                Some(items) => coerce_attr_value_by_sigil(items, '%'),
                None => val.clone(),
            },
        },
        _ => val,
    }
}

pub(super) fn assumed_signature_param_defs(
    data: &crate::value::SubData,
    assumed_positional: &[Value],
    assumed_named: &ValueMap,
) -> Option<Vec<ParamDef>> {
    if data.param_defs.is_empty() && data.params.is_empty() {
        return None;
    }
    let declared = if data.param_defs.is_empty() {
        crate::ast::placeholder_params(&data.params, data.is_bare_block)
    } else {
        data.param_defs.to_vec()
    };
    // Owned: this builds the *primed* signature of an `.assuming` wrapper
    // by editing the copy, so it cannot share the `SubData`'s `Arc`.
    let mut param_defs = declared;
    // Build type capture mappings from assumed positional args
    let mut type_captures: std::collections::HashMap<String, String> =
        std::collections::HashMap::new();
    let is_placeholder = |v: &Value| matches!(v.view(), ValueView::Whatever);
    {
        let mut pos_idx = 0usize;
        for pd in &param_defs {
            if !pd.named && !pd.slurpy {
                if pos_idx < assumed_positional.len() {
                    if !is_placeholder(&assumed_positional[pos_idx])
                        && let Some(capture_name) = pd.captured_type_name()
                    {
                        let resolved_type = crate::runtime::utils::value_type_name(
                            &assumed_positional[pos_idx],
                        )
                        .to_string();
                        type_captures.insert(capture_name.to_string(), resolved_type);
                    }
                    pos_idx += 1;
                } else {
                    break;
                }
            }
        }
    }
    // Remove params that have been primed (non-placeholder assumed values).
    // Whatever (*) placeholders leave the corresponding param in the signature.
    let mut assumed_iter = assumed_positional.iter();
    param_defs.retain(|pd| {
        if !pd.named
            && !pd.slurpy
            && let Some(assumed) = assumed_iter.next()
        {
            // Placeholder (*) means keep this param in the signature
            return is_placeholder(assumed);
        }
        true
    });
    // Apply type capture resolution to remaining params
    if !type_captures.is_empty() {
        for pd in &mut param_defs {
            if let Some(tc) = &pd.type_constraint
                && let Some(resolved) = type_captures.get(tc.as_str())
            {
                pd.type_constraint = Some(resolved.clone());
            }
        }
    }
    // When .assuming() binds a named argument, that parameter is shown in
    // the primed signature with the bound value as its default (and becomes
    // optional, dropping any `!`). Named parameters that were NOT primed
    // keep their original state, including their own defaults. A named
    // parameter can be bound by any of its alias names (`:b(:c($a))` binds
    // to either `b` or `c`).
    for pd in &mut param_defs {
        if pd.named
            && let Some(value) = assumed_named_binding(pd, assumed_named)
        {
            pd.default = Some(crate::ast::Expr::Host(crate::ast::HostValue::new(value)));
            pd.required = false;
            pd.optional_marker = false;
            // The compiled chunks describe the replaced expressions.
            pd.code = crate::ast::host_slot::HostCell::default();
        }
    }
    Some(param_defs)
}

/// Returns the bound value if `.assuming` primed this named parameter, matching
/// on the parameter's primary name or any of its alias names (`:b(:c($a))` can
/// be bound as either `b` or `c`). Mirrors `collect_named_names`: only nested
/// named sub-signature params contribute alias names.
fn assumed_named_binding(pd: &ParamDef, assumed_named: &ValueMap) -> Option<Value> {
    fn strip_sigil(name: &str) -> &str {
        name.strip_prefix(['@', '%', '&']).unwrap_or(name)
    }
    if let Some(v) = assumed_named.get(strip_sigil(&pd.name)) {
        return Some(v.clone());
    }
    let mut cur = pd;
    while cur.named
        && let Some(subs) = &cur.sub_signature
        && subs.len() == 1
        && subs[0].named
    {
        cur = &subs[0];
        if let Some(v) = assumed_named.get(strip_sigil(&cur.name)) {
            return Some(v.clone());
        }
    }
    None
}
