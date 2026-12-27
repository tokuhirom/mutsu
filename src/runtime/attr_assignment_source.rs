//! What an `@` or `%` attribute's container is assigned.
//!
//! An attribute's initializer, a constructor argument and an assignment through
//! an accessor all store into element containers of a declared type, so a `Nil`
//! among the assigned values becomes what such an element resets to: the
//! attribute's `is default` value, else the type object of its element type
//! (#23304). The sigil coercion (`coerce_attr_value_by_sigil`) sees neither, so
//! the `Nil`s are replaced before it runs.
use super::*;

impl Interpreter {
    /// `value` as the source of an assignment to the attribute `attr` of
    /// `class`: without a `Nil` element, and refused where no hash can be made
    /// of it (`has %.h = 5`). Where the declared type converts elements or
    /// constrains keys, the container they make, converted and checked. A `$`
    /// or `&` attribute's value is returned as is.
    // Cost: O(e), e = items of `value`; O(d) more to look the attribute's type
    // up when there is a `Nil`, d = classes in the MRO.
    pub(crate) fn attr_assignment_source(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if !matches!(sigil, '@' | '%') {
            return Ok(value);
        }
        // The rows of a jagged array (`has int @.a[2;*]`) are no elements to
        // convert; `typed_container_attr` makes them.
        if crate::value::shaped_array::jagged_array_shape(&value).is_some() {
            return Ok(value);
        }
        let converting = self
            .get_attr_type_constraint(class, attr)
            .filter(|constraint| self.types.converts_contents(constraint, sigil))
            .filter(|_| self.types.attribute_is_type_in_mro(class, attr).is_none());
        // The keys of a plain Hash are strings, whatever built it.
        let value = match converting {
            Some(_) => without_key_objects(value.deref_container()),
            None => value,
        };
        let str_keyed = sigil == '%'
            && self
                .get_attr_type_constraint(class, attr)
                .is_none_or(|constraint| {
                    crate::runtime::types::split_object_hash_constraint(&constraint)
                        .1
                        .is_none()
                })
            && self.types.attribute_is_type_in_mro(class, attr).is_none();
        let value = if str_keyed {
            self.pairs_with_stored_keys(value)?
        } else {
            value
        };
        let value = self.attr_source_items(class, attr, sigil, value)?;
        let Some(constraint) = converting else {
            return Ok(value);
        };
        let value = crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, sigil);
        let owner = Some(Symbol::intern(class));
        self.converted_attr_contents(owner, attr, sigil, &constraint, value)
    }

    /// The shape the attribute `@!attr` of `class` is declared with.
    // Cost: O(a), a = attributes of the class.
    pub(crate) fn attr_declared_shape(&mut self, class: &str, attr: &str) -> Option<Vec<usize>> {
        self.class_attributes_shared(class)
            .iter()
            .find(|a| a.sigil == '@' && a.name == attr)
            .and_then(|a| a.declared_shape.clone())
    }

    /// The items of [`Self::attr_assignment_source`], before the declared type
    /// converts them.
    // Cost: O(e), e = items of `value`; O(d) more when there is a `Nil`, d =
    // classes in the MRO.
    fn attr_source_items(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // An `is Type` container stores what it is given its own way.
        if sigil == '%'
            && (is_one_odd_item(&value) || is_plain_object(&value))
            && self.types.attribute_is_type_in_mro(class, attr).is_none()
        {
            if crate::builtins::map_hash_coerce::is_code_or_regex(&value) {
                let what = match self.get_attr_type_constraint(class, attr) {
                    Some(constraint) => {
                        match crate::runtime::types::split_object_hash_constraint(&constraint) {
                            (element, Some(key)) => format!("Hash[{element},{key}]"),
                            (element, None) => format!("Hash[{element}]"),
                        }
                    }
                    None => "Hash".to_string(),
                };
                return Err(crate::builtins::map_hash_coerce::code_only_error(&what));
            }
            if is_plain_object(&value) {
                return self.coerce_object_to_hash(value);
            }
            return crate::runtime::utils::build_hash_from_items(vec![value]);
        }
        if sigil == '%'
            && self.types.attribute_is_type_in_mro(class, attr).is_none()
            && let Some(odd) = odd_list_error(&value)
        {
            return Err(odd);
        }
        if sigil == '%'
            && is_quanthash(&value)
            && self.types.attribute_is_type_in_mro(class, attr).is_none()
        {
            return Ok(crate::runtime::utils::coerce_to_hash(
                value.deref_container(),
            ));
        }
        // An attribute with a declared shape keeps it.
        if sigil == '@'
            && let Some(dims) = self.attr_declared_shape(class, attr)
        {
            return self.shaped_attr_value(class, attr, &dims, Some(&value));
        }
        // A shaped array gives its elements to an attribute without a shape.
        if sigil == '@' && is_shaped(&value) {
            return Ok(match self.assign_from_shaped(None, &value)? {
                Some(elements) => elements,
                None => Value::real_array(crate::runtime::value_to_list(&value)),
            });
        }
        // A native array reads the elements of a buffer (`has uint8 @.a`).
        if sigil == '@'
            && let Some(elements) = crate::runtime::buf_elements::native_elements_array(&value)
            && self
                .get_attr_type_constraint(class, attr)
                .is_some_and(|tc| crate::native_types::is_native_array_element_type(&tc))
        {
            return Ok(elements);
        }
        if !holds_nil(&value, sigil) {
            return Ok(value);
        }
        let reset = self.attr_element_reset_value(class, attr);
        nil_replaced(value, sigil, &reset)
    }

    /// What the attribute `attr` of `class` holds once its initializer gave
    /// `value`: [`Self::attr_assignment_source`], coerced to the sigil.
    // Cost: as `attr_assignment_source` plus the coercion, O(e).
    pub(crate) fn attr_initial_value(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let value = self.attr_assignment_source(class, attr, sigil, value)?;
        Ok(crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, sigil))
    }

    /// Refuse `value` for the attribute `$!attr` when the coercion type
    /// `coercion` it is declared with takes no such value: `Int(Str)` takes a
    /// Str or an Int, nothing else.
    // Cost: two type matches.
    fn check_attr_coercion_source(
        &mut self,
        attr: &str,
        constraint: &str,
        coercion: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let held = value.deref_container();
        if crate::runtime::types::is_failure_value(&held)
            || self.declared_type_accepts(coercion, &held)?
        {
            return Ok(());
        }
        Err(self.typecheck_assignment_failure(constraint, &held, Some(&format!("$!{attr}"))))
    }

    /// `value` as a `$` attribute declared with `constraint` stores it: a
    /// coercion type converts it, and a native type unboxes it or refuses what
    /// it cannot hold (#23338). Other types leave it alone, and a `Nil`, which
    /// resets the attribute, is only refused by a native one.
    // Cost: O(1) unless the type coerces; else that coercion.
    pub(crate) fn attr_converted_value(
        &mut self,
        attr: &str,
        constraint: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(stored) = self.types.native_store_value(constraint, &value) {
            return stored;
        }
        if !value.is_nil()
            && let Some(coercion) = self.types.coercion_of(constraint)
        {
            self.check_attr_coercion_source(attr, constraint, &coercion, &value)?;
            return self.try_coerce_value_for_constraint(&coercion, value);
        }
        Ok(value)
    }

    /// `value`, which an initializer gave the `$` or `&` attribute `attr` of
    /// `class`, declared with `constraint`, converted as the attribute stores it;
    /// refused when its type does not match (#23325). A `Nil` resets the
    /// attribute, unless its type is native; smileys and `where` clauses are checked on the finished
    /// object.
    // Cost: O(1) expected for a nominal type; else that type's match.
    pub(crate) fn checked_attr_initial_value(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        constraint: Option<&str>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(constraint) = constraint.filter(|_| matches!(sigil, '$' | '&')) else {
            return Ok(value);
        };
        if sigil == '$'
            && let Some(stored) = self
                .types
                .native_store_value(constraint, &value.deref_container())
        {
            return stored;
        }
        if value.is_nil() {
            return Ok(value);
        }
        if let Some(coercion) = self.types.coercion_of(constraint) {
            return match sigil {
                '$' => {
                    self.check_attr_coercion_source(attr, constraint, &coercion, &value)?;
                    self.try_coerce_value_for_constraint(&coercion, value)
                }
                _ => Ok(value),
            };
        }
        let held = value.deref_container();
        if self.declared_type_accepts(constraint, &held)? || self.is_container_subclass(constraint)
        {
            return Ok(value);
        }
        // The message names the type with its smiley (`Int:D`).
        let reported = self.attribute_reported_constraint(class, attr, constraint);
        Err(self.typecheck_assignment_failure(
            &reported,
            &held,
            Some(&super::methods_object_attr_constraints::scalar_attr_display(sigil, attr)),
        ))
    }

    /// What an element of the `@`/`%` attribute `attr` of `class` resets to.
    // Cost: O(d), d = classes in the MRO.
    fn attr_element_reset_value(&mut self, class: &str, attr: &str) -> Value {
        if let Some(default) = self.class_attribute_default_with_role_fallback(class, attr) {
            return default;
        }
        match self.get_attr_type_constraint(class, attr) {
            Some(constraint) => self.attr_element_type_object(&constraint),
            None => Value::package(crate::symbol::wk::any()),
        }
    }

    /// The type object an element declared `constraint` (`Int`, `Str{Int}`)
    /// starts as.
    // Cost: O(n), n = length of the constraint.
    fn attr_element_type_object(&self, constraint: &str) -> Value {
        let (value_type, _) = crate::runtime::types::split_object_hash_constraint(constraint);
        self.nominal_element_type_object(value_type)
    }

    /// [`Self::attr_assignment_source`] for an attribute of the class itself
    /// (`our @.list`, `my %.h`) declared with elements of type `constraint`.
    // Cost: O(e), e = items of `value`.
    pub(crate) fn class_attr_assignment_source(
        &self,
        constraint: Option<&str>,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if sigil == '%' && is_one_odd_item(&value) {
            return crate::runtime::utils::build_hash_from_items(vec![value]);
        }
        if sigil == '%'
            && let Some(odd) = odd_list_error(&value)
        {
            return Err(odd);
        }
        if sigil == '%' && is_quanthash(&value) {
            return Ok(crate::runtime::utils::coerce_to_hash(
                value.deref_container(),
            ));
        }
        if !matches!(sigil, '@' | '%') || !holds_nil(&value, sigil) {
            return Ok(value);
        }
        let reset = match constraint {
            Some(constraint) => self.attr_element_type_object(constraint),
            None => Value::package(crate::symbol::wk::any()),
        };
        nil_replaced(value, sigil, &reset)
    }
}

impl Interpreter {
    /// The Array or Hash `value`, assigned to the attribute `attr` declared
    /// `constraint`, with the keys and elements that type converts converted,
    /// and refused when one does not fit (#23338).
    // Cost: O(1) unless `constraint` converts contents; else O(e), e =
    // elements, plus their conversions.
    pub(crate) fn converted_attr_contents(
        &mut self,
        owner: Option<Symbol>,
        attr: &str,
        sigil: char,
        constraint: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if !self.types.converts_contents(constraint, sigil) {
            return Ok(value);
        }
        let (elem_type, key_type) = match sigil {
            '%' => crate::runtime::types::split_object_hash_constraint(constraint),
            _ => (constraint, None),
        };
        let value = match key_type {
            Some(key_type) => self.checked_attr_hash_keys(owner, attr, key_type, value)?,
            None => value,
        };
        let mut value = self.coerced_attr_elements(owner, attr, sigil, elem_type, value)?;
        if key_type.is_some() {
            value.with_hash_mut(|map| {
                crate::gc::Gc::make_mut(map).value_type = Some(elem_type.to_string());
            });
        }
        Ok(value)
    }

    /// The hash `value` assigned to an object-hash attribute (`has %.h{Int}`)
    /// as an object hash of `key_type`: a coercion type converts a key, and
    /// one that does not fit is refused as `my %h{Int} = ...` refuses it.
    // Cost: O(n), n = entries.
    pub(crate) fn checked_attr_hash_keys(
        &mut self,
        owner: Option<Symbol>,
        attr: &str,
        key_type: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // The keys of a shaped hash (`%.h{Str;Int}`) are lists, checked where
        // it is stored.
        if matches!(key_type, "Any" | "Mu") || key_type.contains(';') {
            return Ok(value);
        }
        let ValueView::Hash(map) = value.view() else {
            return Ok(value);
        };
        // The key type's name is read where the class is declared (#23457).
        let _package = owner.map(|class| self.enter_package_guarded_sym(class));
        let mut memo = crate::runtime::elem_type_memo::ElemTypeMemo::default();
        let mut pairs = Vec::with_capacity(map.len());
        for (stored, held) in map.iter() {
            let key = recorded_key(&map, stored);
            let key = if self.attr_elem_type_matches(owner, attr, key_type, &key, &mut memo)?
                && !crate::runtime::types::is_coercion_constraint(key_type)
            {
                key
            } else {
                self.prepare_object_hash_key(key_type, key)?
            };
            pairs.push(Value::value_pair(key, held.clone()));
        }
        let built =
            crate::runtime::utils::build_hash_from_items_with_key_coercion(pairs, None, |key| {
                Ok((crate::runtime::utils::value_which_key(key), true))
            })?;
        Ok(crate::runtime::utils::into_object_hash(built, key_type))
    }

    /// `value`, assigned to an `@` or `%` attribute whose elements are declared
    /// with the coercion type `elem_type`, with each element converted; refused
    /// when one does not convert. Any other element type leaves it alone.
    // Cost: O(1) unless `elem_type` coerces; else O(e) conversions, e = elements.
    fn coerced_attr_elements(
        &mut self,
        owner: Option<Symbol>,
        attr: &str,
        sigil: char,
        elem_type: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let coercion = self.types.coercion_of(elem_type);
        let Some((target, _)) = coercion
            .as_deref()
            .and_then(crate::runtime::types::parse_coercion_type)
        else {
            // Native elements are stored in their width.
            return match value.view() {
                ValueView::Array(items, kind)
                    if sigil == '@'
                        && !kind.is_shaped()
                        && crate::runtime::native_types::is_native_int_type(elem_type) =>
                {
                    let stored = self.coerced_elements(elem_type, items.to_vec())?;
                    Ok(Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(stored)),
                        kind,
                    ))
                }
                _ => Ok(value),
            };
        };
        let mut memo = crate::runtime::elem_type_memo::ElemTypeMemo::default();
        let mut convert = |interp: &mut Self, item: &Value| -> Result<Value, RuntimeError> {
            if item.is_nil()
                || interp.attr_elem_type_matches(owner, attr, target, item, &mut memo)?
            {
                return Ok(item.clone());
            }
            let bare = item.deref_container().into_descalarized();
            if !crate::runtime::types::is_failure_value(&bare)
                && !interp.declared_type_accepts(coercion.as_deref().unwrap_or(elem_type), &bare)?
            {
                let display = format!("{sigil}!{attr}");
                return Err(interp.type_check_element_failure(&display, elem_type, item));
            }
            let converted = interp
                .try_coerce_value_for_constraint(coercion.as_deref().unwrap_or(elem_type), bare)?;
            if interp.attr_elem_type_matches(owner, attr, target, &converted, &mut memo)? {
                return Ok(converted);
            }
            let display = format!("{sigil}!{attr}");
            Err(interp.type_check_element_failure(&display, elem_type, item))
        };
        match value.view() {
            ValueView::Array(items, kind) if !kind.is_shaped() => {
                let converted = items
                    .iter()
                    .map(|item| convert(self, item))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(converted)),
                    kind,
                ))
            }
            ValueView::Hash(map) => {
                // Only the values change: the keys and what the hash records
                // about them stay.
                let mut data = (**map).clone();
                for held in data.map.values_mut() {
                    *held = convert(self, held)?;
                }
                Ok(Value::hash_with_data(crate::gc::Gc::new(data)))
            }
            _ => Ok(value),
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether a container declared `constraint` converts its elements or
    /// constrains its keys: `Str()`, `Any{Int}`, `Int(){Str()}`.
    // Cost: O(n), n = length of the constraint, plus `coercion_of`.
    pub(crate) fn converts_contents(&self, constraint: &str, sigil: char) -> bool {
        let (elem_type, key_type) = match sigil {
            '%' => crate::runtime::types::split_object_hash_constraint(constraint),
            _ => (constraint, None),
        };
        self.coercion_of(elem_type).is_some()
            || sigil == '@' && crate::runtime::native_types::is_native_int_type(elem_type)
            || key_type.is_some_and(|key| !matches!(key, "Any" | "Mu"))
    }
}

/// The key object of the entry `map` stores under `stored`: the one recorded
/// when a list of pairs built the hash, else the string.
// Cost: O(1) expected.
fn recorded_key(map: &crate::value::HashData, stored: &str) -> Value {
    if map.has_typed_keys() {
        return map.typed_key(stored);
    }
    map.original_keys
        .as_ref()
        .and_then(|keys| keys.get(stored).cloned())
        .unwrap_or_else(|| Value::str(stored.to_string()))
}

/// `value`, a source of an assignment, without the key objects a plain Hash
/// recorded while it was built: its keys are strings (`{1 => 2}`).
// Cost: O(1), or O(n) to copy a hash that recorded some, n = entries.
pub(crate) fn without_key_objects(value: Value) -> Value {
    if let ValueView::Hash(map) = value.view()
        && !map.has_typed_keys()
        && map.original_keys.is_some()
    {
        let mut data = (**map).clone();
        data.original_keys = None;
        return Value::hash_with_data(crate::gc::Gc::new(data));
    }
    value
}

/// Whether [`Interpreter::attr_assignment_source`] changes or refuses `value`,
/// the declared type aside ([`converts_contents`](crate::runtime::type_state::TypeState::converts_contents)).
// Cost: O(e), e = items of `value`.
pub(super) fn needs_attr_type(value: &Value, sigil: char) -> bool {
    (sigil == '%'
        && (is_one_odd_item(value)
            || is_plain_object(value)
            || is_quanthash(value)
            || odd_list_error(value).is_some()))
        || (sigil == '@' && is_shaped(value))
        || holds_nil(value, sigil)
}

/// Whether `value` is a shaped array.
// Cost: O(1).
fn is_shaped(value: &Value) -> bool {
    value.with_deref(|value| {
        matches!(
            value.view(),
            ValueView::Array(
                _,
                crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped
            )
        )
    })
}

/// Whether `value` is a Set, Bag or Mix, whose pairs a `%` attribute takes.
// Cost: O(1).
fn is_quanthash(value: &Value) -> bool {
    matches!(
        value.deref_container().view(),
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
    )
}

/// What storing the list `value` in a hash dies with when a key at its end has
/// no value; `None` for any other value.
// Cost: O(n), n = items of a list value; O(1) otherwise.
fn odd_list_error(value: &Value) -> Option<RuntimeError> {
    let bare = value.deref_container();
    match bare.descalarize().view() {
        ValueView::Array(items, _) if items.lazy_tail.is_some() => None,
        ValueView::Seq(items) if items.has_deferred_source() => None,
        ValueView::Array(..)
        | ValueView::Seq(_)
        | ValueView::Slip(_)
        | ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => {
            crate::builtins::map_hash_coerce::hash_coercion_odd_error(&bare)
        }
        _ => None,
    }
}

/// Whether `value` is a single item that makes no hash.
// Cost: O(1).
fn is_one_odd_item(value: &Value) -> bool {
    let bare = value.deref_container();
    matches!(
        bare.view(),
        ValueView::Nil
            | ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Package(_)
            | ValueView::Version { .. }
    ) || crate::builtins::map_hash_coerce::is_code_or_regex(&bare)
}

/// Whether what a hash takes from `value` is up to
/// [`Interpreter::coerce_object_to_hash`]: an object that is no `Match`, a value
/// with a role mixed in, a junction or a `*`.
// Cost: O(1).
fn is_plain_object(value: &Value) -> bool {
    value.with_deref(|value| match value.view() {
        ValueView::Instance { .. } => !value.is_match_instance(),
        ValueView::Mixin(..)
        | ValueView::Junction { .. }
        | ValueView::Whatever
        | ValueView::HyperWhatever => true,
        _ => false,
    })
}

/// Whether assigning `value` to a container of `sigil` stores a `Nil`.
// Cost: O(e), e = items of `value`.
fn holds_nil(value: &Value, sigil: char) -> bool {
    if sigil == '%' {
        return crate::vm::hash_initializer_has_nil(value);
    }
    let nil = |item: &Value| item.deref_container().is_nil();
    match value.view() {
        ValueView::Array(items, kind) => !kind.is_itemized() && items.iter().any(nil),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            !items.has_deferred_source() && items.iter().any(nil)
        }
        ValueView::Slip(items) => items.iter().any(nil),
        _ => value.is_nil(),
    }
}

/// `value`, which [`holds_nil`], with `reset` in place of each `Nil` it
/// assigns: the hash itself for `%`, a list for `@`.
// Cost: O(e), e = items of `value`.
fn nil_replaced(value: Value, sigil: char, reset: &Value) -> Result<Value, RuntimeError> {
    let items: Vec<Value> = match value.view() {
        ValueView::Array(items, _) => items.iter().cloned().collect(),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            items.iter().cloned().collect()
        }
        ValueView::Slip(items) => items.iter().cloned().collect(),
        _ => vec![value.clone()],
    };
    if sigil == '%' {
        return crate::runtime::utils::build_hash_from_items_or(items, Some(reset));
    }
    Ok(Value::array(
        items
            .into_iter()
            .map(|item| {
                if item.deref_container().is_nil() {
                    reset.clone()
                } else {
                    item
                }
            })
            .collect(),
    ))
}
