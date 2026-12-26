//! A user object used as a key of a `Str`-keyed hash (#13293).
//!
//! `%h{$obj}` coerces the key with `.Str`. The subscript machinery reads keys
//! with `to_string_value()`, which never runs user code, so an object whose
//! class defines `method Str` was keyed by its default `Class<id>` rendering.

use super::*;

/// Whether `target` is a hash whose keys are strings.
// Cost: O(1).
fn holds_str_keys(target: &Value) -> bool {
    let probe = target.deref_container();
    matches!(probe.descalarize().view(), ValueView::Hash(arc) if arc.key_type.is_none() && !arc.has_typed_keys())
}

/// [`holds_str_keys`] for a container that is stored into: one that does not
/// exist yet becomes a plain hash.
// Cost: O(1).
fn takes_str_keys(target: &Value) -> bool {
    holds_str_keys(target)
        || !crate::runtime::types::value_is_defined(&target.deref_container())
        || matches!(target.view(), ValueView::HashEntryRef { .. })
}

/// [`Interpreter::key_runs_str`] for a key of a slice, which may be a list of
/// words itself.
// Cost: O(n), n = keys in `key`.
fn element_runs_str(key: &Value) -> bool {
    let key = key.deref_container();
    match key.descalarize().view() {
        ValueView::Array(keys, _) => keys.iter().any(element_runs_str),
        _ => Interpreter::key_runs_str(&key),
    }
}

impl Interpreter {
    /// `index` as the `Str` the plain hash `target` is asked for, when reading
    /// it runs code or warns: a type object, `Nil` or a code object. Rakudo
    /// asks once more for an entry that is not there yet and is about to be
    /// made, so an undefined key warns twice then.
    // Cost: O(1) unless the key is such a value; then two `.Str` calls.
    pub(crate) fn hash_key_through_str(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        if !Self::key_runs_str(&index) {
            return Ok(index);
        }
        let probe = if holds_str_keys(target) {
            target.deref_container()
        } else if let Some(storage) = self.str_keyed_storage(target, "AT-KEY") {
            storage
        } else {
            return Ok(index);
        };
        let word = self.plain_hash_key(&index)?;
        if let ValueView::Hash(entries) = probe.descalarize().view()
            && !entries.contains_key(&word)
        {
            return Ok(Value::str(self.plain_hash_key(&index)?));
        }
        Ok(Value::str(word))
    }

    /// The undefined key on top of the stack as the empty string it names in the
    /// plain hash below it, with no warning; a class with its own `Str` is left.
    // Cost: O(d), d = the MRO of the key's class.
    pub(crate) fn undefined_key_on_top_as_text(&mut self) {
        let [.., target, key] = self.stack.as_slice() else {
            return;
        };
        let key = key.deref_container();
        let ValueView::Package(name) = key.view() else {
            return;
        };
        if holds_str_keys(target)
            && !self.has_user_method(name.as_str(), "Str")
            && !self.has_user_method(name.as_str(), "Stringy")
            && let Some(top) = self.stack.last_mut()
        {
            *top = Value::str_from("");
        }
    }

    /// [`Self::hash_key_through_str`] for the key on top of the stack, with
    /// the hash below it.
    // Cost: as `hash_key_through_str`.
    pub(crate) fn hash_key_on_top_through_str(&mut self) -> Result<(), RuntimeError> {
        let [.., target, key] = self.stack.as_slice() else {
            return Ok(());
        };
        if !Self::key_runs_str(key) {
            return Ok(());
        }
        let (target, key) = (target.clone(), key.clone());
        let word = self.hash_key_through_str(&target, key)?;
        if let Some(top) = self.stack.last_mut() {
            *top = word;
        }
        Ok(())
    }

    /// `index` with a user object key replaced by its `.Str`, when `target` is
    /// a plain (not object) `Hash` and the key's class defines its own `Str`.
    /// So are the keys of a slice (`%h{$obj, "a"}`), type objects included.
    // Cost: O(1) for a key that is no instance and has no role mixed in; for
    // an instance one memoized `has_user_method` probe plus the user `Str`
    // call. For a slice O(n), n = its keys.
    pub(crate) fn hash_key_through_user_str(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        if !Self::index_runs_str(&index) || !holds_str_keys(target) {
            return Ok(index);
        }
        self.stored_key_or_slice(index)
    }

    /// Whether naming entries of a plain hash by `index`, one key or the list
    /// of a slice, may run a key's `.Str` or warn. A single type object is left
    /// to the subscript, which warns where it stringifies it.
    // Cost: O(1), or O(n) for the n keys of a slice.
    pub(crate) fn index_runs_str(index: &Value) -> bool {
        match index.view() {
            ValueView::Instance { .. } | ValueView::Mixin(..) | ValueView::Nil => true,
            ValueView::Array(keys, kind) => {
                !kind.is_itemized() && keys.iter().any(element_runs_str)
            }
            ValueView::Slip(keys) => keys.iter().any(element_runs_str),
            ValueView::Seq(keys) => keys.iter().any(element_runs_str),
            _ => Self::key_is_code(index),
        }
    }

    /// `index` as a plain hash stores it: each key of a slice, or the one key.
    // Cost: O(n), n = keys, plus their `.Str` calls.
    pub(crate) fn stored_key_or_slice(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let keys: Vec<Value> = match index.view() {
            ValueView::Array(keys, _) => keys.iter().cloned().collect(),
            ValueView::Slip(keys) => keys.iter().cloned().collect(),
            ValueView::Seq(keys) => keys.iter().cloned().collect(),
            // `%h{*-1}`, `%h{&say}` and `%h{$block}` call no code: the key is
            // the code object's `.Str`, its name (or an empty string) and a
            // warning.
            _ => return Ok(self.coerced_hash_key(&index)?.map_or(index, Value::str)),
        };
        let mut words = Vec::with_capacity(keys.len());
        for held in keys.iter() {
            let key = held.deref_container();
            words.push(if !element_runs_str(&key) {
                key
            } else if matches!(key.descalarize().view(), ValueView::Array(..)) {
                // A list among the keys is one key: its words, joined.
                let word = self.try_compiled_method_or_interpret(key, "Str", vec![])?;
                Value::str(word.to_string_value())
            } else {
                Value::str(self.plain_hash_key_of(held, None)?)
            });
        }
        Ok(Value::array(words))
    }

    /// [`Self::hash_key_through_user_str`] for a store: `target` may not exist
    /// yet (`my $h; $h{$obj} = 1`).
    // Cost: as `hash_key_through_user_str`.
    pub(super) fn key_to_store(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        if self.str_keyed_storage(target, "ASSIGN-KEY").is_some() {
            return self.stored_key_or_slice(index);
        }
        if !Self::index_runs_str(&index) || !takes_str_keys(target) {
            return Ok(index);
        }
        self.stored_key_or_slice(index)
    }

    /// Whether a subscript of `target` by `index` may have to spell the key
    /// first: [`Self::index_runs_str`], or a type object, which an `is Hash`
    /// instance does not stringify by itself.
    // Cost: as `index_runs_str`.
    pub(super) fn index_may_run_str(index: &Value) -> bool {
        matches!(index.view(), ValueView::Package(_)) || Self::index_runs_str(index)
    }

    /// The hash with string keys behind `target`, an instance of an `is Hash`
    /// class that leaves `method` to that hash.
    // Cost: O(1) unless `target` is such an instance; then O(d), d = its MRO.
    fn str_keyed_storage(&mut self, target: &Value, method: &str) -> Option<Value> {
        let target = target.deref_container().into_descalarized();
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let storage = attributes
            .as_map()
            .get(crate::symbol::wk::hash_storage())
            .filter(|storage| holds_str_keys(storage))
            .cloned()?;
        (!self.has_user_method_including_role(class_name.as_str(), method)).then_some(storage)
    }

    /// The key `index` of an entry to delete from `target`.
    // Cost: as `hash_key_through_user_str`.
    pub(super) fn key_to_delete(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        if self.str_keyed_storage(target, "DELETE-KEY").is_some() {
            return self.stored_key_or_slice(index);
        }
        self.hash_key_through_user_str(target, index)
    }

    /// Give the index on top of the stack, of the container below it, as the key
    /// a plain hash stores. A container that does not exist yet becomes one.
    // Cost: as `hash_key_through_user_str`.
    pub(super) fn store_key_on_top(&mut self) -> Result<(), RuntimeError> {
        let Some(at) = self.stack.len().checked_sub(2) else {
            return Ok(());
        };
        if !Self::index_runs_str(&self.stack[at + 1]) || !takes_str_keys(&self.stack[at]) {
            return Ok(());
        }
        let index = self.stack.pop().unwrap_or(Value::NIL);
        let index = self.stored_key_or_slice(index)?;
        self.stack.push(index);
        Ok(())
    }

    /// The subscripts of `%h<a>{$b}<c> = 1`, in the order written, each as the
    /// hash it is of stores it. `positional` says which are `[ ]`.
    // Cost: O(d) for d subscripts, plus the `.Str` calls.
    pub(super) fn chain_as_stored_keys(
        &mut self,
        root: &Value,
        chain: &mut [Value],
        positional: &[bool],
    ) -> Result<(), RuntimeError> {
        if !chain.iter().any(Self::index_runs_str) {
            return Ok(());
        }
        let mut held = root.deref_container().into_descalarized();
        for (index, positional) in chain.iter_mut().zip(positional) {
            if !positional && Self::index_runs_str(index) && takes_str_keys(&held) {
                *index = self.stored_key_or_slice(std::mem::replace(index, Value::NIL))?;
            }
            let next = match held.view() {
                ValueView::Hash(map) => map
                    .get(&if map.has_typed_keys() {
                        crate::runtime::utils::value_which_key(index)
                    } else {
                        index.to_string_value()
                    })
                    .cloned(),
                ValueView::Array(items, _) => index
                    .to_string_value()
                    .parse::<usize>()
                    .ok()
                    .and_then(|at| items.get(at).cloned()),
                _ => None,
            };
            held = next.map_or(Value::NIL, |v| v.deref_container().into_descalarized());
        }
        Ok(())
    }

    /// The dimensions of `%h{$a; $b}` as a plain hash and the hashes in it store
    /// them. An object hash, which `target` is then, keeps the keys.
    // Cost: O(n), n = keys in `dims`, plus their `.Str` calls.
    pub(super) fn dims_as_stored_keys(
        &mut self,
        target: &Value,
        dims: Vec<Value>,
        is_positional: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        if is_positional || !dims.iter().any(Self::index_runs_str) || !takes_str_keys(target) {
            return Ok(dims);
        }
        dims.into_iter()
            .map(|dim| {
                if Self::key_is_code(&dim) || !Self::index_runs_str(&dim) {
                    return Ok(dim);
                }
                self.stored_key_or_slice(dim)
            })
            .collect()
    }

    /// `value`, about to fill a plain hash, with the key of each Pair that is an
    /// object, a type object or code given as its `.Str`. The other elements of
    /// a list are keys and values in turn.
    // Cost: O(e), e = elements of `value`, plus the `.Str` calls.
    pub(crate) fn pairs_with_stored_keys(&mut self, value: Value) -> Result<Value, RuntimeError> {
        match value.view() {
            ValueView::ValuePair(key, held) => {
                if Self::key_runs_str(key)
                    && let Some(word) = self.coerced_hash_key(key)?
                {
                    return Ok(Value::pair(word, held.clone()));
                }
                Ok(value)
            }
            ValueView::Array(..) | ValueView::Slip(_) => {
                let Some(items) =
                    crate::builtins::method_table::collections::any_list_hash::list_runs_str(
                        &value,
                    )
                else {
                    return Ok(value);
                };
                let mut stored = Vec::with_capacity(items.len());
                let mut items = items.into_iter();
                while let Some(item) = items.next() {
                    if matches!(item.view(), ValueView::ValuePair(..)) {
                        stored.push(self.pairs_with_stored_keys(item)?);
                    } else if matches!(item.view(), ValueView::Pair(..) | ValueView::Hash(_)) {
                        stored.push(item);
                    } else {
                        let word = match Self::key_runs_str(&item) {
                            true => self.coerced_hash_key(&item)?,
                            false => None,
                        };
                        stored.push(word.map_or(item, Value::str));
                        stored.extend(items.next());
                    }
                }
                Ok(Value::array(stored))
            }
            _ => Ok(value),
        }
    }

    /// The `.Str` that names a plain hash's entry when `key` is an object whose
    /// class defines one, or a value with a role mixed in. `None` for any other
    /// key.
    // Cost: O(1), one memoized probe, plus the user `Str` call.
    pub(crate) fn object_key_str(&mut self, key: &Value) -> Result<Option<Value>, RuntimeError> {
        match key.view() {
            ValueView::Mixin(inner, _) => {
                if crate::vm::vm_comparison_order_ops::is_allomorph(key) {
                    return Ok(Some(Value::str(key.to_string_value())));
                }
                match inner.view() {
                    // A `Str` is the key as it is, whatever is mixed in.
                    ValueView::Str(_) => return Ok(Some(Value::str(inner.to_string_value()))),
                    ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Rat(..)
                    | ValueView::Num(_)
                    | ValueView::Bool(_)
                    | ValueView::Enum { .. }
                    | ValueView::Mixin(..) => {}
                    _ => return Ok(None),
                }
            }
            ValueView::Instance { class_name, .. } => {
                // So is an object of a class derived from `Str`.
                if let Some(text) = crate::runtime::str_subclass_payload(key) {
                    return Ok(Some(text));
                }
                if !self.has_user_method(&class_name.resolve(), "Str")
                    && !self.types.value_is_exception_instance(key)
                {
                    return Ok(None);
                }
            }
            _ => return Ok(None),
        }
        self.try_compiled_method_or_interpret(key.clone(), "Str", vec![])
            .map(Some)
    }

    /// The arguments of `method`, handed to `storage`, the hash behind an
    /// instance of an `is Hash` class: a string-keyed one reads its key as a
    /// `Str` (`$h{7}`, `$h{<7>}`).
    // Cost: O(n), n = arguments, plus the `Str` call of an object key.
    pub(crate) fn storage_key_args<'a>(
        &mut self,
        storage: &Value,
        method: &str,
        args: &'a [Value],
    ) -> Result<std::borrow::Cow<'a, [Value]>, RuntimeError> {
        if !matches!(
            method,
            "AT-KEY" | "EXISTS-KEY" | "DELETE-KEY" | "ASSIGN-KEY" | "BIND-KEY"
        ) || !holds_str_keys(storage)
        {
            return Ok(std::borrow::Cow::Borrowed(args));
        }
        let Some((key, rest)) = args.split_first() else {
            return Ok(std::borrow::Cow::Borrowed(args));
        };
        let key = key.deref_container();
        let word = match key.view() {
            ValueView::Str(_) => return Ok(std::borrow::Cow::Borrowed(args)),
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Rat(..)
            | ValueView::Num(_)
            | ValueView::Bool(_)
            | ValueView::Enum { .. } => Value::str(key.to_string_value()),
            // An absent entry a read may make is asked for twice.
            _ if method == "AT-KEY" && Self::key_runs_str(&key) && !storage.is_immutable_map() => {
                self.hash_key_through_str(storage, key)?
            }
            ValueView::Package(_) => self.stored_key_or_slice(key)?,
            _ => self.hash_key_through_user_str(storage, key)?,
        };
        let mut read = Vec::with_capacity(args.len());
        read.push(word);
        read.extend_from_slice(rest);
        Ok(std::borrow::Cow::Owned(read))
    }

    /// `index` as the `Str` the hash behind `target` stores, when `target` is
    /// an instance of an `is Hash` class that has no `AT-KEY` of its own
    /// (`$h{7}`, `$h{7.0}`, `$h{Any}`); any other index is handed back.
    // Cost: O(1) unless `index` is a number, an enum value, undefined or code;
    // then O(d), d = the class's MRO, plus the key's `.Str`.
    pub(crate) fn hash_subclass_key(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        if !matches!(
            index.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Rat(..)
                | ValueView::Num(_)
                | ValueView::Bool(_)
                | ValueView::Enum { .. }
                | ValueView::Mixin(..)
                | ValueView::Package(_)
                | ValueView::Nil
        ) && !Self::key_is_code(&index)
        {
            return Ok(index);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return Ok(index);
        };
        let Some(storage) = attributes
            .as_map()
            .get(crate::symbol::wk::hash_storage())
            .cloned()
        else {
            return Ok(index);
        };
        if self.has_user_method_including_role(class_name.as_str(), "AT-KEY") {
            return Ok(index);
        }
        let args = [index];
        let read = self.storage_key_args(&storage, "AT-KEY", &args)?;
        Ok(read[0].clone())
    }

    /// The key argument of an associative method (`AT-KEY`, ...) on a
    /// plain hash, coerced as [`Self::hash_key_through_user_str`] does.
    // Cost: O(1) unless the single argument is an instance, then as above.
    pub(crate) fn coerce_assoc_key_arg(
        &mut self,
        target: &Value,
        method: &str,
        args: &mut [Value],
    ) -> Result<(), RuntimeError> {
        let key_args = match method {
            "AT-KEY" | "EXISTS-KEY" | "DELETE-KEY" => 1,
            "ASSIGN-KEY" | "BIND-KEY" => 2,
            _ => return Ok(()),
        };
        if args.len() == key_args
            && (Self::key_is_code(&args[0])
                || matches!(
                    args[0].view(),
                    ValueView::Instance { .. } | ValueView::Mixin(..)
                ))
        {
            let key = std::mem::replace(&mut args[0], Value::NIL);
            args[0] = self.hash_key_through_user_str(target, key)?;
        }
        Ok(())
    }
}
