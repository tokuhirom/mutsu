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
        if !Self::key_runs_str(&index) || !holds_str_keys(target) {
            return Ok(index);
        }
        let word = self.plain_hash_key(&index)?;
        let probe = target.deref_container();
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
    // Cost: O(1) for a key that is no instance and has no role mixed in; for
    // an instance one memoized `has_user_method` probe plus the user `Str` call.
    pub(crate) fn hash_key_through_user_str(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        // `%h{*-1}`, `%h{&say}` and `%h{$block}` call no code: the key is the code object's `.Str`, its
        // name (or an empty string) and a warning.
        if Self::key_is_code(&index) && holds_str_keys(target) {
            return Ok(Value::str(self.plain_hash_key(&index)?));
        }
        if let ValueView::Mixin(inner, _) = index.view() {
            let word = if !holds_str_keys(target) {
                None
            } else if crate::vm::vm_comparison_order_ops::is_allomorph(&index) {
                Some(index.to_string_value())
            } else {
                match inner.view() {
                    // A `Str` is the key as it is, whatever is mixed in.
                    ValueView::Str(_) => Some(inner.to_string_value()),
                    ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Rat(..)
                    | ValueView::Num(_)
                    | ValueView::Bool(_)
                    | ValueView::Enum { .. }
                    | ValueView::Mixin(..) => {
                        let word =
                            self.try_compiled_method_or_interpret(index.clone(), "Str", vec![])?;
                        Some(word.to_string_value())
                    }
                    _ => None,
                }
            };
            return Ok(word.map_or(index, Value::str));
        }
        let ValueView::Instance { class_name, .. } = index.view() else {
            return Ok(index);
        };
        let class = class_name.resolve();
        if !holds_str_keys(target) || !self.has_user_method(&class, "Str") {
            return Ok(index);
        }
        self.try_compiled_method_or_interpret(index, "Str", vec![])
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
            _ => self.hash_key_through_user_str(storage, key)?,
        };
        let mut read = Vec::with_capacity(args.len());
        read.push(word);
        read.extend_from_slice(rest);
        Ok(std::borrow::Cow::Owned(read))
    }

    /// `index` as the `Str` the hash behind `target` stores, when `target` is
    /// an instance of an `is Hash` class that has no `AT-KEY` of its own
    /// (`$h{7}`, `$h{7.0}`); any other index is handed back.
    // Cost: O(1) unless `index` is a number or an enum value; then O(d),
    // d = the class's MRO.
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
        ) {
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
