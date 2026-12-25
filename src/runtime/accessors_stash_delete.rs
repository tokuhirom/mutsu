//! `Pkg::<$x>:delete`: taking a symbol out of a package's stash (#23575).
//!
//! mutsu has no stash object that owns a package's symbols: a stash is built
//! from the env, the `our` store, the routine registry and the type tables.
//! A deleted symbol is therefore recorded in the `our` table
//! (`OurVarTable::deleted_members`), which every build and keyed read
//! consults, and a variable is also dropped from the stores `$Pkg::x` reads.
//! The package's own code keeps what it declared: a routine still calls and
//! names it lexically, as in rakudo. Storing to the symbol brings it back.
use super::*;

impl Interpreter {
    /// The answer of `target{index}:delete` when `target` is a stash; `None`
    /// for any other value.
    // Cost: O(k * d), k = keys of the subscript, d = the cost of
    // `delete_stash_symbol`.
    pub(crate) fn delete_from_stash(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let stash = target.deref_container();
        let stash = stash.descalarize();
        if matches!(stash.view(), ValueView::Hash(map) if map.declared_type.as_deref() == Some("PseudoStash"))
        {
            return Some(Err(pseudo_stash_refusal()));
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = stash.view()
        else {
            return None;
        };
        if !crate::value::types::is_stash_class_name(class_name.as_str()) {
            return None;
        }
        // A `Stash.new` names no package: it is the hash it holds.
        let package = attributes.as_map().get("name")?.to_string_value();
        if class_name == crate::sym!("PseudoStash") {
            return Some(Err(pseudo_stash_refusal()));
        }
        let keys: Option<Vec<Value>> = match index.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                Some(items.iter().cloned().collect())
            }
            ValueView::Seq(_) | ValueView::Slip(_) => {
                Some(crate::runtime::utils::value_to_list(index))
            }
            _ => None,
        };
        let remove = |vm: &mut Self, key: &Value| {
            let key = key.to_string_value();
            let removed = vm.delete_stash_symbol(&package, &key);
            attributes.with_map_mut(|attrs| {
                let Some(symbols) = attrs.get("symbols") else {
                    return;
                };
                let ValueView::Hash(map) = symbols.view() else {
                    return;
                };
                if map.contains_key(key.as_str()) {
                    let rest: crate::value::ValueMap = map
                        .iter()
                        .filter(|(name, _)| **name != key)
                        .map(|(name, value)| (name.clone(), value.clone()))
                        .collect();
                    attrs.insert("symbols".to_string(), Value::hash_bare_values(rest));
                }
            });
            removed
        };
        Some(Ok(match keys {
            Some(keys) => Value::array(keys.iter().map(|key| remove(self, key)).collect()),
            None => remove(self, index),
        }))
    }

    /// Take `key` out of the stash of `package` and answer the value it had,
    /// `Any` when there was none.
    // Cost: a keyed stash read (`package_stash_symbol`; a whole build for a key
    // it does not answer) plus O(|name|) table writes.
    fn delete_stash_symbol(&mut self, package: &str, key: &str) -> Value {
        if let Some(value) = self
            .lexicals
            .our_table_take_literal_member(&Self::normalize_stash_package(package), key)
        {
            return value.into_deref();
        }
        self.materialize_all_pending();
        let found = match self.package_stash_symbol(package, key) {
            Some(found) => found,
            None => {
                let stash = self.package_stash_value(package);
                Self::stash_entries(&stash)
                    .into_iter()
                    .find(|(name, _)| name == key)
                    .map(|(_, value)| value)
            }
        };
        let Some(value) = found else {
            return Value::package(crate::sym!("Any"));
        };
        let package = Self::normalize_stash_package(package);
        let (sigil, bare) = match key.as_bytes().first() {
            Some(b'$') => ("", &key[1..]),
            Some(b'@' | b'%' | b'&') => key.split_at(1),
            _ => ("", key),
        };
        let qualified = Self::qualify_stash_name(&package, bare);
        let store_key = format!("{sigil}{qualified}");
        let is_variable = key.starts_with(['$', '@', '%']);
        self.lexicals
            .our_table_delete_member(&package, key, is_variable.then_some(store_key.as_str()));
        if package == "PROCESS" {
            // `$PROCESS::x` is what `$*x` finds last.
            let dynamic = format!("{sigil}*{bare}");
            self.lexicals.process_dynamics.remove(&dynamic);
            self.env_mut().remove(&dynamic);
            if sigil.is_empty() {
                self.env_mut().remove(&format!("${dynamic}"));
            }
        }
        // The root's variables are its mainline lexicals too, which stay.
        if is_variable && crate::qualified::is_qualified_str(&store_key) {
            self.env_mut().remove(&store_key);
        }
        value.into_deref()
    }

    /// `stash` without the symbols deleted from `package`.
    // Cost: O(1) while nothing was ever deleted; otherwise O(s), s = the
    // stash's symbols.
    pub(super) fn without_deleted_members(&self, package: &str, stash: Value) -> Value {
        if !self.lexicals.our_table().has_deleted_members() {
            return stash;
        }
        if let ValueView::Instance { attributes, .. } = stash.view() {
            let package = Self::normalize_stash_package(package);
            attributes.with_map_mut(|attrs| {
                let Some(ValueView::Hash(map)) = attrs.get("symbols").map(Value::view) else {
                    return;
                };
                let table = self.lexicals.our_table();
                if map.keys().any(|key| table.member_deleted(&package, key)) {
                    let rest: crate::value::ValueMap = map
                        .iter()
                        .filter(|(key, _)| !table.member_deleted(&package, key))
                        .map(|(key, value)| (key.clone(), value.clone()))
                        .collect();
                    attrs.insert("symbols".to_string(), Value::hash_bare_values(rest));
                }
            });
        }
        stash
    }
}

// Cost: O(1).
fn pseudo_stash_refusal() -> RuntimeError {
    RuntimeError::new("Can not remove values from a PseudoStash")
}
