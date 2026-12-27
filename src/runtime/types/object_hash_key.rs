//! Key constraints are checked before any object-hash store changes its map.

use super::*;

impl Interpreter {
    /// Apply the key parameter's constraint from the hash itself. A hash with
    /// string keys takes the `.Str` of an undefined or code key, which warns.
    // Cost: O(T + k), T = matching/coercion cost, k = constraint spelling length.
    pub(crate) fn prepare_hash_key_arg(
        &mut self,
        hash: &Value,
        key: Value,
    ) -> Result<Value, RuntimeError> {
        let hash = hash.deref_container();
        match self.hash_key_type(hash.descalarize()) {
            Some(constraint) => self.prepare_object_hash_key(&constraint, key),
            None if Self::key_runs_str(&key)
                && matches!(hash.descalarize().view(), ValueView::Hash(data)
                    if !data.has_typed_keys()) =>
            {
                Ok(Value::str(self.plain_hash_key(&key)?))
            }
            None => Ok(key),
        }
    }

    // Cost: O(k + T), k = constraint spelling length, T = matching/coercion cost.
    pub(crate) fn prepare_object_hash_key(
        &mut self,
        constraint: &str,
        key: Value,
    ) -> Result<Value, RuntimeError> {
        if constraint == "Mu" {
            return Ok(key);
        }
        // A shaped hash's key spec (`Str;Int`, #19283) takes a key list.
        if constraint.contains(';') {
            return self.shaped_hash_single_key(constraint, &key, "assign to");
        }
        let key = self.coerce_key_for_constraint(constraint, key)?;
        if !self.declared_type_matches(constraint, &key) {
            return Err(self.typecheck_binding_parameter_failure("key", constraint, &key));
        }
        Ok(key)
    }

    /// Refuse `key`, already coerced, when it is none of the type the keys of
    /// `hash` have. A shaped hash and one with string keys take any key here.
    // Cost: O(k + T), T = matching cost, k = constraint spelling length.
    pub(crate) fn require_hash_key_type(
        &mut self,
        hash: &crate::value::HashData,
        key: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(constraint) = hash.key_type.as_deref() else {
            return Ok(());
        };
        if matches!(constraint, "Mu" | "Any") || constraint.contains(';') {
            return Ok(());
        }
        let key = key.deref_container();
        if constraint.ends_with(')') || self.declared_type_matches(constraint, &key) {
            return Ok(());
        }
        Err(self.typecheck_binding_parameter_failure("key", constraint, &key))
    }

    /// The subscript `index` of the hash `target` with each key made what a
    /// coercion key type wants (`my %h{Str()}; %h{1}` names the entry `"1"`).
    /// Any other subscript is answered as it is.
    // Cost: O(1) for a hash without a coercion key type; else one coercion per
    // key.
    pub(crate) fn coerced_hash_index(
        &mut self,
        target: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        let constraint = match target.deref_container().descalarize().view() {
            ValueView::Hash(data) => match &data.key_type {
                Some(key_type) if key_type.ends_with(')') && !key_type.contains(';') => {
                    key_type.clone()
                }
                _ => return Ok(index),
            },
            _ => return Ok(index),
        };
        match index.view() {
            ValueView::Whatever | ValueView::Nil | ValueView::Sub(..) => Ok(index),
            ValueView::Array(keys, kind) if !kind.is_itemized() => {
                let keys = keys
                    .iter()
                    .map(|key| self.coerce_key_for_constraint(&constraint, key.deref_container()))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Value::array(keys))
            }
            _ => self.coerce_key_for_constraint(&constraint, index.deref_container()),
        }
    }

    /// Shared coercion for object-hash and QuantHash key stores. QuantHash
    /// keeps its own validation because numeric allomorphs satisfy its keys.
    // Cost: O(k + T), k = constraint spelling length, T = matching/coercion cost.
    pub(crate) fn coerce_key_for_constraint(
        &mut self,
        constraint: &str,
        key: Value,
    ) -> Result<Value, RuntimeError> {
        // Parentheses in an inline subset belong to its predicate, not to a
        // coercion type. The ordinary matcher resolves and caches the subset.
        if constraint.trim_start().starts_with("subset ::") {
            return Ok(key);
        }
        let coercion = self.types.coercion_of(constraint);
        let constraint = coercion.as_deref().unwrap_or(constraint);
        if let Some((target, _)) = parse_coercion_type(constraint)
            && !self.type_matches_value(target, &key)
        {
            let bare = strip_type_smiley(target).0;
            if matches!(bare, "Int" | "UInt" | "Num" | "Rat" | "FatRat" | "Real" | "Numeric" | "Complex") {
                crate::runtime::utils::check_str_numeric(&key)?;
            }
            let coerced = self.try_coerce_value_for_constraint(constraint, key)?;
            // The method answered `fail "..."`.
            return match self.failure_to_runtime_error_if_unhandled(&coerced) {
                Some(error) => Err(error),
                None => Ok(coerced),
            };
        }
        Ok(key)
    }
}
