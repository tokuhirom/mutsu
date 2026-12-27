//! Which buckets the answer of a `classify`/`categorize` test names (#25115).
//!
//! The first answer says which kind of buckets there are. A list there, or for
//! `categorize` a list as its first category, names nested buckets, and every
//! later answer has to go as deep. The categories after the first one are free
//! to go to any depth.

use super::methods_signature_errors::make_x_immutable_error;
use super::*;

/// The items of the list `value`, or of the one that a container holds; `None`
/// for any other value. A Set is no such list.
// Cost: O(n), n = elements.
pub(super) fn list_items(value: &Value) -> Option<Vec<Value>> {
    let value = value.deref_container();
    let value = value.descalarize();
    match value.view() {
        ValueView::Array(items, ..) => Some(items.iter().cloned().collect()),
        ValueView::Seq(items) => Some(items.iter().cloned().collect()),
        ValueView::Slip(items) => Some(items.iter().cloned().collect()),
        ValueView::Hash(_) => Some(crate::runtime::utils::value_to_list_for_receiver(value)),
        _ if value.is_range() => Some(crate::runtime::utils::value_to_list(value)),
        _ => None,
    }
}

/// How deep the bucket at `path` lies: an answer that is no list is one level.
// Cost: O(n), n = elements of the list `path`.
fn depth(path: Option<&Value>) -> usize {
    path.and_then(list_items).map_or(1, |keys| keys.len())
}

/// The keys to the bucket that `path` names. They pass through an Array, in
/// which `Nil` becomes `Any`.
// Cost: O(n), n = elements of the list `path`.
fn nested_path(path: Value) -> Vec<Value> {
    match list_items(&path) {
        Some(keys) => keys
            .into_iter()
            .map(crate::builtins::method_table::nil_to_any)
            .collect(),
        None => vec![path.deref_container()],
    }
}

/// The error of an answer that names no bucket.
// Cost: O(1).
fn computed_value_error(message: String) -> RuntimeError {
    let attrs = HashMap::from([("message".to_string(), Value::str(message.clone()))]);
    let exception = Value::make_instance(crate::sym!("X::Invalid::ComputedValue"), attrs);
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(exception));
    err
}

/// The categories of one `categorize` answer.
// Cost: O(n), n = categories.
fn categories(answer: &Value) -> Option<Vec<Value>> {
    match answer.view() {
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            Some(crate::runtime::utils::value_to_list(answer))
        }
        _ => list_items(answer),
    }
}

/// The kind of the buckets, which the first answer decides.
pub(super) struct BucketPaths<'a> {
    /// `classify` or `categorize`.
    name: &'a str,
    /// The type of the QuantHash that counts the answers, which has no nested
    /// buckets.
    flat_type: Option<&'static str>,
    /// How deep the buckets lie, once an answer was seen; `None` inside for
    /// buckets that are not nested.
    levels: Option<Option<usize>>,
}

impl<'a> BucketPaths<'a> {
    /// The paths of one call of the method `name`.
    // Cost: O(1).
    pub(super) fn new(name: &'a str, flat_type: Option<&'static str>) -> Self {
        Self {
            name,
            flat_type,
            levels: None,
        }
    }

    /// The error of answers that lie at different depths.
    // Cost: O(1).
    fn mixed_levels(&self) -> RuntimeError {
        computed_value_error(format!(
            "mapper on {}-list computed to an item with different number of elements in it than previous items, which cannot be used because all values need to have the same number of elements. Mixed-level classification is not supported.",
            self.name
        ))
    }

    /// The error of a list as the key of a `flat_type`, which holds no buckets.
    // Cost: O(1).
    fn cannot_nest(&self, flat_type: &str) -> RuntimeError {
        let (item, kind) = if self.name == "categorize" {
            ("a nested", "categorization")
        } else {
            ("an", "classification")
        };
        computed_value_error(format!(
            "mapper on {}-list computed to {item} Iterable item, which cannot be used because {flat_type} cannot be nested and so does not support multi-level {kind}",
            self.name
        ))
    }

    /// Whether the buckets are nested, after the check that an answer whose
    /// (first) category is `leading` goes as deep as the ones before.
    // Cost: O(n), n = elements of the list `leading`.
    fn nested(&mut self, leading: Option<&Value>) -> Result<bool, RuntimeError> {
        let is_list = leading.is_some_and(|key| list_items(key).is_some());
        if is_list && let Some(flat_type) = self.flat_type {
            return Err(self.cannot_nest(flat_type));
        }
        match self.levels {
            None => self.levels = Some(is_list.then(|| depth(leading))),
            // `classify` takes an answer that is no list for one level.
            Some(Some(_)) if !is_list && self.name == "categorize" => {
                return Err(self.mixed_levels());
            }
            Some(Some(levels)) if depth(leading) != levels => return Err(self.mixed_levels()),
            Some(None) if is_list => return Err(self.mixed_levels()),
            Some(_) => {}
        }
        Ok(matches!(self.levels, Some(Some(_))))
    }

    /// The paths of keys to the buckets that `answer` names.
    // Cost: O(n), n = keys in the answer.
    pub(super) fn of(&mut self, answer: Value) -> Result<Vec<Vec<Value>>, RuntimeError> {
        if self.name != "categorize" {
            if !self.nested(Some(&answer))? {
                return Ok(vec![vec![answer.deref_container()]]);
            }
            let path = nested_path(answer);
            if path.is_empty() {
                let failure = super::utils::make_empty_array_failure_what("pop", "Array");
                Interpreter::unhandled_failure_error(&failure)?;
            }
            return Ok(vec![path]);
        }
        let Some(categories) = categories(&answer) else {
            self.nested(Some(&answer))?;
            return Ok(vec![vec![answer.deref_container()]]);
        };
        if self.nested(categories.first())? {
            return Ok(categories
                .into_iter()
                .map(nested_path)
                .filter(|path| !path.is_empty())
                .collect());
        }
        // The elements of an Array are items.
        let holds_items = matches!(
            answer.deref_container().descalarize().view(),
            ValueView::Array(_, kind) if kind.is_real_array()
        );
        categories
            .into_iter()
            .map(|key| {
                // A bare list is a slice of buckets, to which nothing can be
                // pushed.
                if !holds_items && !crate::runtime::utils::value_is_itemized_container(&key) && list_items(&key).is_some() {
                    return Err(make_x_immutable_error("push", "List"));
                }
                Ok(vec![key.deitemize_element()])
            })
            .collect()
    }
}
