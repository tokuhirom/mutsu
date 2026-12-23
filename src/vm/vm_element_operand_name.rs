//! The name of an element operand in a "Use of uninitialized value" warning:
//! `@a[7]` / `%h{'k'}` for an element the aggregate does not hold, the bare
//! aggregate for one it does, and `element` for an array no variable was
//! declared as (`$r[0]`, `@m[1][2]`), as rakudo's descriptors say (#23062).
use super::*;
use mutsu_core::operand_path::{self, OperandKey, OperandStep};

impl Interpreter {
    /// The name of the element the encoded path `path` leads to; `None` when
    /// it has no container (a `List`'s element) or its hash has no name.
    // Cost: O(d), d = subscripts of the path; no user code runs.
    pub(super) fn element_operand_name(&self, path: &str) -> Option<String> {
        let (root, steps) = operand_path::decode(path)?;
        self.element_name(root, &steps)
    }

    /// Name the topic after the element `source` tags it as (`given @a[0]`),
    /// when it is a type object, the only topic a warning names.
    // Cost: O(1) for any other topic; `element_name` otherwise.
    pub(super) fn note_element_topic(
        &mut self,
        topic: &Value,
        source: Option<&(String, Vec<(Value, bool)>)>,
    ) {
        let Some((root, indices)) = source else {
            return;
        };
        if !Self::operand_value(topic.clone()).is_package_value() {
            return;
        }
        let texts: Vec<_> = indices
            .iter()
            .map(|(index, positional)| {
                let text = match Self::operand_value(index.clone()).view() {
                    ValueView::Int(i) => Some(i.to_string()),
                    ValueView::Str(text) => Some(text.to_string()),
                    _ => None,
                };
                (*positional, text)
            })
            .collect();
        let steps: Vec<_> = texts
            .iter()
            .map(|(positional, text)| {
                let key = text
                    .as_deref()
                    .map_or(OperandKey::FromEnd, OperandKey::Literal);
                (*positional, key)
            })
            .collect();
        self.topic_state.topic_owner = self.element_name(root, &steps).map(Into::into);
    }

    /// The name of the element `steps` lead to from the variable `root`.
    // Cost: O(d), d = subscripts; no user code runs.
    fn element_name(&self, root: &str, steps: &[OperandStep<'_>]) -> Option<String> {
        let ((positional, key), parents) = steps.split_last()?;
        let mut aggregate = Self::operand_value(self.current_scalar(root));
        if aggregate.is_nil()
            && let Some(attribute) = self.read_self_attr_cell(root)
        {
            aggregate = Self::operand_value(attribute);
        }
        for (_, key) in parents {
            let next = match (aggregate.view(), self.operand_key_text(key)) {
                (ValueView::Hash(map), Some(key)) => map.get(key.as_str()).cloned(),
                (ValueView::Array(items, _), Some(key)) => key
                    .parse()
                    .ok()
                    .and_then(|at: usize| items.get(at).cloned()),
                // `[*-1]` is not walked: which element it is was computed.
                (_, None) => return None,
                _ => None,
            };
            aggregate = Self::operand_value(next.unwrap_or(Value::NIL));
        }
        let (base, exists) = match aggregate.view() {
            ValueView::Array(items, kind) => {
                if !kind.is_real_array() {
                    // A `List` element is a container only when the list was
                    // built from a variable (`($u, 1)`), whose name it has.
                    let at: usize = self.operand_key_text(key)?.parse().ok()?;
                    let ValueView::ContainerRef(cell) = items.get(at)?.view() else {
                        return None;
                    };
                    return cell.descriptor_name().map(|name| name.resolve());
                }
                let base = items.descriptor_name.as_deref().unwrap_or("element");
                let at = self.operand_key_text(key).and_then(|key| key.parse().ok());
                let exists = at.map_or(*key == OperandKey::FromEnd, |at: usize| at < items.len());
                (base.to_string(), exists)
            }
            ValueView::Hash(map) => {
                // A hash reached otherwise than by its own variable has a
                // name rakudo makes up (`%ANON_VAR_751`).
                let base = match map.descriptor_name.as_deref() {
                    Some(name) if parents.is_empty() => name,
                    None if parents.is_empty() && root.starts_with('%') => root,
                    _ => return None,
                };
                let exists = match self.operand_key_text(key) {
                    // An object hash stores its keys by identity.
                    Some(text) if map.key_type.is_some() => {
                        let held = ["Int", "Str"]
                            .iter()
                            .any(|of| map.contains_key(format!("{of}|{text}").as_str()));
                        if !held {
                            return Some(format!("element of {base}"));
                        }
                        true
                    }
                    Some(text) => map.contains_key(text.as_str()),
                    None => *key == OperandKey::FromEnd,
                };
                (base.to_string(), exists)
            }
            // A missing parent becomes an aggregate of the subscript's kind.
            ValueView::Nil | ValueView::Package(_) => ("element".to_string(), false),
            _ => return None,
        };
        if exists {
            return Some(base);
        }
        let key = self.operand_key_text(key)?;
        Some(if *positional {
            format!("{base}[{key}]")
        } else {
            format!("{base}{{'{key}'}}")
        })
    }

    /// `value` out of its containers.
    // Cost: O(1).
    fn operand_value(value: Value) -> Value {
        value.deref_container().descalarize().clone()
    }

    /// The text of a subscript's key, `None` for one that names no element.
    // Cost: O(|key|).
    fn operand_key_text(&self, key: &OperandKey<'_>) -> Option<String> {
        match key {
            OperandKey::Literal(text) => Some((*text).to_string()),
            OperandKey::Variable(name, offset) => {
                let value = Self::operand_value(self.current_scalar(name));
                match value.view() {
                    ValueView::Int(i) => Some(i.checked_add(*offset)?.to_string()),
                    ValueView::Str(text) if *offset == 0 => Some(text.to_string()),
                    _ => None,
                }
            }
            OperandKey::FromEnd => None,
        }
    }
}
