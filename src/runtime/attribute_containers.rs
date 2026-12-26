//! The containers `Attribute.container` answered, one per attribute.

use super::type_state::TypeState;
use crate::value::{Value, ValueView};
use std::collections::HashMap;

/// `Attribute.container` by the attribute's owner and name.
pub(crate) type AttributeContainers = HashMap<(String, String), Value>;

impl TypeState {
    /// The container already made for the attribute `name` of `owner`.
    // Cost: O(1) expected.
    pub(crate) fn attribute_container(&self, owner: &str, name: &str) -> Option<Value> {
        if self.attribute_containers.is_empty() {
            return None;
        }
        self.attribute_containers
            .get(&(owner.to_string(), name.to_string()))
            .cloned()
    }

    // Cost: O(1) expected.
    pub(crate) fn remember_attribute_container(
        &mut self,
        owner: String,
        name: String,
        container: Value,
    ) {
        self.attribute_containers.insert((owner, name), container);
    }

    /// For the container of an attribute (or its `.VAR`): the descriptor that
    /// stands for it as the operand of a `does`, tagged with the owner and the
    /// attribute's name, so that the role reaches the attribute of every
    /// instance (`apply_attribute_does_role_mixins`) and not this container
    /// alone. `None` for any other value.
    // Cost: O(1) in a program that never asks for an attribute's container;
    // else O(c), c = the containers asked for.
    pub(crate) fn attribute_container_descriptor(&self, value: &Value) -> Option<Value> {
        if self.attribute_containers.is_empty() {
            return None;
        }
        let ((owner, name), _) = self
            .attribute_containers
            .iter()
            .find(|(_, container)| is_container(value, container))?;
        let mut tags = HashMap::new();
        tags.insert(
            "__mutsu_attr_container_owner".to_string(),
            Value::str(owner.clone()),
        );
        tags.insert(
            "__mutsu_attr_container_name".to_string(),
            Value::str(name.clone()),
        );
        Some(Value::make_instance(crate::sym!("Scalar"), tags))
    }
}

/// Whether `value` is `container` itself, or the `.VAR` view of it.
// Cost: O(1).
fn is_container(value: &Value, container: &Value) -> bool {
    match (value.view(), container.view()) {
        (
            ValueView::ContainerRef(a) | ValueView::ContainerView(a),
            ValueView::ContainerRef(b),
        ) => crate::gc::Gc::ptr_eq(&a, &b),
        _ => crate::value::identity::same_aggregate_node(value, container),
    }
}
