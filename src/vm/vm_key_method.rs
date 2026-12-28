//! A key function that is one method call -- `*.name`, `{ .name }`,
//! `-> $x { $x.name }` -- as a built-in asks it of each element
//! (`.sort`, `.min`, `.max`, `.classify`, `.categorize`): the method is asked
//! directly where a generated accessor, a Pair's part or a method-table row
//! answers it, with no block call around it.

use super::*;
use crate::runtime::methods_collection_ops::sort;
use crate::symbol::Symbol;
use crate::value::{MethodSiteCaches, SubData};

/// The method of such a function, with the row its last scalar receiver found.
pub(crate) struct KeyMethod {
    name: Symbol,
    row: MethodSiteCaches,
}

impl KeyMethod {
    // Cost: O(1).
    pub(crate) fn new(name: &str) -> Self {
        Self {
            name: Symbol::intern(name),
            row: MethodSiteCaches::default(),
        }
    }
}

impl Interpreter {
    /// The method the key function `data` is a call of, if the function takes
    /// any argument and is not wrapped.
    // Cost: O(p), p = the function's parameters.
    pub(super) fn key_method_of(&self, data: &SubData) -> Option<KeyMethod> {
        self.source_answers_key(data)
            .then(|| sort::detect_simple_mapper_block(data))
            .flatten()
            .map(|name| KeyMethod::new(&name))
    }

    /// Whether the key function `data` answers the element itself (`{ $_ }`).
    // Cost: O(p + s), p = the function's parameters, s = its statements.
    pub(super) fn is_identity_key(&self, data: &SubData) -> bool {
        sort::is_identity_block(data) && self.source_answers_key(data)
    }

    /// Whether what the source of `data` says is all a call of it does.
    // Cost: O(p), p = the function's parameters.
    fn source_answers_key(&self, data: &SubData) -> bool {
        !self.has_wrap_chain(data) && sort::parameters_take_anything(data)
    }

    /// What `method` answers for `value` (no container), or `None` with nothing
    /// changed when the general method call has to run.
    // Cost: O(1) plus the row's handler.
    pub(crate) fn key_method_value(
        &mut self,
        method: &KeyMethod,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        self.try_plain_accessor_value(value, method.name)
            .or_else(|| self.trir_scalar_row_lane(&method.row, 1, 0, value, method.name))
            .or_else(|| self.pair_accessor_by_value(value, method.name))
    }
}
