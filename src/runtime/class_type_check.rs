//! `Metamodel::Primitives.configure_type_checking` on an ordinary class.
//!
//! A type made by `Metamodel::Primitives.create_type` keeps its type-check
//! configuration on its `CustomTypeData`. A class declared with `class`
//! keeps it here, keyed by name: the cache of types its instances are
//! (`:authoritative` makes it the whole answer), and `:call_accepts`, which
//! hands a nominal check *against* the class to its HOW's `accepts_type`.
//! JSONHound's `Either` relies on the latter: a parameter typed
//! `Either[Int, Str]` binds any defined value nominally, and the `where`
//! the parameterized instance puts beside it does the real check.

use crate::value::{Value, ValueView};

use super::Interpreter;

/// One class's `configure_type_checking` settings.
#[derive(Debug, Clone, Default)]
pub(crate) struct ClassTypeCheck {
    /// The types an instance of the class is, as given.
    pub(crate) cache: Option<Vec<Value>>,
    /// The cache is the whole answer: no fallback to the class's MRO.
    pub(crate) authoritative: bool,
    /// A check against the class calls `HOW.accepts_type(class, value)`.
    pub(crate) call_accepts: bool,
}

impl Interpreter {

    /// The answer a configured class gives for `value` against `constraint`,
    /// or `None` when no configuration applies and the ordinary check decides.
    // Cost: O(1) with no configured class; else O(c), c = the cache's length,
    // plus one `accepts_type` call for a `:call_accepts` class.
    pub(crate) fn configured_class_type_check(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> Option<bool> {
        if self.types.class_type_checks.is_empty() {
            return None;
        }
        if let Some(config) = self.types.class_type_checks.get(constraint)
            && config.call_accepts
        {
            let class = Value::package(crate::symbol::Symbol::intern(constraint));
            let answer = self
                .try_compiled_method_or_interpret(class, "^accepts_type", vec![value.clone()])
                .map(|v| v.truthy())
                .unwrap_or(false);
            return Some(answer);
        }
        let ValueView::Instance { class_name, .. } = value.view() else {
            return None;
        };
        let config = self.types.class_type_checks.get(class_name.as_str())?;
        let cache = config.cache.as_ref()?;
        if cache.iter().any(|t| match t.view() {
            ValueView::Package(name) => name.as_str() == constraint,
            _ => false,
        }) {
            return Some(true);
        }
        config.authoritative.then_some(false)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Record `configure_type_checking` for a declared class.
    // Cost: O(1).
    pub(super) fn configure_class_type_checking(&mut self, class_name: String, config: ClassTypeCheck) {
        self.class_type_checks.insert(class_name, config);
        self.registry_mut().bump_method_generation();
    }
}
