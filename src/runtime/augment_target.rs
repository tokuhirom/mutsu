//! What an `augment` names: the type it extends, or the error rakudo's
//! compiler answers when there is none or it is closed (#25235).

use super::*;
use crate::ast::AugmentKind;

/// The names of core types that are closed though no table of mutsu calls them
/// roles: a subset, roles modelled as classes, and the reference types.
const CLOSED_CORE_TYPES: &[&str] = &[
    "UInt",
    "Distribution",
    "Distribution::Locally",
    "Encoding",
    "ParallelSequence",
    "SignedBlob",
    "UnsignedBlob",
    "IO",
    "IO::Socket",
    "CompUnit::PrecompilationRepository",
    "CompUnit::PrecompilationUnit",
    "CompUnit::Repository",
    "CompUnit::Repository::Installable",
    "CompUnit::Repository::Locally",
    "X::Comp",
    "X::Control",
    "X::IO",
    "X::MOP",
    "X::OS",
    "X::Pod",
    "X::Proc::Async",
    "X::Syntax",
    "X::Temporal",
    "X::Trait",
    "X::Wrapper",
    "RakuAST",
];

/// Whether the core type `name` is one no `augment` reaches: a role, a subset
/// or a native type.
// Cost: O(k), k = the closed core types.
fn is_closed_core_type(name: &str) -> bool {
    crate::runtime::types::is_builtin_role_name(name)
        || CLOSED_CORE_TYPES.contains(&name)
        // `array` is a class of the core, not a native type.
        || (crate::native_types::is_native_type_name(name) && name != "array")
        || crate::known_types::buf_type_alias(name).is_some()
}

impl Interpreter {
    /// The registry key of the type `augment KIND name` extends.
    // Cost: the lookups of `resolve_bare_type_name` and `resolve_enum_type_key`,
    // plus O(k), k = the closed core types.
    pub(crate) fn augment_target(
        &self,
        kind: AugmentKind,
        name: &str,
    ) -> Result<String, RuntimeError> {
        // The type a constant holds goes by the constant's name too.
        let held = || match self.type_name_binding(name)?.view() {
            ValueView::Package(held) => Some(held.resolve()),
            _ => None,
        };
        let key = self
            .resolve_bare_type_name(name)
            .or_else(|| self.resolve_enum_type_key(name))
            .or_else(held)
            .unwrap_or_else(|| name.to_string());
        let (is_class, is_closed) = {
            let registry = self.types.registry();
            let closed = registry.roles.contains_key(&key) || registry.subsets.contains_key(&key);
            let declared =
                registry.classes.contains_key(&key) || registry.enum_types.contains_key(&key);
            (declared && !closed, closed)
        };
        let is_core = !is_class
            && !is_closed
            && (crate::known_types::is_known_type_constraint(&key)
                || crate::known_compound_types::is_known_compound_type(&key)
                || crate::builtin_types::catalog::builtin_type_info(&key).is_some());
        // A class of the core that is registered is no core role's pun.
        if (is_class || is_core) && !is_closed_core_type(&key) {
            return match kind {
                AugmentKind::Role if is_class => {
                    let mut attrs = crate::value::ValueMap::default();
                    attrs.insert(
                        "message".to_string(),
                        Value::str(format!("Redeclaration of symbol '{name}'.")),
                    );
                    attrs.insert("symbol".to_string(), Value::str_from(name));
                    Err(RuntimeError::typed("X::Redeclaration", attrs))
                }
                AugmentKind::Role => Err(closed_type_error(name)),
                _ => Ok(key),
            };
        }
        let exists = is_class
            || is_closed
            || is_core
            || is_closed_core_type(&key)
            || self.types.registry().package_kinds.contains_key(&key)
            || self.package_namespace_exists(&key);
        Err(if exists {
            closed_type_error(name)
        } else {
            no_such_type_error(kind, name)
        })
    }

    /// `err`, which refused an `augment`, as the compile-time error it is: it
    /// ends the compile, so no `CATCH` of the program sees it, and its report
    /// has the heading of one.
    // Cost: O(1), plus a role mixin for a class that does not do `X::Comp`.
    pub(crate) fn augment_refusal(&mut self, mut err: RuntimeError) -> RuntimeError {
        if err.control.is_some() || err.code().is_some() {
            return err;
        }
        let exception = err.exception_value();
        if let ValueView::Instance { attributes, .. } = exception.view() {
            attributes.store_through_container("is-compile-time", Value::TRUE);
        }
        err.exception = Some(Box::new(exception));
        if err.line().is_none() {
            err.set_line(self.current_source_line().and_then(|line| usize::try_from(line).ok()));
        }
        let source = crate::unit_source_text::innermost_source();
        let err = super::type_name_place::place_type_name(err, source.as_deref());
        let mut err = self.use_error_as_compile_time(err);
        err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
        err.cold
            .get_or_insert_with(Default::default)
            .declaration_error = true;
        err
    }
}

/// `X::Syntax::Augment::Illegal`: `name` is a type that cannot be extended.
// Cost: O(1).
fn closed_type_error(name: &str) -> RuntimeError {
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str(format!("Cannot augment {name} because it is closed")),
    );
    attrs.insert("package".to_string(), Value::str_from(name));
    RuntimeError::typed("X::Syntax::Augment::Illegal", attrs)
}

/// `X::Augment::NoSuchType`: no type `name` is declared.
// Cost: O(1).
fn no_such_type_error(kind: AugmentKind, name: &str) -> RuntimeError {
    let word = kind.word();
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "You tried to augment {word} {name}, but it does not exist"
        )),
    );
    attrs.insert("package-kind".to_string(), Value::str_from(word));
    attrs.insert("package".to_string(), Value::str_from(name));
    RuntimeError::typed("X::Augment::NoSuchType", attrs)
}
