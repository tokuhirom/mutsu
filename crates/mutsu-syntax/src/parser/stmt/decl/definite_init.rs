//! X::Syntax::Variable::MissingInitializer: a scalar of a definite type
//! (`my Int:D $x;`) has no value to start with, which is a compile error
//! wherever it stands, also in code that never runs (#24318).

use super::my_decl::MyDeclState;
use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::parser::parse_result::PError;
use crate::parser::stmt::simple::{current_variables_pragma, is_routine_type_capture};
use crate::symbol::Symbol;
use crate::type_smiley::strip_type_smiley;

/// Refuse the declaration `state`, which has no initializer, when its type is
/// definite as written or by `use variables :D`; `at` starts at its name.
// Cost: O(t + d), t = length of the type name, d = nested scopes.
pub(super) fn require_initializer(state: &MyDeclState, at: &str) -> Result<(), PError> {
    if !at.starts_with('$')
        // A constrained variable is of an anonymous subset, which may be undefined.
        || state.where_constraint.is_some()
        || state.custom_traits.iter().any(|(name, _)| name == "default")
    {
        return Ok(());
    }
    let written = match state.type_constraint.as_deref() {
        Some(written) => written,
        // `use variables` types an untyped lexical variable as `Any`.
        None if !state.is_our => "Any",
        None => return Ok(()),
    };
    if written.starts_with("::") || is_type_capture(strip_type_smiley(written)) {
        return Ok(());
    }
    let (shown, implicit) = if is_definite(written) {
        (written.to_string(), None)
    } else if current_variables_pragma() == ":D"
        && strip_type_smiley(written) == written
        && !crate::native_types::is_native_type_name(written)
    {
        (
            format!("{}:D", written.replace("()", "(Any)")),
            Some(":D by pragma"),
        )
    } else {
        return Ok(());
    };
    Err(missing_initializer(&shown, implicit, at))
}

/// Whether `name` is `T` of `role R[::T]` or `sub f(::T $x)`, whose
/// definiteness is not known before the capture is bound.
// Cost: O(c), c = type captures in scope.
fn is_type_capture(name: &str) -> bool {
    super::super::class::role_decl::is_role_type_capture(name) || is_routine_type_capture(name)
}

/// Whether a variable of type `written` can only hold a definite value: it is
/// `Int:D`, or a coercion to one (`Int:D(Str)`). Rakudo lets `Int:D()` pass.
// Cost: O(t), t = length of the type name.
fn is_definite(written: &str) -> bool {
    written.ends_with(":D")
        || written.split_once('(').is_some_and(|(target, source)| {
            target.ends_with(":D") && !matches!(source, ")" | "Any)")
        })
}

// Cost: O(t), t = length of the type name.
fn missing_initializer(shown: &str, implicit: Option<&str>, at: &str) -> PError {
    let note = implicit.map_or(String::new(), |i| format!(" (implicit {i})"));
    let message =
        format!("Variable definition of type {shown}{note} needs to be given an initializer");
    let mut attrs = ErrAttrs::new();
    attrs.insert("type", ErrAttr::str(shown.to_string()));
    attrs.insert("what", ErrAttr::str("variable".to_string()));
    if let Some(implicit) = implicit {
        attrs.insert("implicit", ErrAttr::str(implicit.to_string()));
    }
    attrs.insert("message", ErrAttr::str(message.clone()));
    let exception = CompileError::make_instance(
        Symbol::intern("X::Syntax::Variable::MissingInitializer"),
        attrs,
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}
