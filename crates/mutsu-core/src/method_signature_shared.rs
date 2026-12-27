//! Method-signature helpers shared by the runtime registration walkers
//! (`runtime/registration_class_body_method.rs`, `registration_role_method.rs`,
//! `registration_class_augment.rs`) and the main-pass compiler
//! (`compiler/helpers_method_body.rs`, ADR-0019 D3-8a).
//!
//! These functions compute the *effective* parameter list every method body
//! sees at runtime — the implicit `*%_`/`*@_` slurpies Raku adds to a method
//! signature — from pure AST inputs (no `&self`, no registry access). Moving
//! them here (out of `runtime::registration`/`runtime::methods_signature`,
//! where they were previously `Interpreter` associated functions reachable
//! only from `runtime::*`) gives the compiler and the runtime ONE
//! implementation to call instead of two independently-drifting copies —
//! the same pattern D2b established for `CompiledAttrDecl`.

use crate::value::Value;

/// Build an `X::Placeholder::Mainline` (`kind == "mainline"`) or
/// `X::Placeholder::Block` exception value for a placeholder variable used
/// where no signature-capable block can capture it. Shared by the compiler
/// sites of the mainline, `do`-block and class-body shapes.
pub fn placeholder_scope_error(kind: &str, placeholder: &str) -> Value {
    Value::from_compile_error(&crate::ast::compile_error::CompileError::placeholder_scope(
        kind,
        placeholder,
    ))
}

pub use crate::ast::implicit_args::auto_signature_uses;
pub use crate::ast::method_params::{
    effective_method_param_defs, implicit_method_named_slurpy_param,
};
