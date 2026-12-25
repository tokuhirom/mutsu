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

use crate::ast::ParamDef;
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

/// A *named* slurpy is always `%`-sigiled (`*%foo` or `**%foo`). A
/// double-star slurpy on an `@`-sigiled param (`**@values`) is a
/// slip-preserving slurpy POSITIONAL, not a named one, so it must NOT
/// suppress the implicit `*%_` every method otherwise gets — else `%_`
/// stays `Any` and `self.bless(|%_)` splats a stray `Any` positional
/// into `TWEAK`/`BUILD` (raku: `%_` is always an empty Hash here).
///
/// A capture (`|c`, a bare `|`) takes the named arguments as well.
fn has_explicit_named_slurpy(param_defs: &[ParamDef]) -> bool {
    param_defs.iter().any(|pd| {
        let is_capture = !pd.onearg && (pd.name == "_capture" || pd.sigilless);
        pd.slurpy && (is_capture || pd.name.starts_with('%'))
    })
}

/// A `|c` takes the named arguments too, so a signature with one gets no
/// implicit `*%_`.
// Cost: O(1).
fn is_capture(pd: &ParamDef) -> bool {
    pd.slurpy && !pd.onearg && (pd.name == "_capture" || pd.sigilless)
}

/// The implicit `*%_` slurpy every non-`is hidden` method signature gets
/// unless the declaration already has an explicit named slurpy.
pub fn implicit_method_named_slurpy_param() -> ParamDef {
    ParamDef {
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        spans: Default::default(),
        trait_host: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: "%_".to_string(),
        default: None,
        multi_invocant: true,
        required: false,
        named: false,
        named_alias: false,
        slurpy: true,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: false,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

/// The full effective parameter list a method body sees: the declared
/// `param_defs` plus the implicit `*%_` slurpy, unless the class is `is
/// hidden` or the declaration already names an explicit named slurpy.
pub fn effective_method_param_defs(
    param_defs: &[ParamDef],
    class_is_hidden: bool,
) -> Vec<ParamDef> {
    let mut defs = param_defs.to_vec();
    if !class_is_hidden && !has_explicit_named_slurpy(&defs) && !defs.iter().any(is_capture) {
        defs.push(implicit_method_named_slurpy_param());
    }
    defs
}

pub use crate::ast::implicit_args::auto_signature_uses;
