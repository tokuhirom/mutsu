//! The parameters a method body sees beyond the declared ones: the implicit
//! `*%_` of its signature.

use super::ParamDef;

/// A *named* slurpy is always `%`-sigiled (`*%foo` or `**%foo`). A
/// double-star slurpy on an `@`-sigiled param (`**@values`) is a
/// slip-preserving slurpy POSITIONAL, not a named one, so it must NOT
/// suppress the implicit `*%_` every method otherwise gets — else `%_`
/// stays `Any` and `self.bless(|%_)` splats a stray `Any` positional
/// into `TWEAK`/`BUILD` (raku: `%_` is always an empty Hash here).
/// A capture (`|c`) takes the named arguments itself.
fn has_explicit_named_slurpy(param_defs: &[ParamDef]) -> bool {
    param_defs
        .iter()
        .any(|pd| pd.slurpy && (pd.name.starts_with('%') || is_capture_param(pd)))
}

/// Whether `p` is a capture parameter (`|c`, `|`).
// Cost: O(1).
pub fn is_capture_param(p: &ParamDef) -> bool {
    p.slurpy && !p.onearg && (p.name == "_capture" || p.sigilless)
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
    if !class_is_hidden && !has_explicit_named_slurpy(&defs) && !defs.iter().any(is_capture_param) {
        defs.push(implicit_method_named_slurpy_param());
    }
    defs
}
