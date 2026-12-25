//! The `my enum`s a scope declares that the parse made, for a later
//! parse-time `BEGIN` of the scope (ADR-20414).
//!
//! rakudo makes an enum when it parses one, so a `BEGIN` after a `my enum`
//! reaches its type and its values. The parse registers such an enum's
//! shared part (its variants, under the name its run-time registration
//! uses) and records its names here, lexical to the scope that declares
//! them: the `BEGIN`'s run binds them, and the unit's env never sees them.

use super::*;
use crate::ast::EnumVariantForm;

/// Make `decl`, a statement the parser just finished, now when it is a
/// `my enum` the parse can make (see [`lexical_enum_name`]), and record its
/// type and value names in the innermost scope. Any other enum of a block or
/// a routine, and a `my` one the parse did not make, is recorded with no key:
/// its names hide an outer made enum's of the same name there.
// Cost: O(v), v = the enum's variants.
pub(in crate::parser) fn note_lexical_enum(decl: &Stmt) {
    let Stmt::EnumDecl {
        name,
        variants,
        is_my,
        ..
    } = decl
    else {
        return;
    };
    if !*is_my && !super::in_nested_scope() {
        // The program's top-level enum: `enum_composes_at_parse`.
        return;
    }
    let key = lexical_enum_name(decl)
        .and_then(|_| crate::compile_time_loader::register_lexical_enum(decl))
        .unwrap_or_default();
    let name = name.resolve();
    if !name.is_empty() {
        super::begin_scope_vars::note_composed_lexical_type(&name, key.clone());
    }
    SCOPES.with(|scopes| {
        if let Some(scope) = scopes.borrow_mut().last_mut() {
            let values = &mut scope.begin_scope_vars.enum_values;
            // Each value goes by its short name and by its name qualified
            // with the enum's (`G::q`), as rakudo installs both.
            let qualified: Vec<String> = variants
                .iter()
                .filter(|_| !name.is_empty())
                .map(|(variant, _)| format!("{name}::{variant}"))
                .collect();
            values.retain(|(known, _)| {
                !variants.iter().any(|(variant, _)| variant == known) && !qualified.contains(known)
            });
            values.extend(
                variants
                    .iter()
                    .map(|(variant, _)| (variant.clone(), key.clone())),
            );
            values.extend(qualified.into_iter().map(|q| (q, key.clone())));
        }
    });
}

/// The name of `decl` when it is a `my enum` the parse makes: named and
/// unqualified, outside any package, with auto-numbered or literal integer
/// or string values, no base type, no role and not exported, so its content
/// is known without running code. The program's parse only (the loader
/// checks that).
// TODO: an enum with computed values, a base type or a role, and one in a
// package body.
// Cost: O(v), v = the enum's variants.
fn lexical_enum_name(decl: &Stmt) -> Option<String> {
    let Stmt::EnumDecl {
        name,
        variants,
        variant_form,
        is_export: false,
        is_my: true,
        base_type: None,
        roles,
        custom_traits,
        ..
    } = decl
    else {
        return None;
    };
    let name = name.resolve();
    let plain = !name.is_empty()
        && !crate::qualified::is_qualified_str(&name)
        && roles.is_empty()
        && custom_traits.is_empty()
        && !matches!(variant_form, EnumVariantForm::Computed)
        && variants.iter().all(|(variant, value)| {
            variant != "__DYNAMIC__"
                && value.as_ref().is_none_or(|value| {
                    matches!(
                        value,
                        crate::ast::Expr::Literal(literal)
                            if matches!(
                                literal.view(),
                                crate::ast::LitView::Int(_)
                                    | crate::ast::LitView::Str(_)
                                    | crate::ast::LitView::Bool(_)
                            )
                    )
                })
        });
    let placed = !super::in_package_body()
        && super::statement_package().is_none()
        && !crate::parser::in_fragment_parse()
        && !super::begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get);
    (plain && placed).then_some(name.to_string())
}

/// The values of the `my enum`s the parse made that the open scopes make
/// visible at the parse position, by name, each with its enum's registry
/// key. The innermost scope that binds a name decides, as for
/// [`super::begin_scope_vars::scope_lexical_types`].
// Cost: O(n), n = names the open scopes bind.
pub(in crate::parser) fn scope_lexical_enum_values() -> Vec<(String, String)> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let mut seen = rustc_hash::FxHashSet::default();
        let mut out = Vec::new();
        for scope in scopes.iter().rev() {
            for (name, key) in scope.begin_scope_vars.enum_values.iter().rev() {
                // A qualified one (`G::q`) is hidden by a nearer scope's own
                // `G`, as its short type name is.
                let hidden_type = name
                    .rsplit_once("::")
                    .is_some_and(|(type_name, _)| seen.contains(type_name));
                // An empty key is an enum the parse did not make.
                if seen.insert(name.clone()) && !key.is_empty() && !hidden_type {
                    out.push((name.clone(), key.clone()));
                }
            }
            for name in scope
                .begin_scope_vars
                .type_names()
                .chain(scope.bound_names())
            {
                seen.insert(name.clone());
            }
        }
        out
    })
}
