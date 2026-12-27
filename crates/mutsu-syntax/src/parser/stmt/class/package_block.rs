use super::*;
use crate::ast::Stmt;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::{keyword, package_body_block};
use crate::symbol::Symbol;

/// Parse `package` declaration.
pub fn package_decl(input: &str) -> PResult<'_, Stmt> {
    package_decl_with_scope(input, false)
}

/// A `package P { ... }` statement, with the modifiers on its last line.
pub fn package_stmt(input: &str) -> PResult<'_, Stmt> {
    with_modifiers(package_decl(input)?)
}

/// A `module M { ... }` statement, with the modifiers on its last line.
pub fn module_stmt(input: &str) -> PResult<'_, Stmt> {
    with_modifiers(super::grammar_module::module_decl(input)?)
}

/// `module M { ... } if $x`: a modifier on the line of the closing brace; a
/// keyword on a later line starts a statement of its own.
// Cost: O(w) without a modifier, w = the whitespace after the body.
fn with_modifiers((rest, stmt): (&str, Stmt)) -> PResult<'_, Stmt> {
    let (next, _) = ws(rest)?;
    let same_line = !rest[..rest.len() - next.len()].contains(['\n', '\r']);
    if same_line && crate::parser::stmt::modifier::is_stmt_modifier_keyword(next) {
        return crate::parser::stmt::modifier::parse_statement_modifier(rest, stmt);
    }
    // `package P { ... }, 5` is a list: the declaration is its first term.
    if same_line && next.starts_with(',') {
        return Err(PError::expected("the end of a declaration"));
    }
    Ok((rest, stmt))
}

/// Parse `my package` declaration (lexically scoped).
pub fn package_decl_my(input: &str) -> PResult<'_, Stmt> {
    package_decl_with_scope(input, true)
}

pub fn package_decl_with_scope(input: &str, is_my: bool) -> PResult<'_, Stmt> {
    let header =
        keyword("package", input).ok_or_else(|| PError::expected("package declaration"))?;
    let rest = header;
    let (rest, (name, name_span, is_anon)) = super::package_syntax::package_name_or_anon(
        rest,
        crate::anon_names::next_anon_package_name,
    )?;
    let (rest, adverbs) = parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, mut traits) = super::package_traits::parse_package_is_traits(rest)?;
    super::package_syntax::require_definition(header, rest, "package")?;
    super::package_syntax::require_block(rest, "package")?;
    super::super::simple::note_type_traits(&traits.custom, std::iter::empty());
    // The body, too, can name the package (`package Q { say (Q, 1) }`).
    if !is_anon {
        super::super::simple::register_user_type(&name);
    }
    let block_start = rest;
    let (rest, mut body) = {
        let _pkg = super::super::simple::push_package_path(
            &name,
            super::super::simple::PackageBody::Package,
        );
        package_body_block(rest)?
    };
    let spans = crate::parser::stmt::sub::package_spans(name_span, block_start, rest, &body);
    crate::ast::routine_trait::attach(&mut body, traits.source);
    super::take_package_also(&mut body, &mut traits.custom);
    let declaration = Stmt::Package {
        name: Symbol::intern(&name),
        body,
        kind: crate::ast::PackageKind::Package,
        custom_traits: traits.custom,
        is_unit: false,
        is_my,
        decl_id: crate::ast::next_class_decl_id(),
        spans,
    };
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_package_header(
            declaration,
            &name,
            crate::ast::package_header::Header {
                adverbs,
                export_tags: traits.export_tags,
            },
        ),
    ))
}
