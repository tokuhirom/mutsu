use super::super::super::expr::expression;
use super::super::super::helpers::{ws, ws1};
use super::super::super::parse_result::{PError, PResult, take_while1};
use super::super::{keyword, qualified_ident};
use super::constant_subset::constant_decl;
use super::helpers::{parse_sigilless_decl_name, register_term_symbol_from_decl_name};
use super::{parse_decl_type_constraint, parse_statement_modifier};
use crate::ast::{Expr, Stmt};
use crate::parser::stmt::assign::parse_colon_args;
use crate::symbol::Symbol;

use super::super::assign::parse_assign_expr_or_comma_no_word_logical;
use super::super::sub::parse_type_constraint_expr;
use super::super::word_logical_split::wrap_declaration_tail;
use super::parse_comma_or_expr;

/// The statement for a sigilless declaration as written: kept as a
/// `ParsedStmt::SigillessDecl` (lowered where it is built, or kept for a `.AST`
/// parse).
// Cost: O(n), n = size of the initializer.
fn sigilless_decl(
    name: String,
    expr: Expr,
    type_constraint: Option<String>,
    is_state: bool,
    is_our: bool,
    form: crate::ast::parsed::SigillessForm,
    declared_at: crate::ast::var_marks::DeclSite,
) -> Result<Stmt, PError> {
    crate::parser::stmt::control::parsed_block::finish(
        crate::ast::parsed::ParsedStmt::SigillessDecl(Box::new(
            crate::ast::parsed::SigillessSource {
                name,
                expr,
                type_constraint,
                is_state,
                is_our,
                form,
                declared_at,
            },
        )),
    )
    .map_err(PError::from_runtime)
}

/// Parse a sigilless variable declaration: `my \name = expr`, which rakudo
/// declares at `declared_at`, ahead of the name.
pub(super) fn parse_sigilless_decl(
    input: &str,
    is_state: bool,
    is_our: bool,
    type_constraint: Option<String>,
    apply_modifier: bool,
    declared_at: crate::ast::var_marks::DeclSite,
) -> PResult<'_, Stmt> {
    let (r, source_name) = parse_sigilless_decl_name(input)?;
    register_term_symbol_from_decl_name(&source_name);
    super::super::simple::note_run_time_term(&source_name);
    let name = source_name.clone();
    let after_name = r;
    let (r, _) = ws(r)?;
    if let Some(r) = r.strip_prefix("::=").or_else(|| r.strip_prefix(":=")) {
        let (r, _) = ws(r)?;
        let (r, expr) = parse_assign_expr_or_comma_no_word_logical(r)?;
        let stmt = sigilless_decl(
            name,
            expr,
            type_constraint,
            is_state,
            is_our,
            crate::ast::parsed::SigillessForm::Bind,
            declared_at,
        )?;
        if apply_modifier {
            let (r, stmt) = wrap_declaration_tail(r, stmt)?;
            return parse_statement_modifier(r, stmt);
        }
        return Ok((r, stmt));
    }
    // .= mutating method call: my \foo .= new => my \foo = Type.new
    if let Some(stripped) = r.strip_prefix(".=") {
        let (r, _) = ws(stripped)?;
        let (r, method_name) =
            take_while1(r, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
        let method_name = method_name.to_string();
        let r_before_ws = r;
        let (r, _) = ws(r)?;
        // Parse optional args (parenthesized, colon-form, or fake-infix adverbs)
        let (r, args) = if let Some(inner) = r.strip_prefix('(') {
            let r = inner;
            let (r, _) = ws(r)?;
            let (r, args) = super::super::super::primary::parse_call_arg_list(r)?;
            let (r, _) = ws(r)?;
            let r = r.strip_prefix(')').ok_or_else(|| PError::expected(")"))?;
            (r, args)
        } else if r_before_ws.starts_with(':') && !r_before_ws.starts_with("::") {
            // Colon invocant form (no space before ':'): .=method: arg
            parse_colon_args(r_before_ws)?
        } else if r.starts_with(':') && !r.starts_with("::") {
            // Fake-infix adverb form (space before ':'): .=method :key<val>
            super::helpers::parse_fake_infix_adverbs(r)?
        } else {
            (r, Vec::new())
        };
        // Build: Type.method(args) where Type comes from type_constraint or defaults to "Mu"
        // A definiteness smiley qualifies the variable's constraint, not the
        // type that is constructed.
        let target_name = type_constraint
            .as_deref()
            .map(crate::type_smiley::constructed_type_name)
            .unwrap_or("Mu")
            .to_string();
        let expr = Expr::MethodCall {
            target: Box::new(Expr::BareWord(target_name)),
            name: Symbol::intern(&method_name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        let stmt = sigilless_decl(
            name,
            expr,
            type_constraint,
            is_state,
            is_our,
            crate::ast::parsed::SigillessForm::CallAssign,
            declared_at,
        )?;
        if apply_modifier {
            let (r, stmt) = wrap_declaration_tail(r, stmt)?;
            return parse_statement_modifier(r, stmt);
        }
        return Ok((r, stmt));
    }
    if r.starts_with('=') && !r.starts_with("==") && !r.starts_with("=>") {
        let r = &r[1..];
        let (r, _) = ws(r)?;
        let (r, expr) = parse_assign_expr_or_comma_no_word_logical(r)?;
        let stmt = sigilless_decl(
            name,
            expr,
            type_constraint,
            is_state,
            is_our,
            crate::ast::parsed::SigillessForm::Assign,
            declared_at,
        )?;
        if apply_modifier {
            let (r, stmt) = wrap_declaration_tail(r, stmt)?;
            return parse_statement_modifier(r, stmt);
        }
        return Ok((r, stmt));
    }
    // A sigilless term declaration (`my \foo`) requires an initializer; there
    // is no implicit default like a sigilled variable has. rakudo rejects this
    // at compile time with X::Syntax::Term::MissingInitializer.
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(
            "Term definition requires an initializer".to_string(),
        ),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Term::MissingInitializer"),
        attrs,
    );
    Err(PError::fatal_with_exception(
        "Term definition requires an initializer".to_string(),
        Box::new(ex),
    )
    .or_at(after_name))
}

/// Parse optional type constraint before a variable sigil.
pub(super) fn parse_optional_type_constraint(rest: &str) -> PResult<'_, Option<String>> {
    let saved = rest;
    if let Some((r, tc)) = parse_decl_type_constraint(rest) {
        let (r2, _) = ws(r)?;
        if r2.starts_with('$')
            || r2.starts_with('@')
            || r2.starts_with('%')
            || r2.starts_with('&')
            || r2.starts_with('\\')
            || r2.starts_with('(')
            || keyword("constant", r2).is_some()
            || crate::parser::stmt::simple::sigilless_variable_len(r2)?.is_some()
        {
            Ok((r2, Some(tc)))
        } else {
            // Check for multiple prefix type constraints (e.g. `my Int Str $x`)
            if let Some((r3, _second_tc)) = parse_decl_type_constraint(r2) {
                let (r4, _) = ws(r3).unwrap_or((r3, ()));
                if r4.starts_with('$')
                    || r4.starts_with('@')
                    || r4.starts_with('%')
                    || r4.starts_with('&')
                    || r4.starts_with('\\')
                {
                    return Err(PError::raw(
                        super::MULTIPLE_CONSTRAINTS.to_string(),
                        Some(r3.len()),
                    ));
                }
            }
            Ok((saved, None))
        }
    } else {
        Ok(parse_fallback_type_constraint(saved)?.unwrap_or((saved, None)))
    }
}

fn parse_fallback_type_constraint(rest: &str) -> Result<Option<(&str, Option<String>)>, PError> {
    let Ok((mut r, mut tc)) = qualified_ident(rest) else {
        return Ok(None);
    };
    if r.starts_with(":D") || r.starts_with(":U") || r.starts_with(":_") {
        tc.push_str(&r[..2]);
        r = &r[2..];
    } else if r.starts_with(':')
        && r[1..]
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
    {
        let smiley_rest = &r[1..];
        let end = smiley_rest
            .find(|c: char| !c.is_ascii_alphanumeric() && c != '_' && c != '-')
            .unwrap_or(smiley_rest.len());
        tc.push_str(&r[..end + 1]);
        r = &r[end + 1..];
    }
    let Ok((r2, _)) = ws(r) else {
        return Ok(None);
    };
    let found = r2.starts_with('$')
        || r2.starts_with('@')
        || r2.starts_with('%')
        || r2.starts_with('&')
        || r2.starts_with('\\')
        || r2.starts_with('(')
        || keyword("constant", r2).is_some()
        || crate::parser::stmt::simple::sigilless_variable_len(r2)?.is_some();
    Ok(found.then_some((r2, Some(tc))))
}

/// Parse `my <Type> constant <name> = <expr>`.
pub(super) fn parse_typed_constant(
    rest: &str,
    type_constraint: Option<String>,
    is_our: bool,
    apply_modifier: bool,
) -> PResult<'_, Stmt> {
    let (r, mut stmt) = constant_decl(rest)?;
    if let Stmt::VarDecl {
        type_constraint: ref mut tc,
        is_our: ref mut our_flag,
        ref mut expr,
        ..
    } = stmt
    {
        if let Some(ref type_name) = type_constraint
            && let Expr::MethodCall { target, .. } = expr
            && matches!(target.as_ref(), Expr::BareWord(w) if w == "Mu")
        {
            **target =
                Expr::BareWord(crate::type_smiley::constructed_type_name(type_name).to_string());
        }
        *tc = type_constraint;
        *our_flag = is_our;
    }
    if apply_modifier {
        let (r, stmt) = wrap_declaration_tail(r, stmt)?;
        return parse_statement_modifier(r, stmt);
    }
    Ok((r, stmt))
}

/// Try to parse `our $.name` / `my $.name` — class-level (shared) attributes.
#[allow(clippy::too_many_arguments)]
pub(super) fn try_dot_twigil_attr<'a>(
    rest: &'a str,
    sigil: u8,
    is_array: bool,
    is_hash: bool,
    is_our: bool,
    is_state: bool,
    type_constraint: &Option<String>,
    apply_modifier: bool,
) -> Result<Option<(&'a str, Stmt)>, PError> {
    if matches!(sigil, b'$' | b'@' | b'%' | b'&')
        && rest.len() > 2
        && rest.as_bytes()[1] == b'.'
        && rest[2..]
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
    {
        crate::parser::useless_has::note_accessor(rest);
        let after_dot = &rest[2..];
        let (after_name, attr_name) = take_while1(after_dot, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })?;
        // An extended name (`my Str $.box:<│>`, App::Platform::Output, #20465).
        let (after_name, attr_name) =
            crate::parser::stmt::declared_name_colonpairs(after_name, attr_name.to_string())?;
        let (mut after_name, _) = ws(after_name)?;
        let mut attr_type = type_constraint.clone();
        if attr_type.is_none()
            && let Some(after_of) = keyword("of", after_name)
        {
            let (after_of, _) = ws1(after_of)?;
            let (after_of, parsed_type) =
                parse_type_constraint_expr(after_of).ok_or_else(|| PError::expected("type"))?;
            let (after_of, _) = ws(after_of)?;
            attr_type = Some(parsed_type);
            after_name = after_of;
        }
        // `my @.buffer is buf8`: the container type, as `has` takes it.
        let mut is_type = None;
        while is_type.is_none()
            && (is_array || is_hash)
            && let Some(after_is) = keyword("is", after_name)
            && let Ok((after_is, _)) = ws1(after_is)
            && let Ok((after_type, first)) = crate::parser::stmt::ident(after_is)
            && super::helpers::names_attribute_container(&first, after_type)
        {
            let (full, after_type) = super::helpers::attribute_container_type(&first, after_type);
            is_type = Some(full);
            after_name = ws(after_type)?.0;
        }
        // `my $.x is default(3)`: also the initial value of a `$` attribute.
        let mut is_default = None;
        if let Some(after_is) = keyword("is", after_name)
            && let Ok((after_is, _)) = ws1(after_is)
            && let Some(after_default) = keyword("default", after_is)
            && let Some(argument) = after_default.strip_prefix('(')
        {
            let (argument, _) = ws(argument)?;
            let (argument, value) = expression(argument)?;
            let (argument, _) = ws(argument)?;
            let (argument, _) = crate::parser::parse_result::parse_char(argument, ')')?;
            is_default = Some(value);
            after_name = ws(argument)?.0;
        }
        let mut where_constraint = None;
        if let Some(after_where) = keyword("where", after_name) {
            let (after_where, _) = ws(after_where)?;
            let (after_where, clause) = crate::parser::expr::expression_no_assign(after_where)?;
            crate::parser::stmt::sub_param::where_constraint::refuse_double_closure(&clause)?;
            where_constraint = Some(Box::new(clause));
            after_name = ws(after_where)?.0;
        }
        // A class-level attribute may be BOUND as well as assigned:
        // `our @.operations := @operations` (Math::Symbolic, #7954) makes the
        // accessor hand back the very container on the right, so a later push
        // to it is visible through the accessor. `has @.x := ...` is an error
        // in rakudo ("Cannot use := to initialize an attribute"), which is why
        // this branch lives here -- only the `my`/`our` scoped spellings reach
        // it -- and not in `has_decl`, which rejects it outright.
        let (after_name, default, default_is_bind) = if let Some(r) = after_name.strip_prefix(":=")
        {
            let (r, _) = ws(r)?;
            let (r, expr) = expression(r)?;
            (r, Some(expr), true)
        } else if after_name.starts_with('=')
            && !after_name.starts_with("==")
            && !after_name.starts_with("=>")
        {
            let r = &after_name[1..];
            let (r, _) = ws(r)?;
            // An `@`/`%` sigil initializer is a LIST assignment, so it must
            // consume the whole comma list here rather than stopping at the
            // first comma (#8175) -- mirrors `has_decl`'s `=` branch, which
            // the per-instance `has @.x = 1, 2, 3` spelling already goes
            // through.
            let (r, expr) = if is_array || is_hash {
                parse_comma_or_expr(r)?
            } else {
                expression(r)?
            };
            (r, Some(expr), false)
        } else if let Some(r) = after_name.strip_prefix(".=") {
            // `my RPi::Device::ST7036::Setup $.DOGM081_3_3V .= new(...)`: the
            // initializer is a method call on the declared type (on `Any`
            // when there is none), as for an ordinary `my T $x .= new(...)`.
            let (r, _) = ws(r)?;
            let (r, method) =
                take_while1(r, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
            let (r, args) = if let Some(r) = r.strip_prefix('(') {
                let (r, _) = ws(r)?;
                let (r, args) = crate::parser::primary::parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = crate::parser::parse_result::parse_char(r, ')')?;
                (r, args)
            } else {
                (r, Vec::new())
            };
            let invocant = attr_type
                .as_deref()
                .map_or("Any", crate::type_smiley::constructed_type_name);
            let expr = Expr::MethodCall {
                target: Box::new(Expr::BareWord(invocant.to_string())),
                name: Symbol::intern(method),
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            };
            (r, Some(expr), false)
        } else {
            (after_name, None, false)
        };
        let stmt = Stmt::HasDecl {
            name: Symbol::intern(&attr_name),
            is_public: true,
            default,
            handles: Vec::new(),
            handles_terms: Vec::new(),
            is_rw: true,
            is_readonly: false,
            type_constraint: attr_type,
            hash_key_type: None,
            hash_key_type_expr: None,
            type_smiley: None,
            is_required: None,
            required_reason: None,
            sigil: sigil as char,
            where_constraint,
            is_alias: false,
            is_embedded: false,
            is_our,
            is_my: !is_our && !is_state,
            trait_order: is_type
                .iter()
                .map(|_| crate::ast::attr_trait::AttrTrait::Type)
                .chain(
                    is_default
                        .iter()
                        .map(|_| crate::ast::attr_trait::AttrTrait::Default),
                )
                .collect(),
            is_default,
            is_type,
            deprecated_message: None,
            is_built: None,
            unknown_traits: Vec::new(),
            default_is_bind,
            default_is_seed: false,
            default_is_trait: false,
        };
        if apply_modifier {
            return parse_statement_modifier(after_name, stmt).map(Some);
        }
        return Ok(Some((after_name, stmt)));
    }
    Ok(None)
}
