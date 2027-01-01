use super::super::super::expr::expression;
use super::super::super::helpers::{ws, ws1};
use super::super::super::parse_result::{PError, PResult, opt_char, parse_char};
use super::super::parse_statement_modifier;
use super::super::{ident, keyword};
use super::helpers::register_term_symbol_from_decl_name;
use super::parse_decl_type_constraint;
use super::refused_variable::{conflicting_type, refuse_listed_twigil, refuse_native_hash};
use crate::ast::parsed::ParsedStmt;
use crate::ast::{Expr, ParamDef, ParamTarget, Stmt};
use crate::parser::stmt::sub::param_validate::refuse_optional_rw;
use crate::parser::stmt::sub_param::where_constraint::parse_where_constraint_expr;

mod elements;
mod signature_check;
use crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical;
use elements::{collect_nested_group_vars, parse_element_traits};

use crate::ast::{SignatureDecl, SignatureGroup, SignatureInit, SignatureVar as DestructureVar};

/// Consume the separator between two elements of a declarator list: a `,`,
/// or a `;` (or `;;`), which a signature also accepts there. rakudo reads
/// `my ($a, $b; $c) = 1, 2, 3` as three positionals (Date::Calendars'
/// `t/99-megatest.rakutest`).
pub(super) fn parse_list_separator(input: &str) -> (&str, ()) {
    let rest = if let Some(r) = input.strip_prefix(',') {
        r
    } else {
        let r = input.strip_prefix(';').unwrap_or(input);
        r.strip_prefix(';').unwrap_or(r)
    };
    (rest, ())
}

pub(in crate::parser::stmt) fn parse_destructuring_decl(
    input: &str,
    is_state: bool,
    is_our: bool,
    type_constraint: Option<String>,
    statement: bool,
) -> PResult<'_, Stmt> {
    let documented = crate::parser::decl_doc::active().then(|| type_constraint.clone());
    let (rest, stmt) = destructuring_decl(input, is_state, is_our, type_constraint, statement)?;
    // The signature reader notes each variable as the parameter it is.
    if let Some(list_type) = documented
        && let Ok((list_end, _)) = general_group(input)
    {
        let bound = list_end.starts_with(":=") || list_end.starts_with("::=");
        crate::parser::decl_doc::note_declared_list(
            input,
            list_end,
            rest,
            list_type.as_deref(),
            bound,
        );
    }
    Ok((rest, stmt))
}

fn destructuring_decl(
    input: &str,
    is_state: bool,
    is_our: bool,
    type_constraint: Option<String>,
    statement: bool,
) -> PResult<'_, Stmt> {
    let scope = match (is_state, is_our) {
        (true, _) => "state",
        (_, true) => "our",
        _ => "my",
    };
    let mut params = None;
    let (rest, (mut vars, group_shape, has_nested_group)) =
        match written_group(input, &type_constraint, scope) {
            Ok(parsed) => parsed,
            // A signature the declarator-list reader does not take
            // (`my (**@a) = 1`, `my (:$a!) = 1`, `my (Pair $p (:$key)) = 1`,
            // #22962): read it with the routine signature parser.
            Err(err) if !err.is_fatal() => {
                let (rest, (group, written)) = general_group(input)
                    .map_err(|_| malformed_member(input, scope).unwrap_or(err))?;
                crate::parser::stmt::sub::register_body_type_captures(&written);
                for param in written.iter().filter(|param| param.named) {
                    refuse_optional_rw(param)?;
                }
                params = Some(written);
                (rest, group)
            }
            Err(err) => return Err(err),
        };

    // A positional element is a variable of its own, so `my ($x? is rw)` and
    // `my ($x is rw = 1)` are fine; a named one is bound as a parameter is.
    for var in vars.iter().filter(|var| var.is_named) {
        if matches!(var.param_trait, Some(crate::ast::ParamTrait::Rw)) {
            let mut param = ParamDef::plain_positional(&var.name);
            param.named = true;
            param.required = false;
            param.optional_marker = var.is_optional;
            param.default = var.default.clone();
            param.traits.push("rw".to_string());
            refuse_optional_rw(&param)?;
        }
    }

    // The flattened variables do not say which group a named element beside a
    // nested one is in (`my ($a, ($b, $c), :$d) := …`); the parameters do.
    if has_nested_group && params.is_none() && vars.iter().any(|var| var.is_named) {
        params = general_group(input).ok().map(|(_, (_, written))| written);
    }

    // Keep the sigilless source spelling available to the parser, but give the
    // sigilless `_` term the same private storage as a standalone declaration.
    // Otherwise a grouped `my (\_)` would reintroduce the topic collision.
    for dvar in &mut vars {
        if dvar.sigilless {}
    }

    // Traits on the grouped declaration: `is default(expr)`, and the
    // declaration traits `is export` / `is export(:TAGS)` / `is dynamic`,
    // which apply to every declared variable (`our (%a, %b) is export`,
    // #20473).
    let group_end = rest;
    let mut rest = rest;
    let mut group_default_expr: Option<Expr> = None;
    let mut group_traits = crate::ast::GroupTraits::default();
    while let Some(after_is) = keyword("is", rest) {
        crate::parser::stmt::decl::malformed_declarator::require_trait_name(after_is)?;
        let Ok((r, _)) = ws1(after_is) else {
            break;
        };
        if let Some(r) = keyword("default", r) {
            let (r, _) = ws(r)?;
            let Some(inner) = r.strip_prefix('(') else {
                break;
            };
            let (inner, _) = ws(inner)?;
            let argument = inner;
            let (inner, default_expr) = expression(inner)?;
            let default_expr = super::default_trait::value_at_parse(
                argument,
                inner,
                default_expr,
                crate::compile_time_loader::TraitTarget::Variable,
            )?;
            let (inner, _) = ws(inner)?;
            let inner = inner
                .strip_prefix(')')
                .ok_or_else(|| PError::expected("closing paren in is default"))?;
            // The trait reaches every variable of the group, so each one that
            // has a default already is worth a worry of its own.
            let again = group_default_expr.replace(default_expr).is_some();
            let group = &input[..input.len() - group_end.len()];
            for var in &vars {
                if again || var.container_default.is_some() {
                    super::duplicate_trait::warn_in_group("default", group, &var.name);
                }
            }
            rest = ws(inner)?.0;
        } else if let Some(r) = keyword("export", r) {
            if !is_our {
                return Err(PError::from_typed(
                    crate::ast::compile_error::CompileError::trait_scope(
                        "is",
                        "export",
                        "variable",
                        if is_state { "state" } else { "my" },
                        &["our"],
                    ),
                ));
            }
            let (r, tags) = crate::parser::stmt::decl::helpers::parse_export_trait_tags(r)?;
            group_traits.is_export = true;
            let tags = if tags.is_empty() {
                vec!["DEFAULT".to_string()]
            } else {
                tags
            };
            for tag in tags {
                if !group_traits.export_tags.contains(&tag) {
                    group_traits.export_tags.push(tag);
                }
            }
            rest = ws(r)?.0;
        } else if let Some(r) = keyword("dynamic", r) {
            group_traits.is_dynamic = true;
            rest = ws(r)?.0;
        } else if let Some((r, entry)) = group_trait(r)? {
            group_traits.custom.push(entry);
            rest = r;
        } else {
            break;
        }
    }

    // `my ($v, $w) of Int`: the group's type, as `my Int ($v, $w)`.
    // `will PHASE { }` is read and dropped (#22962), and so is a `does ROLE`
    // no handler of the program's own takes.
    // TODO: apply both to each declared variable as rakudo does.
    let mut type_constraint = type_constraint;
    loop {
        if let Some(r) = keyword("of", rest)
            && let Ok((r, _)) = ws1(r)
            && let Some((r, ty)) = parse_decl_type_constraint(r)
        {
            type_constraint.get_or_insert(ty);
            rest = ws(r)?.0;
        } else if let Some(r) = keyword("does", rest)
            && let Ok((r, _)) = ws1(r)
            && let Some((after, _)) = parse_decl_type_constraint(r)
        {
            if crate::parser::stmt::simple::has_trait_handler(crate::ast::var_does::HANDLER) {
                let written = &r[..r.len() - after.len()];
                let (_, role) = crate::parser::expr::structural_operand(written)?;
                group_traits
                    .custom
                    .push(crate::ast::routine_trait::does_entry(written, role));
            }
            rest = ws(after)?.0;
        } else if let Some((r, block)) =
            crate::parser::stmt::will_complain::clause(rest, "a variable")?
        {
            for var in &mut vars {
                var.complaint = Some(block.clone());
            }
            rest = r;
        } else if let Some((r, phase, block)) = crate::parser::stmt::sub::will_trait(rest)?
            && crate::ast::var_will::phase_kind(&phase).is_none()
        {
            group_traits
                .custom
                .push(crate::ast::routine_trait::will_entry(&phase, block));
            rest = ws(r)?.0;
        } else if let Some(r) = keyword("will", rest)
            && let Ok((r, _)) = ws1(r)
            && let Ok((r, _)) = ident(r)
            && let Ok((r, _)) = ws(r)
            && r.starts_with('{')
        {
            let (r, _) = crate::parser::stmt::block(r)?;
            rest = ws(r)?.0;
        } else {
            break;
        }
    }
    let group_shape = has_nested_group.then_some(group_shape);
    let is_binding = rest.starts_with(":=") || rest.starts_with("::=");
    signature_check::check_order(&vars, params.as_deref(), group_shape.as_deref(), is_binding)?;
    if let Some(after) = rest.strip_prefix(".=")
        && after
            .trim_start()
            .starts_with(crate::parser::helpers::is_raku_identifier_start)
    {
        return parse_destructuring_call_assign(
            after,
            vars,
            is_state,
            is_our,
            group_shape,
            (type_constraint, group_default_expr, group_traits),
        );
    }
    if rest.starts_with('=') || rest.starts_with("::=") || rest.starts_with(":=") {
        return parse_destructuring_with_rhs(
            rest,
            (vars, params),
            is_state,
            is_our,
            is_binding,
            group_shape,
            (type_constraint, group_default_expr, group_traits),
        );
    }
    // A sigilless term in a grouped declaration (`my (\a)`, `my (\a, \b)`)
    // has no implicit default and so requires an initializer, exactly like a
    // bare `my \a`. Without one, rakudo rejects it at compile time with
    // X::Syntax::Term::MissingInitializer.
    if vars.iter().any(|v| v.sigilless) {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(
                "Term definition requires an initializer".to_string(),
            ),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Syntax::Term::MissingInitializer"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            "Term definition requires an initializer".to_string(),
            Box::new(ex),
        )
        .or_at(input));
    }
    // No assignment. A loose word-logical (`my ($a, $b) andthen ...`) binds
    // looser than the declaration, with the declared variables, as a list, as
    // its left operand.
    let declared_end = rest;
    let (rest, _) = ws(rest)?;
    let seed = Expr::ArrayLiteral(
        vars.iter()
            .filter(|v| !v.name.starts_with("__"))
            .map(|v| crate::parser::stmt::word_logical_split::seed_read_expr(&v.name))
            .collect(),
    );
    let has_tail = crate::parser::expr::starts_with_loose_word_logical(rest);
    let hyper = (!has_tail)
        .then(|| crate::parser::expr::hyper_assignment_after(rest, seed.clone()))
        .flatten();
    let (rest, tail) = if let Some(hyper) = hyper {
        // `my ($a, $b) >>=<< $tuple`: a hyper assignment to the variables
        // just declared (#20551).
        let (r, tail) = hyper?;
        (r, Some(tail))
    } else if has_tail {
        let (r, tail) = crate::parser::expr::word_logical_tail_pub(rest, seed)?;
        (r, Some(tail))
    } else {
        (rest, None)
    };
    // `my ($a, $b).say`, `my ($a, $b) Z= 1, 2`: the declaration is the leading
    // term of an expression statement, which reads it as such (#23182).
    if statement
        && tail.is_none()
        && !rest.is_empty()
        && !rest.starts_with([';', '}', ')', ']', ',', ':', '{'])
        && !crate::parser::stmt::modifier::is_stmt_modifier_keyword(rest)
    {
        return Err(PError::expected_at("end of declaration", rest));
    }
    let before_end = rest;
    let rest = if statement {
        let (rest, _) = ws(rest)?;
        opt_char(rest, ';').0
    } else if tail.is_some() {
        rest
    } else {
        declared_end
    };
    let decl = SignatureDecl {
        vars,
        params,
        group_shape,
        is_state,
        is_our,
        type_constraint,
        group_default: group_default_expr,
        has_nested_group,
        init: None,
        group_traits,
        declared_at: super::declared_site(declared_end, declared_end),
    };
    let stmt = crate::rakuast::signature_expand::pending(decl).map_err(PError::from_runtime)?;
    // `my ($x, $y) if 1;`: the modifier governs the declared list's value.
    if statement
        && tail.is_none()
        && crate::parser::stmt::modifier::is_stmt_modifier_keyword(before_end)
    {
        return parse_statement_modifier(before_end, stmt);
    }
    match tail {
        Some(tail) => Ok((
            rest,
            crate::parser::stmt::word_logical_split::tail_stmt(stmt, tail),
        )),
        None => Ok((rest, settle(stmt).map_err(PError::from_runtime)?)),
    }
}

/// `my ($a, $b) .= new(ARGS)`: the method call of a `.=` initializer.
fn parse_destructuring_call_assign(
    input: &str,
    vars: Vec<DestructureVar>,
    is_state: bool,
    is_our: bool,
    group_shape: Option<Vec<SignatureGroup>>,
    (type_constraint, group_default, group_traits): (
        Option<String>,
        Option<Expr>,
        crate::ast::GroupTraits,
    ),
) -> PResult<'_, Stmt> {
    let (rest, _) = ws(input)?;
    let (rest, name) = ident(rest)?;
    let (rest, args) = if let Some(after) = rest.strip_prefix('(') {
        let (after, _) = ws(after)?;
        let (after, args) = crate::parser::primary::parse_call_arg_list(after)?;
        let (after, _) = ws(after)?;
        let (after, _) = parse_char(after, ')')?;
        (after, args)
    } else {
        (rest, Vec::new())
    };
    let (rest, _) = ws(rest)?;
    let (rest, _) = opt_char(rest, ';');
    let rhs = Expr::MethodCall {
        target: Box::new(Expr::BareWord(String::new())),
        name: crate::symbol::Symbol::intern(&name),
        args,
        modifier: None,
        quoted: false,
        sugar: false,
    };
    let decl = SignatureDecl {
        vars,
        params: None,
        has_nested_group: group_shape.is_some(),
        group_shape,
        is_state,
        is_our,
        type_constraint,
        group_default,
        init: Some(SignatureInit {
            is_binding: false,
            rhs,
            call_assign: true,
        }),
        group_traits,
        declared_at: super::declared_site(input, input),
    };
    let stmt = crate::rakuast::signature_expand::pending(decl).map_err(PError::from_runtime)?;
    Ok((rest, settle(stmt).map_err(PError::from_runtime)?))
}

/// Parse the RHS of a destructuring declaration with assignment or binding.
fn parse_destructuring_with_rhs(
    input: &str,
    (vars, params): (Vec<DestructureVar>, Option<Vec<ParamDef>>),
    is_state: bool,
    is_our: bool,
    is_binding: bool,
    group_shape: Option<Vec<SignatureGroup>>,
    (type_constraint, group_default, group_traits): (
        Option<String>,
        Option<Expr>,
        crate::ast::GroupTraits,
    ),
) -> PResult<'_, Stmt> {
    let rest = if let Some(stripped) = input.strip_prefix("::=") {
        stripped
    } else if let Some(stripped) = input.strip_prefix(":=") {
        stripped
    } else {
        &input[1..]
    };
    let (rest, _) = ws(rest)?;
    // A loose word-logical (`and`/`or`/...) binds looser than list assignment:
    // `my ($z) = () and $z.defined` is `(my ($z) = ()) and $z.defined`. The
    // positional form stops the RHS before it and re-attaches it below with
    // the assigned LHS list as its left operand.
    let (rest, raw_rhs) = parse_comma_or_expr_no_word_logical(rest)?;
    // If the RHS is followed (after whitespace) by a `{` block, that block is a
    // separate statement / conditional body — NOT a hash subscript of the
    // declaration. Preserve the whitespace so the expression-context postfix
    // parser (which only subscripts `{` when it has no leading space) leaves it
    // alone: `if my ($a, $b) = f() { ... }` must treat `{ ... }` as the if-body,
    // matching the scalar `if my $x = f() { ... }` path. Only consume the
    // optional trailing `;` when there is no such block.
    let (rest_ws, _) = ws(rest)?;
    let has_following_block = rest_ws.starts_with('{');
    let rest = if has_following_block { rest } else { rest_ws };

    let decl = SignatureDecl {
        vars,
        params,
        has_nested_group: group_shape.is_some(),
        group_shape,
        is_state,
        is_our,
        type_constraint,
        group_default,
        init: Some(SignatureInit {
            is_binding,
            rhs: raw_rhs,
            call_assign: false,
        }),
        group_traits,
        declared_at: super::declared_site(input, input),
    };
    let (r, _) = ws(rest)?;
    if crate::parser::expr::starts_with_loose_word_logical(r) {
        // Keep the declaration as the left operand. Flattening its expansion
        // before parsing the tail destroys the source form and prevents the
        // frontend from retaining the signature contracts.
        let seed = Expr::DoStmt(Box::new(
            settle(crate::rakuast::signature_expand::pending(decl).map_err(PError::from_runtime)?)
                .map_err(PError::from_runtime)?,
        ));
        let (r, tail) = crate::parser::expr::word_logical_tail_pub(r, seed)?;
        let (r_ws, _) = ws(r)?;
        let stmt = Stmt::Expr(tail);
        return if r_ws.starts_with('{') {
            Ok((r, stmt))
        } else {
            parse_statement_modifier(r_ws, stmt)
        };
    }
    let block = crate::rakuast::signature_expand::pending(decl).map_err(PError::from_runtime)?;
    if has_following_block {
        // In `if my ($a, $b) = f() { ... }`, the braced block belongs to the
        // surrounding conditional, not to this declaration's modifier parser.
        Ok((rest, settle(block).map_err(PError::from_runtime)?))
    } else {
        parse_statement_modifier(rest, block)
    }
}

/// A statement from [`pending`](crate::rakuast::signature_expand::pending) becomes what the parse produces for it: the
/// lowered expansion, or, for a parse that keeps the written nodes, the node
/// once its lowering has been checked. Any other statement is returned as is.
// Cost: O(n), n = size of the declaration.
pub(in crate::parser::stmt) fn settle(
    stmt: Stmt,
) -> Result<Stmt, crate::ast::parse_failure::ParseFailure> {
    match stmt {
        Stmt::Ast(node) if matches!(node.as_ref(), ParsedStmt::SignatureDecl(_)) => {
            super::super::control::parsed_block::finish(*node)
        }
        other => Ok(other),
    }
}

/// The declarator list `( ... )` the declaration reader takes element by
/// element: its variables, their source nesting and whether a nested group
/// occurs.
type WrittenGroup = (Vec<DestructureVar>, Vec<SignatureGroup>, bool);

fn written_group<'a>(
    input: &'a str,
    type_constraint: &Option<String>,
    scope: &str,
) -> PResult<'a, WrittenGroup> {
    let (rest, _) = parse_char(input, '(')?;
    let (rest, _) = ws(rest)?;
    let mut vars: Vec<DestructureVar> = Vec::new();
    let mut group_shape = Vec::new();
    // A nested group's leaves are flattened into `vars`, so once one is
    // present `vars.len()` no longer counts the declared positionals.
    let mut has_nested_group = false;
    let mut r = rest;
    // The `@!` and `&!` so far, which declare no name.
    let mut unnamed: Vec<&str> = Vec::new();
    loop {
        if r.starts_with(')') {
            break;
        }

        elements::leave_type_capture(r)?;
        crate::parser::stmt::sub_param::refuse_type(r)?;

        // Nested group: `my (\d, (\e, \f)) = ...`. Raku binds the corresponding
        // RHS element by recursively destructuring it; we flatten the inner
        // sigilless/sigilled targets so they are all declared and assigned
        // positionally. (The precise nested *value* binding is `#?rakudo skip`-ped
        // even on rakudo, so only flattening-without-error is required here.)
        if r.starts_with('(') {
            has_nested_group = true;
            let (r2, nested) = collect_nested_group_vars(r, &mut vars, scope, 1)?;
            group_shape.push(nested);
            let (r2, _) = ws(r2)?;
            r = elements::after_element(r2)?;
            continue;
        }

        let mut is_slurpy = false;
        let mut is_named = false;

        // Check for slurpy prefix '*'
        if let Some(after) = r.strip_prefix('*') {
            is_slurpy = true;
            r = after;
        }

        // Check for named prefix ':' (`::T` is a type capture, not named)
        if let Some(after) = r.strip_prefix(':')
            && !after.starts_with(':')
        {
            is_named = true;
            r = after;
        }

        // Try to parse a type constraint before the variable (e.g. `Foo $d`)
        let mut per_var_type_constraint = None;
        if !r.starts_with('\\')
            && let Some((after_tc, tc)) = parse_decl_type_constraint(r)
        {
            let (after_tc_ws, _) = ws(after_tc)?;
            // Only treat as type if followed by a sigil or sigilless backslash
            if after_tc_ws.starts_with('$')
                || after_tc_ws.starts_with('@')
                || after_tc_ws.starts_with('%')
                || after_tc_ws.starts_with('&')
                || after_tc_ws.starts_with('\\')
            {
                if let Some(smiley) =
                    crate::parser::stmt::sub_param::smiley_after_type_arguments(r, after_tc)
                {
                    return Err(crate::parser::stmt::sub::invalid_param_smiley_error(smiley));
                }
                // The list has a type (`my Int (...)`): an element takes none,
                // not even the same one.
                if let Some(outer) = &type_constraint {
                    return Err(conflicting_type(outer, &tc, after_tc_ws));
                }
                per_var_type_constraint = Some(tc);
                r = after_tc_ws;
            } else if !is_slurpy
                && !is_named
                && (after_tc_ws.starts_with([',', ';']) || after_tc_ws.starts_with(')'))
            {
                // A bare type in the list (`my ($a, Any, $b) = ...`) is an
                // anonymous typed scalar placeholder, the same as `Any $`.
                vars.push(DestructureVar {
                    name: "__ANON_STATE#".to_string(),
                    is_slurpy: false,
                    is_optional: false,
                    is_named: false,
                    default: None,
                    per_var_type_constraint: Some(tc),
                    where_constraint: None,
                    sigilless: false,
                    literal_value: None,
                    param_trait: None,
                    container_default: None,
                    complaint: None,
                });
                group_shape.push(SignatureGroup::Var(vars.len() - 1));
                r = after_tc_ws;
                if let Some(after_comma) = r.strip_prefix([',', ';']) {
                    let (r2, _) = ws(after_comma)?;
                    r = r2;
                }
                continue;
            }
        }

        // `$?`: an anonymous optional scalar (`my (Int $?) = 1`, #22962), not
        // the Perl 5 `$?` variable.
        if let Some(after) = r.strip_prefix("$?")
            && !is_slurpy
            && !is_named
            && after.trim_start().starts_with([',', ';', ')'])
        {
            vars.push(DestructureVar {
                name: "__ANON_STATE#".to_string(),
                is_slurpy: false,
                is_optional: true,
                is_named: false,
                default: None,
                per_var_type_constraint: per_var_type_constraint.take(),
                where_constraint: None,
                sigilless: false,
                literal_value: None,
                param_trait: None,
                container_default: None,
                complaint: None,
            });
            group_shape.push(SignatureGroup::Var(vars.len() - 1));
            let (after, _) = ws(after)?;
            r = after;
            if let Some(after_comma) = r.strip_prefix([',', ';']) {
                let (r2, _) = ws(after_comma)?;
                r = r2;
            }
            continue;
        }

        // Sigilless variable: \c or \name
        if let Some(after_backslash) = r.strip_prefix('\\') {
            let (r2, name) = ident(after_backslash)?;
            register_term_symbol_from_decl_name(&name);
            crate::parser::stmt::simple::note_run_time_term(&name);
            let (r2, _) = ws(r2)?;
            // Parse optional where constraint
            let (r2, where_constraint) = if let Some(r3) = keyword("where", r2) {
                let (r3, constraint) = parse_where_constraint_expr(r3)?;
                (r3, Some(constraint))
            } else {
                (r2, None)
            };
            let (r2, _) = ws(r2)?;
            vars.push(DestructureVar {
                name,
                is_slurpy,
                is_optional: false,
                is_named,
                default: None,
                per_var_type_constraint,
                where_constraint,
                sigilless: true,
                literal_value: None,
                param_trait: None,
                container_default: None,
                complaint: None,
            });
            group_shape.push(SignatureGroup::Var(vars.len() - 1));
            r = elements::after_element(r2)?;
            continue;
        }

        // Literal value: "foo" or 'bar' — acts as a match constraint
        if r.starts_with('"') || r.starts_with('\'') {
            let (r2, lit_expr) = expression(r)?;
            let (r2, _) = ws(r2)?;
            let anon_name = format!("__literal_match_{}", vars.len());
            vars.push(DestructureVar {
                name: anon_name,
                is_slurpy: false,
                is_optional: false,
                is_named: false,
                default: None,
                per_var_type_constraint: None,
                where_constraint: None,
                sigilless: false,
                literal_value: Some(lit_expr),
                param_trait: None,
                container_default: None,
                complaint: None,
            });
            group_shape.push(SignatureGroup::Var(vars.len() - 1));
            r = elements::after_element(r2)?;
            continue;
        }

        let sigil = r.as_bytes().first().copied().unwrap_or(0);
        if sigil == b'$' || sigil == b'@' || sigil == b'%' || sigil == b'&' {
            let prefix = match sigil {
                b'@' => "@",
                b'%' => "%",
                b'&' => "&",
                _ => "",
            };
            // A variable of the list is a parameter to rakudo, whose errors
            // point behind the separator.
            let lead = input[..input.len() - r.len()].trim_end().len();
            crate::parser::stmt::sub_param::reject_numeric_param(r).map_err(|mut err| {
                err.remaining_len = Some(input.len() - lead);
                err
            })?;
            refuse_listed_twigil(r, scope)?;
            if let Some(symbol) = crate::parser::stmt::error_variable(r) {
                let after = &r[symbol.len()..];
                if unnamed.contains(&symbol) {
                    return Err(crate::parser::stmt::sub::redeclared_variable(symbol, after));
                }
                unnamed.push(symbol);
            }
            crate::parser::useless_has::note_accessor(r);
            refuse_native_hash(
                r,
                per_var_type_constraint
                    .as_deref()
                    .or(type_constraint.as_deref()),
            )?;
            let (r2, n) = match crate::parser::stmt::unnameable_variable(r) {
                Some((after, name)) => (after, name.to_string()),
                None if crate::parser::stmt::error_variable(r) == Some("&!") => {
                    (&r[2..], "__ANON_CODE__".to_string())
                }
                None => crate::parser::stmt::lexical_var_name(r)?,
            };
            if r2.starts_with('(') {
                return Err(crate::parser::stmt::sub_param::reserved_shape(r2));
            }
            // The unit scope walk numbers bare callables in source order.
            // Keep a literal &__ANON_CODE__ distinct from a bare sigil.
            let bare_code = sigil == b'&' && r.len() - r2.len() == 1;
            let full_name = if bare_code {
                "&".to_string()
            } else {
                format!("{}{}", prefix, n)
            };
            if sigil == b'&' && !bare_code {
                // A `&name` destructure target (e.g. `my (&plan, &is) = ...`)
                // makes a bare `name` callable as a list-op afterwards.
                register_term_symbol_from_decl_name(&full_name);
            }
            let (r2, _) = ws(r2)?;

            // Check for optional suffix '?'
            let (r2, is_optional) = if let Some(after) = r2.strip_prefix('?') {
                (after, true)
            } else {
                (r2, false)
            };
            let (r2, _) = ws(r2)?;
            let display_name = if sigil == b'$' {
                format!("${n}")
            } else {
                full_name.clone()
            };
            let (r2, (param_trait, container_default, complaint, of_type)) =
                parse_element_traits(r2, r, &display_name)?;
            // `$a of Int`; the type before a variable or the list wins no
            // second one.
            if let Some(of) = of_type {
                if let Some(outer) = per_var_type_constraint
                    .as_ref()
                    .or(type_constraint.as_ref())
                {
                    return Err(conflicting_type(outer, &of, r2));
                }
                per_var_type_constraint = Some(of);
            }

            // Parse optional where constraint: $a where 2
            let (r2, where_constraint) = if let Some(r3) = keyword("where", r2) {
                let (r3, constraint) = parse_where_constraint_expr(r3)?;
                (r3, Some(constraint))
            } else {
                (r2, None)
            };
            let (r2, _) = ws(r2)?;

            // Check for per-variable default value: ($x = 5)
            let (r2, default) =
                if r2.starts_with('=') && !r2.starts_with("==") && !r2.starts_with("=>") {
                    let r3 = &r2[1..];
                    let (r3, _) = ws(r3)?;
                    let (r3, expr) = expression(r3)?;
                    (r3, Some(expr))
                } else {
                    (r2, None)
                };
            let (r2, _) = ws(r2)?;
            // `$b ($c, $d)` destructures the value of `$b` as well.
            if r2.starts_with('(') {
                return Err(PError::expected("`,` or `)` after a declared variable"));
            }

            vars.push(DestructureVar {
                name: full_name,
                is_slurpy,
                is_optional,
                is_named,
                default,
                per_var_type_constraint,
                where_constraint,
                sigilless: false,
                literal_value: None,
                param_trait,
                container_default,
                complaint,
            });
            group_shape.push(SignatureGroup::Var(vars.len() - 1));

            r = elements::after_element(r2)?;
        } else {
            return Err(PError::expected(
                "variable sigil ($, @, %, &), sigilless (\\name), or literal",
            ));
        }
    }
    let (rest, _) = parse_char(r, ')')?;
    let (rest, _) = ws(rest)?;
    Ok((rest, (vars, group_shape, has_nested_group)))
}

/// The error for a list no reader takes because of something in it
/// (`my ($a, -> $x)`). One that starts with no parameter at all is no list of
/// the declarator `scope` (`my (-> $x)`).
// Cost: O(n), n = length of the list.
fn malformed_member(list: &str, scope: &str) -> Option<PError> {
    use crate::parser::parse_result::MISSING_BLOCK;
    let (inner, _) = ws(list.strip_prefix('(')?).ok()?;
    let Some(mistake) = crate::parser::stmt::sub::signature_mistake(inner) else {
        // `my ($x -)`: the parameters end before the list does.
        let (rest, _) = crate::parser::stmt::parse_param_list_pub(inner).ok()?;
        return (!rest.is_empty() && !rest.starts_with(')') && !rest.starts_with("-->"))
            .then(|| PError::malformed("parameter", rest));
    };
    let no_parameter = mistake
        .messages
        .iter()
        .any(|message| message.contains(MISSING_BLOCK));
    Some(if no_parameter {
        PError::malformed(scope, list)
    } else {
        mistake
    })
}

/// A declarator list read as a routine signature (`my (**@a)`, `my (|c)`,
/// `my (:a($b))`, `my ($a --> Int)`, `my ([$a, $b])`). Rakudo declares the
/// signature's variables and list-assigns to them in order, whatever their
/// markers, so the variables are all positional.
// TODO: keep the written signature (markers, defaults, names, return type)
// for the RakuAST view (#22962).
// Cost: O(n), n = size of the signature.
fn general_group(input: &str) -> PResult<'_, (WrittenGroup, Vec<ParamDef>)> {
    let (rest, _) = parse_char(input, '(')?;
    let (rest, _) = ws(rest)?;
    let (rest, params) = crate::parser::stmt::parse_param_list_pub(rest)?;
    let (rest, _) = ws(rest)?;
    let rest = match rest.strip_prefix("-->") {
        Some(after) => {
            let (after, _) = ws(after)?;
            let (after, _) =
                parse_decl_type_constraint(after).ok_or_else(|| PError::expected("return type"))?;
            ws(after)?.0
        }
        None => rest,
    };
    let (rest, _) = parse_char(rest, ')')?;
    let (rest, _) = ws(rest)?;
    let mut vars = Vec::new();
    let mut shape = general_shape(&params, &mut vars);
    if vars.is_empty() {
        vars.push(general_var(&ParamDef::plain_positional("$")));
        shape = vec![SignatureGroup::Var(0)];
    }
    let nested = shape
        .iter()
        .any(|item| !matches!(item, SignatureGroup::Var(_)));
    if !nested {
        for var in &mut vars {
            var.is_optional = true;
            var.is_slurpy = false;
            var.is_named = false;
        }
    }
    Ok((rest, ((vars, shape, nested), params)))
}

/// The shape of the parameters `params`, whose variables are added to `vars`.
// Cost: O(n), n = size of the signature.
fn general_shape(params: &[ParamDef], vars: &mut Vec<DestructureVar>) -> Vec<SignatureGroup> {
    let mut shape = Vec::with_capacity(params.len());
    for param in params {
        let nested = param.sub_signature.as_deref().unwrap_or_default();
        // `:a($b)` declares only `$b`, its sub-signature's variable.
        if param.named_alias {
            let mut renamed = general_shape(nested, vars);
            if let Some(outer) = &param.outer_sub_signature
                && let [SignatureGroup::Var(index)] = renamed[..]
            {
                let inner = general_shape(outer, vars);
                renamed = vec![SignatureGroup::Destructured(index, inner)];
            }
            shape.append(&mut renamed);
            continue;
        }
        match param.target {
            ParamTarget::Brackets => shape.push(SignatureGroup::Array(general_shape(nested, vars))),
            ParamTarget::Parens => shape.push(SignatureGroup::Group(general_shape(nested, vars))),
            _ => {
                vars.push(general_var(param));
                let index = vars.len() - 1;
                shape.push(if nested.is_empty() || param.name.starts_with('&') {
                    SignatureGroup::Var(index)
                } else {
                    SignatureGroup::Destructured(index, general_shape(nested, vars))
                });
            }
        }
    }
    shape
}

/// The variable the parameter `param` declares, an anonymous one if it
/// declares none.
// Cost: O(n), n = size of the parameter.
fn general_var(param: &ParamDef) -> DestructureVar {
    let name = general_var_name(param);
    let takes_rest = name
        .as_ref()
        .is_some_and(|name| name.starts_with(['@', '%']));
    DestructureVar {
        is_slurpy: takes_rest && param.slurpy && !param.double_slurpy && !param.onearg,
        is_optional: param.optional_marker,
        is_named: param.named && name.is_some(),
        default: None,
        per_var_type_constraint: param.type_constraint.clone(),
        where_constraint: param.where_constraint.as_deref().cloned(),
        // A bare `+` declares nothing.
        sigilless: param.sigilless && name.is_some(),
        name: name.unwrap_or_else(|| "__ANON_STATE#".to_string()),
        literal_value: param.literal_value.clone().map(Expr::Literal),
        param_trait: None,
        container_default: None,
        complaint: None,
    }
}

/// The declared name of a signature parameter in a declarator list's
/// spelling (`x` for `$x`, `@a`, `%h`, `&f`, `a` for `\a`), or `None` for an
/// anonymous one.
// Cost: O(1).
fn general_var_name(param: &crate::ast::ParamDef) -> Option<String> {
    let name = param.name.trim_start_matches(['*', '+', '|', ':', '\\']);
    // An anonymous parameter (`[$a, $b]` is named `@`) declares nothing.
    let bare = name.trim_start_matches(['$', '@', '%', '&']);
    if bare.is_empty()
        || bare.starts_with("__")
        || !bare.starts_with(crate::parser::helpers::is_raku_identifier_start)
    {
        return None;
    }
    Some(name.to_string())
}

/// A trait's name and its argument, with the input after them.
type ParsedTrait<'a> = (&'a str, (String, Option<Expr>));

/// A trait only a user's `trait_mod:<is>`, a role or a class can claim,
/// written after a group (`my ($a, $b) is foo(3)`); `input` starts at its
/// name. `None` for a trait of the language.
// Cost: O(n), n = length of the trait.
fn group_trait(input: &str) -> Result<Option<ParsedTrait<'_>>, PError> {
    let Ok((rest, name)) = crate::parser::stmt::qualified_ident(input) else {
        return Ok(None);
    };
    let is_type = name.starts_with(|c: char| c.is_ascii_uppercase());
    if !is_type && !crate::var_trait_lift::is_user_trait(&name) {
        return Ok(None);
    }
    let (rest, argument) = if rest.starts_with('<') {
        let (rest, words) = crate::parser::primary::angle_list(rest)?;
        (rest, Some(words))
    } else if rest.starts_with('[') && !is_type {
        let (rest, items) = crate::parser::primary::container::array_literal(rest)?;
        (rest, Some(items))
    } else if let Some(inner) = rest.strip_prefix('(') {
        let (inner, _) = ws(inner)?;
        let (inner, argument) = crate::parser::stmt::assign::parse_comma_or_expr(inner)?;
        let (inner, _) = ws(inner)?;
        let rest = inner
            .strip_prefix(')')
            .ok_or_else(|| PError::expected("closing paren of a trait argument"))?;
        (rest, Some(argument))
    } else {
        (rest, None)
    };
    let name = crate::ast::escape_user_trait(&name).into_owned();
    Ok(Some((ws(rest)?.0, (name, argument))))
}
