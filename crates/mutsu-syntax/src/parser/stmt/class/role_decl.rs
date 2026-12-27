use super::*;
#[path = "role_header.rs"]
mod header;
use crate::meta_ns::MetaNs;

use crate::ast::{Expr, ParamDef, Stmt};
use crate::symbol::Symbol;

use crate::parser::expr::expression;
use crate::parser::helpers::{parse_trait_angle_arg, skip_balanced_parens, ws, ws1};
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::parser::stmt::sub::parse_single_param;
use crate::parser::stmt::{
    ident, keyword, package_body_block_with_captures, parse_param_list, qualified_ident,
};

pub fn role_type_param_constraint_is_known(type_name: &str) -> bool {
    let stripped = crate::type_smiley::strip_type_smiley(type_name);
    let base = stripped
        .split_once('[')
        .map(|(head, _)| head)
        .unwrap_or(stripped)
        .split_once('(')
        .map(|(head, _)| head)
        .unwrap_or(stripped);
    crate::known_types::is_known_type_constraint(base)
        || super::super::simple::is_user_declared_type(base)
        // An enum value selects a value-dispatched role candidate
        // (`role Event[ASSIGN] does Event`), as `sub f(ASSIGN)` does (#20468).
        || super::super::simple::is_user_declared_enum_value(base)
        // So does a sigilless value term (`constant ONE = 1; role R[ONE]`),
        // as `sub f(ONE)` does (#20626).
        || super::super::simple::is_user_declared_value_term(base)
        || crate::builtin_enum_consts::is_variant(base)
        || matches!(base, "True" | "False")
}

pub fn split_role_param_parts(input: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0usize;
    let mut paren = 0u32;
    let mut bracket = 0u32;
    let mut brace = 0u32;
    let mut quote: Option<char> = None;
    let mut escaped = false;
    for (idx, ch) in input.char_indices() {
        if let Some(q) = quote {
            if escaped {
                escaped = false;
                continue;
            }
            if ch == '\\' && q == '"' {
                escaped = true;
                continue;
            }
            if ch == q {
                quote = None;
            }
            continue;
        }
        match ch {
            '\'' | '"' => quote = Some(ch),
            '(' => paren += 1,
            ')' => paren = paren.saturating_sub(1),
            '[' => bracket += 1,
            ']' => bracket = bracket.saturating_sub(1),
            '{' => brace += 1,
            '}' => brace = brace.saturating_sub(1),
            ',' if paren == 0 && bracket == 0 && brace == 0 => {
                parts.push(input[start..idx].trim());
                start = idx + ch.len_utf8();
            }
            _ => {}
        }
    }
    parts.push(input[start..].trim());
    parts
}

/// The tail of a `Type ::Name` role parameter after the capture name: nothing
/// (no default) or `= <expr>`. `None` means the part is not that form at all —
/// e.g. `K::R :$r = C`, a qualified type constraint whose first segment `K`
/// happens to be a declared type — so the caller must try the general
/// single-parameter parser instead of dropping the parameter.
fn type_capture_default(rest: &str) -> Option<Option<Expr>> {
    if rest.is_empty() {
        return Some(None);
    }
    let rhs = rest.strip_prefix('=')?.trim_start();
    let (rest_after_expr, default_expr) = expression(rhs).ok()?;
    rest_after_expr
        .trim()
        .is_empty()
        .then_some(Some(default_expr))
}

/// The names a parameterized role substitutes for its parameters: a type
/// capture's name (`T` for `::T`), else the parameter's name without its sigil.
// Cost: O(p), p = number of parameters.
pub fn role_type_param_names(param_defs: &[ParamDef]) -> Vec<String> {
    param_defs
        .iter()
        .map(|pd| match pd.captured_type_name() {
            Some(captured) => captured.to_string(),
            None => pd.name.trim_start_matches(['$', '@', '%', '&']).to_string(),
        })
        .collect()
}

/// Parse optional role type parameters like `[::T]`, `[Str $x]`, or
/// `[Int $x where { ... }]`.
/// Returns both full parameter defs and plain names used for substitution.
pub fn parse_optional_role_type_params(input: &str) -> PResult<'_, (Vec<String>, Vec<ParamDef>)> {
    let (r, _) = ws(input)?;
    if !r.starts_with('[') {
        return Ok((r, (Vec::new(), Vec::new())));
    }
    let mut depth = 0u32;
    let mut end = 0usize;
    for (i, ch) in r.char_indices() {
        if ch == '[' {
            depth += 1;
        } else if ch == ']' {
            depth = depth.saturating_sub(1);
            if depth == 0 {
                end = i;
                break;
            }
        }
    }
    if end == 0 {
        return Err(PError::expected("']'"));
    }
    let content = &r[1..end];
    let normalized_content = content
        .replace("= my role {", "= role {")
        .replace("= my class {", "= class {")
        .replace("= my grammar {", "= grammar {");
    for part in normalized_content.split(',') {
        let trimmed = part.trim();
        if let Some(stripped) = trimmed.strip_prefix("::")
            && let Ok((rest_after_ident, _)) = ident(stripped)
            && rest_after_ident.starts_with('?')
        {
            return Err(PError::fatal("X::Syntax::Malformed".to_string()));
        }
    }
    if normalized_content == content
        && let Ok((params_start, _)) = ws(&r[1..])
        && let Ok((after_params, param_defs)) = parse_param_list(params_start)
        && let Ok((after_params, _)) = ws(after_params)
        // `::T = 42` is read below.
        && !after_params.starts_with('=')
    {
        let Ok((rest, _)) = parse_char(after_params, ']') else {
            return Err(PError::malformed("parameter", after_params));
        };
        for pd in &param_defs {
            if pd.target == crate::ast::ParamTarget::TypeOnly
                && let Some(tc) = pd.type_constraint.as_deref()
                && !tc.starts_with("::")
                && !role_type_param_constraint_is_known(tc)
            {
                let name = tc.split('[').next().unwrap_or(tc);
                return Err(crate::parser::stmt::decl::refusal(
                    "X::Parameter::InvalidType",
                    &format!("Invalid typename '{name}' in parameter declaration."),
                    &[("typename", name)],
                    type_parameter_place(params_start, name),
                ));
            }
        }
        let params = role_type_param_names(&param_defs);
        let (rest, _) = ws(rest)?;
        return Ok((rest, (params, param_defs)));
    }

    // Fallback: parse each top-level parameter item independently so defaults
    // like `::T = 42` or `::T = my role { ... }` still preserve ParamDef data.
    let mut params = Vec::new();
    let mut param_defs = Vec::new();
    for part in split_role_param_parts(&normalized_content) {
        if part.is_empty() {
            continue;
        }
        // A nameless capture `role R[::]` still takes one argument: it binds
        // as an anonymous positional so `R[Int]` resolves a candidate.
        if part == "::"
            && let Ok((rest, pd)) = parse_single_param("$")
            && rest.trim().is_empty()
        {
            params.push(pd.name.trim_start_matches('$').to_string());
            param_defs.push(pd);
            continue;
        }
        if let Some((constraint_part, capture_part)) = part.split_once("::") {
            let constraint = constraint_part.trim();
            let capture_part = capture_part.trim();
            if !constraint.is_empty()
                && role_type_param_constraint_is_known(constraint)
                && let Ok((rest_after_name, name)) = ident(capture_part)
                && let Some(default) = type_capture_default(rest_after_name.trim_start())
            {
                params.push(name.clone());
                param_defs.push(ParamDef {
                    implicit_invocant: Default::default(),
                    does_target: Default::default(),
                    elems_exposed: Default::default(),
                    elems_slipped: Default::default(),
                    target: Default::default(),
                    spans: Default::default(),
                    trait_host: Default::default(),
                    type_capture: None,
                    type_capture_smiley: None,
                    name,
                    default,
                    multi_invocant: true,
                    required: false,
                    named: false,
                    named_alias: false,
                    slurpy: false,
                    double_slurpy: false,
                    onearg: false,
                    sigilless: false,
                    type_constraint: Some(constraint.to_string()),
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
                });
                continue;
            }
        }
        if let Some(after_capture) = part.strip_prefix("::")
            && let Ok((rest_after_name, name)) = ident(after_capture)
        {
            let rest_after_name = rest_after_name.trim_start();
            if let Some(rhs) = rest_after_name.strip_prefix('=') {
                let rhs = rhs.trim_start();
                if let Ok((rest_after_expr, default_expr)) = expression(rhs)
                    && rest_after_expr.trim().is_empty()
                {
                    params.push(name.clone());
                    param_defs.push(ParamDef {
                        implicit_invocant: Default::default(),
                        does_target: Default::default(),
                        elems_exposed: Default::default(),
                        elems_slipped: Default::default(),
                        spans: Default::default(),
                        trait_host: Default::default(),
                        type_capture: None,
                        type_capture_smiley: None,
                        name: format!("{}{}", crate::ast::TYPE_CAPTURE_PREFIX, name),
                        target: crate::ast::ParamTarget::TypeCapture,
                        default: Some(default_expr),
                        multi_invocant: true,
                        required: false,
                        named: false,
                        named_alias: false,
                        slurpy: false,
                        double_slurpy: false,
                        onearg: false,
                        sigilless: false,
                        type_constraint: Some(format!("::{}", name)),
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
                    });
                    continue;
                }
            }
        }
        let single = parse_single_param(part);
        if let Err(error) = &single
            && error.is_fatal()
        {
            return Err(error.clone());
        }
        if let Ok((rest, pd)) = single
            && rest.trim().is_empty()
        {
            let name = if let Some(captured) = pd.captured_type_name() {
                captured.to_string()
            } else {
                pd.name.trim_start_matches(['$', '@', '%', '&']).to_string()
            };
            params.push(name);
            param_defs.push(pd);
            continue;
        }
        if let Some(stripped) = part.strip_prefix("::") {
            let name_part = stripped.trim();
            if let Ok((_, name)) = ident(name_part) {
                params.push(name);
            }
        }
    }
    let (rest, _) = ws(&r[end + 1..])?;
    Ok((rest, (params, param_defs)))
}

/// Where the parameter of type `name` in the list that `params` starts with is
/// refused: behind the bracket or the separator ahead of it.
// Cost: O(n), n = length of `params`.
fn type_parameter_place<'a>(params: &'a str, name: &str) -> &'a str {
    params
        .match_indices(name)
        .map(|(at, _)| params[..at].trim_end())
        .find(|ahead| ahead.is_empty() || ahead.ends_with([',', ';']))
        .map_or(params, |ahead| &params[ahead.len()..])
}

/// Parse `role` declaration.
pub fn role_decl(input: &str) -> PResult<'_, Stmt> {
    role_decl_with_keyword(input, "role")
}

/// Parse a role declaration introduced by `kw` instead of the literal `role`.
///
/// A slang can add a package declarator that builds a role (`$*PKGDECL` is
/// `'role'`) under its own keyword — `test-bundle`, from Test::Async
/// (ADR-0091). Such a declarator is a peer of `role`, so it accepts exactly
/// the same syntax; only the marker trait naming the keyword differs, which
/// is what tells registration which metaclass to attach.
pub fn role_decl_with_keyword<'a>(input: &'a str, kw: &str) -> PResult<'a, Stmt> {
    role_decl_parts(input, kw, false)
}

/// Parse a named `role R ... { ... }` as a term, leaving a trailing postfix
/// (`role R is tr { ... }.new`) for the caller. The expression path uses this
/// so a term-position role gets the full statement header (traits, `does`,
/// adverbs) instead of a name-and-block subset (#22065).
pub fn role_decl_term(input: &str) -> PResult<'_, Stmt> {
    role_decl_parts(input, "role", true)
}

fn role_decl_parts<'a>(input: &'a str, kw: &str, as_term: bool) -> PResult<'a, Stmt> {
    let rest = keyword(kw, input).ok_or_else(|| PError::expected("role declaration"))?;
    let (rest, _) = ws1(rest)?;
    let name_start = rest;
    let (rest, name) = match rest.strip_prefix("::") {
        // `role :: does Callable { }`: the null name.
        Some(after)
            if as_term
                && !after.starts_with('(')
                && !after.starts_with(crate::parser::helpers::is_raku_identifier_start) =>
        {
            (after, crate::parser::next_anon_role_name())
        }
        _ => crate::parser::stmt::sub::declared_or_known_name(rest)?,
    };
    let name_span = crate::parser::primary::source_span(name_start, rest);
    check_pseudo_package_in_decl(&name)?;
    let (mut rest, (mut type_params, mut type_param_defs)) = parse_optional_role_type_params(rest)?;
    // Parse optional type adverbs (:ver<...>, :auth<...>, :api<...>)
    let (rest2, traits) = parse_declarator_traits(rest)?;
    let (rest2, _) = ws(rest2)?;
    rest = rest2;
    // The signature may also FOLLOW the adverbs — the order Raku itself uses:
    // `role JSON::Class:ver<0.0.21>:auth<zef:jonathanstowe>[Bool :$opt-in]`.
    if type_params.is_empty() && rest.starts_with('[') {
        let (rest2, (tp, tpd)) = parse_optional_role_type_params(rest)?;
        let (rest2, _) = ws(rest2)?;
        type_params = tp;
        type_param_defs = tpd;
        rest = rest2;
    }
    let (
        after_header,
        header::Header {
            parent_roles,
            mut is_hidden_role,
            mut role_is_rw,
            repr: role_repr,
            is_export,
            export_tags,
            mut custom_traits,
            mut written,
        },
    ) = header::parse(name_start, rest)?;
    rest = after_header;
    super::package_syntax::require_definition(name_start, rest, "role")?;
    super::package_syntax::require_block(rest, "role")?;

    // A role can refer to itself from its own methods. Register its name before
    // parsing the body so `when RoleName { ... }` is recognized as a type
    // matcher instead of a bareword call that gobbles the block.
    super::super::simple::register_user_type(&name);
    // No package path is pushed for a role body: the scope inside a role is
    // generic, so Raku refuses to install an `our`-scoped declaration there and
    // there is no composed name to register.
    // A role body parses like any other block. It used to fall back to
    // `consume_raw_braced_body` on a non-fatal failure, which DISCARDED the
    // whole body: `role R { method m(::T R:D: $x) { 1 } }` compiled to an empty
    // role and the call site then died with "No such method", with no
    // diagnostic pointing at the signature that had not parsed (#7984). A role
    // body that does not parse is a parse error, exactly as a class body is.
    let sigilless_terms: Vec<&str> = type_param_defs
        .iter()
        .filter(|pd| pd.sigilless)
        .map(|pd| pd.name.as_str())
        .collect();
    // A type capture `::T` is a term too: `T($v)` calls the bound type, a
    // coercion (#18939).
    let captures: Vec<&str> = type_param_defs
        .iter()
        .filter_map(|pd| pd.name.strip_prefix(crate::ast::TYPE_CAPTURE_PREFIX))
        .collect();
    let is_names = parent_roles.iter().filter(|(_, _, from_is)| *from_is);
    // The `BEGIN`s of a declaration in term position keep running where they are.
    if !as_term {
        super::super::simple::note_type_traits(&custom_traits, is_names.map(|(name, ..)| name));
    }
    let brace = rest;
    let (role_full_name, package_depth) = super::super::simple::role_full_name(&name);
    let role_body = super::super::simple::enter_role_body(role_full_name, package_depth);
    ROLE_TYPE_CAPTURES.with(|c| {
        c.borrow_mut()
            .push(captures.iter().map(|s| s.to_string()).collect())
    });
    let parsed = package_body_block_with_captures(rest, &sigilless_terms, &captures);
    ROLE_TYPE_CAPTURES.with(|c| c.borrow_mut().pop());
    let (rest, mut body) = parsed?;
    drop(role_body);
    let spans = crate::parser::stmt::sub::package_spans(name_span, brace, rest, &body);
    crate::rakuast::nested_methods::hoist(&mut body);
    let source = super::BodySource {
        start: brace,
        rest,
        name: name_span,
    };
    super::reject_duplicate_methods(&name, &body, true, &source)?;
    super::reject_duplicate_attributes(&name, &body)?;
    // Handle `also is rw;` in the role body
    written.extend(super::written_also_traits(&mut body));
    body.retain(|stmt| {
        if stmt_is_also_is_rw(stmt) {
            role_is_rw = true;
            false
        } else {
            true
        }
    });
    // `also is Parent;` in the role body is the header's `role R is Parent`
    // (Gnome::Gio::EmblemedIcon: `unit role ...; also is Gnome::GObject::Object;`).
    let mut also_parents = Vec::new();
    body.retain(|stmt| {
        if super::stmt_is_also_is_hidden(stmt) {
            is_hidden_role = true;
            false
        } else if let Some(applied) = super::stmt_also_is_trait(stmt) {
            custom_traits.push(applied);
            false
        } else if let Some(parent) = stmt_also_parent(stmt) {
            also_parents.push(parent);
            false
        } else {
            true
        }
    });
    body.splice(0..0, super::role_parent_clauses(also_parents));
    if is_hidden_role {
        body.insert(
            0,
            Stmt::DoesDecl {
                name: Symbol::intern("__mutsu_role_hidden__"),
                args: None,
                from_is: false,
                also: false,
            },
        );
    }
    for (role_name, args, from_is) in parent_roles.into_iter().rev() {
        body.insert(
            0,
            Stmt::DoesDecl {
                name: Symbol::intern(&role_name),
                args,
                from_is,
                also: false,
            },
        );
    }
    crate::ast::routine_trait::attach(&mut body, written);
    // `role R { ... }.^name` is one expression; see `reject_trailing_postfix`.
    if !as_term {
        super::reject_trailing_postfix(rest)?;
    }

    let declarator = if kw != "role" {
        Some(kw.to_string())
    } else {
        super::super::simple::superseded_declarator("role")
    };
    let role_stmt = Stmt::RoleDecl {
        spans,
        name: Symbol::intern(&name),
        type_params,
        type_param_defs,
        is_export,
        export_tags,
        body,
        is_rw: role_is_rw,
        is_lexical: super::super::simple::hides_used_type(&name),
        language_version: super::super::simple::current_language_version(),
        custom_traits,
        decl_id: crate::ast::next_class_decl_id(),
        marks: crate::ast::PackageMarks {
            declarator,
            role_repr,
            ..Default::default()
        },
    };
    // The ver/auth/api traits become the declaration's header adverbs, like
    // a class declaration's.
    let adverbs = traits
        .into_iter()
        .filter(|(trait_name, _)| matches!(trait_name.as_str(), "ver" | "auth" | "api"))
        .collect();
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_package_header(
            role_stmt,
            &name,
            crate::ast::package_header::Header {
                adverbs,
                export_tags: None,
            },
        ),
    ))
}

thread_local! {
    /// The type captures (`::T`) of the role bodies around the parse
    /// position, innermost last.
    static ROLE_TYPE_CAPTURES: std::cell::RefCell<Vec<Vec<String>>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Whether `name` is a type capture of a role whose body encloses the parse
/// position: `has T:D $!x` in `role R[::T]` is checked only once the role is
/// instantiated (#22962).
// Cost: O(c), c = captures of the enclosing roles.
pub(in crate::parser) fn is_role_type_capture(name: &str) -> bool {
    ROLE_TYPE_CAPTURES.with(|c| c.borrow().iter().any(|caps| caps.iter().any(|n| n == name)))
}
