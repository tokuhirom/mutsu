use crate::ast::{ParamDef, Stmt, collect_placeholders_shallow};
use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::symbol::Symbol;

pub fn mark_params_as_invocant(params: &mut [ParamDef]) {
    for param in params {
        param.is_invocant = true;
    }
}

/// `only method ...` / `only submethod ...`: `only` is the default
/// (non-multi) dispatch declarator, so it is skipped. Left behind as a word of
/// its own it was "Two terms in a row" (`Cro::HTTP::Server`'s
/// `only method new`, #10257).
fn skip_only_declarator<'a>(input: &'a str, kw: &str) -> &'a str {
    if let Some(r) = super::super::keyword("only", input)
        && let Ok((r, _)) = ws1(r)
        && super::super::keyword(kw, r).is_some()
    {
        return r;
    }
    input
}

/// The whitespace between `method` and its name, which a private (`!`) or
/// meta (`^`) name may omit: `method!sjn { ... }` (Manifest::StopWar).
fn ws_before_method_name(r: &str) -> PResult<'_, ()> {
    if r.starts_with(['!', '^']) {
        return Ok((r, ()));
    }
    ws1(r)
}

/// Leaves `method m { … }(A)` and `method m { … }.name` to the expression
/// parser: the declaration is a term there, and the postfix applies to the
/// method it makes.
// Cost: O(w), w = the blanks ahead of the postfix.
fn refuse_called_on_the_spot(stmt: &Stmt, rest: &str) -> Result<(), PError> {
    if matches!(stmt, Stmt::MethodDecl { multi: false, .. }) && rest.starts_with('(')
        || takes_postfix(rest)
    {
        return Err(PError::expected("statement end after a method declaration"));
    }
    Ok(())
}

/// Whether a postfix follows a declaration that ends ahead of `rest`: a method
/// call on its line, or a subscript right behind the `}`.
// Cost: O(w), w = the blanks ahead of the postfix.
pub fn takes_postfix(rest: &str) -> bool {
    rest.starts_with(['[', '»'])
        || rest.starts_with(">>.")
        || rest
            .trim_start_matches([' ', '\t'])
            .strip_prefix('.')
            .is_some_and(|call| !call.starts_with('.'))
}

/// Parse `method` declaration.
pub fn method_decl(input: &str) -> PResult<'_, Stmt> {
    let written = input;
    let input = skip_only_declarator(input, "method");
    let only = input.len() != written.len();
    let (rest, mut stmt) = method_decl_after_only(input)?;
    refuse_called_on_the_spot(&stmt, rest)?;
    if only {
        super::super::sub::mark_only(&mut stmt);
    }
    Ok((rest, stmt))
}

fn method_decl_after_only(input: &str) -> PResult<'_, Stmt> {
    let (rest, multi) = if let Some(r) = super::super::keyword("multi", input) {
        let (r, _) = ws1(r)?;
        let r = super::super::keyword("method", r)
            .ok_or_else(|| PError::expected("method declaration"))?;
        let (r, _) = ws_before_method_name(r)?;
        (r, true)
    } else {
        let r = super::super::keyword("method", input)
            .ok_or_else(|| PError::expected("method declaration"))?;
        let (r, _) = ws_before_method_name(r)?;
        (r, false)
    };
    method_decl_body(rest, multi, false)
}

/// Parse `submethod` declaration (treated like method, not inherited by subclasses).
/// Accepts an optional `multi` declarator prefix (`multi submethod foo(...) {...}`).
pub fn submethod_decl(input: &str) -> PResult<'_, Stmt> {
    let written = input;
    let input = skip_only_declarator(input, "submethod");
    let only = input.len() != written.len();
    let (rest, mut stmt) = submethod_decl_after_only(input)?;
    refuse_called_on_the_spot(&stmt, rest)?;
    if only {
        super::super::sub::mark_only(&mut stmt);
    }
    Ok((rest, stmt))
}

fn submethod_decl_after_only(input: &str) -> PResult<'_, Stmt> {
    let (r, multi) = if let Some(r) = super::super::keyword("multi", input) {
        let (r, _) = ws1(r)?;
        let r = super::super::keyword("submethod", r)
            .ok_or_else(|| PError::expected("submethod declaration"))?;
        let (r, _) = ws_before_method_name(r)?;
        (r, true)
    } else {
        let r = super::super::keyword("submethod", input)
            .ok_or_else(|| PError::expected("submethod declaration"))?;
        let (r, _) = ws_before_method_name(r)?;
        (r, false)
    };
    method_decl_body_with_my(r, multi, false, false, true)
}

pub fn method_decl_body(input: &str, multi: bool, is_our: bool) -> PResult<'_, Stmt> {
    method_decl_body_with_my(input, multi, is_our, false, false)
}

pub fn method_decl_body_my(input: &str, multi: bool, is_our: bool) -> PResult<'_, Stmt> {
    method_decl_body_with_my(input, multi, is_our, true, false)
}

/// A named `method NAME ...` / `submethod NAME ...` written in expression
/// position: retains its default method scope and yields a Method value.
pub fn expr_position_method_decl(input: &str, is_submethod: bool) -> PResult<'_, Stmt> {
    method_decl_body_with_my(input, false, false, false, is_submethod)
}

fn method_decl_body_with_my(
    input: &str,
    multi: bool,
    is_our: bool,
    is_my: bool,
    is_submethod: bool,
) -> PResult<'_, Stmt> {
    let (rest, is_private) = if let Some(rest) = input.strip_prefix('!') {
        (rest, true)
    } else {
        (input, false)
    };
    // Handle ^name metamethods (e.g., method ^foo(Mu) { ... })
    let (rest, is_meta) = if let Some(r) = rest.strip_prefix('^') {
        (r, true)
    } else {
        (rest, false)
    };
    let rest = super::super::sub::after_leading_name_colons(rest);
    let name_start = rest;
    let (rest, name, name_expr) = if rest.starts_with("::") {
        let (rest, (name, expr)) = super::super::sub::parse_indirect_decl_name(rest)?;
        let name = if is_meta { format!("^{}", name) } else { name };
        (rest, name, Some(expr))
    } else {
        let (rest, name) = super::super::sub::parse_method_sub_name(rest)?;
        let name = if is_meta { format!("^{}", name) } else { name };
        (rest, name, None)
    };
    let name_span = crate::parser::primary::source_span(name_start, rest);
    let name_written = &name_start[..name_start.len() - rest.len()];
    let (rest, _) = ws(rest)?;

    let mut signature_start = None;
    let has_signature = rest.starts_with('(');
    let (rest, (params, param_defs, param_return_type)) = if rest.starts_with('(') {
        let (r, _) = parse_char(rest, '(')?;
        let (r, _) = ws(r)?;
        let sig_from = r;
        let (r, (pd, rt)) = super::super::sub::parse_routine_params(r)?;
        signature_start = Some((sig_from, r));
        super::super::sub::validate_signature_params(&pd, sig_from)?;
        // In BUILD/TWEAK submethods, reject $.x (public accessor twigil) parameters
        // as X::Syntax::VirtualCall — the object is not fully constructed yet.
        if name == "BUILD" || name == "TWEAK" {
            for p in &pd {
                if p.name.starts_with('.') {
                    let call = format!("$.{}", &p.name[1..]);
                    let msg = format!(
                        "X::Syntax::VirtualCall: Virtual method call {} may not be used on partially constructed object",
                        call
                    );
                    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                    attrs.insert(
                        "message",
                        crate::ast::compile_error::ErrAttr::str(msg.clone()),
                    );
                    attrs.insert("call", crate::ast::compile_error::ErrAttr::str(call));
                    let ex = crate::ast::compile_error::CompileError::make_instance(
                        Symbol::intern("X::Syntax::VirtualCall"),
                        attrs,
                    );
                    return Err(PError::fatal_with_exception(msg, Box::new(ex)));
                }
            }
        }
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let names: Vec<String> = pd.iter().map(|p| p.name.clone()).collect();
        (r, (names, pd, rt))
    } else {
        (rest, (Vec::new(), Vec::new(), None))
    };

    let at = rest;
    let (rest, mut traits) = super::super::sub::parse_sub_traits(at)?;
    crate::parser::stmt::decl::default_trait::evaluate_deprecation(
        &mut traits.custom_traits,
        &name,
        at,
    )?;
    crate::parser::stmt::decl::warn_repeated_routine(&traits.source_traits, name_start);
    super::super::will_complain::refuse_routine(&traits.custom_traits, "a method", &name, at)?;
    super::super::sub::refuse_on_non_operator(
        &traits,
        if is_submethod { "submethod" } else { "method" },
        &name,
        at,
    )?;
    super::super::sub::require_routine_block(ws(rest)?.0)?;
    let return_type = traits.return_type.take().or(param_return_type);
    let slurpy_scope = super::super::sub::enter_routine_body(&param_defs, true);
    let brace = rest;
    let routine_body = super::super::simple::announce_routine_body(
        if is_submethod {
            crate::rakuast::slang_block_scope::RoutineKind::Submethod
        } else {
            crate::rakuast::slang_block_scope::RoutineKind::Method
        },
        &name,
        has_signature.then_some(param_defs.as_slice()),
    );
    let (rest, mut body) = if param_defs.iter().any(|p| p.sigilless)
        || super::super::sub::any_callable_param(&param_defs)
        || super::super::sub::has_type_capture(&param_defs)
    {
        // When there are sigilless params, register them as term symbols in the
        // block scope so bare references resolve to the parameter rather than to
        // a builtin/keyword of the same name (e.g. `method m(\times) { times }`).
        let (r, _) = parse_char(rest, '{')?;
        super::super::simple::push_scope();
        super::super::simple::mark_current_scope_routine_body();
        super::super::simple::mark_current_scope_self_available();
        for pd in &param_defs {
            if pd.sigilless {
                super::super::simple::register_sigilless_variable(&pd.name);
            }
        }
        // A `&done` / `&emit` parameter shadows the keyword of the same name,
        // as in a sub (`Tappable.tap(&emit, &done, &quit, &tap)`).
        super::super::sub::register_callable_param_terms(&param_defs);
        super::super::sub::register_body_type_captures(&param_defs);
        let mut result = super::super::block_inner(r);
        super::super::simple::finish_block_anon_states(&mut result);
        super::super::simple::pop_scope();
        let (rest, mut body) = result?;
        super::super::sub::hoist_nested_also(&r[..r.len() - rest.len()], &mut body);
        (rest, body)
    } else {
        super::super::method_block(rest)?
    };
    drop(routine_body);
    drop(slurpy_scope);
    // When no explicit signature is given, collect placeholder variables
    // (@_, $^a, $^b, etc.) from the body as implicit parameters.
    let (params, param_defs) = if params.is_empty() && param_defs.is_empty() {
        let placeholders = collect_placeholders_shallow(&body);
        if placeholders.is_empty() {
            (params, param_defs)
        } else {
            (placeholders, Vec::new())
        }
    } else {
        (params, param_defs)
    };
    let mut param_defs = param_defs;
    crate::ast::does_target::mark_does_targets(&name, &mut param_defs, &body);
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
    traits.take_also(&mut body);
    crate::parser::heredoc_timing::check_routine(
        input,
        rest,
        return_type.as_deref(),
        &traits.custom_traits,
    )?;
    crate::parser::heredoc_timing::note_routine(input, rest, &format!(".{name}"), &body);
    crate::ast::routine_trait::attach(&mut body, traits.source_traits);
    let mut spans = super::super::sub::routine_spans(
        name_span,
        signature_start,
        &param_defs,
        traits.source_spans,
        brace,
        rest,
        &body,
    );
    super::super::sub::note_written_spans(&mut spans, &name, name_written);
    if !is_my && !is_our && name_expr.is_none() {
        crate::parser::useless_has::note(input, &name[usize::from(is_meta)..]);
    }
    Ok((
        rest,
        Stmt::MethodDecl {
            is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
            nested_capture_index: None,
            nested_capture_names: Vec::new(),
            nested_capture_subs: Vec::new(),
            spans,
            value_prototype: None,
            name: Symbol::intern(&name),
            name_expr,
            params,
            param_defs,
            body,
            multi,
            is_rw: traits.is_rw,
            is_raw: traits.is_raw,
            is_private,
            is_our,
            is_my,
            is_submethod,
            return_type,
            is_default_candidate: traits.custom_traits.iter().any(|(t, _)| t == "default"),
            deprecated_message: traits.custom_traits.iter().find_map(|(t, _)| {
                if t == "DEPRECATED" {
                    Some(String::new())
                } else {
                    t.strip_prefix("DEPRECATED:").map(|msg| msg.to_string())
                }
            }),
            handles: traits.handles.clone(),
            // `__`-prefixed entries are internal parser markers, not user
            // traits; every consumer of `MethodDecl.custom_traits` that
            // applies user traits skips them.
            custom_traits: traits
                .custom_traits
                .iter()
                .filter(|(t, arg)| {
                    // A message evaluated at declaration time keeps its
                    // expression: `("DEPRECATED", Some(expr))`.
                    t != "default"
                        && (t != "DEPRECATED" || arg.is_some())
                        && !t.starts_with("DEPRECATED:")
                })
                .cloned()
                .collect(),
            is_export: traits.is_export,
            export_tags: traits.export_tags.clone(),
        },
    ))
}
