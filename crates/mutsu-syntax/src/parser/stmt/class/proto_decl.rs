use super::consume_raw_braced_body;
use crate::ast::Stmt;
use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult, opt_char, parse_char};
use crate::parser::stmt::sub::parse_sub_name;
use crate::parser::stmt::{block, keyword, parse_sub_traits};
use crate::symbol::Symbol;

pub fn proto_decl(input: &str) -> PResult<'_, Stmt> {
    proto_decl_scoped(input, false, false)
}

/// `proto` declaration, `is_my` / `is_our` set for the `my proto ...` /
/// `our proto ...` spellings.
pub fn proto_decl_scoped(input: &str, is_my: bool, is_our: bool) -> PResult<'_, Stmt> {
    let rest = keyword("proto", input).ok_or_else(|| PError::expected("proto declaration"))?;
    let (rest, _) = ws1(rest)?;
    crate::parser::stmt::sub::note_proto_installed(rest, is_our);
    // proto token | proto rule | proto regex | proto sub | proto method
    // `proto token` / `proto rule` / `proto regex` all declare a proto REGEX
    // (an LTM dispatcher over `name:sym<...>` candidates), never a proto sub.
    // `rule`/`regex` used to fall through to `ProtoDecl`, which registered a
    // package-level proto sub, so a second instantiation of a role carrying
    // one (a pun, then a composition) died with X::Redeclaration (#9337).
    let regex_kind = if keyword("rule", rest).is_some() {
        crate::regex_tree::RegexDeclKind::Rule
    } else if keyword("regex", rest).is_some() {
        crate::regex_tree::RegexDeclKind::Regex
    } else {
        crate::regex_tree::RegexDeclKind::Token
    };
    let is_regex_proto = keyword("token", rest).is_some()
        || keyword("rule", rest).is_some()
        || keyword("regex", rest).is_some();
    let is_method = keyword("method", rest).is_some() || keyword("submethod", rest).is_some();
    let rest = if let Some(r) = keyword("token", rest)
        .or_else(|| keyword("rule", rest))
        .or_else(|| keyword("regex", rest))
        .or_else(|| keyword("sub", rest))
        .or_else(|| keyword("submethod", rest))
        .or_else(|| keyword("method", rest))
    {
        let (r, _) = ws1(r)?;
        r
    } else {
        rest
    };
    // A private method belongs to no dispatcher: `proto method !p` declares
    // the one method of that name, and no `multi` may join it.
    if is_method && rest.starts_with('!') {
        return crate::parser::stmt::sub_param::method_decl_body(rest, false, is_our);
    }
    proto_decl_named(rest, is_regex_proto, is_method, regex_kind, is_my, is_our)
}

/// The rest of a `proto method` declaration after its keywords: its name,
/// signature, traits and `{*}` body. A slang's routine declarator after a
/// `proto` keyword reads it with the core `method-def` (#16888).
// Cost: the parse of the declaration.
pub fn proto_method_after_keyword(input: &str) -> PResult<'_, Stmt> {
    proto_decl_named(
        input,
        false,
        true,
        crate::regex_tree::RegexDeclKind::Token,
        false,
        false,
    )
}

/// The same for a `proto sub` (the core `routine-def`).
// Cost: the parse of the declaration.
pub fn proto_sub_after_keyword(input: &str) -> PResult<'_, Stmt> {
    proto_decl_named(
        input,
        false,
        false,
        crate::regex_tree::RegexDeclKind::Token,
        false,
        false,
    )
}

fn proto_decl_named(
    rest: &str,
    is_regex_proto: bool,
    is_method: bool,
    regex_kind: crate::regex_tree::RegexDeclKind,
    is_my: bool,
    is_our: bool,
) -> PResult<'_, Stmt> {
    let name_start = rest;
    // A proto rule's name takes the colon pairs a rule's does
    // (`proto token tok:sym("ab")`, #22962).
    let (rest, name) = if is_regex_proto {
        super::token_body::parse_token_like_name(rest)?
    } else {
        parse_sub_name(rest)?
    };
    let name_span = crate::parser::primary::source_span(name_start, rest);
    if (is_regex_proto || is_method) && !is_my && !is_our {
        crate::parser::useless_has::note(name_start, &name);
    }
    if !is_regex_proto && !is_method {
        // A lone `proto sub infix:<op>` (no `multi` candidates in this
        // file) still declares the operator for the rest of the scope.
        super::super::simple::register_user_sub(&name);
    }
    let (rest, _) = ws(rest)?;
    let has_signature = rest.starts_with('(');
    let mut signature_text = None;
    let (rest, (param_defs, return_type)) = if rest.starts_with('(') {
        let (r, _) = parse_char(rest, '(')?;
        let (r, _) = ws(r)?;
        let params_start = r;
        let (r, (pd, return_type)) = crate::parser::stmt::sub::parse_routine_params(r)?;
        let (r, _) = ws(r)?;
        signature_text = Some((params_start, r));
        let (r, _) = parse_char(r, ')')?;
        (r, (pd, return_type))
    } else {
        (rest, (Vec::new(), None))
    };
    let params: Vec<String> = param_defs.iter().map(|p| p.name.clone()).collect();
    let (rest, _) = ws(rest)?;
    // Parse traits (is export, etc.)
    let at = rest;
    let (rest, traits) = parse_sub_traits(at)?;
    crate::parser::stmt::decl::warn_repeated_routine(&traits.source_traits, name_start);
    let declaring = match (is_regex_proto, is_method) {
        (true, _) => "regex",
        (false, true) => "method",
        (false, false) => "sub",
    };
    crate::parser::stmt::sub::refuse_on_non_operator(&traits, declaring, &name, at)?;
    let return_type = return_type.or_else(|| traits.return_type.clone());
    // A `proto sub infix:<precedes>(...) {*}` declares the operator for the
    // rest of the scope, exactly as an `only`/`multi` sub would: `$a precedes
    // $b` must parse even before (or without) any candidate (#10516).
    if !is_method && !is_regex_proto {
        crate::parser::stmt::simple::register_user_sub(&name);
        crate::parser::stmt::simple::register_user_callable_term_symbol(&name);
        crate::parser::stmt::sub::register_parse_affecting_traits(&name, &traits);
    }
    let (rest, _) = ws(rest)?;
    // May have body or just semicolon
    let mut body = Vec::new();
    let brace = rest;
    if rest.starts_with('{') {
        // `{*}` is the proto's dispatcher, not a statement list, to rakudo.
        // The body sees the proto's sigilless / callable parameters as terms,
        // exactly as a plain `sub` body does (`proto f(\item) { item }` reads the
        // parameter, not the builtin `item`).
        let needs_scope = crate::parser::stmt::sub::any_sigilless(&param_defs)
            || crate::parser::stmt::sub::any_callable_param(&param_defs)
            || crate::parser::stmt::sub::has_type_capture(&param_defs);
        if needs_scope {
            crate::parser::stmt::simple::push_scope();
            crate::parser::stmt::simple::mark_current_scope_routine_body();
            crate::parser::stmt::sub::register_sigilless_terms(&param_defs);
            crate::parser::stmt::sub::register_callable_param_terms(&param_defs);
            crate::parser::stmt::sub::register_body_type_captures(&param_defs);
        }
        let parsed = if crate::parser::stmt::trace::is_dispatcher_body(rest) {
            crate::parser::stmt::trace::unnumbered(|| block(rest))
        } else {
            // A body other than `{*}` is a statement list a slang's wrapper sees
            // with `$*BLOCK` the proto (ADR-16888 §2.6).
            let _routine_body = (!is_regex_proto).then(|| {
                crate::parser::stmt::simple::announce_routine_body(
                    if is_method {
                        crate::rakuast::slang_block_scope::RoutineKind::Method
                    } else {
                        crate::rakuast::slang_block_scope::RoutineKind::Sub
                    },
                    &name,
                    has_signature.then_some(param_defs.as_slice()),
                )
            });
            block(rest)
        };
        if needs_scope {
            crate::parser::stmt::simple::pop_scope();
        }
        let (rest, parsed_body) = match parsed {
            Ok(ok) => ok,
            Err(error) if error.is_fatal() => return Err(error),
            Err(_) => consume_raw_braced_body(rest)?,
        };
        crate::parser::stmt::statement_boundary::require_proto_body_boundary(rest)?;
        body = parsed_body;
        if is_regex_proto {
            return Ok((
                rest,
                Stmt::ProtoToken {
                    name: Symbol::intern(&name),
                    param_defs,
                    regex_kind,
                    is_my,
                    is_our,
                },
            ));
        }
        let spans = crate::parser::stmt::sub::routine_spans(
            name_span,
            signature_text,
            &param_defs,
            Vec::new(),
            brace,
            rest,
            &body,
        );
        crate::ast::routine_trait::attach(&mut body, traits.source_traits);
        return Ok((
            rest,
            Stmt::ProtoDecl {
                spans,
                is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
                is_hoisted_copy: false,
                name: Symbol::intern(&name),
                params,
                param_defs,
                return_type,
                body,
                is_export: traits.is_export,
                export_tags: traits.export_tags.clone(),
                custom_traits: traits
                    .custom_traits
                    .iter()
                    .map(|(n, _)| n.clone())
                    .collect(),
                trait_args: traits.custom_traits.clone(),
                is_method,
                is_our,
            },
        ));
    }
    let (rest, _) = opt_char(rest, ';');
    if is_regex_proto {
        return Ok((
            rest,
            Stmt::ProtoToken {
                name: Symbol::intern(&name),
                param_defs,
                regex_kind,
                is_my,
                is_our,
            },
        ));
    }
    crate::ast::routine_trait::attach(&mut body, traits.source_traits);
    Ok((
        rest,
        Stmt::ProtoDecl {
            spans: None,
            is_hidden_from_backtrace: traits.is_hidden_from_backtrace,
            is_hoisted_copy: false,
            name: Symbol::intern(&name),
            params,
            param_defs,
            return_type,
            body,
            is_export: traits.is_export,
            export_tags: traits.export_tags.clone(),
            custom_traits: traits
                .custom_traits
                .iter()
                .map(|(n, _)| n.clone())
                .collect(),
            trait_args: traits.custom_traits.clone(),
            is_method,
            is_our,
        },
    ))
}
