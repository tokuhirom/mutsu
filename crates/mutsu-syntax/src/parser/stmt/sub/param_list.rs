use super::*;

/// Build an `X::Parameter::InvalidType` for a `:D`/`:U`/`:_` smiley that trails
/// a parameter after whitespace (`$x :D`) instead of attaching to a type
/// (`Int:D $x`). Raku reports the smiley letter as a bogus typename.
pub fn invalid_param_smiley_error(smiley: &str) -> PError {
    let msg = format!("Invalid typename '{}' in parameter declaration.", smiley);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    attrs.insert(
        "typename",
        crate::ast::compile_error::ErrAttr::str(smiley.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Parameter::InvalidType"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Build an anonymous invocant `ParamDef` for a typed invocant marker (`Foo:`,
/// `Foo:D:`). The param is named `self` (the implicit invocant name) and
/// carries the full type constraint, the smiley included, so multi-dispatch
/// can select on the invocant's type and definedness.
///
/// `head` is the source the marker was read from: the type written at its
/// start (`A:D` of `A:D: $x`) is the parameter's range (ADR-10723 Stage 2).
pub fn make_typed_invocant_param(invocant_type: String, head: &str) -> ParamDef {
    let mut p = crate::parser::stmt::sub_param::make_param("self".to_string());
    if head.starts_with(invocant_type.as_str()) {
        let written = crate::parser::primary::source_span(head, &head[invocant_type.len()..]);
        p.spans.param = written;
        p.spans.type_ = written;
    }
    p.type_constraint = Some(invocant_type);
    p.is_invocant = true;
    p.implicit_invocant = true;
    p
}

/// Split a leading `::T` type capture off an invocant marker:
/// `method merge(::T CRDT:D: $x)` captures the invocant's type as `T` *and*
/// constrains it to `CRDT:D` (#7984).
///
/// Only consumes the capture when a nominal invocant marker really follows, so
/// `::T: $x` (capture-only invocant) and `::T $x` (an ordinary captured
/// parameter) keep their existing readings. Returns the input unchanged with
/// `None` otherwise.
pub fn split_invocant_type_capture(input: &str) -> (&str, Option<String>) {
    let Some((after_capture, name)) = crate::parser::stmt::sub_param::strip_type_capture(input)
    else {
        return (input, None);
    };
    let Ok((after_ws, _)) = ws(after_capture) else {
        return (input, None);
    };
    if parse_implicit_invocant_marker(after_ws).is_none() {
        return (input, None);
    }
    (after_ws, Some(name))
}

/// Strip sigil prefix from a parameter name, returning the bare name.
pub fn strip_param_sigil(name: &str) -> &str {
    name.strip_prefix('@')
        .or_else(|| name.strip_prefix('%'))
        .or_else(|| name.strip_prefix('&'))
        .unwrap_or(name)
}

/// Whether the parser made `name` up for a parameter without one: an anonymous
/// one, a bare `|`, or the pattern of a `for` block (`-> [[$b]]`).
// Cost: O(1).
fn is_generated_name(name: &str) -> bool {
    name.starts_with("__ANON_")
        || name == "_capture"
        || name.starts_with(crate::parser::stmt::control::FOR_UNPACK)
}

/// Collect the variables a parameter's sub-signature declares.
///
/// Placeholders that only hold a pattern (`__subsig__`, an anonymous `@`/`%`
/// as in `:out([$a?, :pass($p) = True])`) declare nothing themselves; a nested
/// named alias's own name is an argument KEY, not a variable. Both still
/// recurse so the names inside them are counted exactly once.
fn collect_sub_signature_vars(sub_params: &[ParamDef], out: &mut Vec<String>) {
    for sp in sub_params {
        out.extend(error_variable(sp));
        let name = sp.name.as_str();
        let bare = strip_param_sigil(name);
        let declares = !(sp.named_alias
            || name.is_empty()
            || matches!(name, "@" | "%" | "&")
            || sp.is_parens()
            || sp.is_literal()
            || sp.is_type_only()
            // A type capture (`::T`) may be written twice.
            || name.starts_with(crate::ast::TYPE_CAPTURE_PREFIX)
            || is_generated_name(bare));
        if declares {
            let display = if name.starts_with(['@', '%', '&']) || sp.sigilless {
                name.to_string()
            } else {
                format!("${}", name)
            };
            out.push(display);
        }
        if let Some(nested) = &sp.sub_signature {
            collect_sub_signature_vars(nested, out);
        }
    }
}

/// The refusal of the variable `symbol`, declared again right before `after`.
// Cost: O(|symbol|).
pub(in crate::parser) fn redeclared_variable(symbol: &str, after: &str) -> PError {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let mut attrs = ErrAttrs::new();
    attrs.insert("symbol", ErrAttr::str(symbol.to_string()));
    attrs.insert("what", ErrAttr::str("symbol".to_string()));
    let exception = CompileError::make_instance(Symbol::intern("X::Redeclaration"), attrs);
    PError::fatal_with_exception_at(
        format!("X::Redeclaration: Redeclaration of symbol '{symbol}'."),
        Box::new(exception),
        after,
    )
}

/// The `@!` or `&/` that the parameter `param` is written as. It names no
/// variable, and still no signature may declare it twice.
// Cost: O(n), n = length of the parameter.
fn error_variable(param: &ParamDef) -> Option<String> {
    let unnamed = crate::ast::is_anonymous_param_name(&param.name)
        || matches!(param.name.as_str(), "@" | "%" | "&");
    if !unnamed {
        return None;
    }
    let text = crate::parser::primary::span_text::span_text(param.spans.param)?;
    let at = text.find(['@', '%', '&', '$', '(', '['])?;
    crate::parser::stmt::error_variable(&text[at..]).map(str::to_string)
}

/// Check for duplicate parameter names in a signature.
/// Anonymous parameters (e.g. `$`, `@`, `%`) are excluded.
pub fn check_duplicate_params(params: &[ParamDef]) -> Result<(), PError> {
    let mut seen = std::collections::HashSet::new();
    // Track named parameter base names (without sigils) to detect NameClash
    let mut seen_named_bases = std::collections::HashMap::<String, String>::new();

    // Collect all variable names including those from sub-signatures of renamed params
    // (e.g. :foo($x) produces variable $x which must not clash with :$x)
    let mut all_var_names: Vec<String> = Vec::new();

    for p in params {
        let name = &p.name;
        all_var_names.extend(error_variable(p));
        let name_without_sigil = strip_param_sigil(name);
        // What a positional parameter unpacks into (`($a, $b)`, `@a [$b]`) are
        // variables of the same scope (#24325).
        if !p.named
            && let Some(sub_params) = &p.sub_signature
        {
            collect_sub_signature_vars(sub_params, &mut all_var_names);
        }
        if name.is_empty()
            || matches!(name.as_str(), "@" | "%" | "&")
            || is_generated_name(name_without_sigil)
            // A bare `::T` is a placeholder too, but it declares `T`: two of
            // them are a redeclaration.
            || p.is_type_only()
            || p.is_literal()
            || p.is_parens()
        {
            continue;
        }
        // Reconstruct the display name with sigil for error message
        let display_name = if name.starts_with(crate::ast::TYPE_CAPTURE_PREFIX) {
            name.strip_prefix(crate::ast::TYPE_CAPTURE_PREFIX)
                .unwrap_or(name)
                .to_string()
        } else if name.starts_with('@')
            || name.starts_with('%')
            || name.starts_with('&')
            || p.sigilless
        {
            name.clone()
        } else {
            format!("${}", name)
        };
        // A named ALIAS's outer name is the external argument KEY, not a variable
        // it declares: `:s(:$font-size)` declares `$font-size` and nothing
        // spelled `$s`. Counting it as a declared variable made an ordinary
        // positional `$s` in the same signature a false X::Redeclaration —
        // `multi sub html-table-highlight(Str:D $s, …, :s(:$font-size) = Whatever)`
        // (Data::Translators, #7954) is perfectly good Raku. The variable the
        // alias really binds is the inner sub-signature param, collected into
        // `all_var_names` below; the KEY's uniqueness is the NameClash check
        // that follows, which is also the error rakudo reports for a repeat.
        if !p.named_alias && !seen.insert(display_name.clone()) {
            let msg = format!(
                "X::Redeclaration: Redeclaration of symbol '{}'.",
                display_name
            );
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "symbol",
                crate::ast::compile_error::ErrAttr::str(display_name),
            );
            attrs.insert(
                "what",
                crate::ast::compile_error::ErrAttr::str("symbol".to_string()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Redeclaration"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }

        // For named params, check that the base name (without sigil) is unique
        // e.g. :$a and :@a share base name "a" → X::Signature::NameClash
        if p.named {
            let base = name_without_sigil.to_string();
            if !base.is_empty() {
                if let Some(prev_display) = seen_named_bases.get(&base) {
                    // Same base spelled differently (`:$a` and `:@a`) is a
                    // NameClash; spelled identically it is an ordinary duplicate
                    // and the Redeclaration above already reported it — except
                    // for an alias, which that check no longer sees, and whose
                    // repeated key rakudo calls a NameClash anyway.
                    if *prev_display != display_name || p.named_alias {
                        let msg = format!(
                            "X::Signature::NameClash: Name {} used for more than one named parameter",
                            base
                        );
                        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                        attrs.insert("name", crate::ast::compile_error::ErrAttr::str(base));
                        attrs.insert(
                            "message",
                            crate::ast::compile_error::ErrAttr::str(msg.clone()),
                        );
                        let ex = crate::ast::compile_error::CompileError::make_instance(
                            Symbol::intern("X::Signature::NameClash"),
                            attrs,
                        );
                        return Err(PError::fatal_with_exception(msg, Box::new(ex)));
                    }
                } else {
                    seen_named_bases.insert(base, display_name.clone());
                }
            }
        }

        // Collect the variable name for this param. For a *renamed* named param
        // (`:key($key)`), the outer `p.name` ("key") is only the external
        // argument key — the bound variable is the inner sub-signature param
        // (`$key`), collected below. Counting both made `:key($key)` look like a
        // self-redeclaration of `$key`. A named variable with a destructuring
        // sub-signature (`:$key ($value)`) declares both bindings.
        if !p.named_alias {
            all_var_names.push(display_name);
        }

        // For named params with sub-signature (renamed params like :foo($x)),
        // also collect the inner variable names
        if p.named
            && let Some(sub_params) = &p.sub_signature
        {
            // The outer param's rename name (e.g. `:in` in `:in(:$in)`) is an
            // external named-argument key. If a sub-param is ALSO named with the
            // same key (`:$in` -> external name "in"), the key is used for more
            // than one named parameter -> X::Signature::NameClash (not a plain
            // variable Redeclaration).
            let outer_base = strip_param_sigil(&p.name);
            for sp in sub_params {
                if sp.named && !outer_base.is_empty() && strip_param_sigil(&sp.name) == outer_base {
                    let msg = format!(
                        "X::Signature::NameClash: Name {} used for more than one named parameter",
                        outer_base
                    );
                    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                    attrs.insert(
                        "name",
                        crate::ast::compile_error::ErrAttr::str(outer_base.to_string()),
                    );
                    attrs.insert(
                        "message",
                        crate::ast::compile_error::ErrAttr::str(msg.clone()),
                    );
                    let ex = crate::ast::compile_error::CompileError::make_instance(
                        Symbol::intern("X::Signature::NameClash"),
                        attrs,
                    );
                    return Err(PError::fatal_with_exception(msg, Box::new(ex)));
                }
            }
            collect_sub_signature_vars(sub_params, &mut all_var_names);
        }
    }

    // Check for duplicate variable names across all params including sub-signature vars
    let mut var_seen = std::collections::HashSet::new();
    for vn in &all_var_names {
        if !var_seen.insert(vn.clone()) {
            let msg = format!("X::Redeclaration: Redeclaration of symbol '{}'.", vn);
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "symbol",
                crate::ast::compile_error::ErrAttr::str(vn.clone()),
            );
            attrs.insert(
                "what",
                crate::ast::compile_error::ErrAttr::str("symbol".to_string()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Redeclaration"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }
    }

    Ok(())
}

/// Parse parameter list inside parens.
pub fn parse_param_list(input: &str) -> PResult<'_, Vec<ParamDef>> {
    let (rest, params) = crate::parser::unclosed::inside(
        crate::parser::unclosed::MALFORMED_PARAMETER,
        input,
        || in_signature_scope(|| parse_param_list_inner(input)),
    )?;
    check_duplicate_params(&params)
        .map_err(|err| super::signature_place::place_repeated(err, input))?;
    // The body scope opened next binds these (ADR-18342 amendment 1).
    crate::parser::stmt::simple::begin_scope_vars::note_signature_params(params.iter());
    Ok((rest, params))
}

/// Run `parse` in a scope of the signature's own: a sigilless parameter is a
/// term in its constraint and in the parameters after it (`\m, $n = m`), and
/// not outside the signature.
// Cost: that of a parser scope besides `parse`.
pub fn in_signature_scope<T>(parse: impl FnOnce() -> T) -> T {
    use crate::parser::stmt::simple::{pop_scope, push_scope_without_params};
    push_scope_without_params();
    let parsed = parse();
    pop_scope();
    parsed
}

/// What follows the `,` at the start of `r` and the whitespace after it. A
/// second comma leaves a parameter out: `sub f($x,, $y)`. So does the end of
/// the source.
// Cost: O(w), w = the whitespace after the comma.
pub(in crate::parser) fn after_param_comma(r: &str) -> Result<&str, PError> {
    let (after, _) = parse_char(r, ',')?;
    let (after, _) = ws(after)?;
    if after.starts_with(',')
        || after.starts_with(';') && !after.starts_with(";;")
        || crate::parser::primary::at_end_of_source(after)
    {
        return Err(PError::malformed("parameter", r));
    }
    Ok(after)
}

pub fn parse_param_list_inner(input: &str) -> PResult<'_, Vec<ParamDef>> {
    let mut params = Vec::new();
    let mut multi_invocant = true;
    let mut rest = input;
    if rest.starts_with(')') || rest.starts_with(']') {
        return Ok((rest, params));
    }
    // Handle --> return type at the start (no params, just return type)
    if let Some(stripped) = rest.strip_prefix("-->") {
        let r = skip_return_type_annotation(stripped)?;
        return Ok((r, params));
    }
    if let Some(r) = rest.strip_prefix(";;") {
        multi_invocant = false;
        let (r, _) = ws(r)?;
        if r.starts_with(')') {
            return Ok((r, params));
        }
        rest = r;
    }
    let (head, invocant_capture) = split_invocant_type_capture(rest);
    if let Some((r, invocant_type)) = parse_implicit_invocant_marker(head) {
        rest = r;
        let mut inv = make_typed_invocant_param(invocant_type, head);
        inv.type_capture = invocant_capture;
        inv.multi_invocant = multi_invocant;
        params.push(inv);
        if rest.starts_with(')') {
            return Ok((rest, params));
        }
        if let Some(stripped) = rest.strip_prefix("-->") {
            let r = skip_return_type_annotation(stripped)?;
            return Ok((r, params));
        }
        let (r, mut p) = parse_single_param(rest)?;
        p.multi_invocant = multi_invocant;
        params.push(p);
        rest = r;
    } else {
        let (r, mut p) = parse_single_param(rest)?;
        p.multi_invocant = multi_invocant;
        params.push(p);
        rest = r;
    }
    loop {
        let (r, _) = ws(rest)?;
        if let Some(r) = r.strip_prefix(";;") {
            multi_invocant = false;
            let (r, _) = ws(r)?;
            if r.starts_with(')') {
                return Ok((r, params));
            }
            let (r, mut p) = parse_single_param(r)?;
            p.multi_invocant = multi_invocant;
            params.push(p);
            rest = r;
            continue;
        }
        // A `:D`/`:U`/`:_` definedness smiley must attach to a TYPE
        // (`Int:D $x`), never trail a parameter after whitespace (`$x :D` or
        // `Int $x :D`). Such a trailing smiley is X::Parameter::InvalidType
        // ("Invalid typename '<X>'"), not an invocant `:` marker — catch it
        // before the invocant handling below would mis-read the `:`.
        if (r.starts_with(":D") || r.starts_with(":U") || r.starts_with(":_"))
            && r[2..]
                .chars()
                .next()
                .is_none_or(|c| !c.is_alphanumeric() && c != '_')
        {
            return Err(invalid_param_smiley_error(&r[1..2]));
        }
        // Handle invocant marker ':'
        if let Some(r) = r.strip_prefix(':') {
            // Mark all params parsed so far as invocant
            for p in params.iter_mut() {
                p.is_invocant = true;
            }
            let (r, _) = ws(r)?;
            if r.starts_with(')') {
                mark_params_as_invocant(&mut params);
                return Ok((r, params));
            }
            // Handle --> return type after invocant marker
            if let Some(stripped) = r.strip_prefix("-->") {
                mark_params_as_invocant(&mut params);
                let r = skip_return_type_annotation(stripped)?;
                return Ok((r, params));
            }
            mark_params_as_invocant(&mut params);
            let (r, p) = parse_single_param(r)?;
            params.push(p);
            rest = r;
            continue;
        }
        // Handle invocant separator ';'
        if let Some(r) = r.strip_prefix(';') {
            let (r, _) = ws(r)?;
            // `-> $x; { }`
            if r.starts_with(')') || r.starts_with('{') {
                return Ok((r, params));
            }
            let (r, mut p) = parse_single_param(r)?;
            p.multi_invocant = multi_invocant;
            params.push(p);
            rest = r;
            continue;
        }
        // Parameters are comma-separated: rakudo rejects the Perl 5 prototype
        // spelling `($$$$)` (an anonymous sigil followed by another parameter
        // with no comma) as a malformed parameter (#16210).
        if !r.starts_with(',')
            && starts_with_sigil_param(r)
            && params.last().is_some_and(is_anonymous_sigil_param)
        {
            return Err(PError::raw_with_what(
                "X::Syntax::Malformed: Malformed parameter".to_string(),
                Some(r.len()),
                "X::Syntax::Malformed",
                "parameter",
            ));
        }
        if !r.starts_with(',') {
            // Check for --> return type annotation at end of param list
            if let Some(stripped) = r.strip_prefix("-->") {
                let r = skip_return_type_annotation(stripped)?;
                return Ok((r, params));
            }
            return Ok((r, params));
        }
        let r = after_param_comma(r)?;
        // A trailing comma is allowed before the closer of either list form:
        // `sub f($a,)` and a role's `role R[::T, Int :$n = 1,]`, and before a
        // pointy signature's block (`if 1 -> $a, { }`).
        if r.starts_with(')') || r.starts_with(']') || r.starts_with('{') {
            return Ok((r, params));
        }
        // Handle --> return type after comma
        if let Some(stripped) = r.strip_prefix("-->") {
            let r = skip_return_type_annotation(stripped)?;
            return Ok((r, params));
        }
        let (r, mut p) = parse_single_param(r)?;
        p.multi_invocant = multi_invocant;
        params.push(p);
        rest = r;
    }
}

/// Type captures in a signature are lexical type names in its body. Register
/// them before parsing the body so they also shadow same-named quote languages
/// (notably `S`, whose `.^name` otherwise looks like an `S.` substitution).
pub fn register_body_type_captures(params: &[crate::ast::ParamDef]) {
    for param in params {
        if let Some(name) = &param.type_capture {
            super::super::simple::register_type_capture(name);
            // `T($v)` calls the captured type, a coercion (#18939).
            super::super::simple::register_user_term_symbol(name);
        }
        if let Some(nested) = &param.sub_signature {
            register_body_type_captures(nested);
        }
    }
}

pub fn has_type_capture(params: &[crate::ast::ParamDef]) -> bool {
    params.iter().any(|param| {
        param.type_capture.is_some() || param.sub_signature.as_deref().is_some_and(has_type_capture)
    })
}

// Sigilless params inside a destructuring sub-signature are terms too, so
// they shadow keywords and built-in listops in the routine body.
pub fn any_sigilless(params: &[crate::ast::ParamDef]) -> bool {
    params
        .iter()
        .any(|p| p.sigilless || p.sub_signature.as_deref().is_some_and(any_sigilless))
}

pub fn register_sigilless_terms(params: &[crate::ast::ParamDef]) {
    for pd in params {
        if pd.sigilless {
            super::super::simple::register_sigilless_variable(&pd.name);
        }
        if let Some(sub) = &pd.sub_signature {
            register_sigilless_terms(sub);
        }
    }
}

// A `&name` parameter shadows a same-named builtin or control-flow keyword
// for bare calls, including calls inside closures nested in the body, and a
// `&infix:<op>` parameter is what the operator calls there (#23987).
pub fn any_callable_param(params: &[crate::ast::ParamDef]) -> bool {
    params.iter().any(|p| {
        p.name.starts_with('&') || p.sub_signature.as_deref().is_some_and(any_callable_param)
    })
}

pub fn register_callable_param_terms(params: &[crate::ast::ParamDef]) {
    for pd in params {
        if let Some(callable_name) = pd.name.strip_prefix('&')
            && !callable_name.is_empty()
            && (!callable_name.contains(':') || callable_name.starts_with("infix:<"))
        {
            super::super::simple::register_user_sub(callable_name);
        }
        if let Some(sub) = &pd.sub_signature {
            register_callable_param_terms(sub);
        }
    }
}
