use super::*;

/// Skip a return type annotation (--> Type) in a signature.
/// Consumes whitespace, a type name (possibly with :D/:U), and any trailing whitespace.
pub fn skip_return_type_annotation(input: &str) -> Result<&str, PError> {
    let (rest, _type_name) = parse_return_type_annotation(input)?;
    Ok(rest)
}

/// Raku's compile-time error for a `-->` return constraint that is not the last
/// element of the signature: `sub f (--> Int, $x)`, `sub f ($x; --> Int; $y)`.
/// Without it the stray tail only reached the caller's `expected ')'`, which
/// collapses into a generic parse failure and loses the class `throws-like` and
/// a typed `CATCH` dispatch on.
// Cost: O(1).
fn malformed_return_value_error(at: &str) -> PError {
    const WHAT: &str = "return value (return constraints only allowed at the end of the signature)";
    let message = format!("Malformed {}", WHAT);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str(WHAT.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Malformed"),
        attrs,
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}

/// Whether a second term starts at `rest`, behind the white space that ends a
/// return constraint: neither the end of the signature nor `of` (`Array of Int`).
// Cost: O(1).
fn starts_second_constraint(rest: &str) -> bool {
    !rest.starts_with([')', '{', '}', ',', ';', '#', '(', ']'])
        && !rest.is_empty()
        && !rest
            .strip_prefix("of")
            .is_some_and(|after| after.starts_with(char::is_whitespace))
}

/// Whether `annotation` ends in the word `of`, which another type follows.
// Cost: O(1).
fn ends_in_of(annotation: &str) -> bool {
    annotation
        .strip_suffix("of")
        .is_some_and(|before| before.ends_with(char::is_whitespace))
}

/// `parse_return_type_annotation` for the signature-final position: the
/// constraint has to be followed by the closing `)` of the signature.
fn parse_final_return_type_annotation(input: &str) -> PResult<'_, String> {
    let (rest, rt) = parse_return_type_annotation(input)?;
    if !rest.starts_with(')') {
        return Err(malformed_return_value_error(rest));
    }
    Ok((rest, rt))
}

/// `Name:D[params]` → `Name[params]:D` when the smiley sits directly between
/// a leading identifier and the whole remaining `[...]`; anything else is
/// returned unchanged.
// Cost: O(n), n = annotation length.
fn move_smiley_after_parametrization(annotation: String) -> String {
    for smiley in [":D[", ":U[", ":_["] {
        if let Some(pos) = annotation.find(smiley) {
            let base = &annotation[..pos];
            let params = &annotation[pos + 2..];
            if !base.is_empty()
                && base.split("::").all(crate::parser::is_raku_identifier)
                && params.ends_with(']')
            {
                return format!("{base}{params}{}", &smiley[..2]);
            }
        }
    }
    annotation
}

/// Parse a return type annotation (--> Type) and return both remainder and type name.
pub fn parse_return_type_annotation(input: &str) -> PResult<'_, String> {
    let (rest, _) = ws(input)?;
    if rest.starts_with([')', '{']) {
        return Err(PError::malformed("return value", rest));
    }
    if let Some((annotation, behind)) = crate::parser::heredoc_timing::pull_return_type(rest)? {
        let (_, annotation) = parse_return_type_annotation(annotation)?;
        return Ok((behind, annotation));
    }
    super::super::sub_param::refuse_type(rest)?;
    // `--> "\d"`: a string value with a mistake in it.
    if rest.starts_with('"')
        && let Err(error) = crate::parser::primary::string::double_quoted_string(rest)
        && error.is_fatal()
    {
        return Err(error);
    }
    let bytes = rest.as_bytes();
    let mut idx = 0usize;
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut brace_depth = 0usize;
    let mut in_single = false;
    let mut in_double = false;
    let mut escaped = false;
    // A `#` comment inside the annotation (e.g. `--> UInt # range 0..6`) must
    // not become part of the parsed type name, so its span is excluded when
    // `annotation` is assembled below rather than left in the raw byte scan.
    let mut annotation_buf = String::new();
    let mut segment_start = 0usize;

    while idx < bytes.len() {
        let b = bytes[idx];

        if in_single {
            if escaped {
                escaped = false;
            } else if b == b'\\' {
                escaped = true;
            } else if b == b'\'' {
                in_single = false;
            }
            idx += 1;
            continue;
        }
        if in_double {
            if escaped {
                escaped = false;
            } else if b == b'\\' {
                escaped = true;
            } else if b == b'"' {
                in_double = false;
            }
            idx += 1;
            continue;
        }
        if b == b'#' {
            annotation_buf.push_str(&rest[segment_start..idx]);
            let (after, _) = ws(&rest[idx..])?;
            idx = rest.len() - after.len();
            segment_start = idx;
            continue;
        }

        if b.is_ascii_whitespace() {
            let next = rest[idx..].trim_start();
            if paren_depth + bracket_depth + brace_depth == 0
                && !rest[..idx].ends_with(char::is_whitespace)
                && !ends_in_of(&rest[..idx])
                && starts_second_constraint(next)
            {
                return Err(malformed_return_value_error(next));
            }
            idx += 1;
            continue;
        }

        match b {
            b'\''
                if rest[..idx]
                    .chars()
                    .next_back()
                    .is_some_and(crate::parser::helpers::is_raku_identifier_continue)
                    && rest[idx + 1..]
                        .chars()
                        .next()
                        .is_some_and(crate::parser::helpers::is_raku_identifier_start) =>
            {
                // An internal apostrophe belongs to the type name.
                idx += 1;
            }
            b'\'' => {
                in_single = true;
                idx += 1;
            }
            b'"' => {
                in_double = true;
                idx += 1;
            }
            // `--> Int ()`: the parentheses of a coercion are tight.
            b'(' if paren_depth + bracket_depth + brace_depth == 0
                && rest[..idx].ends_with(char::is_whitespace)
                && rest[..idx]
                    .trim_end()
                    .ends_with(|c: char| c.is_alphanumeric() || c == ']') =>
            {
                break;
            }
            b'(' => {
                paren_depth += 1;
                idx += 1;
            }
            b')' => {
                if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
                    break;
                }
                paren_depth = paren_depth.saturating_sub(1);
                idx += 1;
            }
            b'[' => {
                bracket_depth += 1;
                idx += 1;
            }
            b']' => {
                bracket_depth = bracket_depth.saturating_sub(1);
                idx += 1;
            }
            b'{' => {
                if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
                    break;
                }
                brace_depth += 1;
                idx += 1;
            }
            b'}' => {
                if brace_depth == 0 {
                    break;
                }
                brace_depth -= 1;
                idx += 1;
            }
            // A `,` or `;` at signature-depth ends the return constraint. Since a
            // `-->` return constraint must be the LAST element of the signature,
            // anything after the break is a stray parameter — the caller then
            // fails with a malformed-signature error (return constraints only
            // allowed at the end), matching Raku's X::Syntax::Malformed.
            b',' | b';' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => break,
            _ => idx += 1,
        }
    }

    annotation_buf.push_str(&rest[segment_start..idx]);
    let mut annotation = annotation_buf.trim().to_string();
    if annotation.is_empty() {
        return Err(PError::expected("return type annotation"));
    }
    // A definedness smiley written before the parametrization (`Hash:D[Int:D]`)
    // is the same type as `Hash[Int:D]:D`, the canonical form every type check
    // and `.raku` expects (the `my`/parameter type parser already does this).
    if let Some(smiley) = super::super::sub_param::smiley_after_type_arguments(&annotation, "") {
        return Err(invalid_param_smiley_error(smiley));
    }
    annotation = move_smiley_after_parametrization(annotation);
    annotation = super::super::sub_param::drop_empty_type_arguments(annotation);
    // A coercion type's empty source is `Any`: `--> Str()` is `Str(Any)`, which is the
    // name `.returns` reports.
    annotation = crate::type_smiley::name_empty_coercions(annotation);
    // Normalize parameterizing `of` in the return type, e.g.
    // `--> Array of Str` means return type `Array[Str]`.
    let annotation = if let Some(of_pos) = annotation.find(" of ")
        && !annotation.contains('[')
    {
        let base = annotation[..of_pos].trim();
        let inner = annotation[of_pos + 4..].trim();
        if !base.is_empty() && !inner.is_empty() {
            format!("{base}[{inner}]")
        } else {
            annotation
        }
    } else {
        annotation
    };
    // Validate type smiley in return type annotation
    super::super::sub_param::check_invalid_type_smiley(&annotation, rest)?;
    let (tail, _) = ws(&rest[idx..])?;
    Ok((tail, annotation))
}

/// Parse parameter list with return type annotation.
/// Returns (remaining input, params, optional return type).
pub fn parse_param_list_with_return(input: &str) -> PResult<'_, (Vec<ParamDef>, Option<String>)> {
    let (rest, (params, return_type)) = crate::parser::unclosed::inside(
        crate::parser::unclosed::MALFORMED_PARAMETER,
        input,
        || super::param_list::in_signature_scope(|| parse_param_list_with_return_inner(input)),
    )?;
    check_duplicate_params(&params)
        .map_err(|err| super::signature_place::place_repeated(err, input))?;
    // The body scope opened next binds these (ADR-18342 amendment 1).
    crate::parser::stmt::simple::begin_scope_vars::note_signature_params(params.iter());
    Ok((rest, (params, return_type)))
}

/// [`parse_param_list_with_return`] for a declarator that has seen its `(`:
/// anything but the `)` after the parameters is a malformed one (`sub f($x 5)`),
/// and a `{` there is a body the declarator does not see (`sub f($x { }`).
// Cost: as `parse_param_list_with_return`.
pub fn parse_routine_params(input: &str) -> PResult<'_, (Vec<ParamDef>, Option<String>)> {
    let no_block =
        |at| PError::fatal_at(crate::parser::parse_result::MISSING_BLOCK.to_string(), at);
    let (start, _) = ws(input)?;
    if start.starts_with('{') || crate::parser::primary::at_end_of_source(start) {
        return Err(no_block(start));
    }
    let (rest, signature) =
        parse_param_list_with_return(input).map_err(|error| not_a_parameter(start, error))?;
    let (at, _) = ws(rest)?;
    if at.starts_with('{') {
        return Err(no_block(at));
    }
    if at.is_empty() || at.starts_with(')') {
        return Ok((rest, signature));
    }
    Err(PError::malformed("parameter", at))
}

/// The error for the parameters at `start` of a routine that `error` found no
/// parameter in: with none at all, rakudo looks for the block behind the name
/// (`sub f(-> $x) { }`), and names a malformed one behind a `,` or a `;`.
// Cost: O(n), n = length of the parameters ahead of the error.
fn not_a_parameter(start: &str, error: PError) -> PError {
    let before = error
        .remaining_len
        .filter(|_| !error.is_fatal() && error.typed_convention_message().is_none())
        .and_then(|remaining| start.len().checked_sub(remaining))
        .and_then(|at| start.get(..at));
    let Some(before) = before else {
        return error;
    };
    let text = before.trim_end();
    if text.ends_with("-->") {
        return PError::malformed("return value", &start[before.len()..]);
    }
    // A sign alone was read as the start of a number.
    let at = if text == "-" { 0 } else { before.len() };
    if starts_two_constraints(&start[at..]) {
        return PError::raw(
            "FATAL:X::Parameter::MultipleTypeConstraints: A parameter may only have one prefix type constraint"
                .to_string(),
            Some(start.len() - at),
        );
    }
    if let Some(end) = constraint_before_operator(&start[at..]) {
        return PError::malformed("parameter", end);
    }
    if text.ends_with([',', ';']) {
        return PError::malformed("parameter", &start[text.len() - 1..]);
    }
    if !matches!(text, "" | "-") {
        return error;
    }
    // The minus of `->` or `-$x` reads as the sign of a number.
    let at = start.strip_prefix('-').unwrap_or(start);
    PError::fatal_at(crate::parser::parse_result::MISSING_BLOCK.to_string(), at)
}

/// What is behind the type or the literal at `input` when an operator follows
/// it (`Int *`, `5 - 3`, `Int!`), which ends the parameter there. A `+` still
/// belongs to it, as the anonymous slurpy.
// Cost: O(n), n = length of the constraint.
fn constraint_before_operator(input: &str) -> Option<&str> {
    // `+?`: the anonymous slurpy itself.
    if let Some(after) = input.strip_prefix('+')
        && after.starts_with(is_operator_character)
    {
        return Some(after);
    }
    let literal = || {
        let (rest, value) = crate::parser::primary::primary(input).ok()?;
        super::literal_value_from_expr(&value).map(|_| rest)
    };
    let rest = super::parse_type_constraint_expr(input)
        .map(|(rest, _)| rest)
        .or_else(literal)?;
    let next = rest.trim_start();
    if next.starts_with("-->") || !next.starts_with(is_operator_character) {
        return None;
    }
    Some(next.strip_prefix('+').unwrap_or(rest))
}

/// Whether an infix or a postfix can start with `c`.
// Cost: O(1).
fn is_operator_character(c: char) -> bool {
    matches!(
        c,
        '*' | '+' | '-' | '/' | '~' | '<' | '>' | '=' | '!' | '?' | '.' | '^' | '|'
    )
}

/// Whether a literal and another literal or a type are written at `input`
/// (`5 6`, `"a" Int`), which would both constrain one parameter.
// Cost: O(n), n = length of the two.
fn starts_two_constraints(input: &str) -> bool {
    let literal = |input| {
        crate::parser::expr::expression(input)
            .ok()
            .filter(|(_, value)| super::literal_value_from_expr(value).is_some())
            .map(|(rest, _)| rest)
    };
    literal(input).is_some_and(|rest| {
        ws(rest).is_ok_and(|(second, _)| {
            second.len() < rest.len()
                && (literal(second).is_some()
                    || super::parse_type_constraint_expr(second).is_some())
        })
    })
}

/// The error for the signature at `input`, of a pointy block or a declared
/// list, that has a mistake no reader named: what the parameters of a routine
/// would be refused for. `None` when they would not be.
// Cost: O(n), n = length of the signature.
pub(in crate::parser) fn signature_mistake(input: &str) -> Option<PError> {
    parse_param_list_with_return(input)
        .err()
        .map(|error| not_a_parameter(input, error))
        .filter(PError::is_fatal)
}

/// The parameter at `input`; an error that names no place is about it.
// Cost: that of the parameter.
fn parameter_at(input: &str) -> PResult<'_, ParamDef> {
    parse_single_param(input).map_err(|mut error| {
        error.remaining_len.get_or_insert(input.len());
        error
    })
}

pub fn parse_param_list_with_return_inner(
    input: &str,
) -> PResult<'_, (Vec<ParamDef>, Option<String>)> {
    let mut params = Vec::new();
    let mut return_type = None;
    let mut multi_invocant = true;
    let mut rest = input;
    if rest.starts_with(')') {
        return Ok((rest, (params, None)));
    }
    if let Some(stripped) = rest.strip_prefix("-->") {
        let (r, rt) = parse_final_return_type_annotation(stripped)?;
        return Ok((r, (params, Some(rt))));
    }
    if let Some(r) = rest.strip_prefix(";;") {
        multi_invocant = false;
        let (r, _) = ws(r)?;
        if r.starts_with(')') {
            return Ok((r, (params, return_type)));
        }
        rest = r;
    }
    // `method merge(::T CRDT:D: $x)` captures the invocant's type *and*
    // constrains it (#7984): split the capture off before reading the marker.
    let (head, invocant_capture) = super::param_list::split_invocant_type_capture(rest);
    if let Some((r, invocant_type)) = parse_implicit_invocant_marker(head) {
        let (r, _) = ws(r)?;
        rest = r;
        // The type of an anonymous invocant (`Foo:`, `Foo:D:`) constrains the
        // call and the dispatch, so it is a parameter: `multi method g(Foo:U:)`
        // and `multi method g(Foo:D:)`, or `(Parent:)` and `(Child:)`, are
        // distinct candidates. A type capture is recorded there too.
        let mut inv = super::param_list::make_typed_invocant_param(invocant_type, head);
        inv.type_capture = invocant_capture;
        inv.multi_invocant = multi_invocant;
        params.push(inv);
        if rest.starts_with(')') {
            return Ok((rest, (params, return_type)));
        }
        // A typed invocant may be followed directly by the return constraint:
        // `method m(Foo:D: --> Str)` has no positional params after the invocant.
        if let Some(stripped) = rest.strip_prefix("-->") {
            let (r, rt) = parse_final_return_type_annotation(stripped)?;
            return Ok((r, (params, Some(rt))));
        }
        let (r, mut p) = parameter_at(rest)?;
        p.multi_invocant = multi_invocant;
        params.push(p);
        rest = r;
    } else {
        let (r, mut p) = parameter_at(rest)?;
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
                return Ok((r, (params, return_type)));
            }
            if let Some(stripped) = r.strip_prefix("-->") {
                let (r, rt) = parse_final_return_type_annotation(stripped)?;
                return Ok((r, (params, Some(rt))));
            }
            let (r, mut p) = parameter_at(r)?;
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
        if let Some(r) = r.strip_prefix(':') {
            // Mark all params parsed so far as invocant
            for p in params.iter_mut() {
                p.is_invocant = true;
            }
            let (r, _) = ws(r)?;
            if r.starts_with(')') {
                mark_params_as_invocant(&mut params);
                return Ok((r, (params, return_type)));
            }
            // Handle --> return type after invocant marker
            if let Some(stripped) = r.strip_prefix("-->") {
                mark_params_as_invocant(&mut params);
                let (r, rt) = parse_final_return_type_annotation(stripped)?;
                return_type = Some(rt);
                return Ok((r, (params, return_type)));
            }
            mark_params_as_invocant(&mut params);
            let (r, p) = parameter_at(r)?;
            params.push(p);
            rest = r;
            continue;
        }
        if let Some(r) = r.strip_prefix(';') {
            let (r, _) = ws(r)?;
            if r.starts_with([')', '{']) {
                return Ok((r, (params, return_type)));
            }
            if let Some(stripped) = r.strip_prefix("-->") {
                let (r, rt) = parse_final_return_type_annotation(stripped)?;
                return Ok((r, (params, Some(rt))));
            }
            let (r, mut p) = parameter_at(r)?;
            p.multi_invocant = multi_invocant;
            params.push(p);
            rest = r;
            continue;
        }
        // Parameters are comma-separated (see `parse_param_list_inner`).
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
            if let Some(stripped) = r.strip_prefix("-->") {
                let (r, rt) = parse_final_return_type_annotation(stripped)?;
                return_type = Some(rt);
                return Ok((r, (params, return_type)));
            }
            return Ok((r, (params, return_type)));
        }
        let r = super::param_list::after_param_comma(r)?;
        if r.starts_with([')', '{']) {
            return Ok((r, (params, return_type)));
        }
        if let Some(stripped) = r.strip_prefix("-->") {
            let (r, rt) = parse_final_return_type_annotation(stripped)?;
            return_type = Some(rt);
            return Ok((r, (params, return_type)));
        }
        let (r, mut p) = parameter_at(r)?;
        p.multi_invocant = multi_invocant;
        params.push(p);
        rest = r;
    }
}
