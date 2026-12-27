use super::*;

/// Parsed for-loop parameter info: `(param, param_def, params, rw_block, explicit_zero_params)`.
type ForParams = (
    Option<String>,
    Option<ParamDef>,
    Vec<String>,
    Vec<ParamDef>,
    bool,
    bool,
);

/// Parse for loop parameters: -> $param or -> $a, $b
/// Returns `(param, param_def, params, rw_block)`.
/// `rw_block` is `true` when `<->` is used instead of `->`.
pub fn parse_for_params(input: &str) -> PResult<'_, ForParams> {
    let written = parse_for_params_written(input);
    if let Ok((r, params)) = &written
        && ws(r).is_ok_and(|(r, _)| r.starts_with('{'))
    {
        validate_for_params(params, input)?;
        return written.map(|(rest, params)| (rest, without_copy(params, input)));
    }
    if let Some((rest, general)) = general_for_params(input) {
        validate_for_params(&general, input)?;
        return Ok((rest, without_copy(general, input)));
    }
    // `for 1 -> $x 5 { }`, `for 1 -> $x`: no block follows. A reader that has
    // no parameters stops at the block.
    match written {
        Ok((r, _)) if r.len() == input.len() => written,
        Ok((r, _)) => Err(crate::parser::primary::misc::arrow_without_block(
            input,
            PError::expected_at(MISSING_BLOCK, r),
        )),
        Err(err) => Err(crate::parser::primary::misc::arrow_without_block(
            input, err,
        )),
    }
}

/// `params` as the block `input` starts with uses them: a parameter of a `<->`
/// block writes to the element, also where it says `is copy` (#25020).
// Cost: O(p), p = parameters.
fn without_copy(mut params: ForParams, input: &str) -> ForParams {
    if input.starts_with("<->") {
        let (_, def, _, defs, _, _) = &mut params;
        for def in def.iter_mut().chain(defs) {
            def.traits.retain(|t| t != "copy");
        }
    }
    params
}

/// [`crate::parser::stmt::sub::validate_pointy_params`] for what [`parse_for_params`] read.
// Cost: O(p), p = parameters.
fn validate_for_params((_, def, _, defs, _, _): &ForParams, input: &str) -> Result<(), PError> {
    let defs = if defs.is_empty() {
        def.as_slice()
    } else {
        defs.as_slice()
    };
    crate::parser::stmt::sub::validate_pointy_params(
        defs,
        crate::parser::stmt::sub::signature_place::after_arrow(input),
    )
}

/// Pointy parameters the dedicated reader below does not know
/// (`-> Int { }`, `-> :$a { }`, `-> \a = 1 { }`, #22962), read by the general
/// signature parser; `None` unless they run up to the block.
// Cost: O(n), n = bytes of the signature.
fn general_for_params(input: &str) -> Option<(&str, ForParams)> {
    let rw_block = input.starts_with("<->");
    let stripped = if rw_block {
        &input[3..]
    } else {
        input.strip_prefix("->")?
    };
    let (r, _) = ws(stripped).ok()?;
    let (r, defs) = super::super::parse_param_list_pub(r).ok()?;
    if defs.iter().any(|p| p.is_invocant) {
        return None;
    }
    let (r, _) = ws(r).ok()?;
    let (r, _) = match r.strip_prefix("-->") {
        Some(after) => super::super::parse_return_type_annotation_pub(after).ok()?,
        None => (r, Default::default()),
    };
    let (r, _) = ws(r).ok()?;
    if !r.starts_with('{') {
        return None;
    }
    if defs.is_empty() {
        // `-> --> Int { }`
        return Some((r, (None, None, Vec::new(), Vec::new(), rw_block, true)));
    }
    let any_rw = rw_block || defs.iter().any(|p| p.traits.iter().any(|t| t == "rw"));
    // A sigilless name is marked as the dedicated reader marks it.
    let names = defs
        .iter()
        .map(|p| {
            if p.sigilless {
                format!("\\{}", p.name)
            } else {
                p.name.clone()
            }
        })
        .collect();
    Some((r, (None, None, names, defs, any_rw, false)))
}

fn parse_for_params_written(input: &str) -> PResult<'_, ForParams> {
    fn skip_pointy_return_type<'a>(mut r: &'a str) -> PResult<'a, ()> {
        let (r2, _) = ws(r)?;
        r = r2;
        if let Some(after_arrow) = r.strip_prefix("-->") {
            let (after_arrow, _) = super::super::parse_return_type_annotation_pub(after_arrow)?;
            let (after_arrow, _) = ws(after_arrow)?;
            Ok((after_arrow, ()))
        } else {
            Ok((r, ()))
        }
    }

    // Check for `<->` (rw pointy block) — must check before `->`
    let rw_block = input.starts_with("<->");
    let pointy_stripped = if rw_block {
        Some(&input[3..])
    } else {
        input.strip_prefix("->")
    };
    if let Some(stripped) = pointy_stripped {
        let (r, _) = ws(stripped)?;
        // Zero-parameter pointy block: for @a -> { ... }
        // Explicitly declares zero params — passing any arg should throw.
        if r.starts_with('{') {
            return Ok((r, (None, None, Vec::new(), Vec::new(), rw_block, true)));
        }
        // An anonymous destructuring pattern may carry a type constraint:
        // `for @pairs -> Pair (:key($k), :value($v))` (Config::BINDish, Red).
        // Consume it here so the bracket branches below still see their opener;
        // only the *named* spelling `-> Pair $p (:$key)` had a path, because
        // `parse_for_pointy_param` keeps a type constraint only when a sigil
        // follows it, so the anonymous one reached no branch at all and the
        // whole `for` header failed to parse.
        let pattern_start = r;
        let (r, unpack_type) = match super::super::sub_param::parse_type_constraint_expr(r) {
            Some((after_tc, tc)) => {
                let (after_ws, _) = ws(after_tc)?;
                if after_ws.starts_with(['(', '[']) {
                    (after_ws, Some(tc))
                } else {
                    (r, None)
                }
            }
            None => (r, None),
        };
        // Parenthesized destructuring pointy param:
        //   -> ($a, $b) { ... }
        //   -> (:key($k), :value($v)) { ... }
        if r.starts_with('(') {
            let (r, _) = parse_char(r, '(')?;
            let (r, _) = ws(r)?;
            let (r, sub_params) = super::super::parse_param_list_pub(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            let pattern_end = r;
            // See the `[` branch below: a comma after the pattern means several
            // destructuring parameters, one per chunk element.
            let (after_comma, _) = ws(r)?;
            if after_comma.starts_with(',') {
                return parse_multi_destructuring_params(stripped, rw_block);
            }
            let (r, _) = skip_pointy_return_type(r)?;
            let unpack_name = FOR_UNPACK.to_string();
            let unpack_def = ParamDef {
                name: unpack_name.clone(),
                spans: destructure_spans(pattern_start, pattern_end, unpack_type.as_deref()),
                type_constraint: unpack_type,
                block_param: true,
                ..ParamDef::destructure(sub_params, false)
            };
            return Ok((
                r,
                (
                    Some(unpack_name),
                    Some(unpack_def),
                    Vec::new(),
                    Vec::new(),
                    rw_block,
                    false,
                ),
            ));
        }
        // Positional destructuring pointy param: -> [$a, $b] { ... }
        if let Some(mut r) = r.strip_prefix('[') {
            let (r2, _) = ws(r)?;
            r = r2;
            let mut sub_params = Vec::new();
            if !r.starts_with(']') {
                loop {
                    // A `|c` capture takes everything left, so it ends the list;
                    // the general parameter parser knows the form.
                    if r.starts_with('|') {
                        let (r2, rest_params) = super::super::parse_param_list_pub(r)?;
                        sub_params.extend(rest_params);
                        let (r2, _) = ws(r2)?;
                        r = r2;
                        break;
                    }
                    // A nested pattern (`-> [[$b]]`) is one element that
                    // destructures again.
                    let (r2, param_def) = if r.starts_with(['[', '(']) {
                        parse_destructuring_or_plain_param(r)?
                    } else {
                        parse_for_pointy_param(r)?
                    };
                    sub_params.push(param_def);
                    let (r2, _) = ws(r2)?;
                    if let Some(r3) = r2.strip_prefix(',') {
                        let (r3, _) = ws(r3)?;
                        r = r3;
                        continue;
                    }
                    r = r2;
                    break;
                }
            }
            let (r, _) = parse_char(r, ']')?;
            let pattern_end = r;
            // More than one destructuring parameter (`-> [$a, $b], [$c, $d]`)
            // needs the general multi-parameter path: each pattern binds one
            // element of the chunk and unpacks it. The single-pattern shape below
            // instead destructures the whole iteration value.
            let (after_comma, _) = ws(r)?;
            if after_comma.starts_with(',') {
                return parse_multi_destructuring_params(stripped, rw_block);
            }
            let (r, _) = skip_pointy_return_type(r)?;
            let unpack_name = FOR_UNPACK_ARRAY.to_string();
            let unpack_def = ParamDef {
                name: unpack_name.clone(),
                spans: destructure_spans(pattern_start, pattern_end, unpack_type.as_deref()),
                type_constraint: unpack_type,
                block_param: true,
                ..ParamDef::destructure(sub_params, true)
            };
            return Ok((
                r,
                (
                    Some(unpack_name),
                    Some(unpack_def),
                    Vec::new(),
                    Vec::new(),
                    rw_block,
                    false,
                ),
            ));
        }
        // A leading `|c` capture takes the whole argument list, as in any
        // pointy signature (`for 1 -> |c { say c[0] }`).
        if r.starts_with('|') {
            let (r, capture_params) = super::super::parse_param_list_pub(r)?;
            let (r, _) = skip_pointy_return_type(r)?;
            if let [only] = capture_params.as_slice() {
                let mut only = only.clone();
                only.block_param = true;
                return Ok((
                    r,
                    (
                        Some(only.name.clone()),
                        Some(only),
                        Vec::new(),
                        Vec::new(),
                        rw_block,
                        false,
                    ),
                ));
            }
            let names = capture_params.iter().map(|p| p.name.clone()).collect();
            return Ok((r, (None, None, names, capture_params, rw_block, false)));
        }
        let first_start = r;
        let (r, mut first_def) = parse_for_pointy_param(r)?;
        let first = first_def.name.clone();
        let (r, _) = ws(r)?;
        let (r, _) = if r.starts_with('(') {
            let (r, _) = parse_char(r, '(')?;
            let (r, _) = ws(r)?;
            let (r, sub_params) = super::super::parse_param_list_pub(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            // `-> Pair $p (:$key)`: the parameter runs to the closer.
            first_def.spans.param = crate::parser::primary::source_span(first_start, r);
            first_def.sub_signature = Some(sub_params);
            crate::parser::stmt::sub_param::reject_shape_in_parens(first_start, r, &first_def)?;
            (r, ())
        } else if r.starts_with('[') {
            let (r, _) = parse_char(r, '[')?;
            let (r, _) = ws(r)?;
            let (r, sub_params) = super::super::parse_param_list_pub(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ']')?;
            // `-> Pair $p (:$key)`: the parameter runs to the closer.
            first_def.spans.param = crate::parser::primary::source_span(first_start, r);
            first_def.sub_signature = Some(sub_params);
            (r, ())
        } else {
            (r, ())
        };
        let (r, _) = ws(r)?;
        // A trailing comma closes the list (`for @css -> $css, { ... }`, as in
        // any signature): one parameter, not the start of a second.
        let r = match r.strip_prefix(',').map(ws) {
            Some(Ok((after_comma, _))) if ends_pointy_param_list(after_comma) => after_comma,
            _ => r,
        };
        if r.starts_with(',') {
            let first_param = if first_def.sigilless {
                format!("\\{}", first)
            } else {
                first
            };
            let mut params = vec![first_param];
            let mut any_rw = rw_block || first_def.traits.iter().any(|t| t == "rw");
            // Keep the full ParamDef per multi-param so the compiler can emit an
            // arity check (required params) and default-value binds (`-> $a, $b = 7`).
            let mut params_def = vec![first_def];
            let mut r = r;
            loop {
                let r2 = super::super::sub::after_param_comma(r)?;
                if ends_pointy_param_list(r2) {
                    r = r2;
                    break;
                }
                // A `|c` capture takes everything left, so it ends the list;
                // the general parameter parser knows the form.
                if r2.starts_with('|') {
                    let (r3, rest_params) = super::super::parse_param_list_pub(r2)?;
                    for p in rest_params {
                        params.push(p.name.clone());
                        params_def.push(p);
                    }
                    r = ws(r3)?.0;
                    break;
                }
                // A later parameter may itself be a destructuring pattern
                // (`-> $a, [$b, $c]`); it binds one chunk element and unpacks it,
                // so give it a synthetic name for the compiler to bind first.
                let (r2, mut next) = parse_destructuring_or_plain_param(r2)?;
                if next.name.is_empty() || next.name == FOR_UNPACK_ARRAY {
                    next.name = indexed_unpack_name(&next.name, params_def.len());
                }
                if next.traits.iter().any(|t| t == "rw") {
                    any_rw = true;
                }
                // Prefix sigilless params with \\ so the compiler can
                // mark them readonly.
                if next.sigilless {
                    params.push(format!("\\{}", next.name));
                } else {
                    params.push(next.name.clone());
                }
                params_def.push(next);
                let (r2, _) = ws(r2)?;
                if !r2.starts_with(',') {
                    r = r2;
                    break;
                }
                r = r2;
            }
            let (r, _) = skip_pointy_return_type(r)?;
            Ok((r, (None, None, params, params_def, any_rw, false)))
        } else if first_def.is_variadic() && !first_def.sigilless {
            // A lone sigil'd slurpy (`-> *@all`) still binds a *list* of the
            // iteration chunk, not the chunk element itself, so it needs the
            // multi-parameter shape whose binder knows about slurpies. (A
            // sigilless capture keeps the single-param shape: it binds the raw
            // element today and nothing here changes that.)
            let (r, _) = skip_pointy_return_type(r)?;
            let any_rw = rw_block || first_def.traits.iter().any(|t| t == "rw");
            Ok((r, (None, None, vec![first], vec![first_def], any_rw, false)))
        } else {
            let (r, _) = skip_pointy_return_type(r)?;
            Ok((
                r,
                (
                    Some(first),
                    Some(first_def),
                    Vec::new(),
                    Vec::new(),
                    rw_block,
                    false,
                ),
            ))
        }
    } else {
        Ok((input, (None, None, Vec::new(), Vec::new(), false, false)))
    }
}

/// Whether `r` (just after a `,` and whitespace) is where a pointy parameter
/// list ends rather than where another parameter starts: the block, or a
/// `-->` return type.
/// A parameter's trait arguments (`is default(1)` gives `("default", 1)`).
type TraitArgs = Vec<(String, crate::ast::Expr)>;

/// The `is <trait>` list after a pointy-block parameter of a `for` loop.
// Cost: O(n), n = bytes of the trait list.
fn parse_for_param_traits(input: &str) -> PResult<'_, (Vec<String>, TraitArgs)> {
    let mut rest = input;
    let mut traits = Vec::new();
    let mut trait_args = Vec::new();
    loop {
        let (r, _) = ws(rest)?;
        let Some(after_is) = keyword("is", r) else {
            return Ok((r, (traits, trait_args)));
        };
        let (after_is, _) = ws1(after_is)?;
        let (after_is, trait_name) = ident(after_is)?;
        let (_, trait_arg) = sub::validate_param_trait_pub(&trait_name, after_is)?;
        if let Some(trait_arg) = trait_arg {
            trait_args.push((trait_name.clone(), trait_arg));
        }
        traits.push(trait_name);
        rest = after_is;
    }
}

fn ends_pointy_param_list(r: &str) -> bool {
    r.starts_with('{') || r.starts_with("-->")
}

/// Parse a pointy parameter list in which at least one parameter is a
/// destructuring pattern and there is more than one parameter:
/// `-> [$target, $variant], [$expected, $desc] { ... }`.
///
/// Each entry binds one element of the iteration chunk, exactly like an ordinary
/// multi-parameter pointy block; a pattern entry then unpacks the element it
/// bound. It gets a synthetic name so the compiler has something to bind to
/// before destructuring it.
///
/// `input` is the text just after the `->` / `<->`.
fn parse_multi_destructuring_params(input: &str, rw_block: bool) -> PResult<'_, ForParams> {
    let mut r = input;
    let mut params = Vec::new();
    let mut params_def = Vec::new();
    let mut any_rw = rw_block;
    loop {
        let (r2, _) = ws(r)?;
        if !params_def.is_empty() && ends_pointy_param_list(r2) {
            r = r2;
            break;
        }
        let (r2, mut def) = parse_destructuring_or_plain_param(r2)?;
        if def.sub_signature.is_some() && (def.name.is_empty() || def.name == FOR_UNPACK_ARRAY) {
            def.name = indexed_unpack_name(&def.name, params_def.len());
        }
        if def.traits.iter().any(|t| t == "rw") {
            any_rw = true;
        }
        params.push(if def.sigilless {
            format!("\\{}", def.name)
        } else {
            def.name.clone()
        });
        params_def.push(def);
        let (r2, _) = ws(r2)?;
        let Some(r3) = r2.strip_prefix(',') else {
            r = r2;
            break;
        };
        r = r3;
    }
    let (r, _) = ws(r)?;
    let r = if let Some(after_arrow) = r.strip_prefix("-->") {
        let (after_arrow, _) = super::super::parse_return_type_annotation_pub(after_arrow)?;
        let (after_arrow, _) = ws(after_arrow)?;
        after_arrow
    } else {
        r
    };
    Ok((r, (None, None, params, params_def, any_rw, false)))
}

/// One entry of a pointy parameter list: a `[...]` / `(...)` destructuring
/// pattern (returned with an empty name for the caller to fill in) or an
/// ordinary parameter.
fn parse_destructuring_or_plain_param(input: &str) -> PResult<'_, ParamDef> {
    // An anonymous destructuring pattern may carry a type constraint:
    // `for @pairs -> Pair (:key($k), :value($v))` (Config::BINDish, Red).
    // Only the *named* spelling `-> Pair $p (:$key)` had a path, because
    // `parse_for_pointy_param` keeps a type constraint only when a sigil
    // follows it; the anonymous one reached no branch at all and the whole
    // `for` failed to parse.
    let (after_tc, type_constraint) =
        match super::super::sub_param::parse_type_constraint_expr(input) {
            Some((r, tc)) => {
                let (r2, _) = ws(r)?;
                if r2.starts_with(['[', '(']) {
                    (r2, Some(tc))
                } else {
                    (input, None)
                }
            }
            None => (input, None),
        };
    let (open, close) = match after_tc.as_bytes().first() {
        Some(b'[') => ('[', ']'),
        Some(b'(') => ('(', ')'),
        _ => {
            // A sigiled parameter may carry a parenthesised or bracketed
            // sub-signature after its name, too: `-> $key, % (:$count)`.
            // The first parameter has a caller-side path that attaches this
            // suffix, but later parameters come through this helper and used
            // to leave the opener unconsumed for the block parser. Reuse the
            // complete signature parser here so defaults, traits, and nested
            // named destructuring keep the same representation as ordinary
            // sub declarations.
            if matches!(input.as_bytes().first(), Some(b'$' | b'@' | b'%' | b'&')) {
                match super::super::sub_param::parse_single_param(input) {
                    Ok((r, mut p)) if p.sub_signature.is_some() => {
                        p.block_param = true;
                        return Ok((r, p));
                    }
                    Err(error) if error.is_fatal() => return Err(error),
                    _ => {}
                }
            }
            return parse_for_pointy_param(input);
        }
    };
    let (r, _) = parse_char(after_tc, open)?;
    let (r, _) = ws(r)?;
    let (r, sub_params) = super::super::parse_param_list_pub(r)?;
    let (r, _) = ws(r)?;
    let (r, _) = parse_char(r, close)?;
    // The caller numbers the name; a bracket pattern keeps its form in it.
    let name = if open == '[' {
        FOR_UNPACK_ARRAY.to_string()
    } else {
        String::new()
    };
    Ok((
        r,
        ParamDef {
            name,
            spans: destructure_spans(input, r, type_constraint.as_deref()),
            type_constraint,
            block_param: true,
            ..ParamDef::destructure(sub_params, open == '[')
        },
    ))
}

/// Where a destructuring pattern (`($a, $b)`, `Pair (:key($k))`), read from
/// `input` up to `rest`, was written: all of it, and its type.
// Cost: O(t), t = length of the type.
fn destructure_spans(input: &str, rest: &str, ty: Option<&str>) -> crate::ast::parsed::ParamSpans {
    let span = crate::parser::primary::source_span;
    crate::ast::parsed::ParamSpans {
        param: span(input, rest),
        type_: ty
            .filter(|ty| input.starts_with(ty))
            .map_or(crate::ast::SrcSpan::NONE, |ty| {
                span(input, &input[ty.len()..])
            }),
        ..Default::default()
    }
}

fn parse_for_pointy_param(input: &str) -> PResult<'_, ParamDef> {
    let (rest, mut p) = parse_for_pointy_param_inner(input)?;
    crate::parser::stmt::sub_param::refuse_non_scalar_rw(input, &p)?;
    if !input.starts_with("::") {
        let names = p.traits.iter().map(String::as_str);
        crate::parser::stmt::decl::warn_repeated_traits(names, input);
    }
    crate::parser::decl_doc::attach_param(input, rest, &p);
    // Where the parameter was written (the parameter parser records it for
    // every other pointy block): `Signature` / `Parameter` ranges in `.AST`.
    if !p.spans.param.is_some() {
        p.spans = crate::parser::stmt::sub_param::param_spans(input, rest, &p);
    }
    Ok((rest, p))
}

fn parse_for_pointy_param_inner(input: &str) -> PResult<'_, ParamDef> {
    crate::parser::stmt::sub_param::reject_placeholder_or_twigil_param(input)?;
    // A type capture (`-> ::T { ... }`, `-> ::T $x`) is the sub parameter
    // parser's; without this `::T` was read as a type constraint with nothing
    // bound after it (Deps' `for Type.^roles -> ::Type { ... }`).
    if input.starts_with("::") {
        let (r, mut p) = crate::parser::stmt::sub_param::parse_single_param(input)?;
        p.block_param = true;
        return Ok((r, p));
    }
    crate::parser::stmt::sub_param::refuse_type(input)?;
    let rest = input;
    let mut type_constraint = None;
    // Use parse_type_constraint_expr so coercion types (`IO()`, `Int(Str)`),
    // qualified names, generics (`Array[Int]`) and definedness smileys (:D/:U)
    // are all consumed before the loop variable (e.g. `-> IO() $current`).
    // A sigilless param (`\name`) may also carry one: `-> Mu \type { ... }`.
    let rest = if let Some((r, tc)) = super::super::sub_param::parse_type_constraint_expr(rest) {
        if let Some(smiley) = super::super::sub_param::smiley_after_type_arguments(rest, r) {
            return Err(super::super::sub::invalid_param_smiley_error(smiley));
        }
        super::super::sub_param::check_invalid_type_smiley(&tc, rest)?;
        let (r2, _) = ws(r)?;
        // `-> Int *@a`, `-> Int +@a` and their `%` forms.
        if let Some(kind) = super::super::sub_param::array_or_hash_slurpy(r2) {
            return Err(super::super::sub::typed_slurpy_error(kind, Some(input)));
        }
        if r2.starts_with('$')
            || r2.starts_with('@')
            || r2.starts_with('%')
            || r2.starts_with('&')
            || r2.starts_with('*')
            || r2.starts_with('+')
            || r2.starts_with('\\')
        {
            type_constraint = Some(tc);
            r2
        } else {
            rest
        }
    } else {
        rest
    };

    // Slurpy marker: `*@rest`, `*%named`, `**@rest`, `+@rest`. A `for` header's
    // pointy signature accepts the same slurpies as any other pointy block (see
    // `pointy_param::parse_pointy_param`); without this the leading `*` made
    // `var_name` fail and the whole `for` statement fell back to being parsed as
    // a comma-separated expression list.
    let mut slurpy = false;
    let mut double_slurpy = false;
    let mut onearg = false;
    let rest = if rest.starts_with("**")
        && rest.len() > 2
        && matches!(rest.as_bytes()[2], b'@' | b'%' | b'$' | b'&')
    {
        slurpy = true;
        double_slurpy = true;
        &rest[2..]
    } else if rest.starts_with('*')
        && rest.len() > 1
        && matches!(rest.as_bytes()[1], b'@' | b'%' | b'$' | b'&')
    {
        slurpy = true;
        &rest[1..]
    } else if rest.starts_with('+')
        && rest.len() > 1
        && matches!(rest.as_bytes()[1], b'@' | b'%' | b'$' | b'&')
    {
        // Single-argument-rule slurpy: `for @a -> +@foo { ... }`.
        slurpy = true;
        onearg = true;
        &rest[1..]
    } else {
        rest
    };

    // Sigilless parameter: \name
    if let Some(r) = rest.strip_prefix('\\') {
        let (rest, name) = ident(r)?;
        // `-> \x is raw { }` (Spit's `Spit::Metamodel`, #20637).
        let (rest, (traits, trait_args)) = parse_for_param_traits(rest)?;
        let (rest, where_constraint) = super::super::sub_param::parse_optional_where(rest)?;
        return Ok((
            rest,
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
                name,
                default: None,
                multi_invocant: true,
                required: false,
                named: false,
                named_alias: false,
                slurpy: false,
                double_slurpy: false,
                onearg: false,
                sigilless: true,
                type_constraint,
                literal_value: None,
                sub_signature: None,
                where_constraint,
                traits,
                optional_marker: false,
                outer_sub_signature: None,
                code_signature: None,
                is_invocant: false,
                shape_constraints: None,
                block_param: true,
                code: Default::default(),
                trait_args,
            },
        ));
    }

    let for_original_sigil = rest.as_bytes().first().copied().unwrap_or(b'$');
    let (r, name) = var_name(rest)?;

    // Shape constraint for array parameters
    let mut shape_constraints = None;
    let r = if for_original_sigil == b'@' && r.starts_with('[') {
        let (r2, dims) = parse_array_shape_suffix(r)?;
        shape_constraints = (!dims.is_empty()).then_some(dims);
        r2
    } else {
        r
    };

    // `$x?` marks an optional param, `$x!` an explicitly-required one. Track the
    // optional marker so the compiler does not count `$x?` toward the required
    // arity of a multi-param loop.
    let mut optional_marker = false;
    let mut required = false;
    let mut rest = if let Some(after) = r.strip_prefix('?') {
        optional_marker = true;
        after
    } else if let Some(after) = r.strip_prefix('!') {
        required = true;
        after
    } else {
        r
    };

    let (after_traits, (traits, trait_args)) = parse_for_param_traits(rest)?;
    // `-> Int $v where -127 .. 127 { ... }` (Imlib2): a post-constraint, as
    // in any other signature.
    let (after_where, where_constraint) =
        super::super::sub_param::parse_optional_where(after_traits)?;
    rest = after_where;

    let (r, _) = ws(rest)?;
    let mut default = None;
    if let Some(after_eq) = r.strip_prefix('=')
        && !after_eq.starts_with('>')
    {
        let (after_eq, _) = ws(after_eq)?;
        let (after_default, default_expr) =
            super::super::sub_param::parse_param_default_expr(after_eq)?;
        default = Some(default_expr);
        rest = after_default;
    } else {
        rest = r;
    }

    let param_name = match for_original_sigil {
        b'@' => format!("@{}", name),
        b'%' => format!("%{}", name),
        b'&' => format!("&{}", name),
        _ => name,
    };

    Ok((
        rest,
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
            name: param_name,
            default,
            multi_invocant: true,
            required,
            named: false,
            named_alias: false,
            slurpy,
            double_slurpy,
            onearg,
            sigilless: false,
            type_constraint,
            literal_value: None,
            sub_signature: None,
            where_constraint,
            traits,
            trait_args,
            optional_marker,
            outer_sub_signature: None,
            code_signature: None,
            is_invocant: false,
            shape_constraints,
            block_param: true,
            code: Default::default(),
        },
    ))
}

/// The name a `for` loop's lone `(…)` destructuring pattern binds under.
/// Only the parser and RakuAST read these names: the compiler declares and
/// unpacks the parameter under whatever name it carries.
pub const FOR_UNPACK: &str = "__for_unpack";
/// The same for a `[…]` pattern, kept apart so the source form survives.
pub const FOR_UNPACK_ARRAY: &str = "__for_unpack_array";

/// The name of the `index`th destructuring pattern among several:
/// `__for_unpack_N`, or `__for_unpack_array_N` for a `[…]` pattern (`form`
/// is the pattern's unnumbered name, empty for `(…)`).
pub fn indexed_unpack_name(form: &str, index: usize) -> String {
    if form == FOR_UNPACK_ARRAY {
        format!("{FOR_UNPACK_ARRAY}_{index}")
    } else {
        format!("{FOR_UNPACK}_{index}")
    }
}
