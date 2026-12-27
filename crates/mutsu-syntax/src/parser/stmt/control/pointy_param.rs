use super::*;

pub fn parse_pointy_param(input: &str) -> PResult<'_, ParamDef> {
    let (r, param) = parse_pointy_param_noted(input)?;
    // The block body opened next binds it (ADR-18342 amendment 1).
    crate::parser::stmt::simple::begin_scope_vars::note_signature_params(std::iter::once(&param));
    Ok((r, param))
}

fn parse_pointy_param_noted(input: &str) -> PResult<'_, ParamDef> {
    let anon_states_before = crate::parser::stmt::simple::current_scope_anon_state_count();
    let (mut r, mut param) = parse_pointy_param_inner(input)?;
    crate::parser::stmt::sub_param::refuse_non_scalar_rw(input, &param)?;
    crate::parser::stmt::decl::warn_repeated_traits(param.traits.iter().map(String::as_str), input);
    crate::parser::stmt::sub_param::forget_anonymous_param_state(anon_states_before, &param);
    // A default on a capture parameter (`-> |c = 42`) is `X::Parameter::Default`
    // in rakudo, not a syntax error: read it and let the validator reject it.
    if input.starts_with('|') && param.slurpy && param.default.is_none() {
        let (after, _) = ws(r)?;
        if after.starts_with('=') && !after.starts_with("==") && !after.starts_with("=>") {
            let (after, _) = ws(&after[1..])?;
            let (after, default) = crate::parser::stmt::sub_param::parse_param_default_expr(after)?;
            param.default = Some(default);
            r = after;
        }
    }
    // A capture parameter takes a sub-signature that unpacks the captured
    // arguments: `-> |c ($a, $b)`, `-> | ($, $v)`. A raw one (`-> \x ($a, $b)`)
    // unpacks its value.
    if input.starts_with(['|', '\\']) {
        let (after, _) = ws(r)?;
        if after.starts_with('(') {
            let (after, _) = parse_char(after, '(')?;
            let (after, _) = ws(after)?;
            let (after, sub_params) = super::sub::parse_param_list(after)?;
            let (after, _) = ws(after)?;
            let (after, _) = parse_char(after, ')')?;
            param.sub_signature = Some(sub_params);
            return Ok((after, param));
        }
    }
    crate::parser::stmt::sub_param::reject_shape_in_parens(input, r, &param)?;
    // A parameter one of the hand-written branches below read (`-> *@a`)
    // records where it was written, as one the signature parser read does.
    if !param.spans.param.is_some() {
        param.spans = crate::parser::stmt::sub_param::param_spans(input, r, &param);
    }
    Ok((r, param))
}

fn parse_pointy_param_inner(input: &str) -> PResult<'_, ParamDef> {
    crate::parser::stmt::sub_param::reject_placeholder_or_twigil_param(input)?;
    // Positional destructuring sub-signature: `-> [$a, $b] { ... }`.
    // A bare `[...]` binds a single Positional argument and unpacks it — an
    // anonymous `@` param carrying the sub-signature (mirrors `sub f([$a,$b])`).
    if input.starts_with('[') {
        let (r, _) = parse_char(input, '[')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ']')?;
        return Ok((r, ParamDef::destructure(sub_params, true)));
    }

    // Anonymous named parameter carrying a sub-signature: `-> :($a, $b) { ... }`.
    // Despite reading like a signature literal, rakudo parses this as ONE
    // parameter — an anonymous named `$` whose sub-signature is `($a, $b)`, so
    // `(-> :($a, $b) { }).signature.gist` is `(:$ ($a, $b))`. The sub-parameter
    // parser already gets this exactly right (`sub (:($a, $b))` produces the
    // same shape), so delegate to it instead of restating the shape here: every
    // other branch below is a hand-rolled copy of one of its cases, and this is
    // the one place a copy buys nothing. `block_param` is the only field that
    // differs, and it is a property of the enclosing pointy block rather than
    // of the parameter's spelling.
    //
    // Without this, `-> :(PrettyDump $pretty, $ds, Int:D :$depth = 0 --> Str)`
    // (PrettyDump, and Collection / RakuConfig through it) reached no branch at
    // all and the whole block failed to parse.
    if input.starts_with(":(") {
        let (r, mut p) = crate::parser::stmt::sub_param::parse_single_param(input)?;
        p.block_param = true;
        return Ok((r, p));
    }

    // Anonymous destructure with no type constraint at all: `-> $c, ($a, $b)`
    // and `-> $_, $content, (:$label, :$screen, |)` (Selkie::UI's
    // `&.set-content`, and Grammar::Editor through it). A *first* parameter
    // spelled that way is unpacked by the pointy header itself, so only a later
    // one reaches here — where the type-constraint branches above do not match
    // (there is no type) and the sigil branches below cannot start at a `(`.
    // Same delegation as the two branches below: `sub ($c, (:$label))` already
    // builds exactly this parameter.
    if input.starts_with('(') {
        let (r, mut p) = crate::parser::stmt::sub_param::parse_single_param(input)?;
        p.block_param = true;
        return Ok((r, p));
    }

    // Renamed named parameter: `-> :counter(&c) { ... }`, `-> :key($k) { ... }`.
    // The `:$x` shorthand is handled below; the `:name(<param>)` alias form is
    // the sub parameter parser's (Test::Describe). Same delegation as `:(` above.
    if let Some(after_colon) = input.strip_prefix(':')
        && after_colon.starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        let (r, mut p) = crate::parser::stmt::sub_param::parse_single_param(input)?;
        p.block_param = true;
        return Ok((r, p));
    }

    // Anonymous parameter carrying BOTH a type constraint and an unpacking
    // sub-signature: `-> Pair (:key($k), :value($v)) { ... }`, and its bracket
    // spelling `-> List [$a, $b]`. Only the *named* form (`-> Pair $p (:$key)`)
    // had a branch here, because the type-constraint branch below insists on a
    // sigil after the type; the anonymous one reached no branch at all and the
    // whole block failed to parse. Same delegation as `:(` above — the sub
    // parameter parser already builds this shape for `sub f(Pair (:key($k)))`.
    if let Some((after_tc, _)) = super::super::sub_param::parse_type_constraint_expr(input)
        && let Ok((after_ws, _)) = ws(after_tc)
        && after_ws.starts_with(['(', '['])
    {
        let (r, mut p) = crate::parser::stmt::sub_param::parse_single_param(input)?;
        p.block_param = true;
        return Ok((r, p));
    }

    // Optional type constraint before the variable
    // Use parse_type_constraint_expr to handle coercion types (e.g., Numeric(Cool)),
    // qualified names (Int::Odd), definedness markers (:D/:U), etc.
    let mut rest = input;
    let mut type_constraint = None;
    rest = if let Some((r, tc)) = super::super::sub_param::parse_type_constraint_expr(rest) {
        if let Some(smiley) = super::super::sub_param::smiley_after_type_arguments(rest, r) {
            return Err(super::super::sub::invalid_param_smiley_error(smiley));
        }
        super::super::sub_param::check_invalid_type_smiley(&tc, rest)?;
        let (r2, _) = ws(r)?;
        // `-> Int *@a`, `-> Int +@a` and their `%` forms.
        if let Some(kind) = crate::parser::stmt::sub_param::array_or_hash_slurpy(r2) {
            return Err(super::super::sub::typed_slurpy_error(kind, Some(input)));
        }
        if r2.starts_with('$')
            || r2.starts_with('@')
            || r2.starts_with('%')
            || r2.starts_with('&')
            || r2.starts_with('*')
            || r2.starts_with('+')
            || r2.starts_with('\\')
            || (r2.starts_with(':')
                && r2.len() > 1
                && matches!(r2.as_bytes()[1], b'$' | b'@' | b'%' | b'&'))
        {
            type_constraint = Some(tc);
            r2
        } else if (r2.starts_with(['{', ',']) || r2.starts_with("-->"))
            && let Some(value) = super::super::sub_param::constant_literal(&tc)
            && super::super::sub_param::literal_param_type(&value).is_some()
        {
            // `-> Inf { }`: the constant's value is the literal.
            let mut p =
                crate::parser::stmt::sub_param::make_param(crate::ast::LITERAL_PARAM.to_string());
            p.literal_value = Some(value);
            p.block_param = true;
            return Ok((r2, p));
        } else if r2.starts_with('{') || r2.starts_with(',') || r2.starts_with("-->") {
            // Type-only parameter in pointy block (e.g., `-> True { }`, `-> Int { }`)
            let mut p = if tc == "True" || tc == "False" {
                super::super::super::add_parse_warning(
                    format!(
                        "Potential difficulties:\n    Literal values in signatures are smartmatched against and smartmatch with `{}` will always {}. Use the `where` clause instead.",
                        tc,
                        if tc == "True" { "succeed" } else { "fail" }
                    ),
                    crate::parser::primary::current_line_number(input),
                );
                ParamDef::bool_literal(tc == "True")
            } else {
                let mut p = ParamDef::type_only();
                p.type_constraint = Some(tc);
                p
            };
            p.block_param = true;
            return Ok((r2, p));
        } else {
            rest
        }
    } else {
        rest
    };

    // Sigilless parameter: \name, optionally preceded by a type constraint
    // (`-> Mu \type { ... }` — how JSON::Unmarshal writes its `where` lambdas).
    if let Some(r) = rest.strip_prefix('\\') {
        crate::parser::stmt::sub_param::refuse_marked_sigil(rest)?;
        let (r, name) = ident(r)?;
        // ...and, like every other parameter shape, it may carry `is` traits and
        // a default: `-> $, \v is raw { ... }` is how Proxee writes its `STORE`
        // block. Only the sigilled and `+name` branches parsed a tail, so the
        // trait was left unconsumed and the whole pointy block failed at its
        // opening brace.
        let mut traits = Vec::new();
        let mut trait_args = Vec::new();
        let (mut r, _) = ws(r)?;
        while let Some(after_is) = keyword("is", r) {
            let (after_is, _) = ws1(after_is)?;
            let (after_is, trait_name) = ident(after_is)?;
            let (after_is, trait_arg) = sub::validate_param_trait_pub(&trait_name, after_is)?;
            if let Some(trait_arg) = trait_arg {
                trait_args.push((trait_name.clone(), trait_arg));
            }
            traits.push(trait_name);
            let (after_is, _) = ws(after_is)?;
            r = after_is;
        }
        let mut default = None;
        if let Some(after_eq) = r.strip_prefix('=')
            && !after_eq.starts_with('>')
        {
            let (after_eq, _) = ws(after_eq)?;
            let (after_default, default_expr) =
                crate::parser::stmt::sub_param::parse_param_default_expr(after_eq)?;
            default = Some(default_expr);
            r = after_default;
        }
        let rest = r;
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
                default,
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
                outer_sub_signature: None,
                code_signature: None,
                where_constraint: None,
                traits,
                trait_args,
                optional_marker: false,
                is_invocant: false,
                shape_constraints: None,
                block_param: true,
                code: Default::default(),
            },
        ));
    }

    // Slurpy marker for pointy params: *@a, *%h, *$x, *&cb, and double-slurpy variants.
    let mut slurpy = false;
    let mut double_slurpy = false;
    let mut onearg = false;
    if rest.starts_with("**")
        && rest.len() > 2
        && matches!(rest.as_bytes()[2], b'@' | b'%' | b'$' | b'&')
    {
        slurpy = true;
        double_slurpy = true;
        rest = &rest[2..];
    } else if rest.starts_with('*')
        && rest.len() > 1
        && matches!(rest.as_bytes()[1], b'@' | b'%' | b'$' | b'&')
    {
        slurpy = true;
        rest = &rest[1..];
    } else if rest.starts_with('+')
        && rest.len() > 1
        && matches!(rest.as_bytes()[1], b'@' | b'%' | b'$' | b'&')
    {
        // Single-argument-rule slurpy: `-> +@foo { ... }`.
        slurpy = true;
        onearg = true;
        rest = &rest[1..];
    } else if rest.starts_with('+')
        && rest.len() > 1
        && (rest.as_bytes()[1].is_ascii_alphabetic() || rest.as_bytes()[1] == b'_')
    {
        // Sigilless single-argument-rule slurpy: `-> +a { ... }`.
        let (r, name) = ident(&rest[1..])?;
        let mut traits = Vec::new();
        let mut trait_args = Vec::new();
        let (mut r, _) = ws(r)?;
        while let Some(after_is) = keyword("is", r) {
            let (after_is, _) = ws1(after_is)?;
            let (after_is, trait_name) = ident(after_is)?;
            let (after_is, trait_arg) = sub::validate_param_trait_pub(&trait_name, after_is)?;
            if let Some(trait_arg) = trait_arg {
                trait_args.push((trait_name.clone(), trait_arg));
            }
            traits.push(trait_name);
            let (after_is, _) = ws(after_is)?;
            r = after_is;
        }
        let mut default = None;
        if let Some(after_eq) = r.strip_prefix('=')
            && !after_eq.starts_with('>')
        {
            let (after_eq, _) = ws(after_eq)?;
            let (after_default, default_expr) =
                crate::parser::stmt::sub_param::parse_param_default_expr(after_eq)?;
            default = Some(default_expr);
            r = after_default;
        }
        return Ok((
            r,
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
                default,
                multi_invocant: true,
                required: false,
                named: false,
                named_alias: false,
                slurpy: true,
                double_slurpy: false,
                onearg: true,
                sigilless: true,
                type_constraint,
                literal_value: None,
                sub_signature: None,
                outer_sub_signature: None,
                code_signature: None,
                where_constraint: None,
                traits,
                trait_args,
                optional_marker: false,
                is_invocant: false,
                shape_constraints: None,
                block_param: true,
                code: Default::default(),
            },
        ));
    }

    // Capture-all pointy parameter: -> |, -> |$c, -> |c
    if let Some(stripped) = rest.strip_prefix('|') {
        crate::parser::stmt::sub_param::refuse_marked_sigil(rest)?;
        let (r, _) = ws(stripped)?;
        // Optional capture variable name with sigil
        if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') || r.starts_with('&') {
            let (r, name) = var_name(r)?;
            return Ok((
                r,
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
                    slurpy: true,
                    double_slurpy: false,
                    onearg: false,
                    sigilless: false,
                    type_constraint,
                    literal_value: None,
                    sub_signature: None,
                    outer_sub_signature: None,
                    code_signature: None,
                    where_constraint: None,
                    traits: Vec::new(),
                    optional_marker: false,
                    is_invocant: false,
                    shape_constraints: None,
                    block_param: true,
                    code: Default::default(),
                    trait_args: Vec::new(),
                },
            ));
        }

        // Sigilless capture variable name
        if let Ok((r, name)) = ident(r)
            && !matches!(name.as_str(), "where" | "is")
        {
            return Ok((
                r,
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
                    slurpy: true,
                    double_slurpy: false,
                    onearg: false,
                    sigilless: true,
                    type_constraint,
                    literal_value: None,
                    sub_signature: None,
                    outer_sub_signature: None,
                    code_signature: None,
                    where_constraint: None,
                    traits: Vec::new(),
                    optional_marker: false,
                    is_invocant: false,
                    shape_constraints: None,
                    block_param: true,
                    code: Default::default(),
                    trait_args: Vec::new(),
                },
            ));
        }

        // Bare capture marker. An anonymous capture absorbs both positional and
        // named arguments, exactly like a named capture (|c), so it must be
        // sigilless for binding/dispatch to treat it as a full slurpy.
        return Ok((
            r,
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
                name: "_capture".to_string(),
                default: None,
                multi_invocant: true,
                required: false,
                named: false,
                named_alias: false,
                slurpy: true,
                double_slurpy: false,
                onearg: false,
                sigilless: true,
                type_constraint,
                literal_value: None,
                sub_signature: None,
                outer_sub_signature: None,
                code_signature: None,
                where_constraint: None,
                traits: Vec::new(),
                optional_marker: false,
                is_invocant: false,
                shape_constraints: None,
                block_param: true,
                code: Default::default(),
                trait_args: Vec::new(),
            },
        ));
    }

    // Anonymous callable pointy parameter with code signature: -> &:(Str) { ... }
    if rest.starts_with("&:(") {
        let r = &rest[1..]; // skip '&'
        let (r, _) = parse_char(r, ':')?;
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, (sig_params, sig_ret)) = super::sub::parse_param_list_with_return(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;

        let mut optional_marker = false;
        let mut required_marker = false;
        let mut rest = if let Some(after) = r.strip_prefix('?') {
            optional_marker = true;
            after
        } else if let Some(after) = r.strip_prefix('!') {
            required_marker = true;
            after
        } else {
            r
        };

        let mut traits = Vec::new();
        let mut trait_args = Vec::new();
        loop {
            let (r, _) = ws(rest)?;
            let Some(after_is) = keyword("is", r) else {
                rest = r;
                break;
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
                name: "&".to_string(),
                default: None,
                multi_invocant: true,
                required: required_marker,
                named: false,
                named_alias: false,
                slurpy,
                double_slurpy,
                onearg: false,
                sigilless: false,
                type_constraint,
                literal_value: None,
                sub_signature: None,
                outer_sub_signature: None,
                code_signature: Some((sig_params, sig_ret)),
                where_constraint: None,
                traits,
                trait_args,
                optional_marker,
                is_invocant: false,
                shape_constraints: None,
                block_param: true,
                code: Default::default(),
            },
        ));
    }

    // Literal parameters use the same grammar in sub and pointy signatures.
    if let Some((rest, value)) = crate::parser::stmt::sub_param::parse_literal_param_value(rest) {
        let mut param =
            crate::parser::stmt::sub_param::make_param(crate::ast::LITERAL_PARAM.to_string());
        param.literal_value = Some(value);
        param.slurpy = slurpy;
        param.double_slurpy = double_slurpy;
        param.type_constraint = type_constraint;
        param.block_param = true;
        let rest = crate::parser::stmt::sub_param::literal_param_tail(rest, &mut param)?;
        return Ok((rest, param));
    }

    // Named parameter prefix: :$x, :@l, :%h
    let mut named = false;
    if rest.starts_with(':')
        && rest.len() > 1
        && matches!(rest.as_bytes()[1], b'$' | b'@' | b'%' | b'&')
    {
        named = true;
        rest = &rest[1..];
    }

    let original_sigil = rest.as_bytes().first().copied().unwrap_or(b'$');
    let (rest, name) = var_name(rest)?;

    // Shape constraint for array parameters: @a[3], @a[*]
    let mut shape_constraints = None;
    let rest = if original_sigil == b'@' && rest.starts_with('[') {
        let (r, dims) = parse_array_shape_suffix(rest)?;
        shape_constraints = (!dims.is_empty()).then_some(dims);
        r
    } else {
        rest
    };

    // Optional marker on pointy params: $x? / $x!
    let mut optional_marker = false;
    let mut required_marker = false;
    let mut rest = if let Some(after) = rest.strip_prefix('?') {
        optional_marker = true;
        after
    } else if let Some(after) = rest.strip_prefix('!') {
        required_marker = true;
        after
    } else {
        rest
    };

    // Optional parameter traits: `is rw`, `is copy`, ...
    let mut traits = Vec::new();
    let mut trait_args = Vec::new();
    loop {
        let (r, _) = ws(rest)?;
        let Some(after_is) = keyword("is", r) else {
            rest = r;
            break;
        };
        let (after_is, _) = ws1(after_is)?;
        let (after_is, trait_name) = ident(after_is)?;
        let (after_is, trait_arg) = sub::validate_param_trait_pub(&trait_name, after_is)?;
        if let Some(trait_arg) = trait_arg {
            trait_args.push((trait_name.clone(), trait_arg));
        }
        traits.push(trait_name);
        rest = after_is;
    }

    // Optional default value: `$x = expr`
    let mut default = None;
    let (r, _) = ws(rest)?;
    if let Some(after_eq) = r.strip_prefix('=')
        && !after_eq.starts_with('>')
    {
        let (after_eq, _) = ws(after_eq)?;
        let (after_default, default_expr) =
            crate::parser::stmt::sub_param::parse_param_default_expr(after_eq)?;
        default = Some(default_expr);
        rest = after_default;
    } else {
        rest = r;
    }

    // Optional unpacking sub-signature: `-> Pair $p (:$key, :$value) { ... }`
    // Also the bracket form used for hash/positional destructure of the bound
    // value: `-> % [:$k, :@v] { ... }` / `-> @a [$x, $y] { ... }` (mirrors the
    // `sub f(% [:$k])` path in sub_param). Parse and preserve for runtime binding.
    let mut sub_signature = None;
    let (r, _) = ws(rest)?;
    if r.starts_with('(') {
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        sub_signature = Some(sub_params);
        rest = r;
    } else if r.starts_with('[') {
        let (r, _) = parse_char(r, '[')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ']')?;
        sub_signature = Some(sub_params);
        rest = r;
    } else {
        rest = r;
    }

    // Optional where-constraint on pointy parameters: `-> $x where Int|Bool { ... }`
    let (r, _) = ws(rest)?;
    let (rest, where_constraint) = if let Some(r) = keyword("where", r) {
        let (r, _) = ws(r)?;
        let (r, constraint) = if r.starts_with('{') {
            let (r, body) = crate::parser::primary::parse_block_body(r)?;
            (
                r,
                Expr::AnonSub {
                    body,
                    is_rw: false,
                    is_raw: false,
                    is_block: true,
                    doc: Default::default(),
                },
            )
        } else {
            expression(r)?
        };
        (r, Some(Box::new(constraint)))
    } else {
        (r, None)
    };

    // Prefix name with sigil for proper runtime binding
    let param_name = match original_sigil {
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
            required: required_marker,
            named,
            named_alias: false,
            slurpy,
            double_slurpy,
            onearg,
            sigilless: false,
            type_constraint,
            literal_value: None,
            sub_signature,
            outer_sub_signature: None,
            code_signature: None,
            where_constraint,
            traits,
            trait_args,
            optional_marker,
            is_invocant: false,
            shape_constraints,
            block_param: true,
            code: Default::default(),
        },
    ))
}
