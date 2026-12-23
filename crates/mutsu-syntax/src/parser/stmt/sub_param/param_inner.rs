use crate::ast::LitView;
use crate::ast::ParamDef;
use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult, parse_char};

pub fn parse_single_param(input: &str) -> PResult<'_, ParamDef> {
    let anon_states_before = crate::parser::stmt::simple::current_scope_anon_state_count();
    let (mut rest, mut p) = parse_single_param_inner(input)?;
    super::helpers::forget_anonymous_param_state(anon_states_before, &p);
    // A capture parameter (`|`, `|c`) takes no default, but rakudo parses one
    // and rejects it as `X::Parameter::Default` rather than as a syntax error,
    // so read it here and leave the verdict to the signature validator.
    if input.starts_with('|') && p.slurpy && p.default.is_none() {
        let (after, _) = ws(rest)?;
        if after.starts_with('=') && !after.starts_with("==") && !after.starts_with("=>") {
            let (after, _) = ws(&after[1..])?;
            let (after, default) = super::helpers::parse_param_default_expr(after)?;
            p.default = Some(default);
            rest = after;
        }
    }
    // The `is required` trait is exactly the `!` required marker; normalize it
    // onto the canonical `required` flag (and drop the now-redundant trait) so
    // all binding sites enforce it identically to `:$n!` — e.g. `:$n is required`
    // must die when `n` is not passed, even alongside a `*%h` slurpy.
    if p.traits.iter().any(|t| t == "required") {
        p.required = true;
        p.traits.retain(|t| t != "required");
    }
    crate::parser::decl_doc::attach_param(input, rest, &p);
    p.spans = param_spans(input, rest, &p);
    Ok((rest, p))
}

/// Where the parameter `p`, read from `input` up to `rest`, was written: all
/// of it, and its target variable (ADR-10723 Stage 2).
// Cost: O(n), n = length of the parameter's source.
pub fn param_spans(input: &str, rest: &str, p: &ParamDef) -> crate::ast::parsed::ParamSpans {
    let text = input[..input.len() - rest.len()].trim_end();
    let param = crate::parser::primary::source_span(input, &input[text.len()..]);
    let target = target_offset(text, p).map_or(crate::ast::SrcSpan::NONE, |(at, len)| {
        crate::parser::primary::source_span(&input[at..], &input[at + len..])
    });
    let type_ = p
        .type_constraint
        .as_deref()
        .and_then(|tc| text.find(tc).map(|at| (at, tc.len())))
        .map_or(crate::ast::SrcSpan::NONE, |(at, len)| {
            crate::parser::primary::source_span(&input[at..], &input[at + len..])
        });
    let span_of =
        |at: usize, end: usize| crate::parser::primary::source_span(&input[at..], &input[end..]);
    let mut from = 0;
    let traits = p
        .traits
        .iter()
        .map(|name| match is_trait_offset(text, from, name) {
            Some((at, name_at)) => {
                from = name_at + name.len();
                crate::ast::parsed::TraitSpans {
                    whole: span_of(at, from),
                    name: span_of(name_at, from),
                }
            }
            None => crate::ast::parsed::TraitSpans::default(),
        })
        .collect();
    crate::ast::parsed::ParamSpans {
        param,
        target,
        type_,
        traits,
    }
}

/// Where `is NAME` is written in `text` at or after `from`: the offsets of the
/// `is` and of the name.
// Cost: O(n), n = length of `text`.
fn is_trait_offset(text: &str, from: usize, name: &str) -> Option<(usize, usize)> {
    let is_ident = |c: char| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'';
    let mut cursor = from;
    while let Some(found) = text[cursor..].find("is") {
        let at = cursor + found;
        cursor = at + 2;
        if text[..at].ends_with(is_ident) {
            continue;
        }
        let after = &text[at + 2..];
        let name_at = at + 2 + (after.len() - after.trim_start().len());
        if name_at > at + 2
            && text[name_at..].starts_with(name)
            && !text[name_at + name.len()..].starts_with(is_ident)
        {
            return Some((at, name_at));
        }
    }
    None
}

/// The offset and length of `p`'s variable in its source `text`.
// Cost: O(n), n = length of `text`.
fn target_offset(text: &str, p: &ParamDef) -> Option<(usize, usize)> {
    let is_ident = |c: char| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'';
    if super::helpers::is_anonymous_sigil_param(p) || is_anonymous_name(&p.name) {
        return anonymous_target_offset(text, &p.name);
    }
    // `|c`: a sigilless capture, whose target is the name after the `|`.
    if p.sigilless && p.slurpy && text.starts_with('|') {
        let after = &text[1..];
        let at = 1 + after.len() - after.trim_start().len();
        return (text[at..].starts_with(p.name.as_str())
            && !text[at + p.name.len()..].starts_with(is_ident))
        .then_some((at, p.name.len()));
    }
    let (needle, skip) = if p.sigilless {
        (format!("\\{}", p.name), 1)
    } else if p.name.starts_with(['$', '@', '%', '&']) {
        (p.name.clone(), 0)
    } else {
        (format!("${}", p.name), 0)
    };
    let mut from = 0;
    while let Some(at) = text[from..].find(&needle) {
        let at = from + at;
        let end = at + needle.len();
        if !text[end..].starts_with(is_ident) {
            return Some((at + skip, needle.len() - skip));
        }
        from = end;
    }
    None
}

/// Whether `name` is the parser's name for an anonymous `$` / `@` / `%` /
/// `&` parameter, with or without its sigil.
// Cost: O(1).
fn is_anonymous_name(name: &str) -> bool {
    matches!(
        name.trim_start_matches(['@', '%', '&']),
        "__ANON_STATE#"
            | "__ANON_OPTIONAL__"
            | "__ANON_ARRAY__"
            | "__ANON_HASH__"
            | "__ANON_CODE__"
    )
}

/// Where the bare sigil of an anonymous parameter is written in `text`: its
/// first sigil not followed by a name (an optional twigil-like `?` / `!`
/// marker after it is the parameter's, not a name's).
// Cost: O(n), n = length of `text`.
fn anonymous_target_offset(text: &str, name: &str) -> Option<(usize, usize)> {
    let sigil = match name.trim_start_matches(['@', '%', '&']) {
        "__ANON_STATE#" | "__ANON_OPTIONAL__" => '$',
        "__ANON_ARRAY__" => '@',
        "__ANON_HASH__" => '%',
        "__ANON_CODE__" => '&',
        _ => return None,
    };
    let starts_name = |c: char| c.is_alphanumeric() || c == '_';
    let at = text.find(sigil)?;
    let after = &text[at + 1..];
    let after = after
        .strip_prefix(['?', '!', '*', '.', '^'])
        .unwrap_or(after);
    (!after.starts_with(starts_name) && !after.starts_with(['<', '('])).then_some((at, 1))
}

/// A nominal type may be followed by a **type capture** of the same parameter:
/// `Int:D ::T $x`, `::?CLASS:_ ::THIS: $x` (`Data::Record`, #7984).
///
/// The capture-first order (`::T Int:D $x`) is parsed by the capture branch in
/// [`parse_single_param_inner`]; this is the very same parameter written the
/// other way round, so it delegates to that branch and hangs the nominal half
/// back on the result. Keeping one branch is what makes every shape the capture
/// path already knows — a bare capture, an invocant marker, a default, traits, a
/// `where` clause — work in this order too, for free.
///
/// Returns `None` when what follows the type is not a capture at all, so the
/// caller falls through to its own reading of it (`:$x` is a NAMED parameter,
/// `::?ROLE` a pseudo-type, `::($t)` an indirect one).
fn param_with_leading_type_capture<'a>(
    rest: &'a str,
    tc: &str,
    named: bool,
    slurpy: bool,
) -> Option<PResult<'a, ParamDef>> {
    super::type_constraint::strip_type_capture(rest)?;
    Some(parse_single_param_inner(rest).map(|(r, mut p)| {
        if p.type_constraint.is_none() {
            p.type_constraint = Some(tc.to_string());
        }
        p.named |= named;
        p.slurpy |= slurpy;
        (r, p)
    }))
}

fn parse_single_param_inner(input: &str) -> PResult<'_, ParamDef> {
    let mut rest = input;
    let mut named = false;
    let mut slurpy = false;
    let mut type_constraint = None;

    // Array sub-signature: [Type1, Type2, ...] → anonymous @ with sub-sig
    if rest.starts_with('[') {
        let (r, _) = parse_char(rest, '[')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ']')?;
        let mut p = ParamDef::destructure(sub_params, true);
        let (r, tail) = super::helpers::parse_subsig_tail(r)?;
        tail.apply(&mut p);
        return Ok((r, p));
    }

    // Capture-all: (|), (|$c), (|c), or capture sub-signature forms like | ($x)
    if let Some(stripped) = rest.strip_prefix('|') {
        let (r, _) = ws(stripped)?;
        if r.starts_with('(') {
            let (r, _) = parse_char(r, '(')?;
            let (r, _) = ws(r)?;
            let (r, sub_params) = super::super::sub::parse_param_list(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            let (r, _) = ws(r)?;
            let mut p = ParamDef::destructure(sub_params, false);
            // An anonymous capture `|(...)` consumes ALL remaining arguments;
            // mark it slurpy+sigilless (like the named `|c(...)` form) so it is
            // distinguishable from a plain one-argument destructuring
            // `(...)` parameter, which is also recorded under `__subsig__`.
            p.slurpy = true;
            p.sigilless = true;
            let (r, tail) = super::helpers::parse_subsig_tail(r)?;
            tail.apply(&mut p);
            return Ok((r, p));
        }
        let (r, _) = ws(r)?;
        // Optional capture variable name with sigil, optionally followed by
        // a capture sub-signature: |$c ($a, $b?)
        if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') {
            let (r, name) = super::super::var_name(r)?;
            let mut p = super::helpers::make_param(name);
            p.slurpy = true;
            let (r, _) = ws(r)?;
            if r.starts_with('(') {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, sub_params) = super::super::sub::parse_param_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                p.sub_signature = Some(sub_params);
                let (r, tail) = super::helpers::parse_subsig_tail(r)?;
                tail.apply(&mut p);
                return Ok((r, p));
            }
            return Ok((r, p));
        }
        // Sigilless capture variable name: |c, |args, optionally followed by
        // a capture sub-signature: |c ($a, $b?)
        // or a where constraint: |c where { ... }
        if let Ok((r_ident, name)) = super::super::ident(r)
            && !matches!(name.as_str(), "where" | "is")
        {
            let mut p = super::helpers::make_param(name);
            p.slurpy = true;
            p.sigilless = true;
            let (r_ident, _) = ws(r_ident)?;
            if r_ident.starts_with('(') {
                let (r_ident, _) = parse_char(r_ident, '(')?;
                let (r_ident, _) = ws(r_ident)?;
                let (r_ident, sub_params) = super::super::sub::parse_param_list(r_ident)?;
                let (r_ident, _) = ws(r_ident)?;
                let (r_ident, _) = parse_char(r_ident, ')')?;
                p.sub_signature = Some(sub_params);
                let (r_ident, tail) = super::helpers::parse_subsig_tail(r_ident)?;
                tail.apply(&mut p);
                return Ok((r_ident, p));
            }
            // Traits on a named capture: |c is raw
            let (r_ident, (traits, trait_args)) = capture_traits(r_ident)?;
            p.traits = traits;
            p.trait_args = trait_args;
            // Check for where constraint on named capture: |c where { ... }
            let (r_ident, where_constraint) = if let Some(r2) =
                super::super::keyword("where", r_ident)
            {
                let (r2, _) = ws(r2)?;
                let (r2, constraint) = super::where_constraint::parse_where_constraint_expr(r2)?;
                (r2, Some(Box::new(constraint)))
            } else {
                (r_ident, None)
            };
            p.where_constraint = where_constraint;
            return Ok((r_ident, p));
        }
        // Bare |, possibly followed by traits/where
        let mut p = super::helpers::make_param("_capture".to_string());
        p.slurpy = true;
        // An anonymous capture absorbs both positional and named arguments,
        // exactly like a named capture (|c). Mark it sigilless so binding and
        // multi-dispatch treat it as a hash+positional slurpy.
        p.sigilless = true;
        let (r, _) = ws(r)?;
        let (r, (param_traits, param_trait_args)) = capture_traits(r)?;
        let (r, where_constraint) = if let Some(r2) = super::super::keyword("where", r) {
            let (r2, _) = ws(r2)?;
            let (r2, constraint) = super::where_constraint::parse_where_constraint_expr(r2)?;
            (r2, Some(Box::new(constraint)))
        } else {
            (r, None)
        };
        p.traits = param_traits;
        p.trait_args = param_trait_args;
        p.where_constraint = where_constraint;
        return Ok((r, p));
    }

    // Slurpy: *@arr or *%hash or *$scalar or *[...] (slurpy unpack)
    let mut slurpy_sigil = None;
    let mut double_slurpy = false;
    let mut onearg = false;
    // Single-argument rule slurpy marker (+@a, +%h, +$x, +&f, or sigilless +foo).
    // Treat as regular slurpy for now.
    if rest.starts_with('+')
        && rest.len() > 1
        && (rest.as_bytes()[1] == b'@'
            || rest.as_bytes()[1] == b'%'
            || rest.as_bytes()[1] == b'$'
            || rest.as_bytes()[1] == b'&')
    {
        onearg = true;
        rest = &rest[1..];
    }
    // A BARE `+` is the ANONYMOUS one-arg-rule slurpy — the `+@` spelling with
    // the sigil left off, exactly as `*@` may be written `*@`: rakudo accepts
    // `proto MAKEOP(Str:D, +) {*}` (Data::Record::Test, #7954). Only the
    // sigilled (`+@a`) and sigilless-NAME (`+foo`) forms were parameters at all,
    // so a signature holding a bare `+` failed at its closing paren. It binds the
    // same anonymous array the `+@` path mints.
    if let Some(after_plus) = rest.strip_prefix('+') {
        let tail = after_plus.trim_start();
        // `+ [$a, $b]` / `+ ($a, $b)`: the anonymous one-arg slurpy with a
        // sub-signature written after a space (annotations' `EXPORT`).
        if let Some(open) = tail.chars().next().filter(|c| matches!(c, '[' | '(')) {
            let close = if open == '[' { ']' } else { ')' };
            let (r, _) = parse_char(tail, open)?;
            let (r, _) = ws(r)?;
            let (r, sub_params) = super::super::sub::parse_param_list(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, close)?;
            let mut p = ParamDef::destructure(sub_params, true);
            p.slurpy = true;
            p.onearg = true;
            return Ok((r, p));
        }
        if tail.is_empty() || tail.starts_with([')', ',', ';']) || tail.starts_with("-->") {
            let mut p = super::helpers::make_param("@__ANON_ARRAY__".to_string());
            p.onearg = true;
            p.named = named;
            p.type_constraint = type_constraint;
            return Ok((after_plus, p));
        }
    }

    // Sigilless single-argument rule slurpy: +foo
    if rest.starts_with('+') && rest.len() > 1 && rest.as_bytes()[1].is_ascii_alphabetic() {
        let r = &rest[1..];
        if let Ok((r, name)) = super::super::ident(r) {
            let (r, _) = ws(r)?;
            // Handle traits (is copy, is rw, etc.)
            let mut param_traits = Vec::new();
            let mut param_trait_args = Vec::new();
            let (mut r, _) = ws(r)?;
            while let Some(rt) = super::super::keyword("is", r) {
                let (rt, _) = ws1(rt)?;
                let (rt, trait_name) = super::super::ident(rt)?;
                let (rt, trait_arg) =
                    super::super::sub::validate_param_trait(&trait_name, &param_traits, rt)?;
                if let Some(trait_arg) = trait_arg {
                    param_trait_args.push((trait_name.clone(), trait_arg));
                }
                param_traits.push(trait_name);
                let (rt, _) = ws(rt)?;
                r = rt;
            }
            // `+bar where all-items ...` (WhereList): a `where` constraint
            // may follow, exactly as on a `\bar` parameter.
            let (r, where_constraint) = super::where_constraint::parse_optional_where(r)?;
            // Default value
            let (r, default) = if r.starts_with('=') && !r.starts_with("==") {
                let r = &r[1..];
                let (r, _) = ws(r)?;
                let (r, expr) = super::helpers::parse_param_default_expr(r)?;
                (r, Some(expr))
            } else {
                (r, None)
            };
            let mut p = super::helpers::make_param(name);
            p.where_constraint = where_constraint;
            p.slurpy = true;
            p.onearg = true;
            p.sigilless = true;
            p.named = named;
            p.default = default;
            p.type_constraint = type_constraint;
            p.traits = param_traits;
            p.trait_args = param_trait_args;
            return Ok((r, p));
        }
    }
    if rest.starts_with('*')
        && rest.len() > 1
        && (rest.as_bytes()[1] == b'@'
            || rest.as_bytes()[1] == b'%'
            || rest.as_bytes()[1] == b'$'
            || rest.as_bytes()[1] == b'&')
    {
        slurpy = true;
        slurpy_sigil = Some(rest.as_bytes()[1] as char);
        rest = &rest[1..];
    }

    // Slurpy unpack: *[$a, $b, ...] — gather remaining args then unpack.
    // `+[$a, ...]` is the single-argument-rule spelling of the same.
    if rest.starts_with("*[") || rest.starts_with("+[") {
        let plus = rest.starts_with('+');
        let r = &rest[1..]; // skip '*' / '+', keep '['
        let (r, _) = parse_char(r, '[')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ']')?;
        let mut p = ParamDef::destructure(sub_params, true);
        p.slurpy = true;
        p.onearg = plus;
        return Ok((r, p));
    }

    // Handle ::?CLASS and ::?ROLE pseudo-types in signatures (must come before named check)
    if rest.starts_with("::?CLASS") || rest.starts_with("::?ROLE") {
        let end = if rest.starts_with("::?CLASS") { 8 } else { 7 };
        let pseudo_type = &rest[..end];
        let r = &rest[end..];
        let (r, tc) = if r.starts_with(":D") || r.starts_with(":U") || r.starts_with(":_") {
            let smiley = &r[..2];
            (&r[2..], format!("{}{}", pseudo_type, smiley))
        } else {
            (r, pseudo_type.to_string())
        };
        // `::?CLASS::D: $x` (Getopt::Advance) is the pseudo-type followed
        // directly by a type capture `::D`, not an invocant marker: rakudo
        // reads it as `:(::D ::?CLASS $: $x)`.
        if r.starts_with(':')
            && !r.starts_with("::")
            && !r.starts_with(":D")
            && !r.starts_with(":U")
            && !r.starts_with(":_")
        {
            // The `:` here is the invocant marker. Return the invocant param
            // with rest positioned AT the `:` so parse_param_list_inner can
            // detect it and mark the param as invocant before parsing more params.
            let mut p = super::helpers::make_param("self".to_string());
            p.type_constraint = Some(tc);
            p.is_invocant = true;
            p.implicit_invocant = true;
            return Ok((r, p));
        }
        let (r, _) = ws(r)?;
        // `::?CLASS:_ ::THIS: $x` — the pseudo-type is captured under a name of
        // its own before the invocant marker. See
        // `param_with_leading_type_capture`; without it the `::THIS` fell into
        // the whitespace-separated-invocant-marker arm below, which left the
        // capture's own `::` for the parameter-list loop to choke on.
        if let Some(parsed) = param_with_leading_type_capture(r, &tc, named, slurpy) {
            return parsed;
        }
        // A NAMED parameter may follow the pseudo-type just as a positional one
        // can: `method create(::?ROLE:D :from(:$for)!)` constrains the named
        // parameter, it does not declare an invocant (an invocant's `:` is
        // attached directly to the type and was already consumed above). The
        // marker is only a named parameter when an identifier or sigil follows
        // it immediately — `::?CLASS:D : $x` keeps its invocant reading.
        let starts_named_param = r
            .strip_prefix(':')
            .and_then(|after| after.chars().next())
            .is_some_and(|c| matches!(c, '$' | '@' | '%' | '&') || c.is_alphabetic() || c == '_');
        if r.starts_with('$')
            || r.starts_with('@')
            || r.starts_with('%')
            || r.starts_with('&')
            || r.starts_with('\\')
            || starts_named_param
        {
            type_constraint = Some(tc);
            rest = r;
        } else if r.starts_with(':') {
            // A whitespace-separated invocant marker (`::?CLASS : $x`); the form
            // with the `:` attached to the type was consumed above.
            let mut p = super::helpers::make_param("self".to_string());
            p.type_constraint = Some(tc);
            p.is_invocant = true;
            p.implicit_invocant = true;
            return Ok((r, p));
        } else if r.starts_with('(') {
            // A `(` after the pseudo-type is not this branch's business: it
            // opens either a coercion (`::?CLASS()`) or an anonymous destructure
            // (`method m(::?CLASS:D (:$a))`, ASTQuery), and the general
            // type-constraint path below already parses every spelling of both —
            // together with the `?`/`!` marker, `is` traits, `where` clause and
            // default that may follow. `parse_type_constraint_expr` reads
            // `::?CLASS` and its smiley itself, so leaving `rest` where it was
            // hands the whole parameter to that path intact. Consuming it here
            // as a type-only parameter instead left the `(` unread and failed
            // the enclosing signature.
        } else {
            // Neither a variable nor an invocant marker follows: this is an
            // ANONYMOUS POSITIONAL parameter typed by the pseudo-type, exactly as
            // `sub f(Int)` is. Only the `:` marker declares an invocant, so
            // `multi prefix:<-->(::?CLASS) is export { ... }` (CRDT, #7954) is a
            // one-argument sub — reading it as an invocant made it an
            // X::Syntax::Signature::InvocantNotAllowed in a `sub`, and turned
            // `method m(::?CLASS)` into a zero-argument method.
            return super::helpers::type_only_param(r, tc, named, slurpy);
        }
    }

    // Named param marker: :$name (but not :: which is a parametric type prefix)
    if rest.starts_with(':') && !rest.starts_with("::") {
        named = true;
        rest = &rest[1..];
    }

    // Type-capture parameter: ::T $x  or bare ::T
    //
    // The capture name lives in `ParamDef::type_capture`, NEVER as a `"::T"`
    // spelling in `type_constraint` (#7984): a parameter can carry a capture and
    // a nominal type at once, which one `Option<String>` cannot express.
    if let Some((after_capture, capture_name, capture_smiley)) =
        super::type_constraint::strip_type_capture_with_smiley(rest)
    {
        let (r, _) = ws(after_capture)?;
        rest = r;
        if rest.starts_with('=') && !rest.starts_with("==") {
            let r = &rest[1..];
            let (r, _) = ws(r)?;
            let (r, default) = super::helpers::parse_param_default_expr(r)?;
            let mut p = ParamDef::bare_type_capture(&capture_name);
            p.named = named;
            p.slurpy = slurpy;
            p.default = Some(default);
            return Ok((r, p));
        }
        // `::T is copy`, `::T where { … }`: a bare capture's own traits and
        // constraint (#22962).
        if super::super::keyword("is", rest).is_some()
            || super::super::keyword("where", rest).is_some()
        {
            let (r, (traits, trait_args)) = capture_traits(rest)?;
            let mut p = ParamDef::bare_type_capture(&capture_name);
            p.named = named;
            p.slurpy = slurpy;
            p.traits = traits;
            p.trait_args = trait_args;
            let Some(r_where) = super::super::keyword("where", r) else {
                return Ok((r, p));
            };
            let (r_where, _) = ws(r_where)?;
            let (r, constraint) = super::where_constraint::parse_where_constraint_expr(r_where)?;
            p.where_constraint = Some(Box::new(constraint));
            return Ok((r, p));
        }
        // What can follow a BARE capture (`::Enum` with no variable of its
        // own): the end of the list, the next parameter, or the signature's
        // return constraint. `-->` belongs here for the same reason `)` does —
        // it ends the parameter, and the arrow is the enclosing signature's to
        // parse, not this parameter's. Without it, `method add-enum-type(Str
        // $name, ::Enum --> Promise)` (Protocol::Postgres, and Net::Postgres
        // through it) fell through to the "anything else is a parameter in its
        // own right" path below, which tried to parse `--> Promise)` as one.
        if rest.starts_with(')')
            || rest.starts_with(']')
            || rest.starts_with(',')
            || rest.starts_with(';')
            || rest.starts_with("-->")
            // `{` ends a bare capture in a pointy header: `for @a -> ::T { ... }`.
            || rest.starts_with('{')
        {
            let mut p = ParamDef::bare_type_capture(&capture_name);
            p.named = named;
            p.slurpy = slurpy;
            return Ok((rest, p));
        }
        if rest.starts_with(':') && !rest.starts_with("::") {
            // Check if this `:` is an invocant marker (followed by whitespace/sigil/paren)
            // rather than a named-parameter marker.
            // In `(::T: $ where Foo[T])`, the `:` after `::T` is the invocant separator.
            let after_colon = &rest[1..];
            let is_invocant_marker = after_colon.is_empty()
                || after_colon.starts_with(' ')
                || after_colon.starts_with('\t')
                || after_colon.starts_with('\n')
                || after_colon.starts_with('\r')
                || after_colon.starts_with(')')
                || after_colon.starts_with(',');
            if is_invocant_marker {
                // Return the bare ::T as a standalone param; leave `:` for the
                // outer param-list loop to handle as the invocant marker.
                let mut p = ParamDef::bare_type_capture(&capture_name);
                p.named = named;
                p.slurpy = slurpy;
                return Ok((rest, p));
            }
        }
        // Anything else after the capture is a parameter in its own right:
        // a variable (`::T $x`), a named one (`::T :$x`), or a nominal type
        // (`::T Foo:D $x`). Parse it normally and hang the capture off the
        // result — one choke point, so every later-built `ParamDef` shape
        // (defaults, traits, `where`, sub-signatures) keeps the capture
        // without each construction site having to remember it.
        let (r, mut p) = parse_single_param_inner(rest)?;
        crate::type_captures::note(&capture_name);
        // A smiley on the capture (`::T:D $x`) constrains the parameter's
        // definedness: rakudo reads it as `::T Any:D $x` (#19020).
        if let Some(smiley) = capture_smiley.filter(|s| *s != ":_")
            && p.type_constraint.is_none()
        {
            p.type_constraint = Some(format!("Any{smiley}"));
        }
        p.type_capture = Some(capture_name);
        // The RakuAST view puts the smiley back on the `Type::Capture` node.
        p.type_capture_smiley = capture_smiley.and_then(|s| s.chars().nth(1));
        p.named |= named;
        p.slurpy |= slurpy;
        return Ok((r, p));
    }

    // Type constraint (may be qualified: IO::Path)
    // Skip type constraint parsing for named params with lowercase identifiers
    // followed by '('. A `::T` ident capture never reaches here — the
    // type-capture branch above consumes every spelling of one and returns.

    // — those are named aliases like :x($r), not type constraints. The external
    // name may start with an uppercase letter too (`:PRUNED($p)`, `:ASTART($a)` in
    // Algorithm::Diff): `:Name($var)` is always a named alias, never a type — a
    // type constraint on a named param is written before the colon (`Int :$x`).
    // Restricting this to lowercase let an uppercase alias fall into the
    // type-constraint/coercion path, which returned without consuming a trailing
    // default (`:ASTART($a) = 0`).
    //
    // The test is on the first CHARACTER, through the same oracle
    // `parse_raku_ident` starts from — not on the first BYTE. A Raku identifier
    // may start with any Unicode alphabetic character, and an alias is an
    // identifier like any other (`:ν(:$!nu) = 1` in Statistics::Distributions,
    // `:σ($s)`, `:名前($s)`). A byte test sees a UTF-8 lead byte such as 0xCE,
    // decides it is not a name, and drops the alias into exactly the
    // type-constraint path this flag exists to avoid — the same failure the
    // uppercase case above describes, reached by a different route.
    let skip_type_for_named_alias = named
        && rest.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && rest.contains('(');
    // `q{a}` / `qq[a]` / `Q<a>` is a quoted literal parameter, not a type.
    let quote_literal = ["qq", "q", "Q"].iter().any(|word| {
        rest.strip_prefix(word)
            .is_some_and(|r| r.starts_with(['{', '[', '(', '<', '/', '|', '!']))
    });
    if type_constraint.is_none()
        && !skip_type_for_named_alias
        && !quote_literal
        && let Some((r, tc)) = super::type_constraint::parse_type_constraint_expr(rest)
    {
        // Validate type smiley before proceeding
        super::type_constraint::check_invalid_type_smiley(&Some(tc.clone()))?;
        let (r2, _) = ws(r)?;

        // Check for coercion type: Int() or Int(Rat)
        // Also handles sub-signature: Type (inner-params)
        if let Some(after_open) = r2.strip_prefix('(') {
            let (after_ws, _) = ws(after_open)?;
            // Coercion type: Int() — empty parens
            if let Some(r3) = after_ws.strip_prefix(')') {
                let (r3, _) = ws(r3)?;
                // This is a coercion type like Int()
                type_constraint = Some(format!("{}()", tc));
                rest = r3;
                // Re-check named after type
                if rest.starts_with(':') {
                    named = true;
                    rest = &rest[1..];
                }
            } else if let Some((inner_r, source_type)) =
                super::type_constraint::parse_type_constraint_expr(after_ws)
            {
                let (inner_r, _) = ws(inner_r)?;
                if let Some(r3) = inner_r.strip_prefix(')') {
                    let (r3, _) = ws(r3)?;
                    // This is a coercion type like Int(Rat)
                    type_constraint = Some(format!("{}({})", tc, source_type));
                    rest = r3;
                    if rest.starts_with(':') {
                        named = true;
                        rest = &rest[1..];
                    }
                } else {
                    // Fall through to sub-signature parsing
                    let (r3, _) = parse_char(r2, '(')?;
                    let (r3, _) = ws(r3)?;
                    let (r3, sub_params) = super::super::sub::parse_param_list(r3)?;
                    let (r3, _) = ws(r3)?;
                    let (r3, _) = parse_char(r3, ')')?;
                    let (r3, _) = ws(r3)?;
                    let mut p = ParamDef::destructure(sub_params, false);
                    p.type_constraint = Some(tc);
                    p.named = named;
                    p.slurpy = slurpy;
                    return Ok((r3, p));
                }
            } else {
                // Parse sub-signature (destructuring)
                let (r3, _) = parse_char(r2, '(')?;
                let (r3, _) = ws(r3)?;
                let (r3, sub_params) = super::super::sub::parse_param_list(r3)?;
                let (r3, _) = ws(r3)?;
                let (r3, _) = parse_char(r3, ')')?;
                let (r3, _) = ws(r3)?;
                let mut p = ParamDef::destructure(sub_params, false);
                p.type_constraint = Some(tc);
                p.named = named;
                p.slurpy = slurpy;
                // Handle optional (?) / required (!) suffix after sub-signature
                let (rest, required, opt_marker) = super::helpers::parse_required_suffix(r3);
                // Skip whitespace
                let (rest, _) = ws(rest)?;
                // Handle is copy, is rw, is readonly, is raw traits
                let mut param_traits = Vec::new();
                let mut param_trait_args = Vec::new();
                let (mut rest, _) = ws(rest)?;
                while let Some(r) = super::super::keyword("is", rest) {
                    let (r, _) = ws1(r)?;
                    let (r, trait_name) = super::super::ident(r)?;
                    let (r, trait_arg) =
                        super::super::sub::validate_param_trait(&trait_name, &param_traits, r)?;
                    if let Some(trait_arg) = trait_arg {
                        param_trait_args.push((trait_name.clone(), trait_arg));
                    }
                    param_traits.push(trait_name);
                    let (r, _) = ws(r)?;
                    rest = r;
                }
                p.traits = param_traits;
                p.trait_args = param_trait_args;
                p.required = required;
                p.optional_marker = opt_marker;
                // Handle where constraint
                let (rest, where_constraint) = if let Some(r) = super::super::keyword("where", rest)
                {
                    let (r, _) = ws(r)?;
                    let (r, constraint) = super::where_constraint::parse_where_constraint_expr(r)?;
                    (r, Some(Box::new(constraint)))
                } else {
                    (rest, None)
                };
                p.where_constraint = where_constraint;
                return Ok((rest, p));
            }
        }

        // `Int:D ::T $x is raw` — a capture of the parameter's type written
        // AFTER the nominal one. It has to be tested before the `:` arm below,
        // which would otherwise read the capture's first colon as the named
        // marker and leave `:T $x` behind.
        if let Some(parsed) = param_with_leading_type_capture(r2, &tc, named, slurpy) {
            return parsed;
        }
        // `Int [$a, $b]`: an array sub-signature after a type. rakudo builds
        // the same anonymous `@` parameter as the bare `[$a, $b]` and drops the
        // type (`:(@ (Any $a, Any $b))`), so `f([1, 2])` binds.
        if r2.starts_with('[') && !named && !slurpy {
            return parse_single_param_inner(r2);
        }
        if r2.starts_with('$')
            || r2.starts_with('@')
            || r2.starts_with('%')
            || r2.starts_with('&')
            || (r2.starts_with('*')
                && r2.len() > 1
                && (r2.as_bytes()[1] == b'$'
                    || r2.as_bytes()[1] == b'@'
                    || r2.as_bytes()[1] == b'%'
                    || r2.as_bytes()[1] == b'&'))
            || r2.starts_with(':')
            || r2.starts_with('|')
            || r2
                .strip_prefix('+')
                .is_some_and(|r| r.starts_with(crate::parser::helpers::is_raku_identifier_start))
            || r2.starts_with('\\')
        {
            type_constraint = Some(tc);
            rest = r2;
            // Re-check named after type
            if rest.starts_with(':') {
                named = true;
                rest = &rest[1..];
            }
        } else if r2.starts_with(')')
            || r2.starts_with(',')
            || r2.starts_with(']')
            || r2.starts_with(';')
            || r2.starts_with('{')
            || r2.starts_with("-->")
            // A type-only parameter may still carry traits / a where clause:
            // `Pointer is rw` (a NativeCall out-parameter), `Int where * > 0`.
            || super::super::keyword("is", r2).is_some()
            || super::super::keyword("where", r2).is_some()
            // ... and a default: `Str = Str` (SQL::Abstract's `render-from`).
            || (r2.starts_with('=') && !r2.starts_with("==") && !r2.starts_with("=>"))
        {
            // True/False in signature position are literal Bool values, not type names.
            // In Raku, `sub f(True)` means "type Bool, smartmatched against True".
            // Smartmatch against True always succeeds, and against False always
            // fails, but either makes the candidate narrower than a plain Bool.
            if (tc == "True" || tc == "False")
                && (r2.starts_with(')')
                    || r2.starts_with(',')
                    || r2.starts_with(']')
                    || r2.starts_with(';')
                    || r2.starts_with('{')
                    || r2.starts_with("-->"))
            {
                crate::parser::add_parse_warning(
                    format!(
                        "Potential difficulties:\n    Literal values in signatures are smartmatched against and smartmatch with `{}` will always {}. Use the `where` clause instead.",
                        tc,
                        if tc == "True" { "succeed" } else { "fail" }
                    ),
                    crate::parser::primary::current_line_number(r2),
                );
                let mut p = ParamDef::bool_literal(tc == "True");
                p.named = named;
                p.slurpy = slurpy;
                return Ok((r2, p));
            }
            // Bare identifier as type-only parameter (e.g., enum values in multi dispatch)
            // multi infix:<->(e1, e2) { ... }
            return super::helpers::type_only_param(r2, tc, named, slurpy);
        } else {
            // Check for multiple prefix type constraints (e.g. `Int Str $x`)
            if let Some((r3, _second_tc)) = super::type_constraint::parse_type_constraint_expr(r2) {
                let (r4, _) = ws(r3).unwrap_or((r3, ()));
                if r4.starts_with('$')
                    || r4.starts_with('@')
                    || r4.starts_with('%')
                    || r4.starts_with('&')
                    || r4.starts_with('\\')
                {
                    return Err(PError::raw(
                        "FATAL:X::Parameter::MultipleTypeConstraints: Multiple prefix type constraints are not supported. You may use a subset type instead."
                            .to_string(),
                        Some(r2.len()),
                    ));
                }
            }
        }
    }

    if let Some(tc) = type_constraint.take() {
        let (r, tc) = super::type_constraint::parse_of_type_constraint_chain(rest, tc)
            .ok_or_else(|| PError::expected("type"))?;
        type_constraint = Some(tc);
        rest = r;
    }

    // `Int() +x`: the single-argument slurpy coerced as a whole. A plain type
    // (`Int +x`) is accepted and constrains nothing, as in rakudo (#23182).
    if let Some(tc) = &type_constraint
        && !named
        && rest
            .strip_prefix('+')
            .is_some_and(|r| r.starts_with(crate::parser::helpers::is_raku_identifier_start))
    {
        let (r, mut p) = parse_single_param_inner(rest)?;
        p.type_constraint = Some(tc.clone());
        return Ok((r, p));
    }

    // Typed capture parameter, e.g. `Capture |cap`
    if type_constraint.is_some() && rest.starts_with('|') {
        let (r, mut p) = parse_single_param(rest)?;
        if p.type_constraint.is_none() {
            p.type_constraint = type_constraint.clone();
        }
        p.named = named;
        if slurpy {
            p.slurpy = true;
        }
        return Ok((r, p));
    }

    // Double slurpy marker may appear after a type constraint:
    // e.g. `Array **@AoA`
    if rest.starts_with("**")
        && rest.len() > 2
        && (rest.as_bytes()[2] == b'@' || rest.as_bytes()[2] == b'%')
    {
        slurpy = true;
        double_slurpy = true;
        slurpy_sigil = Some(rest.as_bytes()[2] as char);
        rest = &rest[2..];
    }
    // Slurpy marker may appear after a type constraint:
    // e.g. `Code *$block`, `Int *@xs`, `Hash *%h`.
    else if rest.starts_with('*')
        && rest.len() > 1
        && (rest.as_bytes()[1] == b'@'
            || rest.as_bytes()[1] == b'%'
            || rest.as_bytes()[1] == b'$'
            || rest.as_bytes()[1] == b'&')
    {
        slurpy = true;
        slurpy_sigil = Some(rest.as_bytes()[1] as char);
        rest = &rest[1..];
    }

    // Handle literal value parameters: multi sub foo(0), foo(-١), foo(Inf), foo("x")
    if let Some((after_lit, v)) = super::helpers::parse_literal_param_value(rest) {
        // A literal written before a parameter is that parameter's value
        // constraint (`'multi' :$multiness!`, `42 $n`): rakudo makes it a
        // post-constraint the argument is smartmatched against (#20466).
        // (`parse_literal_param_value` leaves `after_lit` past the whitespace.)
        if super::helpers::literal_constrains_param(after_lit) {
            let (r, mut p) = parse_single_param_inner(after_lit)?;
            let literal = crate::ast::Expr::Literal(v);
            p.where_constraint = Some(Box::new(match p.where_constraint.take() {
                None => literal,
                Some(existing) => crate::ast::Expr::Call {
                    name: crate::symbol::Symbol::intern("all"),
                    args: vec![literal, *existing],
                    listop: false,
                },
            }));
            return Ok((r, p));
        }
        let mut p = super::helpers::make_param(crate::ast::LITERAL_PARAM.to_string());
        // If no explicit type constraint, infer from the literal value type
        p.type_constraint = type_constraint.or_else(|| {
            Some(
                match v.view() {
                    LitView::Int(_) | LitView::BigInt(_) => "Int",
                    LitView::Num(_) => "Num",
                    LitView::Rat(..) | LitView::FatRat | LitView::BigRat => "Rat",
                    LitView::Str(_) => "Str",
                    LitView::Bool(_) => "Bool",
                    LitView::Complex(..) => "Complex",
                    _ => return None,
                }
                .to_string(),
            )
        });
        p.literal_value = Some(v);
        let (after_lit, constraint) = super::where_constraint::parse_optional_where(after_lit)?;
        p.where_constraint = constraint;
        if super::helpers::starts_param_default(after_lit) {
            let (r, _) = ws(&after_lit[1..])?;
            let (r, default) = super::helpers::parse_param_default_expr(r)?;
            p.default = Some(default);
            return Ok((r, p));
        }
        return Ok((after_lit, p));
    }

    // Sigilless parameter: \name or anonymous \
    if let Some(r) = rest.strip_prefix('\\') {
        // Perl 6 pre-GLR `\@args` / `\$x` is gone: rakudo reports
        // "Obsolete use of | or \ with sigil on param @args".
        if let Some(sigil) = r
            .chars()
            .next()
            .filter(|c| matches!(c, '$' | '@' | '%' | '&'))
            && let Ok((_, pname)) = super::super::ident(&r[sigil.len_utf8()..])
        {
            return Err(PError::fatal_at(
                format!(
                    "Obsolete use of | or \\ with sigil on param {}{}",
                    sigil, pname
                ),
                rest,
            ));
        }
        let (r, name) = match super::super::ident(r) {
            Ok((r, name)) => (r, name),
            Err(_) => (r, String::new()),
        };
        // An attached sub-signature destructures the argument the same way it
        // does for a sigiled parameter (`@p (Int, Str)`): `\p(Int, Str)` binds
        // `p` to the whole argument AND matches its elements against the inner
        // signature. Recognized directly after the name, before traits, so
        // `\p(Int) is raw` still parses its trait.
        // From here on the name is a term, whatever quote or keyword it spells:
        // `\m where m > 0`.
        if !name.is_empty() {
            crate::parser::stmt::simple::register_user_term_symbol(&name);
        }
        let (r_after_name_ws, _) = ws(r)?;
        let (r, sigilless_sub_signature) = if r_after_name_ws.starts_with('(') {
            let (r2, _) = parse_char(r_after_name_ws, '(')?;
            let (r2, _) = ws(r2)?;
            let (r2, sub_params) = super::super::sub::parse_param_list(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, _) = parse_char(r2, ')')?;
            (r2, Some(sub_params))
        } else {
            (r, None)
        };
        let (r, _) = ws(r)?;
        // `is copy`, `is rw`, `is readonly`, `is raw` traits
        let (mut r, _) = ws(r)?;
        let mut sigilless_traits = Vec::new();
        let mut sigilless_trait_args = Vec::new();
        while let Some(rt) = super::super::keyword("is", r) {
            let (rt, _) = ws1(rt)?;
            let (rt, trait_name) = super::super::ident(rt)?;
            let (rt, trait_arg) =
                super::super::sub::validate_param_trait(&trait_name, &sigilless_traits, rt)?;
            if let Some(trait_arg) = trait_arg {
                sigilless_trait_args.push((trait_name.clone(), trait_arg));
            }
            sigilless_traits.push(trait_name);
            let (rt, _) = ws(rt)?;
            r = rt;
        }
        // A `where` constraint may follow a sigilless parameter, before the
        // default value: `\N where * > 0`, `\N where BIG`.
        let (r, sigilless_where) = super::where_constraint::parse_optional_where(r)?;
        // Default value
        let (r, default) = if r.starts_with('=') && !r.starts_with("==") {
            let r = &r[1..];
            let (r, _) = ws(r)?;
            let (r, expr) = super::helpers::parse_param_default_expr(r)?;
            (r, Some(expr))
        } else {
            (r, None)
        };
        let mut p = super::helpers::make_param(name);
        p.named = named;
        p.slurpy = slurpy;
        p.double_slurpy = double_slurpy;
        p.onearg = onearg;
        p.sigilless = true;
        p.default = default;
        p.type_constraint = type_constraint;
        p.traits = sigilless_traits;
        p.trait_args = sigilless_trait_args;
        p.where_constraint = sigilless_where;
        p.sub_signature = sigilless_sub_signature;
        return Ok((r, p));
    }

    // Sub-signature without type: just (inner-params)
    if rest.starts_with('(') {
        let (r, _) = parse_char(rest, '(')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let (r, _) = ws(r)?;
        let (r, required, opt_marker) = super::helpers::parse_required_suffix(r);
        let (r, tail) = super::helpers::parse_subsig_tail(r)?;
        let mut p = ParamDef::destructure(sub_params, false);
        p.named = named;
        p.slurpy = slurpy;
        p.double_slurpy = double_slurpy;
        p.onearg = onearg;
        p.type_constraint = type_constraint;
        p.required = required;
        p.optional_marker = opt_marker;
        p.traits = tail.traits;
        p.trait_args = tail.trait_args;
        p.where_constraint = tail.where_constraint;
        p.default = tail.default;
        return Ok((r, p));
    }

    // Named parameter with alias: :key($var) or :value(&callback)
    if named && let Ok((r, alias_name)) = super::super::ident(rest) {
        let (r2, _) = ws(r)?;
        if r2.starts_with('(') {
            let (r3, _) = parse_char(r2, '(')?;
            let (r3, _) = ws(r3)?;
            // Inside could be a sub-signature or a single variable
            // Try to parse as a sub-signature first (handles nested params)
            let (r3, sub_params) = super::super::sub::parse_param_list(r3)?;
            let (r3, _) = ws(r3)?;
            let (r3, _) = parse_char(r3, ')')?;
            // If it's a single simple variable param, use its name; otherwise sub-signature.
            // An anonymous scalar `$` parses to the name `__ANON_STATE#`; it is still a
            // plain single variable, so accept it here (as the sigil-prefixed anonymous
            // `@__ANON_ARRAY__` / `%__ANON_HASH__` already are). Without this, a named
            // parameter with an anonymous scalar and a trailing sub-signature —
            // `:literal($) ($payload, *@arguments)` (SQL::Abstract) — skipped this branch
            // and the outer sub-signature went unparsed.
            if sub_params.len() == 1
                && sub_params[0].sub_signature.is_none()
                && (!sub_params[0].name.starts_with("__") || sub_params[0].name == "__ANON_STATE#")
            {
                let mut p = super::helpers::make_param(alias_name);
                p.named = true;
                p.named_alias = true;
                p.slurpy = slurpy;
                p.double_slurpy = double_slurpy;
                p.onearg = onearg;
                p.type_constraint = type_constraint;
                p.sub_signature = Some(sub_params);
                // Check for a sub-signature after the alias: :x($r) (Str $g, Any $i).
                // An optional `!`/`?` required marker may sit between the alias and
                // the sub-signature (`:function($)! (Str :$over)`), so consume it
                // first and re-check for the `(`.
                let (r3, _) = ws(r3)?;
                let (r3m, pre_required, pre_opt) = super::helpers::parse_required_suffix(r3);
                let (r3m, _) = ws(r3m)?;
                if r3m.starts_with('(') {
                    let (r4, _) = parse_char(r3m, '(')?;
                    let (r4, _) = ws(r4)?;
                    let (r4, outer_sub) = super::super::sub::parse_param_list(r4)?;
                    let (r4, _) = ws(r4)?;
                    let (r3_new, _) = parse_char(r4, ')')?;
                    p.outer_sub_signature = Some(outer_sub);
                    let (rest, post_required, post_opt) =
                        super::helpers::parse_required_suffix(r3_new);
                    p.required = pre_required || post_required;
                    p.optional_marker = pre_opt || post_opt;
                    let (rest, _) = ws(rest)?;
                    let mut param_traits = Vec::new();
                    let mut param_trait_args = Vec::new();
                    let (mut rest, _) = ws(rest)?;
                    while let Some(r) = super::super::keyword("is", rest) {
                        let (r, _) = ws1(r)?;
                        let (r, trait_name) = super::super::ident(r)?;
                        let (r, trait_arg) =
                            super::super::sub::validate_param_trait(&trait_name, &param_traits, r)?;
                        if let Some(trait_arg) = trait_arg {
                            param_trait_args.push((trait_name.clone(), trait_arg));
                        }
                        param_traits.push(trait_name);
                        let (r, _) = ws(r)?;
                        rest = r;
                    }
                    p.traits = param_traits;
                    p.trait_args = param_trait_args;
                    let (rest, where_constraint) =
                        if let Some(r) = super::super::keyword("where", rest) {
                            let (r, _) = ws(r)?;
                            let (r, constraint) =
                                super::where_constraint::parse_where_constraint_expr(r)?;
                            (r, Some(Box::new(constraint)))
                        } else {
                            (rest, None)
                        };
                    p.where_constraint = where_constraint;
                    let (rest_ws, _) = ws(rest)?;
                    let (rest, default) = if rest_ws.starts_with('=') && !rest_ws.starts_with("==")
                    {
                        let rest = &rest_ws[1..];
                        let (rest, _) = ws(rest)?;
                        let (rest, expr) = super::helpers::parse_param_default_expr(rest)?;
                        (rest, Some(expr))
                    } else {
                        (rest_ws, None)
                    };
                    p.default = default;
                    return Ok((rest, p));
                }
                // No outer sub-signature: any `!`/`?` marker was already consumed above.
                p.required = pre_required;
                p.optional_marker = pre_opt;
                // Skip whitespace
                let (rest, _) = ws(r3m)?;
                // Handle is copy, is rw, is readonly, is raw traits
                let mut param_traits = Vec::new();
                let mut param_trait_args = Vec::new();
                let (mut rest, _) = ws(rest)?;
                while let Some(r) = super::super::keyword("is", rest) {
                    let (r, _) = ws1(r)?;
                    let (r, trait_name) = super::super::ident(r)?;
                    let (r, trait_arg) =
                        super::super::sub::validate_param_trait(&trait_name, &param_traits, r)?;
                    if let Some(trait_arg) = trait_arg {
                        param_trait_args.push((trait_name.clone(), trait_arg));
                    }
                    param_traits.push(trait_name);
                    let (r, _) = ws(r)?;
                    rest = r;
                }
                p.traits = param_traits;
                p.trait_args = param_trait_args;
                // Handle where constraint
                let (rest, where_constraint) = if let Some(r) = super::super::keyword("where", rest)
                {
                    let (r, _) = ws(r)?;
                    let (r, constraint) = super::where_constraint::parse_where_constraint_expr(r)?;
                    (r, Some(Box::new(constraint)))
                } else {
                    (rest, None)
                };
                p.where_constraint = where_constraint;
                let (rest_ws, _) = ws(rest)?;
                let (rest, default) = if rest_ws.starts_with('=') && !rest_ws.starts_with("==") {
                    let rest = &rest_ws[1..];
                    let (rest, _) = ws(rest)?;
                    let (rest, expr) = super::helpers::parse_param_default_expr(rest)?;
                    (rest, Some(expr))
                } else {
                    (rest_ws, None)
                };
                p.default = default;
                return Ok((rest, p));
            }
            // Multiple params or complex: treat as sub-signature
            let mut p = super::helpers::make_param(alias_name);
            p.named = true;
            p.named_alias = true;
            p.slurpy = slurpy;
            p.double_slurpy = double_slurpy;
            p.onearg = onearg;
            p.type_constraint = type_constraint;
            p.sub_signature = Some(sub_params);
            // Handle optional (?) / required (!) suffix after sub-signature
            let (rest, required, opt_marker) = super::helpers::parse_required_suffix(r3);
            // Skip whitespace
            let (rest, _) = ws(rest)?;
            // Handle is copy, is rw, is readonly, is raw traits
            let mut param_traits = Vec::new();
            let mut param_trait_args = Vec::new();
            let (mut rest, _) = ws(rest)?;
            while let Some(r) = super::super::keyword("is", rest) {
                let (r, _) = ws1(r)?;
                let (r, trait_name) = super::super::ident(r)?;
                let (r, trait_arg) =
                    super::super::sub::validate_param_trait(&trait_name, &param_traits, r)?;
                if let Some(trait_arg) = trait_arg {
                    param_trait_args.push((trait_name.clone(), trait_arg));
                }
                param_traits.push(trait_name);
                let (r, _) = ws(r)?;
                rest = r;
            }
            p.traits = param_traits;
            p.trait_args = param_trait_args;
            p.required = required;
            p.optional_marker = opt_marker;
            // Handle where constraint
            let (rest, where_constraint) = if let Some(r) = super::super::keyword("where", rest) {
                let (r, _) = ws(r)?;
                let (r, constraint) = super::where_constraint::parse_where_constraint_expr(r)?;
                (r, Some(Box::new(constraint)))
            } else {
                (rest, None)
            };
            p.where_constraint = where_constraint;
            let (rest_ws, _) = ws(rest)?;
            let (rest, default) = if rest_ws.starts_with('=') && !rest_ws.starts_with("==") {
                let rest = &rest_ws[1..];
                let (rest, _) = ws(rest)?;
                let (rest, expr) = super::helpers::parse_param_default_expr(rest)?;
                (rest, Some(expr))
            } else {
                (rest_ws, None)
            };
            p.default = default;
            return Ok((rest, p));
        }
    }

    // Anonymous optional sigil parameters: $?, @?, %?
    for (prefix, anon_name) in [
        ("$?", "__ANON_OPTIONAL__"),
        ("@?", "@__ANON_ARRAY__"),
        ("%?", "%__ANON_HASH__"),
    ] {
        if let Some(after_q) = rest.strip_prefix(prefix)
            && (after_q.is_empty()
                || after_q.starts_with(',')
                || after_q.starts_with(')')
                || after_q.starts_with(' ')
                || after_q.starts_with('\t')
                || after_q.starts_with('\n')
                // An anonymous optional invocant: `method m($?: |) { ... }` — the
                // `:` (not `::`, which would be a package separator) is the
                // invocant marker, left for the outer param-list loop. `;` is the
                // multi-invocant separator.
                || (after_q.starts_with(':') && !after_q.starts_with("::"))
                || after_q.starts_with(';'))
        {
            let mut p = super::helpers::make_param(anon_name.to_string());
            p.named = named;
            p.slurpy = slurpy;
            p.double_slurpy = double_slurpy;
            p.onearg = onearg;
            p.type_constraint = type_constraint;
            p.optional_marker = true;
            // An anonymous optional still takes the ordinary parameter tail:
            // `Int @data, Int $seed = 0, $? where { $*KERNEL.bits == 64 }`
            // (Digest::xxHash). Returning here used to leave the `where` (or an
            // `is` trait, or a default) unconsumed, so the whole signature
            // failed at the closing paren. An invocant marker (`method m($?: |)`)
            // has none of those, so it still falls through untouched.
            let (after_q, tail) = super::helpers::parse_subsig_tail(after_q)?;
            p.traits = tail.traits;
            p.trait_args = tail.trait_args;
            p.where_constraint = tail.where_constraint;
            p.default = tail.default;
            return Ok((after_q, p));
        }
    }

    // Anonymous callable parameter with code signature: &:(Str --> Bool)
    if rest.starts_with("&:(") {
        let r = &rest[1..]; // skip '&'
        let (r, _) = parse_char(r, ':')?;
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, (sig_params, sig_ret)) = super::super::sub::parse_param_list_with_return(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let (r, required, opt_marker) = super::helpers::parse_required_suffix(r);
        let (r, _) = ws(r)?;

        let mut p = super::helpers::make_param("&".to_string());
        p.named = named;
        p.slurpy = slurpy;
        p.double_slurpy = double_slurpy;
        p.onearg = onearg;
        p.type_constraint = type_constraint;
        p.code_signature = Some((sig_params, sig_ret));
        p.required = required;
        p.optional_marker = opt_marker;

        let mut param_traits = Vec::new();
        let mut param_trait_args = Vec::new();
        let (mut r, _) = ws(r)?;
        while let Some(r2) = super::super::keyword("is", r) {
            let (r2, _) = ws1(r2)?;
            let (r2, trait_name) = super::super::ident(r2)?;
            let (r2, trait_arg) =
                super::super::sub::validate_param_trait(&trait_name, &param_traits, r2)?;
            if let Some(trait_arg) = trait_arg {
                param_trait_args.push((trait_name.clone(), trait_arg));
            }
            param_traits.push(trait_name);
            let (r2, _) = ws(r2)?;
            r = r2;
        }
        p.traits = param_traits;
        p.trait_args = param_trait_args;

        let (r, where_constraint) = if let Some(r2) = super::super::keyword("where", r) {
            let (r2, _) = ws(r2)?;
            let (r2, constraint) = super::where_constraint::parse_where_constraint_expr(r2)?;
            (r2, Some(Box::new(constraint)))
        } else {
            (r, None)
        };
        p.where_constraint = where_constraint;
        return Ok((r, p));
    }

    // Bare & (anonymous callable parameter). The `?`/`!` after `&` mark an
    // anonymous callable as optional/required ONLY when nothing (or a
    // terminator) follows — `&?`, `&!`. When an identifier follows, the `?`/`!`
    // is a *twigil* and this is a named/attributive callable param (`&?ROUTINE`,
    // `:&!writer`), which must fall through to twigil+name parsing below.
    let bare_amp_marker_terminates = |after: &[u8]| {
        after
            .first()
            .copied()
            .is_none_or(|c| !((c as char).is_ascii_alphanumeric() || c == b'_'))
    };
    // `& (Str --> Bool)`: an anonymous Callable parameter whose signature is
    // written inline, separated from `&` by (possibly commented) whitespace
    // rather than the `:` that `&:(...)` uses. Without this check the plain
    // whitespace-terminator case just below would swallow the `&` as a bare
    // anonymous callable and leave `(...)` unparsed, so peek past the
    // whitespace/comments for a `(` and, if found, fall through to the
    // general var_name + "sub-signature after variable" path — the same
    // path that already handles the named form `&cb (Str --> Bool)`.
    let bare_amp_paren_follows = rest.starts_with('&')
        && matches!(rest.as_bytes().get(1), Some(b' ' | b'\t' | b'\n'))
        && matches!(ws(&rest[1..]), Ok((r, _)) if r.starts_with('('));
    if !bare_amp_paren_follows
        && rest.starts_with('&')
        && (rest.len() == 1
            || rest.as_bytes()[1] == b','
            || rest.as_bytes()[1] == b')'
            || rest.as_bytes()[1] == b' '
            || rest.as_bytes()[1] == b'\t'
            || rest.as_bytes()[1] == b'\n'
            || ((rest.as_bytes()[1] == b'?' || rest.as_bytes()[1] == b'!')
                && bare_amp_marker_terminates(rest.as_bytes().get(2..).unwrap_or(&[]))))
    {
        let rest = &rest[1..];
        let (rest, required, opt_marker) = super::helpers::parse_required_suffix(rest);
        let mut p = super::helpers::make_param("&".to_string());
        p.named = named;
        p.slurpy = slurpy;
        p.double_slurpy = double_slurpy;
        p.onearg = onearg;
        p.type_constraint = type_constraint;
        p.required = required;
        p.optional_marker = opt_marker;
        let (rest, tail) = super::helpers::parse_subsig_tail(rest)?;
        p.traits = tail.traits;
        p.trait_args = tail.trait_args;
        p.where_constraint = tail.where_constraint;
        p.default = tail.default;
        return Ok((rest, p));
    }

    // Reject placeholder/twigil variables in signatures:
    //   $:x @:x %:x  -> X::Parameter::Placeholder (named, right => ':$x')
    //   $^x          -> X::Parameter::Placeholder (positional, right => '$x')
    //   $?x $=x $~x  -> X::Parameter::Twigil
    // ($!x / $.x are attribute twigils, handled separately as X::Syntax::NoSelf
    // or accessor params; $*x is a dynamic variable and is legal.)
    super::where_constraint::reject_placeholder_or_twigil_param(rest)?;
    // `sub f($0) { }` — numeric parameters cannot be declared, the signature
    // twin of the `my $0` check in `decl/my_decl.rs`.
    super::where_constraint::reject_numeric_param(rest)?;

    // Capture the original sigil before var_name strips it
    let original_sigil = rest.as_bytes().first().copied().unwrap_or(b'$');
    let param_sigil = rest.as_bytes().first().copied();
    // Handle $.x / @.x / %.x (public accessor twigil) in parameter context.
    // The '.' twigil is only valid in signatures, not in general expressions,
    // so we handle it here rather than in var_name.
    let (rest, name) =
        if (rest.starts_with("$.") || rest.starts_with("@.") || rest.starts_with("%."))
            && rest.len() > 2
            && rest.as_bytes()[2].is_ascii_alphabetic()
        {
            let sigil_prefix = if rest.starts_with('$') {
                ""
            } else if rest.starts_with('@') {
                "@"
            } else {
                "%"
            };
            let after_dot = &rest[2..]; // skip sigil + "."
            let end = after_dot
                .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
                .unwrap_or(after_dot.len());
            let ident = &after_dot[..end];
            (&after_dot[end..], format!("{}.{}", sigil_prefix, ident))
        } else {
            super::super::var_name(rest)?
        };

    // Shape constraint for array parameters: @a[3], @a[4,4], @a[*], @a[$n]
    let mut shape_constraints = None;
    let rest = if original_sigil == b'@' && rest.starts_with('[') {
        let (r, dims) = super::super::decl::parse_array_shape_suffix(rest)?;
        shape_constraints = (!dims.is_empty()).then_some(dims);
        r
    } else {
        rest
    };

    // Code signature constraint: &foo:(Str --> Bool)
    let mut code_sig = None;
    let rest = if original_sigil == b'&' && rest.starts_with(":(") {
        let r = &rest[1..]; // skip ':'
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws(r)?;
        let (r, (sig_params, sig_ret)) = super::super::sub::parse_param_list_with_return(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        code_sig = Some((sig_params, sig_ret));
        r
    } else {
        rest
    };

    // Optional (?) / required (!) suffix
    let (rest, required, opt_marker) = super::helpers::parse_required_suffix(rest);
    let (rest, _) = ws(rest)?;

    // Traits / a `where` clause may precede the sub-signature.
    let (rest, pre_subsig) = super::helpers::parse_pre_subsig_constraints(rest)?;

    // Sub-signature after variable: $x ($a, $b) or $ ($a, $b)
    if rest.starts_with('(') {
        let (r, _) = parse_char(rest, '(')?;
        let (r, _) = ws(r)?;
        // What follows a `&`-sigiled parameter is also readable as a constraint
        // on the CALLABLE's own signature: NativeCall's documented callback
        // declaration is exactly this whitespace-separated spelling —
        // `sub SetCallback(&callback (Str --> int32)) is native('mylib')`
        // (`Language/nativecall.rakudoc`, "Function arguments") — and the
        // `--> T` it carries is the callback's C return type, which
        // `parse_param_list` discards. So a `&` parameter records BOTH: the
        // ordinary destructuring `sub_signature` (which is what Rakudo parses
        // it as, and what keeps a non-native `sub f(&cb (Int))` behaving as it
        // did) and a `code_signature` carrying the return type, which is what
        // the NativeCall registration reads.
        //
        // The two are NOT interchangeable: only the Signature-literal spelling
        // `&cb:(...)` declares a return *type*, so it alone conflicts with a
        // parameter type constraint (`Int &b:(--> Bool)` is an
        // X::Redeclaration, pinned by S06-signature/closure-parameters.t),
        // while raku accepts `Callable &cb (Int --> Int)`. The presence of
        // `sub_signature` is what distinguishes this spelling from that one —
        // see `validate_callable_param_return_redeclaration`.
        if original_sigil == b'&' {
            let (r, (sig_params, sig_ret)) = super::super::sub::parse_param_list_with_return(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            let (r, _) = ws(r)?;
            let (r, post_required, post_opt_marker) = super::helpers::parse_required_suffix(r);
            let (r, tail) = super::helpers::parse_subsig_tail(r)?;
            let mut p = super::helpers::make_param(format!("&{name}"));
            p.required = required || post_required;
            p.optional_marker = opt_marker || post_opt_marker;
            p.named = named;
            p.slurpy = slurpy;
            p.double_slurpy = double_slurpy;
            p.onearg = onearg;
            p.type_constraint = type_constraint;
            p.sub_signature = Some(sig_params.clone());
            p.code_signature = Some((sig_params, sig_ret));
            p.traits = tail.traits;
            p.trait_args = tail.trait_args;
            p.where_constraint = tail.where_constraint;
            p.default = tail.default;
            super::helpers::merge_pre_subsig_constraints(&mut p, pre_subsig);
            return Ok((r, p));
        }
        let (r, sub_params) = super::super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let (r, _) = ws(r)?;
        // Handle optional (?) / required (!) suffix after sub-signature
        let (r, post_required, post_opt_marker) = super::helpers::parse_required_suffix(r);
        let (r, tail) = super::helpers::parse_subsig_tail(r)?;
        let param_name = if slurpy {
            match slurpy_sigil {
                Some('%') => format!("%{}", name),
                Some('@') => format!("@{}", name),
                _ => name,
            }
        } else {
            match original_sigil {
                b'@' => format!("@{}", name),
                b'%' => format!("%{}", name),
                b'&' => format!("&{}", name),
                _ => name,
            }
        };
        let mut p = super::helpers::make_param(param_name);
        p.required = required || post_required;
        p.optional_marker = opt_marker || post_opt_marker;
        p.named = named;
        p.slurpy = slurpy;
        p.double_slurpy = double_slurpy;
        p.onearg = onearg;
        p.type_constraint = type_constraint;
        p.sub_signature = Some(sub_params);
        p.traits = tail.traits;
        p.trait_args = tail.trait_args;
        p.where_constraint = tail.where_constraint;
        p.default = tail.default;
        super::helpers::merge_pre_subsig_constraints(&mut p, pre_subsig);
        return Ok((r, p));
    }

    // Sub-signature with brackets after variable: @a [$x, $y] or $a [$x, $y]
    if rest.starts_with('[') {
        let (r, _) = parse_char(rest, '[')?;
        let (r, _) = ws(r)?;
        let (r, sub_params) = super::super::sub::parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ']')?;
        let (r, _) = ws(r)?;
        // Handle optional (?) / required (!) suffix after sub-signature
        let (r, post_required, post_opt_marker) = super::helpers::parse_required_suffix(r);
        let (r, tail) = super::helpers::parse_subsig_tail(r)?;
        let param_name = if slurpy {
            match slurpy_sigil {
                Some('%') => format!("%{}", name),
                Some('@') => format!("@{}", name),
                _ => name,
            }
        } else {
            match original_sigil {
                b'@' => format!("@{}", name),
                b'%' => format!("%{}", name),
                b'&' => format!("&{}", name),
                _ => name,
            }
        };
        let mut p = super::helpers::make_param(param_name);
        p.required = required || post_required;
        p.optional_marker = opt_marker || post_opt_marker;
        p.named = named;
        p.slurpy = slurpy;
        p.double_slurpy = double_slurpy;
        p.onearg = onearg;
        p.type_constraint = type_constraint;
        p.sub_signature = Some(sub_params);
        p.traits = tail.traits;
        p.trait_args = tail.trait_args;
        p.where_constraint = tail.where_constraint;
        p.default = tail.default;
        super::helpers::merge_pre_subsig_constraints(&mut p, pre_subsig);
        return Ok((r, p));
    }

    // Default value
    let mut default_src = String::new();
    let (rest, mut default) = if rest.starts_with('=') && !rest.starts_with("==") {
        let after_eq = &rest[1..];
        let (expr_start, _) = ws(after_eq)?;
        let (rest, expr) = super::helpers::parse_param_default_expr(expr_start)?;
        default_src = expr_start[..expr_start.len() - rest.len()]
            .trim()
            .to_string();
        (rest, Some(expr))
    } else {
        (rest, None)
    };

    // X::Parameter::AfterDefault: a trait (`is rw`) or post-constraint
    // (`where Int`) that appears AFTER the default value is illegal.
    if default.is_some() {
        let (after_default, _) = ws(rest)?;
        if let Some(after_is) = super::super::keyword("is", after_default) {
            let (trait_start, _) = ws1(after_is)?;
            let (_, trait_name) = super::super::ident(trait_start)?;
            return Err(super::helpers::after_default_error(
                "trait",
                &format!("is {trait_name}"),
                &default_src,
            ));
        }
        if let Some(after_where) = super::super::keyword("where", after_default) {
            let (constraint_start, _) = ws(after_where)?;
            let (rest_after, _) =
                super::where_constraint::parse_where_constraint_expr(constraint_start)?;
            let constraint_src = constraint_start[..constraint_start.len() - rest_after.len()]
                .trim()
                .to_string();
            return Err(super::helpers::after_default_error(
                "post constraint",
                &format!("where {constraint_src}"),
                &default_src,
            ));
        }
    }

    // `is copy`, `is rw`, `is readonly`, `is raw` traits (may have multiple)
    let (mut rest, _) = ws(rest)?;
    let mut param_traits = Vec::new();
    let mut param_trait_args = Vec::new();
    while let Some(r) = super::super::keyword("is", rest) {
        let (r, _) = ws1(r)?;
        let (r, trait_name) = super::super::ident(r)?;
        let (r, trait_arg) =
            super::super::sub::validate_param_trait(&trait_name, &param_traits, r)?;
        if let Some(trait_arg) = trait_arg {
            param_trait_args.push((trait_name.clone(), trait_arg));
        }
        param_traits.push(trait_name);
        let (r, _) = ws(r)?;
        rest = r;
    }

    // `where` constraint
    let (rest, where_constraint) = if let Some(r) = super::super::keyword("where", rest) {
        let (r, _) = ws(r)?;
        let (r, constraint) = super::where_constraint::parse_where_constraint_expr(r)?;
        (r, Some(Box::new(constraint)))
    } else {
        (rest, None)
    };
    let (rest_ws, _) = ws(rest)?;
    let (rest, late_default) =
        if default.is_none() && rest_ws.starts_with('=') && !rest_ws.starts_with("==") {
            let rest = &rest_ws[1..];
            let (rest, _) = ws(rest)?;
            let (rest, expr) = super::helpers::parse_param_default_expr(rest)?;
            (rest, Some(expr))
        } else {
            (rest_ws, None)
        };
    if late_default.is_some() {
        default = late_default;
    }

    // Prefix the name with the sigil so runtime can distinguish types.
    // For slurpy params, use the slurpy_sigil; for non-slurpy, use original_sigil.
    let param_name = if slurpy {
        match slurpy_sigil {
            Some('%') => format!("%{}", name),
            Some('@') => format!("@{}", name),
            _ => name,
        }
    } else if param_sigil == Some(b'@') {
        format!("@{}", name)
    } else if param_sigil == Some(b'%') {
        format!("%{}", name)
    } else {
        match original_sigil {
            b'@' => format!("@{}", name),
            b'%' => format!("%{}", name),
            b'&' => format!("&{}", name),
            _ => name,
        }
    };
    let mut p = super::helpers::make_param(param_name);
    p.default = default;
    p.required = required;
    p.optional_marker = opt_marker;
    p.named = named;
    p.slurpy = slurpy;
    p.double_slurpy = double_slurpy;
    p.onearg = onearg;
    p.type_constraint = type_constraint;
    p.where_constraint = where_constraint;
    p.traits = param_traits;
    p.trait_args = param_trait_args;
    p.code_signature = code_sig;
    p.shape_constraints = shape_constraints;
    Ok((rest, p))
}

/// A parameter's trait names and the arguments of the traits that take one.
type ParamTraits = (Vec<String>, Vec<(String, crate::ast::Expr)>);

/// The `is <trait>` list after a capture parameter (`|c is raw`, `| is raw`),
/// with the arguments of the traits that take one.
// Cost: O(t), t = traits.
fn capture_traits(input: &str) -> PResult<'_, ParamTraits> {
    let mut traits = Vec::new();
    let mut trait_args = Vec::new();
    let (mut r, _) = ws(input)?;
    while let Some(r2) = super::super::keyword("is", r) {
        let (r2, _) = ws1(r2)?;
        let (r2, trait_name) = super::super::ident(r2)?;
        let (r2, trait_arg) = super::super::sub::validate_param_trait(&trait_name, &traits, r2)?;
        if let Some(trait_arg) = trait_arg {
            trait_args.push((trait_name.clone(), trait_arg));
        }
        traits.push(trait_name);
        let (r2, _) = ws(r2)?;
        r = r2;
    }
    Ok((r, (traits, trait_args)))
}
