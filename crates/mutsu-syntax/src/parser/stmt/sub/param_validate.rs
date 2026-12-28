use super::*;

/// Known valid parameter traits for `is <trait>` in signatures.
/// `encoded` is a NativeCall string-marshalling trait (`Str $s is encoded('utf8')`)
/// that carries a parenthesized argument; see `skip_optional_trait_arg`.
const VALID_PARAM_TRAITS: &[&str] = &[
    "rw", "readonly", "copy", "required", "raw", "encoded", "item", "onearg",
];

/// After a parameter trait name, parse an optional argument such as the
/// `('utf8')` in `is encoded('utf8')` or the `<!>` in `is option<!>`. Balances
/// nested parens and ignores parens inside single/double-quoted string
/// literals. The `(` must follow the trait name directly, as in rakudo's
/// `trait_mod:sym<is>` (`<longname><circumfix>?`): after whitespace it opens a
/// destructuring sub-signature instead (`@a is copy [$h, *@t]`,
/// `$x is copy (:$a)`). Returns the input unchanged (and `None`) when no
/// argument follows.
///
/// The captured `Expr` is what lets a *custom* parameter trait (one only a
/// user/imported `trait_mod:<is>` accepts, see [`is_builtin_param_trait`])
/// carry its argument all the way to dispatch: `check_param_custom_traits`
/// evaluates it and passes the real value instead of a hardcoded `True`
/// (#8560 — Getopt::Long's `multi trait_mod:<is>(Parameter $p, Argument
/// :option($arg)!)` never matches a bare `True`, only the `Argument`/`Str`
/// candidates it declares for a real spec string like `"!"`). A *builtin*
/// trait's own argument (`is encoded('utf8')`) is still just consumed here —
/// native handling reads it from the source text elsewhere, not from this
/// `Expr`.
pub fn skip_optional_trait_arg(input: &str) -> (&str, Option<Expr>) {
    if let Some((rest, arg)) = parse_optional_trait_word_arg(input) {
        return (rest, Some(arg));
    }
    let trimmed = input;
    if !trimmed.starts_with('(') {
        return (input, None);
    }
    let bytes = trimmed.as_bytes();
    let mut depth = 0u32;
    let mut quote: Option<u8> = None;
    let mut i = 0;
    while i < bytes.len() {
        let c = bytes[i];
        match quote {
            Some(q) => {
                if c == b'\\' {
                    i += 1; // skip escaped char
                } else if c == q {
                    quote = None;
                }
            }
            None => match c {
                b'\'' | b'"' => quote = Some(c),
                b'(' => depth += 1,
                b')' => {
                    depth -= 1;
                    if depth == 0 {
                        let inner = trimmed[1..i].trim();
                        let arg = parse_trait_paren_arg(inner);
                        return (&trimmed[i + 1..], arg);
                    }
                }
                _ => {}
            },
        }
        i += 1;
    }
    // Unbalanced: leave the input as-is so the normal parser reports the error.
    (input, None)
}

/// Parse the inside of a parenthesized trait argument (`is trait(a, b)`) as an
/// expression. A single argument is that argument's own `Expr`; two or more
/// become an `Expr::ArrayLiteral`, mirroring how the analogous attribute-trait
/// helper (`parse_trait_call_args` in `has_decl.rs`) itemizes a multi-value
/// call. Returns `None` — rather than a fatal parse error — on anything that
/// does not fully parse as a comma-separated expression list, so a trait
/// argument the expression grammar cannot represent (e.g. raw NativeCall
/// syntax) still just has its argument dropped, as it always has, instead of
/// failing the whole signature.
fn parse_trait_paren_arg(inner: &str) -> Option<Expr> {
    if inner.is_empty() {
        return None;
    }
    let (leftover, first) = crate::parser::expr::expression(inner).ok()?;
    let (leftover, _) = ws(leftover).ok()?;
    if leftover.is_empty() {
        return Some(first);
    }
    let mut items = vec![first];
    let mut rest = leftover;
    while let Some(after_comma) = rest.strip_prefix(',') {
        let (r, _) = ws(after_comma).ok()?;
        if r.is_empty() {
            rest = r;
            break;
        }
        let (r, expr) = crate::parser::expr::expression(r).ok()?;
        let (r, _) = ws(r).ok()?;
        items.push(expr);
        rest = r;
    }
    if rest.is_empty() {
        Some(Expr::ArrayLiteral(items))
    } else {
        None
    }
}

/// A trait argument written as a word quote directly after the trait name —
/// `Bool :$timer is option<!>` (App::Prove6, via Getopt::Long), `is foo«a b»`.
/// Rakudo lowers it to a named argument on `trait_mod:<is>`, so it is parsed
/// into a real `Expr` here rather than merely skipped: a single word becomes
/// a Str literal (`<!>` -> `"!"`, matching how Raku evaluates a lone
/// word-quote), multiple words become an array of Str literals. The opener
/// must follow the name with no intervening whitespace, which keeps `$x is
/// copy where * < 3` out of this path. `<...>` nests, matching the
/// word-quote grammar. Returns `None` when no word quote follows, and also
/// when it is unbalanced so the normal parser reports the error.
fn parse_optional_trait_word_arg(input: &str) -> Option<(&str, Expr)> {
    let (open, close) = if input.starts_with('<') {
        ('<', '>')
    } else if input.starts_with('\u{ab}') {
        ('\u{ab}', '\u{bb}')
    } else {
        return None;
    };
    let mut depth = 0u32;
    for (i, c) in input.char_indices() {
        if c == open {
            depth += 1;
        } else if c == close {
            depth -= 1;
            if depth == 0 {
                let inner = input[open.len_utf8()..i].trim();
                let words: Vec<&str> = inner.split_whitespace().collect();
                let arg = match words.as_slice() {
                    [] => Expr::Literal(crate::ast::Literal::str(String::new())),
                    [one] => Expr::Literal(crate::ast::Literal::str_from(one)),
                    many => Expr::ArrayLiteral(
                        many.iter()
                            .map(|w| Expr::Literal(crate::ast::Literal::str_from(w)))
                            .collect(),
                    ),
                };
                return Some((&input[i + c.len_utf8()..], arg));
            }
        }
    }
    None
}

/// Trait validation for a pointy-block parameter parsed by `parse_for_params`
/// (`for`/`with`/`while` loop variables, and a bare `-> ... { }` in argument
/// position).
///
/// A loop parameter's traits are lowered away at compile time — only `is copy`
/// has an effect — so unlike a signature parameter there is no declaration site
/// that could later dispatch a user `trait_mod:<is>`. The unknown-trait error
/// therefore has to be raised here, at parse time, or not at all. It is raised
/// only when the parser has not seen a `trait_mod:<is>` declaration or import,
/// which is the parse-time approximation of "no candidate could accept it".
pub fn validate_param_trait_pub<'a>(trait_name: &str, input: &'a str) -> PResult<'a, Option<Expr>> {
    if !is_builtin_param_trait(trait_name)
        && !super::super::simple::is_user_declared_sub("trait_mod:<is>")
    {
        return Err(PError::fatal(format!(
            "Can't use unknown trait 'is' -> '{trait_name}' in a parameter declaration"
        )));
    }
    param_trait_argument(input)
}

/// True for a trait the signature machinery understands natively. Anything else
/// is a *custom* parameter trait, legal only when a user `trait_mod:<is>` accepts
/// a `Parameter`; that can only be known at declaration time, so the check lives
/// in the VM (`check_param_custom_traits`), not here.
pub fn is_builtin_param_trait(trait_name: &str) -> bool {
    VALID_PARAM_TRAITS.contains(&trait_name) || crate::ast::will_complain::is_entry(trait_name)
}

/// The optional parenthesized or word-quoted argument of a parameter trait,
/// e.g. `is encoded('utf8')` or `is option<!>`.
///
/// An unknown trait name is NOT a parse error: `multi trait_mod:<is>(Parameter:D
/// $p, :$query!)` makes `is query` legal (Cro::HTTP::Router declares exactly
/// that for `query`/`header`/`cookie`/`auth`). The declaration-time check that
/// some `trait_mod:<is>` actually accepts it runs in the VM.
pub fn param_trait_argument(input: &str) -> PResult<'_, Option<Expr>> {
    let (rest, argument) = skip_optional_trait_arg(input);
    if argument.is_none()
        && let Some(inner) = input.strip_prefix('(')
    {
        refuse_broken_argument(inner)?;
    }
    Ok((rest, argument))
}

/// Refuses a trait's argument that breaks off: `is default(1 +)`, whose `inner`
/// is the text behind the parenthesis.
// Cost: O(n), n = length of the argument.
pub(in crate::parser) fn refuse_broken_argument(inner: &str) -> Result<(), PError> {
    let refused = crate::parser::dangling_prefix::error_at(inner, 0)
        .or_else(|| crate::parser::broken_list::error_in(inner));
    refused.map_or(Ok(()), Err)
}

pub fn static_default_type(expr: &Expr) -> Option<String> {
    if let Expr::Literal(v) = expr {
        return match v.view() {
            crate::ast::LitView::Int(_) => Some("Int".to_string()),
            crate::ast::LitView::Num(_) => Some("Num".to_string()),
            crate::ast::LitView::Rat(_, _) => Some("Rat".to_string()),
            crate::ast::LitView::Bool(_) => Some("Bool".to_string()),
            crate::ast::LitView::Str(_) => Some("Str".to_string()),
            crate::ast::LitView::Package(name) => Some(name.resolve()),
            crate::ast::LitView::Nil => Some("Nil".to_string()),
            _ => None,
        };
    }
    match expr {
        Expr::BareWord(name) if name == "Nil" => Some("Nil".to_string()),
        // ADR-0033: a Whatever-curried default (`$x = * + 1`) compiles to a
        // Callable closure just like a hand-written one.
        Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::WhateverCurry(..) => {
            Some("Callable".to_string())
        }
        _ => None,
    }
}

// ast-walkers: allow -- a constant evaluator of a signed literal
pub fn literal_value_from_expr(expr: &Expr) -> Option<crate::ast::Literal> {
    match expr {
        Expr::Literal(v) => Some(v.clone()),
        Expr::Spelled(spelled) => literal_value_from_expr(&spelled.expr),
        Expr::Unary { op, expr, .. } => {
            let inner = literal_value_from_expr(expr)?;
            match op {
                TokenKind::Plus => Some(inner),
                TokenKind::Minus => inner.negated(),
                _ => None,
            }
        }
        _ => None,
    }
}

/// `X::Parameter::Default::TypeCheck`: a parameter of type `constraint` whose
/// default, of type `default_type`, no call could bind.
// Cost: O(|constraint| + |default|).
fn default_type_error(constraint: &str, default_type: &str, default: &Expr) -> PError {
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let expected = match constraint_base_type(constraint) {
        "UInt" => "Int",
        base => base,
    };
    let got = literal_value_from_expr(default).unwrap_or_else(|| match default_type {
        "Nil" => crate::ast::Literal::NIL,
        name => crate::ast::Literal::package(crate::symbol::Symbol::intern(name)),
    });
    let shown = match got.view() {
        crate::ast::LitView::Package(name) => format!("({})", name.resolve()),
        crate::ast::LitView::Nil => "Nil".to_string(),
        _ => got.to_string_value(),
    };
    let message =
        format!("Default value '{shown}' will never bind to a parameter of type {expected}");
    let mut attrs = ErrAttrs::new();
    attrs.insert("got", ErrAttr::Lit(got));
    attrs.insert(
        "expected",
        ErrAttr::package(crate::symbol::Symbol::intern(expected)),
    );
    attrs.insert("what", ErrAttr::str_from("parameter"));
    attrs.insert("message", ErrAttr::str(message.clone()));
    let ex = CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Parameter::Default::TypeCheck"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(ex))
}

pub fn constraint_base_type(constraint: &str) -> &str {
    let bytes = constraint.as_bytes();
    let mut end = bytes.len();
    let mut i = 0usize;
    while i < bytes.len() {
        let b = bytes[i];
        if b == b'[' || b == b'(' {
            end = i;
            break;
        }
        if b == b':' {
            let prev_is_colon = i > 0 && bytes[i - 1] == b':';
            let next_is_colon = i + 1 < bytes.len() && bytes[i + 1] == b':';
            if !prev_is_colon && !next_is_colon {
                end = i;
                break;
            }
        }
        i += 1;
    }
    &constraint[..end]
}

pub fn default_type_matches_constraint(constraint: &str, default_type: &str) -> Option<bool> {
    let base = constraint_base_type(constraint);
    // Coercion type `Target(From)`: raku performs no compile-time default check
    // for coercion-typed parameters (`IO::Path(Str) $p = 42` compiles fine and
    // only fails at runtime binding), because the default is coerced through the
    // `From` type dynamically. So never raise the compile-time
    // X::Parameter::Default::TypeCheck for a coercion constraint -- defer to the
    // runtime binding check like raku does.
    let after_base = &constraint[base.len()..];
    let after_smiley = after_base
        .strip_prefix(":D")
        .or_else(|| after_base.strip_prefix(":U"))
        .or_else(|| after_base.strip_prefix(":_"))
        .unwrap_or(after_base);
    if after_smiley.starts_with('(') {
        return Some(true);
    }
    if matches!(base, "Any" | "Mu" | "Cool") {
        return Some(true);
    }
    if base == "UInt" {
        // Its `where` is asked when a call binds the default.
        return Some(matches!(default_type, "Int" | "Bool"));
    }
    if base == default_type {
        return Some(true);
    }
    // A package-qualified constraint (`Pat::Repetition`) may be a subset, enum or
    // role declared in that package, which the default can satisfy: leave it to
    // the runtime check at declaration (`validate_static_default_typechecks`),
    // as for any constraint this table does not know.
    if base.contains("::") {
        return None;
    }
    match base {
        // `Bool` enumerates to `Int` (`enum Bool does Int`), so a `Bool` default
        // conforms to an `Int`/`Numeric`/`Real` (and `Cool`/`Any`/`Mu`, handled
        // above) parameter -- e.g. `Int :$wrap = False` is valid (used by zef's
        // CLI). It does NOT conform to `Num` or `Rat`.
        "Int" => Some(default_type == "Bool"),
        "Bool" | "Str" | "List" | "Array" | "Hash" | "Pair" | "Junction" | "Complex"
        | "Signature" | "Capture" => Some(false),
        // A role is asked when a call binds the default.
        "Numeric" | "Real" | "Callable" => Some(true),
        "Num" => Some(matches!(default_type, "Int" | "Num" | "Rat")),
        "Rat" => Some(matches!(default_type, "Int" | "Rat")),
        "Code" | "Block" => Some(default_type == "Callable"),
        _ => None,
    }
}

/// Reconstruct a parameter's display name with its sigil. Array/hash/code
/// parameters already store the sigil in `name` (e.g. `@x`, `%x`); scalar
/// parameters store the bare name (e.g. `x`) and get a `$` prefix.
pub fn param_display_name(name: &str) -> String {
    if name.starts_with(['@', '%', '&']) {
        name.to_string()
    } else {
        format!("${}", name)
    }
}

/// A parameter as it is spelled in a signature-shape compile error
/// (X::Parameter::WrongOrder): `$x`, `@p`, `%h`, `&f`, a sigilless `x`, and
/// an anonymous parameter as its bare sigil (`$`, `@`, `%`), as rakudo
/// renders them (#11373).
// Cost: O(|name|).
pub(in crate::parser) fn param_def_spelling(pd: &ParamDef) -> String {
    // `[$a, $b]` has no name.
    if matches!(
        pd.target,
        crate::ast::ParamTarget::Brackets | crate::ast::ParamTarget::Parens
    ) {
        return String::new();
    }
    if crate::ast::is_anonymous_param_name(&pd.name) {
        return match pd.name.chars().next() {
            Some(sigil @ ('@' | '%' | '&')) => sigil.to_string(),
            _ if pd.name == "__ANON_ARRAY__" => "@".to_string(),
            _ if pd.name == "__ANON_HASH__" => "%".to_string(),
            _ => "$".to_string(),
        };
    }
    if pd.sigilless {
        return pd.name.clone();
    }
    param_display_name(&pd.name)
}

/// What a parameter's place in a signature depends on.
pub(in crate::parser) enum ParamKind {
    Named,
    Variadic,
    Positional { optional: bool },
}

impl ParamKind {
    // Cost: O(1).
    pub(in crate::parser) fn of(pd: &ParamDef) -> Self {
        if pd.named {
            ParamKind::Named
        } else if (pd.slurpy || pd.double_slurpy || pd.onearg)
            // A quantifier its sigil refuses makes no variadic parameter of it.
            && crate::ast::param_display::refused_quantifier(pd).is_none()
        {
            ParamKind::Variadic
        } else {
            ParamKind::Positional {
                optional: pd.optional_marker || pd.default.is_some(),
            }
        }
    }
}

/// The parameters of a signature seen so far: a positional one may not follow
/// a named or a variadic one, nor a required one an optional one.
#[derive(Default)]
pub(in crate::parser) struct ParamOrder {
    /// The last kind no positional parameter may follow.
    closed_by: Option<&'static str>,
    saw_optional: bool,
}

impl ParamOrder {
    /// Take the next parameter, or refuse it with `X::Parameter::WrongOrder`.
    // Cost: O(1).
    pub(in crate::parser) fn place(
        &mut self,
        kind: ParamKind,
        spelling: impl FnOnce() -> String,
    ) -> Result<(), PError> {
        let optional = match kind {
            ParamKind::Named => {
                self.closed_by = Some("named");
                return Ok(());
            }
            ParamKind::Variadic => {
                self.closed_by = Some("variadic");
                return Ok(());
            }
            ParamKind::Positional { optional } => optional,
        };
        let after = match self.closed_by {
            Some(kind) => kind,
            None if self.saw_optional && !optional => "optional",
            None => {
                self.saw_optional |= optional;
                return Ok(());
            }
        };
        let misplaced = if optional {
            "optional positional"
        } else {
            "required"
        };
        let display = spelling();
        let msg = format!("Cannot put {misplaced} parameter {display} after {after} parameters");
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        for (name, value) in [
            ("misplaced", misplaced),
            ("after", after),
            ("parameter", display.as_str()),
            ("message", msg.as_str()),
        ] {
            attrs.insert(
                name,
                crate::ast::compile_error::ErrAttr::str(value.to_string()),
            );
        }
        let ex = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Parameter::WrongOrder"),
            attrs,
        );
        Err(PError::fatal_with_exception(msg, Box::new(ex)))
    }
}

/// `is rw` on a parameter that may be left out binds no container.
// Cost: O(|name|).
pub(in crate::parser) fn refuse_optional_rw(pd: &ParamDef) -> Result<(), PError> {
    // A NAMED parameter is optional unless it carries `!`, so it needs no
    // `?` marker and no default to reach this: `sub g(:$y is rw)` is the
    // same compile-time error as `sub g($y? is rw)`, while `:$y! is rw` is
    // accepted (both measured against raku). A slurpy is never "optional"
    // in this sense -- rakudo accepts `*$a is rw`.
    let is_optional = pd.optional_marker
        || pd.default.is_some()
        || (pd.named && !pd.required && !pd.slurpy && !pd.double_slurpy);
    if pd.traits.iter().any(|t| t == "rw") && is_optional {
        // rakudo raises `X::Trait::Invalid` here with the trait split into
        // `.type` ("is") and `.subtype` ("rw"), plus `.declaring` and the
        // parameter `.name`; its message is composed from exactly those
        // four (`Cannot use '{type} {subtype}' on {declaring} '{name}'.`),
        // which `roast/S06-signature/optional.t` matches on
        // (`:type('is'), :subtype('rw')`). Verified against
        // `raku -e 'sub foo($x? is rw) {}'`.
        // `ParamDef::name` keeps the `@`/`%`/`&` sigil but not a leading
        // `$`, so restore it for the user-facing spelling rakudo uses.
        let anonymous = matches!(pd.target, crate::ast::ParamTarget::Anonymous(_));
        let display_name = if anonymous {
            String::new()
        } else if pd.name.starts_with(['$', '@', '%', '&']) {
            pd.name.clone()
        } else {
            format!("${}", pd.name)
        };
        let declaring = if anonymous {
            "an anonymous optional parameter"
        } else {
            "optional parameter"
        };
        let msg = if anonymous {
            format!("Cannot use 'is rw' on {declaring}.")
        } else {
            format!("Cannot use 'is rw' on {declaring} '{display_name}'.")
        };
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(msg.clone()),
        );
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str(display_name),
        );
        attrs.insert(
            "type",
            crate::ast::compile_error::ErrAttr::str("is".to_string()),
        );
        attrs.insert(
            "subtype",
            crate::ast::compile_error::ErrAttr::str("rw".to_string()),
        );
        attrs.insert(
            "declaring",
            crate::ast::compile_error::ErrAttr::str(declaring.to_string()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Trait::Invalid"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            format!("X::Trait::Invalid: {msg}"),
            Box::new(ex),
        ));
    }
    Ok(())
}

/// Refuses what no signature may hold (`-> $a?, $b`, `-> :$a, $b`,
/// `-> $a, $a`) in the parameters of a pointy block, as for a routine.
/// `signature` is the source from the first parameter on.
// Cost: O(p), p = parameters; for a refusal also O(s), s = the signature.
pub fn validate_pointy_params(params: &[ParamDef], signature: &str) -> Result<(), PError> {
    super::check_duplicate_params(params)
        .map_err(|err| super::signature_place::place_repeated(err, signature))?;
    refuse_optional_rw_parts(params)?;
    validate_signature_params(params, signature)
}

/// [`refuse_optional_rw`] of the parts a pointy block's parameters unpack into
/// (`-> (:$a is rw)`).
// Cost: O(p), p = parameters at every depth.
fn refuse_optional_rw_parts(params: &[ParamDef]) -> Result<(), PError> {
    for part in params.iter().filter_map(|pd| pd.sub_signature.as_deref()) {
        part.iter().try_for_each(refuse_optional_rw)?;
        refuse_optional_rw_parts(part)?;
    }
    Ok(())
}

/// Refuses what no signature may hold. `signature` is the source from the first
/// parameter on, by which the error is placed; empty where it is not at hand.
// Cost: O(p), p = parameters; for a refusal also O(s), s = the signature.
pub fn validate_signature_params(params: &[ParamDef], signature: &str) -> Result<(), PError> {
    let at_start = |err: PError| match signature {
        "" => err,
        signature => err.or_at(signature),
    };
    // The `:` invocant marker may only appear after the *first* parameter
    // (`method m($self: ...)`). On any later parameter (`sub f($x, $y:)`,
    // `method m($x, $y:)`) Raku raises X::Syntax::Signature::InvocantMarker.
    for pd in params.iter().skip(1) {
        if pd.is_invocant {
            let msg = "Can only use : as invocant marker in a signature after the first parameter"
                .to_string();
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(msg.clone()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                crate::symbol::Symbol::intern("X::Syntax::Signature::InvocantMarker"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }
    }
    let mut order = ParamOrder::default();
    for (index, pd) in params.iter().enumerate() {
        // Reject $? twigil parameters (compile-time variables like $?VERSION, $?FILE)
        // but allow $! (error variable / attribute twigil) since $! is a valid param name
        if pd.name.starts_with('?') {
            let msg = format!(
                "X::Parameter::Twigil: In signature parameter $?{}, it is illegal to use the '?' twigil",
                pd.name.strip_prefix('?').unwrap_or(&pd.name)
            );
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(msg.clone()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                crate::symbol::Symbol::intern("X::Parameter::Twigil"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }
        refuse_optional_rw(pd)?;
        // A sub-signature (`+$x [$ is rw = False]`) is checked as a signature
        // of its own.
        if let Some(inner) = &pd.sub_signature {
            validate_signature_params(inner, "")?;
        }
        // X::Parameter::TypedSlurpy: a slurpy *array* (`*@`, `**@`, `+@`) or
        // *hash* (`*%`, `+%`) parameter may not carry an explicit type
        // constraint -- even `Mu`/`Any`. (A slurpy *scalar* `*$x` / `*&f` IS
        // allowed to be typed, so this is gated on the `@`/`%` sigil.) The
        // implicit slurpy type is recorded as `None`, so any `Some` is explicit.
        if (pd.slurpy || pd.double_slurpy || pd.onearg)
            && pd.type_constraint.is_some()
            && (pd.name.starts_with('@') || pd.name.starts_with('%'))
            // `Int +`: without a sigil, the type is allowed.
            && !pd.sigilless
        {
            let kind = if pd.name.starts_with('%') {
                "named"
            } else {
                "positional"
            };
            return Err(typed_slurpy_error(kind, None));
        }
        // X::Parameter::Default: a default value is illegal on a slurpy parameter
        // (`*@a = 2`, `*@ = 2`) or a required parameter (`$x! = 3`, `:$x! = 3`).
        if pd.default.is_some() {
            let is_slurpy = pd.slurpy || pd.double_slurpy || pd.onearg;
            if is_slurpy || pd.required {
                let (how, parameter, message) = if is_slurpy {
                    let anonymous = pd.name.contains("__ANON_") || pd.name == "_capture";
                    let param = if anonymous {
                        String::new()
                    } else {
                        // rakudo names a slurpy without its sigil.
                        let name = param_display_name(&pd.name);
                        name.trim_start_matches(['$', '@', '%', '&']).to_string()
                    };
                    let message = if anonymous {
                        "Cannot put default on anonymous slurpy parameter".to_string()
                    } else {
                        format!("Cannot put default on slurpy parameter {}", param)
                    };
                    ("slurpy", param, message)
                } else {
                    let param = param_display_name(&pd.name);
                    let message = format!("Cannot put default on required parameter {}", param);
                    ("required", param, message)
                };
                let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                attrs.insert(
                    "how",
                    crate::ast::compile_error::ErrAttr::str(how.to_string()),
                );
                attrs.insert(
                    "parameter",
                    crate::ast::compile_error::ErrAttr::str(parameter),
                );
                attrs.insert(
                    "message",
                    crate::ast::compile_error::ErrAttr::str(message.clone()),
                );
                let ex = crate::ast::compile_error::CompileError::make_instance(
                    crate::symbol::Symbol::intern("X::Parameter::Default"),
                    attrs,
                );
                let error = PError::fatal_with_exception(message, Box::new(ex));
                return Err(
                    match super::signature_place::parameter_at(signature, index) {
                        Some(at) => error.or_at(at),
                        None => at_start(error),
                    },
                );
            }
        }
        // The type of an `@`, `%` or `&` parameter speaks of what it holds or
        // returns: a call checks its default.
        if let (Some(constraint), Some(default_expr)) = (&pd.type_constraint, &pd.default)
            && !pd.name.starts_with(['@', '%', '&'])
            && let Some(default_type) = static_default_type(default_expr)
            && default_type_matches_constraint(constraint, &default_type) == Some(false)
        {
            let err = default_type_error(constraint, &default_type, default_expr);
            return Err(
                match super::signature_place::parameter_at(signature, index) {
                    Some(at) => err.or_at(at),
                    None => err,
                },
            );
        }
        order
            .place(ParamKind::of(pd), || param_def_spelling(pd))
            .map_err(at_start)?;
    }
    Ok(())
}

/// The `X::Signature::Placeholder` exception value for a routine whose body
/// uses a placeholder its explicit signature cannot take, for callers outside
/// the parser (the RakuAST conversion raises it while building the tree).
// Cost: O(n), n = size of the body.
pub fn placeholder_signature_exception(
    body: &[Stmt],
    param_defs: &[ParamDef],
) -> Option<crate::ast::compile_error::CompileError> {
    placeholder_overrides_signature_error(body, param_defs)
        .and_then(|error| error.exception)
        .map(|exception| *exception)
}

/// [`placeholder_overrides_signature_error`] for a pointy block. Its `@_` and
/// `%_` can be those of the code around it, which is known once the unit is
/// parsed (`crate::ast::stray_placeholders`).
// Cost: O(n), n = size of the body.
pub fn placeholder_overrides_pointy_error(
    body: &[Stmt],
    param_defs: &[ParamDef],
) -> Option<PError> {
    overriding_placeholder_error(body, param_defs, |ph| matches!(ph, "@_" | "%_"))
}

/// If a routine body uses a placeholder variable (`$^x`, `@_`, `$:named`, ...)
/// that is not captured by a nested signature-capable block, build the fatal
/// `X::Signature::Placeholder` error. The placeholder is reported with its
/// display name and the source line on which it appears.
///
/// `param_defs` is the routine's explicit signature; the implicit slurpy
/// placeholders `@_` / `%_` are legal when they are explicitly declared as
/// parameters (`sub f(%_) { %_<k> }`), so such declared names are skipped.
pub fn placeholder_overrides_signature_error(
    body: &[Stmt],
    param_defs: &[ParamDef],
) -> Option<PError> {
    overriding_placeholder_error(
        body,
        param_defs,
        super::outer_slurpy::outer_declares_implicit_slurpy,
    )
}

// Cost: O(n), n = size of the body.
fn overriding_placeholder_error(
    body: &[Stmt],
    param_defs: &[ParamDef],
    is_outer: impl Fn(&str) -> bool,
) -> Option<PError> {
    // `$^X`, `$^O`, ... (a sigil, a caret, then a single uppercase ASCII letter)
    // are Perl 5 special variables, not Raku placeholders, so they never
    // override a signature (Rakudo reports them as "Unsupported use" instead).
    let is_perl5_caret_special = |ph: &str| {
        let b = ph.as_bytes();
        b.len() == 3
            && matches!(b[0], b'$' | b'@' | b'%' | b'&')
            && b[1] == b'^'
            && b[2].is_ascii_uppercase()
    };
    let declared: std::collections::HashSet<&str> =
        param_defs.iter().map(|p| p.name.as_str()).collect();
    let undeclared = crate::ast::collect_undeclared_placeholders(body);
    let mut line: i64 = 0;
    for stmt in body {
        if let Stmt::SetLine(l, _) = stmt {
            line = *l;
            continue;
        }
        if let Some(ph) = crate::ast::collect_unattached_placeholders(std::slice::from_ref(stmt))
            .into_iter()
            .find(|ph| {
                !declared.contains(ph.as_str())
                    && undeclared.contains(ph)
                    && !is_perl5_caret_special(ph)
                    && !is_outer(ph)
            })
        {
            let message = format!(
                "Placeholder variable '{}' cannot override existing signature",
                ph
            );
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert("placeholder", crate::ast::compile_error::ErrAttr::str(ph));
            attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Signature::Placeholder"),
                attrs,
            );
            // Spell the parse-error message in the `"X::Type: text"` convention
            // as well as attaching the structured exception: an expression-level
            // caller (a pointy block nested in an `anon sub` argument list, say)
            // reaches `parse_program` through `map_err` sites that rebuild the
            // `PError` and drop its `exception`, and the convention is what keeps
            // the class from being downgraded to `X::Syntax::Confused` there.
            return Some(PError::fatal_with_exception(
                format!("X::Signature::Placeholder: {}", message),
                Box::new(ex),
            ));
        }
    }
    None
}

/// `X::Parameter::TypedSlurpy` for a `kind` (`"positional"`, `"named"`)
/// parameter, at `at` when its text is at hand.
// Cost: O(1).
pub(in crate::parser::stmt) fn typed_slurpy_error(kind: &str, at: Option<&str>) -> PError {
    let msg = format!(
        "Slurpy {} parameters with type constraints are not supported",
        kind
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "kind",
        crate::ast::compile_error::ErrAttr::str(kind.to_string()),
    );
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Parameter::TypedSlurpy"),
        attrs,
    );
    match at {
        Some(at) => PError::fatal_with_exception_at(msg, Box::new(ex), at),
        None => PError::fatal_with_exception(msg, Box::new(ex)),
    }
}
