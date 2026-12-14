//! The lexeme tokens a slang may override whose match alone matters to the
//! parser ([`super::slang_lexeme_rule`]): the parser asks the slang host where
//! the token ends at the one position the core grammar consults it, and does no
//! more than read that end. With no override registered each asks nothing.

use super::*;

/// Whether the slang registered an override of the lexeme token `rule`.
// Cost: O(r), r = registered hook rules (none without a slang).
fn overrides(rule: &str) -> bool {
    HOOKS.with(|h| h.borrow().rules.iter().any(|r| r.rule == rule))
}

/// How `input` starts a pointy block: whether it is the read-write form and
/// the byte length of the starter. Beyond the built-in `<->` and `->`, a
/// slang's `pointy-block-starter` token (Slang::Lambda's `λ`) runs on the slang
/// host, which answers where its match ends. As in rakudo, only `<->` is the
/// read-write form.
// Cost: O(1) for the built-ins and with no slang token; otherwise O(r), r =
// registered hook rules, plus the host's run where the token's first
// characters admit `input`.
pub(crate) fn pointy_starter(input: &str) -> Result<Option<(bool, usize)>, PError> {
    if input.starts_with("<->") {
        return Ok(Some((true, 3)));
    }
    if input.starts_with("->") {
        return Ok(Some((false, 2)));
    }
    // Every term position asks: with no slang token, answer at once, ahead of
    // the memo table.
    if !overrides("pointy-block-starter") {
        return Ok(None);
    }
    match run_category(&["pointy-block-starter"], input) {
        None => Ok(None),
        Some(Ok((rest, _))) => {
            let len = input.len() - rest.len();
            Ok((len > 0).then(|| (&input[..len] == "<->", len)))
        }
        Some(Err(e)) => Err(e),
    }
}

/// The byte length of the variable name a slang's `sigilless-variable` token
/// matches at the start of `input`, where a declaration's name stands
/// (`my NAME`, `my Int NAME`). `Ok(None)`: no slang overrides the token, or it
/// does not match here. The token runs on the slang host with rakudo's
/// `$*IN-DECL` (`variable`), so a slang that refuses its keywords there
/// (Slang::Nogil's `check-keywords`) does so itself.
// Cost: O(r), r = registered hook rules (none without a slang); plus
// [`run_category`] when the token is overridden.
pub(crate) fn sigilless_variable_len(input: &str) -> Result<Option<usize>, PError> {
    if !overrides("sigilless-variable") {
        return Ok(None);
    }
    match run_category(&["sigilless-variable"], input) {
        None => Ok(None),
        Some(Ok((rest, _))) => Ok((rest.len() < input.len()).then(|| input.len() - rest.len())),
        Some(Err(e)) => Err(e),
    }
}

/// The token rules a bareword term's name is read with: rakudo's
/// `term:sym<identifier>` takes an `<identifier>`, `term:sym<name>` a
/// `<longname>`, whose head is a `<name>`.
static TERM_NAME_RULES: &[&str] = &["identifier", "name"];
/// The token rules a routine declaration's name is read with: rakudo's
/// `<deflongname>` is a `<name>` with its colonpairs. Each list holds both:
/// rakudo's `name` calls `<identifier>`, so a slang overriding only
/// `identifier` lengthens a declaration's name as well (and only a registered
/// override runs on the host).
static DECL_NAME_RULES: &[&str] = &["name", "identifier"];

/// Where a name stands: a bareword term or a routine declaration.
#[derive(Clone, Copy)]
pub(crate) enum NameSite {
    Term,
    Declaration,
}

/// Extend the name the parser read from `start` (it ends where `rest` begins)
/// to where the slang's overriding `identifier` / `name` token ends, if that
/// is past it: Slangify's Piersing fixture lets a name end in `?` / `!`
/// (`sub pass?(|c) { ... }`, called as `pass? 'ok'`). The appended text joins
/// `name`; the rest of the input after it is returned. A token ending at or
/// before the parser's own end leaves the name as it is: the override only
/// lengthens a name at these two productions, never splits one the core
/// grammar reads, which is the rest of the core parser's to do.
// Cost: O(r), r = registered hook rules (none without a slang); plus
// [`run_category`] when either token is overridden.
pub(crate) fn extend_slang_name<'a>(
    site: NameSite,
    start: &'a str,
    name: &mut String,
    rest: &'a str,
) -> Result<&'a str, PError> {
    let rules = match site {
        NameSite::Term => TERM_NAME_RULES,
        NameSite::Declaration => DECL_NAME_RULES,
    };
    if !rules.iter().any(|rule| overrides(rule)) {
        return Ok(rest);
    }
    let read = start.len() - rest.len();
    match run_category(rules, start) {
        Some(Ok((after, _))) => {
            let end = start.len() - after.len();
            if end > read {
                name.push_str(&start[read..end]);
                Ok(after)
            } else {
                Ok(rest)
            }
        }
        None => Ok(rest),
        Some(Err(e)) => Err(e),
    }
}

/// Whether the slang's overriding `methodop` token, run where a method name
/// starts (`name_start`, after the `.` or `!`), takes the parenthesized
/// arguments at `paren` (the `(` after whitespace): Slang::Tuxic's lets
/// `.method (args)` be a call. `false` with no override, which leaves the stock
/// "no space allowed" error; the core parser parses the arguments either way.
// Cost: O(r), r = registered hook rules (none without a slang); plus
// [`run_category`] when the token is overridden.
pub(crate) fn slang_methodop_takes_spaced_args(
    name_start: &str,
    paren: &str,
) -> Result<bool, PError> {
    if !overrides("methodop") {
        return Ok(false);
    }
    let paren_at = name_start.len() - paren.len();
    match run_category(&["methodop"], name_start) {
        Some(Ok((after, _))) => Ok(name_start.len() - after.len() > paren_at),
        None => Ok(false),
        Some(Err(e)) => Err(e),
    }
}

/// Whether the slang's overriding `term:sym<identifier>` token, run where a
/// bareword starts (`ident_start`), takes the parenthesized arguments at
/// `paren` (the `(` after whitespace): Slang::Tuxic's lets `foo (42)` be a call
/// with the arguments `42` rather than a listop over the list `(42)`. `false`
/// with no override, which leaves the stock listop parse, and for `name` the
/// token declines: a control keyword, or a type (its `$*R.is-identifier-type`,
/// which the parser answers here before asking the host).
// Cost: O(r), r = registered hook rules (none without a slang); plus
// [`run_category`] when the token is overridden. Callers ask only at an
// identifier followed by whitespace and `(`, and the per-position memo answers
// a second ask at the same place.
pub(crate) fn slang_identifier_takes_spaced_args(
    ident_start: &str,
    name: &str,
    paren: &str,
) -> Result<bool, PError> {
    if !overrides("term:sym<identifier>")
        || matches!(name, "sub" | "if" | "elsif" | "while" | "until" | "for")
        || crate::known_types::is_known_type_constraint(name)
        || is_user_declared_type(name)
    {
        return Ok(false);
    }
    let paren_at = ident_start.len() - paren.len();
    match run_category(&["term-identifier"], ident_start) {
        Some(Ok((after, _))) => Ok(ident_start.len() - after.len() > paren_at),
        None => Ok(false),
        Some(Err(e)) => Err(e),
    }
}
