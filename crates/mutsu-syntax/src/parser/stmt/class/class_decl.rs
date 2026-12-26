use super::*;

use crate::ast::routine_trait::{self, ParentKind, RoutineTrait, TraitArgument};
use crate::ast::{Expr, Stmt};
use crate::symbol::Symbol;

use crate::parser::expr::expression;
use crate::parser::helpers::{parse_trait_angle_arg, skip_balanced_parens, ws, ws1};
use crate::parser::parse_result::{PError, PResult, opt_char, take_while1};
use crate::parser::stmt::sub::parse_indirect_decl_name;
use crate::parser::stmt::{keyword, package_body_block, qualified_ident};

/// Parse the `:ver<...>` / `:auth(...)` / `:api(...)` adverbs that follow a type
/// name in its declarator.
///
/// The value is an `Expr`, not a `Value`, because the parenthesised form is a
/// full expression that Raku evaluates at declaration time — `unit class
/// DBDish::SQLite:ver($?DISTRIBUTION.meta<ver>)` is a real declaration in the
/// wild. Storing the source text as a `Str` (which is what this used to do)
/// made `DBDish::SQLite.^ver` answer `Version.new('$?DISTRIBUTION.meta<ver>')`.
/// The angle form stays a literal string, as its Raku semantics require.
pub fn parse_declarator_traits(input: &str) -> PResult<'_, Vec<(String, Expr)>> {
    let mut traits = Vec::new();
    let (mut rest, _) = ws(input)?;
    loop {
        if !rest.starts_with(':') || rest.starts_with("::") {
            break;
        }
        rest = &rest[1..];
        let (r, name) = take_while1(rest, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
        if !matches!(name, "ver" | "auth" | "api") {
            return Err(type_adverb_error(name));
        }
        rest = r;
        let mut value = Expr::Literal(crate::ast::Literal::TRUE);
        if let Some(inner) = rest.strip_prefix('<') {
            if let Some(end) = inner.find('>') {
                value = Expr::Literal(crate::ast::Literal::str(inner[..end].to_string()));
                rest = &inner[end + 1..];
            } else {
                return Err(PError::expected("closing '>' in trait value"));
            }
        } else if rest.starts_with('(') {
            let Some((body, after)) = crate::parser::helpers::parenthesized(rest) else {
                return Err(PError::expected("closing ')' in trait value"));
            };
            let body = body.trim();
            // An empty `()` and anything the expression parser cannot consume
            // whole keep the old literal-text behaviour rather than failing the
            // whole declaration.
            let parsed = match expression(body) {
                Ok((tail, expr)) if tail.trim().is_empty() => expr,
                _ => Expr::Literal(crate::ast::Literal::str(body.to_string())),
            };
            value = Expr::spelled(parsed, || {
                crate::ast::spelled::Spelling::ParenthesizedDeclaratorAdverb
            });
            rest = after;
        }
        traits.push((name.to_string(), value));
        let (r, _) = ws(rest)?;
        rest = r;
    }
    Ok((rest, traits))
}

/// rakudo's refusal of an adverb other than `:ver`, `:auth` and `:api` on the
/// name a type declaration gives (`role A:U { }`).
fn type_adverb_error(adverb: &str) -> PError {
    let msg = format!(
        "Cannot use adverb {adverb} on a type name (only 'ver', 'auth' and 'api' are understood)"
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    attrs.insert(
        "adverb",
        crate::ast::compile_error::ErrAttr::str(adverb.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Type::Adverb"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Returns a slice of the ORIGINAL persistent source buffer, not a copy —
/// deliberately, so that [`parse_bracket_arg_exprs`] can parse it through the
/// pointer-keyed expression memo (`parser::memo::ParseMemo`, keyed by
/// `(input.as_ptr(), input.len())` with no content check) without risking a
/// stale cache hit. A freshly allocated, short-lived `String` copy is freed
/// once its caller's scope ends; a *later* temporary allocation of the same
/// size can land at the exact same address (observed with two sibling `does
/// R[Int] does R[Str]` clauses on one class header, where the second bracket
/// content's memo lookup returned the first's cached `Expr` — a real,
/// reproducible bug, not a hypothetical one). A slice of the persistent
/// source has no such lifetime, so its address is never reused mid-parse.
pub fn parse_optional_bracket_suffix(input: &str) -> PResult<'_, &str> {
    if !input.starts_with('[') {
        return Ok((input, ""));
    }
    let mut depth = 0u32;
    let mut end = None;
    for (i, ch) in input.char_indices() {
        if ch == '[' {
            depth += 1;
        } else if ch == ']' {
            depth = depth.saturating_sub(1);
            if depth == 0 {
                end = Some(i + 1);
                break;
            }
        }
    }
    let end = end.ok_or_else(|| PError::expected("closing ']'"))?;
    Ok((&input[end..], &input[..end]))
}

/// The type smiley after a parent's name: `:_` says nothing, and no class can
/// inherit from a `T:D` or compose one (`class D is Int:D { }`).
// Cost: O(1), or O(|parent| + |child|) for the error.
pub fn parent_smiley<'a>(
    input: &'a str,
    parent: &str,
    child: &str,
    kind: ParentKind,
) -> PResult<'a, ()> {
    let smiley = input.get(..2).unwrap_or_default();
    let ends = !input[smiley.len()..].starts_with(|c: char| c.is_alphanumeric() || c == '_');
    if !ends || ![":D", ":U", ":_"].contains(&smiley) {
        return Ok((input, ()));
    }
    if smiley == ":_" {
        return Ok((&input[2..], ()));
    }
    use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
    let shown = format!("{parent}{smiley}");
    let (class, parent_key, child_key, message) = match kind {
        ParentKind::Does => (
            "X::Composition::NotComposable",
            "target-name",
            "composer",
            format!("{shown} is not composable, so {child} cannot compose it"),
        ),
        _ => (
            "X::Inheritance::Unsupported",
            "parent",
            "child-typename",
            format!("{shown} does not support inheritance, so {child} cannot inherit from it"),
        ),
    };
    let exception = CompileError::make_instance(
        crate::symbol::Symbol::intern(class),
        ErrAttrs::from([
            ("message".to_string(), ErrAttr::str(message.clone())),
            (parent_key.to_string(), ErrAttr::str(shown)),
            (child_key.to_string(), ErrAttr::str(child.to_string())),
        ]),
    );
    Err(PError::fatal_with_exception_at(
        message,
        Box::new(exception),
        input,
    ))
}

/// Record `is NAME` / `is NAME(ARG)` / `is NAME<WORDS>` as the header wrote it.
// Cost: O(1) plus the trait, when a parse keeps spellings.
pub fn note_is(written: &mut Vec<RoutineTrait>, name: &str, argument: Option<TraitArgument>) {
    routine_trait::note(written, || RoutineTrait::Is {
        name: name.to_string(),
        argument,
    });
}

/// Record `is TYPE` / `does ROLE` / `hides TYPE` as the header wrote it, with
/// the bracketed arguments the parser read for `name`.
// Cost: O(p), p = parents with arguments, when a parse keeps spellings.
pub fn note_parent(
    written: &mut Vec<RoutineTrait>,
    kind: ParentKind,
    name: &str,
    parent_args: &[(String, Vec<Expr>)],
) {
    routine_trait::note(written, || RoutineTrait::Parent {
        kind,
        name: name.to_string(),
        args: parent_args
            .iter()
            .find(|(parent, _)| parent == name)
            .map(|(_, args)| args.clone()),
    });
}

/// What follows `is NAME` in a header, read the way it was written: `(EXPR)`
/// is a parenthesised argument, a comma list `(a, b)` its grouped array
/// literal (as a routine's `is native("libc", v1)` reads). A spelling the
/// expression parser cannot read skips its balanced parentheses and is `Err`.
// Cost: O(n), n = length of the argument.
pub fn trait_argument(input: &str) -> (&str, Result<Option<TraitArgument>, ()>) {
    if !input.starts_with('(') {
        return (input, Ok(None));
    }
    let Some((content, after)) = crate::parser::helpers::parenthesized(input) else {
        return (input, Err(()));
    };
    let content = content.trim();
    if content.is_empty() {
        return (
            after,
            Ok(Some(TraitArgument::Parentheses(Expr::ArrayLiteral(
                Vec::new(),
            )))),
        );
    }
    let Ok((rest, expr)) = expression(content) else {
        return (after, Err(()));
    };
    let expr = if rest.trim_start().starts_with(',') {
        match expression(&format!("({content})")) {
            Ok((_, list)) => list,
            Err(_) => return (after, Err(())),
        }
    } else if rest.trim().is_empty() {
        expr
    } else {
        return (after, Err(()));
    };
    (after, Ok(Some(TraitArgument::Parentheses(expr))))
}

/// The argument of `is NAME[ITEMS]` or `is NAME{PAIRS}` at `input`, right after
/// the name: an array or a hash. A brace that opens the declaration's block
/// (`is rw{ ... }`) is not an argument, so a hash counts only when the block or
/// another trait still follows it.
// Cost: O(n), n = length of the argument.
pub fn circumfix_argument(input: &str) -> Option<(&str, Expr)> {
    if input.starts_with('[') {
        let (rest, suffix) = parse_optional_bracket_suffix(input).ok()?;
        let items = parse_bracket_arg_exprs(suffix)?;
        return Some((rest, Expr::BracketArray(items, false)));
    }
    let (rest, pairs) = hash_argument(input)?;
    let (next, _) = ws(rest).ok()?;
    let more = next.starts_with('{')
        || ["is", "does", "hides", "returns", "of", "handles", "will"]
            .iter()
            .any(|word| keyword(word, next).is_some());
    more.then_some((rest, pairs))
}

/// The hash `{PAIRS}` at `input`.
// Cost: O(n), n = length of the hash.
fn hash_argument(input: &str) -> Option<(&str, Expr)> {
    if !input.starts_with('{') {
        return None;
    }
    match crate::parser::primary::misc::block_or_hash_expr(input) {
        Ok((rest, pairs @ Expr::Hash(..))) => Some((rest, pairs)),
        _ => None,
    }
}

/// Record a custom `is` trait in both its source and executable forms.
/// A built-in `is` trait of a package declaration (`is rw`, `is export`,
/// `is repr(...)`, ...): never a parent. Any other `is NAME` without an
/// argument may name a parent, which registration resolves or hands to a
/// user `trait_mod:<is>` (`validate_class_parents`). Shared by the class and
/// the grammar declarators, so `grammar G is _Parent` keeps its parent as
/// `class C is _Parent` does (#21410).
// Cost: O(1).
pub(super) fn is_builtin_is_trait(name: &str) -> bool {
    matches!(
        name,
        "rw" | "hidden"
            | "export"
            | "DEPRECATED"
            | "default"
            | "nodal"
            | "raw"
            | "required"
            | "built"
            | "cached"
            | "repr"
            | "open"
    )
}

pub(super) fn parse_custom_is_trait<'a>(
    input: &'a str,
    name: &str,
    written: &mut Vec<RoutineTrait>,
    custom_traits: &mut Vec<(String, Option<Expr>)>,
) -> PResult<'a, ()> {
    if input.starts_with('{')
        && let Some((rest, pairs)) = circumfix_argument(input)
    {
        note_is(
            written,
            name,
            Some(TraitArgument::Parentheses(pairs.clone())),
        );
        custom_traits.push((name.to_string(), Some(pairs)));
        return Ok((rest, ()));
    }
    if input.starts_with('<') {
        let (rest, words) = parse_trait_angle_arg(input)?;
        let value = crate::parser::helpers::trait_angle_arg_expr(&words);
        note_is(written, name, Some(TraitArgument::Words(words)));
        custom_traits.push((name.to_string(), Some(value)));
        return Ok((rest, ()));
    }
    let (rest, argument) = trait_argument(input);
    let value = match argument {
        Ok(argument) => {
            // `is name()` passes the trait no argument.
            let value = match &argument {
                Some(TraitArgument::Parentheses(Expr::ArrayLiteral(items))) if items.is_empty() => {
                    None
                }
                Some(TraitArgument::Parentheses(expr)) => Some(expr.clone()),
                _ => None,
            };
            note_is(written, name, argument);
            value
        }
        Err(()) => {
            routine_trait::note(written, || {
                RoutineTrait::Unsupported(format!("is {name}(...)"))
            });
            None
        }
    };
    custom_traits.push((name.to_string(), value));
    Ok((rest, ()))
}

/// Attempt to parse the inside of an `is`/`does`/`hides` bracket suffix
/// (`[Int, "a,b", { $_ * 2 }]`, as returned by [`parse_optional_bracket_suffix`])
/// as a real, comma-separated expression list (ADR-0019 D4-1). Returns
/// `None` when there is no bracket suffix at all, or when the content fails
/// to parse cleanly as a complete expression list (leftover input after the
/// last expression) — the raw concatenated string built by every caller
/// remains the sole authoritative source for the parent name/registry key
/// either way; this capture is purely additive with no consumer yet.
pub fn parse_bracket_arg_exprs(bracket_suffix: &str) -> Option<Vec<Expr>> {
    let inner = bracket_suffix.strip_prefix('[')?.strip_suffix(']')?;
    let inner = inner.trim();
    if inner.is_empty() {
        return Some(Vec::new());
    }
    let mut exprs = Vec::new();
    let mut rest = inner;
    loop {
        let (r, e) = expression(rest).ok()?;
        exprs.push(e);
        let (r, _) = ws(r).ok()?;
        if r.is_empty() {
            return Some(exprs);
        }
        let r = r.strip_prefix(',')?;
        let (r, _) = ws(r).ok()?;
        if r.is_empty() {
            return Some(exprs);
        }
        rest = r;
    }
}

/// Extract the tag names from an `is export(...)` argument list, e.g.
/// `":ALL, :FOO"` -> `["ALL", "FOO"]`. Each colonpair `:NAME` contributes its
/// name; bare words are also accepted (`export(FOO)`).
fn extract_export_tag_names(inner: &str) -> Vec<String> {
    let mut tags = Vec::new();
    for part in inner.split(',') {
        let t = part.trim().trim_start_matches(':').trim();
        // Take the leading identifier (drop any `<...>`/value tail).
        let name: String = t
            .chars()
            .take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '-')
            .collect();
        if !name.is_empty() {
            tags.push(name);
        }
    }
    tags
}

/// Record the tags of one `is export` trait whose argument list (if any)
/// starts at `after_export`: each `:TAG` of `is export(:TAG, ...)`, or
/// `DEFAULT` for a bare `is export`. Shared by class and role declarations.
pub fn push_export_tags(after_export: &str, export_tags: &mut Vec<String>) -> Result<(), PError> {
    reject_export_value(after_export)?;
    if let Some(inner) = after_export.strip_prefix('(') {
        let end = inner.find(')').unwrap_or(inner.len());
        for tag in extract_export_tag_names(&inner[..end]) {
            if !export_tags.contains(&tag) {
                export_tags.push(tag);
            }
        }
    }
    if export_tags.is_empty() {
        export_tags.push("DEFAULT".to_string());
    }
    Ok(())
}

/// Refuse a number or a string as the argument of `is export`, which takes
/// tags. `input` follows the word `export`.
// Cost: O(n), n = length of the argument when it opens like a literal.
pub fn reject_export_value(input: &str) -> Result<(), PError> {
    let Some(inner) = input.strip_prefix('(') else {
        return Ok(());
    };
    if !inner.starts_with(|c: char| c.is_ascii_digit() || matches!(c, '"' | '\'')) {
        return Ok(());
    }
    if let Ok((rest, Expr::Literal(literal))) = expression(inner)
        && rest.starts_with(')')
    {
        let (text, kind) = match literal.view() {
            crate::ast::LitView::Str(text) => (text.to_string(), "Str"),
            crate::ast::LitView::Int(n) => (n.to_string(), "Int"),
            _ => return Ok(()),
        };
        return Err(PError::fatal_at(
            format!(
                "Invalid value '{text}' of type '{kind}' in trait 'is export'. Use a Pair or a list of Pairs, with keys as tag names."
            ),
            input,
        ));
    }
    Ok(())
}

/// A `.` on the SAME LINE as a type declaration's closing brace is a **postfix
/// on the type object** — `class It { ... }.new` builds an instance — not a new
/// `$_.method` statement. Raku agrees even across a space: it parses
/// `class C { } .say` as `(class C { }).say`, and only a newline before the `.`
/// starts a fresh statement.
///
/// The statement parser cannot express that, so it declines here and lets the
/// expression-statement path (`anon_class_expr` & friends, which accept a named
/// class too) parse the declaration and its postfix as one expression. Before
/// this, the declaration was taken as a statement and the orphaned `.new`
/// became `$_.new` — which "worked" only because registering a type wrote the
/// type object into `$_`, and that write is what clobbered the enclosing topic.
pub fn reject_trailing_postfix(rest: &str) -> Result<(), PError> {
    let after_hspace = rest.trim_start_matches([' ', '\t']);
    if after_hspace.starts_with('.') && !after_hspace.starts_with("..") {
        return Err(PError::expected(
            "type declaration not followed by a postfix",
        ));
    }
    Ok(())
}

/// Tag a declaration written with the built-in declarator `keyword` with the
/// HOW marker when a `use`d module's `EXPORTHOW::SUPERSEDE` replaced it.
pub fn apply_supersede(stmt: &mut Stmt, keyword: &str) {
    let Some(declarator) = super::super::simple::superseded_declarator(keyword) else {
        return;
    };
    if let Some(Stmt::ClassDecl { marks, .. } | Stmt::RoleDecl { marks, .. }) =
        crate::ast::package_header::declaration_mut(stmt)
    {
        marks.declarator = Some(declarator);
    }
}

/// Parse `class` declaration.
pub fn class_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("class", input).ok_or_else(|| PError::expected("class declaration"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, mut stmt) = class_decl_body(rest, false)?;
    reject_trailing_postfix(rest)?;
    apply_supersede(&mut stmt, "class");
    Ok((rest, stmt))
}

/// Parse `native` declaration: a package declarator peer to `class`/`role`,
/// used by rakudo's `NativeCall::Types` to define native scalar types
/// (`native long is Int is ctype<long> is repr<P6int> { }`). Parses exactly
/// like `class`; the resulting ClassDecl has `is_native` set.
pub fn native_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("native", input).ok_or_else(|| PError::expected("native declaration"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, mut stmt) = class_decl_body(rest, false)?;
    if let Stmt::ClassDecl { is_native, .. } = &mut stmt {
        *is_native = true;
    }
    reject_trailing_postfix(rest)?;
    Ok((rest, stmt))
}

/// Parse a declarator registered through a `use`d module's EXPORTHOW::DECLARE
/// block (`my package EXPORTHOW { package DECLARE { constant kw = SomeHOW } }`):
/// `kw Name { ... }` parses exactly like `class`, and the resulting ClassDecl
/// carries a `__mutsu_declare_how` marker trait naming the keyword, so
/// registration can attach the declarator's HOW to the class.
pub fn declare_decl(input: &str) -> PResult<'_, Stmt> {
    for kw in super::super::simple::declare_keyword_names() {
        let Some(rest) = keyword(&kw, input) else {
            continue;
        };
        // A slang declarator whose `$*PKGDECL` is `role` declares a role, not
        // a class (ADR-0091): `test-bundle Foo { ... }` is `role Foo { ... }`
        // with Test::Async's BundleHOW attached. It shares `role`'s whole
        // syntax (type parameters, `does`, `hides`), so it re-parses from the
        // keyword rather than from `rest`.
        if super::super::simple::declare_keyword_is_role(&kw) {
            return super::role_decl::role_decl_with_keyword(input, &kw);
        }
        let (rest, _) = ws1(rest)?;
        let (rest, mut stmt) = class_decl_body(rest, false)?;
        if let Some(Stmt::ClassDecl { marks, .. }) =
            crate::ast::package_header::declaration_mut(&mut stmt)
        {
            marks.declarator = Some(kw);
        }
        return Ok((rest, stmt));
    }
    Err(PError::expected("declare declaration"))
}

/// [`declare_decl`] as a term, which also accepts the anonymous spellings
/// (`model :: is table<t> { }`, `model { }`) and a `my`/`our` prefix
/// (`given my model { }`).
pub fn declare_term_decl(input: &str) -> PResult<'_, Stmt> {
    let (body_input, is_lexical) = match keyword("my", input).or_else(|| keyword("our", input)) {
        Some(r) => (ws1(r)?.0, keyword("my", input).is_some()),
        None => (input, false),
    };
    for kw in super::super::simple::declare_keyword_names() {
        if super::super::simple::declare_keyword_is_role(&kw) {
            continue;
        }
        let Some(rest) = keyword(&kw, body_input) else {
            continue;
        };
        let (rest, _) = ws(rest)?;
        let anonymous = rest.starts_with('{')
            || (rest.starts_with("::")
                && !rest[2..].starts_with(|c: char| c.is_alphabetic() || c == '_' || c == '('))
            || keyword("is", rest).is_some()
            || keyword("does", rest).is_some();
        if !anonymous {
            continue;
        }
        let colons = rest.starts_with("::");
        let (rest, mut stmt) = class_decl_body_opt(rest, is_lexical, true)?;
        if let Some(Stmt::ClassDecl { marks, .. }) =
            crate::ast::package_header::declaration_mut(&mut stmt)
        {
            marks.declarator = Some(kw);
            marks.colons = colons;
        }
        return Ok((rest, stmt));
    }
    declare_decl(input)
}

/// Parse `augment class ClassName { ... }` declaration (monkey-patching).
/// Also handles `augment role RoleName { ... }` (always illegal — roles are
/// closed) and the anonymous form `augment class { ... }` (X::Anon::Augment).
pub fn augment_class_decl(input: &str) -> PResult<'_, Stmt> {
    let rest =
        keyword("augment", input).ok_or_else(|| PError::expected("augment class declaration"))?;
    let (rest, _) = ws1(rest)?;
    // A grammar is a class: `augment grammar G { token t { ... } }` adds its
    // tokens the way `augment class` adds methods.
    let (rest, package_kind) = if let Some(r) = keyword("class", rest) {
        (r, "class")
    } else if let Some(r) = keyword("grammar", rest) {
        (r, "grammar")
    } else if let Some(r) = keyword("role", rest) {
        (r, "role")
    } else {
        return Err(PError::expected(
            "'class', 'grammar' or 'role' after 'augment'",
        ));
    };
    let is_role = package_kind == "role";
    let (rest, _) = ws1(rest)?;
    // Anonymous augment (`augment class { }` / `augment role { }`) — no name
    // follows the package kind. Raku rejects this with X::Anon::Augment.
    if rest.starts_with('{') {
        let msg = format!("Cannot augment anonymous {}", package_kind);
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(msg.clone()),
        );
        attrs.insert(
            "package-kind",
            crate::ast::compile_error::ErrAttr::str(package_kind.to_string()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Anon::Augment"),
            attrs,
        );
        return Err(PError::fatal_with_exception(msg, Box::new(ex)));
    }
    let (rest, name) = qualified_ident(rest)?;
    // Check for type adverbs (:D, :U, :auth, :ver, :api) which are not allowed on augment
    if rest.starts_with(':') && !rest.starts_with("::") {
        let adverb_rest = &rest[1..];
        // Check for known type adverbs
        let is_adverb = adverb_rest.starts_with('D')
            || adverb_rest.starts_with('U')
            || adverb_rest.starts_with("auth")
            || adverb_rest.starts_with("ver")
            || adverb_rest.starts_with("api");
        if is_adverb {
            let msg = "Cannot put adverbs on a typename when augmenting".to_string();
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(msg.clone()),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::Syntax::Augment::Adverb"),
                attrs,
            );
            return Err(PError::fatal_with_exception(msg, Box::new(ex)));
        }
    }
    let (rest, _) = ws(rest)?;
    // Parent/role clauses on the augment itself: `augment class Str does Rotate { }`
    // (and `is Parent`, which is accepted and ignored — you cannot change a
    // builtin's parents by augmenting). Only `does Role` is captured, since its
    // methods must be mixed into the augmented type.
    let mut does_roles = Vec::new();
    let mut rest = rest;
    loop {
        if let Some(r2) = keyword("does", rest) {
            let (r2, _) = ws1(r2)?;
            let (r2, role_name) = qualified_ident(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
            does_roles.push(Symbol::intern(&format!("{}{}", role_name, bracket_suffix)));
            let (r2, _) = ws(r2)?;
            rest = r2;
            continue;
        }
        if let Some(r2) = keyword("is", rest) {
            let (r2, _) = ws1(r2)?;
            let (r2, _parent) = qualified_ident(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, _) = parse_optional_bracket_suffix(r2)?;
            let (r2, _) = ws(r2)?;
            rest = r2;
            continue;
        }
        break;
    }
    let (rest, body) = package_body_block(rest)?;
    // An `is export` operator method added by the augment is importable like
    // one in the original declaration (`import Name` teaches the parser it).
    let exported_ops = super::export_scan::extract_exported_subs(&body);
    super::super::simple::register_inline_module_exports(&name, exported_ops);
    Ok((
        rest,
        Stmt::AugmentClass {
            name: Symbol::intern(&name),
            body,
            does_roles,
            is_role,
        },
    ))
}

/// Parse `anon class Name { ... }` declaration.
/// The class is created but not installed in the lexical scope: it is the
/// expression form's declaration (`mark_anon_package_decl`) as a statement.
pub fn anon_class_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("anon", input).ok_or_else(|| PError::expected("anon class declaration"))?;
    let (rest, _) = ws1(rest)?;
    let rest = keyword("class", rest).ok_or_else(|| PError::expected("class after anon"))?;
    let (rest, _) = ws1(rest)?;
    // Parse the class name
    let (rest, user_name) = qualified_ident(rest)?;
    // TODO: keep the `:ver<>`/`:auth<>` adverbs of an anon class's name
    // (`anon class N:ver<1> { }`, #22962); they are read and dropped, so its
    // `.^ver` is not set.
    let (rest, _) = parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;
    // Parse parent classes
    let mut parents = Vec::new();
    let mut anon_repr: Option<String> = None;
    let mut r = rest;
    while let Some(r2) = keyword("is", r) {
        let (r2, _) = ws1(r2)?;
        let (r2, parent) = qualified_ident(r2)?;
        if parent == "repr" {
            if r2.starts_with('<') {
                let (r3, repr_val) = parse_trait_angle_arg(r2)?;
                anon_repr = Some(repr_val);
                let (r3, _) = ws(r3)?;
                r = r3;
                continue;
            }
            if let Some(inner) = r2.strip_prefix('(') {
                let end = inner.find(')').unwrap_or(inner.len());
                let repr_val = inner[..end].trim().trim_matches('\'').trim_matches('"');
                anon_repr = Some(repr_val.to_string());
            }
            let r2 = skip_balanced_parens(r2);
            let (r2, _) = ws(r2)?;
            r = r2;
            continue;
        }
        parents.push(parent);
        let (r2, _) = ws(r2)?;
        r = r2;
    }
    let (rest, mut body) = package_body_block(r)?;
    // `anon class D { }.new`: the class is the first term of an expression.
    if !crate::parser::stmt::statement_boundary::has_statement_separator(rest) {
        return Err(PError::expected("statement (anon class is an operand)"));
    }
    crate::rakuast::nested_methods::hoist(&mut body);
    let source = super::BodySource {
        start: r,
        rest,
        name: crate::ast::SrcSpan::NONE,
    };
    super::reject_duplicate_methods(&user_name, &body, false, &source)?;
    super::reject_duplicate_attributes(&user_name, &body)?;
    super::reject_compound_type_defaults(&user_name, &body)?;
    reject_no_self_in_subs(&body)?;
    reject_no_self_in_attr_where(&body)?;
    reject_no_twigil_attr_at_body_level(&body)?;
    let class_decl = Stmt::ClassDecl {
        spans: Default::default(),
        name: Symbol::intern(&user_name),
        name_expr: None,
        parents,
        class_is_rw: false,
        is_hidden: false,
        is_lexical: false,
        hidden_parents: Vec::new(),
        does_parents: Vec::new(),
        repr: anon_repr,
        body,
        language_version: super::super::simple::current_language_version(),
        custom_traits: Vec::new(),
        is_unit: false,
        is_native: false,
        export_tags: None,
        marks: Default::default(),
        implicit_grammar_parent: false,
        is_grammar: false,
        decl_id: crate::ast::next_class_decl_id(),
        parent_args: Vec::new(),
        body_parents: Vec::new(),
    };
    // The same declaration `anon class Name { }` is as an expression: the
    // name gets a site suffix, so nothing can look the class up by it.
    let mut class_decl = class_decl;
    crate::parser::mark_anon_package_stmt(&mut class_decl);
    Ok((rest, Stmt::Expr(Expr::DoStmt(Box::new(class_decl)))))
}

/// Parse the body of a class declaration (after `class` keyword and whitespace).
/// The name in `is repr('CUnion')` or `is repr<CUnion>`, `input` following the
/// trait's name.
// Cost: O(n), n = length of the argument.
pub(super) fn repr_name(input: &str) -> PResult<'_, Option<String>> {
    if input.starts_with('<') {
        let (rest, name) = parse_trait_angle_arg(input)?;
        return Ok((ws(rest)?.0, Some(name)));
    }
    let name = input.strip_prefix('(').map(|inner| {
        let end = inner.find(')').unwrap_or(inner.len());
        let name = inner[..end].trim().trim_matches('\'').trim_matches('"');
        name.to_string()
    });
    Ok((ws(skip_balanced_parens(input))?.0, name))
}

/// What follows `is DEPRECATED` and the replacement it may name (`("new")`,
/// `<new>`).
// Cost: O(n), n = length of the argument.
pub(super) fn skip_deprecation(input: &str) -> Result<&str, PError> {
    let rest = match input.starts_with('<') {
        true => parse_trait_angle_arg(input)?.0,
        false => skip_balanced_parens(input),
    };
    Ok(ws(rest)?.0)
}

/// What follows the value of a built-in trait (`is rw(1)`, `is hidden(1)`),
/// which says nothing the trait does not.
// Cost: O(n), n = length of the value.
pub(super) fn skip_trait_value(input: &str) -> Result<&str, PError> {
    let rest = if input.starts_with('(') {
        crate::parser::primary::container::paren_expr(input)?.0
    } else {
        input
    };
    Ok(ws(rest)?.0)
}

pub fn class_decl_body(input: &str, is_lexical: bool) -> PResult<'_, Stmt> {
    class_decl_body_opt(input, is_lexical, false)
}

/// [`class_decl_body`], optionally for the anonymous spelling (`kw :: is T { }`
/// / `kw { }`): the declaration gets a fresh internal name, as `class { }`
/// does in expression position.
/// `N::` / `A::B::` before something that continues no name: the name
/// without its trailing `::`, and the input after it.
// Cost: O(k), k = length of the name.
fn trailing_colons_name(input: &str) -> Option<(&str, String)> {
    let end = input
        .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':')))
        .unwrap_or(input.len());
    let head = input[..end].strip_suffix("::")?;
    let after = &input[end..];
    if head.is_empty() || head.ends_with(':') || after.starts_with(['(', '<', '$']) {
        return None;
    }
    let (left, name) = qualified_ident(head).ok()?;
    left.is_empty().then_some((after, name))
}

pub fn class_decl_body_opt(input: &str, is_lexical: bool, anonymous: bool) -> PResult<'_, Stmt> {
    let mut leading_colons = false;
    let mut trailing_colons = false;
    let (rest, name, name_expr) = if anonymous {
        let after = input.strip_prefix("::").unwrap_or(input);
        let (after, _) = ws(after)?;
        (after, crate::parser::primary::next_anon_class_name(), None)
    } else if let Some(after_colons) = input.strip_prefix("::") {
        // Check if this is `::Ident` (forward stub) or `::(expr)` (indirect name)
        if after_colons.starts_with('(') {
            let (rest, (name, expr)) = parse_indirect_decl_name(input)?;
            (rest, name, Some(expr))
        } else {
            // `class ::F { ... }` — forward declaration stub, name is just the identifier
            let (rest, name) = qualified_ident(after_colons)?;
            leading_colons = true;
            (rest, name, None)
        }
    } else {
        // `class N:: { }`: a trailing `::` is the name's empty last part.
        let (rest, name) = match trailing_colons_name(input) {
            Some(parsed) => {
                trailing_colons = true;
                parsed
            }
            None => qualified_ident(input)?,
        };
        (rest, name, None)
    };
    let name_span = if anonymous {
        input
            .strip_prefix("::")
            .map(|rest| crate::parser::primary::source_span(input, rest))
            .unwrap_or(crate::ast::SrcSpan::NONE)
    } else {
        crate::parser::primary::source_span(input.strip_prefix("::").unwrap_or(input), rest)
    };
    check_pseudo_package_in_decl(&name)?;
    let (rest, traits) = parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;

    // Parent clauses in any order: `is Parent`, `does Role[...]`, `hides Parent`.
    let mut is_hidden = false;
    let mut class_is_rw = false;
    let mut hidden_parents = Vec::new();
    let mut parents = Vec::new();
    let mut does_parents = Vec::new();
    let mut parent_args: Vec<(String, Vec<Expr>)> = Vec::new();
    let mut is_repr: Option<String> = None;
    let mut custom_traits: Vec<(String, Option<Expr>)> = Vec::new();
    // The header traits as written, for a parse that keeps spellings.
    let mut written: Vec<RoutineTrait> = Vec::new();
    let mut is_export = false;
    let mut export_tags: Vec<String> = Vec::new();
    let mut r = rest;
    loop {
        // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
        if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
            return Err(e);
        }
        if let Some(r2) = keyword("is", r) {
            let (r2, _) = ws1(r2)?;
            // Handle `is ::Foo` (indirect name lookup) — treat the
            // `::Ident` as a parent name so that validation later
            // produces X::Inheritance::UnknownParent.
            let (r2, parent) = if let Some(stripped) = r2.strip_prefix("::") {
                let (r3, ident_part) = qualified_ident(stripped)?;
                (r3, format!("::{}", ident_part))
            } else {
                qualified_ident(r2)?
            };
            if parent == "hidden" {
                is_hidden = true;
                note_is(&mut written, &parent, None);
            } else if parent == "unsigned" {
                // `is unsigned`, like `is ctype<...>`, is a NativeHOW trait,
                // not a parent (`native ulong is Int is unsigned { }`).
                note_is(&mut written, &parent, None);
                custom_traits.push((parent.clone(), None));
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            } else if parent == "rw" {
                if std::mem::replace(&mut class_is_rw, true) {
                    crate::parser::stmt::decl::warn_duplicate_trait("rw", input);
                }
                note_is(&mut written, &parent, None);
            } else if parent == "repr" {
                let (r2, name) = repr_name(r2)?;
                is_repr = name.or(is_repr);
                r = r2;
                continue;
            } else if parent == "DEPRECATED" {
                r = skip_deprecation(r2)?;
                continue;
            } else if parent == "export" {
                // `class Foo is export` / `is export(:TAG, :TAG2)` — mark the
                // class as importable. A bare `is export` uses the DEFAULT tag
                // (also imported under `:ALL`); tagged forms capture each `:TAG`.
                is_export = true;
                push_export_tags(r2, &mut export_tags)?;
                let r2 = skip_balanced_parens(r2);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            } else if parent.starts_with(|c: char| c.is_ascii_uppercase())
                || parent.starts_with("::")
            {
                let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                let (r2, ()) = parent_smiley(r2, &parent, &name, ParentKind::Is)?;
                let full_name = format!("{}{}", parent, bracket_suffix);
                if let Some(exprs) = parse_bracket_arg_exprs(bracket_suffix) {
                    parent_args.push((full_name.clone(), exprs));
                }
                note_parent(&mut written, ParentKind::Is, &full_name, &parent_args);
                parents.push(full_name);
                r = r2;
                let (r2, _) = ws(r)?;
                r = r2;
                continue;
            }
            // Unrecognized `is` trait with lowercase name — check for custom
            // trait_mod:<is> dispatch with optional parenthesized argument, or
            // treat as a potential parent class.
            if !is_builtin_is_trait(&parent) {
                if r2.starts_with(['<', '('])
                    || (r2.starts_with('{') && circumfix_argument(r2).is_some())
                {
                    let (r3, ()) =
                        parse_custom_is_trait(r2, &parent, &mut written, &mut custom_traits)?;
                    let (r3, _) = ws(r3)?;
                    r = r3;
                    continue;
                }
                let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                let full_name = format!("{}{}", parent, bracket_suffix);
                if let Some(exprs) = parse_bracket_arg_exprs(bracket_suffix) {
                    parent_args.push((full_name.clone(), exprs));
                }
                if bracket_suffix.is_empty() {
                    note_is(&mut written, &parent, None);
                } else {
                    note_parent(&mut written, ParentKind::Is, &full_name, &parent_args);
                }
                parents.push(full_name);
                r = r2;
                let (r2, _) = ws(r)?;
                r = r2;
                continue;
            }
            r = skip_trait_value(r2)?;
            continue;
        }
        if let Some(r2) = super::super::will_complain::header_clause(
            r,
            "a class",
            &mut written,
            Some(&mut custom_traits),
        )? {
            r = r2;
            continue;
        }
        if let Some(r2) = keyword("does", r) {
            let (r2, _) = ws1(r2)?;
            let (r2, role_name) = qualified_ident(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
            let (r2, ()) = parent_smiley(r2, &role_name, &name, ParentKind::Does)?;
            let full_name = format!("{}{}", role_name, bracket_suffix);
            if let Some(exprs) = parse_bracket_arg_exprs(bracket_suffix) {
                parent_args.push((full_name.clone(), exprs));
            }
            note_parent(&mut written, ParentKind::Does, &full_name, &parent_args);
            parents.push(full_name.clone());
            does_parents.push(full_name);
            let (r2, _) = ws(r2)?;
            r = r2;
            continue;
        }
        if let Some(r2) = keyword("hides", r) {
            let (r2, _) = ws1(r2)?;
            let (r2, parent) = qualified_ident(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
            let hidden_parent = format!("{}{}", parent, bracket_suffix);
            if let Some(exprs) = parse_bracket_arg_exprs(bracket_suffix) {
                parent_args.push((hidden_parent.clone(), exprs));
            }
            note_parent(
                &mut written,
                ParentKind::Hides,
                &hidden_parent,
                &parent_args,
            );
            parents.push(hidden_parent.clone());
            hidden_parents.push(hidden_parent);
            let (r2, _) = ws(r2)?;
            r = r2;
            continue;
        }
        break;
    }

    super::package_syntax::require_definition(input, r, "class")?;
    super::package_syntax::require_block(r, "class")?;

    // A type can refer to itself from its own methods. Register its name before
    // parsing the body so `when Name { ... }` is recognized as a type matcher
    // instead of a bareword call that gobbles the block.
    super::super::simple::register_user_type(&name);
    let (rest, mut body) = {
        let _pkg = super::super::simple::push_package_path(&name);
        package_body_block(r)?
    };
    let spans = crate::parser::stmt::sub::package_spans(name_span, r, rest, &body);
    crate::rakuast::nested_methods::hoist(&mut body);
    let source = super::BodySource {
        start: r,
        rest,
        name: name_span,
    };
    super::reject_duplicate_methods(&name, &body, false, &source)?;
    super::reject_duplicate_attributes(&name, &body)?;
    super::reject_compound_type_defaults(&name, &body)?;
    reject_no_self_in_subs(&body)?;
    reject_no_self_in_attr_where(&body)?;
    reject_no_twigil_attr_at_body_level(&body)?;
    // `class`/`role` bodies never carry an implicit `Grammar` parent; the flag
    // exists so the shared helper can serve the grammar path too.
    let mut implicit_grammar_parent = false;
    let mut body_parents: Vec<String> = Vec::new();
    let nested_types = nested_type_names(&body);
    written.extend(written_also_traits(&mut body));
    body.retain(|stmt| {
        if stmt_is_also_is_rw(stmt) {
            class_is_rw = true;
            false
        } else if stmt_is_also_is_hidden(stmt) {
            is_hidden = true;
            false
        } else if let Some(applied) = stmt_also_is_trait(stmt) {
            custom_traits.push(applied);
            false
        } else if let Some(mut parent) = stmt_also_parent(stmt) {
            // `also is Inner` names the type this body declares, not an outer
            // type of the same name.
            if nested_types.contains(&parent.name) {
                parent.name = format!("{name}::{}", parent.name);
            }
            push_also_is_parent(
                &mut parents,
                &mut body_parents,
                &mut parent_args,
                &mut implicit_grammar_parent,
                &mut hidden_parents,
                parent,
            );
            false
        } else {
            true
        }
    });
    // Extract repr from `is repr(...)` or from declarator traits
    let repr = is_repr.or_else(|| {
        traits.iter().find_map(|(k, v)| match v {
            Expr::Literal(lit) if k == "repr" => match lit.view() {
                crate::ast::LitView::Str(s) => Some(s.to_string()),
                _ => None,
            },
            _ => None,
        })
    });
    // Its `is export` routines are importable as a module's are.
    let exported = super::export_scan::extract_exported_subs(&body);
    if !exported.is_empty() {
        super::super::simple::register_inline_module_exports(&name, exported);
    }

    routine_trait::attach(&mut body, written);
    let mut class_stmt = Stmt::ClassDecl {
        spans,
        name: Symbol::intern(&name),
        name_expr,
        parents,
        class_is_rw,
        is_hidden,
        is_lexical,
        hidden_parents,
        does_parents,
        repr,
        body,
        language_version: super::super::simple::current_language_version(),
        custom_traits,
        is_unit: false,
        is_native: false,
        export_tags: None,
        marks: crate::ast::PackageMarks {
            leading_colons,
            trailing_colons,
            ..Default::default()
        },
        implicit_grammar_parent: false,
        is_grammar: false,
        decl_id: crate::ast::next_class_decl_id(),
        parent_args,
        body_parents,
    };
    if is_export && is_lexical {
        // A lexical `my class` cannot be wrapped with the runtime export marker:
        // the synthetic block would make the class itself block-local. Keep an
        // internal marker on the declaration instead so module loading can
        // distinguish an exported lexical type from a private one.
        if let Stmt::ClassDecl {
            export_tags: tags, ..
        } = &mut class_stmt
        {
            *tags = Some(export_tags.clone());
        }
    }
    let adverbs = traits
        .into_iter()
        .filter(|(trait_name, _)| matches!(trait_name.as_str(), "ver" | "auth" | "api"))
        .collect();
    // Register the export AFTER the class is declared so its type object is
    // in scope when `import`/`use` copies it into the caller's namespace.
    // Only for a package-scoped class: a `my class ... is export` is lexical
    // and would be trapped inside this synthetic block's scope (breaking its
    // visibility to the rest of the module). A bare-file module's top-level
    // `my class` is already importable by its bare name through the global
    // registry, so it keeps the pre-existing path here. A non-lexical class
    // with only adverbs is still wrapped: its body's `my sub`s and `my`
    // variables belong to the class's own scope, which a lexical `Block`
    // would end right here.
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_package_header(
            class_stmt,
            &name,
            crate::ast::package_header::Header {
                adverbs,
                export_tags: (is_export && !is_lexical).then_some(export_tags),
            },
        ),
    ))
}

/// Parse `also <trait>+;` statement.
///
/// This is primarily used inside class bodies (e.g. `also is rw;`) and is
/// represented as a small infix expression statement for later lowering. One
/// with several traits (`also is A is B;`) is a group of such statements.
// Cost: O(n), n = length of the statement.
pub fn also_trait_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("also", input).ok_or_else(|| PError::expected("also trait statement"))?;
    let (rest, _) = ws1(rest)?;
    let (mut rest, first) = also_trait(rest)?;
    let mut traits = vec![first];
    while ["is", "does", "hides"]
        .iter()
        .any(|word| keyword(word, rest).is_some_and(|r| ws1(r).is_ok()))
    {
        let (r, next) = also_trait(rest)?;
        rest = r;
        traits.push(next);
    }
    let (rest, _) = opt_char(rest, ';');
    let stmt = match traits.len() {
        1 => traits.swap_remove(0),
        _ => crate::ast::routine_trait::also_group(traits),
    };
    Ok((rest, stmt))
}

/// One trait of an `also` statement, and the space after it.
// Cost: O(n), n = length of the trait.
fn also_trait(rest: &str) -> PResult<'_, Stmt> {
    // Handle `also does RoleName;`
    if let Some(r) = keyword("does", rest) {
        let (r, _) = ws1(r)?;
        let (r, mut name) = parse_token_like_name(r)?;
        let (r, bracket_suffix) = parse_optional_bracket_suffix(r)?;
        let args = parse_bracket_arg_exprs(bracket_suffix);
        name.push_str(bracket_suffix);
        let (r, _) = ws(r)?;
        return Ok((
            r,
            Stmt::DoesDecl {
                name: Symbol::intern(&name),
                args,
                from_is: false,
                also: true,
            },
        ));
    }
    let (word, rest) = ["is", "hides"]
        .into_iter()
        .find_map(|word| keyword(word, rest).map(|rest| (word, rest)))
        .ok_or_else(|| PError::expected("is, does or hides after also"))?;
    let (rest, _) = ws1(rest)?;
    // The parent may be a qualified name (`also is X::Config::TOML::DuplicateKeys`),
    // so read a full `::`-qualified identifier — a bare `ident` would stop at the
    // first `::`, taking only the first segment as the parent and leaving the rest
    // as a stray term (Config::TOML / Crane / Node::Ethereum::RLP exception trees).
    let (rest, mut trait_name) = qualified_ident(rest)?;
    let (rest, args) = if rest.starts_with('[') {
        let (rest, suffix) = parse_optional_bracket_suffix(rest)?;
        trait_name.push_str(suffix);
        (rest, parse_bracket_arg_exprs(suffix).unwrap_or_default())
    } else if rest.starts_with(['(', '<']) {
        let parenthesized = rest.starts_with('(');
        let mut traits = Vec::new();
        let (rest, ()) = parse_custom_is_trait(rest, &trait_name, &mut Vec::new(), &mut traits)?;
        let args = traits.into_iter().filter_map(|(_, arg)| arg);
        // The group tells `("x")` from `<x>` (`written_also_traits`).
        let args = args.map(|arg| match arg {
            Expr::Grouped(_) => arg,
            arg if parenthesized => Expr::Grouped(Box::new(arg)),
            arg => arg,
        });
        (rest, args.collect())
    } else if let Some((rest, pairs)) = hash_argument(rest) {
        (rest, vec![pairs])
    } else {
        (rest, Vec::new())
    };
    let (rest, _) = ws(rest)?;
    let mut right = vec![Expr::BareWord(trait_name)];
    right.extend(args);
    Ok((
        rest,
        Stmt::Expr(Expr::InfixFunc {
            name: word.to_string(),
            left: Box::new(Expr::BareWord("also".to_string())),
            right,
            modifier: None,
        }),
    ))
}
