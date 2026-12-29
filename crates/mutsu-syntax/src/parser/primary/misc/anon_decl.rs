use super::*;
use crate::ast::{Expr, SrcSpan, Stmt};
use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult};
use crate::parser::primary::var::parse_ident_with_hyphens;
use crate::parser::stmt::keyword;
use crate::symbol::Symbol;
use std::sync::atomic::AtomicU64;

static ANON_CLASS_COUNTER: AtomicU64 = AtomicU64::new(0);
static ANON_ROLE_COUNTER: AtomicU64 = AtomicU64::new(0);

/// Mint the internal registry name for a fresh anonymous role. Shared with the
/// runtime, because `but`-mixing a plain *value* (`1 but "hi"`) also composes
/// an anonymous role in raku (`Int+{<anon|1>}`) even though no `role { }`
/// literal was ever parsed — and both kinds must draw from the same counter so
/// their rendered `<anon|N>` ids stay distinct within a process.
pub fn next_anon_role_name() -> String {
    let id = crate::anon_names::next_id(crate::anon_names::AnonKind::Role, &ANON_ROLE_COUNTER);
    format!("__ANON_ROLE_{id}__")
}

/// Mint the internal registry name for a fresh anonymous class. Shared with
/// the RakuAST lowering, which names a `RakuAST::Class` that has no `name` the
/// way the parser names `class { }`.
pub fn next_anon_class_name() -> String {
    let id = crate::anon_names::next_id(crate::anon_names::AnonKind::Class, &ANON_CLASS_COUNTER);
    format!("__ANON_CLASS_{id}__")
}

/// Mint the internal registry name for a fresh anonymous grammar; it draws
/// from the class counter, as `grammar { }` does.
pub fn next_anon_grammar_name() -> String {
    let id = crate::anon_names::next_id(crate::anon_names::AnonKind::Class, &ANON_CLASS_COUNTER);
    format!("__ANON_GRAMMAR_{id}__")
}

fn parse_qualified_ident_with_hyphens(input: &str) -> PResult<'_, String> {
    let (mut rest, first) = parse_ident_with_hyphens(input)?;
    let mut full = first.to_string();
    while let Some(after) = rest.strip_prefix("::") {
        let (r2, part) = parse_ident_with_hyphens(after)?;
        full.push_str("::");
        full.push_str(part);
        rest = r2;
    }
    Ok((rest, full))
}

/// Parse a class expression: `class { ... }`, `class Foo { ... }`, or `class :: is Parent { ... }`
/// Named classes in expression context register the class AND return the type object.
pub fn anon_class_expr(input: &str) -> PResult<'_, Expr> {
    // Accept optional declarator prefixes used in expression context (e.g. `my class ...`).
    let (input, is_lexical) =
        if let Some(r) = keyword("my", input).or_else(|| keyword("our", input)) {
            let (r, _) = ws1(r)?;
            (r, keyword("my", input).is_some())
        } else {
            (input, false)
        };
    anon_class_expr_scoped(input, is_lexical, true)
}

/// [`anon_class_expr`] after its declarator: `class ...` that a `my` before it
/// (`is_lexical`) makes a lexical class, as the statement form makes one. The
/// name of an `anon class C` is not `installed`.
pub fn anon_class_expr_scoped(input: &str, is_lexical: bool, installed: bool) -> PResult<'_, Expr> {
    let rest = keyword("class", input).ok_or_else(|| PError::expected("anonymous class"))?;
    let (rest, _) = ws(rest)?;

    // Accept `class { ... }`, `class :: ...` (anonymous with optional traits),
    // or `class Name ...` (named class in expression context)
    let mut colons = false;
    let mut named = false;
    let mut name_span = SrcSpan::NONE;
    let (rest, name, clauses) = if let Some(r) = rest.strip_prefix("::") {
        colons = true;
        // Rakudo's `Name` of `class :: { }` is the `::` itself.
        name_span = crate::parser::primary::source_span(rest, r);
        // Skip `::` (anonymous name placeholder)
        let (r, _) = ws(r)?;
        // Parse `is Parent` / `does Role` clauses
        let (r, clauses) = parse_anon_class_clauses(r)?;
        (r, next_anon_class_name(), clauses)
    } else if rest.starts_with('{') {
        (rest, next_anon_class_name(), AnonClassClauses::default())
    } else if rest.starts_with(crate::parser::helpers::is_raku_identifier_start) {
        // Named class in expression context: `class Foo { ... }`. The name may
        // be QUALIFIED — `class X::Foo is Exception {}.new.throw` is the shape
        // roast/S04-exceptions/exceptions-alternatives.t uses — so stopping at
        // the first `::` would leave `::Foo is Exception` unparsed. Raku class
        // names may also begin with non-ASCII identifier characters.
        let (r, class_name) = parse_qualified_ident_with_hyphens(rest)?;
        named = true;
        name_span = crate::parser::primary::source_span(rest, r);
        // TODO: keep the `:ver<>`/`:auth<>` adverbs of the name (`anon class
        // N:ver<1> { }`, #22962); they are read and dropped.
        let (r, _) = crate::parser::stmt::class::parse_declarator_traits(r)?;
        let (r, _) = ws(r)?;
        // Parse optional `is Parent` / `does Role` clauses
        let (r, clauses) = parse_anon_class_clauses(r)?;
        (r, class_name, clauses)
    } else {
        return Err(PError::expected("'{' for anonymous class"));
    };

    if !rest.starts_with('{') {
        return Err(PError::expected("'{' for anonymous class body"));
    }
    if installed && named {
        // Known in its own body, and behind the expression: `if C { }`.
        crate::parser::stmt::simple::register_user_type(&name);
    }

    crate::parser::stmt::simple::note_type_traits(&clauses.custom_traits, clauses.parents.iter());
    let brace = rest;
    let (rest, mut body) = crate::parser::stmt::package_body_block(rest)?;
    let spans = crate::parser::stmt::sub::package_spans(name_span, brace, rest, &body);
    crate::rakuast::nested_methods::hoist(&mut body);
    crate::parser::stmt::class::reject_compound_type_defaults(&name, &body)?;
    let AnonClassClauses {
        mut parents,
        does_roles,
        mut parent_args,
        is_rw: clauses_is_rw,
        custom_traits: mut clause_traits,
        written,
        repr,
    } = clauses;
    // Same `also is Parent` / `also is rw` extraction the statement path does:
    // `PDF::COS.loader = class PDF::Class::Loader { also is PDF::COS::Loader; … }`
    // otherwise left `also is …` behind as a runtime "Two terms in a row".
    let mut class_is_rw = clauses_is_rw;
    let mut implicit_grammar_parent = false;
    let mut body_parents: Vec<String> = Vec::new();
    let mut hidden_parents: Vec<String> = Vec::new();
    let also = crate::parser::stmt::class::written_also_traits(&mut body);
    body.retain(|stmt| {
        if crate::parser::stmt::class::stmt_is_also_is_rw(stmt) {
            class_is_rw = true;
            false
        } else if let Some(applied) = crate::parser::stmt::class::stmt_also_is_trait(stmt) {
            clause_traits.push(applied);
            false
        } else if let Some(parent) = crate::parser::stmt::class::stmt_also_parent(stmt) {
            crate::parser::stmt::class::push_also_is_parent(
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
    crate::ast::routine_trait::attach(&mut body, written);
    crate::ast::routine_trait::append(&mut body, also);
    prepend_does_header(&mut body, &does_roles);
    crate::parser::stmt::simple::note_anonymous_package();
    Ok((
        rest,
        Expr::DoStmt(Box::new(Stmt::ClassDecl {
            spans,
            name: Symbol::intern(&name),
            name_expr: None,
            parents,
            class_is_rw,
            is_hidden: false,
            is_lexical,
            hidden_parents,
            does_parents: does_roles,
            repr,
            body,
            language_version: crate::parser::current_language_version(),
            custom_traits: clause_traits,
            is_unit: false,
            is_native: false,
            export_tags: None,
            marks: crate::ast::PackageMarks {
                colons,
                declarator: crate::parser::superseded_declarator("class"),
                ..Default::default()
            },
            implicit_grammar_parent: false,
            is_grammar: false,
            decl_id: crate::ast::next_class_decl_id(),
            parent_args,
            body_parents,
        })),
    ))
}

/// The `is Parent` / `does Role[...]` clauses of a class expression.
#[derive(Default)]
struct AnonClassClauses {
    parents: Vec<String>,
    does_roles: Vec<String>,
    parent_args: Vec<(String, Vec<Expr>)>,
    /// `is rw`: a class trait, not a parent class.
    is_rw: bool,
    /// A lowercase `is trait(arg)` / `is trait<arg>` the statement form hands
    /// to `trait_mod:<is>` with its argument (`class C is rs-class(MyRS) { }`).
    custom_traits: Vec<(String, Option<Expr>)>,
    /// The clauses as written, for a parse that keeps spellings.
    written: Vec<crate::ast::routine_trait::RoutineTrait>,
    /// The representation `is repr(...)` names.
    repr: Option<String>,
}

/// The argument of a lowercase class trait: `(expr)` or `<word>`, as the
/// statement form parses `is trait-name(arg)` / `is trait-name<arg>`.
fn parse_trait_argument(
    input: &str,
) -> Result<Option<(&str, Expr, crate::ast::routine_trait::TraitArgument)>, PError> {
    use crate::ast::routine_trait::TraitArgument;
    if input.starts_with('<') {
        let read = crate::parser::helpers::parse_trait_angle_arg(input).ok();
        return Ok(read.map(|(rest, arg)| {
            let value = Expr::Literal(crate::ast::Literal::str(arg.clone()));
            (rest, value, TraitArgument::Words(arg))
        }));
    }
    if input.starts_with('{') {
        let read = crate::parser::stmt::class::circumfix_argument(input);
        return Ok(
            read.map(|(rest, pairs)| (rest, pairs.clone(), TraitArgument::Parentheses(pairs)))
        );
    }
    let (after, argument) = crate::parser::stmt::class::trait_argument(input)?;
    Ok(match argument {
        Ok(Some(TraitArgument::Parentheses(Expr::ArrayLiteral(items)))) if items.is_empty() => None,
        Ok(Some(TraitArgument::Parentheses(expr))) => {
            Some((after, expr.clone(), TraitArgument::Parentheses(expr)))
        }
        _ => None,
    })
}

/// Parse the `is` / `does` clauses after a class expression's name (or `::`).
/// A parameterized role keeps its `[...]` arguments the way the statement
/// form does: `class :: does DB::Xoos::SQL[{ :placeholder<$> }] { }.new`.
fn parse_anon_class_clauses(mut r: &str) -> PResult<'_, AnonClassClauses> {
    use crate::parser::stmt::class::{parse_bracket_arg_exprs, parse_optional_bracket_suffix};
    let mut clauses = AnonClassClauses::default();
    loop {
        if let Some(r2) = keyword("is", r) {
            let (r2, _) = ws1(r2)?;
            let (r2, parent) = parse_qualified_ident_with_hyphens(r2)?;
            if parent == "rw" {
                clauses.is_rw = true;
                crate::parser::stmt::class::note_is(&mut clauses.written, &parent, None);
            } else if parent == "repr" {
                let source = parse_trait_argument(r2)?.map(|(_, _, source)| source);
                crate::parser::stmt::class::note_is(&mut clauses.written, &parent, source);
                let (after, repr) = crate::parser::stmt::class::repr_name(r2)?;
                clauses.repr = repr.or(clauses.repr);
                r = after;
                continue;
            } else if parent.starts_with(|c: char| c.is_ascii_lowercase())
                && let Some((after, arg, source)) = parse_trait_argument(r2)?
            {
                crate::parser::stmt::class::note_is(&mut clauses.written, &parent, Some(source));
                clauses.custom_traits.push((parent, Some(arg)));
                let (after, _) = ws(after)?;
                r = after;
                continue;
            } else if let Ok((after, suffix)) = parse_optional_bracket_suffix(r2)
                && let Some(args) = parse_bracket_arg_exprs(suffix)
            {
                let parent = format!("{parent}{suffix}");
                clauses.parent_args.push((parent.clone(), args));
                crate::parser::stmt::class::note_parent(
                    &mut clauses.written,
                    crate::ast::routine_trait::ParentKind::Is,
                    &parent,
                    &clauses.parent_args,
                );
                clauses.parents.push(parent);
                let (after, _) = ws(after)?;
                r = after;
                continue;
            } else {
                crate::parser::stmt::class::note_is(&mut clauses.written, &parent, None);
                clauses.parents.push(parent);
            }
            let (r2, _) = ws(r2)?;
            r = r2;
        } else if let Some(r2) = keyword("does", r) {
            let (r2, _) = ws1(r2)?;
            let (r2, role) = parse_qualified_ident_with_hyphens(r2)?;
            let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
            let role = format!("{role}{bracket_suffix}");
            if let Some(exprs) = parse_bracket_arg_exprs(bracket_suffix) {
                clauses.parent_args.push((role.clone(), exprs));
            }
            crate::parser::stmt::class::note_parent(
                &mut clauses.written,
                crate::ast::routine_trait::ParentKind::Does,
                &role,
                &clauses.parent_args,
            );
            clauses.parents.push(role.clone());
            clauses.does_roles.push(role);
            let (r2, _) = ws(r2)?;
            r = r2;
        } else {
            break;
        }
    }
    Ok((r, clauses))
}

/// Parse a grammar expression: `grammar { ... }`, `grammar :: { ... }`, or the
/// named `grammar G { ... }` — the last one reached through the expression path
/// whenever a postfix follows the closing brace (`grammar G { … }.parse($s)`),
/// which the statement parser declines for exactly that reason.
pub fn anon_grammar_expr(input: &str) -> PResult<'_, Expr> {
    grammar_expr(input, true)
}

/// [`anon_grammar_expr`]; the name of an `anon grammar G` is not `installed`.
pub fn grammar_expr(input: &str, installed: bool) -> PResult<'_, Expr> {
    let rest = keyword("grammar", input).ok_or_else(|| PError::expected("anonymous grammar"))?;
    let (rest, _) = ws(rest)?;
    let colons = rest.starts_with("::");
    let rest = rest.strip_prefix("::").map_or(rest, |r| r.trim_start());
    let mut named = false;
    let (rest, name) = if rest.starts_with('{')
        || keyword("does", rest).is_some()
        || keyword("is", rest).is_some()
    {
        (rest, next_anon_grammar_name())
    } else if rest.starts_with(crate::parser::helpers::is_raku_identifier_start) {
        // Same identifier-start class as the class/role expression paths: a
        // grammar name may begin with any Unicode identifier character, so an
        // ASCII-only gate here would reject `anon grammar þ { ... }` (and the
        // postfixed `(grammar þ { ... }).^name`) that the statement path accepts.
        let (r, grammar_name) = parse_qualified_ident_with_hyphens(rest)?;
        named = true;
        let (r, _) = ws(r)?;
        (r, grammar_name)
    } else {
        return Err(PError::expected("'{' for anonymous grammar"));
    };
    // `grammar G is Base does R { }` in expression position (#7a7e74cd):
    // the same `is` / `does` clauses as the statement form.
    let (rest, clauses) = parse_anon_class_clauses(rest)?;
    if !rest.starts_with('{') {
        return Err(PError::expected("'{' for anonymous grammar"));
    }
    if installed && named {
        crate::parser::stmt::simple::register_user_type(&name);
    }
    crate::parser::stmt::simple::note_type_traits(&clauses.custom_traits, clauses.parents.iter());
    let brace = rest;
    let (rest, mut body) = crate::parser::stmt::package_body_block(rest)?;
    let spans = crate::parser::stmt::sub::package_spans(SrcSpan::NONE, brace, rest, &body);
    crate::rakuast::nested_methods::hoist(&mut body);
    crate::parser::stmt::class::reject_compound_type_defaults(&name, &body)?;
    let AnonClassClauses {
        parents: clause_parents,
        does_roles,
        mut parent_args,
        is_rw: mut class_is_rw,
        mut custom_traits,
        written,
        repr,
    } = clauses;
    // As in the statement form, Grammar is the parent unless an `is` clause
    // names one; a `does` role is not an `is` parent. The composed roles
    // follow in `parents` too, which is what the composition loop walks.
    let mut parents: Vec<String> = clause_parents
        .iter()
        .filter(|p| !does_roles.contains(p))
        .cloned()
        .collect();
    let mut implicit_grammar_parent = parents.is_empty();
    if implicit_grammar_parent {
        parents.push("Grammar".to_string());
    }
    parents.extend(does_roles.iter().cloned());
    crate::ast::routine_trait::attach(&mut body, written);
    // Same `also is Base` extraction the statement path does: this is the route a
    // named `grammar G { also is Base }.parse(...)` takes.
    let mut body_parents: Vec<String> = Vec::new();
    let mut hidden_parents: Vec<String> = Vec::new();
    let also = crate::parser::stmt::class::written_also_traits(&mut body);
    body.retain(|stmt| {
        if crate::parser::stmt::class::stmt_is_also_is_rw(stmt) {
            class_is_rw = true;
            false
        } else if let Some(applied) = crate::parser::stmt::class::stmt_also_is_trait(stmt) {
            custom_traits.push(applied);
            false
        } else if let Some(parent) = crate::parser::stmt::class::stmt_also_parent(stmt) {
            crate::parser::stmt::class::push_also_is_parent(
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
    crate::ast::routine_trait::append(&mut body, also);
    crate::parser::stmt::simple::note_anonymous_package();
    Ok((
        rest,
        Expr::DoStmt(Box::new(Stmt::ClassDecl {
            spans,
            name: Symbol::intern(&name),
            name_expr: None,
            parents,
            class_is_rw,
            is_hidden: false,
            is_lexical: false,
            hidden_parents,
            does_parents: does_roles,
            repr,
            body,
            language_version: crate::parser::current_language_version(),
            custom_traits,
            is_unit: false,
            is_native: false,
            export_tags: None,
            marks: crate::ast::PackageMarks {
                colons,
                declarator: crate::parser::superseded_declarator("grammar"),
                ..Default::default()
            },
            implicit_grammar_parent,
            is_grammar: true,
            decl_id: crate::ast::next_class_decl_id(),
            parent_args,
            body_parents,
        })),
    ))
}

/// Parse a role expression: `role { ... }`, `role :: { ... }`, or the named
/// `role R { ... }` — the last one reached through the expression path whenever
/// a postfix follows the closing brace (`role R { … }.^name`), which the
/// statement parser declines for exactly that reason.
pub fn anon_role_expr(input: &str) -> PResult<'_, Expr> {
    anon_role_expr_scoped(input, false)
}

/// [`anon_role_expr`] for a `my role ...` term: a named role declared with
/// `my` is lexical, as at statement position.
pub fn anon_role_expr_scoped(input: &str, is_lexical: bool) -> PResult<'_, Expr> {
    // A named role takes the statement parser's full header — traits
    // (`role R is tr { ... }.new`), `does`, adverbs — with the trailing
    // postfix left to the caller (#22065).
    if let Some(after) = keyword("role", input)
        && let Ok((after, _)) = ws1(after)
        && let null_name = after
            .strip_prefix("::")
            .is_some_and(|after| ws1(after).is_ok_and(|(after, _)| !after.starts_with(['{', '['])))
        && (null_name || after.starts_with(crate::parser::helpers::is_raku_identifier_start))
    {
        match crate::parser::stmt::class::role_decl_term(input) {
            Ok((rest, mut stmt)) => {
                if let Stmt::RoleDecl {
                    is_lexical: lexical,
                    marks,
                    ..
                } = &mut stmt
                {
                    *lexical = is_lexical;
                    marks.colons |= null_name;
                }
                crate::parser::stmt::simple::note_package_declared(&stmt);
                return Ok((rest, Expr::DoStmt(Box::new(stmt))));
            }
            Err(err) if err.is_fatal() => return Err(err),
            Err(_) => {}
        }
    }
    let rest = keyword("role", input).ok_or_else(|| PError::expected("anonymous role"))?;
    let (rest, _) = ws(rest)?;
    // Accept optional `::` (null name) before the block
    let colons = rest.starts_with("::");
    let rest = if let Some(r) = rest.strip_prefix("::") {
        let (r, _) = ws(r)?;
        r
    } else {
        rest
    };
    let (rest, name) = if rest.starts_with('{') {
        (rest, next_anon_role_name())
    } else if rest.starts_with(crate::parser::helpers::is_raku_identifier_start) {
        // Not just uppercase/`_`: a role name in expression/argument position
        // (e.g. `.^mixin(role is-marked { ... })`) is a plain identifier and
        // may be lowercase and/or kebab-cased, same as at statement position.
        let (r, role_name) = parse_qualified_ident_with_hyphens(rest)?;
        let (r, _) = ws(r)?;
        (r, role_name)
    } else {
        return Err(PError::expected("'{' for anonymous role"));
    };
    // An expression-position role declaration accepts the same parametric
    // signature as a statement-level `role Name[...] { ... }`. Without this,
    // the parser left `[...]` behind and backtracked to treating `role` as a
    // bareword (then `Name` could be misread as a `Z` metaoperator).
    let (rest, (type_params, type_param_defs)) =
        crate::parser::stmt::class::parse_optional_role_type_params(rest)?;
    if !rest.starts_with('{') {
        return Err(PError::expected("'{' for anonymous role"));
    }
    let brace = rest;
    let (rest, body) = crate::parser::stmt::package_body_block(rest)?;
    let spans = crate::parser::stmt::sub::package_spans(SrcSpan::NONE, brace, rest, &body);
    let declarator = crate::parser::superseded_declarator("role");
    crate::parser::stmt::class::check_role_metamethods(&body, brace, declarator.is_some())?;
    crate::parser::stmt::simple::note_anonymous_package();
    Ok((
        rest,
        Expr::DoStmt(Box::new(Stmt::RoleDecl {
            spans,
            name: Symbol::intern(&name),
            type_params,
            type_param_defs,
            is_export: false,
            export_tags: Vec::new(),
            body,
            is_rw: false,
            is_lexical,
            language_version: crate::parser::current_language_version(),
            custom_traits: Vec::new(),
            decl_id: crate::ast::next_class_decl_id(),
            marks: crate::ast::PackageMarks {
                colons,
                declarator,
                ..Default::default()
            },
        })),
    ))
}

/// Insert `DoesDecl` statements at the beginning of a class expression's body
/// for its `does` clauses (a parameterized one composes through `parent_args`,
/// as a named class's does). Shared with the RakuAST lowering, which builds the
/// same class expression from a `RakuAST::Class` term.
// Cost: O(r * b), r = number of `does` clauses, b = length of the body.
pub fn prepend_does_header(body: &mut Vec<Stmt>, does_roles: &[String]) {
    for role_name in does_roles.iter().rev().filter(|r| !r.contains('[')) {
        body.insert(
            0,
            Stmt::DoesDecl {
                name: Symbol::intern(role_name),
                args: None,
                from_is: false,
                also: false,
            },
        );
    }
}

/// After parsing `anon class`/`anon role`/`anon grammar` via the
/// expression-position package parsers above (also reached, WITHOUT `anon`,
/// for the plain `class Foo { ... }.new`-style term form — so this must only
/// be called from the `anon` keyword's own call site), mark the declaration
/// as installing no symbol anywhere.
///
/// Per `raku-doc/doc/Language/variables.rakudoc` ("The `anon` declarator"), a
/// NAMED `anon class Foo { ... }` keeps its name for `.^name`/`.gist` but
/// must not be resolvable as a bareword afterward — not even from inside its
/// own body (`raku -e 'anon class Foo { method m { Foo.new } }'` is itself an
/// "Undeclared name" compile error) — and two textually distinct `anon class
/// Foo { }` declarations are two distinct types that merely share a display
/// name (`$a === $b` is `False`), even though the SAME site re-executed (a
/// loop body, a sub called twice) keeps its one identity (`True`).
///
/// mutsu's class/role/grammar registration keys every env/alias/stash write
/// off the declaration's `name` Symbol, so mangling that Symbol at parse time
/// with a fresh, globally-unique `\u{0}<site-id>` suffix makes every one of
/// those writes install a key nobody can type as a bareword (`\u{0}` is not a
/// legal Raku source byte) — this is the exact scheme `my class Foo {}`
/// already mangles its *storage* name with (ADR-0047), reused here with no
/// registration-code changes needed. `.^name`/`.gist`/`say` strip the
/// suffix back off generically (`value::display::user_facing_type_name`), so
/// the type still displays as `Foo`. The fresh id is drawn once per PARSE of
/// this declaration (not per execution), so two distinct source sites always
/// mangle to two distinct keys, while re-executing the same site reuses its
/// one fixed mangled name — matching the identity behavior above.
///
/// A genuinely UNNAMED anon declaration (`anon class { ... }`, whose own
/// parser already minted a globally-unique `__ANON_CLASS_<n>__`/
/// `__ANON_ROLE_<n>__`/`__ANON_GRAMMAR_<n>__` marker) is left untouched:
/// mangling it further would break the `<anon|N>` display, which recognizes
/// exactly that bare marker shape (`value::display::anon_type_display_name`).
///
/// `Stmt::ClassDecl`/`Stmt::RoleDecl` also get `marks.anon` so the compiler's
/// per-scope class-redeclaration check skips them — though with the name now
/// site-unique by construction, two `anon class Foo {}` declarations in one
/// scope would not collide in that check even without the marker.
pub fn mark_anon_package_decl(expr: &mut Expr) {
    let Expr::DoStmt(stmt) = expr else { return };
    mark_anon_package_stmt(stmt);
}

/// [`mark_anon_package_decl`] on the declaration itself; the RakuAST lowering
/// of an `anon`-scoped package calls it too.
// Cost: O(k), k = length of the name.
pub fn mark_anon_package_stmt(stmt: &mut Stmt) {
    match stmt {
        Stmt::ClassDecl { name, marks, .. } | Stmt::RoleDecl { name, marks, .. } => {
            marks.anon = true;
            mangle_named_anon_decl(name);
        }
        Stmt::Package { name, .. } => {
            mangle_named_anon_decl(name);
        }
        _ => {}
    }
}

/// Mangle a NAMED anon declaration's registry name with a fresh,
/// globally-unique `\u{0}<site-id>` suffix (see `mark_anon_package_decl`).
/// A no-op for the already-unique internal `__ANON_*__` marker an unnamed
/// declaration was given by its own parser.
fn mangle_named_anon_decl(name: &mut Symbol) {
    let resolved = name.resolve();
    if crate::anon_names::is_internal_anon_type_name(&resolved) {
        return;
    }
    let id = crate::ast::next_class_decl_id();
    *name = Symbol::intern(&format!("{resolved}\u{0}{id}"));
}

/// Indirect object notation: `new Foo:` / `method Type: args` desugars to
/// `Type.method(args)` (rakudo still accepts this Perl-5-style form —
/// integration/weird-errors.t 32 uses `$ = new Foo:`). Deliberately narrow:
/// the invocant must be a type-looking identifier (uppercase start, optional
/// `::` qualification) with the colon attached directly and followed by
/// whitespace or a statement/expression terminator, so labels (`Foo:` at
/// statement start), `::`-qualified names, smileys (`Foo:D`) and colonpair
/// adverbs never match.
pub fn indirect_method_call(input: &str) -> PResult<'_, Expr> {
    let (r, method) = crate::parser::stmt::ident_pub(input)?;
    if crate::parser::primary::ident::is_keyword(&method) {
        return Err(PError::expected("indirect method call"));
    }
    if !r.starts_with([' ', '\t']) {
        return Err(PError::expected("indirect method call"));
    }
    let (r, _) = ws(r)?;
    let (r, type_name) = crate::parser::stmt::ident_pub(r)?;
    if !type_name.starts_with(|c: char| c.is_uppercase()) {
        return Err(PError::expected("indirect method call"));
    }
    let r = r
        .strip_prefix(':')
        .ok_or_else(|| PError::expected("indirect method call"))?;
    match r.chars().next() {
        None => {}
        Some(c) if c.is_whitespace() || matches!(c, ';' | ')' | '}' | ',' | '#') => {}
        _ => return Err(PError::expected("indirect method call")),
    }
    // Optional comma-separated argument list on the same statement.
    let mut args = Vec::new();
    let (mut rest, _) = ws_inner(r);
    if !(rest.is_empty() || rest.starts_with(';') || rest.starts_with('}') || rest.starts_with(')'))
    {
        loop {
            let Ok((r2, arg)) = crate::parser::expr::expression(rest) else {
                break;
            };
            args.push(arg);
            let (r2, _) = ws_inner(r2);
            if let Some(r3) = r2.strip_prefix(',') {
                let (r3, _) = ws_inner(r3);
                rest = r3;
            } else {
                rest = r2;
                break;
            }
        }
    }
    Ok((
        rest,
        Expr::MethodCall {
            target: Box::new(Expr::BareWord(type_name)),
            name: crate::symbol::Symbol::intern(&method),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        },
    ))
}
