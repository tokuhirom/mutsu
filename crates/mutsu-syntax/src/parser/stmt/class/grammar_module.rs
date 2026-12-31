use super::is_clause::TypeHeader;
use super::*;
use crate::parser::primary::regex::stray_closer::declaration_error;

use crate::ast::regex_lit::RegexLit;
use crate::ast::routine_trait::{self, ParentKind};
use crate::ast::{Expr, Stmt};
use crate::symbol::Symbol;

use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult, opt_char, parse_char};
use crate::parser::stmt::{keyword, package_body_block, parse_param_list, qualified_ident};

/// Parse `does` declaration.
pub fn does_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("does", input).ok_or_else(|| PError::expected("does declaration"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, name) = parse_token_like_name(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, _) = opt_char(rest, ';');
    Ok((
        rest,
        Stmt::DoesDecl {
            name: Symbol::intern(&name),
            args: None,
            from_is: false,
            also: false,
        },
    ))
}

/// Parse `trusts` declaration.
pub fn trusts_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("trusts", input).ok_or_else(|| PError::expected("trusts declaration"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, name) = qualified_ident(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, _) = opt_char(rest, ';');
    Ok((
        rest,
        Stmt::TrustsDecl {
            name: Symbol::intern(&name),
        },
    ))
}

/// Parse a `token`, `regex`, or `rule` declaration (optionally `multi`-marked:
/// `multi rule expr($p) {...}` — candidates accumulate instead of replacing).
pub fn token_decl(input: &str) -> PResult<'_, Stmt> {
    token_decl_scoped(input, false)
}

/// A `token`, `rule` or `regex` declaration as a statement. One with a postfix
/// (`token t { a }.name`) is a term, which the expression parser reads.
// Cost: O(n), n = its length.
pub fn token_stmt(input: &str) -> PResult<'_, Stmt> {
    let (rest, stmt) = token_decl(input)?;
    if crate::parser::stmt::sub::takes_postfix(rest) {
        return Err(PError::expected("statement end after a regex declaration"));
    }
    Ok((rest, stmt))
}

/// [`token_decl`], after a `my` or `our` when `scoped`.
pub fn token_decl_scoped(input: &str, scoped: bool) -> PResult<'_, Stmt> {
    let (input, is_multi) = match keyword("multi", input).and_then(|r| ws1(r).ok()) {
        // Only treat `multi` as a marker when a rule-ish keyword follows
        // (`multi rule ...`); a bare `multi sub`/`multi method` belongs to
        // other parsers.
        Some((r, _))
            if keyword("token", r).is_some()
                || keyword("rule", r).is_some()
                || keyword("regex", r).is_some() =>
        {
            (r, true)
        }
        _ => (input, false),
    };
    let is_rule = keyword("rule", input).is_some();
    let is_regex = keyword("regex", input).is_some();
    let is_ratchet = !is_regex; // token and rule are ratcheting
    let rest = keyword("token", input)
        .or_else(|| keyword("rule", input))
        .or_else(|| keyword("regex", input))
        .ok_or_else(|| PError::expected("token/regex/rule declaration"))?;
    let (rest, _) = ws1(rest)?;
    let rest = crate::parser::stmt::sub::after_leading_name_colons(rest);
    let name_start = rest;
    let (rest, name) = parse_token_like_name(rest)?;
    let written = &name_start[..name_start.len() - rest.len()];
    let name_written = crate::parser::stmt::sub::name_as_written(&name, written);
    let (rest, _) = ws(rest)?;

    // Optional params
    let (rest, (params, param_defs)) = if rest.starts_with('(') {
        let (r, _) = parse_char(rest, '(')?;
        let (r, _) = ws(r)?;
        let (r, pd) = parse_param_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let names: Vec<String> = pd.iter().map(|p| p.name.clone()).collect();
        (r, (names, pd))
    } else {
        (rest, (Vec::new(), Vec::new()))
    };

    // Traits between the signature and the body: `my token n is export { ... }`,
    // `token n is export(:tag) { ... }`. A regex declarator is a routine, so it
    // takes the routine trait grammar: `is export` makes the Regex importable
    // under `&n`, and a user trait goes to `trait_mod:<is>`.
    let at = rest;
    let (rest, traits) = crate::parser::stmt::parse_sub_traits_pub(at)?;
    crate::parser::stmt::sub::refuse_on_non_operator(&traits, "regex", &name, at)?;
    let (is_export, export_tags) = (traits.is_export, traits.export_tags);
    let custom_traits = traits.custom_traits;

    let (rest, _) = ws(rest)?;
    if !rest.starts_with('{') {
        let word = &input[..input.len() - name_start.len()];
        return Err(PError::malformed(word.trim_end(), name_start));
    }
    let body_region = rest;
    let word = match (is_rule, is_regex) {
        (true, _) => "rule",
        (_, true) => "regex",
        _ => "token",
    };
    // The code of the body reads the sigilless parameters as terms.
    let _terms = TermScope::enter(&param_defs);
    let (rest, mut pattern) = parse_raw_braced_regex_body(rest, word, name_start)?;
    // Rakudo's `regex_def` ends its body with `<?ENDSTMT>`: a declaration's
    // `}` at end of line ends the statement (`parser::stmt_ending_brace`).
    crate::parser::stmt_ending_brace::mark_stmt_ending_brace(rest);
    // An empty `token`/`regex`/`rule` body is a null regex.
    if pattern.trim().is_empty() {
        let blanks = body_region.len() - body_region[1..].trim_start().len();
        return Err(null_regex_error().or_at(&body_region[blanks..]));
    }
    let source_pattern = normalize_token_pattern(&pattern);
    reject_attribute_in_regex_decl(&source_pattern)?;
    let has_sym = names_sym(&name);
    crate::parser::primary::regex::validate_rule_body(&source_pattern, has_sym).map_err(
        |error| {
            let word = match (is_rule, is_regex) {
                (true, _) => "rule",
                (_, true) => "regex",
                _ => "token",
            };
            declaration_error(error, body_region, rest, word, name_start)
        },
    )?;
    crate::parser::primary::regex::solitary_modifier::refuse_in_declaration(body_region, rest)?;
    let regex_kind = if is_rule {
        crate::regex_tree::RegexDeclKind::Rule
    } else if is_regex {
        crate::regex_tree::RegexDeclKind::Regex
    } else {
        crate::regex_tree::RegexDeclKind::Token
    };
    let unit_base = crate::parser::primary::fragment_attempts::unit_offset_of_copy(
        &body_region[..body_region.len() - rest.len()],
        &source_pattern,
    );
    let source_regex = crate::parser::primary::regex::regex_tree_in_unit(
        &source_pattern,
        true,
        is_rule,
        unit_base,
        body_region,
    )?
    .map(|mut tree| {
        tree.declaration_kind = Some(regex_kind);
        tree.name_written = name_written.as_deref().map_or_else(
            crate::regex_tree::no_written_name,
            crate::symbol::Symbol::intern,
        );
        tree
    });
    pattern = source_pattern;
    if is_rule {
        pattern = inject_implicit_rule_ws(&pattern);
        pattern = inject_separator_ws(&pattern);
    }
    if is_ratchet {
        pattern = crate::regex_source_scan::behind_adverbs(":ratchet ", &pattern);
    }
    let kind_word = if is_rule {
        "rule"
    } else if is_regex {
        "regex"
    } else {
        "token"
    };
    let declared_source = format!(
        "{kind_word} {}",
        &name_start[..name_start.len() - rest.len()]
    );
    if !scoped {
        crate::parser::useless_has::note(name_start, &name);
    }
    let regex_value = RegexLit::plain(pattern);
    let regex_value = match &source_regex {
        Some(tree) => regex_value.with_source_tree(tree.clone()),
        None => regex_value,
    }
    .with_declared_source(&declared_source);
    let body = vec![Stmt::Expr(Expr::Literal(crate::ast::Literal::regex_lit(
        regex_value,
    )))];

    if is_rule {
        Ok((
            rest,
            Stmt::RuleDecl {
                name: Symbol::intern(&name),
                params,
                param_defs,
                body,
                source_regex,
                multi: is_multi,
                is_export,
                export_tags,
                custom_traits,
                is_my: false,
                is_our: false,
            },
        ))
    } else {
        Ok((
            rest,
            Stmt::TokenDecl {
                name: Symbol::intern(&name),
                params,
                param_defs,
                body,
                source_regex,
                regex_kind,
                multi: is_multi,
                is_my: false,
                is_our: false,
                is_export,
                export_tags,
                custom_traits,
            },
        ))
    }
}

/// The scope of a rule's body, which its signature's terms are declared in.
struct TermScope(bool);

impl TermScope {
    // Cost: O(p), p = the parameters.
    fn enter(params: &[crate::ast::ParamDef]) -> Self {
        let any = crate::parser::stmt::sub::any_sigilless(params);
        if any {
            crate::parser::stmt::simple::push_scope_without_params();
            crate::parser::stmt::sub::register_sigilless_terms(params);
        }
        Self(any)
    }
}

impl Drop for TermScope {
    fn drop(&mut self) {
        if self.0 {
            crate::parser::stmt::simple::pop_scope();
        }
    }
}

/// Parse a plain (non-`my`/`our`-prefixed) `grammar` declaration. Package-
/// scoped like a bare `class Foo { }`: not lexical.
pub fn grammar_decl(input: &str) -> PResult<'_, Stmt> {
    grammar_decl_inner(input, false)
}

/// Parse a `my`/`our`-prefixed `grammar` declaration (called from the
/// my/our keyword dispatcher, which has already stripped the `my`/`our`
/// keyword off `input` and knows whether it was `my`). `is_lexical` mirrors
/// `class_decl_body`'s `!is_our` threading — without it, `my grammar Foo { }`
/// silently registered exactly like a package-scoped `grammar Foo { }` (the
/// hardcoded `is_lexical: false` below never varied), so it got none of
/// ADR-0047's per-declaration-site identity protection: two sibling
/// `my grammar Foo { }` blocks collapsed to the same registry entry instead
/// of two distinct grammars.
pub fn grammar_decl_my(input: &str, is_lexical: bool) -> PResult<'_, Stmt> {
    grammar_decl_inner(input, is_lexical)
}

fn grammar_decl_inner(input: &str, is_lexical: bool) -> PResult<'_, Stmt> {
    let rest = keyword("grammar", input).ok_or_else(|| PError::expected("grammar declaration"))?;
    let (rest, _) = ws1(rest)?;
    let name_start = rest;
    let (rest, name) = crate::parser::stmt::sub::declared_or_known_name(rest)?;
    let name_span = crate::parser::primary::source_span(name_start, rest);
    check_pseudo_package_in_decl(&name)?;
    let is_lexical = is_lexical || super::super::simple::hides_used_type(&name);
    // Consume optional type adverbs (`:ver<...>`, etc.) on the grammar name
    // before the `is`/`does` parent clauses (e.g. `grammar Foo:ver<1> is Bar`).
    let (rest, name_adverbs) = parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;
    let mut r = rest;
    let mut head = TypeHeader {
        is_grammar: true,
        ..Default::default()
    };
    let mut hidden_parents: Vec<String> = Vec::new();
    let mut does_parents = Vec::new();
    // The clauses in any order.
    loop {
        // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
        if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
            return Err(e);
        }
        if let Some(r2) = super::super::will_complain::header_clause(
            r,
            "a grammar",
            &mut head.written,
            Some(&mut head.custom_traits),
        )? {
            r = r2;
            continue;
        }
        let composed = keyword("does", r).map(|r2| (r2, ParentKind::Does));
        if let Some((r2, kind)) =
            composed.or_else(|| keyword("hides", r).map(|r2| (r2, ParentKind::Hides)))
        {
            if kind == ParentKind::Does {
                crate::parser::stmt::decl::malformed_declarator::require_role_name(r2)?;
            }
            let (r2, _) = ws1(r2)?;
            let (r2, parent_name) = qualified_ident(r2)?;
            let (r2, _) = ws(r2)?;
            let (r2, bracket_suffix) =
                crate::parser::stmt::class::parse_optional_bracket_suffix(r2)?;
            let full_name = format!("{}{}", parent_name, bracket_suffix);
            if let Some(exprs) = crate::parser::stmt::class::parse_bracket_arg_exprs(bracket_suffix)
            {
                head.parent_args.push((full_name.clone(), exprs));
            }
            super::class_decl::note_parent(&mut head.written, kind, &full_name, &head.parent_args);
            if kind == ParentKind::Hides {
                hidden_parents.push(full_name.clone());
                head.parents.push(full_name);
            } else {
                does_parents.push(full_name);
            }
            r = ws(r2)?.0;
            continue;
        }
        let Some(r2) = keyword("is", r) else {
            break;
        };
        r = head.is_clause(r2, &name, name_start)?;
    }
    let TypeHeader {
        mut parents,
        mut parent_args,
        mut custom_traits,
        mut is_rw,
        mut is_hidden,
        repr,
        is_export,
        export_tags,
        mut written,
        ..
    } = head;
    // Default parent is Grammar if no `is` clause. A module-local
    // `grammar Grammar` (qualified to `Mod::Grammar`) must still inherit the
    // built-in Grammar; only a genuine top-level `grammar Grammar` that IS the
    // built-in would self-parent, and that is dropped at registration (see the
    // self-parent filter in `exec_register_class_op`). Decided before the
    // `does` clauses are added: a composed role is not an `is` parent, so
    // `grammar G does R { }` must still inherit Grammar.
    let mut implicit_grammar_parent = parents.is_empty();
    if implicit_grammar_parent {
        parents.push("Grammar".to_string());
    }
    // The role-composition loop in `register_class_decl` walks `parents` and
    // uses `does_parents` only to tell composition from punning, so a `does`
    // role must appear in both — otherwise the grammar composes nothing at all.
    parents.extend(does_parents.iter().cloned());
    super::package_syntax::require_definition(name_start, r, "grammar")?;
    super::package_syntax::require_block(r, "grammar")?;
    super::super::simple::note_type_traits(&custom_traits, parents.iter());
    let (rest, mut body) = {
        let _pkg = super::super::simple::push_package_path(
            &name,
            super::super::simple::PackageBody::Grammar,
        );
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
    // A `grammar G { also is Base; }` body carries its parent the same way a
    // `class` body does; without this extraction the bare `is(also, Base)`
    // infix expression would reach the runtime as "two terms in a row".
    let mut body_parents: Vec<String> = Vec::new();
    written.extend(super::written_also_traits(&mut body));
    body.retain(|stmt| {
        if super::stmt_is_also_is_rw(stmt) {
            is_rw = true;
            false
        } else if super::stmt_is_also_is_hidden(stmt) {
            is_hidden = true;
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
    super::super::simple::register_unparametric_type(&name);
    // `grammar G { ... }.parse($s)` is one expression; see `reject_trailing_postfix`.
    super::reject_trailing_postfix(rest)?;
    // See `class_decl`: a lexical type records its export tags on the node instead
    // of the synthetic export statement, which would make it block-local.
    let lexical_export_tags = (is_export && is_lexical).then(|| export_tags.clone());
    routine_trait::attach(&mut body, written);
    let grammar_stmt = Stmt::ClassDecl {
        spans,
        name: Symbol::intern(&name),
        name_expr: None,
        parents,
        class_is_rw: is_rw,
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
        export_tags: lexical_export_tags,
        marks: Default::default(),
        implicit_grammar_parent,
        is_grammar: true,
        decl_id: crate::ast::next_class_decl_id(),
        parent_args,
        body_parents,
    };
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_package_header(
            grammar_stmt,
            &name,
            crate::ast::package_header::Header {
                adverbs: name_adverbs
                    .into_iter()
                    .filter(|(trait_name, _)| matches!(trait_name.as_str(), "ver" | "auth" | "api"))
                    .collect(),
                export_tags: (is_export && !is_lexical).then_some(export_tags),
            },
        ),
    ))
}

/// Parse `module Name { ... }` declaration (non-unit form).
pub fn module_decl(input: &str) -> PResult<'_, Stmt> {
    let header = keyword("module", input).ok_or_else(|| PError::expected("module declaration"))?;
    let rest = header;
    let (rest, (name, name_span, is_anon)) = super::package_syntax::package_name_or_anon(
        rest,
        crate::anon_names::next_anon_module_name,
    )?;
    let (rest, traits) = parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;
    // `module FcName is export { ... }` (FontConfig::Raw) publishes the module
    // to the enclosing compunit's importers, like `class ... is export`.
    let (rest, mut package_traits) = super::package_decl::parse_package_is_traits(rest)?;
    super::package_syntax::require_definition(header, rest, "module")?;
    super::package_syntax::require_block(rest, "module")?;
    super::super::simple::note_type_traits(&package_traits.custom, std::iter::empty());
    // A module is a type name: a same-named `sub` declared later does not
    // turn a bare `name` term into a call (`module foo {}; sub foo {}; foo.HOW`).
    // The body can name it too.
    if !is_anon {
        super::super::simple::register_unparametric_type(&name);
    }
    let block_start = rest;
    let (rest, mut body) = {
        let _pkg = super::super::simple::push_package_path(
            &name,
            super::super::simple::PackageBody::Module,
        );
        package_body_block(rest)?
    };
    let spans = crate::parser::stmt::sub::package_spans(name_span, block_start, rest, &body);
    crate::ast::routine_trait::attach(&mut body, package_traits.source);
    super::take_package_also(&mut body, &mut package_traits.custom);
    // Two `is export` declarations of the same symbol in one module clash.
    if let Some(clash) = find_export_name_clash(&body) {
        return Err(export_name_clash_error(&clash));
    }
    // Record exported subs from inline module so `import` can register them at parse time.
    let exported = extract_exported_subs(&body);
    if !exported.is_empty() && !is_anon {
        super::super::simple::register_inline_module_exports(&name, exported);
    }
    if !is_anon {
        super::super::simple::register_inline_module_terms(&name, &body);
    }
    let adverbs = traits
        .into_iter()
        .filter(|(trait_name, _)| matches!(trait_name.as_str(), "ver" | "auth" | "api"))
        .collect();
    let package_stmt = Stmt::Package {
        name: Symbol::intern(&name),
        body,
        kind: crate::ast::PackageKind::Module,
        custom_traits: package_traits.custom,
        is_unit: false,
        is_my: false,
        decl_id: crate::ast::next_class_decl_id(),
        spans,
    };
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_package_header(
            package_stmt,
            &name,
            crate::ast::package_header::Header {
                adverbs,
                export_tags: package_traits.export_tags,
            },
        ),
    ))
}

/// Reject an attribute variable used inside a `token`/`regex`/`rule` body at
/// compile time, as rakudo does (`X::Attribute::Regex`: a regex is a method on
/// the Cursor, so `$!a` is never the enclosing class's attribute).
///
/// TODO: run the full structural regex validation on declaration bodies (as
/// regex literals already get) instead of surfacing only this one error. The
/// other errors it reports have not yet been checked against real grammars in
/// declaration bodies, so they stay deferred to match time for now.
fn reject_attribute_in_regex_decl(pattern: &str) -> Result<(), PError> {
    let Some(symbol) = crate::regex_source_scan::regex_declaration_attribute(pattern) else {
        return Ok(());
    };
    let message = crate::regex_source_scan::regex_attribute_error_message(&symbol);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert("symbol", crate::ast::compile_error::ErrAttr::str(symbol));
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Attribute::Regex"),
        attrs,
    );
    Err(PError::fatal_with_exception(message, Box::new(ex)))
}
