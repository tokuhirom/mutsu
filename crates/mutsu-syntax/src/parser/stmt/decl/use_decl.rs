use super::super::super::expr::expression;
use super::super::super::helpers::{skip_balanced_parens, ws, ws1};
use super::super::super::parse_result::{PError, PResult, opt_char, take_while1};
use super::super::{ident, keyword, qualified_ident};
use super::helpers::normalize_language_version;
use crate::ast::{Expr, Stmt};
use crate::symbol::Symbol;

/// Where a unit's leading language-version pragma (`use v6.c;`, after any
/// whitespace, comments and Pod) ends in `source`, or `0` when the unit does
/// not start with one. A program prologue (`-MModule`) goes after it, so the
/// pragma stays the unit's first statement.
// Cost: O(p), p = the length of the leading blanks and pragma.
pub fn leading_version_pragma_end(source: &str) -> usize {
    // A UTF-8 byte-order mark opening the file comes before the pragma.
    let after_bom = source.strip_prefix('\u{FEFF}').unwrap_or(source);
    let Ok((rest, ())) = super::super::super::helpers::ws_bol(after_bom) else {
        return 0;
    };
    let Some(after_use) = keyword("use", rest) else {
        return 0;
    };
    let Ok((after_use, _)) = ws1(after_use) else {
        return 0;
    };
    if !after_use.starts_with("v6") {
        return 0;
    }
    match after_use.find(';') {
        Some(semi) => source.len() - after_use.len() + semi + 1,
        None => 0,
    }
}

/// `X::Language::TooLate`: a `use v6...` that is not the unit's first
/// statement.
fn too_late_to_switch_version() -> PError {
    let message = "Too late to switch language version. Must be used as the very first statement."
        .to_string();
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Language::TooLate"),
        crate::ast::compile_error::ErrAttrs::from([(
            "message".to_string(),
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        )]),
    );
    PError::fatal_with_exception(message, Box::new(ex))
}

/// Whether `rest` names a module that starts like a version: `v5-dashed`.
// Cost: O(n), n = length of the name's first part.
fn names_dashed_module(rest: &str) -> bool {
    rest.trim_start_matches(|c: char| c.is_alphanumeric())
        .strip_prefix('-')
        .is_some_and(|after| after.starts_with(char::is_alphabetic))
}

/// Parse a `use` statement.
pub(in crate::parser::stmt) fn use_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("use", input).ok_or_else(|| PError::expected("use statement"))?;
    let (rest, _) = ws1(rest)?;

    // Handle `use v6`, `use v6.d`, etc.
    // Only match when 'v' is followed by a digit (version number), not other identifiers.
    if rest.starts_with('v')
        && rest[1..].chars().next().is_some_and(|c| c.is_ascii_digit())
        && !names_dashed_module(rest)
    {
        let (r, version_token) = take_while1(rest, |c: char| {
            c.is_alphanumeric() || c == '.' || c == '*' || c == '+'
        })?;
        // A language version is chosen before anything is compiled: rakudo
        // takes it only as the unit's first statement (comments and Pod
        // aside), and anywhere else it is X::Language::TooLate.
        if !crate::parser::primary::is_first_in_source(input) {
            return Err(too_late_to_switch_version());
        }
        if let Some(error) = super::pragma_args::unsupported_version_error(
            version_token,
            r.strip_prefix(';').unwrap_or(r),
        ) {
            return Err(error);
        }
        let version = normalize_language_version(version_token);
        super::super::simple::set_current_language_version(&version);
        let (r, _) = ws(r)?;
        // A version takes no import list.
        if let Some(after) = r.strip_prefix(',') {
            return Err(PError::fatal_infix_in_term_position(",", after));
        }
        let _ = opt_char(r, ';');
        let (r, _) = opt_char(r, ';');
        // The statement keeps the version as written (`use v6` is `6`, not
        // `6.d`): the RakuAST boundary renders `LanguageVersion.new(v6)`. The
        // normalized revision is already in effect for the rest of the parse.
        let written = version_token.strip_prefix('v').unwrap_or(version_token);
        return Ok((
            r,
            Stmt::LanguageVersion {
                version: written.to_string(),
            },
        ));
    }

    // `use ::('Name')` is the indirect module-name form: the name is a
    // compile-time string, so it is the same as writing the name bare. It
    // is the only way to spell a module name that is not an identifier
    // (`use ::('⊙')`).
    let (rest, module) = match indirect_module_name(rest) {
        Some(res) => res?,
        None => qualified_ident(rest)?,
    };
    // Adverbs glued to the module name (`use CSS::Module:CSS3;`,
    // `use Foo:ver<1.0>`) belong to the name, not the import list: rakudo
    // reads a non-selector one as an inert name adverb and imports DEFAULT.
    // Remember where that glued run ends so the adverb loop can tell.
    let name_adverbs_end = rest.len() - skip_name_adverbs(rest).len();
    let name_adverbs_end = rest[name_adverbs_end..].as_ptr() as usize;
    let (rest, _) = ws(rest)?;

    // Handle `use variables :D/:U/:_` pragma
    if module == "variables" {
        return parse_use_variables_pragma(rest);
    }

    // Handle `use attributes :D/:U/:_` pragma
    if module == "attributes" {
        return parse_use_attributes_pragma(rest);
    }

    // `use worries` re-enables the compiler's "Potential difficulties"
    // warnings that an enclosing `no worries` turned off, for the rest of the
    // current scope (and the scopes nested in it).
    if module == "worries" {
        super::super::simple::restore_worries();
    }

    if module == "fatal" {
        super::super::simple::set_fatal_pragma(true);
    }
    if crate::parser::nqp_ops::is_enabled_by(&module) {
        super::super::simple::set_nqp_pragma(true);
    }
    if super::super::simple::allows_augment(&module) {
        super::super::simple::set_monkey_typing_pragma(true);
    }
    // `use isms` allows every kind of ism, `use isms <Perl5>` that one.
    if module == "isms" {
        let kinds = rest.split([';', '}']).next().unwrap_or_default();
        if kinds.trim().is_empty() || kinds.contains("Perl5") {
            super::super::simple::set_perl5_isms(true);
        }
    }

    // `use newline :lf|:cr|:crlf` uses a colonpair argument and must be preserved.
    if module == "newline" && rest.starts_with(':') && !rest.starts_with("::") {
        let (rest, arg) = super::super::super::primary::colonpair_expr(rest)?;
        if let Expr::Binary { left, right, .. } = &arg
            && let (Expr::Literal(name), Expr::Literal(value)) = (left.as_ref(), right.as_ref())
            && matches!(value.view(), crate::ast::LitView::Bool(true))
            && let Some(newline) = match name.as_str() {
                Some("lf") => Some("\n"),
                Some("cr") => Some("\r"),
                Some("crlf") => Some("\r\n"),
                _ => None,
            }
        {
            super::super::simple::set_quoted_newline(newline);
        }
        let (rest, _) = ws(rest)?;
        let (rest, _) = opt_char(rest, ';');
        return Ok((
            rest,
            Stmt::Use {
                module,
                arg: Some(arg),
                tags: Vec::new(),
                condition: None,
                if_imports: Vec::new(),
                imports: Vec::new(),
                site: 0,
            },
        ));
    }

    // Collect adverbs/colonpairs on use (e.g. `use Foo :ALL`, `use Foo :tag1, :tag2`)
    let mut rest = rest;
    let mut use_tags: Vec<String> = Vec::new();
    let mut condition: Option<Box<Expr>> = None;
    let mut dist_selectors = String::new();
    let mut from_language: Option<&str> = None;
    loop {
        if rest.starts_with(':') && !rest.starts_with("::") {
            let r = &rest[1..];
            // :!name
            let r = r.strip_prefix('!').unwrap_or(r);
            // `:&name` names the tag `name` too (`use CSS::Units :Lengths,
            // :&dimension, :pt;` imports the `:dimension` and `:pt` tags).
            //
            // So does a variable colonpair `:$name` (`use FontConfig::Defs
            // :$FC-LIB, :$types`): Rakudo imports by the pair's key whatever
            // its value, so the (undeclared) variable is never read.
            let r = r
                .strip_prefix('&')
                .or_else(|| r.strip_prefix('$'))
                .or_else(|| r.strip_prefix('@'))
                .or_else(|| r.strip_prefix('%'))
                .unwrap_or(r);
            if let Ok((r, tag_name)) = ident(r) {
                // The `if` pragma's `:if(EXPR)` adverb (`use Foo:if($cond)`)
                // loads the module only when EXPR is true. It is NOT an import
                // tag; capture the condition expression instead.
                //
                // Only while the pragma is active, though (ADR-0098): the
                // adverb means nothing until `use if;` has mixed the pragma's
                // actions role into the compilation unit's MAIN slang, and in
                // stock Rakudo an unrecognized `use` adverb is inert — the
                // module loads regardless. Falling through to the
                // consume-and-discard arm below reproduces that.
                if tag_name == "if"
                    && r.starts_with('(')
                    && super::super::simple::slang_use_if_adverb()
                {
                    let (inner, _) = ws(&r[1..])?;
                    let (after_expr, cond) = expression(inner)?;
                    let (after_expr, _) = ws(after_expr)?;
                    let after = after_expr
                        .strip_prefix(')')
                        .ok_or_else(|| PError::expected("closing ')' in :if() adverb"))?;
                    condition = Some(Box::new(cond));
                    let (after, _) = ws(after)?;
                    let after = after.strip_prefix(',').unwrap_or(after);
                    let (after, _) = ws(after)?;
                    rest = after;
                    continue;
                }
                // Version/auth/api selectors are NOT import tags — they refine
                // which distribution to load. Both the angle-bracket literal form
                // (`:ver<1.0>`, `:auth<github:foo>`) and the parenthesized-expression
                // form (`use Zef:ver($?DISTRIBUTION.meta<version>):auth(Zef.^auth)`,
                // used throughout zef) must be consumed and discarded, instead of
                // treating the name as an import tag (which produced `no such tag
                // 'ver'` / `'auth'`). `:v<...>` is Raku's short spelling of
                // `:ver<...>` (confirmed equivalent via `raku -e`) and normalizes
                // to the same canonical `ver` selector key.
                let is_dist_selector = matches!(tag_name.as_str(), "ver" | "v" | "auth" | "api");
                // A `:if(...)` that reached here is one the pragma is not
                // active for. Rakudo reads it as one more module-spec adverb,
                // which selects nothing and is silently ignored, so the module
                // loads; discard it the same way a `:auth(...)` expression is
                // discarded. Treating it as an import tag instead would raise
                // "no such tag 'if'" for a program that runs fine on rakudo.
                let is_inert_adverb = (tag_name == "if" && r.starts_with('('))
                    // `:from<NQP>` is a name adverb the runtime acts on.
                    || ((rest.as_ptr() as usize) < name_adverbs_end && tag_name != "from");
                let canonical_tag_name = if tag_name == "v" {
                    "ver"
                } else {
                    tag_name.as_str()
                };
                if is_dist_selector && (r.starts_with('<') || r.starts_with(":<")) {
                    // Accept both the plain `:ver<0.0.5>` form and the
                    // colon-separated `:ver:<0.0.5>` form (used by some lizmat
                    // dists, e.g. `use Acme::Cow:ver:<0.0.5>:auth<zef:lizmat>`);
                    // the `:` between the selector key and its angle value is
                    // optional. Normalize both to the plain `:key<value>` form.
                    let r = r.strip_prefix(':').unwrap_or(r);
                    let (value, after) = match r[1..].find('>') {
                        Some(end) => (&r[1..end + 1], &r[end + 2..]),
                        None => return Err(PError::expected("closing '>' in version adverb")),
                    };
                    // Keep the literal selector: it refines which installed
                    // distribution `use` resolves (`use JSON::Class:auth<...>`),
                    // carried to the runtime appended to the module name.
                    dist_selectors.push_str(&format!(":{}<{}>", canonical_tag_name, value));
                    let (after, _) = ws(after)?;
                    let after = after.strip_prefix(',').unwrap_or(after);
                    let (after, _) = ws(after)?;
                    rest = after;
                    continue;
                }
                if !is_dist_selector && is_inert_adverb && r.starts_with('<') {
                    let after = r[1..].find('>').map_or("", |end| &r[end + 2..]);
                    let (after, _) = ws(after)?;
                    let after = after.strip_prefix(',').unwrap_or(after);
                    let (after, _) = ws(after)?;
                    rest = after;
                    continue;
                }
                // A selector's `(expr)` form, or any inert adverb, is consumed
                // and discarded.
                let discard = if is_dist_selector {
                    r.starts_with('(')
                } else {
                    is_inert_adverb
                };
                if discard {
                    let after = skip_balanced_parens(r);
                    let (after, _) = ws(after)?;
                    let after = after.strip_prefix(',').unwrap_or(after);
                    let (after, _) = ws(after)?;
                    rest = after;
                    continue;
                }
                use_tags.push(tag_name.to_string());
                // `:from<Perl5>`: the language the compunit comes from. Its
                // value stands as the `use`'s argument unless one follows
                // (`use lib:from<Perl5> 't/lib'`).
                if tag_name == "from"
                    && let Some(inner) = r.strip_prefix('<')
                    && let Some(end) = inner.find('>')
                {
                    from_language = Some(inner[..end].trim());
                    let (after, _) = ws(&inner[end + 1..])?;
                    let after = after.strip_prefix(',').unwrap_or(after);
                    let (after, _) = ws(after)?;
                    rest = after;
                    continue;
                }
                // :name(expr)
                let r = skip_balanced_parens(r);
                let (r, _) = ws(r)?;
                // Skip optional comma between tags
                let r = r.strip_prefix(',').unwrap_or(r);
                let (r, _) = ws(r)?;
                rest = r;
            } else {
                break;
            }
        } else {
            break;
        }
    }

    // Optional argument
    let (rest, arg, inline_proto) = if at_statement_end(rest) {
        (rest, None, None)
    } else if rest.starts_with('<') {
        // Angle-bracket import list
        let (r, expr) = super::super::super::primary::primary(rest)?;
        (r, Some(expr), None)
    } else {
        // A `use` may carry a comma-separated argument list
        // (`use RakudoPrereq v2021.04, 'too old', 'rakudo-only'`); each element
        // is a separate positional argument to the module's `sub EXPORT`.
        // `expression` stops at the comma (it is a statement-level list op), so
        // collect the elements here and hand them on as an `ArrayLiteral`, which
        // the compiler already flattens into positional `use` arguments.
        // A colon pair among them (`use M Arg, :tag`) is a tag, as one
        // before them is: only the positionals reach `sub EXPORT`.
        let (mut r, (first, first_proto)) = parse_use_argument(rest)?;
        let mut items = vec![first];
        let mut inline_proto = first_proto;
        loop {
            let (after_ws, _) = ws(r)?;
            let Some(after_comma) = after_ws.strip_prefix(',') else {
                break;
            };
            let (next, _) = ws(after_comma)?;
            // A trailing comma (`use Foo 1, ;`) ends the list.
            if at_statement_end(next) {
                r = next;
                break;
            }
            let (after_expr, (expr, proto)) = parse_use_argument(next)?;
            items.push(expr);
            if inline_proto.is_none() {
                inline_proto = proto;
            }
            r = after_expr;
        }
        split_use_argument_pairs(&mut items, &mut use_tags, module == "Test::More");
        let arg = match items.len() {
            0 => None,
            1 => items.pop(),
            _ => Some(Expr::ArrayLiteral(items)),
        };
        (r, arg, inline_proto)
    };
    // `use Encode:from<Perl5> <encode decode>`: with the argument in its own
    // place, the language is kept as a `from<LANG>` tag beside `from`, so
    // the module name's colonpair survives into `.AST`.
    if let (Some(language), Some(_)) = (from_language, &arg) {
        use_tags.push(format!("from<{language}>"));
    }
    let arg = match (from_language, arg) {
        (Some(language), None) => Some(Expr::Literal(crate::ast::Literal::str(
            language.to_string(),
        ))),
        // A foreign language's library path (`use lib:from<Perl5> 't/lib'`)
        // is not a Raku repository: nothing to add to `$*REPO`.
        (Some(language), Some(_)) if module == "lib" && !matches!(language, "Raku" | "Perl6") => {
            None
        }
        (_, arg) => arg,
    };
    if (arg.is_some() || !use_tags.is_empty())
        && let Some(error) = super::pragma_args::no_args_error(&module)
    {
        return Err(error);
    }
    if module == "lib"
        && let Some(package) = crate::parser::stmt::simple::innermost_package_body()
    {
        let message = format!("Cannot 'use lib' inside a {}", package.declarator());
        return Err(PError::comp_adhoc_at(message, input));
    }
    if module == "lib" && arg.is_none() && use_tags.is_empty() {
        return Err(super::pragma_args::lib_none_error());
    }
    if let Some(value) = &arg {
        crate::parser::heredoc_timing::check_use_argument(input, rest, value)?;
    }
    let (rest, _) = ws(rest)?;
    let (rest, _) = opt_char(rest, ';');
    // `use experimental :macros` (removed in Rakudo 2026.09) or any other
    // unknown tag dies at compile time, as rakudo's import does (#18983).
    if module == "experimental"
        && let Some(message) = super::use_experimental::unknown_experimental_tag_error(&use_tags)
    {
        return Err(PError::fatal_at(message, input));
    }
    // `use experimental :cached` lets the rest of this scope say `is cached`.
    if module == "experimental" && use_tags.iter().any(|t| t == "cached") {
        crate::parser::stmt::simple::enable_experimental_cached();
    }
    if module == "experimental" && use_tags.iter().any(|t| t == crate::ast::will_complain::TAG) {
        crate::parser::stmt::simple::enable_experimental_will_complain();
    }
    // Handle `use lib "path"` or `use lib $*PROGRAM.parent(N).add("path")` at
    // parse time. A list (`use lib "a", "b"` / `use lib <a b>`) adds each path.
    if module == "lib"
        && let Some(ref expr) = arg
    {
        let folded: Option<Vec<String>> = crate::parser::use_lib_args(expr)
            .map(super::super::simple::try_add_parse_time_lib_path)
            .collect();
        // The program's top-level `use lib` of folded paths registers them in
        // `$*REPO` now too, as rakudo's does at BEGIN time, so a parse-time
        // `BEGIN` after it reads the chain the unit will (ADR-20414 A2).
        let applied = folded.is_some_and(|paths| {
            !super::super::simple::in_nested_scope()
                && !crate::parser::in_fragment_parse()
                && crate::parser::statement_package_name().is_none()
                && crate::compile_time_loader::apply_use_lib(&paths)
        });
        if !applied {
            super::super::simple::note_unapplied_parse_time_lib_path();
        }
    }
    // `use Module Empty` and `use Module ()` load the module without importing
    // its exports, just like `need Module`. Register only its type names so
    // qualified package/type references remain available to the parser.
    let empty_import = module != "lib"
        && arg.as_ref().is_some_and(Expr::is_empty_import_list)
        && use_tags.is_empty();
    // Positional arguments go to the module's `sub EXPORT`, which may import
    // anything; only a tag-only `use` selects `is export` traits.
    let import_tags = arg.is_none().then_some(use_tags.as_slice());
    // The routines a top-level unit declared before this `use`, taken before
    // the `use` registers its exports into the same scope: an import that
    // extends one of them keeps its run-time import (`import_unit_use`).
    let own_routines = if super::super::simple::in_nested_scope()
        || super::super::simple::statement_package().is_some()
    {
        std::collections::HashSet::new()
    } else {
        super::super::simple::scope_own_routine_names()
    };
    // Register what the module's scan found. Its routines wait: the module
    // loads below, and when it does, the loaded unit names the routines it
    // exports (ADR-17558 plan A.3); the scan's are registered only when no
    // load answers for them.
    let (mut imports, mut scan_routines) = if empty_import {
        super::super::simple::register_module_type_names(&module);
        (Vec::new(), None)
    } else {
        let (names, routines) =
            super::super::simple::register_use_exports_deferring_routines(&module, import_tags);
        (names, Some(routines))
    };
    // The module loads now, in the interpreter compiling this unit, as rakudo
    // loads it at BEGIN time (ADR-17558), and the parse reads what the loaded
    // unit provides beyond what the static scan above could see: routines
    // whose names the module computed, operator precedence, declarators an
    // `EXPORTHOW` merge gave it. Until the unit's own compile-time effects
    // (a `BEGIN`, a `proto`, a `multi` the parse did not stamp) happen at
    // parse time too (§7.1), a `use` after one loads in the prologue, so the
    // module never runs, or installs candidates, ahead of what was written
    // before it.
    // The statement's parse site keys the hook map a parse-time load records
    // for it; a `use` the loader does not take keeps none (`0`), so a parse
    // that loads nothing stays deterministic.
    let mut site = 0;
    // A slang's `use` loads now even after such an effect: the parser needs
    // the slang for the rest of the unit (ADR-17558 §7.20; the order
    // difference is `docs/rakudo-divergences.md` C18).
    let activates_slang = super::super::simple::module_activates_slang(&module);
    if module != "lib"
        && (!super::super::simple::unit_compile_time_effect_seen() || activates_slang)
    {
        let candidate_site = crate::compile_time_loader::next_use_site();
        let lib_paths = super::super::simple::parser_lib_paths();
        let spec = format!("{module}{dist_selectors}");
        let request = crate::compile_time_loader::UseRequest {
            module: &spec,
            tags: &use_tags,
            has_arg: arg.is_some(),
            empty_import,
            literal_args: if empty_import {
                Some(Vec::new())
            } else {
                arg.as_ref().and_then(literal_use_args)
            },
            has_condition: condition.is_some(),
            nested: super::super::simple::in_nested_scope(),
            activates_slang,
            package: super::super::simple::statement_package(),
            site: candidate_site,
            lib_paths: &lib_paths,
        };
        match crate::compile_time_loader::load_use(&request) {
            crate::compile_time_loader::LoadOutcome::Failed(error) => {
                let message = error.message.to_string();
                crate::compile_time_loader::note_failure(error);
                return Err(PError::fatal_at(message, input));
            }
            crate::compile_time_loader::LoadOutcome::Loaded if !empty_import => {
                site = candidate_site;
                let scanned = scan_routines.take().map(|r| r.names()).unwrap_or_default();
                super::super::simple::trace_scan_gap(&module, import_tags, site, &scanned);
                for name in super::super::simple::register_loaded_use_exports(
                    &module,
                    import_tags,
                    candidate_site,
                ) {
                    if !imports.contains(&name) {
                        imports.push(name);
                    }
                }
            }
            crate::compile_time_loader::LoadOutcome::Loaded => site = candidate_site,
            _ => {}
        }
    }
    // No load answered for the module's routines: the scan's stand.
    if let Some(routines) = scan_routines {
        for name in routines.register() {
            if !imports.contains(&name) {
                imports.push(name);
            }
        }
    }
    // A slang-activating module (its source `use`s Slangify) executes at
    // parse time so its slang registration can switch parser modes for the
    // rest of this compilation unit (ADR-0026 §2.1). Activation failure —
    // including an unsupported grammar-rule override — fails the parse
    // loudly; continuing in the wrong grammar would be silently wrong.
    match super::super::simple::maybe_activate_slang_use(&module, arg.as_ref(), import_tags) {
        Err(msg) => {
            // A `$*CU` re-parse that reached a slang `use` the unit's own
            // parse has not reached yet builds the unit up to this statement.
            crate::slang_replay::cut_before(input);
            return Err(PError::fatal(msg));
        }
        Ok(names) => {
            for name in names {
                if !imports.contains(&name) {
                    imports.push(name);
                }
            }
        }
    }
    let if_imports = if condition.is_some() {
        imports.clone()
    } else {
        Vec::new()
    };
    // Dist selectors ride on the module name (`Name:auth<...>:ver<...>`); the
    // runtime's use_module splits them back off before any registry keying.
    let module = if dist_selectors.is_empty() {
        module
    } else {
        format!("{}{}", module, dist_selectors)
    };
    let use_stmt = Stmt::Use {
        module,
        arg,
        tags: use_tags,
        condition,
        if_imports,
        imports,
        site,
    };
    // `use Foo ..., proto sub MAIN(|) {*}` passes the proto object to Foo's
    // EXPORT routine. The proto declaration is part of the use argument's
    // syntax, so keep it ahead of the UseModule operation in a transparent
    // wrapper. Parsing it here (rather than recovering a `sub MAIN` later in
    // stmt-list parsing) also keeps an unrelated `use Foo proto; sub MAIN`
    // pair from being mistaken for this construct.
    // A parse-time `BEGIN` after it that calls a routine it imports runs this
    // import first (ADR-17558 §7.16). A conditional `use` imports only when
    // its BEGIN-time condition holds, so it is left out. `use Test` is not
    // preloaded, but its load is no prologue effect (`is_inert_pragma`): the
    // `BEGIN` that needs it loads it, as its `use` would at that point.
    let loads_for_begin =
        site != 0 || matches!(&use_stmt, Stmt::Use { module, arg: None, .. } if module == "Test");
    if loads_for_begin && !empty_import && use_stmt_condition_free(&use_stmt) {
        super::super::simple::note_parse_time_use(&use_stmt);
        // A top-level `use` the loader took imports now too, as rakudo
        // imports at BEGIN time (ADR-17558 §7.19).
        if site != 0
            && let Err(error) = super::super::simple::import_unit_use(&use_stmt, &own_routines)
        {
            let message = error.message.to_string();
            crate::compile_time_loader::note_failure(error);
            return Err(PError::fatal_at(message, input));
        }
    }
    let stmt = if let Some(proto) = inline_proto {
        crate::parser::stmt::control::parsed_block::finish_total(
            crate::ast::parsed::ParsedStmt::InlineProtoUse {
                proto: Box::new(proto),
                use_stmt: Box::new(use_stmt),
            },
        )
    } else {
        use_stmt
    };
    Ok((rest, stmt))
}

/// Whether `use_stmt` has no `:if`/`:unless` condition.
// Cost: O(1).
fn use_stmt_condition_free(use_stmt: &Stmt) -> bool {
    matches!(
        use_stmt,
        Stmt::Use {
            condition: None,
            ..
        }
    )
}

/// The positional arguments of a `use` whose elements are known at parse time, as
/// the values its `sub EXPORT` receives (an `ArrayLiteral` is the list the
/// `use` flattens into positional arguments). `None` when one has to be
/// evaluated.
// Cost: O(n), n = arguments.
fn literal_use_args(arg: &Expr) -> Option<Vec<crate::ast::Literal>> {
    // `use M <x y>` keeps how its words were spelled (`Expr::Spelled`); the
    // values are the words themselves (#18091).
    // A `&name` of a routine the unit installed at parse time is its value
    // (`use M &handler`, ADR-19959 slice 1), or of a block's own (#20289).
    let value_of = |item: &Expr| match item.peel_parens() {
        Expr::Literal(value) => Some(value.clone()),
        Expr::CodeVar(name) => super::super::simple::begin_scope_vars::code_arg_value(name),
        Expr::Var(name) => super::super::simple::begin_at_parse::begin_time_value(name),
        _ => None,
    };
    match arg.peel_parens() {
        Expr::ArrayLiteral(items) => items.iter().map(value_of).collect(),
        single => value_of(single).map(|value| vec![value]),
    }
}

/// Recognise `::('Name')` / `::("Name")` after `use`. Returns `None` when the
/// input is not the indirect form, and an error when the parenthesised part
/// is not a plain string literal (rakudo requires a compile-time constant).
// Cost: O(n), n = length of the parenthesised name.
fn indirect_module_name(input: &str) -> Option<PResult<'_, String>> {
    let after = input.strip_prefix("::(")?;
    let parse = || {
        let (inner, _) = ws(after)?;
        let quote = inner
            .chars()
            .next()
            .filter(|c| matches!(c, '\'' | '"'))
            .ok_or_else(|| PError::expected("string literal in indirect module name"))?;
        let body = &inner[1..];
        let end = body
            .find(quote)
            .ok_or_else(|| PError::expected("closing quote in indirect module name"))?;
        let name = &body[..end];
        if name.is_empty() || name.contains(['\\', '$', '{', '@', '&']) {
            return Err(PError::expected("constant module name"));
        }
        let (r, _) = ws(&body[end + 1..])?;
        let r = r
            .strip_prefix(')')
            .ok_or_else(|| PError::expected("closing ')' in indirect module name"))?;
        Ok((r, name.to_string()))
    };
    Some(parse())
}

/// Parse one positional `use` argument. Raku's CLI modules commonly put a
/// proto declaration in the argument list, for example:
///
/// ```raku
/// use CLI::Version $distribution, proto sub MAIN(|) is export {*}
/// ```
///
/// The ordinary expression parser intentionally treats `proto` as a bare word
/// because declarators are statement syntax. This small context-sensitive
/// exception recognizes the declaration while the `use` parser still owns the
/// complete argument list, and passes the resulting proto object as a CodeVar.
fn parse_use_argument<'a>(input: &'a str) -> PResult<'a, (Expr, Option<Stmt>)> {
    if keyword("proto", input).is_some()
        && let Ok((rest, stmt @ Stmt::ProtoDecl { name, .. })) =
            super::super::class::proto_decl(input)
    {
        return Ok((rest, (Expr::CodeVar(name.resolve()), Some(stmt))));
    }
    let (rest, expr) = expression(input)?;
    Ok((rest, (expr, None)))
}

/// Whether a `use` / `no` statement ends at `rest`: at its `;`, at the end of
/// the source, or at the bracket that closes the block or the semilist it is
/// in (`{ use Test }`, `(use Test)`).
// Cost: O(1).
fn at_statement_end(rest: &str) -> bool {
    rest.is_empty() || rest.starts_with([';', '}', ')', ']'])
}

/// Parse `use <pragma_name> :D/:U/:_` pragma.
/// Validates the argument and emits the Use statement.
/// Shared implementation for both `use variables` and `use attributes`.
fn parse_use_smiley_pragma<'a>(input: &'a str, pragma_name: &'a str) -> PResult<'a, Stmt> {
    let rest = input;

    // No argument → X::Pragma::MustOneOf
    if at_statement_end(rest) {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str(pragma_name.to_string()),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(format!(
                "'{}' pragma expects one parameter out of :D, :U or :_.",
                pragma_name
            )),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Pragma::MustOneOf"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            format!(
                "'{}' pragma expects one parameter out of :D, :U or :_.",
                pragma_name
            ),
            Box::new(ex),
        ));
    }

    // Must start with ':'
    if !rest.starts_with(':') {
        // String argument like `use variables "bar"` → X::Pragma::UnknownArg
        let (r, arg_expr) = expression(rest)?;
        let arg_str = rest[..rest.len() - r.len()].trim_end().to_string();
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str(pragma_name.to_string()),
        );
        // Try to extract string value from the expression
        let arg_val = if let Expr::Literal(ref lit) = arg_expr
            && let crate::ast::LitView::Str(s) = lit.view()
        {
            s.to_string()
        } else {
            arg_str
        };
        attrs.insert(
            "arg",
            crate::ast::compile_error::ErrAttr::str(arg_val.clone()),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(format!(
                "Unknown argument '{}' specified with the '{}' pragma.",
                arg_val, pragma_name
            )),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Pragma::UnknownArg"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            format!(
                "Unknown argument '{}' specified with the '{}' pragma.",
                arg_val, pragma_name
            ),
            Box::new(ex),
        ));
    }

    // Parse colonpair arguments
    let mut smileys: Vec<String> = Vec::new();
    let mut r = rest;
    loop {
        if !r.starts_with(':') || r.starts_with("::") {
            break;
        }
        let after_colon = &r[1..];
        if let Ok((r2, smiley_name)) = ident(after_colon) {
            smileys.push(smiley_name.to_string());
            let (r2, _) = ws(r2)?;
            // Skip optional comma
            let r2 = r2.strip_prefix(',').unwrap_or(r2);
            let (r2, _) = ws(r2)?;
            r = r2;
        } else {
            break;
        }
    }

    // Validate smileys
    if smileys.is_empty() {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str(pragma_name.to_string()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Pragma::MustOneOf"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            format!(
                "'{}' pragma expects one parameter out of :D, :U or :_.",
                pragma_name
            ),
            Box::new(ex),
        ));
    }

    // Check for invalid smileys
    for s in &smileys {
        if s != "D" && s != "U" && s != "_" {
            let mut attrs = crate::ast::compile_error::ErrAttrs::new();
            attrs.insert("name", crate::ast::compile_error::ErrAttr::str(s.clone()));
            attrs.insert(
                "message",
                crate::ast::compile_error::ErrAttr::str(format!(
                    "Invalid type smiley ':{}' used, only ':D', ':U' and ':_' are allowed",
                    s
                )),
            );
            let ex = crate::ast::compile_error::CompileError::make_instance(
                Symbol::intern("X::InvalidTypeSmiley"),
                attrs,
            );
            return Err(PError::fatal_with_exception(
                format!(
                    "Invalid type smiley ':{}' used, only ':D', ':U' and ':_' are allowed",
                    s
                ),
                Box::new(ex),
            ));
        }
    }

    // Multiple smileys → X::Pragma::OnlyOne
    if smileys.len() > 1 {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str(pragma_name.to_string()),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(format!(
                "Can only use one of :D, :U, :_ with '{}' pragma",
                pragma_name
            )),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Pragma::OnlyOne"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            format!(
                "Can only use one of :D, :U, :_ with '{}' pragma",
                pragma_name
            ),
            Box::new(ex),
        ));
    }

    let smiley = &smileys[0];
    let (r, _) = ws(r)?;
    let (r, _) = opt_char(r, ';');
    Ok((
        r,
        Stmt::Use {
            module: pragma_name.to_string(),
            arg: Some(Expr::Literal(crate::ast::Literal::str(format!(
                ":{}",
                smiley
            )))),
            tags: Vec::new(),
            condition: None,
            if_imports: Vec::new(),
            imports: Vec::new(),
            site: 0,
        },
    ))
}

/// Parse `use variables :D/:U/:_` pragma.
fn parse_use_variables_pragma(input: &str) -> PResult<'_, Stmt> {
    let result = parse_use_smiley_pragma(input, "variables")?;
    if let Stmt::Use {
        arg: Some(Expr::Literal(lit)),
        ..
    } = &result.1
        && let crate::ast::LitView::Str(smiley) = lit.view()
    {
        super::super::simple::set_variables_pragma(smiley);
    }
    Ok(result)
}

/// Parse `use attributes :D/:U/:_` pragma.
fn parse_use_attributes_pragma(input: &str) -> PResult<'_, Stmt> {
    let result = parse_use_smiley_pragma(input, "attributes")?;
    // Set the parse-time attributes pragma so has_decl can check it
    if let Stmt::Use {
        arg: Some(arg_expr),
        ..
    } = &result.1
        && let Expr::Literal(lit) = arg_expr
        && let crate::ast::LitView::Str(s) = lit.view()
    {
        super::super::simple::set_attributes_pragma(s);
    }
    Ok(result)
}

/// Parse `import Module [:TAG ...] [ARGS];`
pub(in crate::parser::stmt) fn import_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("import", input).ok_or_else(|| PError::expected("import statement"))?;
    let (rest, _) = ws1(rest)?;
    let (mut rest, module) = qualified_ident(rest)?;
    let mut tags = Vec::new();
    loop {
        let (r, _) = ws(rest)?;
        let mut r = r;
        if let Some(after_comma) = r.strip_prefix(',') {
            let (r2, _) = ws(after_comma)?;
            r = r2;
        }
        if !r.starts_with(':') || r.starts_with("::") {
            rest = r;
            break;
        }
        let r = &r[1..];
        let (r, name) = ident(r)?;
        if !tags.iter().any(|t| t == &name) {
            tags.push(name);
        }
        rest = r;
    }
    let (rest, _) = ws(rest)?;
    let (rest, arg) = if at_statement_end(rest) {
        (rest, None)
    } else {
        let (rest, arg) = crate::parser::stmt::parse_comma_or_expr(rest)?;
        (ws(rest)?.0, Some(arg))
    };
    let (rest, _) = opt_char(rest, ';');
    // Register exported operators from inline modules at parse time
    // so that custom infix operators are recognized in expression parsing.
    if arg.is_none() || !tags.is_empty() {
        super::super::simple::import_inline_module_exports(&module);
        super::super::simple::import_inline_module_terms(&module, &tags);
        super::super::simple::register_import_tags(&module, &tags);
    }
    Ok((rest, Stmt::Import { module, tags, arg }))
}

/// Parse `need Module;` — load module without importing its exports.
pub(in crate::parser::stmt) fn need_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("need", input).ok_or_else(|| PError::expected("need statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, module) = qualified_ident(rest)?;
    // `need Compress::Zlib::Raw:ver<1.1.0+>;`: the module name's version,
    // authority and API selectors, in their `<...>` and `(...)` forms.
    // TODO: hand them to the load to refine which distribution it resolves,
    // as `use` does (`dist_selectors`); the load takes the name alone for now.
    let rest = skip_dist_selectors(rest);
    let (rest, _) = ws(rest)?;
    let (rest, _) = opt_char(rest, ';');
    // `need` loads the module without importing, so its types become visible
    // while its exported subs do not. Scan for the type names only.
    super::super::simple::register_module_type_names(&module);
    Ok((rest, Stmt::Need { module }))
}

/// Skip the `:ver<...>` / `:v<...>` / `:auth<...>` / `:api<...>` selectors
/// (and their `(expr)` forms) written directly after a module name.
// Cost: O(n), n = length of the selectors.
fn skip_dist_selectors(mut input: &str) -> &str {
    loop {
        let Some(after_colon) = input.strip_prefix(':').filter(|r| !r.starts_with(':')) else {
            return input;
        };
        let Ok((after_name, name)) = ident(after_colon) else {
            return input;
        };
        if !matches!(name.as_str(), "ver" | "v" | "auth" | "api") {
            return input;
        }
        let value = after_name.strip_prefix(':').unwrap_or(after_name);
        input = if let Some(angle) = value.strip_prefix('<') {
            match angle.find('>') {
                Some(end) => &angle[end + 1..],
                None => return input,
            }
        } else if value.starts_with('(') {
            skip_balanced_parens(value)
        } else {
            return input;
        };
    }
}

/// Parse a `no` statement.
pub(in crate::parser::stmt) fn no_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("no", input).ok_or_else(|| PError::expected("no statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, module) = qualified_ident(rest)?;
    let (rest, _) = ws(rest)?;

    // `no attributes` is not allowed — throw X::Pragma::CannotWhat
    if module == "attributes" {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "what",
            crate::ast::compile_error::ErrAttr::str("no".to_string()),
        );
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str("attributes".to_string()),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(
                "Cannot use 'no' with the 'attributes' pragma".to_string(),
            ),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Pragma::CannotWhat"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            "Cannot use 'no' with the 'attributes' pragma".to_string(),
            Box::new(ex),
        ));
    }

    // `no variables` is not allowed — throw X::Pragma::CannotWhat
    if module == "variables" {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "what",
            crate::ast::compile_error::ErrAttr::str("no".to_string()),
        );
        attrs.insert(
            "name",
            crate::ast::compile_error::ErrAttr::str("variables".to_string()),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(
                "Cannot use 'no' with the 'variables' pragma".to_string(),
            ),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Pragma::CannotWhat"),
            attrs,
        );
        return Err(PError::fatal_with_exception(
            "Cannot use 'no' with the 'variables' pragma".to_string(),
            Box::new(ex),
        ));
    }

    let (rest, arg) = if at_statement_end(rest) {
        (rest, None)
    } else if rest.starts_with('<') {
        let (r, expr) = super::super::super::primary::primary(rest)?;
        (r, Some(expr))
    } else {
        let (r, expr) = expression(rest)?;
        (r, Some(expr))
    };
    if arg.is_some()
        && let Some(error) = super::pragma_args::no_args_error(&module)
    {
        return Err(error);
    }

    let (rest, _) = ws(rest)?;
    let (rest, _) = opt_char(rest, ';');
    // `no worries` lexically disables compiler "Potential difficulties" warnings
    // (e.g. the empty-`<>` colonpair warning) for the rest of the current scope.
    if module == "worries" {
        crate::parser::stmt::simple::suppress_worries();
    }
    if module == "fatal" {
        crate::parser::stmt::simple::set_fatal_pragma(false);
    }
    if crate::parser::nqp_ops::is_enabled_by(&module) {
        crate::parser::stmt::simple::set_nqp_pragma(false);
    }
    if crate::parser::stmt::simple::allows_augment(&module) {
        crate::parser::stmt::simple::set_monkey_typing_pragma(false);
    }
    if module == "isms" {
        crate::parser::stmt::simple::set_perl5_isms(false);
    }
    Ok((rest, Stmt::No { module, arg }))
}

/// Skip the adverbs glued directly to a `use`d module's name (`:CSS3`,
/// `:ver<1.0>`, `:auth(...)`), returning the input after them.
fn skip_name_adverbs(mut input: &str) -> &str {
    while let Some(r) = input.strip_prefix(':')
        && !r.starts_with(':')
        && let Ok((r, _)) = ident(r)
    {
        input = if let Some(inner) = r.strip_prefix('<') {
            inner.find('>').map_or("", |end| &inner[end + 1..])
        } else if r.starts_with('(') {
            skip_balanced_parens(r)
        } else {
            r
        };
    }
    input
}

/// Move literal named arguments from a `use` argument list into its import
/// tags. Parentheses around the whole list don't change the role of a pair.
/// The Test::More compatibility handler reads its pair-only plan arguments.
// Cost: O(n), n = the arguments.
fn split_use_argument_pairs(
    items: &mut Vec<Expr>,
    use_tags: &mut Vec<String>,
    preserve_pair_only: bool,
) {
    let pair_key = |expr: &Expr| match expr.postfix_operand().peel_parens() {
        Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            ..
        } => match left.as_ref() {
            Expr::Literal(key) => match key.view() {
                crate::ast::LitView::Str(key) => Some(key.to_string()),
                _ => None,
            },
            _ => None,
        },
        _ => None,
    };
    let arguments = match items.as_slice() {
        [Expr::Grouped(inner)] => inner.peel_parens().comma_items(),
        _ => items.as_slice(),
    };
    if preserve_pair_only && arguments.iter().all(|item| pair_key(item).is_some()) {
        return;
    }
    if matches!(items.as_slice(), [Expr::Grouped(_)])
        && arguments.iter().any(|item| pair_key(item).is_some())
    {
        *items = arguments.to_vec();
    }
    items.retain(|item| match pair_key(item) {
        Some(key) => {
            use_tags.push(key);
            false
        }
        None => true,
    });
}
